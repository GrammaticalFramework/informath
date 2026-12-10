-- | The server mode of RunInformath: RunInformath -server reads the grammar, the
-- base module and the symbol tables once, and then answers HTTP requests, each
-- of which is like a command line: flags, an input format (the suffix of the
-- input file of the command line, or none for standard input) and an input text.
-- The answer is what the command line would print to standard output.
--
--   GET  /            the web page web/index.html of INFORMATH_ROOT
--   GET  /help        RunInformath -help
--   GET  /info        the languages, the flags allowed in requests and the symbol table menu, in JSON
--   POST /run         form fields args, format, input, and optionally symboltables (a comma-separated
--                     list of names in the menu, used instead of the default tables like -symboltables);
--                     the same as GET /run?args=...&format=...&input=...
--   GET  /symboltables?tables=...&q=...
--                     the lines of the named tables (default: all in the menu) that contain q
--                     (case ignored; all lines if q is empty), at most 1000, in JSON
--
-- The flags that build the environment (-base, -grammar, -symboltables, ...)
-- are given when the server is started, except -from-lang, whose morphology is
-- built when it is first asked for; flags that read or write files or
-- that run other programs on files (-from-formalism, -export-dir, -loop) are
-- not allowed in requests. The symbol tables of a request are chosen from a menu
-- given when the server is started (-symboltable-menu, default the tables in share/),
-- and each combination is built when it is first asked for.

module InformathServer (informathServer, serverHelp) where

import Environment
import InformathAPI (readEnv, envWithFlags, fullGrammarFile, engGrammarFile, constantTableFile, informathRootVar,
                     mkLanguage, reachableGFFunctions, readGFGrammar)
import BuildConstantTable (SymbolTable, buildSymbolTable, backConstantTable)

import Network.Shed.Httpd
import Network.URI (uriPath, uriQuery)
import Network.Socket (tupleToHostAddress)
import qualified Codec.Binary.UTF8.String as UTF8

import Control.Exception (SomeException, try, evaluate)
import System.Timeout (timeout)
import System.Environment (getEnv)
import System.IO (hPutStrLn, stderr)
import System.FilePath ((</>))
import Control.Concurrent (threadDelay)
import Control.Monad (forever)
import Data.List (isPrefixOf, isInfixOf, nub)
import Data.Char (toLower)
import Data.IORef
import System.Directory (listDirectory)
import Text.JSON (encode, toJSObject, showJSON)
import PGF (PGF, languages, showLanguage, buildMorpho, functions, showCId)
import qualified Data.Set as S
import System.Directory (doesFileExist, canonicalizePath)
import qualified Data.Map as M

serverHelp :: [String]
serverHelp = [
  "* Server mode (the other flags given here hold for all requests):",
  "",
  just "-server" "answer HTTP requests at http://localhost:<port>/, with a web page; see doc/server.md",
  just "-port=<int>" "with -server, the port, default 8080",
  just "-timeout=<seconds>" "with -server, the time limit of each request, default 60",
  just "-symboltable-menu=<file.dkgf>+" "with -server, the symbol tables that requests can choose, default those in share/ (and those of -symboltables or -add-symboltables, the default choice)"
  ]
 where
   just opt expl = concat ["  ", opt, replicate (28 - length opt) ' ', expl]

-- | The flags that cannot be given in a request: those that build the
-- environment, those of the server itself, and those that use files.
fixedFlags :: [String]
fixedFlags = words
  "-base -symboltables -add-symboltables -grammar -symboltable-lang -check-constant-table \
  \-server -port -timeout -symboltable-menu -from-formalism -export-dir -proof-timeout -proof-all-steps -loop -help"

-- | A symbol table of the menu: its name (the file name), path, and lines.
data MenuTable = MenuTable { tableName :: String, tablePath :: FilePath, tableLines :: [String] }

type Runner = Env -> [String] -> Maybe (FilePath, String) -> String -> IO String

-- | The help text, a function that adjusts the flags (as main does), the function
-- that runs a request, and the command line flags.
informathServer :: [String] -> ([String] -> [String]) -> Runner -> [String] -> IO ()
informathServer help adjustArgs run args0 = do
  root <- getEnv informathRootVar
  -- the full grammar, unless another one is given, so that all its languages can be asked for
  let args = [a | a <- args0, not (any (`isPrefixOf` a) ["-port", "-timeout", "-symboltable-menu"])] ++
             ["-grammar=" ++ root </> fullGrammarFile | not (flagHasValue "-grammar" args0)]
      port = read (argValue "-port" "8080" args0) :: Int
      seconds = read (argValue "-timeout" "60" args0) :: Int
      -- the default tables, as in readEnv
      defaults = if flagHasValue "-add-symboltables" args
                 then (root </> constantTableFile) : argValues "-add-symboltables" "" args
                 else argValues "-symboltables" (root </> constantTableFile) args
  shared <- fmap (map (\f -> root </> "share" </> f) . filter (".dkgf" `isSuffixOf'`)) (listDirectory (root </> "share"))
  -- the same file only once, however its path is written
  menuFiles <- fmap nub (mapM canonicalizePath (defaults ++ (if flagHasValue "-symboltable-menu" args0
                                                             then argValues "-symboltable-menu" "" args0 else shared)))
  menu <- mapM (\f -> do
                  ls <- readFile f
                  _ <- evaluate (length ls)
                  return (MenuTable (takeName f) f (lines ls))) menuFiles
  let names = map tableName menu
  case [n | n <- nub names, length (filter (== n) names) > 1] of
    ns@(_:_) -> error ("-symboltable-menu: the same file name twice: " ++ unwords ns)
    _ -> return ()
  env <- readEnv args
  warnings <- grammarWarnings root args (grammar env)
  mapM_ (hPutStrLn stderr . ("warning: " ++)) warnings
  cache <- newIORef M.empty
  let allowed = [f | f <- validFlags help, notElem f fixedFlags]
      defaultNames = map takeName defaults
      -- the morphology of each language, built when a request first parses it
      gr = grammar env
      morphos = M.fromList [(l, buildMorpho gr l) | l <- languages gr]
      -- the symbol table of a choice of tables, built when first asked for
      tableOf chosen = atomicModifyIORef' cache (\m -> case M.lookup chosen m of
        Just st -> (m, st)
        Nothing -> let st = buildSymbolTable gr (symbolTableLang env)
                                (concat [tableLines t | t <- menu, elem (tableName t) chosen])
                   in (M.insert chosen st m, st))
      requestEnv fs chosen = do
        let env1 = envWithFlags env (adjustArgs fs ++ args)
            env2 = if flagHasValue "-from-lang" fs
                   then let l = mkLanguage gr (argValue "-from-lang" english fs)
                        in env1 {fromLang = l, morpho = morphos M.! l}
                   else env1
        if null chosen || chosen == defaultNames then return env2 else do
          st <- tableOf chosen
          return env2 {symbolTable = st, reachableFunctions = reachableGFFunctions (backConstantTable st)}
      server = ServerState root help allowed seconds menu defaultNames env requestEnv run warnings
  _ <- initServerBind port (tupleToHostAddress (127, 0, 0, 1)) (handle server)
  hPutStrLn stderr ("RunInformath server at http://localhost:" ++ show port ++ "/")
  forever (threadDelay 1000000000)
 where
  takeName = reverse . takeWhile (/= '/') . reverse
  isSuffixOf' x y = reverse x `isPrefixOf` reverse y

data ServerState = ServerState {
  serverRoot :: FilePath,
  serverHelpText :: [String],
  allowedFlags :: [String],
  timeLimit :: Int,
  tableMenu :: [MenuTable],
  defaultTables :: [String],
  startEnv :: Env,
  requestEnvironment :: [String] -> [String] -> IO Env,
  runner :: Runner,
  serverWarnings :: [String]
  }

-- | A warning if the grammar lacks functions of share/InformathEng.pgf, which is
-- compiled together with src/Informath.hs, whose trees the program builds: a tree
-- with such a function is linearized as [Function]. This happens when the grammar
-- is older than the English one, e.g. a full grammar not rebuilt after a git pull.
grammarWarnings :: FilePath -> [String] -> PGF -> IO [String]
grammarWarnings root args gr = do
  let engFile = root </> engGrammarFile
      grFile = argValue "-grammar" (root </> fullGrammarFile) args
  exists <- doesFileExist engFile
  same <- if exists then (==) <$> canonicalizePath engFile <*> canonicalizePath grFile else return True
  if not exists || same then return [] else do
    eng <- readGFGrammar engFile
    let missing = S.toList (S.fromList (functions eng) `S.difference` S.fromList (functions gr))
    return [unwords (["the grammar", grFile, "lacks", show (length missing),
                      "functions of", engFile ++ ",", "which are shown as [Function] in the output:"] ++
                     map showCId (take 10 missing) ++ ["..." | length missing > 10] ++
                     ["; is it older? Rebuild it, e.g. with make full_grammar or make multi_grammar."])
           | not (null missing)]

validFlags :: [String] -> [String]
validFlags help = [takeWhile (/= '=') o | o@('-':_) : _ <- map words help]

handle :: ServerState -> Request -> IO Response
handle server req = do
  hPutStrLn stderr (reqMethod req ++ " " ++ path ++ " " ++ take 200 (show [(k, v) | (k, v) <- params, k /= "input"]))
  case (reqMethod req, path) of
    ("GET", p) | elem p ["/", "/index.html"] -> do
      page <- readFile (serverRoot server </> "web" </> "index.html")
      return (answer 200 "text/html" page)
    ("GET", "/help") -> return (answer 200 "text/plain" (unlines (serverHelpText server)))
    ("GET", "/info") -> return (answer 200 "application/json" info)
    ("GET", "/symboltables") -> withTables (\chosen -> return (answer 200 "application/json" (search chosen)))
    (m, "/run") | elem m ["GET", "POST"] -> withTables runRequest
    _ -> return (answer 404 "text/plain" ("not found: " ++ reqMethod req ++ " " ++ path ++ "\n"))
 where
  path = uriPath (reqURI req)
  params = formArguments (drop 1 (uriQuery (reqURI req))) ++
           (if reqMethod req == "POST" then formArguments (reqBody req) else [])
  -- a + is a space in form encoding, which queryToArguments leaves as it is
  formArguments s = [(k, UTF8.decodeString v) |
                     (k, v) <- queryToArguments (map (\c -> if c == '+' then ' ' else c) s)]
  param k = maybe "" id (lookup k params)
  allowed = allowedFlags server
  menu = tableMenu server
  info = encode (toJSObject [
    ("languages", showJSON [drop (length informathPrefix) (showLanguage l) | l <- languages (grammar (startEnv server))]),
    ("flags", showJSON allowed),
    ("symboltables", showJSON [toJSObject [("name", showJSON (tableName t)), ("lines", showJSON (length (tableLines t))),
                                           ("default", showJSON (elem (tableName t) (defaultTables server)))] | t <- menu]),
    ("timeout", showJSON (timeLimit server)),
    ("warnings", showJSON (serverWarnings server))])

  -- the chosen tables (in the order of the menu), or an error if some are not in the menu
  withTables k = do
    let chosen = filter (not . null) (split (param "symboltables" ++ param "tables"))
        unknown = [c | c <- chosen, notElem c (map tableName menu)]
    if null unknown then k [tableName t | t <- menu, elem (tableName t) chosen]
      else return (answer 400 "text/plain" ("not in the symbol table menu: " ++ unwords unknown ++
                                           "\nthe menu: " ++ unwords (map tableName menu) ++ "\n"))
  split s = case break (== ',') s of
    (a, _:rest) -> a : split rest
    (a, []) -> [a]

  search chosen =
    let q = map toLower (param "q")
        tables = [t | t <- menu, null chosen || elem (tableName t) chosen]
        hits = [(tableName t, i, l) | t <- tables, (i, l) <- zip [1 :: Int ..] (tableLines t),
                                      not (all (== ' ') l), q `isInfixOf` map toLower l]
    in encode (toJSObject [
         ("count", showJSON (length hits)),
         ("matches", showJSON [toJSObject [("table", showJSON n), ("line", showJSON i), ("text", showJSON l)] |
                                 (n, i, l) <- take 1000 hits])])

  runRequest chosen = do
    let args = words (param "args")
        bad = [a | a <- args, not ("-" `isPrefixOf` a) || notElem (takeWhile (/= '=') a) allowed]
        format = filter (/= '.') (param "format")
        input = filter (/= '\r') (param "input")
        mfile = if elem format ["", "stdin"] then Nothing else Just ("input." ++ format, format)
        seconds = timeLimit server
    if not (null bad)
      then return (answer 400 "text/plain" ("not allowed in a request: " ++ unwords bad ++
                                           "\nallowed flags: " ++ unwords allowed ++ "\n"))
      else do
        result <- try (timeout (seconds * 1000000) (do
                    env <- requestEnvironment server args chosen
                    out <- runner server env args mfile input
                    _ <- evaluate (length out)
                    return out))
        return $ case result of
          Left e -> answer 500 "text/plain" ("error: " ++ show (e :: SomeException) ++ "\n")
          Right Nothing -> answer 503 "text/plain" ("time limit of " ++ show seconds ++ " seconds exceeded\n")
          Right (Just out) -> answer 200 (if elem "-to-html-doc" args then "text/html" else "text/plain") out

answer :: Int -> String -> String -> Response
answer code typ body =
  Response code [contentType (typ ++ "; charset=utf-8"), noCache] (UTF8.encodeString body)
