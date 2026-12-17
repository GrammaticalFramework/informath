{-# LANGUAGE PatternSynonyms, GADTs #-}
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
--                     list of names in the menu, used instead of the default tables like -symboltables)
--                     and entries (symbol table lines, added after them, if they can all be parsed);
--                     the same as GET /run?args=...&format=...&input=...
--   GET  /base-module?name=...   the text of a base module of the menu (-base-menu, default share/*.dk);
--                     requests choose base modules with the field base (like -base), and
--                     the field basetext adds Dedukti of their own to the base (the lemmas
--                     of proofs, for -proof-text)
--   GET  /symboltables?tables=...&q=...
--                     the lines of the named tables (default: all in the menu) that contain q
--                     (case ignored; all lines if q is empty), at most 1000, in JSON
--   POST /check-entries   form fields entries, symboltables, format, input: the entries parsed one
--                     by one, and the table checked against the input if it is Dedukti
--
-- The flags that build the environment (-base, -grammar, -symboltables, ...)
-- are given when the server is started, except -from-lang, whose morphology is
-- built when it is first asked for; flags that read or write files or
-- that run other programs on files (-from-formalism, -export-dir, -loop) are
-- not allowed in requests; but Agda, Lean and Rocq source text can be sent
-- (formats agda, lean, v), which is exported as with -from-formalism, if it
-- passes the check of FormalismFilter. Only requests from the server's own
-- page are accepted (the Host and Origin headers), so that another web page
-- open in the browser cannot send any. The symbol tables of a request are chosen from a menu
-- given when the server is started (-symboltable-menu, default the tables in share/),
-- and each combination is built when it is first asked for.

module InformathServer (informathServer, serverHelp) where

import Environment
import InformathAPI (readEnv, envWithFlags, fullGrammarFile, engGrammarFile, constantTableFile, informathRootVar,
                     mkLanguage, reachableGFFunctions, readGFGrammar, freshExportDir)
import FormalismFilter (checkFormalismSource)
import BuildConstantTable (SymbolTable, buildSymbolTable, backConstantTable, constantTable, builtinSet, macroTable,
                           tryParseConstantTableEntry, symbolTableErrors, deduktiFunctions)
import Dedukti.PrintDedukti (printTree)
import InformathAPI (parseDeduktiModuleErrorFree, parseDeduktiModule, baseConstantFile, unknownWordsInTex,
                     exportFromFormalism, readDeduktiModule, fromFormalismConversion)
import Dedukti.AbsDedukti
import Dedukti.ErrM (pattern Ok, pattern Bad)

import Network.Shed.Httpd
import Network.URI (uriPath, uriQuery)
import Network.Socket (tupleToHostAddress)
import qualified Codec.Binary.UTF8.String as UTF8

import Control.Exception (SomeException, try, evaluate, finally)
import System.Timeout (timeout)
import System.Environment (getEnv)
import System.IO (hPutStrLn, stderr, openBinaryFile, IOMode(..), hGetContents, hClose)
import System.FilePath ((</>))
import Control.Concurrent (threadDelay)
import Control.Monad (forever)
import Data.List (isPrefixOf, isInfixOf, isSuffixOf, nub, intercalate, stripPrefix)
import Data.Char (toLower, isSpace, isLower, isUpper, isAlphaNum)
import Data.IORef
import System.Directory (listDirectory, removeDirectoryRecursive)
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
  just "-symboltable-menu=<file.dkgf>+" "with -server, the symbol tables that requests can choose, default those in share/ (and those of -symboltables or -add-symboltables, the default choice)",
  just "-base-menu=<file.dk>+" "with -server, the base modules that requests can choose, default those in share/ (and those of -base, the default choice)",
  just "-public-url=<url>+" "with -server, the addresses (e.g. https://informath.example.org) at which a proxy serves the page, whose requests are accepted too",
  just "-formalisms=<name>+" "with -server, the formalisms whose source can be sent (agda, lean, rocq, none), default all",
  just "-max-jobs=<int>" "with -server, how many translations at most at a time; more are refused with 503, default 4",
  just "-max-input=<int>" "with -server, the largest request in characters; larger are refused with 413, default 1000000"
  ]
 where
   just opt expl = concat ["  ", opt, replicate (28 - length opt) ' ', expl]

-- | The flags that cannot be given in a request: those that build the
-- environment, those of the server itself, and those that use files.
fixedFlags :: [String]
fixedFlags = words
  "-base -symboltables -add-symboltables -grammar -symboltable-lang -check-constant-table \
  \-server -port -timeout -symboltable-menu -base-menu -from-formalism -export-dir -loop -help \
  \-public-url -formalisms -max-jobs -max-input"

-- | A symbol table of the menu: its name (the file name), path, and lines.
data MenuTable = MenuTable { tableName :: String, tablePath :: FilePath, tableLines :: [String] }

-- | A base module of the menu: its name (the file name), path, text, and its
-- judgements, parsed when first used.
data MenuBase = MenuBase { baseName :: String, basePath :: FilePath, baseText :: String, baseJmts :: [Jmt] }

type Runner = Env -> [String] -> Maybe (FilePath, String) -> String -> IO String

-- | -from-formalism: with a function that makes the environment from the symbol
-- tables of the export and the flags, the formalism, the source file, the flags.
type FormalismRunner = ([FilePath] -> [String] -> IO Env) -> String -> FilePath -> [String] -> IO String

-- | The help text, a function that adjusts the flags (as main does), the functions
-- that run a request and a request of a formalism, and the command line flags.
informathServer :: [String] -> ([String] -> [String]) -> Runner -> FormalismRunner -> [String] -> IO ()
informathServer help adjustArgs run runFormalism args0 = do
  root <- getEnv informathRootVar
  -- the full grammar, unless another one is given, so that all its languages can be asked for
  let args = [a | a <- args0, not (any (`isPrefixOf` a) (words serverOnlyFlags))] ++
             ["-grammar=" ++ root </> fullGrammarFile | not (flagHasValue "-grammar" args0)]
      port = read (argValue "-port" "8080" args0) :: Int
      seconds = read (argValue "-timeout" "60" args0) :: Int
      jobLimit = read (argValue "-max-jobs" "4" args0) :: Int
      inputLimit = read (argValue "-max-input" "1000000" args0) :: Int
      -- (the scheme and host[:port] of each url, without a path)
      publics = [takeWhile (/= '/') rest | u <- argValues "-public-url" "" args0, not (null u),
                                           let (scheme, rest0) = break (== ':') u, elem scheme ["http", "https"],
                                           Just rest <- [stripPrefix "://" rest0]]
      origins = [u' | u <- argValues "-public-url" "" args0, not (null u), let u' = reverse (dropWhile (== '/') (reverse u)),
                      any (`isPrefixOf` u') ["http://", "https://"]]
      formalisms = if flagHasValue "-formalisms" args0
                   then [f | f <- argValues "-formalisms" "" args0, f /= "none"] else ["agda", "lean", "rocq"]
      -- the default tables, as in readEnv
      defaults = if flagHasValue "-add-symboltables" args
                 then (root </> constantTableFile) : argValues "-add-symboltables" "" args
                 else argValues "-symboltables" (root </> constantTableFile) args
  sequence_ [error ("-formalisms: not one of agda, lean, rocq, none: " ++ f) | f <- formalisms, notElem f ["agda", "lean", "rocq"]]
  sequence_ [error ("-public-url: not http(s)://host[:port]: " ++ u) | u <- argValues "-public-url" "" args0,
                                                                     not (null u), notElem u (map (++ "/") origins ++ origins)]
  jobCounter <- newIORef 0
  shared <- fmap (map (\f -> root </> "share" </> f) . filter (".dkgf" `isSuffixOf'`)) (listDirectory (root </> "share"))
  -- the same file only once, however its path is written
  menuFiles <- fmap nub (mapM canonicalizePath (defaults ++ (if flagHasValue "-symboltable-menu" args0
                                                             then argValues "-symboltable-menu" "" args0 else shared)))
  menu <- mapM (\f -> do
                  ls <- readFile f
                  _ <- evaluate (length ls)
                  return (MenuTable (takeName f) f (lines ls))) menuFiles
  -- the base modules in the same way, those of -base the default choice
  let baseDefaults = argValues "-base" (root </> baseConstantFile) args
  sharedDk <- fmap (map (\f -> root </> "share" </> f) . filter (".dk" `isSuffixOf'`)) (listDirectory (root </> "share"))
  baseFiles <- fmap nub (mapM canonicalizePath (baseDefaults ++ (if flagHasValue "-base-menu" args0
                                                                 then argValues "-base-menu" "" args0 else sharedDk)))
  bases <- mapM (\f -> do
                   t <- readFile f
                   _ <- evaluate (length t)
                   return (MenuBase (takeName f) f t (moduleJmts (parseDeduktiModule t)))) baseFiles
  sequence_ [case [n | n <- nub names, length (filter (== n) names) > 1] of
               ns@(_:_) -> error (flag ++ ": the same file name twice: " ++ unwords ns)
               _ -> return ()
            | (flag, names) <- [("-symboltable-menu", map tableName menu), ("-base-menu", map baseName bases)]]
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
      -- the environment of a request: its flags, its tables, and the lines of
      -- more tables (of an export, typed in on the page), not kept
      requestEnv fs chosen extra = do
        let env1 = envWithFlags env (adjustArgs fs ++ args)
            env2 = if flagHasValue "-from-lang" fs
                   then let l = mkLanguage gr (argValue "-from-lang" english fs)
                        in env1 {fromLang = l, morpho = morphos M.! l}
                   else env1
            chosen' = if null chosen then defaultNames else chosen
            withTable st = env2 {symbolTable = st, reachableFunctions = reachableGFFunctions (backConstantTable st)}
        if not (null extra) then
          return $ withTable (buildSymbolTable gr (symbolTableLang env)
                     (concat [tableLines t | t <- menu, elem (tableName t) chosen'] ++ extra))
        else if chosen' == defaultNames then return env2
        else fmap withTable (tableOf chosen')
      server = ServerState root port help allowed seconds menu defaultNames bases (map takeName baseDefaults)
                 env requestEnv run runFormalism warnings publics origins formalisms jobLimit jobCounter inputLimit
  _ <- initServerBind port (tupleToHostAddress (127, 0, 0, 1)) (handle server)
  hPutStrLn stderr ("RunInformath server at http://localhost:" ++ show port ++ "/")
  forever (threadDelay 1000000000)
 where
  takeName = reverse . takeWhile (/= '/') . reverse
  isSuffixOf' = isSuffixOf

data ServerState = ServerState {
  serverRoot :: FilePath,
  serverPort :: Int,
  serverHelpText :: [String],
  allowedFlags :: [String],
  timeLimit :: Int,
  tableMenu :: [MenuTable],
  defaultTables :: [String],
  baseMenu :: [MenuBase],
  defaultBases :: [String],
  startEnv :: Env,
  requestEnvironment :: [String] -> [String] -> [FilePath] -> IO Env,
  runner :: Runner,
  formalismRunner :: FormalismRunner,
  serverWarnings :: [String],
  publicHosts :: [String],
  publicOrigins :: [String],
  formalismsAllowed :: [String],
  maxJobs :: Int,
  runningJobs :: IORef Int,
  maxInput :: Int
  }

-- | The flags of the server itself, given at its start only.
serverOnlyFlags :: String
serverOnlyFlags = "-port -timeout -symboltable-menu -base-menu -public-url -formalisms -max-jobs -max-input"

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

-- | For a tooltip: the comment lines at the beginning of the table (# lines), the
-- numbers of its entries and directives (#HIDE, #MACRO, ...), and its path.
tableDescription :: MenuTable -> String
tableDescription t = unlines $
  [dropWhile (== ' ') (drop 1 l) | l <- takeWhile isComment (dropWhile blank (tableLines t))] ++
  [show entries ++ " entries" ++ (if directives > 0 then ", " ++ show directives ++ " directives (" ++
                                  unwords (nub [takeWhile (/= ' ') l | l <- ls, isDirective l]) ++ ")" else ""),
   tablePath t]
 where
  ls = tableLines t
  blank = all (== ' ')
  isComment l = take 1 l == "#" && not (isDirective l)
  -- a directive is # followed by a capital letter: #HIDE, #MACRO, #SEMANTICS, ...
  isDirective l = case l of
    '#' : c : _ -> c >= 'A' && c <= 'Z'
    _ -> False
  entries = length [l | l <- ls, not (blank l), take 1 l /= "#", " : " `isInfixOf` l || ":" `isInfixOf` l]
  directives = length (filter isDirective ls)

moduleJmts :: Module -> [Jmt]
moduleJmts (MJmts jmts) = jmts

-- | A file of KaTeX: katex.min.js, katex.min.css, fonts/<name>.woff2, nothing else.
katexFile :: String -> Maybe FilePath
katexFile p = case stripPrefix "/katex/" p of
  Just f | elem f ["katex.min.js", "katex.min.css"] -> Just f
  Just f | Just font <- stripPrefix "fonts/" f, ".woff2" `isSuffixOf` font,
           all (\c -> isAlphaNum c || elem c "_-.") font, not (".." `isInfixOf` font) -> Just f
  _ -> Nothing

katexType :: FilePath -> String
katexType f
  | ".js" `isSuffixOf` f = "application/javascript"
  | ".css" `isSuffixOf` f = "text/css"
  | otherwise = "font/woff2"

-- | The bytes of a file, as the characters of a response body.
readBinary :: FilePath -> IO String
readBinary f = do
  h <- openBinaryFile f ReadMode
  s <- hGetContents h
  _ <- evaluate (length s)
  hClose h
  return s

-- | The words of a constant's name: its last part (after __), split at _ and
-- before capitals (minFac: min fac), in lower case, without primes (IsSquare').
nameWords :: String -> [String]
nameWords name = words (map toLower (split (filter (/= '\'') (lastPart name))))
 where
  lastPart s = case breakOn "__" s of
    (_, Just rest) -> lastPart rest
    (a, Nothing) -> a
  breakOn sep s = case s of
    [] -> ([], Nothing)
    _ | sep `isPrefixOf` s -> ([], Just (drop (length sep) s))
    c : rest -> let (a, b) = breakOn sep rest in (c : a, b)
  split s = case s of
    a : b : rest | isLower a && isUpper b -> a : ' ' : split (b : rest)
    '_' : rest -> ' ' : split rest
    c : rest -> c : split rest
    [] -> []

-- | For a tooltip: the comment at the beginning of the module, the number of its
-- declarations (lines that start with a name and a colon), and its path.
baseDescription :: MenuBase -> String
baseDescription b = unlines $
  take 8 (map (dropWhile isSpace) (filter (not . all isSpace) (lines comment))) ++
  [show (length [l | l <- lines (baseText b), (w : ":" : _) <- [words l], take 2 w /= "(;"]) ++ " declarations",
   basePath b]
 where
  -- the first (; ... ;) comment, if the text starts with it
  comment = case dropWhile isSpace (baseText b) of
    '(' : ';' : rest -> go rest
    _ -> ""
  go t = case t of
    ';' : ')' : _ -> ""
    c : rest -> c : go rest
    [] -> ""

validFlags :: [String] -> [String]
validFlags help = [takeWhile (/= '=') o | o@('-':_) : _ <- map words help]

-- | Any error in answering a request is an answer with status 500.
handle :: ServerState -> Request -> IO Response
handle server req = do
  r <- try (handleRequest server req >>= \resp -> evaluate (length (resBody resp)) >> return resp)
  case r of
    Right resp -> return resp
    Left e -> do
      hPutStrLn stderr ("error: " ++ show (e :: SomeException))
      return (answer 500 "text/plain" (errorMessage e))

handleRequest :: ServerState -> Request -> IO Response
handleRequest server req = do
  hPutStrLn stderr (reqMethod req ++ " " ++ path ++ " " ++ take 200 (show [(k, v) | (k, v) <- params, k /= "input"]))
  case (reqMethod req, path) of
    _ | not ownPage -> return (answer 403 "text/plain" "only requests from the server's own page are accepted\n")
    _ | length (reqBody req) + length (show (reqURI req)) > maxInput server ->
      return (answer 413 "text/plain" ("the request is too large: at most " ++ show (maxInput server) ++ " characters\n"))
    ("GET", p) | elem p ["/", "/index.html"] -> do
      page <- readFile (serverRoot server </> "web" </> "index.html")
      return (answer 200 "text/html" page)
    ("GET", "/help") -> return (answer 200 "text/plain" (unlines (serverHelpText server)))
    -- KaTeX (web/katex/, see its README), for the formulas of the page: its files only
    ("GET", p) | Just file <- katexFile p -> do
      body <- readBinary (serverRoot server </> "web" </> "katex" </> file)
      return (Response 200 [contentType (katexType file), addCache 86400] body)
    (m, "/macros") | elem m ["GET", "POST"] -> withJob (withTables macrosRequest)
    ("GET", "/info") -> return (answer 200 "application/json" info)
    ("GET", "/symboltables") -> withTables (\chosen -> return (answer 200 "application/json" (search chosen)))
    ("GET", "/base-module") -> return $ case [b | b <- baseMenu server, baseName b == param "name"] of
      b : _ -> answer 200 "text/plain" (baseText b)
      [] -> answer 404 "text/plain" ("not in the base module menu: " ++ param "name" ++ "\n")
    (m, "/check-entries") | elem m ["GET", "POST"] -> withJob (withTables checkRequest)
    (m, "/draft-entries") | elem m ["GET", "POST"] -> withJob (withTables draftRequest)
    (m, "/run") | elem m ["GET", "POST"] -> withJob (withTables runRequest)
    _ -> return (answer 404 "text/plain" ("not found: " ++ reqMethod req ++ " " ++ path ++ "\n"))
 where
  path = uriPath (reqURI req)
  -- the Host (if given) must be the server itself, against DNS rebinding, and the
  -- Origin (which browsers give with a POST) its own page, against other pages
  ownHosts = [h ++ ":" ++ show (serverPort server) | h <- ["localhost", "127.0.0.1"]]
  -- a translation only if fewer than -max-jobs are running
  withJob k = do
    ok <- atomicModifyIORef' (runningJobs server) (\n -> if n < maxJobs server then (n + 1, True) else (n, False))
    if not ok then return (answer 503 "text/plain" "the server is busy: try again in a moment\n")
    else k `finally` atomicModifyIORef' (runningJobs server) (\n -> (n - 1, ()))
  -- (httpd-shed leaves the \r of the line in the value)
  header h = lookup h [(map toLower k, trim v) | (k, v) <- reqHeaders req]
  trim = reverse . dropWhile (`elem` " \r\t") . reverse . dropWhile (== ' ')
  -- and Sec-Fetch-Site, which browsers give with every request, also with the
  -- GETs that another page can make without an Origin (links, images): "none"
  -- is a URL typed in the address bar
  ownPage = maybe True (`elem` (ownHosts ++ publicHosts server)) (header "host") &&
            maybe True (`elem` (["http://" ++ h | h <- ownHosts] ++ publicOrigins server)) (header "origin") &&
            maybe True (`elem` ["same-origin", "none"]) (header "sec-fetch-site")
  params = formArguments (drop 1 (uriQuery (reqURI req))) ++
           (if reqMethod req == "POST" then formArguments (reqBody req) else [])
  -- a + is a space in form encoding, which queryToArguments leaves as it is
  -- (its unEscapeString decodes the UTF-8 of %-escapes)
  formArguments s = queryToArguments (map (\c -> if c == '+' then ' ' else c) s)
  param k = maybe "" id (lookup k params)
  allowed = allowedFlags server
  menu = tableMenu server
  info = encode (toJSObject [
    ("languages", showJSON [drop (length informathPrefix) (showLanguage l) | l <- languages (grammar (startEnv server))]),
    ("flags", showJSON allowed),
    ("symboltables", showJSON [toJSObject [("name", showJSON (tableName t)), ("lines", showJSON (length (tableLines t))),
                                           ("default", showJSON (elem (tableName t) (defaultTables server))),
                                           ("description", showJSON (tableDescription t)),
                                           ("path", showJSON (tablePath t))] | t <- menu]),
    ("basemodules", showJSON [toJSObject [("name", showJSON (baseName b)), ("lines", showJSON (length (lines (baseText b)))),
                                          ("default", showJSON (elem (baseName b) (defaultBases server))),
                                          ("description", showJSON (baseDescription b)),
                                          ("path", showJSON (basePath b))] | b <- baseMenu server]),
    ("timeout", showJSON (timeLimit server)),
    ("formalisms", showJSON (formalismsAllowed server)),
    ("warnings", showJSON (serverWarnings server))])

  -- the chosen tables (in the order of the menu), or an error if some are not in the menu;
  -- the same for the chosen base modules
  withTables k = do
    let chosen = filter (not . null) (split (param "symboltables" ++ param "tables"))
        unknown = [c | c <- chosen, notElem c (map tableName menu)]
        unknownBases = [c | c <- chosenBases, notElem c (map baseName (baseMenu server))]
    if not (null unknown) then return (answer 400 "text/plain" ("not in the symbol table menu: " ++ unwords unknown ++
                                           "\nthe menu: " ++ unwords (map tableName menu) ++ "\n"))
    else if not (null unknownBases) then return (answer 400 "text/plain" ("not in the base module menu: " ++
                                           unwords unknownBases ++ "\nthe menu: " ++ unwords (map baseName (baseMenu server)) ++ "\n"))
    else k [tableName t | t <- menu, elem (tableName t) chosen]
  chosenBases = filter (not . null) (split (param "base"))
  -- the environment of the request, with the chosen base modules (in the order of the menu)
  -- and the Dedukti of the field basetext added to it
  reqEnv fs chosen extra = do
    env0 <- requestEnvironment server fs chosen extra
    let env = if null chosenBases || chosenBases == defaultBases server then env0
          else env0 {baseConstantModule = MJmts (concat [baseJmts b | b <- baseMenu server, elem (baseName b) chosenBases])}
        extraBase = filter (/= '\r') (param "basetext")
    if all isSpace extraBase then return env else
      case parseDeduktiModuleErrorFree extraBase of
        Nothing -> ioError (userError "the Dedukti of basetext cannot be parsed")
        Just (MJmts more) -> let MJmts base = baseConstantModule env
                             in return env {baseConstantModule = MJmts (base ++ more)}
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

  -- the symbol table entries typed in on the page, added after the chosen tables
  entries = lines (filter (/= '\r') (param "entries"))

  -- each entry line parsed: Nothing if it is all right, else the error
  entryResults = do
    let env = startEnv server
    rs <- sequence [do r <- try (evaluate (case tryParseConstantTableEntry (grammar env) (symbolTableLang env) l of
                                    Ok _ -> Nothing
                                    Bad m -> Just m))
                       let r' = either (\e -> Just (errorMessage e)) id r
                       _ <- evaluate (maybe 0 length r')
                       return (i, l, r')
                   | (i, l) <- zip [1 :: Int ..] entries, not (all isSpace l), take 1 l /= "#"]
    return rs
  entryReport rs = [unwords ["line", show i, maybe "OK:" (const "BAD:") r, l] ++ maybe "" (\m -> "\n    " ++ m) r |
                    (i, l, r) <- rs]

  -- POST /check-entries: the entries parsed one by one, and if all are all right, the whole
  -- table checked against the Dedukti input (if it is Dedukti), as with RunInformath <file>.dkgf
  checkRequest chosen = do
    rs <- entryResults
    let bad = [r | (_, _, Just r) <- rs]
        report = entryReport rs
    if null rs then return (answer 200 "text/plain" "no entries\n")
    else if not (null bad) then
      return (answer 200 "text/plain" (unlines (report ++ ["", show (length bad) ++ " of " ++ show (length rs) ++
                                                         " entries cannot be parsed with the grammar."])))
    else do
      checked <- try (do
        env <- reqEnv [] chosen entries
        _ <- evaluate (M.size (constantTable (symbolTable env)))
        let consistency = case (param "format", parseDeduktiModuleErrorFree (param "input")) of
              -- (a constant whose type is a Proof is a theorem, whose name is only a label)
              ("dk", Just mo) ->
                 let theorems = [printTree c | (c, (_, res)) <- deduktiFunctions mo, "Proof" `isPrefixOf` printTree res]
                 in [case words m of
                       "MISSING" : "IN" : "TABLE:" : c -> "no entry for " ++ unwords c ++ " (its name is shown as it is)"
                       _ -> m
                    | m <- symbolTableErrors mo (grammar env) (symbolTable env),
                      case words m of
                        "MISSING" : "IN" : "TABLE:" : c -> notElem (unwords c) theorems
                        _ -> True]
              ("dk", Nothing) -> ["(the Dedukti input cannot be parsed, so the entries are not checked against it)"]
              _ -> ["(with Dedukti input, the entries would also be checked against its declarations)"]
        _ <- evaluate (length (concat consistency))
        return consistency)
      return $ case checked of
        Left e -> answer 200 "text/plain" (unlines (report ++ ["", "the table cannot be built: " ++ errorMessage e]))
        Right consistency -> answer 200 "text/plain" (unlines (report ++ ["", "All " ++ show (length rs) ++
                                " entries can be parsed. Against the Dedukti input:"] ++
                                (if null consistency then ["no problems"] else consistency)))

  -- POST /draft-entries: for Dedukti input, drafts of entries for the constants
  -- that have none in the chosen tables and entries (theorems excepted): the first
  -- phrase made of the constant's name and type that the grammar parses, else a
  -- comment to edit; for text input, the words that are not in the grammar
  draftRequest chosen
    | elem (param "format") formalismFormats =
        draftFormalismRequest chosen (param "format") (filter (/= '\r') (param "input"))
    | otherwise = do
    env <- reqEnv [] chosen entries
    let input = filter (/= '\r') (param "input")
        format = param "format"
    (drafts, notes) <- case format of
      f | elem f ["tex", "txt", "md"] -> do
        let ws = unknownWordsInTex env input
        _ <- evaluate (length ws)
        return ("", if null ws then "All words of the input are in the grammar."
                    else "Words of the input that are not in the grammar: " ++
                         unwords [w ++ (if k > 1 then " (" ++ show k ++ ")" else "") | (w, k) <- ws] ++
                         "\n(entries cannot add words; they map Dedukti constants to the words of the grammar)")
      "dk" -> case parseDeduktiModuleErrorFree input of
        Nothing -> return ("", "The Dedukti input cannot be parsed.")
        Just mo -> draftsFor env mo
      _ -> return ("", "Drafts are made for Dedukti, Agda, Lean and Rocq input; for text input, the words not in the grammar are listed.")
    return (draftAnswer drafts notes)

  draftAnswer drafts notes =
    answer 200 "application/json" (encode (toJSObject [("entries", showJSON drafts), ("notes", showJSON notes)]))

  -- for Agda, Lean and Rocq input: the drafts for its export to Dedukti, with
  -- the names as they are after the conversion (Agda's even: even_), and with
  -- the symbol tables that the export gives
  draftFormalismRequest chosen format input = withFormalismSource format input (\formalism dir file -> do
    (dk, tables) <- exportFromFormalism (serverRoot server) formalism file dir
    more <- mapM readFile tables
    env <- reqEnv [] chosen (concatMap lines more ++ entries)
    mo <- readDeduktiModule [dk]
    (drafts, notes) <- draftsFor env (fromFormalismConversion env formalism mo)
    return (draftAnswer drafts (notes ++ "\n(the constants as they are named in the export to Dedukti)")))

  -- the drafts for the constants of a module without entries, and a note about them
  draftsFor env mo = do
    let st = symbolTable env
        missing = [(c, typ) | (c, typ@(_, res)) <- deduktiFunctions mo,
                              M.notMember c (constantTable st), S.notMember c (builtinSet st),
                              not ("Proof" `isPrefixOf` printTree res)]
    ds <- mapM (draftEntry env) missing
    let ok = length [() | (True, _) <- ds]
    return (unlines (map snd ds),
            if null missing then "All constants of the input (theorems excepted) have entries."
            else show (length missing) ++ " constants without entries: " ++ show ok ++
                 " drafts can be parsed, " ++ show (length missing - ok) ++
                 " are comments to edit (# lines). Edit the drafts and Check them.")

  -- a draft: whether it can be parsed, and its lines (the type of the constant as a comment, then the entry)
  draftEntry env (c, (hypos, res)) = do
    let name = printTree c
        n = length hypos
        -- (isTriangular: triangular)
        phrase = unwords (case nameWords name of
                            w : ws@(_ : _) | elem w ["is", "has"] -> ws
                            ws -> ws)
        resS = printTree res
        args k = case k of
          1 -> "#1"
          _ -> intercalate ", " ["#" ++ show i | i <- [1 .. k - 1]] ++ " and #" ++ show k
        candidates
          | resS == "Prop" = case n of
              0 -> [phrase]
              1 -> ["#1 is " ++ phrase, "#1 is a " ++ phrase, "#1 " ++ phrase ++ "s"]
              2 -> ["#1 and #2 are " ++ phrase, "#1 is " ++ phrase ++ " to #2", "#1 " ++ phrase ++ "s #2", "#1 " ++ phrase ++ " #2",
                    "#1 is a " ++ phrase ++ " of #2"]
              k -> [args k ++ " are " ++ phrase]
          | "Elem" `isPrefixOf` resS = case n of
              0 -> [phrase, "the " ++ phrase]
              k -> ["the " ++ phrase ++ " of " ++ args k]
          | elem resS ["Set", "Type"] = case n of
              0 -> [phrase]
              k -> [phrase ++ " of " ++ args k, "the " ++ phrase ++ " of " ++ args k]
          | otherwise = []
        entryLine cand = name ++ " : \"" ++ cand ++ "\""
        typeComment = "# " ++ name ++ " : " ++ intercalate " -> " (map printTree hypos ++ [resS])
    parsed <- mapM (\cand -> do
                     r <- try (evaluate (case tryParseConstantTableEntry (grammar env) (symbolTableLang env) (entryLine cand) of
                                           Ok _ -> True
                                           Bad _ -> False))
                     return (cand, either (\e -> const False (e :: SomeException)) id r)) candidates
    return $ case [cand | (cand, True) <- parsed] of
      cand : _ -> (True, typeComment ++ "\n" ++ entryLine cand)
      [] -> (False, typeComment ++ "\n# " ++ entryLine (if null candidates then "..." else head candidates) ++
                    "   <- edit: the grammar cannot parse this")

  -- /macros: the LaTeX macros of the chosen tables and entries, for KaTeX, in JSON
  macrosRequest chosen = do
    env <- reqEnv [] chosen entries
    let ms = M.assocs (macroTable (symbolTable env))
    _ <- evaluate (length (show ms))
    return (answer 200 "application/json" (encode (toJSObject [(c, showJSON d) | (c, (_, d)) <- ms])))

  runRequest chosen = do
    rs <- if null entries then return [] else entryResults
    if any (\(_, _, r) -> r /= Nothing) rs
      then return (answer 400 "text/plain" (unlines ("the symbol table entries cannot all be parsed:" : entryReport rs)))
      else runRequest' chosen

  runRequest' chosen = do
    let args = words (param "args")
        bad = [a | a <- args, not ("-" `isPrefixOf` a) || notElem (takeWhile (/= '=') a) allowed]
        format = filter (/= '.') (param "format")
        input = filter (/= '\r') (param "input")
        mfile = if elem format ["", "stdin"] then Nothing else Just ("input." ++ format, format)
        seconds = timeLimit server
    if not (null bad)
      then return (answer 400 "text/plain" ("not allowed in a request: " ++ unwords bad ++
                                           "\nallowed flags: " ++ unwords allowed ++ "\n"))
      else if elem format formalismFormats then runFormalismRequest chosen args format input
      else do
        result <- try (timeout (seconds * 1000000) (do
                    env <- reqEnv args chosen entries
                    out <- runner server env args mfile input
                    _ <- evaluate (length out)
                    return out))
        return $ case result of
          Left e -> answer 500 "text/plain" (errorMessage e)
          Right Nothing -> answer 503 "text/plain" ("time limit of " ++ show seconds ++ " seconds exceeded\n")
          Right (Just out) -> answer 200 (if elem "-to-html-doc" args then "text/html" else "text/plain") out

  formalismFormats = ["agda", "lean", "v"]

  -- Agda, Lean or Rocq source text: checked, written in a fresh directory, and
  -- exported and read as with -from-formalism; the directory is removed afterwards
  runFormalismRequest chosen args format input = withFormalismSource format input (\formalism dir file -> do
    let mkEnv tables fs = do
          more <- mapM readFile tables
          reqEnv fs chosen (concatMap lines more ++ entries)
    out <- formalismRunner server mkEnv formalism file (args ++ ["-export-dir=" ++ dir])
    return (answer 200 (if elem "-to-html-doc" args then "text/html" else "text/plain") out))

  -- the source text checked, written in a fresh directory, and given to k with the
  -- formalism, the directory and the file, within the time limit; the directory is
  -- removed afterwards
  withFormalismSource format input k = do
    let formalism = if format == "v" then "rocq" else format
        problems = checkFormalismSource formalism input
        seconds = timeLimit server
        -- an Agda file is named after its module
        agdaModule = case [m | l <- lines input, ["module", m, "where"] <- [words l]] of
          m : _ -> m
          [] -> "Input"
        name = if formalism == "agda" then agdaModule else "Input"
    -- (only by POST, which browsers always send with an Origin, while a GET can come
    -- from another page without one, if the browser does not give Sec-Fetch-Site)
    if notElem formalism (formalismsAllowed server) then
      return (answer 403 "text/plain" (formalism ++ " input is not accepted by this server\n"))
    else if reqMethod req /= "POST" then
      return (answer 405 "text/plain" "Agda, Lean and Rocq input can only be sent by POST\n")
    else if not (null problems) then
      return (answer 400 "text/plain" (unlines ("the input is refused, as exporting it could run programs:" : problems)))
    else if elem '.' name || elem '/' name then
      return (answer 400 "text/plain" ("use a module name without dots: " ++ name ++ "\n"))
    else do
      dir <- freshExportDir name
      let file = dir </> (name ++ "." ++ format)
      writeFile file input
      result <- try (timeout (seconds * 1000000) (do
                  r <- k formalism dir file
                  _ <- evaluate (length (resBody r))
                  return r)) `finally` removeDirectoryRecursive dir
      return $ case result of
        -- the messages of the export without the name of the temporary directory
        -- (on macOS, the temporary directory is also written under /private)
        Left e -> answer 500 "text/plain" (replace (dir ++ "/") "" (replace ("/private" ++ dir ++ "/") "" (errorMessage e)))
        Right Nothing -> answer 503 "text/plain" ("time limit of " ++ show seconds ++ " seconds exceeded\n")
        Right (Just r) -> r

replace :: String -> String -> String -> String
replace old new s = case s of
  [] -> []
  c : rest | old `isPrefixOf` s -> new ++ replace old new (drop (length old) s)
           | otherwise -> c : replace old new rest

-- | The message of an error, without the call stack of the Haskell code.
errorMessage :: SomeException -> String
errorMessage e = "error: " ++ unlines (takeWhile (not . ("CallStack (from" `isPrefixOf`)) (lines (show e)))

answer :: Int -> String -> String -> Response
answer code typ body =
  Response code [contentType (typ ++ "; charset=utf-8"), noCache] (UTF8.encodeString body)
