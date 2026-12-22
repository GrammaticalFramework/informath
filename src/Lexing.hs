module Lexing (lextex, unlextex, indexTex) where

import Data.Char (isAlpha,isSpace,toUpper,toLower)
import Data.List (isPrefixOf)

lextex :: String -> String
lextex = unwords . itemizeTokens . lexMixed (const False) . stopAfterItems

-- A sentence that ends with a bullet list has its full stop after the list in
-- the grammar (MathExtensions.AllItemsProp etc.), but not in the text.
stopAfterItems :: String -> String
stopAfterItems s = case s of
  _ | endItemize `isPrefixOf` s ->
        let rest = drop (length endItemize) s
        in endItemize ++ (case dropWhile isSpace rest of
             c:_ | isPunct c -> ""
             _ -> ".") ++ stopAfterItems rest
  c:cs -> c : stopAfterItems cs
  [] -> []

noStopAfterItems :: String -> String
noStopAfterItems s = case s of
  _ | (endItemize ++ ".") `isPrefixOf` s -> endItemize ++ noStopAfterItems (drop (length endItemize + 1) s)
  c:cs -> c : noStopAfterItems cs
  [] -> []

endItemize :: String
endItemize = "\\end{itemize}"

-- \begin{itemize} and \end{itemize} are single tokens in the grammar
itemizeTokens :: [String] -> [String]
itemizeTokens ws = case ws of
  b:"{":"itemize":"}":rest | elem b ["\\begin", "\\end"] -> (b ++ "{itemize}") : itemizeTokens rest
  w:rest -> w : itemizeTokens rest
  [] -> []


-- from GF.Text.Lexing in gf-core
unlextex :: String -> String
unlextex = noStopAfterItems . dropWhile isSpace . unlexMixed (const False) . words


-- in a (tokenized) string, replace $ s $ with \INDEXEDTERM{ i } and tindex !! i = $ s $
indexTex :: String -> (String, [String])
indexTex = massage . ind [] [] . map unwords . chop . words where

  massage (ss, tss) = (unwords (reverse ss), map unwords (reverse tss))

  ind :: [[String]] -> [String] -> [String] -> ([String], [[String]])
  ind ts ss cs = case cs of
    d : ws : e : rest | isDollar d && isDollar e && length ws == 1 ->
      ind ts (e : ws : d : ss) rest
    d : ws : e : rest | isDollar d && isDollar e ->
      let
        trm = [d, ws, e]
        ix = indexedTerm (length ts)
      in ind (trm : ts) (ix : ss) rest
    t : rest -> ind ts (t : ss) rest
    _ -> (ss, ts)

  indexedTerm i = "\\INDEXEDTERM { " ++ show i ++ " }"

  isDollar s = elem s ["$", "$$"]

  chop :: [String] -> [[String]]
  chop ts = case break (flip elem ["$", "$$"]) ts of
    (s1@(_:_), d:s2) -> s1 : [d] : chop s2
    ([],  d:s2) -> [d] : chop s2
    (_, []) -> [ts]


-- here is the code copied from GF.Text.Lexing, should probably be pruned

-- * Mixed lexing

-- | LaTeX style lexer, with "math" environment using Code between $...$
lexMixed :: (String -> Bool) -> String -> [String]
lexMixed good = concat . alternate False [] where
  alternate env t s = case s of
    '$':'$':cs -> lex env (reverse t) : ["$$"] : alternate (not env) [] cs
    '$':cs -> lex env (reverse t) : ["$"] : alternate (not env) [] cs
    '\\':c:cs | elem c "()[]" -> lex env (reverse t) : [['\\',c]] : alternate (not env) [] cs
    c:cs -> alternate env (c:t) cs
    _ -> [lex env (reverse t)]
  lex env = if env then lexLatexCode else lexText good

unlexMixed :: (String -> Bool) -> [String] -> String
unlexMixed good = fixesAfterDollars . capitInit . concat . alternate False . concatMap splitSuffix . map compoundTok . bindTok where
  alternate env s = case s of
    _:_ -> case break (flip elem ["$","$$", "\\[","\\]","\\(","\\)"]) s of
      (t,[])  -> unlex env t : []
      (t,c:m) -> unlex env t : sep env c m : alternate (not env) m
    _ -> []
  -- a text segment keeps the case of its first letter, which unlexText
  -- capitalizes (German nouns after a formula: "seien $X$ und $Y$ Mengen")
  unlex env t = if env then unlexCode t else keepFirstCase t (unlexText t)
  keepFirstCase t u = case (t, u) of
    ((c:_):_, _:us) | isAlpha c -> c : us
    _ -> u
  sep env c m = case (m,env) of
    ([p]:_,True) | isPunct p -> c   -- closing $ glued to next punct 
    ((':':x:_):_,True) | isAlpha x -> c   -- closing $ glued to a case suffix: $n$:n
    (_,  True) -> c ++ " "   -- closing $ otherwise separated by space from what follows
    _ -> " " ++ c   -- put space before opening $

  -- a formula inflected by a suffix (Finnish $n$:n) has its closing $ bound to it
  splitSuffix w = case w of
    '$':':':x:_ | isAlpha x -> ["$", tail w]
    _ -> [w]

  fixesAfterDollars :: String -> String --- ugly hack instead of trying to find the root of a problem
  fixesAfterDollars s = case s of
    '$':'$':'.':cs -> '.':'$':'$': fixesAfterDollars cs 
    '$':'$':',':cs -> ',':'$':'$': fixesAfterDollars cs 
    '$':'.':' ':c:cs -> '$':'.':' ': toUpper c : fixesAfterDollars cs
    c:cs -> c : fixesAfterDollars cs
    _ -> s


-- * Additional lexing uitilties

-- | Capitalize first letter
capitInit :: [Char] -> [Char]
capitInit s = case s of
  c:cs -> toUpper c : cs
  _ -> s

-- | Uncapitalize first letter
uncapitInit :: ([Char] -> Bool) -> [Char] -> [Char]
uncapitInit good s = 
  case s of
    c:cs | not (good s) -> toLower c : cs
    _                   -> s

-- | Unquote each string wrapped in double quotes
unquote :: [[Char]] -> [[Char]]
unquote = map unq where 
  unq s = case s of
    '"':cs@(_:_) | last cs == '"' -> init cs
    _ -> s

isPunct :: Char -> Bool
isPunct = flip elem ".?!,:;"
isMajorPunct :: Char -> Bool
isMajorPunct = flip elem ".?!"
isMinorPunct :: Char -> Bool
isMinorPunct = flip elem ",:;"
isParen :: Char -> Bool
isParen = flip elem "()[]{}"
isOpening :: Char -> Bool
isOpening = flip elem "([{"
isClosing :: Char -> Bool
isClosing = flip elem ")]}"
isSpecial :: Char -> Bool
isSpecial = flip elem "%&/#\""


unlexCode :: [String] -> String
unlexCode s = case s of
  w:[] -> w
  [c]:cs | isParen c -> [c] ++ unlexCode cs
  w:cs@([c]:_) | isClosing c -> w ++ unlexCode cs
  w:ws -> w ++ " " ++ unlexCode ws
  _ -> []


-- * Text lexing
-- | Text lexing with standard word capitalization of the first word of every sentence
lexText :: (String -> Bool) -> String -> [String]
lexText good = lexText' (uncapitInit good)

-- | Text lexing with custom treatment of the first word of every sentence.
lexText' :: (String->String) -> String -> [String]
lexText' uncap1 = uncap . lext where
  lext s = case s of
    c:cs | isMajorPunct c -> [c] : uncap (lext cs)
    c:cs | isMinorPunct c -> [c] : lext cs
    c:cs | isParen c      -> [c] : lext cs
    c:cs | isSpecial c    -> [c] : lext cs
    c:cs | isSpace c      ->       lext cs
    _:_ -> let (w,cs) = break (\x -> isSpace x || isPunct x || isParen x || isSpecial x) s in elide w ++ lext cs
    _ -> [s]
  -- French elision: l'action -> l' &+ action, as the French grammar binds them
  elide w = case break (== '\'') w of
    (p, '\'':r@(_:_)) | map toLower p `elem` elisionPrefixes -> [p ++ "'", "&+", r]
    _ -> [w]
  elisionPrefixes = words "l d qu n s j c m t jusqu lorsqu puisqu quoiqu"
  uncap s = case s of
    w:ws -> uncap1 w:ws
    _ -> s

unlexText :: [String] -> String
unlexText = capitInit . unlext where
  unlext s = case s of
    w:[] -> w
    w:[c]:[] | isPunct c -> w ++ [c]
    w:[c]:cs | isMajorPunct c -> w ++ [c] ++ " " ++ capitInit (unlext cs)
    w:[c]:cs | isMinorPunct c -> w ++ [c] ++ " " ++ unlext cs
    w:[c]:cs | isOpening    c -> w ++ " " ++ [c] ++ unlext cs
    w:[c]:cs | isClosing    c -> w ++ [c] ++ " " ++ unlext cs
    w:ws -> w ++ " " ++ unlext ws
    _ -> []

-- | Bind tokens separated by Prelude.BIND, i.e. &+
bindTok :: [String] -> [String]
bindTok ws_arg = case ws_arg of
               w1:"&+":w2:ws -> bindTok ((w1++w2):ws)
               "&+":ws       -> bindTok ws
               "&|":(c:cs):ws-> bindTok ((toUpper c:cs) : ws)
               "&|":ws       -> bindTok ws
               w:ws          -> w:bindTok ws
               []            -> []

-- | German compounds (UtilitiesGer.compoundCN), whose parts are joined by &@:
-- the second part uncapitalized, and a linking s after -ung, -ion, -tät, -heit,
-- -keit and -schaft (Stabilisator&@Äquivalenz, Funktion&@Raum: Stabilisatoräquivalenz,
-- Funktionsraum).
compoundTok :: String -> String
compoundTok = go [] where
  go acc s = case s of
    '&':'@':c:cs -> go (toLower c : linking acc) cs
    c:cs         -> go (c : acc) cs
    []           -> reverse acc
  linking racc = if any (`isPrefixOf` racc) (map reverse ["ung","ion","tät","heit","keit","schaft"])
                 then 's' : racc else racc

-- * Code lexing

-- | Haskell lexer, usable for much code
lexCode :: String -> [String]
lexCode ss = case lex ss of
  [(w@(_:_),ws)] -> w : lexCode ws
  _ -> []
  
-- | LaTeX lexer in the math mode: \ should not be separated from the next word

lexLatexCode :: String -> [String]
lexLatexCode = braceScripts . restoreBackslash . lexCode where --- quick hack: postprocess Haskell's lex
  restoreBackslash ws = case ws of
    "\\":w:ww -> ("\\" ++ w) : restoreBackslash ww
    w:ww -> w:restoreBackslash ww
    _ -> ws
  -- a superscript or subscript without braces is one token, as in LaTeX, and the
  -- grammar has it in braces: x ^ 2 is x ^ { 2 }, a _ n is a _ { n } (only a name,
  -- a number or a command: not the #k of symbol table entries)
  braceScripts ws = case ws of
    s:w:ww | elem s ["^", "_"] && simple w -> s : "{" : w : "}" : braceScripts ww
    w:ww -> w : braceScripts ww
    [] -> []
  simple w = case w of
    '\\':c:_ -> isAlpha c
    c:_ -> isAlpha c || elem c "0123456789"
    [] -> False

