-- | A check of Agda, Lean and Rocq source text before the server exports it
-- (RunInformath -server, input formats agda, lean, v). Exporting a file
-- elaborates it, and elaboration can run programs: Lean's #eval or initialize,
-- Rocq's plugins (Declare ML Module) or file commands (Redirect, Extraction),
-- Agda's reflection with --allow-exec. The check refuses the text if it
-- contains such a command anywhere, as a token, also in comments and strings:
-- a keyword is always written as the same token, so it cannot be hidden, and
-- a false alarm in a comment only means that the comment must be changed.
--
-- In Lean, only Init can be imported: without the Lean library, the file has
-- no access to the elaborator, so it cannot define new commands, tactics or
-- elaborators that run code. In Rocq, only the standard library can be
-- required. This is a denylist: it lowers the risk, but does not prove the
-- text harmless; the server also accepts requests from its own page only, and
-- kills an export that runs over its time limit. See doc/server.md.

module FormalismFilter (checkFormalismSource) where

import Data.Char (isAlphaNum, isSpace)
import Data.List (isInfixOf, isPrefixOf, nub)

-- | The problems of a source text of a formalism (agda, lean, rocq), with line
-- numbers; the text is accepted if there are none.
checkFormalismSource :: String -> String -> [String]
checkFormalismSource formalism s = case formalism of
  "lean" -> deniedTokens leanTokens leanDenied s ++ leanImports s
  "rocq" -> deniedTokens rocqTokens rocqDenied s ++ rocqRequires s
  "agda" -> [at i ("--allow-exec is not allowed") | (i, l) <- numbered s, "allow-exec" `isInfixOf` l]
  _ -> ["not a formalism: " ++ formalism]

numbered :: String -> [(Int, String)]
numbered = zip [1 ..] . lines

at :: Int -> String -> String
at i msg = "line " ++ show i ++ ": " ++ msg

deniedTokens :: (String -> [String]) -> [(String, String)] -> String -> [String]
deniedTokens tokens denied s =
  [at i (t ++ " is not allowed (" ++ why ++ ")") |
     (i, l) <- numbered s, t <- nub (tokens l), Just why <- [lookup t denied]]

-- | Lean tokens: identifier parts (split at dots), a # starting a new one, as in #eval.
leanTokens :: String -> [String]
leanTokens s = case s of
  [] -> []
  '#' : rest -> let (t, r) = span identChar rest in ('#' : t) : leanTokens r
  c : rest | identChar c -> let (t, r) = span identChar s in t : leanTokens r
           | otherwise -> leanTokens rest
 where
  identChar c = isAlphaNum c || elem c "_'!?"

leanDenied :: [(String, String)]
leanDenied =
  [(t, "runs a program") | t <- words "#eval #eval! #exec run_cmd run_elab run_meta run_tac initialize builtin_initialize"] ++
  [(t, "defines syntax or elaborators") | t <- words "elab elab_rules macro macro_rules syntax declare_syntax_cat"] ++
  [(t, "runs or links unchecked code") | t <- words "unsafe implemented_by extern init builtin_init native_decide native ofReduceBool ofReduceNat"] ++
  [(t, "attaches code to the elaborator") | t <- words "command_elab term_elab builtin_command_elab builtin_term_elab delab simproc dsimproc"] ++
  [("include_str", "reads a file")]

-- | Only Init can be imported.
leanImports :: String -> [String]
leanImports s =
  [at i ("import of " ++ unwords bad ++ " is not allowed (only Init)") |
     (i, l) <- numbered s, "import" `elem` leanTokens l,
     let bad = [w | w <- words l, notElem w (words "import public meta private all"),
                    w /= "Init", not ("Init." `isPrefixOf` w)],
     not (null bad)]

-- | Rocq tokens: identifier parts, split at dots.
rocqTokens :: String -> [String]
rocqTokens s = case dropWhile (not . identChar) s of
  [] -> []
  s' -> let (t, r) = span identChar s' in t : rocqTokens r
 where
  identChar c = isAlphaNum c || elem c "_'"

rocqDenied :: [(String, String)]
rocqDenied =
  [("Load", "loads a file"), ("ML", "loads a plugin or adds its path"), ("LoadPath", "changes the load path"),
   ("Redirect", "writes a file"), ("Extraction", "writes files"), ("Cd", "changes the directory"),
   ("Drop", "leaves the proof system")]

-- | Only the standard library can be required: From Stdlib Require ..., Require Import Stdlib.X ...
rocqRequires :: String -> [String]
rocqRequires s =
  [at i ("Require of " ++ unwords bad ++ " is not allowed (only Stdlib, Coq, Corelib, e.g. From Stdlib Require Import Arith)") |
     (i, sentence) <- sentences, "Require" `elem` rocqTokens sentence,
     let ws = words sentence,
     let bad = case ws of
           "From" : root : rest -> [root | notElem root stdlib] ++ [w | w <- rest, not (keyword w), not (stdlibName w)]
           _ -> [w | w <- ws, not (keyword w), not (rootOf w `elem` stdlib)],
     not (null bad)]
 where
  stdlib = ["Stdlib", "Coq", "Corelib"]
  keyword w = elem w ["Require", "Import", "Export"]
  rootOf = takeWhile (/= '.')
  stdlibName w = all (\c -> isAlphaNum c || elem c "_.'") w
  -- the sentences, each with the line on which it starts; a sentence ends with a dot and a space
  sentences = go 1 s
  go i str = case breakSentence str of
    ("", _) -> []
    (sent, rest) -> (i + length (filter (== '\n') (takeWhile isSpace sent)), dropWhileEnd' sent) :
                    go (i + length (filter (== '\n') sent)) rest
  breakSentence str = case str of
    [] -> ([], [])
    '.' : c : rest | isSpace c -> (".", c : rest)
    "." -> (".", [])
    c : rest -> let (a, b) = breakSentence rest in (c : a, b)
  dropWhileEnd' = reverse . dropWhile (\c -> isSpace c || c == '.') . reverse . dropWhile isSpace
