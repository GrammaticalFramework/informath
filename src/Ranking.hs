module Ranking (rankTreesAndStrings, rankTreesAndLins, Scores) where

import PGF
import Environment
import Lexing (lextex, indexTex)
import ParseInformath
import BuildConstantTable (MacroTable, macroTable)
import Data.List (sortOn)
import Data.Char (isAlpha, isSpace)
import qualified Data.Map as M

-- ranking trees and their linearizations with a set of scores

-- improbability is -ln of the tree's probability in the grammar (probTree), which
-- the probabilities of Informath.probs or -probs=FILE set: a tree through a
-- formula (FormulaProp, TermExp) is likelier than a verbal one with a word
-- out of hundreds. characters and tokens are those of the text with its
-- macros expanded (\\EqtMACRoA {a}{b} counts as a = b), as a reader sees it.
data Scores = Scores {
  improbability :: Int,
  tree_depth :: Int,
  characters :: Int,
  tokens :: Int,
  subsequent_dollars :: Int,
  initial_dollars :: Int,
  extra_parses :: Int
  } deriving Show

-- for cases where (possibly expensive) scoring is not needed
noScores :: Scores
noScores = Scores 0 0 0 0 0 0 0

scoreString :: Env -> String -> Scores
scoreString env s = scoreTokens env (words (lextex s)) s

-- the scores of a string, given its tokens
scoreTokens :: Env -> [String] -> String -> Scores
scoreTokens env toks s = Scores {
  improbability = 0, -- computed separately
  tree_depth = 0,  -- 
  characters = length s,
  tokens = length toks,
  subsequent_dollars = subdollars toks,
  initial_dollars = initdollars toks + if take 1 toks == ["$"] then 1 else 0,
  extra_parses =  -- can be expensive; return #parses -1 
    if (isFlag "-test-ambiguity" env)
    then maybe 0 ((+ (-1)) . length . take 3)
           (fst (parseJmt env jmt inds))
    else 1
  }
 where
   (inds, _) = indexTex (lextex s)
   Just jmt = readType "Jmt"
   subdollars ts = case ts of
     "$":"$":tt -> 1 + subdollars tt
     "$":",":"$":tt -> 1 + subdollars tt
     "$":".":"$":tt -> 1 + subdollars tt
     _:tt -> subdollars tt
     _ -> 0
   initdollars ts = case ts of
     ".":"$":tt -> 1 + initdollars tt
     _:tt -> initdollars tt
     _ -> 0

-- returns all scores and their weighted sum
scoreTreeAndString :: Env -> (Expr, String) -> (Scores, Int)
scoreTreeAndString env (t, s) =
  let scores = (scoreString env (expandMacros (macroTable (symbolTable env)) s)){
        improbability = treeImprobability env t, tree_depth = treeDepth t}
  in (scores, totalScore env scores)
       

-- the total score of the scores
totalScore :: Env -> Scores -> Int
totalScore env scores =
      sum (map (\ (w, f) -> w * (f scores))
               (zip
            (scoreWeights env)
            [improbability, tree_depth, characters, tokens,
                 subsequent_dollars, initial_dollars, extra_parses]))

-- as rankTreesAndStrings, but from linearizations whose words are the tokens,
-- so that they need not be lexed again; unl gives the string returned
rankTreesAndLins :: Env -> (String -> String) -> [(Expr, String)] -> [((Expr, String), (Scores, Int))]
rankTreesAndLins env unl tls =
  if isFlag "-no-ranking" env
  then [((t, unl l), (noScores, 0)) | (t, l) <- tls]
  else sortOn (snd . snd) [((t, s), (scores, totalScore env scores)) |
    (t, l) <- tls,
    let s = unl l,
    let scores = scoreLin env t l s]

-- sorts trees from lowest to highest total score
rankTreesAndStrings :: Env -> [(Expr, String)] -> [((Expr, String), (Scores, Int))] 
rankTreesAndStrings env tss =
  if isFlag "-no-ranking" env
  then [(ts, (noScores, 0)) | ts <- tss]
  else sortOn (snd . snd) [(ts, scoreTreeAndString env ts) | ts <- tss]



-- the scores of a linearization (its tokens l, unlexed s) of tree t; with
-- macros, the tokens are those of the expanded text
scoreLin :: Env -> Expr -> String -> String -> Scores
scoreLin env t l s =
  let mt = macroTable (symbolTable env)
      s' = expandMacros mt s
      toks = if s' == s then words l else words (lextex s')
  in (scoreTokens env toks s'){improbability = treeImprobability env t, tree_depth = treeDepth t}

-- -ln of the probability of a tree, rounded
treeImprobability :: Env -> Expr -> Int
treeImprobability env t = round (negate (log (max 1e-300 (probTree (grammar env) t))))

-- the macros of the symbol table expanded: \\EqtMACRoA {a}{b} -> a = b, for
-- the macros whose definitions the table has (with their arguments in braces)
expandMacros :: MacroTable -> String -> String
expandMacros mt s
  | M.null mt || not ('\\' `elem` s) = s
  | otherwise = go s
 where
  go str = case str of
    '\\' : rest ->
      let (name, after) = span isAlpha rest
      in case M.lookup ('\\' : name) mt of
           Just (n, body) | not (null name) ->
             case args n after of
               Just (as, rest') -> go (subst as body) ++ go rest'
               Nothing -> '\\' : name ++ go after
           _ -> '\\' : name ++ go after
    c : rest -> c : go rest
    [] -> []
  -- n arguments in braces, spaces allowed before each
  args :: Int -> String -> Maybe ([String], String)
  args 0 str = Just ([], str)
  args n str = case dropWhile isSpace str of
    '{' : rest -> do
      (a, rest') <- group 0 "" rest
      (as, rest'') <- args (n - 1) rest'
      return (a : as, rest'')
    _ -> Nothing
  group :: Int -> String -> String -> Maybe (String, String)
  group d acc str = case str of
    '}' : rest | d == 0 -> Just (reverse acc, rest)
    '}' : rest -> group (d - 1) ('}' : acc) rest
    '{' : rest -> group (d + 1) ('{' : acc) rest
    c : rest -> group d (c : acc) rest
    [] -> Nothing
  subst as body = case body of
    '#' : d : rest | d >= '1' && d <= '9', fromEnum d - fromEnum '0' <= length as ->
      as !! (fromEnum d - fromEnum '1') ++ subst as rest
    c : rest -> c : subst as rest
    [] -> []
