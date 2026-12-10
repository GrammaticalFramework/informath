{-# LANGUAGE GADTs, KindSignatures, DataKinds, Rank2Types #-}

module ProofText where

import Dedukti.AbsDedukti hiding (Tree)
import Dedukti.PrintDedukti hiding (prt)

import DeduktiOperations
import DeduktiTheoryAPI (identProof, identElem, identImpl, identNot, identPi, identFalse)
import BuildConstantTable
import Environment
import AnnotateDedukti (annotateDkIdents, subst)

import Informath
import Dedukti2MathCore (exp2prop, hypos2hypos, ident2label, ident2identRaw, fgTree)
import CommonConcepts (lookupConstant)
import Utils (latexPreamble, latexEndDoc)


import Data.List (intersperse, isPrefixOf, isInfixOf, nub, mapAccumL)
import qualified Data.Map as M
import qualified Data.Set as S

-- experiment with Jan von Plato 2017. "From Gentzen to Jaskowski and Back:
-- Algorithmic Translation of Derivations Between the Two Main Systems of Natural Deduction."
-- code partly borrowed from https://github.com/aarneranta/PESCA
--
-- main datatypes:
--
--   Term  (Martin-Löf style, from Dedukti)
--   Tree  (Gentzen style)  -- not used here
--   Lines (Jaskowski/Prawitz style)
--
-- main conversions:
--
--   Term -> Lines
--   Lines -> Term  -- TODO
--

-- | The proof texts of the proofs of a module, each with one table of lines
-- for each linearization given (one for each language).
-- With a printer of formulas (-proof-trees), each proof is also shown as a
-- natural deduction tree.
proofDemo :: Env -> Module -> Module -> [GUnit -> String] -> Maybe (Exp -> String) -> String
proofDemo env base mo informalizes trees =
  proofDemoFile env (map snd (proofDemoPieces env base mo informalizes trees))

-- | The LaTeX file of the proof texts, given the text of each proof
proofDemoFile :: Env -> [String] -> String
proofDemoFile env pieces =
  prLatexFile (macroCommands (macroTable (symbolTable env))) $
    unlines $ intersperse "\n\n" pieces

-- | The proof text of each proof of a module, with the type it proves:
-- separately, so that a caller can evaluate each on its own and go on after
-- one that fails
proofDemoPieces :: Env -> Module -> Module -> [GUnit -> String] -> Maybe (Exp -> String) -> [(Exp, String)]
proofDemoPieces env base mo informalizes trees =
  [(t, s) | (_, t, s) <- proofDemoNamedPieces env base mo informalizes trees]

-- | The same with the name of each proved constant.
proofDemoNamedPieces :: Env -> Module -> Module -> [GUnit -> String] -> Maybe (Exp -> String) -> [(QIdent, Exp, String)]
proofDemoNamedPieces env base (MJmts proofs) informalizes trees =
    [(c, t, oneProof env (dkmap, defs) theorems informalizes trees t e) | j <- proofs, c <- jmtName j, (t, e) <- proved j]
 where
   jmtName :: Jmt -> [QIdent]
   jmtName jmt = case jmt of
     JThm c _ _ -> [c]
     JDef c _ _ -> [c]
     _ -> []

   -- the definitions of the base and of the module, unfolded where a proof
   -- uses a defined proposition as an implication or a universal statement
   -- (a lambda proving subset X Z, a hypothesis h : subset X Y applied to x)
   defs = M.union (identDefs base) (identDefs (MJmts proofs))

   -- the constants of the base and of the module itself: a lemma stated in
   -- the module and used in a later proof is a rule with premisses, not a
   -- hypothesis, and its type says which of its arguments are premisses
   dkmap = M.union (identTypes base) (identTypes (MJmts proofs))

   -- the constants that the base or the module proves: a line that applies
   -- one of them names it, "by ex25_set, B", where a rule (an axiom) is only
   -- cited in the margin; with -proof-no-cite, every rule is only cited in
   -- the margin
   theorems = if isFlag "-proof-no-cite" env then S.empty else S.fromList [c | MJmts js <- [base, MJmts proofs], j <- js, c <- provedConstant j]
   provedConstant :: Jmt -> [QIdent]
   provedConstant jmt = case jmt of
     JThm c _ _ | not (null (proved jmt)) -> [c]
     JDef c _ _ | not (null (proved jmt)) -> [c]
     _ -> []

   -- a theorem is a proof, and so is a definition whose type is a Proof:
   -- Dedukti has no separate form for the theorems of a development
   proved :: Jmt -> [(Exp, Exp)]
   proved jmt = case jmt of
     JThm _ (MTExp t) (MEExp e) -> [(t, e)]
     JDef _ (MTExp t) (MEExp e) | provesAProposition t -> [(t, e)]
     _ -> []

   provesAProposition t = case snd (splitType t) of
     e -> case splitApp e of
       (EIdent f, _:_) -> f == identProof
       _ -> False

oneProof :: Env -> (M.Map QIdent Exp, M.Map QIdent Exp) -> S.Set QIdent -> [GUnit -> String] -> Maybe (Exp -> String) -> Exp -> Exp -> String
oneProof env (dkmap, defs) theorems lins trees typ exp = unlines $ intersperse "\n\n" (
    [ "\\subsection*{" ++ verbatimInline (printTree typ) ++ "}" ] ++
    [ prls (\(depth, ln) -> prlu lin depth (dkline2unitline env theorems (labelsUsed (textLines pls)) ln)) (textLines pls) | lin <- lins ] ++
    [ proofTree latex (rawLines pls) (lineNumber pls) | Just latex <- [trees] ] ++
    (if isFlag "-proof-text-dedukti" env
       then [ "The proof text in Dedukti"
            , prls prld (textLines pls)
            ]
       else []) ++
    (if isFlag "-proof-terms" env
       then [ "The proof term"
            , verbatim (printTree exp)
            , "The same proof in Dedukti"
            , prls prle (compressVarsLines (termLines pls))
            ]
       else []) ++
    ["\\clearpage"])
  where
    pls = proofLines env dkmap defs typ exp

-- | The lines of a proof text, before they are put into words
data ProofLines = ProofLines {
  textLines  :: [(Int, Line DkUnit)], -- the lines of the proof text, each with its indentation
  rawLines   :: [Line Exp],           -- the lines before compression, for the tree
  termLines  :: [Line Exp],           -- the lines of the proof term, for -proof-terms
  lineNumber :: Int -> Int            -- the number in the proof text of a raw line
  }

-- | What a line of a proof text says, with the formulas in Dedukti
data DkUnit =
    DkCases Int                  -- we have n cases
  | DkCase Int QIdent Exp        -- case k: the hypothesis that opens it
  | DkConclusion Exp             -- what the rule of the line concludes
  | DkHypos [DkHypo] (Maybe Exp) -- variables and hypotheses, with the goal they serve
  deriving (Show, Eq)

data DkHypo =
    DkVars [QIdent] Exp          -- x, y : A
  | DkProp QIdent Exp            -- h : A, of a proposition A
  deriving (Show, Eq)

-- | The lines of the proof text of a proof of a type, all that the proof text
-- shows except the words: Informath's grammar is not used, and the lines are
-- the same as in the natural language proof text, with the same numbers,
-- premisses and indentation (dkline2unitline puts a line into words)
proofLines :: Env -> M.Map QIdent Exp -> M.Map QIdent Exp -> Exp -> Exp -> ProofLines
proofLines env dkmap defs typ exp = ProofLines {
    textLines = [(indentation ln, ln) | ln <- unitlines],
    rawLines = rawlines,
    termLines = linesterm,
    lineNumber = number
    }
  where
    term = collapseRewriting $
             showOnly (proofProfile (showTable (symbolTable env)) dkmap)
                    (typeAnnotate dkmap defs [] typ exp)
    (rawlines, linesterm, renumbering) = term2linesMap term
    -- the variables of implicit types are not introduced, and neither are
    -- the hypotheses of the statement that the proof does not use
    (explicitlines, renumbering1) = dropImplicitLines dropped (map statedGoal linesterm)
    dropped l = isImplicitType env (formula (step l)) ||
                (elem (rule (step l)) statementVars && notElem (line l) cited)
    cited = concat [premisses l ++ closes l | l <- linesterm]
    (unitlines0, renumbering2) = compressVarsHyposMap (map (line2dkline env dkmap) explicitlines)
    -- with -proof-merge-hypos, the variables and hypotheses of a scope in one line
    (unitlines, renumbering3) = if isFlag "-proof-merge-hypos" env
      then compressScopesMap unitlines0
      else (unitlines0, [])
    -- a goal that is the conclusion of the statement is not repeated
    statedGoal l = if goal l == Just (formula (step (last linesterm))) then l{goal = Nothing} else l
    -- with -proof-indent, a line is indented by the number of scopes open at
    -- it that the proof itself introduces (not the variables and hypotheses
    -- of the statement), as in Fitch's notation: a scope is what one lambda
    -- binds, and the lines introducing its variables have the same context
    -- (a scope is open at a line if its context is a prefix of the line's:
    -- the same name can be bound in different scopes)
    indentation ln = if isFlag "-proof-indent" env
      then length (nub [c | (h, c) <- introduced, notElem h statementVars, c `isPrefixOf` context ln])
      else 0
    introduced = [(rule (step l), context l) | l <- unitlines, null (premisses l), elem (rule (step l)) (context l)]
    statementVars = map bind2ident (fst (splitAbs term))
    -- the number in the proof text of a line before compression
    number l = let k0 = maybe l id (lookup l renumbering)
                   k = maybe k0 id (lookup k0 renumbering1)
                   k2 = maybe k id (lookup k renumbering2)
               in maybe k2 id (lookup k2 renumbering3)

-- | What a line says: a line is an assumption only if it cites a hypothesis
-- without premisses; a hypothesis applied to premisses (a derived rule taken
-- as a premiss) yields a conclusion, as a constant does
line2dkline :: Env -> M.Map QIdent Exp -> Line Exp -> Line DkUnit
line2dkline env dkmap line = line {
  step = (step line){formula = unit}
  }
 where
   unit = case (mark line, rule (step line)) of
     (CasesMark n, _) -> DkCases n
     (CaseMark k, h) -> DkCase k h fla
     (_, h) | constant h || isRewriting h || not (null (premisses line)) -> DkConclusion fla
     -- with -proof-goals: "to prove that B , assume that A"
     (_, h) -> DkHypos [hypo h] (if isFlag "-proof-goals" env then goal line else Nothing)
   fla = formula (step line)
   hypo h = if catExp (head (annotateDkIdents env fla)) == "Prop" then DkProp h fla else DkVars [h] fla
   constant h = maybe False (const True) (M.lookup h dkmap)

-- | The identifiers that the formulas of a proof text mention: a hypothesis
-- h : A whose label is among them keeps it, "assume that A (h)", as in a
-- proof about identifications (p : x = y, then p . q = ...)
labelsUsed :: [(Int, Line DkUnit)] -> S.Set QIdent
labelsUsed lns = S.fromList (concatMap (unitIdents . formula . step . snd) lns
                             ++ concat [identsInTree g | (_, l) <- lns, Just g <- [goal l]])
 where
   unitIdents u = case u of
     DkCases _ -> []
     DkCase _ _ a -> identsInTree a
     DkConclusion a -> identsInTree a
     DkHypos hs g -> concat [identsInTree k | DkVars _ k <- hs] ++ concat [identsInTree a | DkProp _ a <- hs]
                     ++ maybe [] identsInTree g

-- | A line in words; a line that applies a theorem (one of the set) without
-- words in the symbol table names it by its Dedukti name; the labels of the
-- hypotheses that the proof refers to (the second set) are kept
dkline2unitline :: Env -> S.Set QIdent -> S.Set QIdent -> Line DkUnit -> Line GUnit
dkline2unitline env theorems used line = line {
  step = (step line){formula = unit}
  }
 where
   unit = case formula (step line) of
     DkCases n -> GNumberCasesGoal (caseNumber n)
     DkCase k _ a -> GNumberCaseGoal (caseNumber k) (prop a)
     DkConclusion a | isRewriting (rule (step line)) -> GHencePropConclusion GbyRewritingHence (prop a)
     DkConclusion a -> case ruleWords (rule (step line)) of
       Just (Left label) -> GLabelPropConclusion label (prop a)  -- "by modus ponens, B"
       Just (Right hence) -> GHencePropConclusion hence (prop a)  -- "in particular, B"
       Nothing | S.member (rule (step line)) theorems ->               -- "by ex25_set, B"
         GLabelPropConclusion (GIdentLabel (ident2identRaw (rule (step line)))) (prop a)
       Nothing -> GConclusionUnit (prop a)
     DkHypos hs g ->
       let ghs = GListHypo (conjoined (concatMap hypo hs))
       in maybe (GHyposUnit ghs) (GGoalHyposUnit ghs . prop) g
   annotated a = head (annotateDkIdents env a)
   prop a = exp2prop (annotated a)
   hypo h = case h of
     DkVars xs k -> hypos2hypos [HVarExp x (annotated k) | x <- xs]
     DkProp x a -> map (unlabel x) (hypos2hypos [HVarExp x (annotated a)])
   unlabel x h = case h of
     GPropVarHypo _ p | not (S.member x used) -> GPropHypo p
     _ -> h

   caseNumber k = [Gone_CaseNumber, Gtwo_CaseNumber, Gthree_CaseNumber, Gfour_CaseNumber,
                   Gfive_CaseNumber, Gsix_CaseNumber, Gseven_CaseNumber, Geight_CaseNumber,
                   Gnine_CaseNumber] !! (k - 1)

   -- a rule in words, if the symbol table gives it as a Label (its name: "by
   -- the definition of union") or as a Hence (an adverb: "in both cases")
   ruleWords h = case annotateDkIdents env (EIdent h) of
     EIdent q@(QIdent s) : _ -> case lookupConstant s of
       Just ("Hence", c) -> Just (Right (fgTree c))
       _ -> case ident2label q of
         GIdentLabel _ -> Nothing
         label -> Just (Left label)
     _ -> Nothing

   -- consecutive hypotheses of propositions as one: "assume that A and B"
   conjoined hs = case hs of
     h : rest@(h2 : _) | Just p <- gprop h, Just _ <- gprop h2 ->
       let (ps, rest') = span (maybe False (const True) . gprop) rest
       in GPropHypo (GAndProp (GListProp (p : [q | Just q <- map gprop ps]))) : conjoined rest'
     h : rest -> h : conjoined rest
     [] -> []
   gprop :: GHypo -> Maybe GProp
   gprop h = case h of
     GPropHypo p -> Just p     -- not a labelled one, whose label the proof uses
     _ -> Nothing

-- merge consecutive lines introducing variables of the same kind into one,
-- "let x, y be A", and renumber the lines and their premisses accordingly;
-- the first argument recognizes such a line, the second builds the merged one
compressVars :: Eq k => (Line a -> Maybe ([v], k)) -> ([v] -> k -> Line a -> Line a)
                     -> [Line a] -> [Line a]
compressVars varsLine merge = fst . compressVarsMap varsLine merge

-- the same, with the renumbering: old line number -> new line number
compressVarsMap :: Eq k => (Line a -> Maybe ([v], k)) -> ([v] -> k -> Line a -> Line a)
                        -> [Line a] -> ([Line a], [(Int, Int)])
compressVarsMap varsLine merge = go 0 []
 where
  go gaps relines ls = case ls of
    ln : rest | Just (xs, kind) <- varsLine ln ->
      let (same, rest') = span (sameKind kind) rest
          xss = xs ++ concat [ys | Just (ys, _) <- map varsLine same]
          nln = line ln - gaps
          relines' = [(line l, nln) | l <- ln : same] ++ relines
          (lns, rels) = go (gaps + length same) relines' rest'
      in ((merge xss kind ln){line = nln} : lns, rels)
    ln : rest ->
      let nln = line ln - gaps
          (lns, rels) = go gaps ((line ln, nln) : relines) rest
      in (ln{line = nln,
             premisses = nub [maybe p id (lookup p relines) | p <- premisses ln],
             closes = nub [maybe p id (lookup p relines) | p <- closes ln]} : lns, rels)
    [] -> ([], relines)

  sameKind kind ln = case varsLine ln of
    Just (_, k) -> k == kind
    _ -> False

compressVarsHypos :: [Line DkUnit] -> [Line DkUnit]
compressVarsHypos = fst . compressVarsHyposMap

compressVarsHyposMap :: [Line DkUnit] -> ([Line DkUnit], [(Int, Int)])
compressVarsHyposMap = compressVarsMap varsHypo merge
 where
  varsHypo :: Line DkUnit -> Maybe ([QIdent], Exp)
  varsHypo ln = case formula (step ln) of
    DkHypos [DkVars xs kind] Nothing -> Just (xs, kind)
    _ -> Nothing
  merge xs kind ln =
    ln{step = (step ln){formula = DkHypos [DkVars xs kind] Nothing}}

-- | The lines without those that introduce variables of implicit types (or
-- that the predicate otherwise selects among the introducing lines), and
-- the renumbering of the others; they are no longer cited as premisses, and
-- the goal of a dropped line goes to the next line of its scope.
dropImplicitLines :: (Line Exp -> Bool) -> [Line Exp] -> ([Line Exp], [(Int, Int)])
dropImplicitLines implicit = go 0 []
 where
  go gaps rel ls = case ls of
    l : rest | introduces l && implicit l ->
      let rest' = case rest of
            l2 : rest2 | goal l /= Nothing && introduces l2 && context l2 == context l ->
              l2{goal = goal l} : rest2
            _ -> rest
      in go (gaps + 1) rel rest'
    l : rest ->
      let n = line l - gaps
          (lns, rels) = go gaps ((line l, n) : rel) rest
      in (l{line = n, premisses = [p' | p <- premisses l, Just p' <- [lookup p rel]],
            closes = [p' | p <- closes l, Just p' <- [lookup p rel]]} : lns, rels)
    [] -> ([], rel)
  introduces l = null (premisses l) && elem (rule (step l)) (context l) && mark l == NoMark

-- | The consecutive lines that introduce the variables and hypotheses of one
-- scope (they have the same context) as one line, "let x be an A such that
-- B", aggregated as the hypotheses of a statement are (dkline2unitline); with
-- the goal of its first line. The lines of a case analysis are not merged.
compressScopesMap :: [Line DkUnit] -> ([Line DkUnit], [(Int, Int)])
compressScopesMap = compressVarsMap scopeLine merge
 where
  scopeLine :: Line DkUnit -> Maybe ([([DkHypo], Maybe Exp)], [QIdent])
  scopeLine ln
    | mark ln == NoMark && null (premisses ln) && elem (rule (step ln)) (context ln) =
        case formula (step ln) of
          DkHypos hs g -> Just ([(hs, g)], context ln)
          _ -> Nothing
    | otherwise = Nothing
  merge xs _ ln =
    ln{step = (step ln){formula = DkHypos (concatMap fst xs) (snd (head xs))}}

-- in Dedukti, the merged line shows the variables as one label "x, y : A"
compressVarsLines :: [Line Exp] -> [Line Exp]
compressVarsLines = compressVars varsLine merge
 where
  varsLine ln
    | null (premisses ln) && elem (rule (step ln)) (context ln)
        && headedBy identElem (formula (step ln))
      = Just ([rule (step ln)], formula (step ln))
    | otherwise = Nothing
  merge xs _ ln =
    ln{step = (step ln){rule = QIdent (concat (intersperse ", " [x | QIdent x <- xs]))}}


-------------------------------
-- data types and constructors
-------------------------------

-- proof steps (lines on trees)

data Step a = Step {
  hypovar :: QIdent,      -- relevant only for hypotheses
  formula :: a,           -- formula assumed or concluded
  rule    :: QIdent,      -- the rule that is used
  discharged :: [QIdent]  -- hypolabels of discharged formulas
  }
  deriving (Show, Eq)

mkStep :: QIdent -> a -> QIdent -> [QIdent] -> Step a
mkStep li fo ru di = Step li fo ru di

-- proof lines in Jaskowski-style notation

data Line a = Line {
  line      :: Int,      -- line number
  context   :: [QIdent], -- labels of open hypotheses
  premisses :: [Int],    -- line numbers of premisses
  step :: Step a,        -- the main content of the line
  mark :: Mark,          -- its part in a case analysis
  goal :: Maybe Exp,     -- for the first variable or hypothesis that a premiss
                         -- binds: the conclusion of the rule, which it serves
  closes :: [Int]        -- the lines of the hypotheses that the rule discharges
  }
  deriving (Show, Eq)

-- | The lines of a case analysis: "we have n cases", and the hypothesis that
-- opens case k
data Mark = NoMark | CasesMark Int | CaseMark Int
  deriving (Show, Eq)

mkLine :: Int -> [QIdent] -> a -> QIdent -> [Int] -> [QIdent] -> Line a
mkLine li co fo ru prs di = Line li co prs (mkStep noIdent fo ru di) NoMark Nothing []

mkHypoLine :: Int -> a -> QIdent -> QIdent -> Line a
mkHypoLine li fo ru hy = Line li [hy] [] (mkStep hy fo ru []) NoMark Nothing []

-- | The line of "we have n cases"
mkCasesLine :: Int -> [QIdent] -> Int -> Line Exp
mkCasesLine li co n = Line li co [] (mkStep noIdent (EIdent casesIdent) casesIdent []) (CasesMark n) Nothing []

casesIdent = QIdent "#CASES" ----

noIdent = QIdent "#NOIDENT" ---- 

-- an object-language type Elem A (as opposed to a Proof of a proposition)
isElemType :: Exp -> Bool
isElemType e = case splitApp e of
  (EIdent _, _) -> True
  _ -> False

-- | A type that a symbol table declares implicit (#IMPLICIT Elem universeset):
-- its variables are not introduced in statements and proof texts, unless
-- with -show-implicit-hypotheses
isImplicitType :: Env -> Exp -> Bool
isImplicitType env t =
  not (isFlag "-show-implicit-hypotheses" env) &&
  elem (normalizeType (printTree t)) (implicitTypes (symbolTable env))

-- | The positions of the hypotheses of implicit types in a judgement that does
-- not prove anything (a definition): they are not dropped, as the definiendum
-- applies the constant to them, but only left unsaid (Dedukti2MathCore.hideHypoVars)
implicitPositions :: Env -> Jmt -> [Int]
implicitPositions env jmt = case jmtType jmt of
  Just t | not (headedBy identProof (snd (splitType t))) ->
    [i | (i, h) <- zip [0..] (fst (splitType t)), Just a <- [hypo2type h], isImplicitType env a]
  _ -> []

-- | The variables at those positions, in the judgement as annotated
hypoVarsAt :: [Int] -> Jmt -> [QIdent]
hypoVarsAt [] _ = []
hypoVarsAt is jmt = case jmtType jmt of
  Just t -> [v | (i, h) <- zip [0..] (fst (splitType t)), elem i is, v <- hypo2vars h]
  _ -> []

jmtType :: Jmt -> Maybe Exp
jmtType jmt = case jmt of
  JStatic _ t -> Just t
  JDef _ (MTExp t) _ -> Just t
  JThm _ (MTExp t) _ -> Just t
  JInj _ (MTExp t) _ -> Just t
  _ -> Nothing

-- | A statement (of a proof) without its leading hypotheses of implicit types
dropImplicitHypos :: Env -> Jmt -> Jmt
dropImplicitHypos env jmt = case jmt of
  JStatic c t | proves t -> JStatic c (dropFun t)
  JThm c (MTExp t) MENone | proves t -> JThm c (MTExp (dropFun t)) MENone
  JDef c (MTExp t) MENone | proves t -> JDef c (MTExp (dropFun t)) MENone
  _ -> jmt
 where
   proves t = headedBy identProof (snd (splitType t))
   dropFun t = case t of
     EFun (HVarExp _ a) r | isImplicitType env a -> dropFun r
     EFun (HParVarExp _ a) r | isImplicitType env a -> dropFun r
     EFun h r -> EFun h (dropFun r)
     _ -> t

-- the variables a lambda binds over objects, which a proof text introduces
objectBinders :: [Bind] -> [(QIdent, Exp)]
objectBinders binds = [(v, t) | BTyped v t <- binds, headedBy identElem t]

-- the variables it binds over objects and over proofs, in their order: the
-- "let x be an A" and the "assume that A" of the proof text, which are
-- stated where the lambda binds them, not where they are first used
introducedBinders :: [Bind] -> [(QIdent, Exp)]
introducedBinders binds =
  [(v, t) | BTyped v t <- binds, headedBy identElem t || headedBy identProof t]


-----------------------------------------
-- type annotation
-----------------------------------------

-- | The type of the bound variable x and of the body of an abstraction of type
-- typ: a function type, or a proof of an implication, a negation or a
-- universal statement, which are functions in proofs translated from Lean
-- (Proof (if A B) is Proof A -> Proof B, Proof (not A) is Proof A -> Proof
-- false, and Proof (forall A P) is (x : Elem A) -> Proof (P x)).
abstractionTypes :: M.Map QIdent Exp -> [QIdent] -> QIdent -> Exp -> Maybe (Exp, Exp)
abstractionTypes defs bound x typ = case typ of
  EFun h val -> do
    ty <- hypo2type h
    return (ty, subst (zip (hypo2vars h) [EIdent x]) bound val)
  EApp (EIdent p) prop | p == identProof -> case splitApp prop of
    (EIdent c, [a, b]) | c == identImpl -> return (proof a, proof b)
    (EIdent c, [a]) | c == identNot -> return (proof a, proof (EIdent identFalse))
    (EIdent c, [k, EAbs b pbody]) | c == identPi ->
      return (EApp (EIdent identElem) k, proof (subst [(bind2ident b, EIdent x)] bound pbody))
    (EIdent c, [k, pred]) | c == identPi ->
      return (EApp (EIdent identElem) k, proof (EApp pred (EIdent x)))
    -- a defined proposition (subset X Y), unfolded: proofs from Agda prove
    -- it by a lambda as Agda unfolds it
    _ -> unfoldProp defs prop >>= abstractionTypes defs bound x . proof
  -- an element of a set of functions (Elem (Arr Nat Obj), where Agda's
  -- function type is an argument of a type former): a function
  EApp (EIdent e) set | e == identElem -> case splitApp set of
    (EIdent (QIdent "Arr"), [a, b]) -> return (EApp (EIdent identElem) a, EApp (EIdent identElem) b)
    (EIdent (QIdent "Pi"), [a, EAbs b body]) ->
      return (EApp (EIdent identElem) a, EApp (EIdent identElem) (subst [(bind2ident b, EIdent x)] bound body))
    _ -> Nothing
  _ -> Nothing
 where
   proof = EApp (EIdent identProof)

-- | Whether two types are the same with all definitions unfolded (at most
-- a bounded number of unfoldings, as a check)
sameUnfolded :: M.Map QIdent Exp -> Exp -> Exp -> Bool
sameUnfolded defs a b = canon 0 (unfoldAll 200 a) == canon 0 (unfoldAll 200 b)
 where
   -- the bound variables named by their depth, for comparison up to their names
   canon :: Int -> Exp -> Exp
   canon k e = case e of
     EAbs bnd body ->
       let v = QIdent ("_b" ++ show k)
       in EAbs (BVar v) (canon (k + 1) (subst [(bind2ident bnd, EIdent v)] [] body))
     EApp f x -> EApp (canon k f) (canon k x)
     _ -> e
   unfoldAll :: Int -> Exp -> Exp
   unfoldAll n e = snd (go n e)
   go :: Int -> Exp -> (Int, Exp)
   go n e | n <= 0 = (0, e)
   go n e = case splitApp e of
     (EIdent c, args) | Just d <- M.lookup c defs ->
       go (n - 1) (foldl beta d args)
     (f, args@(_:_)) ->
       let (n1, f') = go n f
           (n2, args') = mapAccumL go n1 args
       in (n2, foldl EApp f' args')
     _ -> case e of
       EAbs b body -> let (n1, body') = go n body in (n1, EAbs (BVar (bind2ident b)) body')
       _ -> (n, e)
   beta f a = case f of
     EAbs b body -> subst [(bind2ident b, a)] [] body
     _ -> EApp f a

-- | The definitions of the constants that are not proofs, for unfolding
identDefs :: Module -> M.Map QIdent Exp
identDefs (MJmts jmts) = M.fromList
  [(c, e) | JDef c (MTExp t) (MEExp e) <- jmts, not (headedBy identProof (snd (splitType t)))]

-- | A proposition headed by a defined constant, with its definition applied to its arguments
unfoldProp :: M.Map QIdent Exp -> Exp -> Maybe Exp
unfoldProp defs prop = case splitApp prop of
  (EIdent c, args) | Just d <- M.lookup c defs -> Just (foldl beta d args)
  _ -> Nothing
 where
   beta f a = case f of
     EAbs b body -> subst [(bind2ident b, a)] [] body
     _ -> EApp f a

-- | The type of a hypothesis or constant applied to n arguments, as a
-- function type of at least n hypotheses where its type allows: a proof of
-- an implication, a negation or a universal statement, or of a defined
-- proposition that unfolds to one, is a function (h2 : Proof (subset Y Z)
-- applied to x and a proof of x in Y); unfolded only as far as needed
asFunType :: M.Map QIdent Exp -> Int -> Exp -> Exp
asFunType defs n typ
  | n <= 0 = typ
  | otherwise = case typ of
      EFun h r -> EFun h (asFunType defs (n - 1) r)
      EApp (EIdent p) prop | p == identProof -> case splitApp prop of
        (EIdent c, [a, b]) | c == identImpl -> EFun (HExp (proof a)) (asFunType defs (n - 1) (proof b))
        (EIdent c, [a]) | c == identNot -> EFun (HExp (proof a)) (proof (EIdent identFalse))
        (EIdent c, [k, EAbs b pbody]) | c == identPi ->
          EFun (HVarExp (bind2ident b) (EApp (EIdent identElem) k)) (asFunType defs (n - 1) (proof pbody))
        (EIdent c, [k, pred]) | c == identPi ->
          let x = QIdent "x_" in
          EFun (HVarExp x (EApp (EIdent identElem) k)) (asFunType defs (n - 1) (proof (EApp pred (EIdent x))))
        _ -> maybe typ (asFunType defs n . proof) (unfoldProp defs prop)
      _ -> typ
 where
   proof = EApp (EIdent identProof)

typeAnnotate :: M.Map QIdent Exp -> M.Map QIdent Exp -> [(QIdent, Exp)] -> Exp -> Exp -> Exp
typeAnnotate mo defs cont typ exp = case exp of
  EApp _ _ -> case splitApp exp of
    (EIdent fun, args) ->
      let
        -- the type of each argument and of the application, the arguments
        -- substituted one by one; a type that is a proof of an implication,
        -- a universal statement or a defined proposition becomes a function
        -- type where more arguments follow (andEr A B h a, where B is not A)
        -- (a partial application is typed as the full one, as Dedukti
        -- translated from Lean leaves arguments out)
        inst ty as = case as of
          [] -> ([], snd (splitType ty))
          a : rest -> case asFunType defs 1 ty of
            EFun h r ->
              let (tys, res) = inst (subst [(v, a) | v <- hypo2topvars h] (map fst cont) r) rest
              in (maybe typ id (hypo2type h) : tys, res)
            t -> ([], t)
        (argtys, apptyp) = inst (look fun) args
        newargs = [typeAnnotate mo defs cont ty arg | (ty, arg) <- zip argtys args]
        -- a hypothesis applied (h x, of h : for all x, R x) cites itself:
        -- its line is the first premiss, so that the line is a conclusion
        -- even when the other arguments are objects, which are not premisses
        self = [ETyped (EIdent fun) (look fun) | not (null args), Just _ <- [lookup fun cont]]
      in ETyped (foldl EApp (EIdent fun) (self ++ newargs)) (expected apptyp)
  EIdent fun -> ETyped exp (expected (look fun))
  EAbs bind body -> 
    let
      bindvar = bind2var bind
      (argtyp, bodytyp) = case abstractionTypes defs (map fst cont) bindvar typ of
        Just ts -> ts
        _ -> error ("incorrect type of abstraction " ++ printTree exp ++ " : " ++ printTree typ)
      vartyp = case bind of
        BTyped _ ty -> ty
        BVar _ -> argtyp
    in EAbs (BTyped bindvar vartyp)
            (typeAnnotate mo defs ((bindvar, vartyp): cont) bodytyp body)

 where
   look fun = case lookup fun cont of
     Just ty -> ty
     _ -> case M.lookup fun mo of
        Just ty -> ty
        _ -> typ
   -- a constant whose implicit arguments the export left out (rfl for
   -- rfl X a) still has a type with those arguments; the expected type
   -- is what it proves here
   expected t = case (t, typ) of
     (EFun _ _, _) | isProofType typ -> typ
     -- what the context expects, where it is the same proposition folded
     -- (x in setOf X R, where the rule gives x in the Hilbert term that
     -- setOf X R unfolds to)
     _ | t /= typ && isProofType typ && isProofType t && size typ < size t && sameUnfolded defs typ t -> typ
     _ -> t
   size :: Exp -> Int
   size e = length (printTree e)
   isProofType t = case splitApp t of
     (EIdent f, [_]) -> f == identProof
     _ -> False

{- -- now in AnnotateDedukti
subst :: [(QIdent, Exp)] -> [QIdent] -> Exp -> Exp
subst gamma bs e = case e of
  EIdent x {- | notElem x bs -} -> case lookup x gamma of
    Just v -> v
    _ -> e
  EApp f a -> case subst gamma bs f of
    EAbs bind body -> subst [(bind2ident bind, subst gamma bs a)] bs body -- beta-reduce redex from substituted higher-order arg
    f' -> EApp f' (subst gamma bs a)
  EAbs (BTyped x ty) a -> EAbs (BTyped x (subst gamma bs ty)) (subst gamma (x : bs) a)
  EAbs b a -> EAbs b (subst gamma (bind2ident b : bs) a)
  EFun (HVarExp x ty) a -> EFun (HVarExp x (subst gamma bs ty)) (subst gamma (x : bs) a)
  EFun (HParVarExp x ty) a -> EFun (HParVarExp x (subst gamma bs ty)) (subst gamma (x : bs) a)
  EFun h a -> EFun h (subst gamma (hypo2vars h ++ bs) a)
  _ -> e
-}

--------------------------------------
-- which subtrees of a step are shown
--------------------------------------

-- A Dedukti rule is applied to the propositions and objects it speaks about
-- as well as to its premisses, and only the premisses belong in a proof
-- text.  Which arguments those are is a profile of the constant, the same
-- notion that #DROP expresses as "all but the first k": the symbol table can
-- give one with #SHOW, and failing that it is read off the constant's type,
-- where the premisses are the arguments that are themselves proofs.
proofProfile :: M.Map QIdent Profile -> M.Map QIdent Exp -> QIdent -> Profile
proofProfile given types f = case M.lookup f given of
  Just prof -> prof
  _ -> case M.lookup f types of
    -- and the arguments beyond its type's hypotheses (andEr A B c a, where B is not A)
    Just ty -> let hs = fst (splitType ty) in
      PermProfile ([i | (i, h) <- zip [1 ..] hs, isProofHypo h] ++ [length hs + 1 .. length hs + 30])
    _ -> NoProfile
 where
   -- a premiss is an argument that yields a proof: not only Proof A, but
   -- also the functions that a rule discharging hypotheses takes, such as
   -- the step case of induction, (n : Elem Nat) -> Proof (C n) -> Proof ...
   isProofHypo h = maybe False (headedBy identProof . snd . splitType) (hypo2type h)

headedBy :: QIdent -> Exp -> Bool
headedBy f e = case splitApp e of
  (EIdent g, _:_) -> g == f
  _ -> False

-- keep, of every application in the proof term, the arguments its profile shows
showOnly :: (QIdent -> Profile) -> Exp -> Exp
showOnly prof e = case e of
  ETyped x ty -> ETyped (showOnly prof x) ty
  EApp _ _ -> case splitApp e of
    (EIdent f, args@(_:_)) ->
      foldl EApp (EIdent f) (map (showOnly prof) (select (prof f) args))
    (fun, args) -> foldl EApp (showOnly prof fun) (map (showOnly prof) args)
  EAbs bind body -> EAbs bind (showOnly prof body)
  _ -> e
 where
   select p args = case p of
     NoProfile -> args
     DropProfile k -> drop k args
     PermProfile is -> [args !! (i - 1) | i <- is, i <= length args]
     HoasProfile is -> [args !! (i - 1) | i <- is, i <= length args]

-- | A rewriting that Lean's simp or rw leaves in a proof term (congrArg,
-- Eq.mpr, of_eq_true over equations between propositions) as one step, "by
-- rewriting, B": its premisses are the steps that are not part of the
-- rewriting, and its rule names the simp lemmas it uses, which would
-- otherwise be lines of their own stating an equation between propositions
collapseRewriting :: Exp -> Exp
collapseRewriting e = case e of
  ETyped x ty | rewritingRoot x ty ->
    let (names, prems) = parts e
        rulename = rewritingRule ++ concat [" with " ++ concat (intersperse ", " ns) | ns@(_:_) <- [nub names]]
    in ETyped (foldl EApp (EIdent (QIdent rulename)) (map collapseRewriting prems)) ty
  ETyped x ty -> ETyped (collapseRewriting x) ty
  EApp _ _ -> case splitApp e of
    (f, args) -> foldl EApp (collapseRewriting f) (map collapseRewriting args)
  EAbs bind body -> EAbs bind (collapseRewriting body)
  _ -> e
 where
  rewritingRoot :: Exp -> Exp -> Bool
  rewritingRoot x ty = case splitApp x of
    (EIdent f, _) -> plumbing f && (propEquation ty || elem f strongRoots)
    _ -> False
  -- the steps of a rewriting: the simp lemmas it uses, and its premisses
  parts :: Exp -> ([String], [Exp])
  parts t = case t of
    ETyped x ty -> case splitApp x of
      (EIdent (QIdent f), args) | "___simp_" `isInfixOf` f || (propEquation ty && notElem f plumbingRules) ->
        let (ns, ps) = combine (map parts args) in (simpName f : ns, ps)
      (EIdent f, args) | plumbing f -> combine (map parts args)
      _ -> ([], [t])
    _ -> ([], [t])
  combine ps = (concatMap fst ps, concatMap snd ps)
  simpName f = case breakOn "___simp_" f of
    (g, _) -> g
  breakOn pat s = case s of
    _ | pat `isPrefixOf` s -> ("", s)
    c : rest -> let (a, b) = breakOn pat rest in (c : a, b)
    [] -> ("", "")
  plumbing :: QIdent -> Bool
  plumbing (QIdent f) = elem f plumbingRules || "___simp_" `isInfixOf` f
  strongRoots = map QIdent ["of_eq_true", "of_eq_false", "Eq__mpr", "Eq__mp", "propext"]
  propEquation :: Exp -> Bool
  propEquation ty = case splitApp ty of
    (EIdent p, [a]) | p == identProof -> case splitApp a of
      (EIdent (QIdent "Eqt"), [EIdent (QIdent "Prop"), _, _]) -> True
      _ -> False
    _ -> False

-- | The rule of a collapsed rewriting starts with this
rewritingRule :: String
rewritingRule = "rewriting"

isRewriting :: QIdent -> Bool
isRewriting (QIdent s) = rewritingRule `isPrefixOf` s

-- | The steps of a rewriting that are not shown on their own
plumbingRules :: [String]
plumbingRules = [
  "congrArg", "congrFun", "congrFun'", "congr", "congr_arg", "congr_fun", "funext'",
  "Eq__trans", "Eq__mpr", "Eq__mp", "Eq__refl", "Eq__symm", "id", "cast",
  "of_eq_true", "of_eq_false", "eq_self", "eq_true", "eq_false", "propext", "eq_self_iff_true",
  "iff_self", "and_true", "true_and", "and_self", "or_false", "false_or", "not_false_eq_true",
  "implies_true", "forall_const", "ne_eq", "Eq__mpr_not", "Eq__mpr_prop", "implies_congr",
  "forall_congr", "and_congr", "or_congr", "iff_congr", "not_congr"
  ]

-----------------------
-- linear proofs
----------------------

term2lines :: Exp -> [Line Exp]
term2lines = (\(_, ls, _) -> ls) . term2linesMap

-- | The lines before compression (one for each step of the proof term, so
-- that they make a tree by their premisses), the compressed lines, and the
-- renumbering from the former to the latter, in which a dropped line points
-- to the line that it repeats.
term2linesMap :: Exp -> ([Line Exp], [Line Exp], [(Int, Int)])
term2linesMap proof = (raw, lns, relines)
  where
 raw = ps 1 [] proof
 (lns, relines) = compress 0 [] [] [] raw

 -- generate lines starting with this line number and context
 ps :: Int -> [QIdent] -> Exp -> [Line Exp]
 ps ln cont proof = case proof of -- next line number, its context 

   ETyped e typ -> case splitApp e of
    (EIdent fun, args) ->
      let
         -- a case analysis: two or more premisses that are hypothetical
         -- proofs of the conclusion itself, numbered in their order
         caseArgs = [a | a <- args, isCase typ a]
         cases = if length caseArgs >= 2 && length caseArgs <= 9
                   then snd (mapAccumL (\k a -> if isCase typ a then (k + 1, Just (k, length caseArgs))
                                                               else (k, Nothing)) 1 args)
                   else map (const Nothing) args
         (argss, prems, hypoLines, lnConcl) = psArgs ln cont typ (zip args cases)
      in concat argss ++
         [(mkLine lnConcl cont typ fun (nub prems) (concatMap absIdents args)){closes = nub hypoLines}]
   -- an abstraction introduces variables: the ones it binds over objects are
   -- the "let x be an A" of the proof text, and the ones over proofs its
   -- "assume that A", in the order the statement has them
   EAbs _ _ -> case splitAbs proof of
     (binds, body) ->
       let cont' = cont ++ map bind2ident binds
           introLines = binderLines ln cont' Nothing binds
       in introLines ++ ps (ln + length introLines) cont' body

   _ -> error ("term2lines " ++ printTree proof)

 -- process arguments left to right, threading line numbers; each argument yields its lines
 -- (eigenvariable lines for its Elem-typed binders, then its own derivation) together with the
 -- line numbers to cite as premisses (those eigenvariables and the argument's conclusion)
 -- the arguments of a rule whose conclusion is concl
 -- with the lines of the hypotheses that the premisses bind, which the rule
 -- discharges (not their eigenvariables, which are premisses)
 psArgs :: Int -> [QIdent] -> Exp -> [(Exp, Maybe (Int, Int))] -> ([[Line Exp]], [Int], [Int], Int)
 psArgs n _ _ [] = ([], [], [], n)
 psArgs n cont concl ((a, c):as) =
   let -- the first case is preceded by "we have n cases"
       casesLines = [mkCasesLine n cont k | Just (1, k) <- [c]]
       (ls, prem, hyps) = psArg (n + length casesLines) cont c concl a
       ls' = casesLines ++ ls
       (lss, prems, hypss, nf) = psArgs (nextline n ls') cont concl as
   in (ls' : lss, prem ++ prems, hyps ++ hypss, nf)

 -- an argument; the lines of the variables it binds over objects are
 -- premisses of the rule (eigenvariables), the lines of its hypotheses are not
 psArg :: Int -> [QIdent] -> Maybe (Int, Int) -> Exp -> Exp -> ([Line Exp], [Int], [Int])
 psArg n cont c concl arg = case arg of
   -- a function given as an argument (h (n => a), of h : for all families
   -- ...): an object, not a proof, no lines
   EAbs _ _ | ETyped _ t <- snd (splitAbs arg), not (headedBy identProof (snd (splitType t))) -> ([], [], [])
   EAbs _ _ ->
     let (binds, body) = splitAbs arg
         cont' = cont ++ map bind2ident binds
         -- the goal is the conclusion of the rule, stated where it differs
         -- from what the premiss proves (as in an introduction rule, not in
         -- an elimination rule, which passes its conclusion on); a case has none
         proves = case body of
           ETyped _ t -> Just t
           _ -> Nothing
         -- the first line has the conclusion of the rule as its goal; in a
         -- scope that begins with variables, the first hypothesis has what
         -- the scope proves ("let x be ... ; to prove that x in B, assume ...")
         bls = binderLines n cont' (fmap fst c) binds
         firstHypo = take 1 [i | (i, l) <- zip [0 :: Int ..] bls, headedBy identProof (formula (step l))]
         introduces = c == Nothing && proves /= Just concl
         introLines = [if introduces && i == 0 then l{goal = Just concl}
                       else if introduces && i `elem` firstHypo then l{goal = proves} else l
                      | (i, l) <- zip [0 :: Int ..] bls]
         bodyLines = ps (n + length introLines) cont' body
     in (introLines ++ bodyLines,
         [line l | l <- introLines, headedBy identElem (formula (step l))] ++
         [lastline bodyLines | not (null bodyLines)],
         [line l | l <- introLines, headedBy identProof (formula (step l))])
   -- an object (or a proposition) is not a premiss, and has no lines
   ETyped _ t | not (headedBy identProof (snd (splitType t))) -> ([], [], [])
   _ ->
     let ls = ps n cont arg
     in (ls, [lastline ls | not (null ls)], [])

 -- the lines that introduce the variables of a lambda; the first hypothesis
 -- of case k is marked as opening that case
 binderLines :: Int -> [QIdent] -> Maybe Int -> [Bind] -> [Line Exp]
 binderLines n cont' c binds =
   let vs = introducedBinders binds
       firstHypo = take 1 [v | (v, t) <- vs, headedBy identProof t]
   in [(mkLine (n + i) cont' t v [] []){mark = caseMark v}
      | (i, (v, t)) <- zip [0 ..] vs, let caseMark v = maybe NoMark CaseMark (if v `elem` firstHypo then c else Nothing)]

 -- an argument that is a hypothetical proof of the conclusion typ
 isCase :: Exp -> Exp -> Bool
 isCase typ a = case a of
   EAbs _ _ -> case splitAbs a of
     (binds, ETyped _ bodytyp) ->
       any (headedBy identProof . snd) (introducedBinders binds) && bodytyp == typ
     _ -> False
   _ -> False

 lastline = line . last
 nextline ln p = if null p then ln else lastline p + 1

 -- compress lines by dropping repeated hypotheses and repeated conclusions,
 -- and renumbering lines accordingly.  A conclusion is repeated if the same
 -- formula was concluded before in a context that is still open (its
 -- hypotheses and variables are among the present ones), so that the
 -- earlier line can be cited instead.
 -- A hypothesis or conclusion can be cited later only within its scope: where
 -- its context is a prefix of the present one (contexts grow by appending the
 -- variables bound), not in another case that binds a variable of the same name.
 compress :: Int -> [(Int, Int)] -> [((QIdent, Exp), Int, [QIdent])] -> [(Exp, Int, [QIdent])]
          -> [Line Exp] -> ([Line Exp], [(Int, Int)])
 compress gaps relines rehypos reconcls ls = case ls of
   ln : rest | isCasesLine ln ->  -- "we have n cases": kept, and not a conclusion to cite
     let nln = line ln - gaps
     in cons ln{line = nln} (compress gaps ((line ln, nln) : relines) rehypos reconcls rest)
   ln : rest | isHypoLine ln ->
     let key = (rule (step ln), formula (step ln)) -- a hypothesis is identified by its label and formula
     in case [k | (key', k, ctx) <- rehypos, key' == key, ctx `isPrefixOf` context ln] of
          k : _ ->  -- old hypothesis: drop this line, re-point its number to the first occurrence
            compress (gaps + 1) ((line ln, k) : relines) rehypos reconcls rest
          _ ->       -- new hypothesis: keep it, renumbering to close earlier gaps
            let nln = line ln - gaps
            in cons ln{line = nln}
               (compress gaps ((line ln, nln) : relines) ((key, nln, context ln) : rehypos) reconcls rest)
   ln : rest | k : _ <- [k | (f, k, ctx) <- reconcls, f == formula (step ln),
                              ctx `isPrefixOf` context ln] ->
     -- old conclusion: drop this line, re-point its number to the earlier one
     compress (gaps + 1) ((line ln, k) : relines) rehypos reconcls rest
   ln : rest ->
     let nln = line ln - gaps
         ds  = discharged (step ln) -- hypotheses closed here may be reused (as new) below
         rehypos' = [r | r@((h, _), _, _) <- rehypos, notElem h ds]
         -- and conclusions that depend on them can no longer be cited
         reconcls' = [r | r@(_, _, ctx) <- (formula (step ln), nln, context ln) : reconcls,
                          not (any (`elem` ds) ctx)]
     in cons (renumberLine nln relines ln)
        (compress gaps ((line ln, nln) : relines) rehypos' reconcls' rest)
   _ -> (ls, relines)

 cons l (ls, rels) = (l : ls, rels)

 -- a hypothesis line just cites an open assumption: no premisses, rule is a context variable
 isHypoLine ln = null (premisses ln) && elem (rule (step ln)) (context ln)
 isCasesLine ln = case mark ln of
   CasesMark _ -> True
   _ -> False

 -- change the line number and re-point all references to premiss line numbers
 renumberLine num relines ln = ln {
    premisses = [maybe p id (lookup p relines) | p <- premisses ln],
    closes = nub [maybe p id (lookup p relines) | p <- closes ln],
    line = num
    }

----------------------------
-- natural deduction trees
----------------------------

-- | The proof as a natural deduction tree (bussproofs), one node for each
-- line before compression: its formula, on the left the number of its line
-- in the proof text (the same number can occur several times, as the text
-- states a repeated conclusion or hypothesis once), on the right the rule
-- and the lines of the hypotheses it discharges.
proofTree :: (Exp -> String) -> [Line Exp] -> (Int -> Int) -> String
proofTree latex raw number = unlines $
  ["\\begin{prooftree}"] ++ node (last raw) ++ ["\\end{prooftree}"]
 where
  byLine = M.fromList [(line l, l) | l <- raw]
  hypo l = null (premisses l) && elem (rule (step l)) (context l)
  object l = headedBy identElem (formula (step l))
  premissLines l = [k | p <- premisses l, Just k <- [M.lookup p byLine]]
  subtree l = l : concatMap subtree (premissLines l)
  num l = "\\scriptstyle " ++ show (number (line l))
  fla l = latex (formula (step l))

  node l
    | hypo l = ["\\AxiomC{${" ++ num l ++ "}\\quad " ++ fla l ++ "$}"]
    | otherwise =
        let kids = filter (not . object) (premissLines l)
            dis = nub (map number (closes l))
        in (if null kids then ["\\AxiomC{}"] else concatMap node kids) ++
           [ "\\LeftLabel{$" ++ num l ++ "$}"
           , "\\RightLabel{$\\scriptstyle " ++ mathtt (printTree (rule (step l))) ++
               (if null dis then "" else "\\ (" ++ concat (intersperse "," (map show dis)) ++ ")") ++ "$}"
           , inference (length kids) ++ "{$" ++ fla l ++ "$}" ]

  inference n = case n of
    0 -> "\\UnaryInfC"
    1 -> "\\UnaryInfC"
    2 -> "\\BinaryInfC"
    3 -> "\\TrinaryInfC"
    4 -> "\\QuaternaryInfC"
    _ -> "\\QuinaryInfC"  --- bussproofs has at most five premisses

  mathtt s = "\\mathtt{" ++ concatMap (\c -> if c == '_' then "\\_" else [c]) s ++ "}"

----------------------------
-- printing
-----------------------------

-- a proof is a table of numbered lines: what is claimed, and why
prls :: (b -> [String]) -> [b] -> String
prls pr lns = unlines $
  "\\begin{tabular}{rp{0.62\\textwidth}l}" :
  [concat (intersperse " & " (pr ln)) ++ " \\\\" | ln <- lns] ++
  ["\\end{tabular}"] 

prle :: Line Exp -> [String]
prle ln
  | null (premisses ln) = [
      show (line ln) ++ ".",
      "\\verb#" ++ printTree (rule (step ln)) ++ " : " ++ printTree (formula (step ln)) ++ "#",
      "" ]
  | otherwise = [
      show (line ln) ++ ".",
      "\\verb#" ++ printTree (formula (step ln)) ++ "#",
      justification ln
      ]
  
-- | A line of the proof text with its formulas in Dedukti, indented
prld :: (Int, Line DkUnit) -> [String]
prld (depth, ln) = [
  show (line ln) ++ ".",
  concat (replicate depth "\\hspace*{1.5em}") ++ "\\verb#" ++ dkunit (formula (step ln)) ++ "#",
  justification ln
  ]
 where
  dkunit u = case u of
    DkCases n -> show n ++ " cases"
    DkCase k h a -> "case " ++ show k ++ ": " ++ printTree h ++ " : " ++ printTree a
    DkConclusion a -> printTree a
    DkHypos hs g -> concat (intersperse ", " (map hypo hs)) ++
                    maybe "" (\c -> "   goal: " ++ printTree c) g
  hypo h = case h of
    DkVars xs k -> concat (intersperse ", " (map printTree xs)) ++ " : " ++ printTree k
    DkProp x a -> printTree x ++ " : " ++ printTree a

prlu :: (GUnit -> String) -> Int -> Line GUnit -> [String]
prlu lin depth ln = [
  show (line ln) ++ ".",
  concat (replicate depth "\\hspace*{1.5em}") ++ lin (formula (step ln)),
  justification ln
  ]

-- why the line holds: the rule and the lines it is applied to, and the
-- hypotheses it closes
justification :: Line a -> String
justification ln
  | mark ln /= NoMark = ""                                          -- "we have n cases"
  | null (premisses ln) && elem (rule (step ln)) (context ln) = ""  -- a hypothesis or variable
  | null (premisses ln) = texttt (printTree (rule (step ln)))       -- a lemma without premisses
  | otherwise = unwords [
      texttt (printTree (rule (step ln))),
      concat (intersperse ", " (map show (premisses ln))),
      -- the lines of the hypotheses discharged, as in the trees
      case closes ln of
        [] -> ""
        dis -> "(" ++ concat (intersperse ", " (map show dis)) ++ ")"
      ]

texttt :: String -> String
texttt s = "\\texttt{" ++ concatMap (\c -> if c == '_' then "\\_" else [c]) s ++ "}"
  

---- TODO: pretty-printing on multiple lines
prt :: Exp -> String
prt exp = printTree exp

mathdisplay :: [Char] -> [Char]
mathdisplay s = "\\[" ++ s ++ "\\]"

verbatim :: String -> [Char]
verbatim s = "\\begin{verbatim}\n" ++ unlines (splitLines (words s)) ++ "\n\\end{verbatim}"

splitLines :: [String] -> [String]
splitLines ws = case splitAt 10 ws of
  (line, rest@(_:_)) -> unwords line : splitLines rest
  _ -> [unwords ws]

-- a document of the proofs, with the macros their sentences may use
prLatexFile :: [String] -> String -> String
prLatexFile macros string = unlines (
  ["\\documentclass{article}",
   "\\usepackage{amsfonts}",
   "\\usepackage{amssymb}",
   "\\usepackage{amsmath}",
   "\\usepackage[margin=2cm]{geometry}",  -- a proof line can be long
   "\\setlength\\parindent{0pt}",
   "\\setlength\\parskip{8pt}",
   "\\begin{document}"] ++
  macros ++
  [string,
   "\\end{document}"])

verbatimInline :: String -> String
verbatimInline s = "\\texttt{" ++ concatMap escape s ++ "}"
  where
    escape c = case c of
      '_' -> "\\_"
      '&' -> "\\&"
      '#' -> "\\#"
      '%' -> "\\%"
      '$' -> "\\$"
      '{' -> "\\{"
      '}' -> "\\}"
      '\\' -> "\\textbackslash{}"
      _ -> [c]

