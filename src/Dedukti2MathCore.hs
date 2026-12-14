{-# LANGUAGE GADTs, KindSignatures, DataKinds #-}
{-# LANGUAGE LambdaCase #-}

module Dedukti2MathCore where

import Dedukti.AbsDedukti
import Dedukti.PrintDedukti
import Informath -- superset of MathCore
import CommonConcepts (lookupConstant, lookupConstantFull, stripConstant, unescapeConstant)
import CommonConcepts (expCats, propCats, kindCats, proofCats, symbolicCats, verbalCats)
import DeduktiTheoryAPI
import DeduktiOperations
import BuildConstantTable
import SpecialConstants
import Utils (mkLatexMathIdent)

import Data.Char
import DeduktiRules (substExp)
import qualified Data.Map as M
import qualified Data.Set as S

-- clean-up of remaining annotated idents
jmt2core :: Jmt -> GJmt
jmt2core = jmt2coreHiding []

-- | With the positions of the arguments that #HIDE hides in the applications
-- of the judgement's constant: its definiendum leaves them out too, so that
-- the constant's entry gets the arguments it gets everywhere else
jmt2coreHiding :: [Int] -> Jmt -> GJmt
jmt2coreHiding hidden = cleanup . jmt2jmtHiding hidden . introduceLocalDefinitions where

-- the variables of the hypotheses of a judgement left out, where they are of
-- an implicit type (#IMPLICIT): "Let m be a mathematical object" is not said
-- in a definition, whose definiendum still mentions m
hideHypoVars :: [QIdent] -> GJmt -> GJmt
hideHypoVars [] jmt = jmt
hideHypoVars xs jmt = Informath.composOp hide jmt where
  names = map (cleanup . ident2ident) xs
  hide :: Informath.Tree a -> Informath.Tree a
  hide t = case t of
    GListHypo hs -> GListHypo (concatMap keep hs)
    _ -> t
  keep :: GHypo -> [GHypo]
  keep h = case h of
    GVarsHypo (GListIdent ys) k ->
      [GVarsHypo (GListIdent zs) k | let zs = filter (`notElem` names) ys, not (null zs)]
    _ -> [h]

cleanup :: Informath.Tree a -> Informath.Tree a
cleanup t = case t of
  GStrIdent (GString s) -> GStrIdent (GString (unescapeConstant (stripConstant s)))
  GIdentLabel ident -> GIdentLabel (cleanup ident)
  _ -> Informath.composOp cleanup t

jmt2jmt :: Jmt -> GJmt
jmt2jmt = jmt2jmtHiding []

jmt2jmtHiding :: [Int] -> Jmt -> GJmt
jmt2jmtHiding hidden jmt = case jmt of
  JDef ident MTNone (MEExp exp) ->
    GDefUntypedExpJmt (LexLabel "definitionLabel") (ident2exp ident) (exp2exp exp)
  JDef ident@(QIdent sident) (MTExp typ) meexp ->
    let
      (hypos, kind) = splitType typ
      kindIsProp = kind == typeProp
      -- the kind, also when annotated (Prop&&Prop...): a proposition
      kindNamesProp = case kind of
        EIdent (QIdent k) -> stripConstant k == "Prop"
        _ -> False
      cat = guessGFCat ident typ
      ghypos = GListHypo (hypos2hypos hypos)
      hvars  = concatMap hypo2vars hypos
      approf = case lookupConstantFull sident of
        Just (_, _, _, d) -> case readProfile d of
          Just p -> appProfile p
	  _ -> id
        _ -> id
      definiendum = approf (foldl EApp (EIdent ident) [EIdent v | (i, v) <- zip [1..] hvars, notElem i hidden])
    in case cat of
      -- an element of a proposition-type (is-contr unit, is-contr an adjective):
      -- a theorem, whatever the constant's own entry
      -- (its definiens, a term, is not read as a proof text)
      _ | isPropType kind -> GAxiomJmt (ident2label ident) ghypos (exp2prop kind)
      _ | S.member cat proofCats -> case meexp of
       MEExp exp -> GThmJmt   (ident2label ident) ghypos (exp2prop kind) (exp2proof exp)
       _ ->         GAxiomJmt (ident2label ident) ghypos (exp2prop kind)
       
      _ | S.member cat expCats -> case meexp of
       -- a proposition without hypotheses: "P is the proposition that Q", not
       -- "P is a proposition defined as the proposition that Q"
       MEExp exp | kindNamesProp, null hypos ->
                    GDefUntypedExpJmt definitionLabel (exp2exp definiendum) (exp2exp exp)
       MEExp exp -> GDefExpJmt   definitionLabel ghypos (exp2exp definiendum) (exp2kind kind)
                                   (exp2exp (stripAbs hypos exp))
       _ ->         GAxiomExpJmt definitionLabel ghypos (exp2exp definiendum) (exp2kind kind) 

      _ | S.member cat kindCats -> case meexp of
       -- the definiens without the abstractions over the hypotheses, as for an Exp
       MEExp exp -> GDefKindJmt   definitionLabel ghypos (exp2kind definiendum) (exp2kind (stripAbs hypos exp))
       -- a structure kind with parameters (Str Ring -> Structure); the kind
       -- alone (perm : Structure) is declared as any kind is: a GF list of
       -- clauses cannot be empty
       _ | isStructureType kind, not (null hypos) -> GStructureJmt definitionLabel (GListClause (map hypo2clause hypos))
                                     (exp2kind definiendum)
       _ ->         GAxiomKindJmt definitionLabel ghypos (exp2kind definiendum) (exp2kind kind)

      _ | S.member cat propCats -> case meexp of
       MEExp exp -> GDefPropJmt   definitionLabel ghypos (exp2prop definiendum) (exp2prop exp)
       _ ->         GAxiomPropJmt definitionLabel ghypos (exp2prop definiendum)

      _ | cat == "MACRO" -> case meexp of
       MEExp exp | kindNamesProp, null hypos ->
                    GDefUntypedExpJmt definitionLabel (GTermExp (exp2term definiendum)) (exp2exp exp)
       MEExp exp
        | kindIsProp -> GDefPropJmt definitionLabel ghypos (exp2prop definiendum) (exp2prop exp)
        | otherwise  -> GDefExpJmt  definitionLabel ghypos (GTermExp (exp2term definiendum)) (exp2kind kind)
                                   (exp2exp (stripAbs hypos exp))
       _ ->         GAxiomExpJmt definitionLabel ghypos (GTermExp (exp2term definiendum)) (exp2kind kind) 

      _ | cat == "Compar" -> case meexp of
       MEExp exp -> GDefPropJmt   definitionLabel ghypos (exp2prop definiendum) (exp2prop exp)
       _ ->         GAxiomPropJmt definitionLabel ghypos (exp2prop definiendum)
       
      _ | S.member cat symbolicCats -> case meexp of
       MEExp exp | kindNamesProp, null hypos ->
                    GDefUntypedExpJmt definitionLabel (exp2exp definiendum) (exp2exp exp)
       MEExp exp -> GDefExpJmt   definitionLabel ghypos (exp2exp definiendum) (exp2kind kind)
                                   (exp2exp (stripAbs hypos exp))   
       _ ->         GAxiomExpJmt definitionLabel ghypos (exp2exp definiendum) (exp2kind kind) 
      _ -> error ("cannot convert category " ++ cat ++ " in " ++ printTree ident ++ " happened in " ++ printTree jmt)

  JStatic ident typ -> jmt2jmtHiding hidden (JDef ident (MTExp typ) MENone)
  JInj ident mtyp mexp -> jmt2jmtHiding hidden (JDef ident mtyp mexp)
  JThm ident mtyp mexp -> jmt2jmtHiding hidden (JDef ident mtyp mexp) 
  JRules rules -> GRewriteJmt (GListRule (map rule2rule rules))  
  _ -> error ("not yet: " ++ printTree jmt)

definitionLabel :: GLabel
definitionLabel = LexLabel "definitionLabel"

axiomLabel :: GLabel
axiomLabel = LexLabel "axiomLabel"

axiomUndefLabel :: QIdent -> GLabel
axiomUndefLabel ident = GIdentLabel (GStrIdent (GString ("Undefined_" ++ show ident)))

fgTree :: Gf a => String -> a
fgTree = fg . readGFTree

funListExp :: QIdent -> [Exp] -> GExp
funListExp ident exps = case ident of
  QIdent s -> case (lookupConstant s, exps) of
    (Just ("Name", c), []) -> GNameExp (fgTree c)
    (Just ("Fun", c), [x]) -> GFunExp (fgTree c) (exp2exp x)
    (Just ("Fun2", c), [x, y]) -> GFun2Exp (fgTree c) (exp2exp x) (exp2exp y)
    (Just ("Fun3", c), [x, y, z]) -> GFun3Exp (fgTree c) (exp2exp x) (exp2exp y) (exp2exp z)
    (Just ("FunC", c), [x, y]) -> GFunCExp (fgTree c) (exp2exp x) (exp2exp y)
    (Just ("Binder", c), [EAbs b y]) -> GBinderExp (fgTree c) (bind2coreIdent b) (exp2exp y) 
    (Just ("Binder1", c), [x, EAbs b y]) -> GBinder1Exp (fgTree c) (exp2kind x) (bind2coreIdent b) (exp2exp y) 
    (Just ("Binder2", c), [x, z, EAbs b y]) -> GBinder2Exp (fgTree c) (exp2exp x) (exp2exp z) (bind2coreIdent b) (exp2exp y)
    (Just (c, _), _) | S.member c kindCats -> GKindExp (funListKind ident exps)
    (Just (c, _), _) | S.member c propCats -> GPropExp (funListProp ident exps)
    (Just (c, _), _) | S.member c symbolicCats -> GTermExp (funListTerm ident exps)
    _ -> case exps of
      [] -> ident2exp ident
      _:_ | all symbolicArg exps -> GTermExp (appTerm ident exps)
      _:_ -> GAppExp (ident2exp ident) (gExps (map exp2exp exps))

-- a constant without an entry (or a variable) applied to arguments that are
-- formulas, as a formula, c(x, y), not "c applied to x and y"
appTerm :: QIdent -> [Exp] -> GTerm
appTerm ident exps = GAppFunctionTerm (GIdentFunction (ident2ident ident)) (GListTerm (map exp2term exps))

-- an argument that exp2term can write as a formula: applications and
-- abstractions of constants none of which has a verbal entry
symbolicArg :: Exp -> Bool
symbolicArg exp = case exp of
  EIdent (QIdent s) -> case lookupConstant s of
    Just (c, _) -> not (S.member c verbalCats) && not (S.member c propCats) && not (S.member c kindCats)
    Nothing -> True
  EApp f x -> symbolicArg f && symbolicArg x
  EAbs (BVar _) body -> symbolicArg body
  _ -> False

funListTerm :: QIdent -> [Exp] -> GTerm
funListTerm ident exps = case ident of
  QIdent s -> case (lookupConstant s, macroTerms s exps) of
    (Just ("Const", c), []) -> GConstTerm (fgTree c)
    (Just ("Oper", c), [x]) -> GOperTerm (fgTree c) x
    (Just ("Oper2", c), [x, y]) -> GOper2Term (fgTree c) x y
    (Just ("MACRO", c), []) -> GMacroTerm (macroIdent c)
    (Just ("MACRO", c), [x]) -> GApp1MacroTerm (macroIdent c) x
    (Just ("MACRO", c), [x, y]) -> GApp2MacroTerm (macroIdent c) x y
    (Just ("MACRO", c), [x, y, z]) -> GApp3MacroTerm (macroIdent c) x y z
    (Just ("MACRO", c), [x, y, z, u]) -> GApp4MacroTerm (macroIdent c) x y z u
    (Just ("MACRO", c), [a, b, x, y, z]) -> GApp5MacroTerm (macroIdent c) a b x y z
    -- more arguments: as a list (Terms: AppMacroTerm)
    (Just ("MACRO", c), ts@(_:_:_:_:_:_:_)) -> GAppMacroTerm (macroIdent c) (macroArgs ts)
    _ -> case exps of
      [] -> GIdentTerm (ident2ident ident)
      _:_ -> GAppFunctionTerm (GIdentFunction (ident2ident ident)) (GListTerm (map exp2term exps))

macroIdent fun = GStringMacro (GString (init (drop 2 fun)))  -- '\\foo' -> \foo


funListKind :: QIdent -> [Exp] -> GKind
funListKind ident exps = case ident of
  QIdent s -> case (lookupConstant s, exps) of
    (Just ("Noun", c), []) -> GNounKind (fgTree c)
    (Just ("Fam",  c), [x]) -> GFamKind (fgTree c) (exp2kind x) 
    (Just ("Fam2", c), [x, y]) -> GFam2Kind (fgTree c) (exp2kind x) (exp2kind y)
    (Just ("Dep",  c), [x]) -> GDepKind (fgTree c) (exp2exp x) 
    (Just ("Dep2", c), [x, y]) -> GDep2Kind (fgTree c) (exp2exp x) (exp2exp y)
    (Just ("DepC", c), [x, y]) -> GDepCKind (fgTree c) (exp2exp x) (exp2exp y)
    (Just (c, _), _) | S.member c expCats -> GExpKind (funListExp ident exps)
    (Just (c, _), _) | S.member c symbolicCats -> GExpKind (GTermExp (funListTerm ident exps))
    _ -> case exps of
      [] -> ident2kind ident
      _:_ | all symbolicArg exps -> GExpKind (GTermExp (appTerm ident exps))
      _:_ -> GExpKind (GAppExp (ident2exp ident) (gExps (map exp2exp exps)))


funListProp :: QIdent -> [Exp] -> GProp
funListProp ident exps = case ident of
  -- a constant binding a variable in a proposition: its body is a
  -- proposition, not a term (Filter.Eventually (x => P) F)
  QIdent s | Just ("PropBinder", c) <- lookupConstant s, [EAbs b y] <- exps ->
    GBinderProp (fgTree c) (bind2coreIdent b) (exp2prop y)
  QIdent s | Just ("ArgPropBinder", c) <- lookupConstant s, [EAbs b y, z] <- exps ->
    GArgBinderProp (fgTree c) (bind2coreIdent b) (exp2prop y) (exp2exp z)
  QIdent s -> case (lookupConstant s, map exp2exp exps) of
    (Just ("Adj", c), [x]) -> GAdjProp (fgTree c) x
    (Just ("Adj2", c), [x, y]) -> GAdj2Prop (fgTree c) x y
    (Just ("AdjC", c), [x, y]) -> GAdjCProp (fgTree c) x y
    (Just ("AdjE", c), [x, y]) -> GAdjEProp (fgTree c) x y
    (Just ("Adj3", c), [x, y, z]) -> GAdj3Prop (fgTree c) x y z
    (Just ("Adv", c), [x]) -> GAdvProp (fgTree c) x
    (Just ("Adv2", c), [x, y]) -> GAdv2Prop (fgTree c) x y
    (Just ("AdvC", c), [x, y]) -> GAdvCProp (fgTree c) x y
    (Just ("Verb", c), [x]) -> GVerbProp (fgTree c) x
    (Just ("Verb2", c), [x, y]) -> GVerb2Prop (fgTree c) x y
    (Just ("VerbC", c), [x, y]) -> GVerbCProp (fgTree c) x y
    (Just ("Noun1", c), [x]) -> GNoun1Prop (fgTree c) x
    (Just ("Noun2", c), [x, y]) -> GNoun2Prop (fgTree c) x y
    (Just ("Noun3", c), [x, y, z]) -> GNoun3Prop (fgTree c) x y z
    (Just ("NegNoun2", c), [x, y]) -> GNegNoun2Prop (fgTree c) x y
    (Just ("AdjC3", c), [x, y, z]) -> GAdjC3Prop (fgTree c) x y z
    (Just ("NounC", c), [x, y]) -> GNounCProp (fgTree c) x y
    (Just (c, _), _) | S.member c kindCats -> GExistKindProp (funListKind ident exps)
    (Just (c, _), _) | S.member c symbolicCats -> GFormulaProp (funListFormula ident exps)
    _ -> case exps of
      [] -> GIdentProp (ident2ident ident)
      _:_ | all symbolicArg exps ->
        GFormulaProp (GAppPredicateFormula (GIdentPredicate (ident2ident ident)) (GListTerm (map exp2term exps)))
      _:_ -> GAppProp (ident2ident ident) (gExps (map exp2exp exps)) ---- TODO: this causes "Gt holds for ..." etc
      
funListFormula :: QIdent -> [Exp] -> GFormula
funListFormula ident exps = case ident of
  QIdent s -> case (lookupConstant s, map exp2term exps) of
    (Just ("Compar", c), [x, y]) -> GEquationFormula (GBinaryEquation (fgTree c) x y)
    -- a macro gets the bound variables of its λ arguments as arguments of
    -- their own, as funListTerm gives them (\FilterEventually: x, body, filter)
    (Just ("MACRO", c), _) -> macroFormula c (macroTerms s exps)
    _ -> GMacroFormula (GStringMacro (GString ("NOTYET"++s)))
 where
  macroFormula c ts = case ts of
    [] -> GMacroFormula (macroIdent c)
    [x] -> GApp1MacroFormula (macroIdent c) x
    [x, y] -> GApp2MacroFormula (macroIdent c) x y
    [x, y, z] -> GApp3MacroFormula (macroIdent c) x y z
    [x, y, z, u] -> GApp4MacroFormula (macroIdent c) x y z u
    [a, b, x, y, z] -> GApp5MacroFormula (macroIdent c) a b x y z
    _ -> GAppMacroFormula (macroIdent c) (macroArgs ts)
    
hypoIdents :: GHypo -> [GIdent]
hypoIdents hypo = case hypo of
  GVarsHypo (GListIdent idents) _ -> idents
  GBareVarsHypo (GListIdent idents) -> idents
  _ -> []

hypos2hypos :: [Hypo] -> [GHypo]
hypos2hypos hypos = case hypos of
  HVarExp x p : hs | catExp p == "Prop" -> GPropVarHypo (ident2ident x) (exp2prop p) : hypos2hypos hs
  (HVarExp var kind) : hh -> case getVarsHypos kind hh of
    ([], _) -> GVarsHypo (GListIdent [ident2ident var]) (exp2kind kind) : hypos2hypos hh
    (xs, hs) -> GVarsHypo (GListIdent (map ident2ident (var:xs))) (exp2kind kind) : hypos2hypos hs
  HParVarExp var kind : hh -> hypos2hypos (HVarExp var kind : hh) 
  HExp prop : hh -> GPropHypo (exp2prop prop) : hypos2hypos hh
  HLetExp ident exp : hh -> GLocalHypo (GBareLetLocal (ident2ident ident) (exp2exp exp)) : hypos2hypos hh
  HLetTyped ident typ exp : hh -> GLocalHypo (GLetLocal (ident2ident ident) (exp2kind typ) (exp2exp exp)) : hypos2hypos hh
  [] -> []
 where
   getVarsHypos :: Exp -> [Hypo] -> ([QIdent], [Hypo])
   getVarsHypos kind hh = case hh of
     HVarExp x k : hs | k == kind ->
       let (xs, hhs) = getVarsHypos kind hs
       in (x:xs, hhs)
     HParVarExp x k : hs -> getVarsHypos kind (HVarExp x k : hs)
     _ -> ([], hh)

hypo2coreArgKind :: Hypo -> GArgKind
hypo2coreArgKind hypo = case hypo of
  HVarExp var kind | isWildIdent var -> 
    GKindArgKind (exp2kind kind)
  HVarExp var kind -> 
    GIdentsArgKind (exp2kind kind) (GListIdent [ident2ident var]) 
  HParVarExp var kind -> 
    hypo2coreArgKind (HVarExp var kind)
  HExp kind -> 
    GKindArgKind (exp2kind kind)

hypo2clause :: Hypo -> GClause
hypo2clause hypo = case hypo of
  HVarExp x p | catExp p == "Prop" -> GPropClause (exp2prop p)
  HVarExp x p -> GVarClause (ident2ident x) (exp2kind p)
  HParVarExp var kind -> hypo2clause (HVarExp var kind) 
  HExp p -> GPropClause (exp2prop p)
----  HLetExp ident exp : hh -> GLocalHypo (GBareLetLocal (ident2ident ident) (exp2exp exp)) : hypos2hypos hh
----  HLetTyped ident typ exp : hh -> GLocalHypo (GLetLocal (ident2ident ident) (exp2kind typ) (exp2exp exp)) : hypos2hypos hh
  _ -> error ("NOT YET: hypo2clause " ++ show hypo)

rule2rule :: Rule -> GRule
rule2rule rule = case rule of
  RRule [] patt exp ->
    GNoVarRewriteRule (patt2exp patt) (exp2exp exp)
  RRule pattbinds patt exp ->
    GRewriteRule
      (GListIdent (map ident2ident (pattbindIdents pattbinds)))
      (patt2exp patt) (exp2exp exp)

exp2kind :: Exp -> GKind
exp2kind exp = case specialDedukti2Informath callBacks exp of
 Just (expr, "Kind") -> fg expr
 Just (expr, "Exp") -> GExpKind (fg expr)
 _ -> case exp of
    -- an element of a set of functions (Agda's function type as the set of
    -- a quantifier): a function, "a family indexed by N"
    EApp (EIdent f) (EApp (EApp (EIdent (QIdent "Arr")) a) b) | f == identElem ->
      GFunKind (GListArgKind [GKindArgKind (exp2kind (EApp (EIdent identElem) a))])
               (exp2kind (EApp (EIdent identElem) b))
    EApp (EIdent f) x | f == identElem -> GElemKind (exp2kind x)
    -- the set of functions itself as a kind (the set of a quantifier)
    EApp (EApp (EIdent (QIdent "Arr")) a) b ->
      exp2kind (EApp (EIdent identElem) exp)
    -- a structure of a kind is of that kind: Str GroupS, a group
    EApp f x | isStructureKind f -> exp2kind x
    EApp _ _ -> case splitApp exp of
     (fun, args) -> case fun of
        EIdent ident -> funListKind ident args
        EAbs _ _ -> exp2kind (betaHead fun args)
    EIdent ident@(QIdent s) -> case lookupConstant s of  ---- TODO: more high level
      Just ("Noun", c) -> GNounKind (fgTree c)
      Just _ -> funListKind ident []
      _ -> ident2kind ident
    EFun _ _ -> case splitType exp of
      (hypos, body) ->
         GFunKind (GListArgKind (map hypo2coreArgKind hypos)) (exp2kind body)
    _ -> GExpKind (exp2exp exp)


exp2prop :: Exp -> GProp
exp2prop exp = case exp of
  -- an element of a proposition-type (catExp: is-contr A, with is-contr an
  -- adjective), read as a proof of the proposition: "A is contractible"
  EApp (EIdent f) x | isElemIdent f && catExp exp == "Prop" -> GProofProp (exp2prop x)
  _ -> exp2propSpecial exp

exp2propSpecial :: Exp -> GProp
exp2propSpecial exp = case specialDedukti2Informath callBacks exp of
  Just (expr, "Prop") -> fg expr
  Just (expr, "Kind") -> GExistKindProp (fg expr)
  _ -> case exp of
    EIdent ident -> funListProp ident [] ---- GIdentProp (ident2ident ident)
    EApp (EIdent f) x | f == identProof -> GProofProp (exp2prop x)
    EApp _ _ -> case splitApp exp of
     (fun, args) -> case fun of
        EIdent ident -> funListProp ident args
        EAbs _ _ -> exp2prop (betaHead fun args)
    EFun _ _ -> case splitType exp of
      (hypos, exp) ->
        GAllProp (GListArgKind (map hypo2coreArgKind hypos)) (exp2prop exp)
    EAbs _ _ -> case splitAbs exp of
      (_, body) -> (exp2prop body) ---- TODO find way to express binds here


callBacks :: CallBacks
callBacks = CallBacks {
  callBind = gf . bind2coreIdent,
  callIdent = gf . findExpIdent,
  callExp  = gf . exp2exp,
  callKind = gf . exp2kind,
  callProp = gf . exp2prop,
  callProof = gf . exp2proof,
  callTerm = gf . exp2term
  }

findExpIdent :: Exp -> GIdent
findExpIdent exp = case exp of
  EIdent x -> ident2ident x
  _ -> error $ "no ident from Exp " ++ printTree exp

exp2exp :: Exp -> GExp
exp2exp exp = case specialDedukti2Informath callBacks exp of
  Just (expr, "Exp") -> fg expr
  Just (expr, "Kind") -> GKindExp (fg expr)
  Just (expr, "Prop") -> GPropExp (fg expr)
  Just (expr, "Term") -> GTermExp (fg expr)
  _ -> case exp of
    EIdent ident@(QIdent s) -> case lookupConstant s of  ---- TODO: more high level 
      Just ("Name", c) -> GNameExp (fgTree c)
      Just _ -> funListExp ident []
      _ -> ident2exp ident

    -- a proposition as a term, as the body of a relation (x => y => Leq x y)
    EApp _ _ | catExp exp == "Prop" -> GPropExp (exp2prop exp)
    EApp _ _ -> case splitApp exp of
      (fun, args) -> case fun of
   {-
      EIdent identEnumset | length args == 1 -> case enum2list (head args) of
        Just exps@(_:_) -> GEnumSetExp (gExps (map exp2exp exps))
   Just [] -> GNameExp (LexName "emptyset_Name")
   _ -> GAppExp (exp2exp fun) (gExps (map exp2exp args))
   -}
        EIdent (QIdent n) | elem n digitFuns -> case getNumber fun args of
          Just s -> GTermExp (GNumberTerm (GInt (read s)))
          _ -> GAppExp (exp2exp fun) (gExps (map exp2exp args))
        EIdent ident@(QIdent _) -> funListExp ident args
        _ -> GAppExp (exp2exp fun) (gExps (map exp2exp args))      
    EAbs _ _ -> case splitAbs exp of
      (binds, body) -> GAbsExp (GListIdent (map bind2coreIdent binds)) (exp2exp body)
    EFun _ _ -> 
      case splitType exp of
        (hypos, valexp) ->
          GKindExp (GFunKind (GListArgKind (map hypo2coreArgKind hypos)) (exp2kind valexp))
    _ -> error ("not yet exp2exp: " ++ printTree exp)

exp2term :: Exp -> GTerm
exp2term exp = case specialDedukti2Informath callBacks exp of
  Just (expr, "Term") -> fg expr
  -- a proposition built with the connectives and quantifiers (the body of a
  -- set given by a property): as a formula
  _ | Just f <- exp2formulaM exp -> GFormulaTerm f
  _ -> case exp of
    EIdent ident@(QIdent s) -> case lookupConstant s of  ---- TODO: more high level 
      Just ("Const", c) -> GConstTerm (fgTree c)
      Just _ -> funListTerm ident []
      _ -> GIdentTerm (ident2ident ident)

    EApp (EAbs bind body) arg -> --- in case this appears: body[arg/x]
      GBetaRedexTerm (bind2coreIdent bind) (exp2term body) (exp2term arg)
    -- the type of the elements of a set, in a formula (a function type
    -- Elem A -> Elem B, an argument of a constant): the set A, not Elem(A)
    EApp (EIdent f) x | isElemIdent f -> exp2term x
    EApp _ _ -> case splitApp exp of
      (fun, args) -> case fun of
        EIdent ident@(QIdent n) | elem n digitFuns -> case getNumber fun args of
          Just s -> GNumberTerm (GInt (read s))
          _ -> funListTerm ident args
        EIdent ident@(QIdent _) -> funListTerm ident args
        -- (x => y => b) u v, left by an unfolding in a Lean statement: b[u/x, v/y]
        EAbs _ _ -> exp2term (betaHead fun args)
        _ -> error ("not yet exp2term on application: " ++ printTree exp)
   
    EAbs bind body -> GAbsTerm (bind2coreIdent bind) (exp2term body)

    EFun h b -> case hypo2type h of
      Just a -> GFunTypeTerm (exp2term a) (exp2term b)
      _ -> error ("not argument type from exp2term: " ++ printTree exp)
     
    _ -> error ("not yet exp2term: " ++ printTree exp)

-- | A proposition built with the connectives and quantifiers, as a formula,
-- if its atoms are formulas too (In_ x A, Eqt Obj x y, a predicate applied),
-- or a comparison;
-- a quantifier keeps its set, which bareQuantifiers drops if it is implicit
exp2formulaM :: Exp -> Maybe GFormula
exp2formulaM exp = case splitApp exp of
  (EIdent (QIdent c), args) -> case (stripConstant c, args) of
    ("and", [a, b]) -> GAndFormula <$> sub a <*> sub b
    ("or", [a, b]) -> GOrFormula <$> sub a <*> sub b
    ("if", [a, b]) -> GIfFormula <$> sub a <*> sub b
    ("iff", [a, b]) -> GIffFormula <$> sub a <*> sub b
    ("not", [a]) -> GNotFormula <$> sub a
    ("forall", [k, EAbs b body]) -> GAllInFormula (bind2coreIdent b) (exp2term k) <$> sub body
    ("exists", [k, EAbs b body]) -> GExistInFormula (bind2coreIdent b) (exp2term k) <$> sub body
    -- a comparison alone, as the condition of "if m = 0 then ... else ..."
    (_, [_, _]) | Just ("Compar", _) <- lookupConstant c -> Just (funListFormula (QIdent c) args)
    _ -> Nothing
  _ -> Nothing
 where
  sub e = case exp2formulaM e of
    Just f -> Just f
    Nothing -> atom e
  atom e = case splitApp e of
    (EIdent i@(QIdent s), es@(_:_)) -> case lookupConstant s of
      Just (cat, _) | S.member cat symbolicCats -> Just (funListFormula i es)
      Just _ -> Nothing
      _ | stripConstant s `elem` ["and", "or", "if", "iff", "not", "forall", "exists", "false"] -> Nothing
      _ -> Just (GAppPredicateFormula (GIdentPredicate (ident2ident i)) (GListTerm (map exp2term es)))
    _ -> Nothing

-- | The arguments of a constant as terms. A lambda is split into its
-- variables and body for a macro defined by its symbol alone (a binder macro,
-- \\HottPi{A}{x}{B}); for a form given inline with its arguments ($...#4...$,
-- whose profile lists them), each argument is one term, a lambda as such
macroTerms :: String -> [Exp] -> [GTerm]
macroTerms s exps = case lookupConstantFull s of
  Just (_, _, _, prof@('[':_)) | not (null prof) -> map exp2term exps
  _ -> concatMap exp2terms exps

exp2terms :: Exp -> [GTerm]
exp2terms exp = case exp of
  EAbs _ _ -> case splitAbs exp of
    (binds, body) -> [GIdentTerm (bind2coreIdent b) | b <- binds] ++ [exp2term body]
  _ -> [exp2term exp]


{- NEXT
exp2formula :: Exp -> GProp
exp2formula exp = case specialDedukti2Informath callBacks exp of
  Just (expr, "Prop") -> fg expr
  Just (expr, "Kind") -> GExistKindProp (fg expr)
  _ -> case exp of
    EIdent ident -> funListProp ident [] ---- GIdentProp (ident2ident ident)
    EApp (EIdent f) x | f == identProof -> GProofProp (exp2prop x)
    EApp _ _ -> case splitApp exp of
     (fun, args) -> case fun of
        EIdent ident -> funListProp ident args
        EAbs _ _ -> exp2formula (betaHead fun args)
    EFun _ _ -> case splitType exp of
      (hypos, exp) ->
        GAllProp (GListArgKind (map hypo2coreArgKind hypos)) (exp2prop exp)
    EAbs _ _ -> case splitAbs exp of
      (binds, body) -> (exp2prop body) ---- TODO find way to express binds here
-}


exp2proof :: Exp -> GProof
exp2proof exp = case specialDedukti2Informath callBacks exp of
  Just (expr, "Proof") -> fg expr
  _ -> case exp of
    EIdent ident -> GAppProof (GLabelProofExp (ident2label ident)) (GListProof []) 
    EApp _ _ -> case splitApp exp of
      (fun, args) ->
        GAppProof (exp2proofExp fun) (GListProof (map exp2proof args))
    EAbs _ _ -> case splitAbs exp of
      (binds, body) -> GAbsProof (GListHypo (map bind2coreHypo binds)) (exp2proof body)
    _ -> GAppProof (GLabelProofExp
           (ident2label (QIdent ("{|ERROR_exp2proof" ++ printTree exp ++ "|}")))) (GListProof []) 
----    _ -> error ("not yet exp2proof: " ++ printTree exp)

exp2proofExp :: Exp -> GProofExp
exp2proofExp exp = case exp of
  EIdent ident -> GLabelProofExp (ident2label ident)
  EApp _ _ -> case splitApp exp of
    (fun, args) ->
      GAppProofExp (exp2proofExp fun) (gExps (map exp2exp args))
  EAbs _ _ -> case splitAbs exp of
    (binds, body) -> GAbsProofExp (GListHypo (map bind2coreHypo binds)) (exp2proofExp body)
  _ -> error ("not yet exp2proofExp: " ++ printTree exp)

patt2exp :: Patt -> GExp
patt2exp = exp2exp . patt2dexp where
  patt2dexp :: Patt -> Exp
  patt2dexp patt = case patt of
    PVar ident -> EIdent ident
    PApp _ _ -> case splitPatt patt of
      (fun, args) -> case fun of
        PVar ident ->
          foldl EApp (EIdent ident) (map patt2dexp args)
    PBracket p -> patt2dexp p --- ?
    PBind bind p -> EAbs bind (patt2dexp p)

ident2ident :: QIdent -> GIdent
ident2ident ident = case ident of
  QIdent s -> GStrIdent (GString (mkLatexMathIdent (unescapeConstant (stripConstant s))))
  
ident2identRaw :: QIdent -> GIdent
ident2identRaw ident = case ident of
  QIdent s -> GStrIdent (GString s)

ident2exp :: QIdent -> GExp
ident2exp ident = case ident of
  QIdent [d] | isDigit d -> GTermExp (GNumberTerm (GInt (read [d])))
  QIdent s -> case lookupConstant s of
    Just ("Name", c) -> GNameExp (fgTree c)
    _ -> GTermExp (GIdentTerm (ident2ident ident))

ident2label :: QIdent -> GLabel
ident2label ident = case ident of
  QIdent s -> case lookupConstant s of
    Just ("Label", c) -> fgTree c
    _ -> GIdentLabel (ident2identRaw ident)

ident2kind :: QIdent -> GKind
ident2kind ident = case ident of
  QIdent s -> case lookupConstant s of
    Just ("Noun", c) -> GNounKind (fgTree c)
    _ -> GExpKind (GTermExp (GIdentTerm (ident2ident ident)))

-- | The β-reduction of an abstraction applied to arguments, as far as there are arguments.
betaHead :: Exp -> [Exp] -> Exp
betaHead f args = case (f, args) of
  (EAbs b body, a : as) -> betaHead (substExp (M.singleton (bindVar' b) a) body) as
  _ -> foldl EApp f args
 where
  bindVar' :: Bind -> QIdent
  bindVar' b = case b of
    BVar x -> x
    BTyped x _ -> x
    BLet x _ _ -> x

bind2coreIdent :: Bind -> GIdent
bind2coreIdent = ident2ident . bind2ident

-- needed in proofs by abstraction
bind2coreHypo :: Bind -> GHypo
bind2coreHypo bind = case bind of
  BTyped x exp | isWildIdent x ->
    GPropHypo (exp2prop exp)  
  BTyped var exp ->
    GVarsHypo (GListIdent [ident2ident var]) (exp2kind exp)  
  BVar var ->  
    GBareVarsHypo (GListIdent [ident2ident var])

-- | Elem P, where P is a proposition by its symbol table entry (an adjective)
isPropType :: Exp -> Bool
isPropType e = case e of
  EApp (EIdent f) _ -> isElemIdent f && catExp e == "Prop"
  _ -> False

-- | The arguments of a macro applied to more than five, as a list
macroArgs :: [GTerm] -> GMacroArgs
macroArgs ts = case ts of
  [t] -> GOneMacroArg t
  t : rest -> GConsMacroArg t (macroArgs rest)
  [] -> error "macroArgs: no arguments"
