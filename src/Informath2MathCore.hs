{-# LANGUAGE GADTs, KindSignatures, DataKinds #-}
{-# LANGUAGE LambdaCase #-}

module Informath2MathCore where

import Semantics (SemDefs, appSemDefs, inSituResults)
import Informath
import GodementSemantics (godementExpand, godementSem)

data SEnv = SEnv {varlist :: [String]}

initSEnv :: SEnv
initSEnv = SEnv {varlist = []}

-- used when no Kind is given e.g. as quantifier domain
unspecifiedKind :: GKind
unspecifiedKind = GNounKind (LexNoun "object_Noun")

newVar :: SEnv -> (GIdent, SEnv)
newVar senv = (xi, senv{varlist = x : varlist senv}) where
  x = head [x | x <- ["_h" ++ show i | i <- [0..]], notElem x (varlist senv)]
  xi = GStrIdent (GString x)
  
semantics :: SemDefs -> GJmt -> [GJmt]
semantics defs =
  concatMap (map classKinds . inSituResults . addCoercions . addParenth . splitClauses . sem initSEnv . godementSem . numberKinds)
  . godementExpand . removeFonts . appSemDefs defs

addCoercions :: Tree a -> Tree a
addCoercions t = case t of
  GAxiomJmt label hypos prop -> GAxiomJmt label (addCoercions hypos) (proofProp prop)  
  GThmJmt label hypos prop proof -> GThmJmt label (addCoercions hypos) (proofProp prop) proof
  GAxiomExpJmt label hypos exp kind -> GAxiomExpJmt label (addCoercions hypos) exp (elemKind kind)

---- TODO: check where exactly coercions are needed
  
  --AxiomPropJmt : Label -> ListHypo -> Prop -> Jmt ;
  --DefPropJmt : Label -> ListHypo -> Prop -> Prop -> Jmt ;
  --SuchThatKind : Ident -> Kind -> Prop -> Kind ;
  --AxiomKindJmt : Label -> ListHypo -> Kind -> Kind -> Jmt ;
  --DefExpJmt : Label -> ListHypo -> Exp -> Kind -> Exp -> Jmt ;
  --DefKindJmt : Label -> ListHypo -> Kind -> Kind -> Jmt ;

  GPropHypo prop -> GPropHypo (proofProp prop)
  GVarHypo ident kind -> GVarHypo ident (elemKind kind)
  GVarsHypo idents kind -> GVarsHypo idents (elemKind kind)
  _ -> composOp addCoercions t
 where
   proofProp prop = case prop of
     GProofProp _ -> prop
     _ -> GProofProp prop
   elemKind kind = case kind of
     GElemKind _ -> kind      -- already coerced: semantics may be applied twice
     _ -> GElemKind kind

removeFonts :: Tree a -> Tree a
removeFonts t = case t of
  GTextbfTerm term -> removeFonts term
  _ -> composOp removeFonts t

addParenth :: Tree a -> Tree a
addParenth t = case t of
  GAndProp (GListProp props) -> foldl1 GCoreAndProp (map addParenth props)
  GOrProp (GListProp props) -> foldl1 GCoreOrProp (map addParenth props)
  GIfProp a b -> GCoreIfProp (addParenth a) (addParenth b)
  GIffProp a b -> GCoreIffProp (addParenth a) (addParenth b)
  -- a variable with a condition (FormulaArgKind) has it as the premiss of an
  -- implication (for all) or the first conjunct (there exists)
  GAllProp (GListArgKind argkinds) prop ->
    foldr (\ (var, exp, cond) y -> GCoreAllProp exp var (maybe y (\c -> GCoreIfProp c y) cond))
        (addParenth prop)
        (concatMap semArgkindCond argkinds)
  GExistProp (GListArgKind argkinds) prop ->
    foldr (\ (var, exp, cond) y -> GCoreExistProp exp var (maybe y (\c -> GCoreAndProp c y) cond))
        (addParenth prop)
        (concatMap semArgkindCond argkinds)
  _ -> composOp addParenth t

-- | The variables of an argkind with their kinds and conditions
semArgkindCond :: GArgKind -> [(GIdent, GKind, Maybe GProp)]
semArgkindCond argkind = case argkind of
  GFormulaArgKind kind f | Just x <- boundVar f -> [(x, kind, Just (GFormulaProp f))]
  -- "for all groups G": for all sets G, if G is a group
  GIdentsArgKind (GClassKind n) (GListIdent xs) ->
    [(x, GNounKind (LexNoun "set_Noun"), Just (GNoun1Prop (GNounNoun1 n) (GTermExp (GIdentTerm x)))) | x <- xs]
  _ -> [(x, k, Nothing) | (x, k) <- semArgkind argkind]

semArgkind :: GArgKind -> [(GIdent, GKind)]
semArgkind argkind = case argkind of
  GIdentArgKind kind ident -> [(ident, kind)]
  GIdentsArgKind kind (GListIdent idents) -> [(ident, kind) | ident <- idents]
  GIndexedDeclarationArgKind (GInt i) ->
     [((GStrIdent (GString ("UNRESOLVED_" ++ show i))),
       GExpKind (GTermExp (GIdentTerm (GStrIdent (GString "UNRESOLVED_KIND")))))]
  GKindArgKind kind -> [(GStrIdent (GString "KIND_"), kind)]
  GBareIdentsArgKind (GListIdent idents) -> [(ident, unspecifiedKind) | ident <- idents]
  --- these should have been resolved in sem
  _ -> error ("semArgKind failure")


-- | The hypotheses of a hypothesis. A conjunction said with "and" is
-- several hypotheses, as in Lean and Mathlib ("let x be such that A and B",
-- "assume that A and B"); a conjunction that is one hypothesis is said "both A
-- and B" (BothAndProp, which sem makes a CoreAndProp, not split here).
-- | The adjectives of numbers and their nouns: "natural number" is natural_Noun
numberNouns :: [(String, String)]
numberNouns = [(a ++ "_Adj", a ++ "_Noun") | a <- ["natural", "integer", "rational", "real", "complex"]]

-- | "natural number", also parsed as the adjective natural and the noun number (as
-- "natural numbers" is), is the noun natural_Noun of the symbol table (Nat): so for
-- integer, rational, real, complex. Before godementSem, which makes AdjKind a SuchThatKind.
numberKinds :: Tree a -> Tree a
numberKinds t = case t of
  GAdjKind (LexAdj a) (GNounKind (LexNoun "number_Noun")) | Just n <- lookup a numberNouns ->
    GNounKind (LexNoun n)
  GNounKind (GAdjNounNoun (LexAdj a) (LexNoun "number_Noun")) | Just n <- lookup a numberNouns ->
    GNounKind (LexNoun n)
  GAdjKindHypo xs (LexAdj a) (GNounKind (LexNoun "number_Noun")) | Just n <- lookup a numberNouns ->
    GVarsHypo xs (GNounKind (LexNoun n))
  -- "let x and y be real numbers such that x < y"
  GAdjKindHypo xs (LexAdj a) (GBareSuchThatKind (GNounKind (LexNoun "number_Noun")) prop)
    | Just n <- lookup a numberNouns -> GVarsHypo xs (GBareSuchThatKind (GNounKind (LexNoun n)) (numberKinds prop))
  _ -> composOp numberKinds t

semHypo :: GHypo -> [GHypo]
semHypo hypo = concatMap coreVarHypos . concatMap classHypo $ case varsHypo hypo of
  -- "let A and (let) B": the hypotheses of both
  GAndLetHypo a b -> semHypo a ++ semHypo b
  -- a kind with a condition (Mizar's "real numbers such that x < y"): the condition as a hypothesis
  GAdjKindHypo xs adj (GBareSuchThatKind kind prop) ->
    semHypo (GAdjKindHypo xs adj kind) ++ map GPropHypo (conjuncts prop)
  GVarsHypo xs (GBareSuchThatKind kind prop) -> semHypo (GVarsHypo xs kind) ++ map GPropHypo (conjuncts prop)
  GAdjKindHypo xs@(GListIdent xx) adj kind ->
    GVarsHypo xs kind : [GPropHypo (GAdjProp adj (GTermExp (GIdentTerm x))) | x <- xx]
  GSuchThatHypo xs prop kind ->
    GVarsHypo xs kind : map GPropHypo (conjuncts prop)
  GPropHypo prop -> map GPropHypo (conjuncts prop)
  -- a bullet list: each item as an "assume that" of its own
  GItemsHypo items -> map GPropHypo (concatMap conjuncts (itemProps items))
  _ -> [hypo]
 where
  conjuncts p = case p of
    GAndProp (GListProp ps) -> concatMap conjuncts ps
    _ -> [p]

-- | A hypothesis of one variable as one of a list of them, as sem and semHypo
-- treat them (VarsHypo, BareVarsHypo of the extensions)
varsHypo :: GHypo -> GHypo
varsHypo h = case h of
  GVarHypo x k -> GVarsHypo (GListIdent [x]) k
  GBareVarHypo x -> GBareVarsHypo (GListIdent [x])
  _ -> h

-- | The MathCore hypotheses: one per variable (VarHypo, BareVarHypo)
coreVarHypos :: GHypo -> [GHypo]
coreVarHypos h = case h of
  GVarsHypo (GListIdent xs) k -> [GVarHypo x k | x <- xs]
  GBareVarsHypo (GListIdent xs) -> [GBareVarHypo x | x <- xs]
  _ -> [h]

-- | The propositions of a bullet list
itemProps :: GListPropItem -> [GProp]
itemProps (GListPropItem items) = [prop | GPropPropItem prop <- items]

-- | Quantifiers over a class of sets (ClassKind), wherever sem, addParenth or
-- the storage of in situ quantifiers made them: "for all sets G, if G is a
-- group, then P", "there exists a set G such that G is a group and P"
classKinds :: Tree a -> Tree a
classKinds t = case t of
  GCoreAllProp (GClassKind n) x p ->
    GCoreAllProp setKind x (GCoreIfProp (classProp n x) (classKinds p))
  GCoreExistProp (GClassKind n) x p ->
    GCoreExistProp setKind x (GCoreAndProp (classProp n x) (classKinds p))
  _ -> composOp classKinds t
 where
  setKind = GNounKind (LexNoun "set_Noun")
  classProp n x = GNoun1Prop (GNounNoun1 n) (GTermExp (GIdentTerm x))

-- | Variables of a class of sets (ClassKind): sets, and the assumptions that
-- they are of the class, "G is a group"
classHypo :: GHypo -> [GHypo]
classHypo h = case h of
  GVarsHypo xs@(GListIdent xx) (GClassKind n) ->
    GVarsHypo xs setKind : [GPropHypo (GNoun1Prop (GNounNoun1 n) (GTermExp (GIdentTerm x))) | x <- xx]
  _ -> [h]
 where
  setKind = GNounKind (LexNoun "set_Noun")


sem :: SEnv -> Tree a -> Tree a
sem env t = case t of

  -- a structure defined by extension is a structure whose first clauses are
  -- its carrier and its parent
  GExtensionJmt label kind parent x (GListArgKind args) prop ->
    sem env (extensionStructure label kind parent x args [prop])
  GExtensionPropJmt label kind parent x prop ->
    sem env (extensionStructure label kind parent x [] [prop])
  GExtensionDataJmt label kind parent x (GListArgKind args) ->
    sem env (extensionStructure label kind parent x args [])
  GExtensionHyposJmt label (GListHypo hypos) kind parent x (GListArgKind args) prop ->
    case sem env (extensionStructure label kind parent x args [prop]) of
      GStructureJmt l (GListClause cs) k ->
        GStructureJmt l (GListClause (concatMap (paramClauses env) hypos ++ cs)) k
      j -> j

  -- several conditions in one brace: the first that holds
  GCasesTerm (GListTermCase cases) other ->
    sem env (foldr (\ (GValueTermCase a cond) b -> GIfElseTerm cond a b) other cases)

  -- the equations of a definition by cases as formulas
  GTermsRewriteRule xs a b -> sem env (GRewriteRule xs (GTermExp a) (GTermExp b))
  GNoVarTermsRewriteRule a b -> sem env (GNoVarRewriteRule (GTermExp a) (GTermExp b))

  GLetFormulaHypo formula -> case (sem env formula) of
    GElemFormula (GListTerm terms) term | length xs == length terms ->
      GVarsHypo (GListIdent xs) (GExpKind (GTermExp term))
        where xs = [x | GIdentTerm x <- terms]
    -- "let $x \\in A$" read as a comparison
    GEquationFormula (GBinaryEquation (LexCompar "element_Compar") (GIdentTerm x) term) ->
      GVarsHypo (GListIdent [x]) (GExpKind (GTermExp term))
    _ -> GPropHypo (sem env (GFormulaProp (sem env formula)))
  -- "let $x, y \\in A$", as MathCore2Informath generates it for variables of A
  GLetDeclarationHypo decl -> case (sem env decl) of
    GElemDeclaration (GListTerm terms) term | length xs == length terms ->
      GVarsHypo (GListIdent xs) (sem env (GExpKind (GTermExp term)))
        where xs = [x | GIdentTerm x <- terms]
    -- "let $x, y : A$" (-typing), the same
    GTypingDeclaration (GListTerm terms) term | length xs == length terms ->
      GVarsHypo (GListIdent xs) (sem env (GExpKind (GTermExp term)))
        where xs = [x | GIdentTerm x <- terms]
    d -> GLetDeclarationHypo d
  -- a declaration as a statement, "$a \\in A$", "$c : T$" (-typing), and "there
  -- is an identification $c : T$": membership, the noun being only wording
  GDeclarationProp decl -> declarationProp (sem env decl)
  GThereIsDeclarationProp _ decl -> declarationProp (sem env decl)
  -- "let $x, y \\in A$ such that P", as MathCore2Informath generates it
  GLetDeclarationSuchThatHypo decl prop -> case sem env (GLetDeclarationHypo decl) of
    GVarsHypo xs kind -> sem env (GSuchThatHypo xs prop kind)
    _ -> GLetDeclarationSuchThatHypo (sem env decl) (sem env prop)
  GLetFormulaSuchThatHypo formula prop -> case (sem env formula) of
    GElemFormula (GListTerm terms) term | length xs == length terms ->
      sem env (GSuchThatHypo (GListIdent xs) prop (GExpKind (GTermExp term)))
        where xs = [x | GIdentTerm x <- terms]
    GEquationFormula (GBinaryEquation (LexCompar "element_Compar") (GIdentTerm x) term) ->
      sem env (GSuchThatHypo (GListIdent [x]) prop (GExpKind (GTermExp term)))
    f -> GLetFormulaSuchThatHypo f (sem env prop)
{- ----
  GIfProp cond@(GFormulaProp (GElemFormula (GListTerm terms) (GSetTerm set))) prop ->
    case getJustVarsFromTerms env terms of
      Just xs -> sem env (GAllProp (GListArgKind [GIdentsArgKind (GSetKind set) (GListIdent xs)]) prop)
      _ ->  GIfProp (sem env cond) (sem env prop)
-}      

  GDefinedAdjJmt label hypos exp adj prop ->
    sem env (GDefPropJmt label hypos (GAdjProp adj exp) prop)

  GListHypo hypos -> GListHypo (concatMap (semHypo . sem env . varsHypo) hypos)

  -- "for all $x > 0$ in $A$", "there exists $x > 0$ in $A$ such that"
  GBoundedInAllProp f set prop | Just x <- boundVar f ->
    sem env (GCoreAllProp (GExpKind set) x (GIfProp (GFormulaProp f) prop))
  GBoundedInExistProp f set prop | Just x <- boundVar f ->
    sem env (GCoreExistProp (GExpKind set) x (GAndProp (GListProp [GFormulaProp f, prop])))
  -- "$A \rightarrow B \rightarrow C$" as a kind is the function kind of the
  -- sets A and B to C, as MathCore2Informath.funKinds makes it
  GExpKind (GTermExp t@(GFunTypeTerm _ _)) ->
    let (args, val) = funTypeArgs t
    in sem env (GFunKind (GListArgKind [GKindArgKind (GElemKind (GExpKind (GTermExp a))) | a <- args])
                         (GElemKind (GExpKind (GTermExp val))))
  -- "function from A to B" is the function kind of the sets A and B: from
  -- the elements of A to the elements of B
  GFunExpKind a b ->
    sem env (GFunKind (GListArgKind [GKindArgKind (GElemKind (GExpKind a))]) (GElemKind (GExpKind b)))
  GIfProp cond prop -> case getAndProps cond of
    Just props -> sem env (foldr (\a b -> GIfProp a b) prop props)
    _ -> GIfProp (sem env cond) (sem env prop)

  GOnlyIfProp cond prop -> sem env (GIfProp cond prop)
  GFormulaImpliesProp cond prop ->
    sem env (GIfProp (GFormulaProp cond) (GFormulaProp prop))

  GExistNoProp argkinds prop -> GCoreNotProp (sem env (GExistProp argkinds prop))

  GPostQuantProp prop exp -> case sem env exp of
    GEveryIdentKindQuant ident kind ->
      sem env (GCoreAllProp kind ident prop)
    GIndefIdentKindQuant ident kind ->
      sem env (GCoreExistProp kind ident prop)
    GSomeIdentsKindQuant idents kind ->
      sem env (GExistProp (GListArgKind [GIdentsArgKind kind idents]) prop)
    GAllIdentsKindQuant idents kind ->
      sem env (GAllProp (GListArgKind [GIdentsArgKind kind idents]) prop)
    GNoIdentsKindQuant idents kind ->
      sem env (GAllProp (GListArgKind [GIdentsArgKind kind idents]) (GCoreNotProp prop))
    _ -> t ----TODO some cases: error ("sem not yet: " ++ showExpr [] (gf t))

  GAllProp argkinds prop -> GAllProp (sem env argkinds) (sem env prop)

  ---- TODO: generalize aggregation and in situ resolution to all predication functions
  GAdjProp adj (GQuantExp (GAllIdentsKindQuant (GListIdent [x]) kind)) ->
    sem env (GAllProp (GListArgKind [GIdentsArgKind kind (GListIdent [x])])
              (GAdjProp adj (GTermExp (GIdentTerm x))))
  GAdjProp adj (GQuantExp (GEveryIdentKindQuant x kind)) ->
    sem env (GAdjProp adj (GQuantExp (GAllIdentsKindQuant  (GListIdent [x]) kind)))
  GAdjProp adj (GQuantExp (GSomeIdentsKindQuant (GListIdent [x]) kind)) ->
    sem env (GExistProp (GListArgKind [GIdentsArgKind kind (GListIdent [x])])
              (GAdjProp adj (GTermExp (GIdentTerm x))))
  GAdjProp adj (GQuantExp (GIndefIdentKindQuant x kind)) ->
    sem env (GAdjProp adj (GQuantExp (GSomeIdentsKindQuant  (GListIdent [x]) kind)))
  GAdjProp adj (GQuantExp (GNoIdentsKindQuant (GListIdent [x]) kind)) ->
    sem env (GAllProp (GListArgKind [GIdentsArgKind kind (GListIdent [x])])
              (GNotAdjProp adj (GTermExp (GIdentTerm x))))

  GAdjProp adj (GQuantExp (GEveryKindQuant kind)) ->
    let (x, env') = newVar env
    in sem env'
      (GAllProp (GListArgKind [GIdentsArgKind kind (GListIdent [x])])
        (GAdjProp adj (GTermExp (GIdentTerm x))))
  GAdjProp adj (GQuantExp (GAllKindQuant kind)) ->
    sem env (GAdjProp adj (GQuantExp (GEveryKindQuant kind)))
  GAdjProp adj (GQuantExp (GSomeKindQuant kind)) ->
    let (x, env') = newVar env
    in sem env'
      (GExistProp (GListArgKind [GIdentsArgKind kind (GListIdent [x])])
        (GAdjProp adj (GTermExp (GIdentTerm x))))
  GAdjProp adj (GQuantExp (GIndefKindQuant kind)) ->
    sem env (GAdjProp adj (GQuantExp (GSomeKindQuant kind)))
  GAdjProp adj (GQuantExp (GNoKindQuant kind)) ->
    let (x, env') = newVar env
    in sem env'
      (GAllProp (GListArgKind [GIdentsArgKind kind (GListIdent [x])])
        (GNotAdjProp adj (GTermExp (GIdentTerm x))))

  -- "both x and y are A", "x is both A and B": one conjunction (see semHypo)
  GAdjProp (GBothAndAdj a b) exp ->
    GCoreAndProp (sem env (GAdjProp a exp)) (sem env (GAdjProp b exp))
  GAdjProp adj (GBothAndExp x y) ->
    GCoreAndProp (sem env (GAdjProp adj x)) (sem env (GAdjProp adj y))
  GNoun1Prop noun (GBothAndExp x y) ->
    GCoreAndProp (sem env (GNoun1Prop noun x)) (sem env (GNoun1Prop noun y))

  GAdjProp adj exp -> case sem env adj of
    GAndAdj (GListAdj adjs)  ->
      let sx = sem env exp
      in GAndProp (GListProp [GAdjProp adj sx | adj <- adjs])
    GOrAdj (GListAdj adjs)  ->
      let sx = sem env exp
      in GOrProp (GListProp [GAdjProp adj sx | adj <- adjs])
    GAdj2Adj adj2 exp2 ->
      GAdj2Prop adj2 (sem env exp) (sem env exp2)
    GAdj3Adj adj3 exp2 exp3 ->
      GAdj3Prop adj3 (sem env exp) (sem env exp2) (sem env exp3)
    sa -> case sem env exp of
      (GAndExp (GListExp exps)) ->
        GAndProp (GListProp [GAdjProp sa exp | exp <- exps])
      (GOrExp (GListExp exps)) ->
        GOrProp (GListProp [GAdjProp sa exp | exp <- exps])
      sexp -> GAdjProp sa sexp

  -- "x and y are A's", "x or y is an A", as MathCore2Informath.groupProps makes it
  GNoun1Prop noun exp -> case sem env exp of
    GAndExp (GListExp exps) ->
      GAndProp (GListProp [GNoun1Prop (sem env noun) x | x <- exps])
    GOrExp (GListExp exps) ->
      GOrProp (GListProp [GNoun1Prop (sem env noun) x | x <- exps])
    sexp -> GNoun1Prop (sem env noun) sexp

  GAdjCCollProp adj (GListExp [x, y]) -> GAdjCProp adj (sem env x) (sem env y)
  ---- TODO: AdjCColl properly implemented in Dedukti
  
  GAdjECollProp adj (GListExp xs) ->
    GAndProp (GListProp [GAdjEProp adj x y | (x, y) <- subsequentPairs (map (sem env) xs)])

  -- one conjunction, not split into hypotheses by semHypo
  GBothAndProp a b -> GCoreAndProp (sem env a) (sem env b)
  GBothAndAdj a b -> GAndAdj (GListAdj [sem env a, sem env b])
  GBothAndExp a b -> GAndExp (GListExp [sem env a, sem env b])

  -- bullet lists; a conjunction is one hypothesis here too. "The following are
  -- equivalent: P, Q, R" is P <-> Q and Q <-> R, as in GodementSemantics; never
  -- the nested P <-> (Q <-> R), which says something else
  GAllItemsProp items -> foldl1 GCoreAndProp (map (sem env) (itemProps items))
  GSomeItemsProp items -> GOrProp (GListProp (map (sem env) (itemProps items)))
  GEquivalentItemsProp items ->
    foldl1 GCoreAndProp [GIffProp p q | (p, q) <- subsequentPairs (map (sem env) (itemProps items))]

  GEitherOrProp a b -> GOrProp (GListProp [sem env a, sem env b])
  GEitherOrAdj a b -> GOrAdj (GListAdj [sem env a, sem env b])
  GEitherOrExp a b -> GOrExp (GListExp [sem env a, sem env b])

  GNotAdjProp adj exp -> GCoreNotProp (sem env (GAdjProp adj exp))
  GNotAdj2Prop adj x y -> GCoreNotProp (sem env (GAdj2Prop adj x y))
  GNotAdjCProp adj exps -> GCoreNotProp (sem env (GAdjCCollProp adj exps))
  GNotAdjEProp adj exps -> GCoreNotProp (sem env (GAdjECollProp adj exps))
  GNotNoun1Prop adj exp -> GCoreNotProp (sem env (GNoun1Prop adj exp))
  GNotNoun2Prop adj x y -> GCoreNotProp (sem env (GNoun2Prop adj x y))
  GNotNoun3Prop noun x y z -> GCoreNotProp (sem env (GNoun3Prop noun x y z))
  GNotVerbProp adj exp -> GCoreNotProp (sem env (GVerbProp adj exp))
  GNotVerb2Prop adj x y -> GCoreNotProp (sem env (GVerb2Prop adj x y))
  GNotAdvProp adv exp -> GCoreNotProp (sem env (GAdvProp adv exp))
  GNotAdv2Prop adv x y -> GCoreNotProp (sem env (GAdv2Prop adv x y))
  GNotAdvCProp adv exps -> GCoreNotProp (sem env (GAdvCCollProp adv exps))

  GPluralKindExp kind -> GKindExp kind
  -- "the sum of a, b and c" (MathCore2Informath.collectivize)
  GFunCCollExp f (GListExp exps) -> foldl1 (GFunCExp f) (map (sem env) exps)

  GKindArgKind kind -> 
    let (var, nenv) = newVar env
    in GIdentsArgKind (sem nenv kind) (GListIdent [var])

  GDisplayFormulaProp formula -> sem env (GFormulaProp formula)
  -- "A implies B" between propositions made formulas (MathCore2Informath.implied)
  GFormulaProp f | Just p <- formulaProp f -> sem env p
  
  GFormulaProp (GEquationFormula equation@(GChainEquation _ _ _)) -> case chainedEquations equation of
    triples -> GAndProp (GListProp
      [sem env (GFormulaProp (GEquationFormula (GBinaryEquation eqsign x y))) | (eqsign, x, y) <- triples])
  GFormulaProp (GElemFormula (GListTerm xs) y) -> case xs of
    [x] -> GNoun2Prop (LexNoun2 "element_Noun2")
              (sem env (GTermExp x)) (sem env (GTermExp y))
    _ -> GAndProp (GListProp [sem env (GFormulaProp (GElemFormula (GListTerm [x]) y)) | x <- xs])

{-
  GTermExp (GTSum3dots m m1 n) ->
    let
      [sm, sm1, sn] = map (sem env) [m, m1, n]
      (var, nenv) = newVar env
    in sem nenv (GTermExp (iqTest var m m1 n)) 
-}
  Gtimes_Term x y -> GOper2Term (LexOper2 "times_Oper2") (sem env x) (sem env y)
  GParenthTerm term -> sem env term

-- Naproche extensions
  GSupposePropHypo prop -> sem env (GPropHypo prop)
  GIffIffProp a b -> sem env (GIffProp a b)
  GCommaIffProp a b -> sem env (GIffProp a b)
  -- InverseIfProp a b is "b if a", CommaInverseIfProp a b "b, if a": both if a then b
  GInverseIfProp a b -> sem env (GIfProp a b)
  GCommaInverseIfProp a b -> sem env (GIfProp a b)
  GWeHaveProp prop -> sem env prop
  GNoCommaAllProp argkinds prop -> sem env (GAllProp argkinds prop)
  GBareIdentsArgKind idents -> sem env (GIdentsArgKind unspecifiedKind idents) ---- TODO: get from env
  GDeclarationArgKind declaration -> case sem env declaration of
   ---- TODO: check that all are idents
    GElemDeclaration (GListTerm terms) term ->
      GIdentsArgKind (GExpKind (GTermExp term)) (GListIdent [x | GIdentTerm x <- terms])
    _ -> t ---- error "cannot use declaration as argkind yet"
  GNoCommaExistProp argkinds prop ->
    sem env (GExistProp argkinds prop)
  GNoArticleExistProp argkind prop ->
    sem env (GExistProp (GListArgKind [argkind]) prop)
  GWeDefineAdjJmt label hypos exp adj prop ->
    sem env (GDefPropJmt label hypos (GAdjProp adj exp) prop)
  _ -> composOp (sem env) t

{- ----
-- trying to guess the summation term from given examples
iqTest :: GIdent -> GTerm -> GTerm -> GTerm -> GTerm
iqTest i mterm m1term nterm = case findTerm mterm m1term nterm of
  Just term -> term
  _ -> foldl1 (GAppOperTerm (LexOper "plus_Oper")) [mterm, m1term, unknownTerm, nterm]
 where
   findTerm mterm m1term nterm = case refactorTerms mterm nterm of
     Just (m, n, f) -> return (GTSigma i m n (f (GIdentTerm i))) ---- verify with m1term
     _ -> Nothing
   refactorTerms :: GTerm -> GTerm -> Maybe (GTerm, GTerm, GTerm -> GTerm)
   refactorTerms mterm nterm = case (mterm, nterm) of
     (GAppOperTerm f1 x1 y1, GAppOperTerm f2 x2 y2) | f1 == f2 -> case () of  --- special case: one binop
       _ | x1 == x2 && y1 /= y2 -> return (y1, y2, \y -> GAppOperTerm f1 x1 y)
       _ | x1 /= x2 && y1 == y2 -> return (x1, x2, \x -> GAppOperTerm f1 x y1)
     _ -> Nothing
-}


chainedEquations :: GEquation -> [(GCompar, GTerm, GTerm)]
chainedEquations equation = case equation of
  GChainEquation eqsign term equ ->
    let triples@((_, x, _):_) = chainedEquations equ
    in (eqsign, term, x) : triples
  GBinaryEquation eqsign term1 term2 ->
    [(eqsign, term1, term2)]

{-
ifs2hypos :: [GHypo] -> GProp -> ([GHypo], GProp)
ifs2hypos hs prop = case prop of
  GIfProp p q -> 
-}


-- identify exp lists that are just variable lists, possibly bindings
getJustVars :: SEnv -> GExp -> Maybe [GIdent]
getJustVars env exp = case exp of
  GTermExp (GIdentTerm x) -> Just [x]
  GAndExp (GListExp exps) -> do
    xss <- mapM (getJustVars env) exps
    return (concat xss)
  _ -> Nothing

getJustVarsFromTerms :: SEnv -> [GTerm] -> Maybe [GIdent]
getJustVarsFromTerms env terms = case terms of
  GIdentTerm x : ts ->  do
    xs <- getJustVarsFromTerms env ts
    return (x : xs)
  [] -> return []
  _ -> Nothing

mkAndProp :: [GProp] -> GProp
mkAndProp props = case props of
  [prop] -> prop
  _ -> GAndProp (GListProp props)


getAndProps :: GProp -> Maybe [GProp]
getAndProps prop = case prop of
  GAndProp (GListProp props) -> Just props
  _ -> Nothing

--- also in DMC
gExps :: [GExp] -> GExps
gExps exps = case exps of
  [exp] -> GOneExps exp
  _ -> GManyExps (GListExp exps)


--- used in iqTest when guessing summation terms 
unknownTerm :: GTerm
unknownTerm = GIdentTerm (GStrIdent (GString "UNKNOWN"))

-- used for decomposing AdjE over a list
subsequentPairs :: [b] -> [(b, b)]
subsequentPairs xs = [(xs !! k, xs !! (k+1)) | k <- [0..(length xs - 2)] ]

-- | The structure that an extension judgement abbreviates: "a monoid is a
-- semigroup M with an element 1 of M such that P" has the clauses "M is a
-- set", "M is a semigroup", "1 is an element of M" and P.
-- | Parameters of a structure, back from "let R be a semiring".
paramClauses :: SEnv -> GHypo -> [GClause]
paramClauses env h = case varsHypo h of
  GVarsHypo (GListIdent ys) (GNounKind n) | isStructureNoun n ->
    concat [[GVarClause y (GNounKind (LexNoun "set_Noun")),
             GPropClause (GProofProp (GNoun1Prop (GNounNoun1 n) (GTermExp (GIdentTerm y))))] | y <- ys]
  GVarsHypo (GListIdent ys) k -> [GVarClause y (sem env (GElemKind k)) | y <- ys]
  GPropHypo q -> [GPropClause (GProofProp (sem env q))]
  _ -> []
 where
  isStructureNoun n = case n of
    LexNoun "set_Noun" -> False
    _ -> True

-- | A conjunction said with "and" in a clause of a structure is several
-- clauses, one per field, as semHypo makes several hypotheses of it ("both A
-- and B", a CoreAndProp, is one); so is "for all x, A and B", whose fields
-- are "for all x, A" and "for all x, B". Before addParenth, which makes every
-- conjunction a CoreAndProp.
splitClauses :: Tree a -> Tree a
splitClauses t = case t of
  GListClause cs -> GListClause (concatMap splitClause cs)
  _ -> composOp splitClauses t

splitClause :: GClause -> [GClause]
splitClause c = case c of
  GPropClause (GProofProp p) -> map (GPropClause . GProofProp) (fields p)
  GPropClause p -> map GPropClause (fields p)
  _ -> [c]
 where
  fields :: GProp -> [GProp]
  fields p = case p of
    GAndProp (GListProp ps) -> concatMap fields ps
    GAllProp args q | qs@(_ : _ : _) <- fields q -> [GAllProp args r | r <- qs]
    GCoreAllProp k x q | qs@(_ : _ : _) <- fields q -> [GCoreAllProp k x r | r <- qs]
    _ -> [p]

extensionStructure :: GLabel -> GKind -> GKind -> GIdent -> [GArgKind] -> [GProp] -> GJmt
extensionStructure label kind parent x args props =
  GStructureJmt label (GListClause (
      [GVarClause x setKind, GPropClause (GProofProp (parentProp parent))]
      ++ [GVarClause y (GElemKind k) | (y, k) <- concatMap semArgkind args]
      ++ [GPropClause (GProofProp p) | p <- concatMap conjuncts props]))
    kind
 where
  setKind = GNounKind (LexNoun "set_Noun")
  parentProp k = case k of
    GNounKind n -> GNoun1Prop (GNounNoun1 n) (GTermExp (GIdentTerm x))
    _ -> GKindProp (GTermExp (GIdentTerm x)) k
  conjuncts p = case p of
    GAndProp (GListProp ps) -> ps
    _ -> [p]

-- | The arguments and the value of a symbolic function type A -> B -> C
funTypeArgs :: GTerm -> ([GTerm], GTerm)
funTypeArgs t = case t of
  GFunTypeTerm a b -> let (as, v) = funTypeArgs b in (a : as, v)
  _ -> ([], t)

-- | A formula built from propositions by MathCore2Informath.implied, as the
-- proposition: $\neg A$, $A \Rightarrow B$, a propositional variable;
-- Nothing for a formula of its own (an equation, a macro with a backslash)
formulaProp :: GFormula -> Maybe GProp
formulaProp f = case f of
  GNotFormula a -> Just (GCoreNotProp (asProp a))
  GAndFormula a b -> Just (GAndProp (GListProp [asProp a, asProp b]))
  GOrFormula a b -> Just (GOrProp (GListProp [asProp a, asProp b]))
  GIfFormula a b -> Just (GIfProp (asProp a) (asProp b))
  GIffFormula a b -> Just (GIffProp (asProp a) (asProp b))
  GMacroFormula (GStringMacro (GString "\\bot")) -> Just GFalseProp
  GMacroFormula (GStringMacro s@(GString (c : _))) | c /= '\\' -> Just (GIdentProp (GStrIdent s))
  _ -> Nothing
 where
  asProp g = maybe (GFormulaProp g) id (formulaProp g)

-- | The variable of a bounded quantifier, the left side of its comparison
boundVar :: GFormula -> Maybe GIdent
boundVar f = case f of
  GEquationFormula (GBinaryEquation _ (GIdentTerm x) _) -> Just x
  _ -> Nothing

-- | A declaration read as a proposition: membership, $a \\in A$
declarationProp :: GDeclaration -> GProp
declarationProp decl = case decl of
  GElemDeclaration ts term -> GFormulaProp (GElemFormula ts term)
  GTypingDeclaration ts term -> GFormulaProp (GElemFormula ts term)
  _ -> GDeclarationProp decl


-- | "A function", "a two-place function" (BareFunKind, ...), "a predicate"
-- (BarePredKind, ...), "a family indexed by N" (FamilyKind, ...), which
-- MathCore2Informath.bareQuantifiers makes of a function kind whose
-- arguments or value are of an implicit type (#IMPLICIT), as that
-- function kind again: one alternative for each choice of the implicit
-- kinds, for Dedukti to choose among by type checking
restoreBareFunKinds :: [GKind] -> Tree a -> [Tree a]
restoreBareFunKinds [] t = [t]
restoreBareFunKinds kinds t = case t of
  GBareFunKind -> funs 1
  GBareFun2Kind -> funs 2
  GBareFun3Kind -> funs 3
  GBarePredKind -> preds 1
  GBarePred2Kind -> preds 2
  GBarePred3Kind -> preds 3
  -- a family indexed by a set: from the elements of the set
  GFamilyKind a -> [GFunKind (GListArgKind [GKindArgKind (GElemKind (GExpKind a))]) val | val <- kinds]
  GFamily2Kind a b -> [GFunKind (GListArgKind [GKindArgKind (GElemKind (GExpKind a)), GKindArgKind (GElemKind (GExpKind b))]) val | val <- kinds]
  _ -> composOpM (restoreBareFunKinds kinds) t
 where
  funs :: Int -> [GKind]
  funs n = [GFunKind (GListArgKind (map GKindArgKind args)) val |
            args <- sequence (replicate n kinds), val <- kinds]
  -- a predicate: a function to propositions
  preds :: Int -> [GKind]
  preds n = [GFunKind (GListArgKind (map GKindArgKind args)) (GNounKind (LexNoun "proposition_Noun")) |
             args <- sequence (replicate n kinds)]
