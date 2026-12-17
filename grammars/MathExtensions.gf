abstract MathExtensions =
  Categories,
  Terms
  ** {

cat
  [Adj] {2} ;
  Pred ;
  TermCase ;        -- a value and its condition in a term by cases
  [TermCase] {2} ;
  PropItem ;        -- a proposition as an item of a bullet list
  [PropItem] {2} ;
----  [Pred] {2} ;
  Quant ;

fun
  FormulaProp : Formula -> Prop ;
  DisplayFormulaProp : Formula -> Prop ;
  FormulaImpliesProp : Formula -> Formula -> Prop ;

-- to introduce lists of idents
  IdentsArgKind : Kind -> [Ident] -> ArgKind ;

-- structures defined by extension: the defined kind, the parent kind, the
-- carrier, the new data and the new properties
  ExtensionJmt : Label -> Kind -> Kind -> Ident -> [ArgKind] -> Prop -> Jmt ;
      -- a monoid is a semigroup M with an element 1 of M such that P
  ExtensionPropJmt : Label -> Kind -> Kind -> Ident -> Prop -> Jmt ;
      -- a commutative group is a group G such that P
  ExtensionDataJmt : Label -> Kind -> Kind -> Ident -> [ArgKind] -> Jmt ;
      -- a monoid with an inverse operation is a monoid G with a function inv from G to G
  ExtensionHyposJmt : Label -> [Hypo] -> Kind -> Kind -> Ident -> [ArgKind] -> Prop -> Jmt ;
      -- let R be a semiring. a module over R is an additive commutative monoid M with ... such that P
    
-- the equations of a definition by cases when both sides are symbolic, as
-- formulas: "for $n$, $(n + 1)! = (n + 1) \times n!$", rather than "... is ..."
  TermsRewriteRule : [Ident] -> Term -> Term -> Rule ;
  NoVarTermsRewriteRule : Term -> Term -> Rule ;

  VarsHypo : [Ident] -> Kind -> Hypo ;
  -- a noun of a class of sets as a kind, as NLG says "let G be a group" for a
  -- set G of which "G is a group" is assumed: read like NounKind, but its
  -- semantics is the set and the assumption, not a variable of the kind
  ClassKind : Noun -> Kind ;
  BareVarsHypo : [Ident] -> Hypo ;  -- needed in proofs: let x be arbitrary
  -- a function kind whose arguments and value are all of an implicit type
  -- (#IMPLICIT): "let f be a function", "let g be a two-place function"
  BareFunKind, BareFun2Kind, BareFun3Kind : Kind ;
  -- the same with propositions as values: "let R be a predicate", "a two-place predicate"
  BarePredKind, BarePred2Kind, BarePred3Kind : Kind ;
  -- a function from a set to an implicit type: "let a be a family indexed by N",
  -- with two arguments "a family indexed by N and N"
  FamilyKind : Exp -> Kind ;
  Family2Kind : Exp -> Exp -> Kind ;
  AdjKindHypo : [Ident] -> Adj -> Kind -> Hypo ;
  SuchThatHypo : [Ident] -> Prop -> Kind -> Hypo ;
  
  AbsExp : [Ident] -> Exp -> Exp ;

-- comprehension with verbal condition

  ComprehensionTextTerm : Term -> Ident -> Prop -> Term ;

-- a term by cases, with a left brace: a condition (a formula: FormulaTerm), the
-- value if it holds and the value otherwise. A symbol table can give it to a
-- constant: ite : IfElseTerm
  IfElseTerm : Term -> Term -> Term -> Term ;
-- with more conditions, the first that holds (NLG, from nested IfElseTerm)
  CasesTerm : [TermCase] -> Term -> Term ;
  ValueTermCase : Term -> Term -> TermCase ;  -- the value, the condition

-- to remove parentheses around complex propositions and introduce lists
  AndProp : [Prop] -> Prop ;
  OrProp : [Prop] -> Prop ;
  IfProp : Prop -> Prop -> Prop ;
  IffProp : Prop -> Prop -> Prop ;
  AllProp : [ArgKind] -> Prop -> Prop ;
  ExistProp : [ArgKind] -> Prop -> Prop ; 
  ExistNoProp : [ArgKind] -> Prop -> Prop ;
  -- quantifiers over variables of an implicit type (#IMPLICIT), whose kind is not said
  BareAllProp : [Ident] -> Prop -> Prop ;    -- for all x and y, P
  BareExistProp : [Ident] -> Prop -> Prop ;  -- there exist x and y such that P
  -- a bounded quantifier's variable: the variable with its condition, a
  -- comparison, as one formula: "for all real numbers $\epsilon > 0$, P",
  -- "there exists an integer $q \neq 0$ such that P"
  FormulaArgKind : Kind -> Formula -> ArgKind ;
  -- the same over a set given by a symbol: "for all $\epsilon > 0$ in $\mathbb{R}$, P",
  -- "there exists $\delta > 0$ in $\mathbb{R}$ such that P"
  BoundedInAllProp : Formula -> Exp -> Prop -> Prop ;
  BoundedInExistProp : Formula -> Exp -> Prop -> Prop ;
  -- a function kind whose argument and value kinds are sets given by
  -- expressions: "function from A to B" rather than "function from elements
  -- of A to elements of B" (FunKind)
  FunExpKind : Exp -> Exp -> Kind ;

  NotAdjProp : Adj -> Exp -> Prop ;
  NotAdj2Prop : Adj2 -> Exp -> Exp -> Prop ;
  NotAdjCProp : AdjC -> [Exp] -> Prop ;
  NotAdjEProp : AdjE -> [Exp] -> Prop ;
  NotNoun1Prop : Noun1 -> Exp -> Prop ;
  NotNoun2Prop : Noun2 -> Exp -> Exp -> Prop ;
  NotNounCProp : NounC -> [Exp] -> Prop ;
  NotVerb2Prop : Verb2 -> Exp -> Exp -> Prop ;
  NotVerbCProp : VerbC -> [Exp] -> Prop ;
  NotVerbProp : Verb -> Exp -> Prop ;
  NotAdvProp : Adv -> Exp -> Prop ;
  NotAdv2Prop : Adv2 -> Exp -> Exp -> Prop ;
  NotAdvCProp : AdvC -> [Exp] -> Prop ;

  AndAdj : [Adj] -> Adj ;
  OrAdj : [Adj] -> Adj ;

  AndExp : [Exp] -> Exp ;
  OrExp : [Exp] -> Exp ;

  BothAndProp : Prop -> Prop -> Prop ;
  EitherOrProp : Prop -> Prop -> Prop ;

  BothAndAdj : Adj -> Adj -> Adj ;
  EitherOrAdj : Adj -> Adj -> Adj ;

  BothAndExp : Exp -> Exp -> Exp ;
  EitherOrExp : Exp -> Exp -> Exp ;

-- bullet lists of propositions, where "and", "or" or a nested "if and only if"
-- would be hard to read; a list must end its sentence, which NLG takes care of
  PropPropItem : Prop -> PropItem ;
  ItemsHypo : [PropItem] -> Hypo ;           -- assume that: each item is a hypothesis of its own
  AllItemsProp : [PropItem] -> Prop ;        -- all of the following hold:
  SomeItemsProp : [PropItem] -> Prop ;       -- at least one of the following holds:
  EquivalentItemsProp : [PropItem] -> Prop ; -- the following are equivalent:

  OnlyIfProp : Prop -> Prop -> Prop ;    -- A only if B <-> if A then B
  InverseIfProp : Prop -> Prop -> Prop ; -- InverseIfProp A B = "B if A" <-> if A then B

  Adj2Adj : Adj2 -> Exp -> Adj ;
  Adj3Adj : Adj3 -> Exp -> Exp -> Adj ;

-- for indexed parsing (terms in $...$ stored in a dictionary)

  IndexedTermExp : Int -> Exp ;
  IndexedFormulaProp : Int -> Prop ;
  IndexedLetFormulaHypo : Int -> Hypo ;
  IndexedLetFormulaSuchThatHypo : Int -> Prop -> Hypo ;  -- parsing: let \INDEXEDTERM{i} such that P

-- for Pathak's examples (and more)

  LetFormulaHypo : Formula -> Hypo ;
  LetFormulaSuchThatHypo : Formula -> Prop -> Hypo ;  -- let $x, y \in A$ such that P
  PostQuantProp : Prop -> Quant -> Prop ;

  LetDeclarationHypo : Declaration -> Hypo ;
  LetDeclarationSuchThatHypo : Declaration -> Prop -> Hypo ;  -- the same with a condition, in the number of the variables
  -- a typing as a statement (-typing): "$c : A$", and with the noun of the
  -- type family (#TYPENOUN Id identification_Noun): "there is an identification $c : x = y$"
  DeclarationProp : Declaration -> Prop ;
  ThereIsDeclarationProp : Noun -> Declaration -> Prop ;

  DefinedAdjJmt : Label -> [Hypo] -> Exp -> Adj -> Prop -> Jmt ;
  WeDefineAdjJmt : Label -> [Hypo] -> Exp -> Adj -> Prop -> Jmt ;

  PluralKindExp : Kind -> Exp ; -- the rationals


  QuantExp : Quant -> Exp ;
  
  AllKindQuant : Kind -> Quant ;
  AllIdentsKindQuant : [Ident] -> Kind -> Quant ;
  EveryKindQuant : Kind -> Quant ;
  EveryIdentKindQuant : Ident -> Kind -> Quant ;

  IdentsArgKind : Kind -> [Ident] -> ArgKind ;

  SomeKindQuant : Kind -> Quant ;
  SomeIdentsKindQuant : [Ident] -> Kind -> Quant ;
  IndefKindQuant : Kind -> Quant ;
  IndefIdentKindQuant : Ident -> Kind -> Quant ;

  NoIdentsKindQuant : [Ident] -> Kind -> Quant ;
  NoKindQuant : Kind -> Quant ;

  AdjCCollProp : AdjC -> [Exp] -> Prop ;
  AdjECollProp : AdjE -> [Exp] -> Prop ;
  FunCCollExp : FunC -> [Exp] -> Exp ;
  AdvCCollProp : AdvC -> [Exp] -> Prop ;

-- predicates as a general category
{- ----
  PredProp : Pred -> Exp -> Prop ;
  AdjPred : Adj -> Pred ;
  VerbPred : Verb -> Pred ;
  Noun1Pred : Noun1 -> Pred ;
  KindPredKind : Kind -> Pred -> Kind ;
-}

}