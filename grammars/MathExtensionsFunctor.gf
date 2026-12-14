incomplete concrete MathExtensionsFunctor of MathExtensions =
  Categories,
  Terms
  **

open
  Syntax,
  Symbolic,
  Grammar,
  Extend,
  Utilities,
  Formal,
  CasesLayout,
  Prelude
in {

lincat
  [Adj] = Syntax.ListAP ;
  Pred = VP ;
  Quant = NP ;
  PropItem, [PropItem] = Text ;
  TermCase, [TermCase] = {s : Str} ;

lin
  FormulaProp formula = simpleProp (latexS (mkSymb formula.s)) ;
  
  DisplayFormulaProp formula = simpleProp (displayLatexS (mkSymb formula.s)) ;

  TermsRewriteRule idents patt term =
    mkUtt (Grammar.ExtAdvS (Syntax.mkAdv for_Prep idents.np) (equalTermsS patt term)) ;
  NoVarTermsRewriteRule patt term = mkUtt (equalTermsS patt term) ;

  FormulaImpliesProp a b = simpleProp (mkS (mkCl (latexNP (mkSymb a.s)) imply_V2 (latexNP (mkSymb b.s)))) ;

  IdentsArgKind kind idents = {cn = mkCN kind.cn idents.np ; adv = kind.adv ; isPl = idents.isPl} ;

  ExtensionJmt label kind parent ident fields prop =
    extensionText label kind (suchThatCN (withCN (carrierCN parent ident) fields) (partProp prop)) ;
  ExtensionPropJmt label kind parent ident prop =
    extensionText label kind (suchThatCN (carrierCN parent ident) (partProp prop)) ;
  ExtensionDataJmt label kind parent ident fields =
    extensionText label kind (withCN (carrierCN parent ident) fields) ;
  ExtensionHyposJmt label hypos kind parent ident fields prop =
    labelText label (thenText hypos
      (extensionS kind (suchThatCN (withCN (carrierCN parent ident) fields) (partProp prop)))) ;

oper
  -- a semigroup M
  carrierCN : {cn : CN ; adv : Syntax.Adv} -> Str -> CN = \parent, ident ->
    mkCN (useKind parent) (latexNP (mkSymb ident)) ;
  -- ... with an element 1 of M
  withCN : CN -> {sg, pl, neg : ArgKindNP} -> CN = \cn, fields ->
    mkCN cn (Syntax.mkAdv with_Prep (fromArgKindNP fields.sg)) ;
  -- a monoid is a CN
  extensionS : {cn : CN ; adv : Syntax.Adv} -> CN -> S = \kind, cn ->
    mkS (mkCl (mkNP a_Det (useKind kind)) (mkNP a_Det cn)) ;
  extensionText : LabelT -> {cn : CN ; adv : Syntax.Adv} -> CN -> Text = \label, kind, cn ->
    labelText label (mkText (extensionS kind cn)) ;

lin

  VarsHypo idents kind = Grammar.ImpP3 idents.np (mkVP (useKind kind)) ; 
  ClassKind noun = {cn = noun ; adv = lin Adv {s = []}} ;
  BareVarsHypo idents = Grammar.ImpP3 idents.np (mkVP arbitrary_A) ;
  BareFunKind = {cn = mkCN function_N ; adv = lin Adv {s = []}} ;
  BareFun2Kind = {cn = mkCN two_place_A function_N ; adv = lin Adv {s = []}} ;
  BareFun3Kind = {cn = mkCN three_place_A function_N ; adv = lin Adv {s = []}} ;
  BarePredKind = {cn = mkCN predicate_N ; adv = lin Adv {s = []}} ;
  BarePred2Kind = {cn = mkCN two_place_A predicate_N ; adv = lin Adv {s = []}} ;
  BarePred3Kind = {cn = mkCN three_place_A predicate_N ; adv = lin Adv {s = []}} ;
  FamilyKind a = {cn = mkCN family_N ; adv = Syntax.mkAdv indexed_by_Prep a} ;
  Family2Kind a b = {cn = mkCN family_N ; adv = Syntax.mkAdv indexed_by_Prep (mkNP and_Conj a b)} ;
  AdjKindHypo idents adj kind = Grammar.ImpP3 idents.np (mkVP (mkCN adj (useKind kind))) ; 

  SuchThatHypo idents prop kind = Grammar.ImpP3 idents.np (mkVP (suchThatCN (useKind kind) (partProp prop))) ; 


  AbsExp idents exp =
    mkNP the_Det (mkCN function_N (mkRS (mkRCl which_RP map_V3 idents.np exp))) ;

  ComprehensionTextTerm a x f =
    tconstant ("\\{" ++ x ++ "\\in" ++ top a ++
                "\\mid" ++ "\\text{" ++ (mkUtt (topProp f)).s ++ "}" ++ "\\}") ;

  IfElseTerm cond value other =
    bracedCases (caseRow cases_if_Str value cond) (top other) cases_otherwise_Str ;
  CasesTerm cases other = bracedCases cases.s (top other) cases_otherwise_Str ;
  ValueTermCase value cond = {s = caseRow cases_if_Str value cond} ;
  BaseTermCase a b = {s = a.s ++ b.s} ;
  ConsTermCase a as = {s = a.s ++ as.s} ;

  AndProp props = simpleProp (mkS and_Conj props) ;
  OrProp props = simpleProp (mkS or_Conj props) ;
  IfProp A B = simpleProp (Grammar.ExtAdvS (Syntax.mkAdv if_Subj (partProp A)) (mkS then_Adv (partProp B))) ;
  IffProp A B = simpleProp (Grammar.SSubjS (partProp A) iff_Subj (partProp B)) ;
  AllProp argkinds prop =
    simpleProp (Grammar.ExtAdvS (Syntax.mkAdv for_Prep (mkNP all_Predet (fromArgKindNP argkinds.pl))) (partProp prop)) ;
  ExistProp argkinds prop =
    simpleProp (Grammar.SSubjS (mkS (Extend.ExistsNP (fromArgKindNP argkinds.sg))) such_that_Subj (partProp prop)) ; 

  BareAllProp idents prop =
    simpleProp (Grammar.ExtAdvS (Syntax.mkAdv for_Prep (mkNP all_Predet idents.np)) (partProp prop)) ;
  BareExistProp idents prop =
    simpleProp (Grammar.SSubjS (mkS (Extend.ExistsNP idents.np)) such_that_Subj (partProp prop)) ;
  FormulaArgKind kind formula = {cn = mkCN kind.cn (latexNP (mkSymb formula.s)) ; adv = kind.adv ; isPl = False} ;
  BoundedInAllProp formula set prop =
    simpleProp (Grammar.ExtAdvS (Syntax.mkAdv for_Prep (mkNP all_Predet (boundedInNP formula.s set))) (partProp prop)) ;
  BoundedInExistProp formula set prop =
    simpleProp (Grammar.SSubjS (mkS (Extend.ExistsNP (boundedInNP formula.s set))) such_that_Subj (partProp prop)) ;
  FunExpKind a b = {
    cn = mkCN function_N ;
    adv = ccAdv (Syntax.mkAdv from_Prep a) (Syntax.mkAdv to_Prep b)
    } ;

  NotAdjProp adj exp = simpleProp (mkS negPol (mkCl exp adj)) ;
  NotAdj2Prop adj x y = simpleProp (mkS negPol (mkCl x (complAP adj.ap adj.prep y))) ;
  NotAdjCProp adj exps = simpleProp (mkS negPol (mkCl (mkNP and_Conj exps) adj)) ;
  NotAdjEProp adj exps = simpleProp (mkS negPol (mkCl (mkNP and_Conj exps) adj)) ;
  NotNoun1Prop noun exp = simpleProp (mkS negPol (mkCl exp noun)) ; 
  NotNoun2Prop rel x y = simpleProp (mkS negPol (mkCl x (complCN rel.cn rel.prep y))) ;
  NotNounCProp noun exps = simpleProp (mkS negPol (mkCl (mkNP and_Conj exps) noun)) ;
  NotVerbProp verb exp = simpleProp (mkS negPol (mkCl exp verb)) ; 
  NotVerb2Prop verb x y = simpleProp (mkS negPol (mkCl x (mkVP verb.vp (complAdv verb.prep y)))) ; 
  NotVerbCProp verb exps = simpleProp (mkS negPol (mkCl (mkNP and_Conj exps) verb)) ;
  NotAdvProp adv exp = simpleProp (mkS negPol (mkCl exp adv)) ;
  NotAdv2Prop adv x y = simpleProp (mkS negPol (mkCl x (complAdv adv y))) ;
  NotAdvCProp adv exps = simpleProp (mkS negPol (mkCl (mkNP and_Conj exps) adv)) ;

  AndAdj adjs = mkAP and_Conj adjs | mkAP both7and_DConj adjs ;
  OrAdj adjs = mkAP or_Conj adjs  | mkAP either7or_DConj adjs ;

  AndExp exps =  mkNP and_Conj exps | mkNP both7and_DConj exps ;
  OrExp exps = mkNP or_Conj exps | mkNP either7or_DConj exps ;

  BothAndProp x y = simpleProp (mkS both7and_DConj x.s y.s) ;
  EitherOrProp x y = simpleProp (mkS either7or_DConj x.s y.s) ;
  
  BothAndAdj x y = mkAP both7and_DConj x y ;
  EitherOrAdj x y = mkAP either7or_DConj x y ;
  
  BothAndExp x y = mkNP both7and_DConj x y ;
  EitherOrExp x y = mkNP either7or_DConj x y ;

  -- every item ends with a full stop, and so does the sentence, after the list;
  -- the latter is not shown (src/Lexing.hs)
  PropPropItem prop = prefixText item_str (propText prop) ;
  BasePropItem a b = mkText a b ;
  ConsPropItem a bs = mkText a bs ;
  ItemsHypo items = assumeUtt (mkVP assume_VS (latexItemsS items)) ;
  AllItemsProp items = simpleProp (followedByItems all_following_S items) ;
  SomeItemsProp items = simpleProp (followedByItems some_following_S items) ;
  EquivalentItemsProp items = simpleProp (followedByItems equivalent_following_S items) ;

  OnlyIfProp A B = simpleProp (Grammar.SSubjS (partProp A) only_if_Subj (partProp B)) ;
  InverseIfProp B A = simpleProp (Grammar.SSubjS (partProp A) if_Subj (partProp B)) ;

  ExistNoProp argkinds prop = simpleProp (Grammar.SSubjS (mkS (Extend.ExistsNP (fromArgKindNP argkinds.neg))) such_that_Subj (partProp prop)) ; 

  Adj2Adj rel y = complAP rel.ap rel.prep y ;
  Adj3Adj pred y z =
    complAP (complAP pred.ap pred.prep1 y) pred.prep2 z ;

  BaseAdj a b = mkListAP a b ;
  ConsAdj a bs = mkListAP a bs ;

  IndexedTermExp i = symb (mkSymb ("\\INDEXEDTERM {" ++ i.s ++ "}")) ;
  IndexedFormulaProp i = simpleProp (symb (mkSymb ("\\INDEXEDTERM {" ++ i.s ++ "}"))) ;
  IndexedLetFormulaHypo i = lin Utt {s = let_Str ! False ++ "\\INDEXEDTERM {" ++ i.s ++ "}"} ;
  IndexedLetFormulaSuchThatHypo i prop =
    lin Utt {s = let_Str ! False ++ "\\INDEXEDTERM {" ++ i.s ++ "}" ++ such_that_Subj.s ++ (mkUtt (partProp prop)).s} ;

-- Pathak's and more

  LetFormulaHypo formula = lin Utt {s = let_Str ! False ++ "$" ++ top formula ++ "$"} ;
  LetFormulaSuchThatHypo formula prop =
    lin Utt {s = let_Str ! False ++ "$" ++ top formula ++ "$" ++ such_that_Subj.s ++ (mkUtt (partProp prop)).s} ;

  PostQuantProp prop exp =
    simpleProp (postAdvS prop.s (Syntax.mkAdv for_Prep exp)) ; -- ambiguous: there is no complexProp in Informath

  LetDeclarationHypo decl = lin Utt {s = let_Str ! decl.isPl ++ "$" ++ decl.s ++ "$"} ;
  LetDeclarationSuchThatHypo decl prop =
    lin Utt {s = let_Str ! decl.isPl ++ "$" ++ decl.s ++ "$" ++ such_that_Subj.s ++ (mkUtt (partProp prop)).s} ;
  DeclarationProp decl = simpleProp (latexS (mkSymb decl.s)) ;
  ThereIsDeclarationProp noun decl =
    simpleProp (mkS (mkCl (mkNP a_Det (mkCN noun (latexNP (mkSymb decl.s)))))) ;

  DefinedAdjJmt label hypos exp adj prop =
    labelText (label)
      (thenText hypos (
        mkS (mkCl exp (mkVP (mkVP (passiveVP define_V2)
          <lin Adv (mkUtt (mkVP adj)) : Adv>) (Syntax.mkAdv if_Subj prop.s))))) ; 
  WeDefineAdjJmt label hypos exp adj prop =
    labelText (label)
      (thenText hypos (
        mkS (mkCl weNP (mkVP (mkVP (mkVP define_V2 exp)
          <lin Adv (mkUtt (mkVP adj)) : Adv>) (Syntax.mkAdv if_Subj prop.s))))) ; 

  PluralKindExp kind = mkNP thePl_Det (useKind kind) ;

  QuantExp quant = quant ;

  AllKindQuant kind = mkNP all_Predet (mkNP aPl_Det (useKind kind)) ;
  AllIdentsKindQuant idents kind = mkNP all_Predet (mkNP aPl_Det (mkCN (mkCN kind.cn idents.np) kind.adv)) ;

  EveryKindQuant kind =
    mkNP every_Det (mkCN kind.cn kind.adv) | mkNP all_Predet (mkNP aPl_Det (mkCN kind.cn kind.adv)) ;
  EveryIdentKindQuant ident kind = mkNP every_Det (mkCN (mkCN kind.cn (latexNP (mkSymb ident))) kind.adv) ;

  SomeKindQuant kind = mkNP someSg_Det (mkCN kind.cn kind.adv) ;
  SomeIdentsKindQuant idents kind = case idents.isPl of {
    False => mkNP someSg_Det (mkCN (mkCN kind.cn idents.np) kind.adv) ;
    True  => mkNP somePl_Det (mkCN (mkCN kind.cn idents.np) kind.adv)
    } ;
  IndefKindQuant kind = mkNP a_Det (mkCN kind.cn kind.adv) ;
  IndefIdentKindQuant ident kind = mkNP a_Det (mkCN (mkCN kind.cn (latexNP (mkSymb ident))) kind.adv) ;
  
  NoIdentsKindQuant idents kind = case idents.isPl of {
    False => mkNP no_Quant (mkCN (mkCN kind.cn idents.np) kind.adv) ;
    True  => mkNP (mkDet no_Quant pluralNum) (mkCN (mkCN kind.cn idents.np) kind.adv)
    } ;
  NoKindQuant kind = mkNP no_Quant (mkCN kind.cn kind.adv) ;

  AdjCCollProp adj exps = simpleProp (mkS (mkCl (mkNP and_Conj exps) adj)) ;
  AdjECollProp adj exps = simpleProp (mkS (mkCl (mkNP and_Conj exps) adj)) ;
  FunCCollExp f exps = mkNP the_Det (complCN f.cn f.prep (mkNP and_Conj exps)) ;
  AdvCCollProp adj exps = simpleProp (mkS (mkCl (mkNP and_Conj exps) adj)) ;

{- ----
  PredProp pred exp = simpleProp (mkS (mkCl exp pred)) ;
  AdjPred adj = mkVP adj ;
  VerbPred verb = verb ;
  Noun1Pred noun = mkVP noun ;
  KindPredKind kind pred = {cn = mkCN kind.cn (mkRS (mkRCl which_RP pred)) ; adv = kind.adv} ;
-}

oper
  equalTermsS : TermPrec -> TermPrec -> S = \a, b -> latexS (mkSymb (top a ++ "=" ++ top b)) ;

  itemsStr : Text -> Str = \items -> (embedText begin_itemize_str end_itemize_str items).s ;
  latexItemsS : Text -> S = \items -> symb (mkSymb (itemsStr items)) ;
  followedByItems : S -> Text -> S = \s, items -> postAdvS s (lin Adv {s = ":" ++ itemsStr items}) ;

  -- "$\epsilon > 0$ in $\mathbb{R}$"
  boundedInNP : Str -> NP -> NP = \f, set -> mkNP (latexNP (mkSymb f)) (Syntax.mkAdv in_Prep set) ;

}