instance UtilitiesFre of Utilities =

open
  SyntaxFre,
  (S=SyntaxFre),
  ParadigmsFre,
  (P=ParadigmsFre),
  SymbolicFre,
  MarkupFre,
  (I=IrregFre),
  (E=ExtendFre),
  (Mk=MakeStructuralFre),
  (Ph=PhonoFre),
  (R=CommonRomance),
  ParamX,
  GrammarFre,
  Formal,
  Prelude

in {

oper

  postAdvS : S -> Adv -> S = \s, adv -> s ** {s = \\o => s.s ! o ++ adv.s} ;
  displayLatexS : Symb -> S = \x -> symb (mkSymb ("$$" ++ x.s ++ "$$")) ;

  compoundCN : CN -> CN -> CN = \cn1, cn2 ->
    mkCN cn2 (S.mkAdv genitive (mkNP aPl_Det cn1)) ;  -- ensemble de nombres ; modifier in plural
  
  nameCompoundCN : PN -> CN -> CN = \pn, cn ->
    mkCN cn (S.mkAdv genitive (mkNP pn)) ;  -- espace de Hilbert

  npGenNounNP : NP -> CN -> NP =
    \np, cn -> mkNP the_Det (mkCN cn (S.mkAdv genitive np)) ; -- la constante d'Euler

  
  negPol = negativePol ;
  
  strN : Str -> N = mkN ;
  strA : Str -> A = mkA ;
  strV : Str -> V = mkV ;
  strPN : Str -> PN = mkPN ;
  strPrep : Str -> Prep = \s -> case s of {  -- contracted: au, aux, du, des
    "à" => mkPrep "" dative ;
    "de" => mkPrep "" genitive ;
    x + " à" => mkPrep x dative ;
    x + " de" => mkPrep x genitive ;
    _ => mkPrep s
    } ;
  -- "que" and "si" before a proposition: "qu'il existe", "s'il existe"
  que_Str : Str = Ph.elisQue ;
  si_Str : Str = Ph.elisSi ;

  define_V2 : V2 = mkV2 (mkV "définir") ;
  assume_VS : VS = mkVS (mkV "supposer") ;
  type_CN : CN = mkCN (mkN "type" masculine) ;
  element_N : N = mkN "élément" ;
  case_N : N = mkN "cas" ;
  contradiction_N : N = mkN "contradiction" ;
  then_Adv : Adv = ParadigmsFre.mkAdv "alors" ;
  thenText_Adv : Adv = ParadigmsFre.mkAdv "alors" ;
  such_that_Subj : Subj = Mk.mkSubjSubj ("tel" ++ que_Str) ; -----
  -- agreeing with what it is said of: "une fonction f telle que", "des entiers a et b tels que"
  telQue_Subj : NP -> Subj = \np -> Mk.mkSubjSubj (telStr np.a.g np.a.n ++ que_Str) ;
  telStr : R.Gender -> ParamX.Number -> Str = \g, n -> case <g,n> of {
    <R.Masc, ParamX.Sg> => "tel" ;
    <R.Fem,  ParamX.Sg> => "telle" ;
    <R.Masc, ParamX.Pl> => "tels" ;
    <R.Fem,  ParamX.Pl> => "telles"
    } ;
  such_A : A = mkA "tel" ;
  -- "such" as an AP with a "that" clause, agreeing with the CN
  suchThatCN : CN -> S -> CN = \cn, s ->
    mkCN (AdvAP (mkAP such_A) (S.mkAdv that_Subj s)) cn ;
  weNP : NP = we_NP ;
  assumeUtt : VP -> Utt = \vp -> lets_Utt vp ;  -- "supposons que"
  ArgKindNP : Type = NP ;
  toArgKindNP : NP -> ArgKindNP = \np -> np ;
  fromArgKindNP : ArgKindNP -> NP = \np -> np ;
  applied_to_Prep : Prep = mkPrep "appliqué" dative ;
  defined_as_Prep : Prep = mkPrep "défini comme" ; ----
  function_N : N = mkN "fonction" ;
  predicate_N : N = mkN "prédicat" ;
  basic_type_CN : CN = mkCN type_CN (ParadigmsFre.mkAdv "de base") ;
  algebraic_structure_CN : CN = mkCN (mkA "algébrique") (mkN "structure" feminine) ;
  map_V3 = mkV3 I.envoyer_V accusative (mkPrep "sur") ; -- "envoie x sur y", as Godement's "amène P sur Q"
  say_VS = mkVS I.dire_V ;
  hold_V2 = mkV2 I.tenir_V for_Prep ; ----
  form_V2 = mkV2 (mkV "former") ;
  arbitrary_A = mkA "arbitraire" ;
  two_place_A = mkA "à deux places" "à deux places" "à deux places" "à deux places" ;
  three_place_A = mkA "à trois places" "à trois places" "à trois places" "à trois places" ;
  family_N = mkN "famille" ;
  indexed_by_Prep = mkPrep "à indices dans" ;  -- invariable: une famille, des familles à indices dans N
  set_N = mkN "ensemble" masculine ;
  combinaison_N = mkN "combinaison" feminine ;
  proposition_N = mkN "proposition" ;
  
  iff_Subj : Subj = Mk.mkSubj ("si et seulement" ++ si_Str) ;
  commaConj : Conj = Mk.mkConj "," ;

  by_cases_Str = "par des cas :" ;
  cases_if_Str = "si" ;
  cases_otherwise_Str = "sinon" ;
  proof_Str = "démonstration" ;
  axiom_Str = "axiome" ;
  theorem_Str = "théorème" ;
  definition_Str = "définition" ;
  basic_concept_Str = "concept de base" ;

  instance_N = mkN "instance" ;
  prove_VS = mkVS (mkV "démontrer") ;
  
  as_Prep : Prep = mkPrep "comme" ;
  at_Prep : Prep = dative ;
  over_Prep : Prep = on_Prep ;

  range_V3 = mkV3 I.aller_V from_Prep to_Prep ;
  
  let_Str : Bool => Str = table {False => "soit" ; True => "soient"} ;
  assuming_Str = "en supposant :" ;

  postAdvS : S -> Adv -> S = \s, adv -> s ** {s = \\o => s.s ! o ++ adv.s} ;
  all_following_S = mkS (mkCl (mkNP all_Predet (mkNP thePl_Det following_conditions_CN)) (mkA "satisfait")) ;
  some_following_S = mkS (mkCl (mkNP (mkPN "au moins une des conditions suivantes" feminine)) (mkA "satisfait")) ;
  equivalent_following_S = mkS (mkCl (mkNP thePl_Det following_conditions_CN) (mkA "équivalent")) ;
  following_conditions_CN : CN = mkCN (mkA "suivant") (mkN "condition" feminine) ;

  imply_V2 : V2 = mkV2 (mkV "impliquer") ;
  only_if_Subj : Subj = Mk.mkSubj ("seulement" ++ si_Str) ;

{-
  number_Noun = mkCN (mkN "tal" "tal") ;

  sum_N = mkN "summa" ;
  where_Subj = mkSubj "där" ;

  given_A2 = mkA2 (mkA "given") as_Prep ;
  infinity_NP = mkNP (mkN "oändlighet") ;
  series_N = mkN "serie" "serier" ;
  integral_N = mkN "integral" ;
-}

  latexSymbNP : Symb -> NP = \x ->
    symb (mkSymb ("$" ++ x.s ++ "$")) ;

  nombre_N : N = mkN "nombre" masculine ;
  tom_A : A = mkA "vide" ;

  ensemble_N = mkN "ensemble" masculine ;
  element_N = mkN "élément" ;
  
}
