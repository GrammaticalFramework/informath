instance UtilitiesSwe of Utilities =

open
  SyntaxSwe,
  (S=SyntaxSwe),
  ParadigmsSwe,
  (P=ParadigmsSwe),
  SymbolicSwe,
  MarkupSwe,
  (I=IrregSwe),
  (Extend=ExtendSwe),
  (M=MakeStructuralSwe),
  GrammarSwe,
  Formal,
  Prelude

in {

oper

  postAdvS : S -> Adv -> S = \s, adv -> s ** {s = \\o => s.s ! o ++ adv.s} ;
  displayLatexS : Symb -> S = \x -> symb (mkSymb ("$$" ++ x.s ++ "$$")) ;

  compoundCN : CN -> CN -> CN = \cn1, cn2 ->
    cn2 ** {s = \\n, d, c => (mkUtt cn1).s ++ Predef.BIND ++ cn2.s ! n ! d ! c} ;
  
  nameCompoundCN : PN -> CN -> CN = \pn, cn ->
    cn ** {s = \\n, d, c => (mkUtt (mkNP pn)).s ++ Predef.BIND ++ cn.s ! n ! d ! c} ;

  npGenNounNP : NP -> CN -> NP = \np, cn -> mkNP (Extend.GenNP np) cn ;

  
  negPol = negativePol ;

  strN : Str -> N = mkN ;
  strA : Str -> A = mkA ;
  strV : Str -> V = mkV ;
  strPN : Str -> PN = mkPN ;
  strPrep : Str -> Prep = mkPrep ;
  
  define_V2 : V2 = mkV2 (mkV "definiera") ;
  assume_VS : VS = mkVS (mkV "anta" "antar" "anta" "antog" "antagit" "antagen") ;
  type_CN : CN = mkCN (mkN "typ" "typer") ;
  case_N : N = mkN "fall" "fall" ;
  contradiction_N : N = mkN "kontradiction" "kontradictioner" ;
  then_Adv : Adv = ParadigmsSwe.mkAdv "så" ;
  thenText_Adv : Adv = ParadigmsSwe.mkAdv "då" ;
  such_that_Subj : Subj = mkSubj "så att" ;
  such_A : A = mkA "sådan" ;
  -- "such" as an AP with a "that" clause, agreeing with the CN
  suchThatCN : CN -> S -> CN = \cn, s ->
    mkCN (AdvAP (mkAP such_A) (S.mkAdv that_Subj s)) cn ;
  weNP : NP = we_NP ;
  assumeUtt : VP -> Utt = \vp -> mkUtt (mkImp vp) ;
  ArgKindNP : Type = NP ;
  toArgKindNP : NP -> ArgKindNP = \np -> np ;
  fromArgKindNP : ArgKindNP -> NP = \np -> np ;
  applied_to_Prep : Prep = mkPrep "applicerat på" ;
  defined_as_Prep : Prep = mkPrep "definierat som" ;
  function_N : N = mkN "funktion" "funktioner" ;
  predicate_N : N = mkN "predikat" "predikat" ;
  basic_type_CN : CN = mkCN (mkN "grundtyp" "grundtyper") ;
  algebraic_structure_CN : CN = mkCN (mkA "algebraisk") (mkN "struktur" "strukturer") ;
  map_V3 = mkV3 (mkV "avbilda") noPrep as_Prep ;
  say_VS = mkVS I.säga_V ;
  hold_V2 = mkV2 I.hålla_V for_Prep ;
  form_V2 = mkV2 (mkV "bilda") ;
  arbitrary_A = mkA "godtycklig" ;
  two_place_A = mkA "tvåställig" ;
  three_place_A = mkA "treställig" ;
  family_N = mkN "familj" "familjer" ;
  indexed_by_Prep = mkPrep "indexerad med" ;
  set_N = mkN "mängd" "mängder" ;
  proposition_N = mkN "påstående" ;
  
  iff_Subj : Subj = mkSubj "om och endast om" ;
  commaConj : Conj = M.mkConj "," ;

  basic_concept_Str = "grundbegrepp" ;
  by_cases_Str = "med fallanalys:" ;
  cases_if_Str = "om" ;
  cases_otherwise_Str = "annars" ;
  proof_Str = "bevis" ;
  axiom_Str = "axiom" ;
  theorem_Str = "teorem" ;
  definition_Str = "definition" ;

  instance_N = mkN "instans" "instanser" ;
  prove_VS = mkVS (mkV "bevisa") ;
  
  as_Prep : Prep = mkPrep "som" ;
  at_Prep : Prep = mkPrep "vid" ;
  over_Prep : Prep = mkPrep "over" ;
  

  let_Str : Bool => Str = \\_ => "låt" ;
  assuming_Str = "under följande antaganden:" ;

  mkSubj : Str -> Subj = \s -> lin Subj {s = s} ; ---- should be in RGL

  postAdvS : S -> Adv -> S = \s, adv -> s ** {s = \\o => s.s ! o ++ adv.s} ;
  all_following_S = mkS (mkCl (allNP following_conditions_CN) (mkA "uppfylld" "uppfyllt")) ;
  some_following_S = mkS (mkCl (mkNP (mkPN "åtminstone ett av följande villkor" neutrum)) (mkA "uppfylld" "uppfyllt")) ;
  equivalent_following_S = mkS (mkCl (mkNP aPl_Det following_conditions_CN) (mkA "ekvivalent")) ;
  following_conditions_CN : CN =
    mkCN (mkA "följande" "följande" "följande" "följande" "följande") (mkN "villkor" "villkor") ;

  imply_V2 : V2 = mkV2 (mkV "implicera") ;
  only_if_Subj : Subj = mkSubj "endast om" ;

  number_Noun = mkCN (mkN "tal" "tal") ;
  range_V3 = mkV3 I.gå_V from_Prep to_Prep ;
  sum_N = mkN "summa" ;
  where_Subj = mkSubj "där" ;

  given_A2 = mkA2 (mkA "given") as_Prep ;
  infinity_NP = mkNP (mkN "oändlighet") ;
  series_N = mkN "serie" "serier" ;
  integral_N = mkN "integral" ;

  latexSymbNP : Symb -> NP = \x ->
    symb (mkSymb ("$" ++ x.s ++ "$")) ;

  tal_N : N = mkN "tal" "tal" ;
  tom_A : A = mkA "tom" "tomt" "tomma" "tommare" "tommast" ;

  mängd_N = mkN "mängd" "mängder" ;
  element_N = mkN "element" "element" ;
  
}
