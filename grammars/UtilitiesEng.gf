instance UtilitiesEng of Utilities =

open
  SyntaxEng,
  (S=SyntaxEng),
  ParadigmsEng,
  (P=ParadigmsEng),
  SymbolicEng,
  MarkupEng,
  (I=IrregEng),
  (Extend=ExtendEng),
  (X=ExtraEng),
  GrammarEng,
  Formal,
  Prelude

in {

oper

  postAdvS : S -> Adv -> S = \s, adv -> s ** {s = s.s ++ adv.s} ;
  displayLatexS : Symb -> S = \x -> symb (mkSymb ("$$" ++ x.s ++ "$$")) ;

  compoundCN : CN -> CN -> CN = \cn1, cn2 -> X.CompoundCN cn1 cn2 ;
  
  nameCompoundCN : PN -> CN -> CN = \pn, cn ->
    cn ** {s = \\n, c => (mkUtt (mkNP pn)).s ++ cn.s ! n ! c} ;

  npGenNounNP : NP -> CN -> NP = \np, cn -> mkNP (Extend.GenNP np) cn ;

  negPol : Pol = Extend.UncontractedNeg ;
  
  strN : Str -> N = mkN ;
  strA : Str -> A = mkA ;
  strV : Str -> V = mkV ;
  strPN : Str -> PN = mkPN ;
  strPrep : Str -> Prep = mkPrep ;

  define_V2 : V2 = mkV2 (mkV "define") ;
  assume_VS : VS = mkVS (mkV "assume") ;
  element_N : N = mkN "element" ;
  type_CN : CN = mkCN (mkN "type") ;
  case_N : N = mkN "case" ;
  contradiction_N : N = mkN "contradiction" ;
  then_Adv : Adv = ParadigmsEng.mkAdv "then" ;
  thenText_Adv : Adv = ParadigmsEng.mkAdv "then" ;
  such_that_Subj : Subj = mkSubj "such that" ; --- to be depr
  such_A : A = mkA "such" ;
  -- "such" as an AP with a "that" clause, agreeing with the CN
  suchThatCN : CN -> S -> CN = \cn, s ->
    mkCN (AdvAP (mkAP such_A) (S.mkAdv that_Subj s)) cn ;
  weNP : NP = we_NP ;
  assumeUtt : VP -> Utt = \vp -> mkUtt (mkImp vp) ;
  ArgKindNP : Type = NP ;
  toArgKindNP : NP -> ArgKindNP = \np -> np ;
  fromArgKindNP : ArgKindNP -> NP = \np -> np ;
  applied_to_Prep : Prep = mkPrep "applied to" ;
  defined_as_Prep : Prep = mkPrep "defined as" ;
  function_N : N = mkN "function" ;
  predicate_N : N = mkN "predicate" ;
  basic_type_CN : CN = mkCN (mkA "basic") (mkN "type") ;
  algebraic_structure_CN : CN = mkCN (mkA "algebraic") (mkN "structure") ;
  map_V3 = mkV3 (mkV "map") noPrep to_Prep ;
  say_VS = mkVS I.say_V ;
  hold_V2 = mkV2 I.hold_V for_Prep ;
  form_V2 = mkV2 (mkV "form") ;
  arbitrary_A = mkA "arbitrary" ;
  two_place_A = mkA "two-place" ;
  three_place_A = mkA "three-place" ;
  family_N = mkN "family" ;
  indexed_by_Prep = mkPrep "indexed by" ;
  set_N = mkN "set" ;
  proposition_N = mkN "proposition" ;

  iff_Subj : Subj = mkSubj "if and only if" ;
  commaConj : Conj = mkConj "," ;

  basic_concept_Str = "basic concept" ;
  by_cases_Str = "by cases:" ;
  cases_if_Str = "if" ;
  cases_otherwise_Str = "otherwise" ;
  proof_Str = "proof" ;
  axiom_Str = "axiom" ;
  theorem_Str = "theorem" ;
  definition_Str = "definition" ;

  instance_N = mkN "instance" ;
  prove_VS = mkVS (mkV "prove") ;

  as_Prep : Prep = mkPrep "as" ;
  at_Prep : Prep = mkPrep "at" ;
  over_Prep : Prep = mkPrep "over" ;

  range_V3 = mkV3 (mkV "range") from_Prep to_Prep ;

  let_Str : Bool => Str = \\_ => "let" ;

  assuming_Str = "assuming:" ;
  
  all_following_S = mkS (mkCl (mkNP aPl_Det (mkN "all of the following" "all of the following")) I.hold_V) ;
  some_following_S = mkS (mkCl (mkNP (mkPN "at least one of the following")) I.hold_V) ;
  equivalent_following_S = mkS (mkCl (mkNP thePl_Det (mkN "following" "following")) (mkA "equivalent")) ;

  imply_V2 : V2 = mkV2 (mkV "imply") ;
  only_if_Subj : Subj = mkSubj "only if" ;

  sum_N = mkN "sum" ;
  where_Subj = mkSubj "where" ;
  number_N = mkN "number" ;
  given_A2 = mkA2 (mkA "given") as_Prep ;
  as_Prep = mkPrep "as" ;
  infinity_NP = mkNP (mkN "infinity") ;
  series_N = mkN "series" ;
  integral_N = mkN "integral" ;

  latexSymbNP : Symb -> NP = \x ->
    symb (mkSymb ("$" ++ x.s ++ "$")) ;


}