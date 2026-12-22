instance UtilitiesGer of Utilities =

open
  SyntaxGer,
  (S=SyntaxGer),
  ParadigmsGer,
  (P=ParadigmsGer),
  SymbolicGer,
  MarkupGer,
  (I=IrregGer),
  (E=ExtendGer),
  (M=MakeStructuralGer),
  GrammarGer,
  Formal,
  Prelude

in {

oper

  postAdvS : S -> Adv -> S = \s, adv -> s ** {s = \\o => s.s ! o ++ adv.s} ;
  displayLatexS : Symb -> S = \x -> symb (mkSymb ("$$" ++ x.s ++ "$$")) ;

  -- the token compoundBIND joins the parts and is replaced by the unlexers
  -- (Lexing.compoundTok; clinearize.py and from_mathlib.py of mathlib-informath
  -- and mathlex): the second part uncapitalized, after -ung, -ion, -tät, -heit,
  -- -keit and -schaft a linking s. GF cannot change the case of an argument.
  compoundBIND : Str = Predef.BIND ++ "&@" ++ Predef.BIND ;

  compoundCN : CN -> CN -> CN = \cn1, cn2 ->  -- Vektorraum, Funktionsraum
    cn2 ** {s = \\n, d, c => (mkUtt cn1).s ++ compoundBIND ++ cn2.s ! n ! d ! c} ;
  
  nameCompoundCN : PN -> CN -> CN = \pn, cn ->  -- Hilbertraum
    cn ** {s = \\n, d, c => (mkUtt (mkNP pn)).s ++ compoundBIND ++ cn.s ! n ! d ! c} ;

  npGenNounNP : NP -> CN -> NP = \np, cn ->    -- Euler-Konstante
    mkNP the_Det (mkCN (invarA ((mkUtt np).s ++ Predef.BIND ++ "-" ++ Predef.BIND)) cn) ;
--      {s = \\a, n, c => (++ cn.s ! a ! n ! c}) ;


  negPol = negativePol ;
  
  strN : Str -> N = mkN ;
  strA : Str -> A = mkA ;
  strV : Str -> V = mkV ;
  strPN : Str -> PN = mkPN ;
  strPrep : Str -> Prep = \s -> mkPrep s dative ; ---


  define_V2 : V2 = mkV2 (mkV "definieren") (mkPrep "als" accusative) ;
  assume_VS : VS = mkVS (mkV "an" I.nehmen_V) ;
  type_CN : CN = mkCN (mkN "Typ") ;
  case_N : N = mkN "Fall" "Fälle" masculine ;
  contradiction_N : N = mkN "Widerspruch" ;
  then_Adv : Adv = ParadigmsGer.mkAdv "dann" ;
  thenText_Adv : Adv = ParadigmsGer.mkAdv "dann" ;
  such_that_Subj : Subj = mkSubj "derart , dass" ;
  such_A : A = invarA "derart" ;
  -- "derart, dass" after the CN: derart does not inflect
  suchThatCN : CN -> S -> CN = \cn, s ->
    mkCN cn (S.mkAdv (mkSubj "derart , dass") s) ;
  weNP : NP = we_NP ;
  assumeUtt : VP -> Utt = \vp -> mkUtt (mkImp vp) ;
  ArgKindNP : Type = NP ;
  toArgKindNP : NP -> ArgKindNP = \np -> np ;
  fromArgKindNP : ArgKindNP -> NP = \np -> np ;
  applied_to_Prep : Prep = mkPrep "angewandt auf" accusative ;
  defined_as_Prep : Prep = mkPrep "definiert als" accusative ; --- nominative not valid in RGL 2026-11-16
  function_N : N = mkN "Funktion" ;
  basic_type_CN : CN = mkCN (mkN "Grundtyp") ;
  algebraic_structure_CN : CN = mkCN (mkA "algebraisch") (mkN "Struktur" "Strukturen" feminine) ;
  map_V3 = mkV3 (mkV "ab" (mkV "bilden")) (mkPrep "" accusative) as_Prep ;
  say_VS = mkVS (mkV "sagen") ;
  hold_V2 = mkV2 I.halten_V for_Prep ;
  form_V2 = mkV2 (mkV "bilden") ;
  arbitrary_A = mkA "beliebig" ;
  two_place_A = mkA "zweistellig" ;
  three_place_A = mkA "dreistellig" ;
  family_N = mkN "Familie" ;
  indexed_by_Prep = mkPrep "indiziert durch" accusative ;
  set_N = mkN "Menge" ;
  proposition_N = mkN "Satz" "Sätze" masculine ;
  predicate_N = mkN "Prädikat" feminine ;
  
  iff_Subj : Subj = mkSubj "genau dann, wenn" ;
  commaConj : Conj = M.mkConj "" "," plural ;

  basic_concept_Str = "Grundbegriff" ;
  by_cases_Str = "per Fallanalyse:" ;
  cases_if_Str = "falls" ;
  cases_otherwise_Str = "sonst" ;
  proof_Str = "Beweis" ;
  axiom_Str = "Axiom" ;
  theorem_Str = "Theorem" ;
  definition_Str = "Definition" ;

  instance_N = mkN "Instanz" "Instanzen" feminine ;
  prove_VS = mkVS (mkV "beweisen") ;
  
  as_Prep : Prep = mkPrep "als" accusative ; ---- RGL 2026-11-16 nominative
  at_Prep : Prep = anDat_Prep ;
  over_Prep : Prep = mkPrep "über" accusative ; --- dative?

  range_V3 = mkV3 (mkV "reichen") from_Prep to_Prep ;
  
  alle_Det = M.mkWeakDet "all" plural ;
  -- an empty plural determiner after which adjectives are weak: "(alle) geraden Zahlen"
  weakPl_Det : Det = let d = M.mkWeakDet "" plural in
    lin Det {s, sp = \\_,_,_ => [] ; n = d.n ; a = d.a ; isDef = False ; hasDefArt = False} ;

  let_Str : Bool => Str = \\_ => "sei" ;
  assuming_Str = "Unter folgender Annahme:" ;

  mkSubj : Str -> Subj = \s -> lin Subj {s = s} ; ---- should be in RGL
  postAdvS : S -> Adv -> S = \s, adv -> s ** {s = \\o => s.s ! o ++ adv.s} ;
  all_following_S = mkS (mkCl (mkNP alle_Det following_conditions_CN) (mkA "erfüllt")) ;
  some_following_S = mkS (mkCl (mkNP (mkPN "mindestens eine der folgenden Bedingungen")) (mkA "erfüllt")) ;
  equivalent_following_S = mkS (mkCl (mkNP thePl_Det following_conditions_CN) (mkA "äquivalent")) ;
  following_conditions_CN : CN = mkCN (mkA "folgend") (mkN "Bedingung" "Bedingungen" feminine) ;

  imply_V2 : V2 = mkV2 (mkV "implizieren") ;
  only_if_Subj : Subj = mkSubj "nur dann , wenn" ;

{-
  number_Noun = mkNoun (mkN "tal" "tal") ;
  sum_N = mkN "summa" ;
  where_Subj = mkSubj "där" ;
  given_A2 = mkA2 (mkA "given") as_Prep ;
  infinity_NP = mkNP (mkN "oändlighet") ;
  series_N = mkN "serie" "serier" ;
  integral_N = mkN "integral" ;
-}

  leer_A : A = mkA "leer" ;

  zahl_N : N = mkN "Zahl" feminine ;

  menge_N = mkN "Menge" ;
  element_N = mkN "Element" "Elemente" neuter ;
  
}
