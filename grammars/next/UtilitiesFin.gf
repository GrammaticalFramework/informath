instance UtilitiesFin of Utilities - [complAdv, complCN, complCN2, complKind, complAP] =

open
  SyntaxFin,
  (S=SyntaxFin),
  ParadigmsFin,
  (P=ParadigmsFin),
  SymbolicFin,
  MarkupFin,
  (Extend=ExtendFin),
  (X=ExtraFin),
  GrammarFin,
  (R=ResFin),
  (T=StemFin),
  Formal,
  Prelude

in {

oper

  postAdvS : S -> Adv -> S = \s, adv -> s ** {s = s.s ++ adv.s} ;
  displayLatexS : Symb -> S = \x -> symb (mkSymb ("$$" ++ x.s ++ "$$")) ;

  compoundCN : CN -> CN -> CN = \cn1, cn2 ->
    cn2 ** {s = \\nc => (mkUtt cn1).s ++ Predef.BIND ++ cn2.s ! nc} ;
  
  nameCompoundCN : PN -> CN -> CN = \pn, cn ->
    cn ** {s = \\nc => (mkUtt (mkNP pn)).s ++ Predef.BIND ++ "+" ++ Predef.BIND ++ cn.s ! nc} ;

  npGenNounNP : NP -> CN -> NP = \np, cn -> mkNP (Extend.GenNP np) cn ;

  
  negPol = negativePol ;

  strN : Str -> N = mkN ;
  strA : Str -> A = mkA ;
  strV : Str -> V = mkV ;
  strPN : Str -> PN = mkPN ;
  strPrep : Str -> Prep = \s -> case s of {
    "" => mkPrep s ;
    "kuin" => prePrep nominative s ;
    _ => genPostPrep s
    } ;
  
  -- The bare genitive precedes the noun ("n:n seuraaja"), a genitive with a
  -- postposition follows it ("moduli K:n yli"). Both have the case NPCase Gen in
  -- the RGL, so the prepositions that Informath gives to its words mark the latter
  -- with NPSep, which no preposition uses; complAdv gives it the genitive.
  genPostPrep : Str -> Prep = \s -> lin Prep {c = R.NPSep ; s = <[], s, \\_ => s>} ;

  complAdv : Prep -> NP -> Adv = \prep, np -> case prep.c of {
    R.NPSep => lin Adv {s = prep.s.p1 ++ np.s ! R.NPCase R.Gen ++ prep.s.p2} ;
    _ => S.mkAdv prep np
    } ;
  complCN : CN -> Prep -> NP -> CN = \cn, prep, np -> case prep.c of {
    R.NPCase R.Gen => GrammarFin.PossNP cn (withPrep prep np) ;
    _ => mkCN cn (complAdv prep np)
    } ;
  -- two genitives are in their order before the noun: "A:n ja B:n leikkaus"
  complCN2 : CN -> (p1, p2 : Prep) -> (x, y : NP) -> CN = \cn, p1, p2, x, y -> case p2.c of {
    R.NPCase R.Gen => complCN (complCN cn p2 y) p1 x ;
    _ => complCN (complCN cn p1 x) p2 y
    } ;
  -- the words of a genitive preposition ("ja B:n"), if any
  withPrep : Prep -> NP -> NP = \prep, np ->
    np ** {s = \\c => prep.s.p1 ++ np.s ! c ++ prep.s.p2} ;
  -- "yhtä suuri kuin y", but "y:llä jaollinen"
  complAP : AP -> Prep -> NP -> AP = \ap, prep, np -> case prep.c of {
    R.NPCase R.Nom => ap ** {s = \\m, f => ap.s ! m ! f ++ (complAdv prep np).s} ;
    _ => GrammarFin.AdvAP ap (complAdv prep np)
    } ;
  complKind : CN -> Prep -> NP -> {cn : CN ; adv : Adv} = \cn, prep, np -> case prep.c of {
    R.NPCase R.Gen => {cn = complCN cn prep np ; adv = lin Adv {s = []}} ;
    _ => {cn = cn ; adv = complAdv prep np}
    } ;

  define_V2 : V2 = mkV2 (mkV "määritellä") ;
  assume_VS : VS = mkVS (mkV "olettaa") ;
  type_CN : CN = mkCN (mkN "tyyppi") ;
  case_N : N = mkN "tapaus" ;
  contradiction_N : N = mkN "ristiriita" ;
  then_Adv : Adv = ParadigmsFin.mkAdv "niin" ;
  thenText_Adv : Adv = ParadigmsFin.mkAdv "silloin" ;
  such_that_Subj : Subj = mkSubj "siten että" ;
  such_A : A = mkA "sellainen" ;
  -- "sellainen" agreeing before the CN, the "että" clause after it
  suchThatCN : CN -> S -> CN = \cn, s ->
    mkCN (mkCN such_A cn) (S.mkAdv (mkSubj ", että") s) ;
  -- pro-drop: "sanomme, että", but "meillä on"
  weNP : NP = we_NP ** {s = table {R.NPCase R.Nom | R.NPSep => [] ; c => we_NP.s ! c}} ;
  -- the passive: "oletetaan, että"
  assumeUtt : VP -> Utt = \vp -> lin Utt {
    s = (T.sverb2verbSep vp.s).s ! R.PassPresn True ++
        vp.s2 ! True ! R.Pos ! R.Ag R.Pl R.P1 ++ vp.adv ! R.Pos ++ vp.ext
    } ;
  ArgKindNP : Type = NP ;
  toArgKindNP : NP -> ArgKindNP = \np -> np ;
  fromArgKindNP : ArgKindNP -> NP = \np -> np ;
  applied_to_Prep : Prep = mkPrep "sovellettuna" ;
  defined_as_Prep : Prep = mkPrep "määriteltynä" ;
  function_N : N = mkN "funktio" ;
  predicate_N : N = mkN "predikaatti" ;
  basic_type_CN : CN = mkCN (mkN "perus" (mkN "tyyppi")) ;
  algebraic_structure_CN : CN = mkCN (mkA "algebrallinen") (mkN "rakenne") ;
  map_V3 = mkV3 (mkV "kuvata") accusative for_Prep ;
  say_VS = mkVS (mkV "sanoa") ;
  hold_V2 = mkV2 (mkV "päteä") for_Prep ;
  form_V2 = mkV2 (mkV "muodostaa") ;
  arbitrary_A = mkA "mielivaltainen" ;
  two_place_A = mkA "kaksipaikkainen" ;
  three_place_A = mkA "kolmipaikkainen" ;
  family_N = mkN "perhe" ;
  indexed_by_Prep = mkPrep "indeksoimana" ; -- perhe joukon I indeksoimana
  set_N = mkN "joukko" ;
  proposition_N = mkN "väittämä" ;

  iff_Subj : Subj = mkSubj "jos ja vain jos" ;
  commaConj : Conj = mkConj "," ;

  basic_concept_Str = "peruskäsite" ;
  by_cases_Str = "tapauksittain:" ;
  cases_if_Str = "jos" ;
  cases_otherwise_Str = "muuten" ;
  proof_Str = "todistus" ;
  axiom_Str = "aksiooma" ;
  theorem_Str = "lause" ;
  definition_Str = "määritelmä" ;

  instance_N = mkN "instanssi" ;
  prove_VS = mkVS (mkV "todistaa") ;
  
  as_Prep : Prep = mkPrep "muodossa" ;
  at_Prep : Prep = mkPrep "kohdassa" ;
  over_Prep : Prep = mkPrep "yli" ;
  

  let_Str : Bool => Str = \\_ => "olkoon" ;
  assuming_Str = "seuraavin oletuksin:" ;

  mkSubj : Str -> Subj = \s -> lin Subj {s = s} ; ---- should be in RGL

  all_following_S = mkS (mkCl (allNP following_conditions_CN) (mkV "päteä")) ;
  some_following_S = mkS (mkCl (mkNP (mkPN "vähintään yksi seuraavista ehdoista")) (mkV "päteä")) ;
  equivalent_following_S = mkS (mkCl (mkNP thePl_Det following_conditions_CN) (mkA "yhtäpitävä")) ;
  following_conditions_CN : CN = mkCN (mkA "seuraava") (mkN "ehto") ;

  imply_V2 : V2 = mkV2 (mkV "implikoida") ;
  only_if_Subj : Subj = mkSubj "vain jos" ;

  number_Noun = mkCN (mkN "luku") ;
  range_V3 = mkV3 (mkV "kulkea") from_Prep to_Prep ;
  sum_N = mkN "summa" ;
  where_Subj = mkSubj "missä" ;

  given_A2 = mkA2 (mkA "annettu") as_Prep ;
  infinity_NP = mkNP (mkN "ääretön") ;
  series_N = mkN "sarja" ;
  integral_N = mkN "integraali" ;

  latexSymbNP : Symb -> NP = \x ->
    symb (mkSymb ("$" ++ x.s ++ "$")) ;

  tal_N : N = mkN "luku" ;
  tom_A : A = mkA "tyhjä" ;

  mängd_N = mkN "joukko" ;
  element_N = mkN "alkio" ;
  
}
