instance UtilitiesGodementFin of UtilitiesGodement =
  open SyntaxFin, ParadigmsFin, SymbolFin, (R = ResFin), Prelude in {

-- written by Claude, to be reviewed: the Finnish of UtilitiesGodementEng

oper
  -- partitive objects, which stay in the passive: "rengasta K sanotaan kommutatiiviseksi"
  say_V2 = mkV2 (mkV "sanoa") (casePrep partitive) ;
  call_V2 = mkV2 (mkV "kutsua") (casePrep partitive) ;
  defineG_V2 = mkV2 (mkV "määritellä") ;
  denote_V2 = mkV2 (mkV "merkitä") (casePrep partitive) ;
  endow_V2 = mkV2 (mkV "varustaa") ;
  by_definition_AdV = mkAdV "määritelmän mukaan" ;
  resp_Str = "vast" ++ "." ;
  or_Str = "eli" ;
  namely_Str = "nimittäin" ;
  following_A = mkA "seuraava" ;
  unique_A = mkA "yksikäsitteinen" ;
  necessary_A = mkA "välttämätön" ;
  sufficient_A = mkA "riittävä" ;
  equivalent_A = mkA "yhtäpitävä" ;
  condition_N = mkN "ehto" ;
  property_N = mkN "ominaisuus" ;
  form_N = mkN "muoto" ;
  numberG_N = mkN "luku" (mkN "määrä") ;
  whereG_Subj = mkSubj "missä" ;
  whenever_Subj = mkSubj ", aina kun" ;
  given_Prep = prePrep nominative "kun on annettu" ;
  so_is_Str = "samoin on" ;
  exactly_AdN = ParadigmsFin.mkAdN "täsmälleen" ;
  oneG_Card = mkCard (mkNumeral n1_Unit) ;
  twoG_Card = mkCard (mkNumeral n2_Unit) ;
  threeG_Card = mkCard (mkNumeral n3_Unit) ;
  any_Det = someSg_Det ** {s1, sp = \\c => whatSg_IP.s ! R.NPCase c ++ "tahansa"} ;
  called_Str = "nimeltään" ;
  denoted_by_Str = "merkitään" ;
  endowed_with_Str = "varustettuna" ;
  termCard s = SymbolFin.SymbNum (SymbolFin.MkSymb (ss s)) ;
  symbS s = SymbolFin.SymbS (SymbolFin.MkSymb (ss s)) ;

}
