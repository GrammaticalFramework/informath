instance UtilitiesGodementSwe of UtilitiesGodement =
  open SyntaxSwe, ParadigmsSwe, (I=IrregSwe), SymbolSwe, Prelude in {

-- written by Claude, to be reviewed: the Swedish of UtilitiesGodementEng

oper
  say_V2 = mkV2 (mkV "säga" "sade" "sagt") ;
  call_V2 = mkV2 (mkV "kalla") ;
  defineG_V2 = mkV2 (mkV "definiera") ;
  denote_V2 = mkV2 (mkV "beteckna") ;
  endow_V2 = mkV2 (mkV "förse" "försåg" "försett") (mkPrep "med") ;
  by_definition_AdV = lin AdV {s = "per definition"} ;
  resp_Str = "resp." ;
  or_Str = "eller" ;
  namely_Str = "nämligen" ;
  following_A = mkA "följande" "följande" "följande" "följande" "följande" ;
  unique_A = mkA "entydig" ;
  necessary_A = mkA "nödvändig" ;
  sufficient_A = mkA "tillräcklig" ;
  equivalent_A = mkA "ekvivalent" ;
  condition_N = mkN "villkor" "villkoret" "villkor" "villkoren" ;
  property_N = mkN "egenskap" "egenskaper" ;
  form_N = mkN "form" "former" ;
  numberG_N = mkN "tal" "talet" "tal" "talen" ;
  whereG_Subj = lin Subj {s = "där"} ;
  whenever_Subj = lin Subj {s = "närhelst"} ;
  given_Prep = mkPrep "givet" ;
  so_is_Str = "så även" ;
  exactly_AdN = lin AdN {s = "exakt"} ;
  oneG_Card = mkCard "1" ;
  twoG_Card = mkCard "2" ;
  threeG_Card = mkCard "3" ;
  any_Det = every_Det ;
  called_Str = "kallad" ;
  denoted_by_Str = "betecknad med" ;
  endowed_with_Str = "försedd med" ;
  termCard s = SymbolSwe.SymbNum (SymbolSwe.MkSymb (ss s)) ;
  symbS s = SymbolSwe.SymbS (SymbolSwe.MkSymb (ss s)) ;

}
