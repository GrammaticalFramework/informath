instance UtilitiesGodementGer of UtilitiesGodement =
  open SyntaxGer, ParadigmsGer, (I=IrregGer), SymbolGer, Prelude in {

-- written by Claude, to be reviewed: the German of UtilitiesGodementEng

oper
  say_V2 = mkV2 (mkV "sagen") ;
  call_V2 = mkV2 (irregV "nennen" "nennt" "nannte" "nennte" "genannt") ;
  defineG_V2 = mkV2 (mkV "definieren") ;
  denote_V2 = mkV2 (mkV "bezeichnen") ;
  endow_V2 = mkV2 (mkV "versehen") (mkPrep "mit" dative) ;
  by_definition_AdV = lin AdV {s = "nach Definition"} ;
  resp_Str = "bzw." ;
  or_Str = "oder" ;
  namely_Str = "nämlich" ;
  following_A = mkA "folgend" ;
  unique_A = mkA "eindeutig" ;
  necessary_A = mkA "notwendig" ;
  sufficient_A = mkA "hinreichend" ;
  equivalent_A = mkA "äquivalent" ;
  condition_N = mkN "Bedingung" "Bedingungen" feminine ;
  property_N = mkN "Eigenschaft" "Eigenschaften" feminine ;
  form_N = mkN "Form" "Formen" feminine ;
  numberG_N = mkN "Zahl" "Zahlen" feminine ;
  whereG_Subj = lin Subj {s = "wobei"} ;
  whenever_Subj = lin Subj {s = "wann immer"} ;
  given_Prep = mkPrep "für gegebenes" accusative ;
  so_is_Str = "ebenso" ;
  exactly_AdN = lin AdN {s = "genau"} ;
  oneG_Card = mkCard "1" ;
  twoG_Card = mkCard "2" ;
  threeG_Card = mkCard "3" ;
  any_Det = every_Det ;
  called_Str = "genannt" ;
  denoted_by_Str = "bezeichnet mit" ;
  endowed_with_Str = "versehen mit" ;
  termCard s = SymbolGer.SymbNum (SymbolGer.MkSymb (ss s)) ;
  symbS s = SymbolGer.SymbS (SymbolGer.MkSymb (ss s)) ;

}
