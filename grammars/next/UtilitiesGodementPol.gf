instance UtilitiesGodementPol of UtilitiesGodement =
  open SyntaxPol, ParadigmsPol, (U = UtilitiesPol), (R = ResPol), (A = AdjectiveMorphoPol),
    GrammarPol, SymbolPol, Prelude in {

-- written by Claude, to be reviewed: the Polish of UtilitiesGodementEng

oper
  say_V2 = U.strV2 "nazywać" ;
  call_V2 = U.strV2 "nazywać" ;
  defineG_V2 = U.strV2 "definiować" ;
  denote_V2 = U.strV2 "oznaczać" ;
  endow_V2 = U.strV2 "wyposażać" ;
  by_definition_AdV = mkAdV "z definicji" ;
  resp_Str = "odp" ++ "." ;
  or_Str = "czyli" ;
  namely_Str = "mianowicie" ;
  following_A = U.mkA "następujący" ;
  unique_A = U.mkA "jedyny" ;
  necessary_A = U.mkA "konieczny" ;
  sufficient_A = U.mkA "wystarczający" ;
  equivalent_A = U.mkA "równoważny" ;
  condition_N = U.mascN "warunek" "warunku" ;
  property_N = U.oscN "własność" ;
  form_N = U.femConsN "postać" "postaci" ;
  numberG_N = U.femN "liczba" "liczby" ;
  whereG_Subj = U.mkSubj "gdzie" ;
  whenever_Subj = U.mkSubj ", ilekroć" ;
  given_Prep = U.mkPrep "dla" R.Gen ;
  so_is_Str = "również" ;
  exactly_AdN = ParadigmsPol.mkAdN "dokładnie" ;
  oneG_Card = SyntaxPol.mkCard (mkNumeral n1_Unit) ;
  twoG_Card = SyntaxPol.mkCard (mkNumeral n2_Unit) ;
  threeG_Card = SyntaxPol.mkCard (mkNumeral n3_Unit) ;
  any_Det = SyntaxPol.mkDet (lin Quant {s, sp = R.mkAtable (A.guess_model "dowolny")}) ;
  called_Str = "zwany" ;
  denoted_by_Str = "oznaczany przez" ;
  endowed_with_Str = "wyposażony w" ;
  termCard s = SymbolPol.SymbNum (SymbolPol.MkSymb (ss s)) ;
  symbS s = SymbolPol.SymbS (SymbolPol.MkSymb (ss s)) ;

}
