concrete ExamplesFin of Examples = CategoriesFin ** ExamplesFunctor - [at_Prep, between_Prep, over_Prep, under_Prep, with_Prep] with
  (Syntax = SyntaxFin),
  (Grammar = GrammarFin),
  (Symbolic = SymbolicFin),
  (MathCore = MathCoreFin),
  (Utilities = UtilitiesFin)
  ** open UtilitiesFin in {

lin
  -- postpositions with the genitive, which follow the noun (UtilitiesFin)
  at_Prep = genPostPrep "kohdassa" ;
  between_Prep = genPostPrep "välillä" ;
  over_Prep = genPostPrep "yli" ;
  under_Prep = genPostPrep "alla" ;
  with_Prep = genPostPrep "kanssa" ;

}
