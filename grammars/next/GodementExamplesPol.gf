concrete GodementExamplesPol of GodementExamples =
  CategoriesPol, ExamplesPol, MizarPol
  **
  GodementExamplesFunctor - [
    NotAdjAdj,
    into_Prep, onto_Prep, and_Prep, as_Prep, among_Prep,
    generated_by_Prep, spanned_by_Prep, defined_by_Prep, induced_by_Prep, indexed_by_Prep,
    with_respect_to_Prep, relative_to_Prep, associated_with_Prep, joining_Prep,
    with_coefficients_in_Prep, with_coefficients_Prep, with_exponents_Prep, with_masses_Prep,
    of_degree_Prep, of_order_Prep, en_Prep, two_Name, three_Name
    ]
  with
    (Syntax = SyntaxPol),
    (Grammar = GrammarPol),
    (Utilities = UtilitiesPol),
    (Symbolic = SymbolicPol)
  ** open UtilitiesPol, (R=ResPol), (S=SyntaxPol), Prelude in {

-- written by Claude, to be reviewed. The participial prepositions cannot agree
-- with their noun: they are in the masculine, except "indeksowana", which goes
-- with "rodzina" (family).

lin
  NotAdjAdj adj = S.mkAP (lin AdA {s = "nie" ++ BIND}) adj ;

  into_Prep = mkPrep "w" R.Acc ;
  onto_Prep = mkPrep "na" R.Acc ;
  and_Prep = mkPrep "i" R.Gen ;
  as_Prep = mkPrep "jako" R.Nom ;
  among_Prep = mkPrep "wśród" R.Gen ;
  generated_by_Prep = mkPrep "generowany przez" R.Acc ;
  spanned_by_Prep = mkPrep "rozpięty na" R.Loc ;
  defined_by_Prep = mkPrep "zdefiniowany przez" R.Acc ;
  induced_by_Prep = mkPrep "indukowany przez" R.Acc ;
  indexed_by_Prep = mkPrep "indeksowana przez" R.Acc ;
  with_respect_to_Prep = mkPrep "względem" R.Gen ;
  relative_to_Prep = mkPrep "względem" R.Gen ;
  associated_with_Prep = mkPrep "stowarzyszony z" R.Instr ;
  joining_Prep = mkPrep "łączący" R.Acc ;
  with_coefficients_in_Prep = mkPrep "o współczynnikach w" R.Loc ;
  with_coefficients_Prep = mkPrep "o współczynnikach" R.Nom ;
  with_exponents_Prep = mkPrep "o wykładnikach" R.Nom ;
  with_masses_Prep = mkPrep "o masach" R.Nom ;
  of_degree_Prep = mkPrep "stopnia" R.Nom ;
  of_order_Prep = mkPrep "rzędu" R.Nom ;
  en_Prep = mkPrep "w" R.Loc ;

  two_Name = mkName "dwa" ;
  three_Name = mkName "trzy" ;

}
