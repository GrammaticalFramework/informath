concrete GodementExamplesSwe of GodementExamples =
  CategoriesSwe, ExamplesSwe, MizarSwe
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
    (Syntax = SyntaxSwe),
    (Grammar = GrammarSwe),
    (Utilities = UtilitiesSwe),
    (Symbolic = SymbolicSwe)
  ** open UtilitiesSwe, ParadigmsSwe, Prelude in {

-- The functor's English strings in this language.  and_Prep, of_order_Prep and
-- with_respect_to_Prep were here before, for the Mathlib informalization; the
-- rest written by Claude, to be reviewed.

lin
  NotAdjAdj adj = mkAP (lin AdA {s = "icke"}) adj ;

  into_Prep = mkPrep "in i" ;
  onto_Prep = mkPrep "på" ;
  and_Prep = mkPrep "och" ;
  as_Prep = mkPrep "som" ;
  among_Prep = mkPrep "bland" ;
  generated_by_Prep = mkPrep "genererad av" ;
  spanned_by_Prep = mkPrep "uppspänd av" ;
  defined_by_Prep = mkPrep "definierad av" ;
  induced_by_Prep = mkPrep "inducerad av" ;
  indexed_by_Prep = mkPrep "indexerad av" ;
  with_respect_to_Prep = mkPrep "med avseende på" ;
  relative_to_Prep = mkPrep "relativt" ;
  associated_with_Prep = mkPrep "associerad med" ;
  joining_Prep = mkPrep "som förbinder" ;
  with_coefficients_in_Prep = mkPrep "med koefficienter i" ;
  with_coefficients_Prep = mkPrep "med koefficienterna" ;
  with_exponents_Prep = mkPrep "med exponenterna" ;
  with_masses_Prep = mkPrep "med massorna" ;
  of_degree_Prep = mkPrep "av grad" ;
  of_order_Prep = mkPrep "av ordning" ;
  en_Prep = mkPrep "i" ;

  two_Name = mkName "två" ;
  three_Name = mkName "tre" ;

}
