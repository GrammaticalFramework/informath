concrete GodementExamplesGer of GodementExamples =
  CategoriesGer, ExamplesGer, MizarGer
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
    (Syntax = SyntaxGer),
    (Grammar = GrammarGer),
    (Utilities = UtilitiesGer),
    (Symbolic = SymbolicGer)
  ** open UtilitiesGer, ParadigmsGer, Prelude in {

-- The functor's English strings in this language.  and_Prep, of_order_Prep and
-- with_respect_to_Prep were here before, for the Mathlib informalization; the
-- rest written by Claude, to be reviewed.

lin
  NotAdjAdj adj = mkAP (lin AdA {s = "nicht"}) adj ;

  into_Prep = mkPrep "in" accusative ;
  onto_Prep = mkPrep "auf" accusative ;
  and_Prep = mkPrep "und" accusative ;  ---- bogus anyway
  as_Prep = mkPrep "als" accusative ;
  among_Prep = mkPrep "unter" dative ;
  generated_by_Prep = mkPrep "erzeugt von" dative ;
  spanned_by_Prep = mkPrep "aufgespannt von" dative ;
  defined_by_Prep = mkPrep "definiert durch" accusative ;
  induced_by_Prep = mkPrep "induziert von" dative ;
  indexed_by_Prep = mkPrep "indiziert durch" accusative ;
  with_respect_to_Prep = mkPrep "bezüglich" genitive ;
  relative_to_Prep = mkPrep "relativ zu" dative ;
  associated_with_Prep = mkPrep "assoziiert zu" dative ;
  joining_Prep = mkPrep "verbindend" accusative ;
  with_coefficients_in_Prep = mkPrep "mit Koeffizienten in" dative ;
  with_coefficients_Prep = mkPrep "mit den Koeffizienten" dative ;
  with_exponents_Prep = mkPrep "mit den Exponenten" dative ;
  with_masses_Prep = mkPrep "mit den Massen" dative ;
  of_degree_Prep = mkPrep "vom Grad" dative ;
  of_order_Prep = mkPrep "der Ordnung" accusative ;
  en_Prep = mkPrep "in" dative ;

  two_Name = mkName "zwei" ;
  three_Name = mkName "drei" ;

}
