concrete GodementExamplesFin of GodementExamples =
  CategoriesFin, ExamplesFin, MizarFin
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
    (Syntax = SyntaxFin),
    (Grammar = GrammarFin),
    (Utilities = UtilitiesFin),
    (Symbolic = SymbolicFin)
  ** open UtilitiesFin, ParadigmsFin, (S=SyntaxFin), Prelude in {

-- written by Claude, to be reviewed. The agent participles are in the essive
-- ("B:n generoimana"), as they cannot agree with their noun.

lin
  NotAdjAdj adj = mkAP (lin AdA {s = "ei-" ++ BIND}) adj ;

  into_Prep = casePrep illative ;
  onto_Prep = casePrep allative ;
  and_Prep = prePrep genitive "ja" ;
  as_Prep = casePrep essive ;
  among_Prep = postPrep genitive "joukossa" ;
  generated_by_Prep = postPrep genitive "generoimana" ;
  spanned_by_Prep = postPrep genitive "virittämänä" ;
  defined_by_Prep = postPrep genitive "määrittelemänä" ;
  induced_by_Prep = postPrep genitive "indusoimana" ;
  indexed_by_Prep = postPrep genitive "indeksoimana" ;
  with_respect_to_Prep = postPrep genitive "suhteen" ;
  relative_to_Prep = postPrep genitive "suhteen" ;
  associated_with_Prep = postPrep illative "liittyen" ;
  joining_Prep = postPrep partitive "yhdistäen" ;
  with_coefficients_in_Prep = prePrep inessive "kertoimin" ;
  with_coefficients_Prep = prePrep nominative "kertoimin" ;
  with_exponents_Prep = prePrep nominative "eksponentein" ;
  with_masses_Prep = prePrep nominative "massoin" ;
  of_degree_Prep = prePrep nominative "astetta" ;
  of_order_Prep = prePrep nominative "kertalukua" ;
  en_Prep = casePrep inessive ;

  two_Name = mkName "kaksi" ;
  three_Name = mkName "kolme" ;

}
