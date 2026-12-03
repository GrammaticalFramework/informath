concrete MizarFin of Mizar = CategoriesFin, TermsLatex
  **
  MizarFunctor with
    (Utilities=UtilitiesFin),
    (Syntax=SyntaxFin),
    (Grammar=GrammarFin),
    (Markup=MarkupFin),
    (Extend=ExtendFin),
    (Symbolic=SymbolicFin)
  ** open
    UtilitiesFin,
    Prelude,
    ParadigmsFin

in {
  lin
  placeholderAdj_Adj2 = mkAdj2 (mkA "lisätty") (casePrep nominative) ;
  otherwise_Adv = ParadigmsFin.mkAdv "muuten" ;
}
