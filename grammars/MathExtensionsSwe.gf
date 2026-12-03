concrete MathExtensionsSwe of MathExtensions =
  CategoriesSwe,
  TermsLatex **
  MathExtensionsFunctor - [BoundedInAllProp, ItemsHypo] with
    (Syntax = SyntaxSwe),
    (Symbolic = SymbolicSwe),
    (Grammar = GrammarSwe),
    (Extend = ExtendSwe),
    (Utilities = UtilitiesSwe)
  ** open
    ParadigmsSwe,
    (S=SyntaxSwe),
    (G=GrammarSwe),
    UtilitiesSwe,
    Formal,
    Prelude
in {

lin
  -- the items are main clauses, which "anta att" would not allow ("x är inte jämnt")
  ItemsHypo items = lin Utt {s = "anta följande :" ++ itemsStr items} ;

  -- "för alla $\epsilon > 0$ in $\mathbb{R}$", not the singular neuter of all_Predet
  BoundedInAllProp formula set prop =
    simpleProp (G.ExtAdvS (ParadigmsSwe.mkAdv ("för alla" ++
      (S.mkUtt (S.mkNP (latexNP (mkSymb formula.s)) (S.mkAdv S.in_Prep set))).s)) (partProp prop)) ;

}
