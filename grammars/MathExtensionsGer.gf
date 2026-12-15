concrete MathExtensionsGer of MathExtensions =
  CategoriesGer,
  TermsLatex **
  MathExtensionsFunctor - [Adj3Adj, AllKindExp, AllIdentsKindExp, ItemsHypo,
                          LetDeclarationSuchThatHypo, LetFormulaSuchThatHypo]
  with
    (Syntax = SyntaxGer),
    (Symbolic = SymbolicGer),
    (Grammar = GrammarGer),
    (Extend = ExtendGer),
    (Utilities = UtilitiesGer)
  ** open
    (S = SyntaxGer),
    UtilitiesGer,
    ParadigmsGer,
    Formal,
    Prelude
in {

lin
  -- "derart, dass" with a subordinate clause (verb last), as in French
  LetDeclarationSuchThatHypo decl prop =
    lin Utt {s = let_Str ! decl.isPl ++ "$" ++ decl.s ++ "$" ++ (S.mkAdv such_that_Subj (partProp prop)).s} ;
  LetFormulaSuchThatHypo formula prop =
    lin Utt {s = let_Str ! False ++ "$" ++ top formula ++ "$" ++ (S.mkAdv such_that_Subj (partProp prop)).s} ;

  -- the items are main clauses, which "dass" would not allow
  ItemsHypo items = lin Utt {s = "es gelte Folgendes :" ++ itemsStr items} ;

  AllKindExp kind = mkNP alle_Det (useKind kind) ;
  AllIdentsKindExp idents kind = mkNP alle_Det (mkCN (mkCN kind.cn idents.np) kind.adv) ;

  Adj3Adj pred y z =
    AdvAP pred.ap (Syntax.mkAdv pred.prep1 (mkNP y (Syntax.mkAdv pred.prep2 z))) ; --- fake structure
}
