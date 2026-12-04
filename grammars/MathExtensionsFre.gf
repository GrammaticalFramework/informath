concrete MathExtensionsFre of MathExtensions =
  CategoriesFre,
  TermsLatex **
  MathExtensionsFunctor  - [AllKindExp, AllIdentsKindExp, AllKindQuant, BothAndProp, EitherOrProp, BothAndAdj, EitherOrAdj, BothAndExp, EitherOrExp, FunExpKind,
    LetDeclarationSuchThatHypo]

  with
    (Syntax = SyntaxFre),
    (Symbolic = SymbolicFre),
    (Grammar = GrammarFre),
    (Extend = ExtendFre),
    (Utilities = UtilitiesFre)
  ** open
    ParadigmsFre,
    (S=SyntaxFre),
    (Mk=MakeStructuralFre),
    UtilitiesFre,
    Formal,
    Prelude
in {

lin
  AllKindExp kind = mkNP all_Predet (mkNP thePl_Det (useKind kind)) ;
  AllIdentsKindExp idents kind = mkNP all_Predet (mkNP thePl_Det (mkCN (mkCN kind.cn idents.np) kind.adv)) ;
  AllKindQuant kind = mkNP all_Predet (mkNP thePl_Det (useKind kind)) ;  -- "tous les", not "tous des"

  -- "à la fois A et B", "soit A , soit B": the RGL's "et A et B", "ou A ou B"
  -- are rare in mathematical French
  BothAndProp x y = simpleProp (mkS both_and_Conj x.s y.s) ;
  EitherOrProp x y = simpleProp (mkS either_or_Conj x.s y.s) ;
  BothAndAdj x y = mkAP both_and_Conj x y ;
  EitherOrAdj x y = mkAP either_or_Conj x y ;
  BothAndExp x y = mkNP both_and_Conj x y ;
  EitherOrExp x y = mkNP either_or_Conj x y ;

oper
  both_and_Conj : Conj = lin Conj {s1 = "à la fois" ; s2 = "et" ; n = plural} ;
  either_or_Conj : Conj = lin Conj {s1 = "soit" ; s2 = "," ++ "soit" ; n = singular} ;

lin

  -- "soient $a , b \in X$ tels que", with the subjunctive
  LetDeclarationSuchThatHypo decl prop =
    let tel : Str = case decl.isPl of {True => "tels" ; False => "tel"} in
    lin Utt {s = let_Str ! decl.isPl ++ "$" ++ decl.s ++ "$" ++
                 (S.mkAdv (Mk.mkSubjSubj (tel ++ que_Str)) (partProp prop)).s} ;

  -- "une fonction de A dans B", as French mathematics says it, not "de A à B"
  FunExpKind a b = {
    cn = mkCN function_N ;
    adv = ccAdv (S.mkAdv from_Prep a) (S.mkAdv (mkPrep "dans") b)
    } ;

}
