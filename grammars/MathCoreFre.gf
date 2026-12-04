concrete MathCoreFre of MathCore =
  CategoriesFre
  **
  MathCoreFunctor - [BaseArgKind, ConsArgKind, CoreAllProp, SuchThatKind] with
    (Utilities=UtilitiesFre),
    (Syntax=SyntaxFre),
    (Grammar=GrammarFre),
    (Markup=MarkupFre),
    (Extend=ExtendFre),
    (Symbolic=SymbolicFre)
  ** open
    UtilitiesFre,
    Prelude,
    ParadigmsFre,
    (I=IrregFre),
    (Mk=MakeStructuralFre)

in {

-- functor exceptions
lin
  -- "pour tous les objets x", not "pour tous des objets x" (allNP)
  CoreAllProp kind ident prop =
    simpleProp (Grammar.ExtAdvS (Syntax.mkAdv for_Prep (mkNP all_Predet (mkNP thePl_Det (identKindCN ident kind)))) (partProp prop)) ;
  -- "fonction f telle que"
  SuchThatKind kind ident prop = {
    cn = mkCN kind.cn (latexNP (mkSymb ident)) ;
    adv = ccAdv kind.adv (Syntax.mkAdv (Mk.mkSubjSubj (telStr kind.cn.g singular ++ que_Str)) (partProp prop))
    } ;

}
