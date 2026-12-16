concrete MathCoreGer of MathCore =
  CategoriesGer
  **
  MathCoreFunctor - [Adj3Prop, CoercionExp, CoreAllProp] with
    (Utilities=UtilitiesGer),
    (Syntax=SyntaxGer),
    (Grammar=GrammarGer),
    (Markup=MarkupGer),
    (Extend=ExtendGer),
    (Symbolic=SymbolicGer)
  ** open
    UtilitiesGer,
    Prelude,
    ParadigmsGer,
    (I=IrregGer)

in {

lin
  -- "für alle geraden Zahlen $n$": alle_Det, weak adjectives (CategoriesGer)
  CoreAllProp kind ident prop =
    simpleProp (GrammarGer.ExtAdvS (SyntaxGer.mkAdv for_Prep (SyntaxGer.mkNP alle_Det (identKindCN ident kind))) (partProp prop)) ;

{- --- too slow to compile even like this
lin
  Adj3Prop pred x y z =
    simpleProp (mkS (mkCl x (AdvAP pred.ap (lin Adv
      {s = (Syntax.mkAdv pred.prep1 y).s ++ (Syntax.mkAdv pred.prep2 z).s})))) ;
-}

}
