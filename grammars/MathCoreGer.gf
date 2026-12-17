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

  -- "$x$ ist zu $y$ modulo $z$ kongruent": the complements as an adverbial of
  -- the VP, which compiles fast, where inside the AP it did not
  Adj3Prop pred x y z =
    simpleProp (SyntaxGer.mkS (SyntaxGer.mkCl x (SyntaxGer.mkVP (SyntaxGer.mkVP pred.ap) (lin Adv
      {s = (SyntaxGer.mkAdv pred.prep1 y).s ++ (SyntaxGer.mkAdv pred.prep2 z).s})))) ;

{- --- too slow to compile even like this
lin
  Adj3Prop pred x y z =
    simpleProp (mkS (mkCl x (AdvAP pred.ap (lin Adv
      {s = (Syntax.mkAdv pred.prep1 y).s ++ (Syntax.mkAdv pred.prep2 z).s})))) ;
-}

}
