concrete ExamplesGer of Examples = CategoriesGer
  ** ExamplesFunctor - [Adj3Example, VerbDefNounVerb, VerbPluralNounVerb, VerbNounVerb]
 with
  (Syntax = SyntaxGer),
  (Grammar = GrammarGer),
  (Symbolic = SymbolicGer),
  (MathCore = MathCoreGer),
  (Utilities = UtilitiesGer)
  ** open SyntaxGer, (P = ParadigmsGer), UtilitiesGer in {

-- the object of a verb, "die gleiche Parität haben": accusative, which the
-- functor's noPrep is not in German ("der gleichen Parität")
oper
  accPrep : Prep = P.mkPrep [] P.accusative ;

lin
  VerbDefNounVerb verb noun = mkVP verb (SyntaxGer.mkAdv accPrep (mkNP the_Det noun)) ;
  VerbPluralNounVerb verb noun = mkVP verb (SyntaxGer.mkAdv accPrep (mkNP aPl_Det noun)) ;
  VerbNounVerb verb noun = mkVP verb (SyntaxGer.mkAdv accPrep (mkNP a_Det noun)) ;

}
