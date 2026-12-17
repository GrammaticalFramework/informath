concrete MathExtensionsEng of MathExtensions =
  CategoriesEng,
  TermsLatex **
  MathExtensionsFunctor - [IffProp, InverseIfProp] with
    (Syntax = SyntaxEng),
    (Symbolic = SymbolicEng),
    (Grammar = GrammarEng),
    (Extend = ExtendEng),
    (Utilities = UtilitiesEng)
  ** open
    ParadigmsEng,
    UtilitiesEng,
    Formal,
    Prelude
in {

lin
  -- without the comma of the functor's SSubjS: "A if and only if B", "B if A";
  -- the forms with the comma are parsed by CommaIffProp and CommaInverseIfProp (Naproche)
  IffProp A B = simpleProp (lin S {s = (partProp A).s ++ "if and only if" ++ (partProp B).s}) ;
  InverseIfProp A B = simpleProp (lin S {s = (partProp B).s ++ "if" ++ (partProp A).s}) ;

}