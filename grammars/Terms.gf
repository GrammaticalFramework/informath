-- mathematical terms as they appear in "normal" mathematical text

abstract Terms = Identifiers ** {

cat
  MacroArgs ;
  Formula ;
  Declaration ;
  Equation ;
  Compar ;
  [Term] {1} ;
  Function ;
  Const ;
  Oper ;
  Oper2 ;
  Terms ; -- argument list for macros
  Macro ; -- the macro itself

fun
  EquationFormula : Equation -> Formula ;
  ElemFormula : [Term] -> Term -> Formula ;

  -- the connectives in formulas, for propositions read as formulas in prose:
  -- "if $\neg A$ implies $B$, then ..."
  NotFormula : Formula -> Formula ;
  AndFormula : Formula -> Formula -> Formula ;
  OrFormula : Formula -> Formula -> Formula ;
  IfFormula : Formula -> Formula -> Formula ;
  IffFormula : Formula -> Formula -> Formula ;

  -- quantified formulas, and a formula as a term: the body of a set given by
  -- a property, \{y \in X \mid \exists x . x \in A \wedge f(x) = y\},
  -- read from a proposition that is an argument of a constant
  AllInFormula : Ident -> Term -> Formula -> Formula ;
  ExistInFormula : Ident -> Term -> Formula -> Formula ;
  AllFormula : Ident -> Formula -> Formula ;
  ExistFormula : Ident -> Formula -> Formula ;
  FormulaTerm : Formula -> Term ;
  
  ElemDeclaration : [Term] -> Term -> Declaration ;
  FunctionDeclaration : Ident -> Term -> Term -> Declaration ;
  TypingDeclaration : [Term] -> Term -> Declaration ;  -- x, y : A, as in type theory

  ChainEquation : Compar -> Term -> Equation -> Equation ;
  BinaryEquation : Compar -> Term -> Term -> Equation ;

  ParenthTerm : Term -> Term ; -- extra parentheses

  AppFunctionTerm : Function -> [Term] -> Term ;

  AbsTerm : Ident -> Term -> Term ;  -- lambda, needed for completeness
  BetaRedexTerm : Ident -> Term -> Term -> Term ;
  FunTypeTerm : Term -> Term -> Term ;

  EnumSetTerm : [Term] -> Term ;
  ComprehensionTerm : Term -> Ident -> Formula -> Term ;
  
  IdentFunction : Ident -> Function ;
  DerivativeFunction : Function -> Function ;
  
  TextbfTerm : Term -> Term ;

  ConstTerm : Const -> Term ;
  OperTerm : Oper -> Term -> Term ;
  Oper2Term : Oper2 -> Term -> Term -> Term ;

  MacroFormula : Macro -> Formula ;
  MacroTerm : Macro -> Term ;
  
  App1MacroFormula : Macro -> Term -> Formula ;
  App1MacroTerm : Macro -> Term -> Term ;
  
  App2MacroFormula : Macro -> Term -> Term -> Formula ;
  App2MacroTerm : Macro -> Term -> Term -> Term ;
  
  App3MacroFormula : Macro -> Term -> Term -> Term -> Formula ;
  App3MacroTerm : Macro -> Term -> Term -> Term -> Term ;
  
  App4MacroFormula : Macro -> Term -> Term -> Term -> Term -> Formula ;
  App4MacroTerm : Macro -> Term -> Term -> Term -> Term -> Term ;

  App5MacroFormula : Macro -> Term -> Term -> Term -> Term -> Term -> Formula ;
  App5MacroTerm : Macro -> Term -> Term -> Term -> Term -> Term -> Term ;

  -- more arguments, as constants with many implicit arguments have, as a list:
  -- one function per arity would be compiled for every combination of the
  -- arguments' parameters (10^n rules for n arguments)
  AppMacroTerm : Macro -> MacroArgs -> Term ;
  AppMacroFormula : Macro -> MacroArgs -> Formula ;
  OneMacroArg : Term -> MacroArgs ;
  ConsMacroArg : Term -> MacroArgs -> MacroArgs ;
  
  StringMacro : String -> Macro ;
  
}
