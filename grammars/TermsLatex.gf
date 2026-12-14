concrete TermsLatex of Terms = IdentifiersLatex **
  open Formal, Prelude in {

lincat
  Formula = TermPrec ;
  MacroArgs = {t, f : Str} ;
  Declaration = {s : Str ; isPl : Bool} ;
  Equation = {s : Str} ;
  Compar = Str ;
  [Term] = {s : Str ; isPl, hasFormula : Bool} ;
  Function = Str ;
  Const = Str ;
  Oper = OperT ;
  Oper2 = Oper2T ;
  Terms = Str ;
  Macro = Str ;

lin
  EquationFormula eq = constant eq.s ;
  ElemFormula es e = constant (termsTop es ++ "\\in" ++ termTop e) ;

  -- the precedences of MathCoreLatex, with the arrows of prose mathematics
  NotFormula a = prefix highest "\\neg" a ;
  AndFormula a b = infixl 3 "\\wedge" a b ;
  OrFormula a b = infixl 2 "\\vee" a b ;
  IfFormula a b = infixr 1 "\\Rightarrow" a b ;
  IffFormula a b = infixn 0 "\\Leftrightarrow" a b ;

  AllInFormula x a f = mkPrec 0 ("\\forall" ++ x ++ "\\in" ++ top a ++ "." ++ top f) ;
  ExistInFormula x a f = mkPrec 0 ("\\exists" ++ x ++ "\\in" ++ top a ++ "." ++ top f) ;
  AllFormula x f = mkPrec 0 ("\\forall" ++ x ++ "." ++ top f) ;
  ExistFormula x f = mkPrec 0 ("\\exists" ++ x ++ "." ++ top f) ;
  -- bare as an argument, in parentheses elsewhere: otherwise every formula would
  -- also be parsed as a term, with a multiple of the readings and of the time
  FormulaTerm f = {s = top f ; p = 0 ; isNumber = False ; isFormula = True} ;
  
  ElemDeclaration es e = {s = termsTop es ++ "\\in" ++ termTop e ; isPl = es.isPl} ;
  FunctionDeclaration f a b = {s = f ++ ":" ++ top a ++ "\\rightarrow" ++ top b ; isPl = False} ;
  TypingDeclaration es e = {s = termsTop es ++ ":" ++ termTop e ; isPl = es.isPl} ;

  ChainEquation op x eq = {s = termTop x ++ op ++ eq.s} ;
  BinaryEquation op x y = {s = termTop x ++ op ++ termTop y} ;

  ParenthTerm t = constant (parenth (termTop t)) ** {isNumber, isFormula = False} ;

  AppFunctionTerm f xs = constant (f ++ parenth xs.s) ** {isNumber, isFormula = False} ;

  AbsTerm x b = {s = "\\lambda" ++ x ++ "." ++ top b ; p = 0 ; isNumber, isFormula = False} ;
  BetaRedexTerm x b a = constant (mtop b ++ "[" ++ top a ++ "/" ++ x ++ "]") ** {isNumber, isFormula = False} ;
  FunTypeTerm a b = tinfixr 0 "\\rightarrow" a b ;
 

  EnumSetTerm ts = constant ("\\{" ++ ts.s ++ "\\}") ** {isNumber, isFormula = False} ;
  
  ComprehensionTerm a x f =
    tconstant ("\\{" ++ x ++ "\\in" ++ top a ++
                "\\mid" ++ top f ++ "\\}") ;

  BaseTerm x = {s = top x ; isPl = False ; hasFormula = x.isFormula} ;
  ConsTerm x xs = {s = top x ++ "," ++ xs.s ; isPl = True ; hasFormula = orB x.isFormula xs.hasFormula} ;

  IdentFunction v = v ;
  DerivativeFunction f = f ++ "'" ;

  TextbfTerm e = e ** {s = macroApp "\\textbf" (top e)} ;

  ConstTerm const = constant const ** {isNumber, isFormula = False} ;

  OperTerm op trm = {
    s = op.begin ++ usePrec op.ep1 trm ++ op.end ;
    p = op.p ;
    isNumber, isFormula = False
    } ;
      
  Oper2Term op x y = {
    s = op.begin ++ usePrec op.ep1 x ++ op.op ++ usePrec op.ep2 y ++ op.end ;
    p = op.p ;
    isNumber, isFormula = False
    } ; 

  MacroFormula ident =
    constant (ident) ;
  MacroTerm ident =
    constant (ident) ** {isNumber, isFormula = False} ; --- False impossible to know

  App1MacroFormula ident term =
    constant (ident ++ curly (mftop term)) ;
  App1MacroTerm ident term =
    constant (ident ++ curly (mtop term)) ** {isNumber, isFormula = False} ; --- False impossible to know

  App2MacroFormula ident x y =
    mconstant (ident ++ curly (mftop x) ++ curly (mftop y)) ;
  App2MacroTerm ident x y =
    mconstant (ident ++ curly (mtop x) ++ curly (mtop y)) ** {isNumber, isFormula = False} ; --- isNumber and precedence impossible to know

  App3MacroFormula ident x y z =
    mconstant (ident ++ curly (mftop x) ++ curly (mftop y) ++ curly (mftop z)) ;
  App3MacroTerm ident x y z =
    mconstant (ident ++ curly (mtop x) ++ curly (mtop y) ++ curly (mtop z)) ** {isNumber, isFormula = False} ; --- False impossible to know

  App4MacroFormula ident x y z u =
    mconstant (ident ++ curly (mftop x) ++ curly (mftop y) ++ curly (mftop z) ++ curly (mftop u)) ;
  App4MacroTerm ident x y z u =
    mconstant (ident ++ curly (mtop x) ++ curly (mtop y) ++ curly (mtop z) ++ curly (mtop u)) ** {isNumber, isFormula = False} ; --- False impossible to know

  App5MacroFormula ident x y z t u =
    mconstant (ident ++ curly (mftop x) ++ curly (mftop y) ++ curly (mftop z) ++ curly (mftop t) ++ curly (mftop u)) ;
  App5MacroTerm ident x y z t u =
    mconstant (ident ++ curly (mtop x) ++ curly (mtop y) ++ curly (mtop z) ++ curly (mftop t) ++ curly (mtop u)) ** {isNumber, isFormula = False} ; --- False impossible to know

  -- the arguments of a macro, each in braces: as a term (t) and as in a formula (f)
  AppMacroTerm ident xs = mconstant (ident ++ xs.t) ** {isNumber, isFormula = False} ;
  AppMacroFormula ident xs = mconstant (ident ++ xs.f) ;
  OneMacroArg x = {t = curly (mtop x) ; f = curly (mftop x)} ;
  ConsMacroArg x xs = {t = curly (mtop x) ++ xs.t ; f = curly (mftop x) ++ xs.f} ;

  StringMacro s = s.s ;
  
oper

  -- a term where a bare formula cannot stand: a side of an equation or of \in, a whole expression
  termTop : TermPrecNum -> Str = \t -> case t.isFormula of {
    True => parenth t.s ;
    False => top t
    } ;
  termsTop : {s : Str ; isPl, hasFormula : Bool} -> Str = \ts -> case ts.hasFormula of {
    True => parenth ts.s ;
    False => ts.s
    } ;

  tinfixl : Prec -> Str -> (_,_ : TermPrecNum) -> TermPrecNum = \p, op, x, y ->
    infixl p op x y ** {isNumber, isFormula = False} ;
  tinfixr : Prec -> Str -> (_,_ : TermPrecNum) -> TermPrecNum = \p, op, x, y ->
    infixr p op x y ** {isNumber, isFormula = False} ;
  tprefix : Prec -> Str -> TermPrecNum -> TermPrecNum = \p, op, x ->
    prefix p op x ** {isNumber, isFormula = False} ;
---  tinfix : Prec -> Str -> (_,_ : TermPrecNum) -> TermPrecNum = \p, op, x, y ->
   --- infix p op x y ** {isNumber, isFormula = False} ;
  tconstant : Str -> TermPrecNum = \s ->
    constant s ** {isNumber, isFormula = False} ;

  tbracket : Str -> Str -> TermPrec -> TermPrec = \begin, end, t ->
    tconstant (begin ++ top t ++ end) ;

  -- to be usable at runtime, therefore ++
  mathEnvStr : Str -> Str = \s -> "$" ++ s ++ "$" ;
  curlyStr : Str -> Str = \s -> "{" ++ s ++ "}" ;

  macroApp = overload {
    macroApp : (f : Str) -> Str = \f -> f ;
    macroApp : (f, x : Str) -> Str = \f, x -> f ++ "{" ++ x ++ "}" ;
    macroApp : (f, x, y : Str) -> Str = \f, x, y ->
      f ++ "{" ++ x ++ "} {" ++ y ++ "}" ;
    macroApp : (f, x, y, z : Str) -> Str = \f, x, y, z ->
      f ++ "{" ++ x ++ "} {" ++ y ++ "} {" ++ z ++ "}" ;
    macroApp : (f, x, y, z, u : Str) -> Str = \f, x, y, z, u ->
      f ++ "{" ++ x ++ "} {" ++ y ++ "} {" ++ z ++ "} {" ++ u ++ "}" ;
   } ;

  OperT : Type = {
    begin, end : Str ;
    p : Prec ;  -- p = resulting
    ep1 : Prec ; -- ep1 = expected of arg
    } ;
    
  Oper2T : Type = {
    begin, op, end : Str ; -- op = between args
    p : Prec ;  -- p = resulting
    ep1 : Prec ; -- ep1 = expected, first arg
    ep2 : Prec ; -- ep2 = expected, second arg
    } ;
  
  mkOper = overload {
    mkOper : Str -> OperT  -- prefix, lowest Prec
      = \c -> {begin = c ; end = "" ; p = 0 ; ep1 = 1} ;
    mkOper : Str -> Str -> OperT   -- bracket, highest prec
      = \b, e -> {begin = b ; end = e ; p = highest ; ep1 = 0} ;
    mkOper : Str -> Prec -> OperT -- prefix, argument one higher than result
      = \c, p -> {begin = c ; end = "" ; p = p ; ep1 = nextPrec p} ;
    mkOper : (beg, end : Str) -> Prec -> OperT
      = \beg, end , p -> {begin = beg ;  end = end ; p = p ; ep1 = nextPrec p} ;
    mkOper : (beg, end : Str) -> Prec -> Prec -> OperT -- worst case
      = \beg, end, p, p1 ->
        {begin = beg ;  end = end ; p = p ; ep1 = p1} ;
    } ;
    
  prefixOper : Str -> Prec -> Prec -> OperT
    = \op, p, ep -> mkOper op "" p ep ;
  postfixOper : Str -> Prec -> Prec -> OperT
    = \op, p, ep -> mkOper "" op p ep ;
  macroOper : Str -> Prec -> Prec -> OperT
    = \op, p, ep -> mkOper (op + "{") "}" p ep ; 

  mkOper2 = overload {
    mkOper2 : Str -> Oper2T
      = \c -> {begin, end = "" ; op = c ; p = 0 ; ep1, ep2 = 1} ; -- lowest Prec
    mkOper2 : Str -> Str -> Oper2T
      = \b, e -> {begin = b ; end = e ; op = "" ; p = highest ; ep1, ep2 = 0} ; -- bracket, highest prec
    mkOper2 : Str -> Prec -> Oper2T
      = \c, p -> {begin, end = "" ; op = c ; p = p ; ep1, ep2 = nextPrec p} ; -- non-associative
    mkOper2 : Str -> Prec -> Prec -> Prec -> Oper2T
      = \c, p, p1, p2 -> {begin, end = "" ; op = c ; p = p ; ep1 = p1 ; ep2 = p2} ; -- associative
    mkOper2 : (beg, op, end : Str) -> Prec -> Oper2T
      = \beg, op, end , p -> {begin = beg ;  end = end ; op = op ; p = p ; ep1, ep2 = nextPrec p} ;
    mkOper2 : (beg, op, end : Str) -> Prec -> Prec -> Prec -> Oper2T -- worst case
      = \beg, op, end , p, p1, p2 ->
        {begin = beg ;  end = end ; op = op ; p = p ; ep1 = p1 ; ep2 = p2} ;
    } ;

  macroOper2 : Str -> Prec -> Prec -> Prec -> Oper2T
    = \op, p, ep1, ep2 -> mkOper2 (op ++ "{") "} {" "}" p ep1 ep2  ; 

  curly : Str -> Str = \s -> "{" ++ s ++ "}" ;

-- to prevent ambiguities from the use of macros
-- (a formula in a second pair of braces, which LaTeX does not show: bare, it would
-- be tried after every brace, as any name can be a macro)
  mtop : TermPrecNum -> Str = \t -> case t.isFormula of {
    True => "{" ++ t.s ++ "}" ;
    False => usePrec highest t
    } ;
  mftop : TermPrec -> Str = top ;
  mconstant : Str -> TermPrec = mkPrec 3 ;
  
}