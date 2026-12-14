concrete IdentifiersLatex of Identifiers =
  open Formal, Prelude in {

lincat
  Term = TermPrecNum ;
  Ident = Str ;

lin
  IdentTerm x =  constant x ** {isNumber, isFormula = False} ;
  NumberTerm n = constant n.s ** {isNumber = True ; isFormula = False} ;

  StrIdent s = s.s ;

oper
  TermPrecNum = TermPrec ** {
    isNumber : Bool ;
    isFormula : Bool  -- a formula as a term (FormulaTerm): bare only as an argument
    } ;
}