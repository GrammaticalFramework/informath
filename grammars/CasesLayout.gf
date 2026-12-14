-- The layout of terms by cases in LaTeX: a left brace, and on each row a value
-- and its condition. The words are given by the language.

resource CasesLayout = open Formal, Prelude in {

oper
  bracedCases : Str -> Str -> Str -> {s : Str ; p : Prec ; isNumber, isFormula : Bool} = \rows, other, otherwise ->
    constant ("\\begin" ++ "{" ++ "cases" ++ "}" ++ rows ++
              other ++ "&" ++ textWord otherwise ++ "\\end" ++ "{" ++ "cases" ++ "}") ** {isNumber, isFormula = False} ;

  caseRow : Str -> TermPrec -> TermPrec -> Str = \word, value, cond ->
    top value ++ "&" ++ textWord word ++ "\\;" ++ top cond ++ "\\\\" ;

  textWord : Str -> Str = \w -> "\\text" ++ "{" ++ w ++ "}" ;

}
