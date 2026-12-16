concrete CategoriesGer of Categories =
  IdentifiersLatex **
  CategoriesFunctor - [BaseArgKind, ConsArgKind] with
    (Utilities = UtilitiesGer),
    (Syntax = SyntaxGer),
    (Symbolic = SymbolicGer),
    (Markup = MarkupGer) **
  open
    SyntaxGer,
    UtilitiesGer,
    ParadigmsGer
  in {

-- "für alle geraden Zahlen": the plural of a list of kinds (pl) has the weak
-- adjectives, with an empty determiner (weakPl_Det), so that all_Predet before
-- it gives "alle geraden Zahlen", not "alle gerade Zahlen"; its other use, the
-- dative of function kinds ("von geraden Zahlen"), is the same in both
-- declensions. The lincat is the functor's: a fourth NP in it would multiply
-- the size of the functions of lists of kinds.
lin
  BaseArgKind kind = {
    sg = case kind.isPl of {
      True => toArgKindNP (mkNP aPl_Det (useKind kind)) ;
      False => toArgKindNP (mkNP aSg_Det (useKind kind))
      } ;
    neg = case kind.isPl of {
      True => toArgKindNP (mkNP (mkDet no_Quant pluralNum) (useKind kind)) ;
      False => toArgKindNP (mkNP no_Quant (useKind kind))
      } ;
    pl = toArgKindNP (mkNP weakPl_Det (useKind kind))
    } ;
  ConsArgKind kind kinds = {
    sg = case kind.isPl of {
      True => toArgKindNP (mkNP and_Conj (mkNP aPl_Det (useKind kind)) (fromArgKindNP kinds.sg)) ;
      False => toArgKindNP (mkNP and_Conj (mkNP aSg_Det (useKind kind)) (fromArgKindNP kinds.sg))
      } ;
    neg = case kind.isPl of {
      True => toArgKindNP (mkNP and_Conj (mkNP (mkDet no_Quant pluralNum) (useKind kind)) (fromArgKindNP kinds.neg)) ;
      False => toArgKindNP (mkNP and_Conj (mkNP no_Quant (useKind kind)) (fromArgKindNP kinds.neg))
      } ;
    pl = toArgKindNP (mkNP and_Conj (mkNP weakPl_Det (useKind kind)) (fromArgKindNP kinds.pl))
    } ;
}
