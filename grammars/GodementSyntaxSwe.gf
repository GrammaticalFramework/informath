concrete GodementSyntaxSwe of GodementSyntax =
  MathExtensionsSwe
  **
  GodementSyntaxFunctor - [said_DefVerb, defined_DefVerb] with
    (Syntax = SyntaxSwe),
    (Symbolic = SymbolicSwe),
    (Grammar = GrammarSwe),
    (Extend = ExtendSwe),
    (Utilities = UtilitiesSwe),
    (UtilitiesGodement = UtilitiesGodementSwe)
  ** open
    ParadigmsSwe,
    UtilitiesGodementSwe,
    Formal,
    Prelude
in {

-- written by Claude, to be reviewed: as in French, "E wird X genannt" /
-- "E kallas X" and "E ist nach Definition X" / "E är per definition X",
-- not the English "is said to be X"
lin
  said_DefVerb = {v2 = call_V2 ; adv = by_definition_AdV ; mode = PassDirect} ;
  defined_DefVerb = {v2 = defineG_V2 ; adv = by_definition_AdV ; mode = ByDef} ;

}
