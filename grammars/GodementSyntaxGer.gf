concrete GodementSyntaxGer of GodementSyntax =
  MathExtensionsGer
  **
  GodementSyntaxFunctor - [said_DefVerb, defined_DefVerb] with
    (Syntax = SyntaxGer),
    (Symbolic = SymbolicGer),
    (Grammar = GrammarGer),
    (Extend = ExtendGer),
    (Utilities = UtilitiesGer),
    (UtilitiesGodement = UtilitiesGodementGer)
  ** open
    ParadigmsGer,
    UtilitiesGodementGer,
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
