concrete GodementSyntaxGer of GodementSyntax =
  MathExtensionsGer
  **
  GodementSyntaxFunctor - [said_DefVerb, defined_DefVerb, SetOfAllExp] with
    (Syntax = SyntaxGer),
    (Symbolic = SymbolicGer),
    (Grammar = GrammarGer),
    (Extend = ExtendGer),
    (Utilities = UtilitiesGer),
    (UtilitiesGodement = UtilitiesGodementGer)
  ** open
    ParadigmsGer,
    SyntaxGer,
    UtilitiesGer,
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

  -- "die Menge aller ganzen Zahlen": alle_Det, weak adjectives
  SetOfAllExp kind =
    mkNP the_Det (complCN (mkCN set_N) possess_Prep (mkNP alle_Det (useKind kind))) ;

}
