concrete ProofUnitsPol of ProofUnits = CategoriesPol **

-- the functions that proof texts (-proof-text) are made of
-- written by Claude, to be reviewed

open
  SyntaxPol,
  (P=ParadigmsPol),
  (R=ResPol),
  SymbolicPol,
  UtilitiesPol,
  (Grammar=GrammarPol)

in {

lincat
  [Unit] = Text ;
  Hence = SyntaxPol.Adv ;
  -- the number of cases with its noun ("dwa przypadki", "pięć przypadków"),
  -- and the ordinal in the locative ("w drugim przypadku")
  CaseNumber = {cases, loc : Str} ;

oper
  caseNumber : Str -> Str -> {cases, loc : Str} = \c, i -> {cases = c ; loc = i} ;
  -- "na mocy lematu 2", "wynika z lematu 2"
  byLabel : LabelT -> Str = \label -> (SyntaxPol.mkAdv (mkPrep "na mocy" R.Gen) label.np).s ;
  fromLabel : LabelT -> Str = \label -> (SyntaxPol.mkAdv (mkPrep "z" R.Gen) label.np).s ;
  labelStr : LabelT -> Str = \label -> (mkUtt label.np).s ;
  enoughText : Proposition -> Text = \prop -> prefixText "wystarczy pokazać , że" (propText prop) ;
  assumeText : Proposition -> Text = \prop -> prefixText "załóżmy , że" (propText prop) ;

lin
  HyposUnit hypos = hypos.text ;
  GoalHyposUnit hypos prop =
    prefixText ("aby udowodnić , że" ++ (mkUtt (partProp prop)).s ++ ",") hypos.text ;
  ConclusionUnit prop = mkText (topProp prop) ;

  UnitJmt unit = lin Text {s = ">" ++ unit.s} ; --- not to be used, just to be reached

----  UnitsProof units = units ;  -- as in the other languages

  HyposAssumption hypos = hypos.text ;
  IdentKindAssumption kind ident =
    mkText (Grammar.ImpP3 (latexNP (mkSymb ident)) (mkVP (useKind kind))) ;
  IdentExpAssumption exp ident =
    mkText (Grammar.ImpP3 (latexNP (mkSymb ident)) (mkVP exp)) ;
  PropAssumption prop label =
    ccText (assumeText prop) (strText ("(" ++ labelStr label ++ ")")) ;

  PropConclusion hence prop =
    prefixText hence.s (propText prop) ;
  SinceConclusion A B =
    ccText (strText "ponieważ") (commaText (propInText A)) (propText B) ;
  LabelConclusion label =
    strText ("wynika to" ++ fromLabel label) ;
  PropLabelConclusion hence prop label =
    ccText (strText hence.s) (propInText prop) (strText (byLabel label ++ ".")) ;
  -- no comma after these adverbials in Polish
  LabelPropConclusion label prop =
    ccText (strText (byLabel label)) (propText prop) ;
  HencePropConclusion hence prop =
    ccText (strText hence.s) (propText prop) ;
  FollowsPropConclusion prop =
    prefixText "stąd wynika , że" (propText prop) ;
  ObviousConclusion = strText "jest to oczywiste ." ;

  FirstVerifyGoal prop =
    prefixText "najpierw sprawdźmy , że" (propText prop) ;
  EnoughGoal prop = enoughText prop ;
  LabelEnoughGoal label prop =
    ccText (strText (byLabel label)) (enoughText prop) ;
  SinceLabelConclusion a label b =
    ccText (strText "ponieważ") (commaText (propInText a)) (strText (byLabel label)) (propText b) ;
  SinceLabelEnoughGoal a label b =
    ccText (strText "ponieważ") (commaText (propInText a)) (strText (byLabel label)) (enoughText b) ;
  HaveIndeedGoal prop =
    ccText (propInText prop) (strText ". istotnie :") ;
  HaveIndeedLabelGoal prop label =
    ccText (propInText prop) (strText (labelStr label ++ ". istotnie :")) ;
  ConclusionLabelUnit prop label =
    ccText (propInText prop) (strText (labelStr label ++ ".")) ;
  LabelPropLabelConclusion by prop label =
    ccText (strText (byLabel by)) (propInText prop) (strText (labelStr label ++ ".")) ;
  SinceGoal prop goal =
    ccText (strText "ponieważ") (commaText (propInText prop)) (enoughText goal) ;
  InductionGoal =
    strText "rozumujemy przez indukcję :" ;
  CasesGoal =
    strText "rozpatrzmy przypadki :" ;
  CaseGoal A h =
    ccText (prefixText "\\item" (assumeText A)) (strText ("(" ++ h ++ ")")) ;

  -- case analyses: "mamy dwa przypadki :", "w pierwszym przypadku załóżmy , że A ."
  NumberCasesGoal n = strText ("mamy" ++ n.cases ++ ":") ;
  NumberCaseGoal n A = prefixText ("w" ++ n.loc ++ "przypadku") (assumeText A) ;
  one_CaseNumber = caseNumber "jeden przypadek" "pierwszym" ;
  two_CaseNumber = caseNumber "dwa przypadki" "drugim" ;
  three_CaseNumber = caseNumber "trzy przypadki" "trzecim" ;
  four_CaseNumber = caseNumber "cztery przypadki" "czwartym" ;
  five_CaseNumber = caseNumber "pięć przypadków" "piątym" ;
  six_CaseNumber = caseNumber "sześć przypadków" "szóstym" ;
  seven_CaseNumber = caseNumber "siedem przypadków" "siódmym" ;
  eight_CaseNumber = caseNumber "osiem przypadków" "ósmym" ;
  nine_CaseNumber = caseNumber "dziewięć przypadków" "dziewiątym" ;

  noHence = P.mkAdv "" ;
  henceHence = P.mkAdv "zatem" ;
  thusHence = P.mkAdv "tak więc" ;
  thenHence = P.mkAdv "wtedy" ;
  altogetherHence = P.mkAdv "łącznie" ;
  afortioriHence = P.mkAdv "tym bardziej" ;
  inParticularHence = P.mkAdv "w szczególności" ;
  inBothCasesHence = P.mkAdv "w obu przypadkach" ;
  weConcludeHence = P.mkAdv "wnioskujemy , że" ;
  byDefinitionHence = P.mkAdv "z definicji" ;
  byRewritingHence = P.mkAdv "przez przepisanie" ;
  bySimplificationHence = P.mkAdv "przez uproszczenie" ;
  byComputationHence = P.mkAdv "przez obliczenie" ;
  byRoutineHence = P.mkAdv "przez rutynowe rozumowanie" ;

  BaseUnit = emptyText ;
  ConsUnit unit units = mkText unit units ;

}
