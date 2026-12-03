concrete ProofUnitsFin of ProofUnits = CategoriesFin **

-- the functions that proof texts (-proof-text) are made of
-- written by Claude, to be reviewed

open
  SyntaxFin,
  ParadigmsFin,
  (P=ParadigmsFin),
  SymbolicFin,
  UtilitiesFin,
  (Grammar=GrammarFin)

in {

lincat
  [Unit] = Text ;
  Hence = SyntaxFin.Adv ;
  -- the number of cases with its noun ("kaksi tapausta"), and the ordinal in
  -- the inessive ("toisessa tapauksessa")
  CaseNumber = {cases, iness : Str} ;

oper
  caseNumber : Str -> Str -> {cases, iness : Str} = \c, i -> {cases = c ; iness = i} ;
  -- "lemman 2 nojalla", "seuraa lemmasta 2"
  byLabel : LabelT -> Str = \label -> (SyntaxFin.mkAdv (postPrep genitive "nojalla") label.np).s ;
  fromLabel : LabelT -> Str = \label -> (SyntaxFin.mkAdv (casePrep elative) label.np).s ;
  labelStr : LabelT -> Str = \label -> (mkUtt label.np).s ;
  enoughText : Proposition -> Text = \prop -> prefixText "riittää osoittaa , että" (propText prop) ;
  assumeText : Proposition -> Text = \prop -> prefixText "oletetaan , että" (propText prop) ;

lin
  HyposUnit hypos = hypos.text ;
  GoalHyposUnit hypos prop =
    prefixText ("sen todistamiseksi , että" ++ (mkUtt (partProp prop)).s ++ ",") hypos.text ;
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
    ccText (strText "koska") (commaText (propInText A)) (propText B) ;
  LabelConclusion label =
    strText ("tämä seuraa" ++ fromLabel label) ;
  PropLabelConclusion hence prop label =
    ccText (strText hence.s) (propInText prop) (strText (byLabel label ++ ".")) ;
  -- no comma after these adverbials in Finnish
  LabelPropConclusion label prop =
    ccText (strText (byLabel label)) (propText prop) ;
  HencePropConclusion hence prop =
    ccText (strText hence.s) (propText prop) ;
  FollowsPropConclusion prop =
    prefixText "tästä seuraa , että" (propText prop) ;
  ObviousConclusion = strText "tämä on ilmeistä ." ;

  FirstVerifyGoal prop =
    prefixText "osoitetaan ensin , että" (propText prop) ;
  EnoughGoal prop = enoughText prop ;
  LabelEnoughGoal label prop =
    ccText (strText (byLabel label)) (enoughText prop) ;
  SinceLabelConclusion a label b =
    ccText (strText "koska") (commaText (propInText a)) (strText (byLabel label)) (propText b) ;
  SinceLabelEnoughGoal a label b =
    ccText (strText "koska") (commaText (propInText a)) (strText (byLabel label)) (enoughText b) ;
  HaveIndeedGoal prop =
    ccText (propInText prop) (strText ". nimittäin :") ;
  HaveIndeedLabelGoal prop label =
    ccText (propInText prop) (strText (labelStr label ++ ". nimittäin :")) ;
  ConclusionLabelUnit prop label =
    ccText (propInText prop) (strText (labelStr label ++ ".")) ;
  LabelPropLabelConclusion by prop label =
    ccText (strText (byLabel by)) (propInText prop) (strText (labelStr label ++ ".")) ;
  SinceGoal prop goal =
    ccText (strText "koska") (commaText (propInText prop)) (enoughText goal) ;
  InductionGoal =
    strText "todistetaan induktiolla :" ;
  CasesGoal =
    strText "tarkastellaan eri tapauksia :" ;
  CaseGoal A h =
    ccText (prefixText "\\item" (assumeText A)) (strText ("(" ++ h ++ ")")) ;

  -- case analyses: "on kaksi tapausta :", "ensimmäisessä tapauksessa oletetaan , että A ."
  NumberCasesGoal n = strText ("on" ++ n.cases ++ ":") ;
  NumberCaseGoal n A = prefixText (n.iness ++ "tapauksessa") (assumeText A) ;
  one_CaseNumber = caseNumber "yksi tapaus" "ensimmäisessä" ;
  two_CaseNumber = caseNumber "kaksi tapausta" "toisessa" ;
  three_CaseNumber = caseNumber "kolme tapausta" "kolmannessa" ;
  four_CaseNumber = caseNumber "neljä tapausta" "neljännessä" ;
  five_CaseNumber = caseNumber "viisi tapausta" "viidennessä" ;
  six_CaseNumber = caseNumber "kuusi tapausta" "kuudennessa" ;
  seven_CaseNumber = caseNumber "seitsemän tapausta" "seitsemännessä" ;
  eight_CaseNumber = caseNumber "kahdeksan tapausta" "kahdeksannessa" ;
  nine_CaseNumber = caseNumber "yhdeksän tapausta" "yhdeksännessä" ;

  noHence = P.mkAdv "" ;
  henceHence = P.mkAdv "siis" ;
  thusHence = P.mkAdv "näin ollen" ;
  thenHence = P.mkAdv "silloin" ;
  altogetherHence = P.mkAdv "kaiken kaikkiaan" ;
  afortioriHence = P.mkAdv "sitä suuremmalla syyllä" ;
  inParticularHence = P.mkAdv "erityisesti" ;
  inBothCasesHence = P.mkAdv "kummassakin tapauksessa" ;
  weConcludeHence = P.mkAdv "päätellään , että" ;
  byDefinitionHence = P.mkAdv "määritelmän nojalla" ;
  byRewritingHence = P.mkAdv "uudelleenkirjoittamalla" ;
  bySimplificationHence = P.mkAdv "sieventämällä" ;
  byComputationHence = P.mkAdv "laskemalla" ;
  byRoutineHence = P.mkAdv "rutiinipäättelyllä" ;

  BaseUnit = emptyText ;
  ConsUnit unit units = mkText unit units ;

}
