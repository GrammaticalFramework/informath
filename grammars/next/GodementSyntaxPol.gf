concrete GodementSyntaxPol of GodementSyntax =
  MathExtensionsPol
  **
  GodementSyntaxFunctor - [
    defVP, defAPVP, defNPVP,  -- defVP clashes with ResPol
    DefAdjJmt, DefAdjCJmt, DefNounJmt, DefAnyKindJmt, NamingJmt, NamingKindJmt,
    WeDefineExpJmt, WeSayJmt, DenoteJmt, IsDenotedJmt,
    Condition, NecSuffProp, necessary_Condition, sufficient_Condition, necsuff_Condition,
    ExistUniqueProp, CalledExp, DenotedExp, EndowedExp, NamelyExp, SynonymAdj, RespAdj,
    PostAdj2Kind, WithPropertyKind, PropertiesKind, OfTheFormKind, DeclSuchThatKind,
    NumDet, HavePred, HaveProp, NumDetKindQuant, a_NumDet, no_NumDet,
    AtLeastNumDet, AtMostNumDet, ExactlyNumDet
    ] with
    (Syntax = SyntaxPol),
    (Symbolic = SymbolicPol),
    (Grammar = GrammarPol),
    (Extend = ExtendPol),
    (Utilities = UtilitiesPol),
    (UtilitiesGodement = UtilitiesGodementPol)
  ** open
    (S = SyntaxPol),
    (G = GrammarPol),
    (E = ExtendPol),
    (R = ResPol),
    UtilitiesPol,
    UtilitiesGodementPol,
    Formal,
    Prelude
in {

-- written by Claude, to be reviewed

oper
  DefV : Type = {v2 : S.V2 ; adv : S.AdV ; mode : DefMode} ;
  strAdvP : Str -> S.Adv = \s -> lin Adv {s = s} ;
  ifAdvP : S -> S.Adv = \s -> S.mkAdv (UtilitiesPol.mkSubj ", jeśli") s ;
  reflVP : Str -> VP = \v -> S.mkVP (UtilitiesPol.mkV v ** {refl = "się"}) ;  -- nazywa się

-- the term defined is in the instrumental: "pierścień K nazywa się przemiennym";
-- but "K jest z definicji X"
  instrNP : NP -> Str = \np -> np.dep ! R.InstrC ;
  apStr : AP -> NP -> R.Case -> Str = \ap, np, c -> ap.s ! R.AF np.gn c ;
  defNP : DefV -> NP -> NP -> S = \dv, x, y -> case dv.mode of {
    ByDef => S.mkS (S.mkCl x (S.mkVP (strAdvP (dv.adv.s ++ instrNP y)))) ;
    _ => S.mkS (S.mkCl x (S.mkVP (reflVP "nazywać") (strAdvP (instrNP y))))
    } ;
  defAP : DefV -> NP -> AP -> S = \dv, x, ap -> case dv.mode of {
    ByDef => S.mkS (S.mkCl x (S.mkVP (strAdvP (dv.adv.s ++ apStr ap x R.Nom)))) ;
    _ => S.mkS (S.mkCl x (S.mkVP (reflVP "nazywać") (strAdvP (apStr ap x R.Instr))))
    } ;

lin
  DefAdjJmt label hypos x dv adj prop =
    defJmt label hypos (postAdvS (defAP dv x adj) (ifAdvP (partProp prop))) ;
  DefAdjCJmt label hypos xs dv adj prop =
    defJmt label hypos (postAdvS (defAP dv (S.mkNP S.and_Conj xs) adj) (ifAdvP (partProp prop))) ;
  DefNounJmt label hypos x dv kind prop =
    defJmt label hypos (postAdvS (defNP dv x (S.mkNP S.a_Det (useKind kind))) (ifAdvP (partProp prop))) ;
  DefAnyKindJmt label hypos kind dv df =
    defJmt label hypos (defNP dv (S.mkNP S.a_Det (useKind kind)) (S.mkNP any_Det (useKind df))) ;
  NamingJmt label hypos x dv y =
    defJmt label hypos (defNP dv x y) ;
  NamingKindJmt label hypos kind dv df =
    defJmt label hypos (defNP dv (S.mkNP S.aPl_Det (useKind kind)) (S.mkNP S.aPl_Det (useKind df))) ;
  -- "definiujemy G jako X"
  WeDefineExpJmt label hypos x y =
    defJmt label hypos (S.mkS (S.mkCl weNP
      (S.mkVP (S.mkVP defineG_V2 x) (S.mkAdv (UtilitiesPol.mkPrep "jako" R.Acc) y)))) ;
  WeSayJmt label hypos p q =
    defJmt label hypos (S.mkS (S.mkCl weNP (S.mkVP say_VS (postAdvS (partProp p) (ifAdvP (partProp q)))))) ;

-- "oznaczamy X symbolem t", "X oznacza się symbolem t"
oper
  symbolem_Prep : S.Prep = UtilitiesPol.mkPrep "symbolem" R.Nom ;
lin
  DenoteJmt label hypos t x =
    defJmt label hypos (S.mkS (S.mkCl weNP
      (S.mkVP (S.mkVP denote_V2 x) (S.mkAdv symbolem_Prep t)))) ;
  IsDenotedJmt label hypos x t =
    defJmt label hypos (S.mkS (S.mkCl x (S.mkVP (reflVP "oznaczać") (S.mkAdv symbolem_Prep t)))) ;

-- "aby x był odwracalny, potrzeba i wystarcza, aby P" needs forms that the
-- propositions do not have: "x jest odwracalny wtedy i tylko wtedy, gdy P"
lincat
  Condition = S.Subj ;
lin
  NecSuffProp cond x pred prop =
    simpleProp (postAdvS (S.mkS (S.mkCl x pred)) (S.mkAdv cond (partProp prop))) ;
  necessary_Condition = only_if_Subj ;
  sufficient_Condition = UtilitiesPol.mkSubj ", jeśli" ;
  necsuff_Condition = iff_Subj ;

-- "istnieje dokładnie jeden element taki, że P"
  ExistUniqueProp argkind prop =
    simpleProp (S.mkS (E.ExistsNP (S.mkNP (S.mkDet (S.mkCard exactly_AdN oneG_Card))
      (suchThatCN (useKind argkind) (partProp prop))))) ;

-- the participles agree with the expression they follow:
-- "jądro f, oznaczane przez Ker(f)", "podgrupa G, zwana jądrem f"
lin
  CalledExp x y =
    S.mkNP x (strAdvP ("," ++ apStr (S.mkAP (UtilitiesPol.mkA "zwany")) x R.Nom ++ instrNP y ++ ",")) ;
  DenotedExp x t =
    S.mkNP x (strAdvP ("," ++ apStr (S.mkAP (UtilitiesPol.mkA "oznaczany")) x R.Nom
      ++ "przez" ++ t.dep ! R.AccPrep ++ ",")) ;
  EndowedExp x y =
    S.mkNP x (strAdvP ("," ++ apStr (S.mkAP (UtilitiesPol.mkA "wyposażony")) x R.Nom
      ++ "w" ++ y.dep ! R.AccPrep ++ ",")) ;
  NamelyExp x y =
    S.mkNP x (strAdvP ("," ++ namely_Str ++ y.nom ++ ",")) ;

-- "no" needs a negated verb with its object in the genitive: "G nie ma żadnej podgrupy"
lincat
  NumDet = {det : S.Det ; isNeg : Bool} ;
oper
  posDet : S.Det -> {det : S.Det ; isNeg : Bool} = \d -> {det = d ; isNeg = False} ;
  haveVP : {det : S.Det ; isNeg : Bool} -> CN -> VP = \d, cn ->
    let vp : VP = S.mkVP S.have_V2 (S.mkNP d.det cn)
    in case d.isNeg of {
      True => vp ** {prefix = "nie" ++ vp.prefix ; sufix = \\_, gn => vp.sufix ! R.Neg ! gn} ;
      False => vp
      } ;
lin
  HavePred det noun = haveVP det noun ;
  HaveProp x det noun = simpleProp (S.mkS (S.mkCl x (haveVP det noun))) ;
  NumDetKindQuant det kind = S.mkNP det.det (useKind kind) ;
  a_NumDet = posDet S.a_Det ;
  no_NumDet = {det = S.mkDet S.no_Quant ; isNeg = True} ;
  AtLeastNumDet c = posDet (S.mkDet (S.mkCard S.at_least_AdN c)) ;
  AtMostNumDet c = posDet (S.mkDet (S.mkCard S.at_most_AdN c)) ;
  ExactlyNumDet c = posDet (S.mkDet (S.mkCard exactly_AdN c)) ;

-- the synonym agrees: "podgrupa normalna (czyli niezmiennicza)"
  SynonymAdj a b = a ** {s = \\f => a.s ! f ++ "(" ++ or_Str ++ b.s ! f ++ ")"} ;
  RespAdj a b = a ** {s = \\f => a.s ! f ++ "(" ++ resp_Str ++ b.s ! f ++ ")"} ;

-- the participle agrees with the kind: "podgrupa G generowana przez B"
oper
  postAdvAP : AP -> S.Adv -> AP = \ap, adv -> ap ** {s = \\f => ap.s ! f ++ adv.s ; isPost = True} ;
lin
  PostAdj2Kind kind rel y = {
    cn = S.mkCN (postAdvAP rel.ap (S.mkAdv rel.prep y)) (S.mkCN kind.cn kind.adv) ;
    adv = strAdvP []
    } ;
  WithPropertyKind kind x prop = {
    cn = S.mkCN kind.cn (latexNP (mkSymb x)) ;
    adv = ccAdv kind.adv (strAdvP ("o tej własności , że" ++ (S.mkUtt (partProp prop)).s))
    } ;
  PropertiesKind kind enum = {
    cn = kind.cn ;
    adv = ccAdv kind.adv (strAdvP ("o następujących własnościach" ++ enumPropStr enum))
    } ;
  -- "element $e \in X$ taki, że P", agreeing
  DeclSuchThatKind kind decl prop = {
    cn = suchThatCN (S.mkCN (S.mkCN kind.cn (strNP (sStr (partProp decl)))) kind.adv) (partProp prop) ;
    adv = strAdvP []
    } ;
  OfTheFormKind kind t decl = {
    cn = kind.cn ;
    adv = ccAdv kind.adv
           (strAdvP ("postaci" ++ (S.mkUtt t).s ++ "," ++ (S.mkAdv whereG_Subj (partProp decl)).s ++ optCommaG))
    } ;

}
