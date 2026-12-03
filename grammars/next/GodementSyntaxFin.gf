concrete GodementSyntaxFin of GodementSyntax =
  MathExtensionsFin
  **
  GodementSyntaxFunctor - [
    DefAdjJmt, DefAdjCJmt, DefNounJmt, DefAnyKindJmt, NamingJmt, NamingKindJmt,
    WeDefineExpJmt, WeSayJmt, DenoteJmt, IsDenotedJmt,
    Condition, NecSuffProp, necessary_Condition, sufficient_Condition, necsuff_Condition,
    ExistUniqueProp, EndowedExp, SynonymAdj, RespAdj,
    PostAdj2Kind, WithPropertyKind, PropertiesKind, OfTheFormKind, DeclSuchThatKind,
    NumberOfExp, SetOfAllExp
    ] with
    (Syntax = SyntaxFin),
    (Symbolic = SymbolicFin),
    (Grammar = GrammarFin),
    (Extend = ExtendFin),
    (Utilities = UtilitiesFin),
    (UtilitiesGodement = UtilitiesGodementFin)
  ** open
    ParadigmsFin,
    (S = SyntaxFin),
    (G = GrammarFin),
    (E = ExtendFin),
    (R = ResFin),
    UtilitiesFin,
    UtilitiesGodementFin,
    Formal,
    Prelude
in {

-- written by Claude, to be reviewed

oper
  DefV : Type = {v2 : S.V2 ; adv : S.AdV ; mode : DefMode} ;
  strAdvF : Str -> S.Adv = \s -> lin Adv {s = s} ;
  ifAdvF : S -> S.Adv = \s -> S.mkAdv (UtilitiesFin.mkSubj ", jos") s ;

-- the term defined is in the translative: "rengasta K sanotaan kommutatiiviseksi",
-- "lukua p kutsutaan renkaan K karakteristikaksi"; but "K on määritelmän mukaan X"
  defNP : DefV -> NP -> NP -> S = \dv, x, y -> case dv.mode of {
    ByDef => mkS (mkCl x (mkVP (strAdvF (dv.adv.s ++ (mkUtt y).s)))) ;
    _ => mkS (mkCl x (mkVP (passiveVP dv.v2) (strAdvF (translNP y))))
    } ;
  defAP : DefV -> NP -> AP -> S = \dv, x, ap -> case dv.mode of {
    ByDef => mkS (mkCl x (mkVP (strAdvF (dv.adv.s ++ predAP (agrNum x.a) ap)))) ;
    _ => mkS (mkCl x (mkVP (passiveVP dv.v2)
           (strAdvF (ap.s ! False ! R.NCase (agrNum x.a) R.Transl))))
    } ;
  -- the predicative: "G on abelin", "G ja H ovat isomorfisia"
  predAP : R.Number -> AP -> Str = \n, ap -> case n of {
    R.Sg => ap.s ! False ! R.NCase R.Sg R.Nom ;
    R.Pl => ap.s ! False ! R.NCase R.Pl R.Part
    } ;
  translNP : NP -> Str = \np -> np.s ! R.NPCase R.Transl ;
  agrNum : R.Agr -> R.Number = \a -> case a of {
    R.Ag n _ => n ;
    R.AgPol => R.Sg
    } ;

lin
  DefAdjJmt label hypos x dv adj prop =
    defJmt label hypos (postAdvS (defAP dv x adj) (ifAdvF (partProp prop))) ;
  DefAdjCJmt label hypos xs dv adj prop =
    defJmt label hypos (postAdvS (defAP dv (mkNP and_Conj xs) adj) (ifAdvF (partProp prop))) ;
  DefNounJmt label hypos x dv kind prop =
    defJmt label hypos (postAdvS (defNP dv x (mkNP a_Det (useKind kind))) (ifAdvF (partProp prop))) ;
  DefAnyKindJmt label hypos kind dv df =
    defJmt label hypos (defNP dv (mkNP a_Det (useKind kind)) (mkNP any_Det (useKind df))) ;
  NamingJmt label hypos x dv y =
    defJmt label hypos (defNP dv x y) ;
  NamingKindJmt label hypos kind dv df =
    defJmt label hypos (defNP dv (mkNP aPl_Det (useKind kind)) (mkNP aPl_Det (useKind df))) ;
  WeDefineExpJmt label hypos x y =
    defJmt label hypos (mkS (mkCl weNP (mkVP (mkVP defineG_V2 x) (strAdvF (translNP y))))) ;
  WeSayJmt label hypos p q =
    defJmt label hypos (mkS (mkCl weNP (mkVP say_VS (postAdvS (partProp p) (ifAdvF (partProp q)))))) ;

-- "merkitään joukkoa $X$:llä": the notation in the adessive
  DenoteJmt label hypos t x =
    defJmt label hypos (mkS (mkCl weNP
      (mkVP (G.AdvVPSlash (mkVPSlash denote_V2) (S.mkAdv (casePrep adessive) t)) x))) ;
  IsDenotedJmt label hypos x t =
    defJmt label hypos (mkS (mkCl x (mkVP (passiveVP denote_V2) (S.mkAdv (casePrep adessive) t)))) ;

-- "jotta x olisi kääntyvä, on välttämätöntä ja riittävää, että P"
lincat
  Condition = {s : Str} ;
lin
  NecSuffProp cond x pred prop =
    simpleProp (symbS ("jotta" ++ (mkUtt (mkS conditionalTense (mkCl x pred))).s ++ ", on" ++ cond.s
                       ++ ", että" ++ (mkUtt (partProp prop)).s)) ;
  necessary_Condition = {s = "välttämätöntä"} ;
  sufficient_Condition = {s = "riittävää"} ;
  necsuff_Condition = {s = "välttämätöntä ja riittävää"} ;

-- "on olemassa täsmälleen yksi alkio x siten, että P"
  ExistUniqueProp argkind prop =
    simpleProp (mkS (E.ExistsNP (mkNP (mkDet (mkCard exactly_AdN oneG_Card))
      (suchThatCN (useKind argkind) (partProp prop))))) ;

  EndowedExp x y =
    mkNP x (strAdvF ("," ++ (S.mkAdv (prePrep adessive endowed_with_Str) y).s ++ ",")) ;

-- the synonym agrees: "normaalin (eli invariantin) aliryhmän"
  SynonymAdj a b = a ** {s = \\m, f => a.s ! m ! f ++ "(" ++ or_Str ++ b.s ! m ! f ++ ")"} ;
  RespAdj a b = a ** {s = \\m, f => a.s ! m ! f ++ "(" ++ resp_Str ++ b.s ! m ! f ++ ")"} ;

-- "B:n generoima G:n aliryhmä": the participle agrees, before the noun
  PostAdj2Kind kind rel y = {
    cn = mkCN (G.AdvAP rel.ap (S.mkAdv rel.prep y)) kind.cn ;
    adv = kind.adv
    } ;
  WithPropertyKind kind x prop = {
    cn = mkCN kind.cn (latexNP (mkSymb x)) ;
    adv = ccAdv kind.adv (strAdvF (", jolla on se ominaisuus, että" ++ (mkUtt (partProp prop)).s))
    } ;
  PropertiesKind kind enum = {
    cn = kind.cn ;
    adv = ccAdv kind.adv (strAdvF ("seuraavin ominaisuuksin" ++ enumPropStr enum))
    } ;
  OfTheFormKind kind t decl = {
    cn = kind.cn ;
    adv = ccAdv kind.adv
           (strAdvF ("muotoa" ++ (mkUtt t).s ++ "," ++ (S.mkAdv whereG_Subj (partProp decl)).s ++ optCommaG))
    } ;
  DeclSuchThatKind kind decl prop = {
    cn = mkCN kind.cn (strNP (sStr (partProp decl))) ;
    adv = ccAdv kind.adv (strAdvF ("siten, että" ++ (mkUtt (partProp prop)).s))
    } ;

-- genitives before the noun: "ryhmän G aliryhmien lukumäärä", "kaikkien alkioiden joukko"
  NumberOfExp kind = npGenNounNP (mkNP aPl_Det (useKind kind)) (mkCN numberG_N) ;
  SetOfAllExp kind = npGenNounNP (mkNP all_Predet (mkNP aPl_Det (useKind kind))) (mkCN set_N) ;

}
