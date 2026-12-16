concrete NaprocheWordsGer of NaprocheWords = CategoriesGer **

-- partial: the words that the Mathlib informalization uses

open
  (I=IrregGer), UtilitiesGer, ParadigmsGer in {

lin equal_Adj = mkAdj (mkA "gleich") ;
lin irreflexive_Adj = mkAdj (mkA "irreflexiv") ;
lin subsingleton_Noun = mkNoun (mkN "Subsingleton" "Subsingletons" neuter) ;


-- written by Claude for the Mathlib informalization (16-17 Dec 2026), to be reviewed:
-- the words of the English entries of mathlib-informath that had no German
lin negation_Noun = mkNoun (mkN "Negation" "Negationen" feminine) ;
lin set_Adj = mkAdj (mkA "mengenartig") ;
lin carrier_Noun = mkNoun (mkN "Trägermenge" "Trägermengen" feminine) ;
lin application_Noun = mkNoun (mkN "Anwendung" "Anwendungen" feminine) ;
lin composable_Adj = mkAdj (mkA "komponierbar") ;
lin tuple_Noun = mkNoun (mkN "Tupel" "Tupel" neuter) ;
lin powerset_Noun = mkNoun (mkN "Potenzmenge" "Potenzmengen" feminine) ;
lin Euclidean_Adj = mkAdj (mkA "euklidisch") ;
lin construct_Noun = mkNoun (mkN "Konstrukt" "Konstrukte" neuter) ;
lin surjection_Noun = mkNoun (mkN "Surjektion" "Surjektionen" feminine) ;
lin arbitrary_Adj = mkAdj (mkA "beliebig") ;
lin definition_Noun = mkNoun (mkN "Definition" "Definitionen" feminine) ;
lin coreflexive_Adj = mkAdj (mkA "koreflexiv") ;
lin disconnection_Noun = mkNoun (mkN "Trennung" "Trennungen" feminine) ;
lin comparable_Adj = mkAdj (mkA "vergleichbar") ;
lin axiom_Noun = mkNoun (mkN "Axiom" "Axiome" neuter) ;
lin same_Adj = mkAdj (mkA "gleich") ;
lin fixpoint_Noun = mkNoun (mkN "Fixpunkt" "Fixpunkte" masculine) ;
lin expression_Noun = mkNoun (mkN "Ausdruck" "Ausdrücke" masculine) ;
lin meet_Noun = mkNoun (mkN "Infimum" "Infima" neuter) ;

}
