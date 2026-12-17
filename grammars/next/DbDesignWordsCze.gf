concrete DbDesignWordsCze of DbDesignWords = CategoriesCze **
open UtilitiesCze, ParadigmsCze, SyntaxCze in {
-- all words written by Claude, to be reviewed
lin attribute_Noun = mkNoun (mkN "atribut" "atributu" mascInanimate) ; ---Claude
lin database_Noun = mkNoun (mkN "databáze" "databáze" feminine) ; ---Claude
lin instance_Noun = mkNoun (mkN "instance" "instance" feminine) ; ---Claude
lin superkey_Noun = mkNoun (mkN "superklíč" "superklíče" mascInanimate) ; ---Claude
lin subhypergraph_Noun = mkNoun (mkN "podhypergraf" "podhypergrafu" mascInanimate) ; ---Claude
lin containing_Adj = mkAdj (mkA "obsahující") ; ---Claude
lin lossless_Adj = mkAdj (mkA "bezztrátový") ; ---Claude
lin redundant_Adj = mkAdj (mkA "redundantní") ; ---Claude
lin nonredundant_Adj = mkAdj (mkA "neredundantní") ; ---Claude
lin left_reduced_Adj = mkAdj (mkA "zleva redukovaný") ; ---Claude
lin multivalued_Adj = mkAdj (mkA "vícehodnotový") ; ---Claude
lin globally_Adverb = ParadigmsCze.mkAdv "globálně" ; ---Claude
lin losslessly_Adverb = ParadigmsCze.mkAdv "bezztrátově" ; ---Claude
lin pairwise_Adverb = ParadigmsCze.mkAdv "po dvou" ; ---Claude
lin split_Adj = mkAdj (mkA "rozdělený") ; ---Claude
lin running_Adj = mkAdj (mkA "průběžný") ; ---Claude
lin alpha_acyclic_Adj = mkAdj (mkA "α-acyklický") ; ---Claude
lin alpha_cyclic_Adj = mkAdj (mkA "α-cyklický") ; ---Claude
lin beta_acyclic_Adj = mkAdj (mkA "β-acyklický") ; ---Claude
lin beta_cyclic_Adj = mkAdj (mkA "β-cyklický") ; ---Claude
lin gamma_acyclic_Adj = mkAdj (mkA "γ-acyklický") ; ---Claude
lin gamma_cyclic_Adj = mkAdj (mkA "γ-cyklický") ; ---Claude
lin beta_cycle_Noun = mkNoun (mkN "β-cyklus" "β-cyklu" mascInanimate) ; ---Claude
lin gamma_cycle_Noun = mkNoun (mkN "γ-cyklus" "γ-cyklu" mascInanimate) ; ---Claude
lin M_dependent_Adj = mkAdj (mkA "M-závislý") ; ---Claude
lin F_dependent_Adj = mkAdj (mkA "F-závislý") ; ---Claude
lin M_split_Adj = mkAdj (mkA "M-rozdělený") ; ---Claude
lin FM_split_Adj = mkAdj (mkA "FM-rozdělený") ; ---Claude
lin M_split_free_Adj = mkAdj (mkA "M-nerozdělený") ; ---Claude
}
