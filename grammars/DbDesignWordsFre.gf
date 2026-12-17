concrete DbDesignWordsFre of DbDesignWords = CategoriesFre **
open UtilitiesFre, ParadigmsFre in {
-- all words written by Claude, to be reviewed
lin attribute_Noun = mkNoun (mkN "attribut" masculine) ; ---Claude
lin database_Noun = mkNoun (mkN "base de données" "bases de données" feminine) ; ---Claude
lin instance_Noun = mkNoun (mkN "instance" feminine) ; ---Claude
lin superkey_Noun = mkNoun (mkN "super-clé" feminine) ; ---Claude
lin subhypergraph_Noun = mkNoun (mkN "sous-hypergraphe" masculine) ; ---Claude
lin containing_Adj = mkAdj (mkA "contenant") ; ---Claude
lin lossless_Adj = mkAdj (mkA "sans perte" "sans perte") ; ---Claude
lin redundant_Adj = mkAdj (mkA "redondant") ; ---Claude
lin nonredundant_Adj = mkAdj (mkA "non redondant") ; ---Claude
lin left_reduced_Adj = mkAdj (mkA "réduit à gauche" "réduite à gauche") ; ---Claude
lin multivalued_Adj = mkAdj (mkA "multivalué") ; ---Claude
lin globally_Adverb = ParadigmsFre.mkAdv "globalement" ; ---Claude
lin losslessly_Adverb = ParadigmsFre.mkAdv "sans perte" ; ---Claude
lin pairwise_Adverb = ParadigmsFre.mkAdv "deux à deux" ; ---Claude
lin split_Adj = mkAdj (mkA "scindé") ; ---Claude
lin running_Adj = mkAdj (mkA "courant") ; ---Claude
lin alpha_acyclic_Adj = mkAdj (mkA "α-acyclique") ; ---Claude
lin alpha_cyclic_Adj = mkAdj (mkA "α-cyclique") ; ---Claude
lin beta_acyclic_Adj = mkAdj (mkA "β-acyclique") ; ---Claude
lin beta_cyclic_Adj = mkAdj (mkA "β-cyclique") ; ---Claude
lin gamma_acyclic_Adj = mkAdj (mkA "γ-acyclique") ; ---Claude
lin gamma_cyclic_Adj = mkAdj (mkA "γ-cyclique") ; ---Claude
lin beta_cycle_Noun = mkNoun (mkN "β-cycle" masculine) ; ---Claude
lin gamma_cycle_Noun = mkNoun (mkN "γ-cycle" masculine) ; ---Claude
lin M_dependent_Adj = mkAdj (mkA "M-dépendant") ; ---Claude
lin F_dependent_Adj = mkAdj (mkA "F-dépendant") ; ---Claude
lin M_split_Adj = mkAdj (mkA "M-scindé") ; ---Claude
lin FM_split_Adj = mkAdj (mkA "FM-scindé") ; ---Claude
lin M_split_free_Adj = mkAdj (mkA "sans M-scission" "sans M-scission") ; ---Claude
}
