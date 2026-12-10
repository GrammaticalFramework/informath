abstract DbDesignWords = Categories ** {
-- words of the informalization of a thesis chapter on relational database
-- design theory (the relational model, dependencies, hypergraphs)
fun attribute_Noun : Noun ;           -- an attribute of a relation scheme
fun database_Noun : Noun ;
fun instance_Noun : Noun ;            -- a containing (weak, representative) instance
fun superkey_Noun : Noun ;
fun subhypergraph_Noun : Noun ;
fun containing_Adj : Adj ;            -- a containing instance
fun lossless_Adj : Adj ;
fun redundant_Adj : Adj ;
fun nonredundant_Adj : Adj ;
fun left_reduced_Adj : Adj ;
fun multivalued_Adj : Adj ;           -- a multivalued dependency
fun globally_Adverb : Adverb ;        -- globally consistent
fun losslessly_Adverb : Adverb ;      -- decomposes losslessly
fun pairwise_Adverb : Adverb ;        -- pairwise consistent
fun split_Adj : Adj ; -- Y is split by X with respect to F
fun running_Adj : Adj ; -- a running intersection ordering
fun alpha_acyclic_Adj : Adj ; 
fun alpha_cyclic_Adj : Adj ; 
fun beta_acyclic_Adj : Adj ; 
fun beta_cyclic_Adj : Adj ; 
fun gamma_acyclic_Adj : Adj ; 
fun gamma_cyclic_Adj : Adj ; 
fun beta_cycle_Noun : Noun ; -- a weak beta-cycle
fun gamma_cycle_Noun : Noun ; 
fun M_dependent_Adj : Adj ;
fun F_dependent_Adj : Adj ;
fun M_split_Adj : Adj ;
fun FM_split_Adj : Adj ;
fun M_split_free_Adj : Adj ;
}
