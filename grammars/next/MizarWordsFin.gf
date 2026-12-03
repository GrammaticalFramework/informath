concrete MizarWordsFin of MizarWords = CategoriesFin **

-- written by Claude, to be reviewed: the Finnish of MizarWordsEng

open UtilitiesFin, SyntaxFin, ParadigmsFin in {

oper
  inessive_Prep : SyntaxFin.Prep = casePrep inessive ;
  partitive_Prep : SyntaxFin.Prep = casePrep partitive ;
  rakenne_N : N = mkN "rakenne" ;

lin
  subseteq_comparable_AdjC = mkAdjC (mkA (mkN "$\\subseteq$-vertailtava")) ;
  -- "X misses Y" is that they are disjoint, "X meets Y" that they intersect
  miss_Verb2 = mkVerb2 (mkV "välttää") partitive_Prep ;
  meet_Verb2 = mkVerb2 (mkV "leikata") partitive_Prep ;
  strongly_connected_Adj = mkAdj (mkA "vahvasti yhtenäinen") ;
  reflexive_in_Adj2 = mkAdj2 (mkA "refleksiivinen") inessive_Prep ;
  irreflexive_in_Adj2 = mkAdj2 (mkA "irrefleksiivinen") inessive_Prep ;
  symmetric_in_Adj2 = mkAdj2 (mkA "symmetrinen") inessive_Prep ;
  antisymmetric_in_Adj2 = mkAdj2 (mkA "antisymmetrinen") inessive_Prep ;
  asymmetric_in_Adj2 = mkAdj2 (mkA "asymmetrinen") inessive_Prep ;
  connected_in_Adj2 = mkAdj2 (mkA "yhtenäinen") inessive_Prep ;
  strongly_connected_in_Adj2 = mkAdj2 (mkA "vahvasti yhtenäinen") inessive_Prep ;
  transitive_in_Adj2 = mkAdj2 (mkA "transitiivinen") inessive_Prep ;
  binary_relation_Noun = mkCN (mkA "kaksipaikkainen") (mkN "relaatio") ;
  -- the field of a relation, not the algebraic field ("kunta")
  field_Fun = mkFun (mkN "kenttä") possess_Prep ;
  family_of_subsets_Dep = {cn = mkCN (mkN "osajoukko" (mkN "perhe")) ; prep = possess_Prep} ;
  topological_structure_Noun = mkCN (mkA "topologinen") rakenne_N ;
  topology_Fun = mkFun (mkN "topologia") possess_Prep ;
  carrier_Fun = mkFun (mkN "kantaja" (mkN "joukko")) possess_Prep ;
  one_sorted_Noun = mkCN (mkA "yksilajinen") rakenne_N ;
  isomorphic_AdjC = mkAdjC (mkA "isomorfinen") ;
  isomorphism_DepC = {cn = mkCN (mkN "isomorfismi") ; prep = postPrep genitive "välillä"} ;
  function_like_Adj = mkAdj (mkA "funktionaalinen") ;
  finer_than_Adj2 = mkAdj2 (mkA "hienompi") partitive_Prep ;  -- "Y:tä ..."
  coarser_than_Adj2 = mkAdj2 (mkA "karkeampi") partitive_Prep ;  -- "Y:tä ..."
  well_order_Verb2 = mkVerb2 (mkV "hyvin" (mkV "järjestää")) partitive_Prep ;
  well_ordering_Adj = mkAdj (mkA "hyvinjärjestävä") ;
  compatible_Adj2 = mkAdj2 (mkA "yhteensopiva") (postPrep genitive "kanssa") ;

}
