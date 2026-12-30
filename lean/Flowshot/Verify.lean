import Flowshot

-- Axiom audit: none of the core exploration, fingerprinting, or coverage theorems may depend on `sorryAx`.
#print axioms Flowshot.Tree.collapseRuns_noAdjDup
#print axioms Flowshot.Tree.collapseRuns_idempotent
#print axioms Flowshot.Tree.collapseRuns_length_le
#print axioms Flowshot.Tree.collapseRuns_mem_iff
#print axioms Flowshot.Tree.dedupSorted_mem_iff
#print axioms Flowshot.Tree.structureOf_deterministic
#print axioms Flowshot.Tree.skeletonOf_state_distinguishes_flag
#print axioms Flowshot.Tree.radiogroup_selection_distinguished
#print axioms Flowshot.Tree.tablist_middle_options_distinguished
#print axioms Flowshot.Tree.radiogroup_middle_options_distinguished
#print axioms Flowshot.Graph.canonicalizeActions_mem_iff
#print axioms Flowshot.Graph.canonicalizeActions_safe
#print axioms Flowshot.Graph.bfs_replay_sound
#print axioms Flowshot.Graph.bfs_complete_states
#print axioms Flowshot.Graph.bfs_complete_transitions
#print axioms Flowshot.Graph.bfs_deterministic
#print axioms Flowshot.Coverage.covered_mem_iff
#print axioms Flowshot.Coverage.uncovered_mem_iff
#print axioms Flowshot.Coverage.coverage_disjoint
#print axioms Flowshot.Coverage.coverage_exact_count
#print axioms Flowshot.Coverage.zero_missed_iff
#print axioms Flowshot.Coverage.checklist_covers_all_states
#print axioms Flowshot.Coverage.stateMatchesTarget_of_base_eq
