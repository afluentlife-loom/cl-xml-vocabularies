import XForms
-- `lake env lean Axioms.lean`: the axioms each claim rests on (expected: propext,
-- Quot.sound, Classical.choice at most; never sorryAx).
#print axioms XForms.incr_eq_full
#print axioms XForms.incr_fix
#print axioms XForms.fix_unique
#print axioms XForms.full_perm
#print axioms XForms.no_retraction
#print axioms XForms.no_retraction_full
#print axioms XForms.streamed_eq_whole
#print axioms XForms.literal_incremental_stale
#print axioms XForms.closed_incremental_fresh
#print axioms XForms.closed_rule_fails
#print axioms XForms.relevance_retracted
#print axioms XForms.sibling_values
#print axioms XForms.coalesce
