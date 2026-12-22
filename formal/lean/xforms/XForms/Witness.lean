/-
  Checked witnesses: where a premise of (B) or (C) fails, the claim fails.
-/
import XForms.Model
import XForms.Stream

namespace XForms

def e0 : Env := fun _ => 0

/-! ## 1. The stale ancestor: the literal XForms 1.1 reference rule

  Instance `<r><p><c>ab</c></p><n/><m/></r>`; keys p = 0, c = 1, n = 2, m = 3. A value is
  abstracted to the length of its text, so `string-length(/r/p)` is the value of c (p's
  only text is c's). Under the literal rule (a reference is a node SELECTED by the
  expression), `n` references p only. -/

def nLiteral : Compute := { tgt := 2, refs := [0], f := fun e => e 1 }
/-- The stated dependency rule: an expression that atomizes an element also references
    the element's descendants. -/
def nClosed : Compute := { tgt := 2, refs := [0, 1], f := fun e => e 1 }
def mCalc : Compute := { tgt := 3, refs := [1], f := fun e => e 1 }

/-- Before the write: c = "ab", so n = m = 2. -/
def sBefore : Env := upd (upd (upd e0 1 2) 2 2) 3 2
/-- setvalue c := "abcde". -/
def sAfter : Env := upd sBefore 1 5

theorem literal_insufficient : ¬ Sufficient nLiteral := by
  intro h
  have := h e0 (upd e0 1 1) (fun k hk => by
    simp only [nLiteral, List.mem_singleton] at hk; subst hk; rfl)
  simp [nLiteral, e0, upd] at this

theorem closed_sufficient : Sufficient nClosed := by
  intro e e' h
  exact h 1 (by simp [nClosed])

theorem before_consistent_literal : Fix [nLiteral, mCalc] sBefore := by
  intro c hc
  simp only [List.mem_cons, List.mem_nil_iff, or_false] at hc
  rcases hc with rfl | rfl <;> rfl

/-- The note's measurement, reproduced: incremental leaves n stale at 2 (m is 5)... -/
theorem literal_incremental_stale :
    incr [nLiteral, mCalc] [1] sAfter 2 = 2 ∧ incr [nLiteral, mCalc] [1] sAfter 3 = 5 := by
  decide

/-- ...where full recalculation gives 5. -/
theorem literal_full_fresh : full [nLiteral, mCalc] sAfter 2 = 5 := by decide

/-- Under the stated rule, the same write: incremental equals full (by `incr_eq_full`),
    and n is 5. -/
theorem closed_incremental_fresh :
    incr [nClosed, mCalc] [1] sAfter = full [nClosed, mCalc] sAfter ∧
    incr [nClosed, mCalc] [1] sAfter 2 = 5 := by
  refine ⟨incr_eq_full _ [1] sBefore sAfter (by simp [Distinct, nClosed, mCalc]) ?_ ?_ ?_ ?_, by decide⟩
  · intro c hc
    simp only [List.mem_cons, List.mem_nil_iff, or_false] at hc
    rcases hc with rfl | rfl
    · exact closed_sufficient
    · intro e e' h; exact h 1 (by simp [mCalc])
  · intro c hc
    simp only [List.mem_cons, List.mem_nil_iff, or_false] at hc
    rcases hc with rfl | rfl <;> rfl
  · intro k hk; simp only [List.mem_singleton] at hk; simp [sAfter, upd, hk]
  · intro c hc
    simp only [List.mem_cons, List.mem_nil_iff, or_false] at hc
    rcases hc with rfl | rfl <;> decide

/-! ## 2. Rule 2 as first stated does not give (B)

  Chunk 1 shows a total (key 1) and a control whose relevance reads the total (key 2):
  relevant when the total exceeds 10. The total calculates the sum of an amount that
  arrives in chunk 2 (key 3). The relevance reads only chunk 1's total, so the direct
  rule holds; but its backward cone reaches the amount. -/

def total : Compute := { tgt := 1, refs := [3], f := fun e => e 3 }
def relevance : Compute :=
  { tgt := 2, refs := [1], f := fun e => if e 1 > 10 then 1 else 0, isCalc := false }
def chunk1 : Chunk := { intro := [(1, 0), (2, 1)], computes := [total, relevance] }
def chunk2 : Chunk := { intro := [(3, 20)], computes := [] }

def tBefore : Env := full [total, relevance] (applyW e0 chunk1.intro)
def tAfter : Env := full [total, relevance] (applyW tBefore chunk2.intro)

theorem direct_rule_holds : Rule2Direct chunk1.computes (keysOf chunk1) := by
  intro c hc hcalc
  simp only [chunk1, List.mem_cons, List.mem_nil_iff, or_false] at hc
  rcases hc with rfl | rfl
  · simp [total] at hcalc
  · intro r hr; simp [relevance] at hr; subst hr; decide

theorem closed_rule_fails : ¬ Rule2 chunk1.computes (keysOf chunk1) := by
  intro ⟨K, hKA, hcl, hmip⟩
  have h2 : K 2 := hmip relevance (by simp [chunk1]) rfl
  have h1 : K 1 := hcl relevance (by simp [chunk1]) h2 1 (by simp [relevance])
  have h3 : K 3 := hcl total (by simp [chunk1]) h1 3 (by simp [total])
  have := hKA 3 h3
  simp [keysOf, chunk1] at this

/-- The shown control's relevance changes when chunk 2 arrives: (B) fails. -/
theorem relevance_retracted : tBefore 2 = 0 ∧ tAfter 2 = 1 := by decide

/-! ## 3. A bind whose nodes read a sibling: per-node acyclic

  `<r><x>1</x><x/><x/></r>`, one bind over `x[position() > 1]` calculating
  `../x[1] + 1`. Per node (Appendix C.1) it is two computes, x2 and x3 (keys 2, 3), each
  referencing x1 (key 1). -/

def x2 : Compute := { tgt := 2, refs := [1], f := fun e => e 1 + 1 }
def x3 : Compute := { tgt := 3, refs := [1], f := fun e => e 1 + 1 }
def siblingInit : Env := upd e0 1 1

theorem sibling_topo : Topo [x2, x3] := by
  simp [Topo, x2, x3]

theorem sibling_values :
    full [x2, x3] siblingInit 1 = 1 ∧ full [x2, x3] siblingInit 2 = 2 ∧
    full [x2, x3] siblingInit 3 = 2 := by decide

/-- A bind-level graph (one vertex per bind, paths without predicates) gives the bind
    an edge to itself: its read `../x` covers its own nodes 2 and 3. -/
def bindTargets : List Key := [2, 3]
def bindReadsWithoutPredicates : List Key := [1, 2, 3]
theorem bind_level_self_loop : ∃ k ∈ bindTargets, k ∈ bindReadsWithoutPredicates := by
  decide

end XForms
