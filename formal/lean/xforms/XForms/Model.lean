/-
  XForms recalculation, modelled.

  An instance is a store of values indexed by KEYS. A key is one (node, property)
  vertex of XForms 1.1 Appendix C: a node's value, or one of its relevant, required,
  readonly or constraint states. A COMPUTE is one vertex's expression, already
  instantiated for one node (a bind over several nodes is several computes): the key
  it writes (`tgt`), the keys it references (`refs`), and a pure function of the
  store (`f`). XPath is not modelled: what the model needs of an expression is only
  which keys it references and whether its value is a function of them.

  This file: full recalculation, fixpoints, uniqueness and order independence, and
  incremental recalculation (Appendix C.2's pertinent subgraph) with claim (C).
-/
namespace XForms

abbrev Key := Nat
abbrev Val := Int
abbrev Env := Key → Val

structure Compute where
  tgt  : Key
  refs : List Key
  f    : Env → Val
  /-- `true`: a calculate. `false`: relevant, required, readonly or constraint. -/
  isCalc : Bool := true

/-- THE DEPENDENCY RULE. A compute's reference set is sufficient when its value is a
    function of the values of the keys it references. -/
def Sufficient (c : Compute) : Prop :=
  ∀ e e' : Env, (∀ k ∈ c.refs, e k = e' k) → c.f e = c.f e'

def AllSufficient (o : List Compute) : Prop := ∀ c ∈ o, Sufficient c

/-- `noinline`: an executable store evaluates each value once, when it is written. -/
@[noinline] def upd (e : Env) (k : Key) (v : Val) : Env := fun j => if j = k then v else e j

/-- Apply a list of (key, value) writes in order. -/
def applyW (e : Env) : List (Key × Val) → Env
  | [] => e
  | p :: ps => applyW (upd e p.1 p.2) ps

def step (e : Env) (c : Compute) : Env := upd e c.tgt (c.f e)

theorem step_same (e : Env) (c : Compute) : step e c c.tgt = c.f e := by simp [step, upd]
theorem step_other (e : Env) (c : Compute) {k : Key} (h : k ≠ c.tgt) : step e c k = e k := by
  simp [step, upd, h]

/-- Full recalculation: every compute, once, in list order. -/
def full : List Compute → Env → Env
  | [], e => e
  | c :: rest, e => full rest (step e c)

/-- One writer per vertex. -/
def Distinct (o : List Compute) : Prop := (o.map Compute.tgt).Nodup

/-- A topological order of the per-node graph: no compute references its own key or
    the key of a compute after it. -/
def Topo : List Compute → Prop
  | [] => True
  | c :: rest => (∀ d ∈ c :: rest, d.tgt ∉ c.refs) ∧ Topo rest

/-- A consistent store: every compute's key holds its expression's value. -/
def Fix (o : List Compute) (e : Env) : Prop := ∀ c ∈ o, e c.tgt = c.f e

/-- A key no compute writes: an input (a user-entered or initial value). -/
def NonTarget (o : List Compute) (k : Key) : Prop := ∀ c ∈ o, c.tgt ≠ k

/-! ## Basic lemmas -/

theorem upd_same (e : Env) (k : Key) (v : Val) : upd e k v k = v := by simp [upd]
theorem upd_other (e : Env) {k j : Key} (v : Val) (h : j ≠ k) : upd e k v j = e j := by
  simp [upd, h]

theorem distinct_cons {c : Compute} {rest : List Compute} (h : Distinct (c :: rest)) :
    NonTarget rest c.tgt ∧ Distinct rest := by
  simp only [Distinct, List.map_cons, List.nodup_cons, List.mem_map] at h
  refine ⟨fun d hd heq => h.1 ⟨d, hd, heq⟩, h.2⟩

theorem full_other : ∀ (o : List Compute) (e : Env) (k : Key),
    NonTarget o k → full o e k = e k
  | [], _, _, _ => rfl
  | c :: rest, e, k, h => by
    simp only [full]
    rw [full_other rest _ k (fun d hd => h d (List.mem_cons_of_mem _ hd))]
    exact upd_other e _ (fun heq => h c (List.mem_cons_self ..) heq.symm)

theorem nonTarget_of_topo {c : Compute} {rest : List Compute} (ht : Topo (c :: rest))
    {r : Key} (hr : r ∈ c.refs) : NonTarget (c :: rest) r := by
  intro d hd heq
  exact ht.1 d hd (heq ▸ hr)

/-- Full recalculation in a topological order, one writer per vertex, gives a
    consistent store. -/
theorem full_fix : ∀ (o : List Compute) (e : Env),
    Topo o → Distinct o → AllSufficient o → Fix o (full o e)
  | [], _, _, _, _ => by intro c hc; cases hc
  | c :: rest, e, ht, hd, hs => by
    have ⟨hnt, hd'⟩ := distinct_cons hd
    intro d hdm
    simp only [full]
    cases hdm with
    | head =>
      rw [full_other rest _ _ hnt, step_same]
      apply hs c (List.mem_cons_self ..)
      intro k hk
      have hk' := nonTarget_of_topo ht hk
      rw [full_other rest _ _ (fun d hd => hk' d (List.mem_cons_of_mem _ hd)),
        step_other _ _ (fun heq => hk' c (List.mem_cons_self ..) heq.symm)]
    | tail _ hmem =>
      exact full_fix rest (step e c) ht.2 hd' (fun d hd => hs d (List.mem_cons_of_mem _ hd)) d hmem

/-- Uniqueness: in an acyclic per-node graph, a consistent store is determined by its
    inputs. Any consistent `t` that agrees with `e` on the inputs IS `full o e`. -/
theorem fix_unique : ∀ (o : List Compute) (t e : Env),
    Topo o → AllSufficient o → Fix o t → (∀ k, NonTarget o k → t k = e k) → t = full o e
  | [], t, e, _, _, _, hin => funext fun k => hin k (fun _ h => by cases h)
  | c :: rest, t, e, ht, hs, hf, hin => by
    simp only [full]
    apply fix_unique rest t (step e c) ht.2 (fun d hd => hs d (List.mem_cons_of_mem _ hd))
      (fun d hd => hf d (List.mem_cons_of_mem _ hd))
    intro k hk
    by_cases hkc : k = c.tgt
    · subst hkc
      rw [step_same, hf c (List.mem_cons_self ..)]
      apply hs c (List.mem_cons_self ..)
      intro r hr
      exact hin r (nonTarget_of_topo ht hr)
    · rw [step_other _ _ hkc]
      apply hin k
      intro d hd heq
      cases hd with
      | head => exact hkc heq.symm
      | tail _ hm => exact hk d hm heq

theorem fix_perm {o o' : List Compute} (hp : o.Perm o') {e : Env} (h : Fix o' e) : Fix o e :=
  fun c hc => h c (hp.mem_iff.mp hc)

theorem nonTarget_perm {o o' : List Compute} (hp : o.Perm o') {k : Key}
    (h : NonTarget o' k) : NonTarget o k :=
  fun c hc => h c (hp.mem_iff.mp hc)

/-- Order independence: any two topological orders of the same computes give the same
    full recalculation. -/
theorem full_perm (o o' : List Compute) (e : Env) (hp : o.Perm o')
    (ht : Topo o) (ht' : Topo o') (hd' : Distinct o') (hs' : AllSufficient o') :
    full o' e = full o e := by
  apply fix_unique o _ e ht (fun c hc => hs' c (hp.mem_iff.mp hc))
  · exact fix_perm hp (full_fix o' e ht' hd' hs')
  · intro k hk
    exact full_other o' e k (nonTarget_perm hp.symm hk)

/-! ## Incremental recalculation (Appendix C.2)

  The change list `D` starts as the written keys. A compute is in the pertinent
  subgraph when one of its references is in `D`; it is then evaluated and its own key
  joins `D`. Evaluated in list order, this is C.2's subgraph reachable from the change
  list, with no pruning on equal values (as C.2). -/

def incrGo : List Compute → List Key → Env → Env
  | [], _, e => e
  | c :: rest, D, e =>
    if ∃ r ∈ c.refs, r ∈ D then incrGo rest (c.tgt :: D) (step e c) else incrGo rest D e

def incr (o : List Compute) (L : List Key) (e : Env) : Env := incrGo o L e

theorem incrGo_eq_full (s : Env) : ∀ (o : List Compute) (D : List Key) (F : Env),
    Distinct o → AllSufficient o → Fix o s →
    (∀ k, k ∉ D → F k = s k) → (∀ c ∈ o, c.tgt ∉ D) →
    incrGo o D F = full o F
  | [], _, _, _, _, _, _, _ => rfl
  | c :: rest, D, F, hd, hs, hf, hagree, hnd => by
    have ⟨hnt, hd'⟩ := distinct_cons hd
    have hs' : AllSufficient rest := fun d hm => hs d (List.mem_cons_of_mem _ hm)
    have hf' : Fix rest s := fun d hm => hf d (List.mem_cons_of_mem _ hm)
    simp only [incrGo, full]
    split
    · apply incrGo_eq_full s rest (c.tgt :: D) (step F c) hd' hs' hf'
      · intro k hk
        have hkc : k ≠ c.tgt := fun h => hk (h ▸ List.mem_cons_self ..)
        rw [step_other _ _ hkc]
        exact hagree k (fun h => hk (List.mem_cons_of_mem _ h))
      · intro d hdm hmem
        rcases List.mem_cons.mp hmem with h | h
        · exact hnt d hdm h
        · exact hnd d (List.mem_cons_of_mem _ hdm) h
    · rename_i hno
      have hctgt : c.tgt ∉ D := hnd c (List.mem_cons_self ..)
      have hstep : step F c = F := by
        funext k
        by_cases hkc : k = c.tgt
        · subst hkc
          rw [step_same, hagree _ hctgt, hf c (List.mem_cons_self ..)]
          apply hs c (List.mem_cons_self ..)
          intro r hr
          exact hagree r (fun hrD => hno ⟨r, hr, hrD⟩)
        · rw [step_other _ _ hkc]
      rw [hstep]
      exact incrGo_eq_full s rest D F hd' hs' hf' hagree (fun d hm => hnd d (List.mem_cons_of_mem _ hm))

/-- CLAIM (C), the one-writer base case. From a consistent store `s`, write any values
    to the keys `L` (no calculated key among them) to get `s'`. If every reference set
    is sufficient and each vertex has one writer, incremental recalculation from the
    change list `L` equals full recalculation in the same order. -/
theorem incr_eq_full (o : List Compute) (L : List Key) (s s' : Env)
    (hd : Distinct o) (hs : AllSufficient o) (hf : Fix o s)
    (hw : ∀ k, k ∉ L → s' k = s k) (hL : ∀ c ∈ o, c.tgt ∉ L) :
    incr o L s' = full o s' :=
  incrGo_eq_full s o L s' hd hs hf hw hL

/-- (C), with a topological order: the incremental result is consistent again, and it
    is THE consistent store for the new inputs, so a sequence of incremental
    recalculations never drifts from full recalculation. -/
theorem incr_fix (o : List Compute) (L : List Key) (s s' : Env)
    (ht : Topo o) (hd : Distinct o) (hs : AllSufficient o) (hf : Fix o s)
    (hw : ∀ k, k ∉ L → s' k = s k) (hL : ∀ c ∈ o, c.tgt ∉ L) :
    Fix o (incr o L s') := by
  rw [incr_eq_full o L s s' hd hs hf hw hL]
  exact full_fix o s' ht hd hs

/-- Coalescing (the note's theorem 4): two batches of writes recalculated once, from the
    joint change list, give the store that recalculating after each batch gives. `s2'` is
    the store after the second batch is written onto the first batch's result; `c'` is
    the original store with both batches written (the same inputs). -/
theorem coalesce (o : List Compute) (L1 L2 : List Key) (s s1' s2' c' : Env)
    (ht : Topo o) (hd : Distinct o) (hs : AllSufficient o) (hf : Fix o s)
    (hw1 : ∀ k, k ∉ L1 → s1' k = s k)
    (hw2 : ∀ k, k ∉ L2 → s2' k = incr o L1 s1' k)
    (hwc : ∀ k, k ∉ L1 ++ L2 → c' k = s k)
    (hsame : ∀ k, NonTarget o k → c' k = s2' k)
    (hL1 : ∀ c ∈ o, c.tgt ∉ L1) (hL2 : ∀ c ∈ o, c.tgt ∉ L2) :
    incr o (L1 ++ L2) c' = incr o L2 s2' := by
  have hL : ∀ c ∈ o, c.tgt ∉ L1 ++ L2 := fun c hc h =>
    (List.mem_append.mp h).elim (hL1 c hc) (hL2 c hc)
  rw [incr_eq_full o (L1 ++ L2) s c' hd hs hf hwc hL,
    incr_eq_full o L2 (incr o L1 s1') s2' hd hs (incr_fix o L1 s s1' ht hd hs hf hw1 hL1) hw2 hL2]
  apply fix_unique o _ _ ht hs (full_fix o c' ht hd hs)
  intro k hk
  rw [full_other o c' k hk]
  exact hsame k hk

end XForms
