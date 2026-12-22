/-
  A form streamed in chunks. Each chunk carries its controls' model update: the keys it
  introduces, with their initial values (the instance fragment), and its computes (the
  binds, instantiated per node). Claims (A) and (B).
-/
import XForms.Model

namespace XForms

structure Chunk where
  intro    : List (Key × Val)
  computes : List Compute

def keysOf (ch : Chunk) : List Key := ch.intro.map Prod.fst

/-- Rule 1 (local targets): a chunk's computes write only keys the chunk introduces. -/
def Rule1 (ch : Chunk) : Prop := ∀ c ∈ ch.computes, c.tgt ∈ keysOf ch

/-- A chunk introduces only keys that have not arrived. -/
def Fresh (A : List Key) (ch : Chunk) : Prop := ∀ k ∈ keysOf ch, k ∉ A

/-- Rule 2, CLOSED THROUGH CALCULATES: some set `K` of arrived keys contains the key of
    every relevant, required, readonly and constraint compute so far, and is closed
    backwards (a compute writing into `K` references only keys in `K`). Equivalently:
    the backward cone of every shown MIP, through references and calculates, has
    arrived. A calculate whose key is outside every such cone may read forward. -/
def Rule2 (C : List Compute) (A : List Key) : Prop :=
  ∃ K : Key → Prop, (∀ k, K k → k ∈ A) ∧
    (∀ c ∈ C, K c.tgt → ∀ r ∈ c.refs, K r) ∧
    (∀ c ∈ C, c.isCalc = false → K c.tgt)

/-- Rule 2 AS FIRST STATED: each MIP compute's DIRECT references have arrived. -/
def Rule2Direct (C : List Compute) (A : List Key) : Prop :=
  ∀ c ∈ C, c.isCalc = false → ∀ r ∈ c.refs, r ∈ A

/-! ## Lemmas on writes -/

theorem applyW_other : ∀ (ws : List (Key × Val)) (e : Env) (k : Key),
    k ∉ ws.map Prod.fst → applyW e ws k = e k
  | [], _, _, _ => rfl
  | p :: ps, e, k, h => by
    simp only [List.map_cons, List.mem_cons, not_or] at h
    simp only [applyW]
    rw [applyW_other ps _ k h.2, upd_other _ _ h.1]

theorem upd_local {e e' : Env} {k : Key} (h : e k = e' k) (j : Key) (v : Val) :
    upd e j v k = upd e' j v k := by
  simp only [upd]; split <;> simp [h]

theorem applyW_local : ∀ (ws : List (Key × Val)) {e e' : Env} {k : Key},
    e k = e' k → applyW e ws k = applyW e' ws k
  | [], _, _, _, h => h
  | p :: ps, _, _, _, h => applyW_local ps (upd_local h p.1 p.2)

theorem applyW_append : ∀ (ws ws' : List (Key × Val)) (e : Env),
    applyW e (ws ++ ws') = applyW (applyW e ws) ws'
  | [], _, _ => rfl
  | p :: ps, ws', e => applyW_append ps ws' (upd e p.1 p.2)

theorem upd_comm (e : Env) {k j : Key} (v w : Val) (h : k ≠ j) :
    upd (upd e k v) j w = upd (upd e j w) k v := by
  funext x
  simp only [upd]
  by_cases hj : x = j <;> by_cases hk : x = k
  · exact absurd (hk.symm.trans hj) h
  · simp [hj, Ne.symm h]
  · simp [hk, h]
  · simp [hj, hk]

theorem applyW_upd_comm : ∀ (ws : List (Key × Val)) (e : Env) (k : Key) (v : Val),
    k ∉ ws.map Prod.fst → applyW (upd e k v) ws = upd (applyW e ws) k v
  | [], _, _, _, _ => rfl
  | p :: ps, e, k, v, h => by
    simp only [List.map_cons, List.mem_cons, not_or] at h
    simp only [applyW]
    rw [upd_comm e v p.2 h.1]
    exact applyW_upd_comm ps _ k v h.2

/-! ## Agreement on a backward-closed set -/

/-- Two stores consistent with the same acyclic computes, agreeing on the inputs of a
    backward-closed set `K`, agree on all of `K`. -/
theorem agree_closed (K : Key → Prop) : ∀ (o : List Compute) (t1 t2 : Env),
    Topo o → AllSufficient o → Fix o t1 → Fix o t2 →
    (∀ c ∈ o, K c.tgt → ∀ r ∈ c.refs, K r) →
    (∀ k, K k → NonTarget o k → t1 k = t2 k) →
    ∀ k, K k → t1 k = t2 k
  | [], _, _, _, _, _, _, _, hin => fun k hk => hin k hk (fun _ h => by cases h)
  | c :: rest, t1, t2, ht, hs, hf1, hf2, hcl, hin => by
    apply agree_closed K rest t1 t2 ht.2 (fun d hd => hs d (List.mem_cons_of_mem _ hd))
      (fun d hd => hf1 d (List.mem_cons_of_mem _ hd)) (fun d hd => hf2 d (List.mem_cons_of_mem _ hd))
      (fun d hd => hcl d (List.mem_cons_of_mem _ hd))
    intro k hk hnt
    by_cases hkc : k = c.tgt
    · subst hkc
      rw [hf1 c (List.mem_cons_self ..), hf2 c (List.mem_cons_self ..)]
      apply hs c (List.mem_cons_self ..)
      intro r hr
      exact hin r (hcl c (List.mem_cons_self ..) hk r hr) (nonTarget_of_topo ht hr)
    · apply hin k hk
      intro d hd heq
      rcases List.mem_cons.mp hd with h | h
      · exact hkc (h ▸ heq.symm)
      · exact hnt d h heq

/-! ## Claim (B) -/

/-- CLAIM (B). Computes `C` have arrived (keys `A`), with a consistent store `t`; chunk
    `ch` arrives and `t'` is consistent with `C ++ ch.computes`, its inputs those of `t`
    plus the chunk's initial values. Under rule 1, freshness and rule 2 (closed), with
    an acyclic per-node graph for `C`: no input that had arrived (a user-entered or
    initial value) changes, and no relevant, required, readonly or constraint state of
    an arrived compute changes. Calculated values may. -/
theorem no_retraction (C : List Compute) (A : List Key) (ch : Chunk) (t t' : Env)
    (oC : List Compute) (hp : oC.Perm C) (ht : Topo oC)
    (hs : AllSufficient C) (hfix : Fix C t) (hfix' : Fix (C ++ ch.computes) t')
    (hin' : ∀ k, NonTarget (C ++ ch.computes) k → t' k = applyW t ch.intro k)
    (h1 : Rule1 ch) (hfr : Fresh A ch) (h2 : Rule2 C A) :
    (∀ k ∈ A, NonTarget (C ++ ch.computes) k → t' k = t k) ∧
    (∀ c ∈ C, c.isCalc = false → t' c.tgt = t c.tgt) := by
  have inp : ∀ k ∈ A, NonTarget (C ++ ch.computes) k → t' k = t k := fun k hkA hnt => by
    rw [hin' k hnt, applyW_other _ _ _ (fun hm => hfr k hm hkA)]
  refine ⟨inp, ?_⟩
  obtain ⟨K, hKA, hcl, hmip⟩ := h2
  intro c hc hcalc
  apply agree_closed K oC t' t ht (fun d hd => hs d (hp.mem_iff.mp hd))
    (fun d hd => hfix' d (List.mem_append_left _ (hp.mem_iff.mp hd)))
    (fun d hd => hfix d (hp.mem_iff.mp hd))
    (fun d hd => hcl d (hp.mem_iff.mp hd)) _ c.tgt (hmip c hc hcalc)
  intro k hk hnt
  apply inp k (hKA k hk)
  intro d hd heq
  rcases List.mem_append.mp hd with h | h
  · exact hnt d (hp.mem_iff.mpr h) heq
  · exact hfr k (heq ▸ h1 d h) (hKA k hk)

/-- (B), operationally: the arrival recalculates fully, in any topological order of all
    computes so far (as XForms recomputes everything after an insert). -/
theorem no_retraction_full (C : List Compute) (A : List Key) (ch : Chunk) (t : Env)
    (oC o' : List Compute) (hp : oC.Perm C) (ht : Topo oC)
    (hp' : o'.Perm (C ++ ch.computes)) (ht' : Topo o') (hd' : Distinct o')
    (hs : AllSufficient (C ++ ch.computes)) (hfix : Fix C t)
    (h1 : Rule1 ch) (hfr : Fresh A ch) (h2 : Rule2 C A) :
    let t' := full o' (applyW t ch.intro)
    (∀ k ∈ A, NonTarget (C ++ ch.computes) k → t' k = t k) ∧
    (∀ c ∈ C, c.isCalc = false → t' c.tgt = t c.tgt) :=
  no_retraction C A ch t _ oC hp ht (fun c hc => hs c (List.mem_append_left _ hc)) hfix
    (fix_perm hp'.symm (full_fix o' _ ht' hd' (fun c hc => hs c (hp'.mem_iff.mp hc))))
    (fun k hnt => full_other o' _ k (nonTarget_perm hp' hnt)) h1 hfr h2

/-! ## Claim (A) -/

inductive Event where
  | arrive (ch : Chunk)
  | write (k : Key) (v : Val)

structure St where
  C : List Compute
  e : Env

/-- One event. An arrival adds the chunk's keys and computes and recalculates fully; a
    write recalculates (fully here; by `incr_eq_full` the incremental algorithm gives the
    same store). `ord` orders the computes. -/
def stepEv (ord : List Compute → List Compute) (s : St) : Event → St
  | .arrive ch => ⟨s.C ++ ch.computes, full (ord (s.C ++ ch.computes)) (applyW s.e ch.intro)⟩
  | .write k v => ⟨s.C, full (ord s.C) (upd s.e k v)⟩

def run (ord : List Compute → List Compute) : St → List Event → St
  | s, [] => s
  | s, ev :: evs => run ord (stepEv ord s ev) evs

def computesOf : List Event → List Compute
  | [] => []
  | .arrive ch :: evs => ch.computes ++ computesOf evs
  | .write .. :: evs => computesOf evs

def introsOf : List Event → List (Key × Val)
  | [] => []
  | .arrive ch :: evs => ch.intro ++ introsOf evs
  | .write .. :: evs => introsOf evs

def writesOf : List Event → List Event
  | [] => []
  | .arrive _ :: evs => writesOf evs
  | .write k v :: evs => .write k v :: writesOf evs

/-- The same form built at once: one chunk holding every chunk, then the same writes. -/
def whole (evs : List Event) : List Event :=
  .arrive ⟨introsOf evs, computesOf evs⟩ :: writesOf evs

/-- The inputs alone: what the writes and the initial values put in the store. -/
def inputs : List Event → Env → Env
  | [], e => e
  | .arrive ch :: evs, e => inputs evs (applyW e ch.intro)
  | .write k v :: evs, e => inputs evs (upd e k v)

/-- A valid stream: chunks introduce fresh keys; a user writes only a key that has
    arrived. -/
def Valid : List Key → List Event → Prop
  | _, [] => True
  | A, .arrive ch :: evs => Fresh A ch ∧ Valid (A ++ keysOf ch) evs
  | A, .write k _ :: evs => k ∈ A ∧ Valid A evs

theorem computesOf_writesOf : ∀ evs, computesOf (writesOf evs) = []
  | [] => rfl
  | .arrive _ :: evs => computesOf_writesOf evs
  | .write .. :: evs => computesOf_writesOf evs

theorem run_C (ord : List Compute → List Compute) : ∀ (s : St) (evs : List Event),
    (run ord s evs).C = s.C ++ computesOf evs
  | s, [] => by simp [run, computesOf]
  | s, .arrive ch :: evs => by
    simp only [run, stepEv, computesOf]; rw [run_C]; simp
  | s, .write .. :: evs => by
    simp only [run, stepEv, computesOf]; rw [run_C]

theorem inputs_local : ∀ (evs : List Event) {e e' : Env} {k : Key},
    e k = e' k → inputs evs e k = inputs evs e' k
  | [], _, _, _, h => h
  | .arrive ch :: evs, _, _, _, h => inputs_local evs (applyW_local ch.intro h)
  | .write j v :: evs, _, _, _, h => inputs_local evs (upd_local h j v)

theorem run_input (ord : List Compute → List Compute) (hperm : ∀ C, (ord C).Perm C) :
    ∀ (s : St) (evs : List Event) (k : Key),
    NonTarget (s.C ++ computesOf evs) k → (run ord s evs).e k = inputs evs s.e k
  | s, [], k, _ => rfl
  | s, .arrive ch :: evs, k, h => by
    simp only [run, inputs]
    rw [run_input ord hperm _ evs k (by simpa [stepEv, computesOf, List.append_assoc] using h)]
    apply inputs_local
    simp only [stepEv]
    apply full_other
    apply nonTarget_perm (hperm _)
    intro d hd
    apply h d
    simp only [computesOf, ← List.append_assoc]
    exact List.mem_append_left _ hd
  | s, .write j v :: evs, k, h => by
    simp only [run, inputs]
    rw [run_input ord hperm _ evs k (by simpa [stepEv, computesOf] using h)]
    apply inputs_local
    simp only [stepEv]
    apply full_other
    apply nonTarget_perm (hperm _)
    intro d hd
    exact h d (List.mem_append_left _ hd)

theorem valid_fresh : ∀ (A : List Key) (evs : List Event), Valid A evs →
    ∀ k ∈ A, k ∉ (introsOf evs).map Prod.fst
  | _, [], _, _, _ => by simp [introsOf]
  | A, .arrive ch :: evs, ⟨hfr, hv⟩, k, hk => by
    simp only [introsOf, List.map_append, List.mem_append, not_or]
    exact ⟨fun hm => hfr k hm hk, valid_fresh _ evs hv k (List.mem_append_left _ hk)⟩
  | A, .write .. :: evs, ⟨_, hv⟩, k, hk => by
    simp only [introsOf]; exact valid_fresh A evs hv k hk

theorem inputs_whole : ∀ (A : List Key) (evs : List Event) (e : Env), Valid A evs →
    inputs evs e = inputs (writesOf evs) (applyW e (introsOf evs))
  | _, [], _, _ => rfl
  | A, .arrive ch :: evs, e, ⟨_, hv⟩ => by
    simp only [inputs, writesOf, introsOf]
    rw [applyW_append]
    exact inputs_whole _ evs _ hv
  | A, .write k v :: evs, e, ⟨hk, hv⟩ => by
    simp only [inputs, writesOf, introsOf]
    rw [inputs_whole A evs _ hv, applyW_upd_comm _ _ _ _ (valid_fresh A evs hv k hk)]

theorem run_fix (ord : List Compute → List Compute) (hperm : ∀ C, (ord C).Perm C)
    (Cf : List Compute) (hs : AllSufficient Cf)
    (hgood : ∀ C, C <+: Cf → Topo (ord C) ∧ Distinct (ord C)) :
    ∀ (s : St) (evs : List Event), s.C ++ computesOf evs <+: Cf → Fix s.C s.e →
    Fix (run ord s evs).C (run ord s evs).e
  | s, [], _, hf => hf
  | s, ev :: evs, hpre, _ => by
    have key : ∀ C x, C <+: Cf → Fix C (full (ord C) x) := fun C x hC => by
      have ⟨ht, hd⟩ := hgood C hC
      have hsC : AllSufficient C := fun c hc => by
        obtain ⟨t, rfl⟩ := hC; exact hs c (List.mem_append_left _ hc)
      exact fix_perm (hperm C).symm
        (full_fix _ x ht hd (fun c hc => hsC c ((hperm C).mem_iff.mp hc)))
    cases ev with
    | arrive ch =>
      simp only [run]
      apply run_fix ord hperm Cf hs hgood
      · simpa [stepEv, computesOf, List.append_assoc] using hpre
      · simp only [stepEv]
        apply key
        exact List.IsPrefix.trans (List.prefix_append _ _)
          (by simpa [computesOf, List.append_assoc] using hpre)
    | write k v =>
      simp only [run]
      apply run_fix ord hperm Cf hs hgood
      · simpa [stepEv, computesOf] using hpre
      · simp only [stepEv]
        apply key
        exact List.IsPrefix.trans (List.prefix_append _ _) hpre

/-- CLAIM (A). A valid stream ends in the same store as the whole form built at once
    with the same writes, whatever the chunking, provided every prefix's computes are
    put in a topological order with one writer per vertex (`hgood`). Rule 2 is not
    needed for (A). -/
theorem streamed_eq_whole (ord : List Compute → List Compute) (hperm : ∀ C, (ord C).Perm C)
    (e0 : Env) (evs : List Event) (hv : Valid [] evs)
    (hs : AllSufficient (computesOf evs))
    (hgood : ∀ C, C <+: computesOf evs → Topo (ord C) ∧ Distinct (ord C)) :
    (run ord ⟨[], e0⟩ evs).e = (run ord ⟨[], e0⟩ (whole evs)).e := by
  have hCw : computesOf (whole evs) = computesOf evs := by
    simp [whole, computesOf, computesOf_writesOf]
  have hfix0 : Fix ([] : List Compute) e0 := fun _ h => by cases h
  have f1 := run_fix ord hperm _ hs hgood ⟨[], e0⟩ evs (by simp) hfix0
  have f2 := run_fix ord hperm _ hs hgood ⟨[], e0⟩ (whole evs) (by simp [hCw]) hfix0
  rw [run_C] at f1 f2
  simp only [List.nil_append] at f1 f2
  rw [hCw] at f2
  have ⟨ht, _⟩ := hgood _ (List.prefix_refl _)
  have hp := hperm (computesOf evs)
  have hso : AllSufficient (ord (computesOf evs)) := fun c hc => hs c (hp.mem_iff.mp hc)
  have e1 := fix_unique _ (run ord ⟨[], e0⟩ evs).e (run ord ⟨[], e0⟩ (whole evs)).e ht hso
    (fix_perm hp f1) (by
      intro k hk
      have hk' := nonTarget_perm hp.symm hk
      rw [run_input ord hperm _ evs k (by simpa using hk'),
        run_input ord hperm _ (whole evs) k (by simpa [hCw] using hk')]
      simp only [whole, inputs]
      rw [inputs_whole [] evs e0 hv])
  have e2 := fix_unique _ (run ord ⟨[], e0⟩ (whole evs)).e (run ord ⟨[], e0⟩ (whole evs)).e ht hso
    (fix_perm hp f2) (fun _ _ => rfl)
  rw [e1, ← e2]

end XForms
