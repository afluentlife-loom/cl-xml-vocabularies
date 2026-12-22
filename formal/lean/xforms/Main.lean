/-
  The differential's model side: a seeded generator of small streamed forms and the
  model's answers for them.

    xfdiff SEED N OUTDIR

  writes OUTDIR/cases.sexp (the forms, for the engine's driver), and the model's state
  after every event under the two reference rules:
    OUTDIR/model-closed.txt   the stated rule (atomizing an element references its
                              descendants): incremental = full, by `incr_eq_full`
    OUTDIR/model-literal.txt  the literal XForms 1.1 rule (a reference is a node the
                              expression selects), plus the engine's own-node dirt
  and OUTDIR/model-checks.txt: at each arrival, whether rule 2 (closed, and direct)
  holds and whether claim (B) held in the closed model.

  Node i of a case is the element x<i> under the root. Its keys: value 10i, the text
  child of a group node 10i+1, relevant/readonly/required/constraint 10i+2..10i+5,
  "has arrived" 10i+9. An absent node reads as 0, as sum() of nothing does.
-/
import XForms
open XForms

/-! ## A seeded generator -/

structure Rng where s : UInt64

def Rng.next (r : Rng) : Rng × Nat :=
  let s := r.s * 6364136223846793005 + 1442695040888963407
  (⟨s⟩, (s >>> 33).toNat)

abbrev G := StateM Rng
def below (n : Nat) : G Nat := do
  let (r, x) := (← get).next; set r; pure (if n == 0 then 0 else x % n)
def chance (pct : Nat) : G Bool := return (← below 100) < pct

inductive CalcE | const (c : Nat) | plus1 (j : Nat) | sum (j k : Nat) | strlen (j : Nat)
inductive Kind | input (v : Nat) | group (v : Nat) | calc (e : CalcE)

instance : Inhabited Kind := ⟨.input 0⟩
structure Mip where
  node : Nat
  aspect : Nat   -- 0 relevant, 1 readonly, 2 required, 3 constraint
  ref : Nat
  k : Nat
inductive Ev | arrive (i : Nat) | write (node v : Nat)

structure Case where
  id : Nat
  kinds : Array Kind          -- node i is kinds[i-1]
  mips : List Mip
  chunks : List (List Nat)
  events : List Ev

def Case.kind (c : Case) (i : Nat) : Kind := c.kinds.getD (i - 1) (.input 0)
def Case.isGroup (c : Case) (i : Nat) : Bool := match c.kind i with | .group _ => true | _ => false
def Case.isCalc (c : Case) (i : Nat) : Bool := match c.kind i with | Kind.calc _ => true | _ => false

def pickFrom (xs : List Nat) : G Nat := do
  let i ← below xs.length; pure (xs.getD i 0)

def genCase (id : Nat) : G Case := do
  let n := 2 + (← below 7)                       -- 2..8 nodes
  -- a random rank: a calculate reads only nodes of lower rank (acyclic), wherever
  -- they sit in the document, so calculates may read forward
  let mut rank : Array Nat := (List.range n).toArray
  for i in [0:n] do
    let j := i + (← below (n - i))
    rank := rank.swapIfInBounds i j
  let mut kinds : Array Kind := #[]
  for i in [0:n] do
    let lower := (List.range n).filter (fun j => rank[j]! < rank[i]!) |>.map (· + 1)
    let r ← below 100
    if r < 35 || (lower.isEmpty && r < 70) then
      kinds := kinds.push (.input (← below 31))
    else if r < 50 then
      kinds := kinds.push (.group (← below 31))
    else if lower.isEmpty then
      kinds := kinds.push (Kind.calc (.const (← below 10)))
    else
      let m ← below 4
      let j ← pickFrom lower
      let e ← match m with
        | 0 => pure (CalcE.const (← below 10))
        | 1 => pure (CalcE.plus1 j)
        | 2 => pure (CalcE.sum j (← pickFrom lower))
        | _ => pure (CalcE.strlen j)
      kinds := kinds.push (Kind.calc e)
  let mut mips : List Mip := []
  for i in [1:n+1] do
    if ← chance 40 then
      mips := mips ++ [{ node := i, aspect := ← below 4, ref := 1 + (← below n), k := ← below 21 }]
  -- contiguous chunks in document order
  let mut chunks : List (List Nat) := []
  let mut cur : List Nat := []
  for i in [1:n+1] do
    cur := cur ++ [i]
    if i == n || (← chance 45) then
      chunks := chunks ++ [cur]; cur := []
  let writable (arrived : List Nat) : List Nat :=
    arrived.filter (fun i => match kinds[i-1]! with | Kind.calc _ => false | _ => true)
  let mut events : List Ev := []
  let mut arrived : List Nat := []
  for ci in [0:chunks.length] do
    events := events ++ [.arrive ci]
    arrived := arrived ++ chunks[ci]!
    let w := writable arrived
    let extra ← below 3
    let nw := if ci + 1 == chunks.length then 1 + extra else extra
    for _ in [0:nw] do
      if !w.isEmpty then
        events := events ++ [.write (← pickFrom w) (← below 31)]
  pure { id, kinds, mips, chunks, events }

/-! ## The case as computes -/

def vk (i : Nat) : Key := 10 * i
def ck (i : Nat) : Key := 10 * i + 1
def mkey (i a : Nat) : Key := 10 * i + 2 + a
def pk (i : Nat) : Key := 10 * i + 9

def Case.valKey (c : Case) (j : Nat) : Key := if c.isGroup j then ck j else vk j
/-- The keys a read of node j's value references: under the literal rule only the
    selected node; under the stated rule also the text child it atomizes. -/
def Case.readRefs (c : Case) (closed : Bool) (j : Nat) : List Key :=
  if closed && c.isGroup j then [vk j, ck j] else [vk j]
def Case.valOf (c : Case) (e : Env) (j : Nat) : Int := e (c.valKey j)

def digits (v : Int) : Int := (toString v).length

def calcC (t : Key) (refs : List Key) (f : Env → Val) : Compute := { tgt := t, refs := refs, f := f }

def Case.computes (c : Case) (closed : Bool) (i : Nat) : List Compute :=
  let rr := c.readRefs closed
  let calcs : List Compute := match c.kind i with
    | Kind.calc (.const k) => [calcC (vk i) [] (fun _ => k)]
    | Kind.calc (.plus1 j) => [calcC (vk i) (rr j) (fun e => c.valOf e j + 1)]
    | Kind.calc (.sum j k) => [calcC (vk i) (rr j ++ rr k) (fun e => c.valOf e j + c.valOf e k)]
    | Kind.calc (.strlen j) =>
      [calcC (vk i) (rr j ++ [pk j]) (fun e => if e (pk j) == 1 then digits (c.valOf e j) else 0)]
    | _ => []
  let mips := (c.mips.filter (·.node == i)).map fun m =>
    -- the literal run also counts the property's own node as read: the engine's
    -- `value' dirt (a written node's own properties are recomputed), which XForms 1.1
    -- section 7.3 does not count; under the stated rule it changes nothing
    { tgt := mkey i m.aspect, isCalc := false,
      refs := c.readRefs closed m.ref ++ (if closed then [] else [c.valKey i]),
      f := fun e => if m.aspect == 3 then (if c.valOf e m.ref < m.k then 1 else 0)
                    else (if c.valOf e m.ref > m.k then 1 else 0) : Compute }
  calcs ++ mips

def Case.intro (c : Case) (i : Nat) : List (Key × Val) :=
  let own := match c.kind i with
    | .input v => [(vk i, (v : Int))]
    | .group v => [(vk i, 0), (ck i, (v : Int))]
    | Kind.calc _ => [(vk i, 0)]
  [(pk i, 1)] ++ own ++ (c.mips.filter (·.node == i)).map (fun m => (mkey i m.aspect, 0))

def Case.chunk (c : Case) (closed : Bool) (ci : Nat) : Chunk :=
  let ns := c.chunks.getD ci []
  { intro := ns.flatMap c.intro, computes := ns.flatMap (c.computes closed) }

/-- Kahn's algorithm over the per-node graph: repeatedly the first compute no remaining
    compute writes a reference of. (A cycle would leave the rest in list order.) -/
partial def kahn (cs : List Compute) : List Compute :=
  let rec go (rem acc : List Compute) : List Compute :=
    match rem.findIdx? (fun c => !rem.any (fun d => c.refs.contains d.tgt)) with
    | none => acc ++ rem
    | some i => match rem[i]? with
      | some c => go (rem.eraseIdx i) (acc ++ [c])
      | none => acc ++ rem
  go cs []

/-! ## Running a case -/

/-- The store as a table: keys of a case are below 100. -/
@[noinline] def table (e : Env) : Array Int := (List.range 100).toArray.map (fun k => e k)
@[noinline] def ofTable (a : Array Int) : Env := fun k => a.getD k 0

structure RunSt where
  C : List Compute
  t : Array Int
  arrived : List Nat

def RunSt.e (s : RunSt) : Env := ofTable s.t

def Case.mipOf (c : Case) (i a : Nat) : Bool := c.mips.any (fun m => m.node == i && m.aspect == a)

def Case.state (c : Case) (e : Env) (i : Nat) : String :=
  let b (x : Bool) := if x then "1" else "0"
  let rel := if c.mipOf i 0 then e (mkey i 0) == 1 else true
  let ro := if c.mipOf i 1 then e (mkey i 1) == 1 else c.isCalc i
  let req := if c.mipOf i 2 then e (mkey i 2) == 1 else false
  let valid := if c.mipOf i 3 then e (mkey i 3) == 1 else true
  s!"x{i}={c.valOf e i}:{b rel}{b ro}{b req}{b valid}"

def Case.line (c : Case) (step : Nat) (ev : String) (s : RunSt) : String :=
  s!"{c.id} {step} {ev} |" ++ String.join (s.arrived.map (fun i => " " ++ c.state s.e i))

/-- The keys reachable backwards from every MIP so far (refs, through computes). -/
def cone (C : List Compute) : List Key := Id.run do
  let mut set : List Key := (C.filter (!·.isCalc)).map (·.tgt)
  for _ in [0:C.length + 1] do
    for d in C do
      if set.contains d.tgt then
        for r in d.refs do
          if !set.contains r then set := set ++ [r]
  pure set

def arrivedKeys (arrived : List Nat) : List Key :=
  arrived.flatMap fun i => [vk i, ck i, mkey i 0, mkey i 1, mkey i 2, mkey i 3, pk i]

/-- Run the case. `closed` picks the reference rule; arrivals recalculate fully (as
    after an insert), writes incrementally from the written key. -/
def Case.run (c : Case) (closed : Bool) : List String × List String := Id.run do
  let mut s : RunSt := { C := [], t := table (fun _ => 0), arrived := [] }
  let mut out : List String := []
  let mut checks : List String := []
  let mut step := 0
  for ev in c.events do
    step := step + 1
    match ev with
    | .arrive ci =>
      let ch := c.chunk closed ci
      let before := s
      let C' := s.C ++ ch.computes
      let arrived' := s.arrived ++ c.chunks.getD ci []
      s := { C := C', t := table (full (kahn C') (applyW s.e ch.intro)), arrived := arrived' }
      out := out ++ [c.line step s!"arrive{ci}" s]
      if ci > 0 then
        let A := arrivedKeys before.arrived
        let closedOk := (cone before.C).all A.contains
        let directOk := (before.C.filter (!·.isCalc)).all (fun d => d.refs.all A.contains)
        -- (B), observed: every node shown before keeps its input value and its states
        let kept := before.arrived.all fun i =>
          let sb := c.state before.e i; let sa := c.state s.e i
          if c.isCalc i then (sb.splitOn ":").getLast? == (sa.splitOn ":").getLast? else sb == sa
        checks := checks ++ [s!"{c.id} {step} closed={if closedOk then 1 else 0} direct={if directOk then 1 else 0} kept={if kept then 1 else 0}"]
    | .write i v =>
      let ro := if c.mipOf i 1 then s.e (mkey i 1) == 1 else c.isCalc i
      if ro then
        out := out ++ [c.line step s!"write{i}:ignored" s]
      else
        let key := c.valKey i
        s := { s with t := table (incr (kahn s.C) [key] (upd s.e key v)) }
        out := out ++ [c.line step s!"write{i}" s]
  pure (out, checks)

/-! ## The case, for the engine's driver -/

def CalcE.sexp : CalcE → String
  | .const c => s!"(:const {c})"
  | .plus1 j => s!"(:plus1 {j})"
  | .sum j k => s!"(:sum {j} {k})"
  | .strlen j => s!"(:strlen {j})"

def Case.sexp (c : Case) : String :=
  let kinds := (List.range c.kinds.size).map fun i0 =>
    let i := i0 + 1
    match c.kind i with
    | .input v => s!"({i} :input {v})"
    | .group v => s!"({i} :group {v})"
    | Kind.calc e => s!"({i} :calc {e.sexp})"
  let mips := c.mips.map fun m => s!"({m.node} {m.aspect} {m.ref} {m.k})"
  let chunks := c.chunks.map fun ns => "(" ++ " ".intercalate (ns.map toString) ++ ")"
  let evs := c.events.map fun
    | .arrive ci => s!"(:arrive {ci})"
    | .write i v => s!"(:write {i} {v})"
  s!"(:case {c.id} :nodes ({" ".intercalate kinds}) :mips ({" ".intercalate mips}) " ++
  s!":chunks ({" ".intercalate chunks}) :events ({" ".intercalate evs}))"

def main (args : List String) : IO Unit := do
  match args with
  | [seed, n, dir] =>
    let seed := seed.toNat!
    let n := n.toNat!
    IO.FS.createDirAll dir
    let cases := (List.range n).foldl (fun (acc : List Case × Rng) id =>
      let (c, r) := (genCase (id + 1)).run acc.2
      (acc.1 ++ [c], r)) ([], ⟨seed.toUInt64 * 2654435761 + 1⟩) |>.1
    IO.FS.writeFile s!"{dir}/cases.sexp" (String.join (cases.map (·.sexp ++ "\n")))
    let closed := cases.map (·.run true)
    let literal := cases.map (·.run false)
    IO.FS.writeFile s!"{dir}/model-closed.txt" (String.join ((closed.flatMap (·.1)).map (· ++ "\n")))
    IO.FS.writeFile s!"{dir}/model-literal.txt" (String.join ((literal.flatMap (·.1)).map (· ++ "\n")))
    IO.FS.writeFile s!"{dir}/model-checks.txt" (String.join ((closed.flatMap (·.2)).map (· ++ "\n")))
  | _ => IO.eprintln "usage: xfdiff SEED N OUTDIR"
