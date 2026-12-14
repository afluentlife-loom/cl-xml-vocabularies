<!-- made: ai-drafted -->
<!-- audience: contributor -->
# Perception, frames and earned finality

A prototype system design. Nothing in the engine changes. It asks one question: do six ideas
from recent design notes make one architecture? It answers it, then says whether to keep
exploring or start building.

**The short answer.** Yes, mostly. All six ideas have the same shape: a limit declared from
above, an observation from below, and a comparison that reports and never judges. Four of the
five concepts they need already have running data in this engine. One measurement, made for
this note, found the corrections that type evidence needs. The recommendation is to build one
small slice now, outside the engine, and to keep the theory as a separate thread of
exploration. The last section gives the reasons.

**Since then.** The slice was built, and section 4 places the engine's frames on levels by how
often they act, from a 165-nanosecond step to the design round. That hierarchy holds for long
work and for how long a reference lasts. It also found one defect: finality is earned from below,
and nothing yet accepts it from above.

**And since then.** The maintainer moved finality off that ladder. Section 5 places visibility,
ownership and finality on a second axis, reversal theory's autic and alloic (self and other). The
ladder keeps cadence only. In kind the two axes are independent, but in this engine they are
correlated. And finality turns out to be a promise to others, which only a decision makes.

## What the maintainer asked

In the maintainer's words, verbatim:

- "The visibility map would probably be good as a scaffold for instrumentation which could be designed to watch for different things for example when dynamic typing is used collect evidence for a more telic direction"
- "I'm thinking in reversal theory that telic is very sensitive to available resources and system pressure whereas paratelic resource allowances are generous. I'm thinking that there might be a general systems principle involved here and even if we were to look at nature you might find the split with genetic deteriminism on the telic side and neurology and learning on the paratelic"
- "Nature wouldn't have a clear line but reality is the final arbiter - early computers with few resources had to be very protective and disciplined with there programming (thinking of NASA's programming rules again) and the same would be true of biological computation. Humans,  crows,  and dolphins have systems that have resources to spare wheras an ant would likely need a more specified OS"
- "My process in the past has been to keep going until AI output maps fairly cleanly to my perception. I haven't pointed my mind to the rest of reversal theory but there might be relevance there too. With that in mind I think I'd like to look at commissioning a prototype system design inspired here - the results would likely tell me if I need to keep exploring or try an implementation"

The six ideas this note puts together:

- (a) limits set from above: the protective frame;
- (b) the [visibility map](visibility-map.md)'s doors;
- (c) type evidence collected at doors: observe, then propose, never impose;
- (d) finality that is earned: private, then public, then final, as evidence accrues;
- (e) a tight and a loose deployment from one codebase;
- (f) the compilation report and the combined view, as the documents a person reads.

## 1. One architecture?

### The shape they share

Each of the six is a **reference** (what is allowed), an **observation** (what happened) and a
**comparison** between them. The comparison says *convergence* (allowed and seen), *divergence*
(seen but not allowed) or *absence* (allowed but never seen). It never says pass or fail. These
are the words of reflexion models, the oldest published form of this idea.

### The five concepts, and the data each needs

1. **Reference.** A limit, written by the level above, that a level below may only narrow.
   *Data:* the limit, who wrote it, its parent. *Exists:* the compilation report's reference
   file and its tighten-only loader; the gate's heap floor; the host guard's lines; the
   complexity band.
2. **Door.** A named place where one part meets another. *Data:* an identity that survives a
   rebuild, and which side owns it. *Exists:* exported symbols; XSLT package visibility; a
   function's leading refusals (code-document); the declared doors of boundary-control.
   *Missing:* a subsystem's door. Nothing declares one yet.
3. **Observation.** What was seen at a door, per build or per run. *Data:* the door's identity
   and the facts: callers from outside, types passing, specials read, bound or set, memory held.
   *Exists:* the compilation report, the combined view, the specials census's reach, the call
   graph, and SBCL's own encapsulation for types.
4. **Comparison.** A reference against an observation, giving convergence, divergence or
   absence. *Exists:* the report's check, an XSLT stylesheet the engine runs.
5. **Trajectory.** Observations across builds, kept by identity. Finality is earned here.
   *Data:* the observation history. *Exists in part:* one landing report per commit, but no
   changeset between them yet.

### The six ideas as instances

- **(a) Frames** are references at the top: the host, the gate, a deployment.
- **(b) Doors** are where references and observations attach.
- **(c) Type evidence** is an observation at a door. A proposed type is a comparison whose
  reference is empty: the door declares no type, and the evidence suggests one.
- **(d) Earned finality** is a rule over the trajectory. Callers seen from outside a private
  door propose *public*. Dependence that has been stable over many builds proposes *final*.
  A person accepts or declines each proposal.
- **(e) Deployment profiles** are child references. A phone profile narrows the development
  profile's limits.
- **(f) The perception documents** are the observation and the comparison, laid out for a
  person to read.

### The flow

```
 host / gate / profile
   │ writes references
   │ (narrow only, going down)
   ▼
 REFERENCE ─────────┐
                    │ compare:
 code ── DOORS ──►  │ convergence,
   OBSERVATION ─────┤ divergence,
   (report, reach,  │ absence
    call graph,     ▼
    types)       FINDINGS ──► person
                    │
                    ▼ each build
                TRAJECTORY
                    │ evidence accrues
                    ▼
                PROPOSAL: public? final?
                    │ type?
                    ▼
                person accepts
                    │
                    └─► REFERENCE updated
```

### One tension, and how it resolves

Tighten-only says a limit may only narrow. Earned finality sometimes widens: a private door
with outside callers is proposed *public*. These two do not clash, because they run along
different axes.

- **Down the hierarchy** (in space), a child reference only narrows its parent's.
- **Across builds** (in time), the reference catches up with what the code does, in either
  direction, but only when a person accepts.

A widening is therefore never automatic. It shows up as a divergence ("callers from outside a
private door"), and a person resolves it: either declare the door public, or remove the caller.
That is the reflexion-model loop, and it is Hyrum's law made visible.

### A second rule the engine already follows

**A frame refuses; it never alters the answer.** The gate's heap floor refuses in one second
and names the command. The quota ledger gives the same verdict on a text whatever memory is
free. A tight profile that quietly changed answers, for example by holding `xs:integer` in 64
bits, would not be a frame. It would be a different product.

### What does not fit yet

- **No single writer of the running engine's references.** The host guard's lines, the lazy
  assembly's budget and the time limits are separate specials and arguments, each set by
  whoever calls. The warp catalogue's perceptual-control idea already lists this gap. The
  static map needs no change to the engine, but frames that govern a live engine one day
  will need one writer.
- **A subsystem's door has to be found, not declared.** The test that counts the state a
  subsystem owns did not separate the subsystems, and the question it missed is *who binds or
  sets* each special. The census already records binders and setters, so the data exists. The
  rule does not exist yet.

## 2. The two axes, and level

Two things decide whether a frame should be tight:

- **resource scarcity:** how little room there is;
- **the cost of a mistake:** what one error loses.

Either one alone is enough. A spacecraft with memory to spare is still fully specified, because
one error is fatal.

### Where this engine's frames sit

- **The gate's heap floor.** Scarcity is high: the 1 GB default died 40 minutes in. Tight.
- **The host guard.** Scarcity is high and a mistake kills the image. Tight. Its three regimes
  have no names and no hysteresis.
- **The quota ledger.** Scarcity plays no part: the verdict ignores the headroom on purpose.
  The cost of a mistake (untrusted text eating the host) makes it tight. **This is the
  spacecraft case: the second axis on its own.**
- **The streaming memory gate.** It is for documents larger than memory. Tight.
- **Tighten-only references.** A child that loosened silently would hide a breach. Tight.
- **The play worktree.** There is room to spare, and breaking things is the point of it. Loose
  inside, behind a tight wall: it cannot touch the primary tree.
- **Development and release images.** A type change loads warm in development (loose) and
  restarts in release (tight). The code is the same; the frame differs.
- **Type hardening.** A record type becomes a fixed structure only when its slots have been
  stable for 90 days (the cost of change is low) **and** a measurement shows its hot path needs
  it (scarcity). The engine's own rule already asks both axes.
- **Engine scope per request.** A leak between requests is costly, so each request's state is
  isolated. Tight.
- **The complexity band.** This one is contestable. What it protects is a reader's attention,
  and one function over the line is a cheap mistake. Its history is what the axes predict when
  a tight frame sits where mistakes are cheap: the code bent to the frame. Splits moved data
  into parameters (one split moved 50 values and no special), and the band was loosened for
  flat dispatch.

### Level

A system can be strict in its parts and playful as a whole, if the frame sits at the right
level. Erlang's processes are simple and allowed to fail; the flexibility lives in the
supervision tree. The engine has the same pattern three times:

- **The gate's children.** A suite runs in a child image. If it dies, the parent retries, records
  a runtime crash, and goes on.
- **Requests.** Each request is cheap and isolated, so the host stays up.
- **The way this project is worked.** Each worker runs under a tight brief: one worktree, no
  push, kill only its own processes. The orchestration above it explores, in periodic mining
  runs. In the maintainer's terms, the ant has a specified OS and the colony learns.

## 3. A prototype slice

### What one measurement already settled

Type evidence was collected at every exported function of the engine: 2,122 functions, wrapped
by SBCL's own hook with no change to the engine. Two different workloads were run, XPath over
the decisions register and XSLT over the tree's own stylesheets. The question was whether a type
proposed from one workload holds in the other.

- **As registered, the claim failed narrowly.** 21% of the first workload's proposals were
  contradicted by the second, and the limit set was 20%. 67% of the positions both workloads
  saw had one class in both.
- **The failures have three causes, and each one teaches something.** Of 65 contradictions, 29
  were NIL standing for "no value", 18 were the DOM's two node representations, and 5 were two
  string representations. A type lattice absorbs all 52: an *optional* type, a join to the
  node protocol, *string*. Pooled and joined, 88% of positions get a useful type.
- **Watching everything is too dear.** It made the runs 2 to 2.6 times slower. 88% of the 8
  million calls were DOM navigation, and ten functions took 79% of them.

Three lessons follow:

1. Propose a type only after several workloads.
2. Join the evidence through the type graph before showing it.
3. Watch a few subsystem doors, not every exported function.

The map tells the instruments where to look. That is the maintainer's "scaffold for
instrumentation", now with a measured reason behind it.

### The slice: one subsystem, end to end

Build it outside the engine (tools and a map file):

1. **A map for one subsystem**, in XSLT's package vocabulary, written from evidence that has
   been found: who binds and sets its specials, and its dominance closure in the call graph.
   Nothing in it is invented. The globals and static-parameters subsystem is a good first
   choice: it owns the most state (77 specials) and has a known door.
2. **One observation document** in the compilation report's namespace, for that subsystem:
   - callers from outside, from the call graph;
   - specials read, bound and set, from the census;
   - types at its doors, from three or more workloads, joined through the type graph.
3. **The existing check**, extended to give convergence, divergence and absence, plus the
   proposals: public, final, or a type.
4. **A trajectory** over the last twenty commits. The instruments are fast (the census reach
   takes under a second), so replaying history is cheap.
5. **A phone profile**, written as a child reference that narrows: no code generated at run
   time, declared types at final doors, and limits in units of work, never in seconds. The
   comparison then lists which doors are ready for it.

### What it measures, and what each result would mean

**Implement** (grow the slice to more subsystems) if:

- the maintainer reads the one document and most proposals match their perception;
- fewer than 1 proposal in 10 flips between commits or workloads;
- no new hook in the engine is needed;
- the whole run takes under a minute.

**Keep exploring** if:

- the proposals flip more than that;
- the found subsystem door does not match the census's subsystem;
- the maintainer reads the map as inventing boundaries the code would be bent to fit.

### The slice, built (December 2026)

The slice above now exists for the globals and static-parameters subsystem. It lives in
`tools/perception/`, outside the engine. The maintainer accepted its words and its home: XSLT's
package words, beside the compilation report. Moving the grammar there is a change to the engine
of its own.

- **The map** (`globals.map.xml`) was found from evidence, not written by hand. Of the
  subsystem's 312 functions, **2 are doors** that other code calls: the stylesheet compiler's
  entry and the evaluation of global variables. Both earned *final*, because their callers did
  not change over the last five commits. Of the 93 global variables the subsystem touches, **69
  are its own**: every binder, setter and installer is inside it. **24 are handed in** from
  outside, mostly the engine's run-time context.
- **The observation** (`globals.observation.xml`) records the types seen at the two doors over
  three workloads. Watching only these doors cost at most 2% more run time; watching every
  exported function had cost 2 to 2.6 times as much. No proposed type was contradicted by a
  third workload. Nine types are proposed. Three argument positions have only ever carried NIL.
- **The check** (`check-map.xsl`) imports the compilation report's check unchanged. For a
  compilation report it gives exactly the same answer. For a map, it reports where the two
  budgets mix:
  - **slack inside a commitment:** a final door that reads context written outside its
    subsystem (12 cases);
  - **committing too early:** a final door with an argument that has never carried a value
    (3 cases).
- **Over twenty commits** no door and no owner changed. The only movement was two helpers that
  left the subsystem, on the one commit that changed the code they serve.
- **A phone profile** (`phone.profile.xml`), stated in units of work, is a measurement and not
  a rule. Neither door meets all of it. Global evaluation meets three of five limits; it misses
  one only because it reads the engine's run-time context. The compiler is far over: up to
  60,000 calls and 6.5 MB for one of this tree's own stylesheets. On a phone, stylesheets would
  be compiled elsewhere.
- **Units of work are reproducible; seconds and the host's byte counter are not.** Call counts
  repeated exactly between runs. Wall-clock time and the bytes the host reports varied by up to
  20% and 50%. A limit in units of work should count the engine's own steps, or the bytes the
  engine asks for, not what the host reports.

## 4. Frames as a hierarchy of control

The maintainer's question, verbatim: "Design Q3 thinking in PCT terms we have slower control cycles the higher up we go in the control hierarchy so how variables set would change depending on level of control. I would imagine there would be a number of runtime layers with higher ones of those able to set values between compilation,  setting constants at compilation,  and so on. Not sure if changing the programme architecture fits in the picture - perhaps at a high level."

### The levels, fastest first

Each level compares what it perceives with a reference, on its own cycle. The fast cycles were
measured over three XSLT workloads; the slow ones were read from the gate ledger, the landing
reports and the decision register.

0. **Step**, about 165 ns. The step budget, the quota ledger (one ask every 8 to 30 µs) and the
   stack ceiling.
1. **Window**, every 1,024 steps (256 when memory is tight), about 160 µs. The deadline is read
   here.
2. **Evaluation**, median 9 to 89 µs. The host's quota, admission and a fresh scope per request.
3. **Compilation**, median 0.14 to 1.2 ms. Static parameters, use-when, the fold's budget.
4. **Collection**, every 135 to 253 ms. The host guard's view of memory refreshes here.
5. **Image**, minutes to hours. Heap size, the guard's lines, the host pool.
6. **Build**, every edit; 17 to 67 s cold. Constants, declarations, record types.
7. **Landing**, every 3.2 hours (median). The gate, the landing's compilation report,
   tighten-only references, ratchets.
8. **Trajectory**, per landing, reading back 5 landings (about 16 hours) for finality and 90
   days for a record type.
9. **Design**, rounds every 1 to 3 hours. The maintainer's rules and references for everything
   below.

The whole table, with every frame cited by file and form, is `tools/perception/levels.xml`.

### What holds, and what does not

- **Slower higher holds for long work, not everywhere.** Most evaluations end before their
  first window. A compilation can run inside an evaluation. In development a warm image outlives
  many builds; in release, the order swaps. At the top, design rounds come as fast as landings.
  The top is slow in a different sense: a reference stays unchanged for days.
- **References come from above, with four exceptions.** The check now finds them:
  - a compilation inside a run takes its budget from that run;
  - ratchets lower their own ceilings;
  - the map's doors are found from the build itself;
  - earned finality is computed from below, in both directions, with no one accepting it.

  The first three only tighten, or follow where the work runs. The last can loosen a commitment
  by itself. Section 5 resolves it: finality is no longer on the ladder. What the trajectory
  computes is now only evidence (*stable*), and evidence sets no reference. The check now finds
  three references from below, and each of them only tightens.
- **The rule that comes out:** a level may tighten its own reference from what it sees, as a
  ratchet does. Only a level above may loosen one.
- **Tighten-only and finality are not on different levels.** Both run once per landing. They
  differ in direction. Tighten-only is a rule on every step down from one reference to the next;
  it is not a level at all. Finality gathers evidence going up and proposes.
- **Static and live differ in cadence, mostly.** The engine's own census already says so: a
  fifth of the specials on the globals map are set per evaluation in one setting and per
  compilation, or per build, in another. The exception is a reference that is *folded*:
  use-when removes instructions, and a constant is compiled into its callers. Changing a folded
  reference rebuilds the level below it, which is more than setting a value. The map marks each
  frame *read* or *folded*.

### Where changing the architecture fits

Outside the hierarchy, beside it. Some of the maintainer's decisions set a reference: the
flat-dispatch exemption, tighten-only, the census's candidate test. Others changed which loops
exist: the compilation report, the visibility map, the slice, where the map lives. The same
person makes both kinds, at the same pace, but they are different acts. Powers calls the second
*reorganisation*, and keeps it apart from the control hierarchy. Here it is triggered by a
persistent error, or by exploring. Common Lisp has a word for it: redefinition in a running
image.

### The map's words in another domain

The map now carries a level on every special and door, and the levels table itself. One small
transform (`tools/perception/map-to-lisp.xsl`) writes the map in Common Lisp's terms. It is a
dictionary: four templates, and none tests anything but its own word.

- **These map across:**
  - public (an external symbol);
  - private (an internal symbol);
  - abstract (a special declared with no global value);
  - hidden (an uninterned symbol);
  - the levels evaluation, compilation, image and build.
- **These have no term:**
  - final;
  - who owns a special (a symbol's package says where it lives, not who binds it);
  - the levels step, window and collection;
  - the levels above the build;
  - acceptance.

The missing terms fall into two groups: commitments to others, and time beyond one program.
That is what the map adds to the language.

## 5. Two axes: cadence and orientation

The maintainer, answering who accepts a door as final: "it looks like final doesn't belong in
this framing - it is more the autic/alloc axis". And on limits: "yes,  limits of work in calls
and ledger bytes".

These are not the two axes of section 2. Scarcity and the cost of a mistake decide how *strict*
a frame should be. The two axes here decide where a thing *sits*:

- **Cadence** is how often a thing is set or crossed. It is the ladder of section 4: levels,
  and whether a reference is read or folded. Nothing else is on the ladder now.
- **Orientation** is whose a thing is. In reversal theory the autic state is concerned with what
  happens to oneself, and the alloic state with what happens to the other. This is an analogy,
  as in section 6. Here a relation is *autic* when both of its ends belong to the subsystem, and
  *alloic* when one end belongs to someone else. An alloic relation either **gives** (others
  rely on what the subsystem does) or **takes** (the subsystem relies on what others do).

### What it means for a door, a special and a frame

- **A door** is autic when only its own subsystem calls it. It is alloic when others call it:
  then it gives.
- **A special** is autic when the subsystem owns it (every writer is inside). It is alloic and
  takes when it is handed in, because someone else sets the context the subsystem runs in.
- **A frame** is autic when it holds a level to its own past: a ratchet lowers its own ceiling.
  It is alloic when it guards against what someone else does. The quota ledger guards the host
  against a text someone else wrote. A deployment profile is set for a device the code does not
  choose.

### The map's words on the axis

| Word | Axis | Why |
|---|---|---|
| private | autic | only the subsystem calls it |
| hidden | autic | no one else can even name it |
| owned | autic | every writer is inside |
| public | alloic, gives | others call it |
| final | alloic, gives | a promise to others that it will not change under them |
| overrides (new) | alloic, gives | the subsystem fills a hook declared in someone else's code |
| abstract | alloic, takes | declared here, supplied by others |
| handed in | alloic, takes | someone outside writes it |

**Overrides** is the mirror of abstract that the planner showed. It is a special declared outside
the subsystem that the subsystem installs or sets. The word is XSLT's own (`xsl:override`), not a
coined one. A mechanical rule over the finder's writer data finds 1 on the planner: the DOM's
attribute hook, which the planner fills. It finds 2 on the globals map: two type tables that the
evaluator declares and the compiler sets. None of the three is owned or abstract.

### Are the two axes independent?

**In kind, yes; in this engine, no.**

- Every level that holds specials holds both owned and handed-in ones. There is no level where
  orientation is fixed.
- But they lean. Over the 108 specials of both maps, the association is 0.56 (Cramér's V; the
  bound set beforehand was 0.5):
  - at compilation, 56 of 63 specials are owned;
  - at evaluation, 20 of 28 are handed in.

  That makes sense. A compiler keeps its own working state, and a run's context is given to it by
  whoever runs it. So cadence predicts orientation. It does not decide it.
- A third subsystem, function references (drawn as a candidate, not declared), tested whether the
  lean is real. The same rule gives 0.563 again over the first two maps, and 0.615 over all three.
  But the lean sits in one place: the compiler's 56 owned compile-time specials. Without the
  compiler (the planner and function references) V is 0.295 over 23 specials, and nearly every
  special is handed in at every level. So the 0.56 is real for the maps drawn, and it is a fact
  about the compiler, not a law of the engine.
- Stability couples the axes the other way round (a later decision: stability stays on the
  ladder, judged over each level's own window, and its purpose is less work for outside systems).
  On function references, what the subsystem *gives* to others sits on slow levels: the hooks it
  fills in the function library are set once per image, and the compiler's reliance on its one
  outside door is crossed at compilation (950 of 2,410 calls). What it *takes* sits on the fast
  one: 4 of its 7 handed-in specials are set per evaluation. It was stable at each level over that
  level's window: the same work at evaluation and at compilation run to run, and the same members
  and callers over 20 commits and over 11 landings.
- Doors make the stronger case. The final doors are crossed at different levels: most of the
  planner's at evaluation, one mostly during compilation (`eval-named-fn-ref`, 965 of 1,349
  outermost calls), and the compiler's own entry when a compilation begins. So finality is not
  a property of a level. That is why it came off the ladder.

### Finality is a promise, and promises are made to others

The planner's 10 finals and the globals map's 2 were *earned*: their outside callers held over
five commits. Where those callers are:

- **9 of the planner's 10** are called only from `src/eval/eval.lisp`, the same file. "Outside"
  was the edge of a list of functions, not of the code.
- **Both globals doors** are called only from inside `src/xslt/`.
- **Only one door of the twelve**, `eval-named-fn-ref`, is called from beyond its home directory,
  by the stylesheet compiler.

So 11 of the 12 "promises" were promises to neighbours, who change in the same commit. The rule
proposed in the new frame:

1. **Reliance is perception.** A door whose outside callers held for 5 landings is *stable*. That
   is evidence. It needs no acceptance and sets no reference, so the reference from below is gone.
2. **A promise is a reference.** *Final* means XSLT's own sense, a promise that the door "cannot
   be overridden by a different component in any using package". Only a decision makes one.
3. **A promise is asked only where reliance crosses the home.** A stable door relied on from beyond
   its home is a *promise candidate*. One relied on only inside its home asks no promise: its
   callers can change with it.
4. **Withdrawing a promise takes a decision too.** A level may tighten its own reference; only a
   level above may loosen one.

Under this rule there is one candidate (`eval-named-fn-ref`) and no final door yet. The tight
budget stays on all 12 stable doors, because a mistake there still lands on code that relies on
it. So the mixing findings did not change: 12 and 3 on the globals map, 26 and 6 on the planner.

The axis also shows a seam in the map itself. Doors count "outside" against the subsystem's list
of members. Specials count it against the home directory. On the planner these are two different
selves: a file and a directory. Orientation needs one declared self.

### Is orientation a third dimension of a frame's strictness?

**No. It feeds one of the two that exist.** A mistake at an alloic door lands on someone who did
not make it and cannot see it coming. That raises the cost of a mistake, the second axis of
section 2. Section 2 already had the case: the quota ledger is tight whatever the headroom,
because it guards the host against someone else's text. That was the "second axis on its own",
and it is an alloic frame. Strictness stays a function of scarcity and the cost of a mistake.
Orientation is one input to the cost.

### XSLT's words have no orientation term, and do not need one

XSLT's package words are the *author's*: "The author of a package can declare whether the
components in the package are public or private (that is, whether or not they can be used from
outside the package) and whether they are final, overridable, or abstract (that is whether they
can or must be overridden by the using package)." The other side, the *user's*, has its own
elements: `xsl:accept` and `xsl:override`. So XSLT carries orientation in *which side speaks*,
not in a term.

The map speaks about both sides at once, so it needs two things XSLT does not:

- an orientation on each fact (autic, or alloic giving or taking);
- the user's word for the mirror of abstract, which it takes from XSLT: *overrides*.

So "XSLT words beside the compilation report" still holds. The change makes the map *closer* to
XSLT: *final* had been used for earned evidence, and now means what XSLT means by it, a declared
promise.

### Limits in units of work only

The phone profile now states its limits in member calls and in the bytes the engine asks its
quota's ledger for. Time and the host's byte counter are shown beside, and the grammar has no
way to write either one as a limit.

- **Ledger bytes repeat exactly.** Two runs over the same workloads gave the same bytes at every
  door, in 35 of 35 door and workload pairs. The host's counter had varied by up to 50%.
- **They measure something.** `eval-path` asks for up to 12,512 bytes in one call, and global
  evaluation up to 328.
- **A compilation keeps no ledger of its own.** The compiler's entry runs under none, so its
  ledger bytes are *unmeasured*. They are not zero.

A limit with nothing observed to compare is now reported as **unmeasured**, beside within and
above, and a door is ready only when every limit is within. One door of twelve is ready for the
phone (`%flat-union-shape`). The door no workload reaches, which the check used to count as
ready, now shows three limits unmeasured.

## 6. The rest of reversal theory (SPECULATIVE)

**This section is analogy, not evidence.** Reversal theory describes states of a person, not
properties of code. No published work applies it to software structure.

The theory has four pairs of states, one pair for each domain of experience:

- **means and ends:** telic and paratelic;
- **rules:** conformist and negativistic;
- **transactions:** mastery and sympathy;
- **relationships:** autic and alloic.

The four-pair structure is in Apter's 2007 book, which has been checked. The names of the pairs
below come from background knowledge and were not checked this session.

- **Conformist and negativistic: following the rules, or breaking them.** The engine needs a
  conformist core, where the specification is the arbiter. It also needs a negativistic edge
  that stays inside a frame: declined features with their reasons, extensions, the habit of
  falsifying every claim, and host differences where no host is the oracle. As a design rule:
  a deviation is allowed only inside a named, recorded frame. This mapping is fairly strong.
- **Autic and alloic: serving the self, or serving others.** Section 5 takes this one up and
  measures it. Earned finality is a move from
  autic to alloic. A door starts out serving its own subsystem and ends up serving others.
  Hyrum's law is the alloic pressure, and *final* is the point where the door belongs to its
  users. This is the strongest of the three mappings.
- **Mastery and sympathy: control, or care.** A frame can control (a refusal or a ratchet) or
  care (an error message that names the fix). The heap floor does both. This mapping is weak.
  It describes how a frame speaks more than what it is.

Two of the theory's structural ideas may matter more than the pairs:

- **Triggers.** People reverse because of an event, frustration, or satiation (enough is
  enough). An earlier prototype governor in this project used satiation as a delayed event,
  with hysteresis between modes. Hysteresis cut the switches that were too short from 23 to 2.
  That is the one place an idea from the theory has been measured here, on a governor and not
  on the theory itself. Earned finality should borrow it: a door's status should not flip on
  one build's evidence.
- **Rigidity, not switching, is the dysfunction.** This supports watching for commitment that
  comes too early, and frames that can never be released.

One published design reading, by Fokkinga and Desmet, treats *triggering* reversals as a design
opportunity. It cuts against keeping modes strictly apart.

## 7. Prior art, briefly

Each entry is marked *checked* if an earlier literature review verified it against a primary
or bibliographic source, and *unchecked* if not. No citation could be checked in this session,
because web access was unavailable.

- **Type feedback in JIT compilers** (Hölzle and Ungar, PLDI 1994; polymorphic inline caches,
  ECOOP 1991). Types seen at a call site drive specialisation, and a site with several types is
  normal. Our 18 node-representation cases are a polymorphic site. *Unchecked.*
- **Julia** (Bezanson et al., SIAM Review 2017). It specialises on the concrete types seen and
  keeps one generic definition: a tight profile from loose code. *Unchecked.*
- **MonkeyType** (Instagram). It records run-time types and proposes annotations for a person
  to review. It is only as good as its runs, as measured here. *Unchecked.*
- **Daikon** (Ernst et al., Science of Computer Programming 2007). It finds likely invariants
  from runs and reports them as proposals: observe, then propose. *Unchecked.*
- **Gradual typing** (Siek and Taha, 2006) and **Typed Racket's** module-by-module migration
  (Tobin-Hochstadt and Felleisen, POPL 2008). Typed and untyped parts live side by side, with
  checks at the doors between them. Those checks have a cost, as watching does here.
  *Unchecked.*
- **Implicit parameters and coeffects** (Lewis et al., POPL 2000; Petricek et al., ICALP 2013).
  These give a type to what code needs from its context, and the binding site discharges it.
  "Who binds the special" is the handler. *Checked.*
- **The Baldwin effect and genetic assimilation** (Baldwin 1896; Waddington 1953; Hinton and
  Nowlan 1987). What is learned becomes built in. This is earned finality in biology. Analogy
  only. *Unchecked.*
- **Erlang and OTP** (Armstrong's thesis, 2003). Let it crash, with supervision trees: strict
  parts, a robust whole. *Unchecked.*
- **NASA's Power of Ten** (Holzmann, IEEE Computer 2006). Smallest scope, no allocation after
  start-up: the telic frame, chosen for the cost of a mistake. *Checked.*
- **Reflexion models** (Murphy, Notkin and Sullivan, 1995 and 2001). Convergence, divergence and
  absence, with no verdict. *Checked.*
- **ArchUnit's frozen rules and SARIF's baselines.** Shrink-only baselines, and re-baselining
  as an event that is recorded. *Checked.*
- **Hyrum's law.** Observed dependence, not declaration, is what hardens an interface. *Partly
  checked.*
- **Perceptual control theory** (Powers, 1973). Higher levels set the references of the loops
  below them. This is the frame hierarchy in control terms. *Unchecked.*
- **Explore and exploit** (March, Organization Science 1991; Gopnik, Phil. Trans. B 2020, on
  long childhoods as protected exploration). The paratelic budget in biology. *Unchecked.*

## 8. Explore more, or implement?

**Implement, and declare one self first.** The orientation round needed no new machine. It
removed a defect, and it narrowed what is left to decide to one question: where each subsystem
ends.

**Why implement:**

- **The architecture still coheres.** Everything keeps the same reference, observation and
  comparison shape. The ladder says *when* each comparison runs. The orientation axis says
  *whose* each thing is. Both are fields on one map, both are shown on the view, and the check
  reads both.
- **Moving finality fixed the ladder's one defect.** Finality was the only reference that could
  loosen itself. Now the trajectory yields only evidence (*stable*), and a promise is a reference
  only a decision makes. The references from below drop from four to three, and each of those
  only tightens.
- **The new frame changed an answer.** Under the old frame, twelve doors waited for someone to
  accept them. Under the new one, eleven need no promise at all: their callers sit beside them.
  One is a candidate.
- **Units of work hold up.** Calls and ledger bytes repeat exactly between runs. "Never observed"
  is no longer counted as ready.
- **XSLT's words still fit, and fit better.** *Final* now means what XSLT means, and the one new
  word, *overrides*, is XSLT's.

**Do not build yet:**

- The governor that writes live references from one place. Nothing here changes the reason: the
  guard's view refreshes a thousand times more slowly than it is read, and no one has measured
  whether that hurts.
- Per-door promises. A rule set once, and a decision only for the rare candidate, keeps the
  maintainer out of a loop that runs every three hours.

**Still unclear:**

- **Which self.** Doors measure "outside" against a list of members. Specials measure it against
  a directory. Until a subsystem is declared (a door and its dominance closure), orientation is
  read against two selves at once.
- **Whether the lean between the axes is a fact or an artefact** of these two subsystems: a
  compiler that owns its state, and an evaluator that is handed its context. A third subsystem
  would show it.
- **The ledger's blind spot.** Compilation asks no ledger, so a phone limit on compiling cannot
  be stated in ledger bytes until something counts it.
- **The type rule** still joins XPath values to T (the planner's finding), so 13 of the
  planner's mixing findings read worse than they are.

**What the next mining run should ask:**

1. Adopt the promise rule: stable is evidence, final is a promise a decision makes, asked only
   where reliance crosses the home?
2. Take *overrides*, XSLT's word, for the mirror of abstract?
3. Declare the next subsystem from a door and its dominance closure, so that the map has one
   self?
4. Move the grammar beside the compilation report's, now that its words have moved?
