# How this is built

This project is developed by David Hart working with AI coding agents. Several
agent sessions run in parallel, on more than one machine, each on its own
branch, and every change lands only through one test gate. The agents' own
instruction files (`CLAUDE.md`, `.claude/`) are not published. They are working
files written for one project's tools, habits and history. This note describes
the **ideas** in them instead.

That choice is David's, and so is the way to read what follows:

> "Anyone who might be interested should think about folding in whatever ideas
> they could take away with their own - that's my approach; if I see an idea
> that matches what I'm aiming for then I look at incorporating it rather than
> adopting wholesale; however well we stand up to scrutiny, good or bad, is an
> advertisement." (David, 2026-10-22)

So none of this is a recipe. Each section gives an idea, what it looks like
here, and what it has cost or where it has failed. If an idea matches what you
are aiming for, take that one and fit it to your own work. Do not copy the
whole. The numbers come from the project's own records: the gate's log of runs,
its suites, and its backlog notes (`docs/backlog/`).

## 1. The gate is the definition of done

**The idea.** A change is not done because the case it was written for now
passes. It is done when one command that runs everything is green:
`tools/verify-everything.lisp`. That covers the conformance corpora (QT3, QT4,
the XSLT 3.0 and 4.0 suites, XML Schema, RELAX NG, Schematron, SPARQL, XForms)
and the guards against drift described below. It has about 180 suites (docs/release-scorecard.md lists them). Nothing
reaches the main branch without a green run on the exact commit that lands.

**What it costs.** A full run takes about 19 minutes (the median over 407 runs
logged between 2026-09-30 and 2026-10-22). Of those 407 runs, 299 were green,
96 red and 12 died without totals. The most common red was a single failure (49
of the 96). The gate's own resources have bitten more than once:

- It passed for a while at 99.4% of a 1 GB heap. A later change allocated 2.8%
  *less* than the one before it and still ran out of memory on three runs of
  four. It now runs at 3 GB. Below 2 GB it refuses in one second, naming the
  command, instead of dying forty minutes in.
- On 2026-08-25 a checkout without the test corpora lost 123,498 passing cases
  and gained 46 failures, and nothing said "corpus absent". Since then the gate
  refuses in one second when a corpus is missing.

Both fixes follow one pattern: when the gate cannot judge, it says so in a
message rather than leaving a mystery.

## 2. Falsify every guard

**The idea.** A test, ratchet or check you have never seen fail is not
evidence. For every guard, break the thing it guards (redefine the function,
remove the fix, corrupt the input) and watch the guard go red. Then restore it
and watch it go green. The failing run is recorded alongside the fix.

**Why here.** Falsification has found guards green for the wrong reason over
and over, and reading the code has not:

- A pin searched a corpus file that matched for an unrelated reason. Since
  then, pins are written on inline text.
- A cost pin over 20,000 triples stayed green with the quadratic code put back.
  At 60,000 it went red. A cost pin has to be sized so it can fail.
- A classifier searching for `r="true"` matched inside `_r="true"`.
- A pre-publication scan used a regular-expression dialect that ignores `\b`.
  It reported zero hits, a false all-clear. It was caught only because an
  earlier scan had counted more than a thousand.

**What it costs.** A run per guard, and some care: a mutation that breaks the
*build* has falsified nothing. A restore written within the same second as the
broken file can be served from a stale compiled file. That has happened twice.

**The helper.** A plan's last step removes each repair alone, in its own cold
image, and watches that repair's pins go red. Removing it in the image —
replacing the function once the systems are loaded — is exact and cheap, but
any later load puts the definition back. ASDF rebuilding the stack during a
corpus warm-up does this, and so does a plain `load` of a source file.
internal record of 2026-11-16 measured three of its five removals on rebuilt code before it
noticed. `tools/falsify.lisp` (page: `internal record docs/view/instruments/falsify.md`)
holds a removal past those loads. It records the function each removal
installed and re-applies the removal when a load undoes it, counting each
time. `falsify:measure` re-reads a measurement whose own warm-up undid the
removal. Every falsification step uses it. Its own pins run in the gate's
`falsify` suite. It holds function definitions only: a removal that changes
a macro, a structure or a constant still needs a fresh copy of the tree.

## 3. Cheap checks first

**The idea.** Before spending a full gate run, run the handful of checks that
take seconds and catch the commonest reds: the front end's own suites, the
citation checks for every changed file, the census of global variables, the
complexity ceilings, the declared error codes, the anchors of the context
tables, and the freshness of the generated ontology.

**Why these.** Each one is on the list because a gate went red on it: a
function one point over its complexity ceiling; a new static check raising an
error code nobody had declared; a deleted helper that was still an anchor. Two
rules about how tests are written came the same way. Each cell gets its own
error handler, because one handler around a set once hid the whole set. Test
namespace URIs must look like URIs, because in this engine a namespace names a
Lisp package, and a one-letter package left behind changed another suite's
answer.

**What it costs.** The list grows with each new kind of red, and none of the
checks replaces the gate.

## 4. Censuses and ceilings that move one way

**The idea.** Wherever there is a count of known shortfalls, the gate holds it
as a ceiling. It may fall, never rise. Known failures are *booked* by name. A
booked failure that starts passing turns the gate red until the booking is
removed. That way a gain is recorded the day it happens and cannot be lost
without anyone seeing. The same shape covers the streaming census (cases that
fall back to whole-document processing, per reason: may fall, never rise, and a
new reason is red), the citation worklist, skip counts, complexity, and the
reader-versus-translator differential below. A ceiling that rises must carry a
written reason beside it.

**Where it failed.** The performance ratchet first divided by a calibration
timing. That timing turned out to be a gauge of the processor's clock speed: a
fresh machine and a warm one gave different denominators, and the ratchet
reported 81.7% of its headroom used when nothing had changed. A wall-clock
ceiling of 15% had meanwhile let a real 5% regression through. The ratchet now
counts instructions retired. Their spread is 0.06–0.36%, against 2.8–4.5% for
any timing. The state of the image, not noise, sets the floor at about 2%.
Another ceiling, the complexity metric, still has an open question written
into its own documentation: is the workflow worth what it costs?

## 5. Oracles and differentials

**The idea.** Where a specification leaves room for doubt, ask another
implementation, or ask the same engine by a different route, and make the
disagreements a counted, ratcheted list.

- **Another processor.** An evaluation licence of a commercial XSLT processor
  was used to capture its answers verbatim to the cases the corpus does not
  settle: 836 files, frozen in `docs/saxon-ee-answers/`. An oracle that is
  unavailable makes a case *unarbitrated*, never a pass. A divergence that is
  declared but no longer happens is red too.
- **Another database.** The test-outcome graph (every case's result as RDF,
  queried with this engine's own SPARQL) is checked three ways, against
  PostgreSQL and against Apache AGE's graph queries. That found engine defects
  along the way: a quadratic insert, a missing hash join, and an error on
  `STR` of an unbound value.
- **Another route through the same engine.** Streamed execution against tree
  execution, byte for byte. The XQuery reader against the XQueryX translator,
  over the 29,046-file QT3 XQueryX corpus. Each disagreement is decided by the
  specification, not by majority. The translator was wrong six times and the
  reader twice.
- **Another language.** Ports to Swift and Rust are checked against the Lisp
  engine. The Swift port found six defects in the Lisp. In three functions the
  port had followed the Recommendation where the Lisp had not.

**What it costs.** Oracles leave. The processor licence expired, which is why
its answers are frozen files. A remote machine without the processor or the
database skips those suites. The first Swift port was *superseded*, not
reconciled: its value model and its error model had drifted (it raised no
specification error codes), so it could not be compared case by case
(`swift-port/SUPERSEDED.md`).

## 6. Specification citations as identities

**The idea.** The specifications are in the tree (`specs/`, converted to
queryable XHTML). A comment that says *why* code does something cites the
section it implements, as "XQuery 3.1 §3.12.2", not a bare "§3.12.2". Tools
check that the section exists and says what the citation claims. A bare number
fails a ratchet. The citing *site* has an identity too: a revision URI naming
the repository, commit, file and form (`docs/design-revision-uris.md`). So the
code ↔ specification links form a graph that can be queried, and it is checked
in the gate.

Spec prose that code depends on is **extracted by stylesheet**, never copied by
hand. For example, the function signatures come from the W3C's own XML through
XSLT into a tracked Lisp table (`tools/fn-signatures.sh`). About two dozen
`tools/*.sh` scripts work this way. Specs are queried by section through
`tools/spec-queries.lisp`, never with regular expressions.

**What it costs, and where it stands.** As measured on 2026-08-30, there were
1,518 citation edges over 109 of 242 source files, and 126 files cited nothing.
When the SPARQL Recommendation was brought into the tree, 9 of 15 hand-written
anchors into it turned out wrong. A pointer nothing can check is not a weak
link; it cannot be falsified at all.

## 7. Structural instruments over grep

**The idea.** Every question about the code has a structural tool, and plain
text search is what you use before you have found it:

- a grep that names the enclosing definition of each hit;
- a call graph, for "who calls this, and what breaks if I change it";
- a type and dispatch graph;
- XPath over the Lisp source, parsed into a document;
- structure editors that change *one named top-level form* and refuse if the
  result does not read.

Text edits to Lisp source are treated as the same smell as grep.

**What it measured.** On "where is this tag consumed?", the enclosing-form grep
found 3 of 3 sites in 72 ms. Plain grep found 2. The XPath query found 1,
because one concept appears under several node shapes, so a single path
silently under-counts. A query of that kind on the parser found a quadratic
list append that took one read from 7.9 s to 3.2 s.

**Where it failed.** Twice (2026-08-16 and 2026-08-19) the right tool existed
and went unused, because the list of instruments was incomplete. Once an
editor's refusal sent a whole piece of work back to text scripts. The editor
now reports the problem instead of refusing. Once the editing service started
without its resolvers, because a failure while loading them was swallowed.

## 8. One owner per decision

**The idea.** For each judgment the engine makes (is this value a sequence? may
this type be promoted to that one? which error code does this failure raise?)
there is **one named seam** that makes it, and every path calls it. A second
front end that hand-builds the same shape is routed through the same owner
instead of drifting beside it. When a cluster of conformance failures shares
one mechanism, the repair goes where the paths **meet**, not into each path.

**How the meet is found.** By a census: pick one specification judgment,
enumerate every path into it, generate the full set of cases with expectations
derived from the specification, ask an oracle, and repair at the meet
(`docs/ebv-door-census.md` is one worked example).

**What it costs.** The census is work before the fix. Shared owners are also
invisible to a differential: if both front ends call the same helper, they
agree even when the helper is wrong. So such cases get expectations written
literally from the specification, not from either front end.

## 9. A lease on the shared tree

**The idea.** The primary checkout is shared state. Every session's system load
reads it, and a gate tests whatever it holds. So it is leased: an atomic
`mkdir`, one holder at a time, the holder named, stale after six hours, and
taken over only by a `--steal` that names the previous holder
(`tools/lease.sh`).

**Why.** On 2026-09-03 two sessions each switched the shared tree to their own
branch, one on top of the other, and both gated the union of their work
believing it was theirs alone.

**Where it failed, and what replaced it.** Until 2026-10-04 a worktree's copy
of the lease script kept its own lease, so mutual exclusion failed with no
message. Holding the lease through a whole gate run cost about 41 minutes per
landing. Landing is now a compare-and-swap (`tools/land.sh`). The gate runs
without the lease. Then one question is asked under it: is main still the
commit this was built on? If yes, main moves to exactly the commit that was
gated; if not, nothing moves. The lease is held for under a second. The landing
also requires a logged green run that included the QT3 suites, because a run
without them once passed silently. That run may be of an earlier commit of the
same branch when everything changed since is invisible to the blocking gate:
a Lisp comment reworded, or one of the few files that only the checks at
landing read. Each such file is named, and the checks at landing still run on
the commit that lands. Most documentation is not on that list, because
blocking suites read it; a fix to it is re-gated by only the suites that read
the files it changes, taken from a checked map of which suites read which
files, and the whole gate runs only for a file the map does not cover.

## 10. Parallel machines, written briefs, gated merges

**The idea.** Work is cut into queues. Each queue is a written brief: the
context, the rules learned so far, the items in order, the cheap checks, and
what to report. It goes to one session, in its own disposable worktree on its
own branch, on whichever machine is free. The session commits on its branch and
writes a report: what it measured, what it changed, each falsification, each
check's output verbatim, and what it could not do and why. A merge is gated
like anything else, on another machine if need be (`tools/remote-gate.sh`), and
lands only by the compare-and-swap above. There are about seventy briefs so
far. Each one carries forward the rules the last ones learned.

**What went wrong.** Plenty, and the tools were changed each time:

- Worktrees nested under the Lisp library directory leaked their compiled files
  into the primary's cache. Moved outside it, a full gate wrote nothing there.
- Later, a *concurrent* session's compiles were reported as 214 leaked files.
  That failed a green gate.
- A laptop went to sleep, and its ssh connection waited 5 h 39 min for a remote
  gate that was already gone.
- A machine could not be reached because its host key had never been accepted.
  It was not accepted on the agent's own authority, so the work went on without
  it.
- A session lost its login partway through a queue.
- A session that ends kills any gate it left running in the background. Gates
  are therefore run in the foreground or by the coordinating session.
- Worktrees were created half-made (missing the files git does not track) and
  repaired by hand, in about five queues.
- Ten gate runs started while another was already running on the same machine.
- A cleanup approved as "branches kept" removed 129 merged worktrees, and with
  each its state directory: briefs, logs, run outputs, and one directory that
  was shared infrastructure (a landing clone other sessions had worktrees of, a
  pinned export, a launch template). Nothing recorded that it was shared. Now
  every play root keeps a register, `.state/REGISTER`: one tab-separated row
  per worktree name (`name host plan owner status dependents created note`,
  status `active`, `harvested` or `infrastructure`), written when a worktree is
  made and changed with `tools/play-worktree.sh mark`, with an append-only
  `REGISTER.history`. **Cleanup removes what is marked harvested, nothing
  else.** `tools/play-worktree.sh rm` prints everything it would delete and
  refuses a name that is active, infrastructure, unregistered, depended on, or
  whose state holds a repository with worktrees elsewhere, unless forced with a
  written reason; `--keep-state` removes only the worktree. The remote hosts
  keep the same register beside their worktrees (`tools/remote-gate.sh`'s
  header gives their layout). There, a finished gate retires itself:
  `tools/remote-gate.sh wait` fetches its log, results and ledger row, then
  marks it harvested and removes its worktree, keeping its state (`--keep`
  keeps the worktree for a probe). `retire` does the same for one gate and
  `prune` for the leftovers (a dry run unless `--apply`). All three refuse,
  removing nothing, a gate that is still running, dirty, unregistered, or
  whose results were not fetched.

## 11. Decisions recorded in the person's own words

**The idea.** When David decides something, the decision is recorded with his
words verbatim and the date, in the working notes. The code that implements it
cites it, for example "stay on Docker, track what would suggest a change"
(David, 2026-09-30) in `tools/play-worktree.sh`. A paraphrase drifts and a
quotation does not. When a queue reaches a decision that is not the agent's to
make, it stops, writes the question, and waits. Ceilings, baselines,
publication and policy are such decisions.

**What it costs.** The working notes are not in this repository, so comments
that point into them (`narrative/…`, `feedback_…`) point to text you cannot
read. The tags in comments (`afl-…`, `intel-…` and so on) name the queues
that made a change. They are kept as provenance, not explained here. The
process records themselves (each plan, its predictions, measurements and
falsifications) are not published either; the published tree's citations of
them read "internal record plan-NNNN", written there by the snapshot builder
(`tools/public-snapshot.sh`), so the id stays as provenance and a reader knows
it is not a link.

## 12. The collector used as a region allocator

**The idea.** Greenspun's tenth rule says that a large enough C program grows
an informal half of Common Lisp. This project shows the other side: a Lisp
program that cares about memory grows an informal half of a manual memory
manager. The ANSI standard says almost nothing about memory. It does not
require a garbage collector, and its one opening for another discipline is the
`dynamic-extent` declaration. So the choice is the program's to make. Here it is
made once, where the input enters the engine, and the collector is left to do
what it does best.

**What it looks like here.**

- **A parsed document is a region.** It is built as records in a few large,
  typed arrays, linked by integer indexes rather than by Lisp pointers. Its
  lifetime is the document's, and it is freed as a unit when the document is no
  longer referenced. To the collector it is a handful of opaque blocks with
  almost nothing inside to trace.
- **The index width lives behind one name** in each engine: a type in the
  Lisp engine, a type with an off-by-default wider variant in the Rust port.
  Widening is a recompile or a build feature, not a rewrite. Past the limit
  (2^31 − 1 records today), the in-memory builder refuses, names its limit, and
  points to streaming.
- **Repeated strings are stored once.** Interning the namespace tables' strings
  brought a namespace-heavy document from about 7.6 to about 4 bytes of live
  memory per input byte, measured on one development machine.
- **Everything else keeps the collector's safety.** Expression values,
  compiled stylesheets and the engine's own structures are ordinary Lisp
  objects.

The Rust port reached the same layout from the other direction: a vector of
nodes addressed by 32-bit indexes is how Rust is usually written. Two languages
from opposite ends of memory management arrived at one design, which suggests
the problem chose it more than either language did.

It is also, David notes, an incidental benefit of a hygiene rule he applies
generally: "taking ownership of computation at the implementation boundary"
(David, 2026-12-08). Because the engine builds its own tree where the input
enters, rather than adopting another library's object model, the
representation is the engine's to choose, and the region falls out of that
choice.

**What it costs.**

- Integer indexes are not Lisp objects, so a node handed out of the tree needs
  a handle, and the handle's representation is its own design question.
- The limit is real, and so is the arithmetic behind it. Widening the index
  from 32 to 64 bits was measured, not adopted: it added about a third to the
  memory of dense documents in the port and about a fifth in the Lisp engine.
- What the language does not provide, the program provides by hand. Caches
  that must let go of their entries use weak vectors, which ANSI does not
  define. When an SBCL release moved them to another package, the engine's one
  file of implementation-specific calls had to follow.
- The pattern is rebuilt per program. Lisp is already multi-paradigm about
  memory in practice; what it lacks is a way to say so in the language. Earlier
  systems tried: the Lisp Machines' allocation areas and object pools, Henry
  Baker's Linear Lisp, Pre-Scheme, the ML Kit's region inference, and Carp's
  ownership. This project only borrows the easy case, where a lifetime is
  obvious.

## What this note is not

It is not a claim that these ideas suit any project but this one. Some of them
answer problems that only exist here: an engine whose namespaces are Lisp
packages, a test corpus too large for a default heap, and agents that share a
checkout. The gate's numbers and the backlog are the record. README's
"Conformance, measured" and "Not supported" sections say where the engine
stands.
