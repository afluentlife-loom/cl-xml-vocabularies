# Pike VM captures for `:thompson` — scope

<!-- audience: contributor -->

> **Frame superseded 2026-09-14** by `docs/regex-engine-scope.md` (a regex
> engine for Common Lisp with symbol-named captures, the XPath dialect one front
> end). The mechanisms, pins, baselines and guards below still stand; D1 is
> amended there (slots through a capture table) and D5 is superseded by what
> shipped (`compile-unbounded-loop`).

**Scoped 2026-09-14 on branch `thompson-starts-per-entry`, observed at
`3dabe32`.** Narrative: `memory/narrative/thompson-starts-pike-vm-2026-09.md`
(the build opens its own entry). Fourth rung of the ladder
thompson-stream-nfa → tagged-alternation → lazy-dfa → auto-routing; the
tier every one of those briefs deferred by name ("Pike-VM tagged
threads, a later tier"; tagged brief tier 2; routing rule 3).

## What this is

`:thompson` returns a span and an empty group vector. This arc makes it
return the groups: each live thread carries a capture row alongside the
match start it already carries, group-marker states write into that row
as the epsilon closure passes them, and the accepting thread's row is
the answer. Pike's VM, on the representation `3dabe32` just put in place.

Three things it buys, in the order they matter:

1. **The dependency-free configuration** (backlog_dependency_free_core).
   Where `:pcre2` is absent the fallback for a grouped pattern is
   `:native`, which is exponential (`^(?:a+)+$` at N=26: 2,156 ms
   against `:thompson`'s 3 µs, docs/lazy-dfa-baseline.md), or `:ppcre`,
   which exhausted the control stack on a nested star during the
   2026-09-14 probe. A linear-time fn:replace / fn:analyze-string with
   groups is currently unavailable in that build.
2. **A lexer** (David's steer): anchored at the current position, no
   end anchor, wants the token's END and captures for the lexeme's
   sub-parts. Neither exists today; the pieces (anchored DFA, fused tags,
   the range entry) do.
3. **Routing rule 3 becomes a performance rule instead of a correctness
   rule.** It stays until a number moves it (D10).

## What `3dabe32` established, and what the probe found beside it

A thread's start now rides on its LIST ENTRY (`starts-a`/`starts-b`
parallel to `dense-a`/`dense-b`), not on its state id. That is the only
representation in which per-thread data survives two threads sharing a
state across the current/next lists; a capture row is per-thread data
of the same kind, wider.

The seeded span differential (5,000 cells, `:thompson` scan-all against
`:pcre2` where `:pcre2` = `:ppcre`) left 19 red cells after the fix, all
one shape: a `*` whose body is NULLABLE — `(?:(?:dab)*|a)*` on `"a"`:
pcre2 `(0 0)(1 1)`, thompson `(0 1)`. 0 of 20,000 when no `*` wraps a
nullable body. Pre-existing, independent of captures, and central to
them — D5 takes a position.

## Design decisions

**D1 — the program carries the slots.** `compile-ast` already emits
`group-start N` / `group-end N` on bare `:match` states;
`nfa->thompson-program` drops them. Add one parallel array `slots`
(fixnum per state: `2N-2` for a group-start, `2N-1` for a group-end,
`-1` otherwise) and `group-count` to `thompson-program`. `(?:…)` never
reaches `rx-group`, so non-capturing groups cost nothing, as now.
*Why this shape:* a single array with one test per epsilon, NIL for a
group-free program so that path pays one NIL check. *Rejected:* two
arrays (start/end) — two tests; a `:save` state kind — a kind change on
`nfa-state` would make `execute-backtracking`'s ECASE see a kind it does
not know, for no gain over an index the executor already ignores.

**D2 — rows live on the list entry, in a preallocated pool.** `tsim`
gains `caps-a` / `caps-b` — one flat `(simple-array fixnum (*))` of
N × W each, W = 2G — plus a working row `row` (W) and `best` (W). Index
k of `caps-a` belongs to `dense-a[k]`, exactly as `starts-a[k]` does.
`starts` stay separate: group 0 is the span, a group-free program keeps
W = 0 and its arrays empty, and every existing path (`%dfa-close`, the
stepper's close/finish, `%thompson-collect-accepts`) passes NIL for the
pool as it passes NIL for starts today — unchanged by construction,
which is what keeps guards 12–17 meaning what they say. This is a
`defstruct` slot change: every verification below is COLD (CLAUDE.md;
the 2026-08-17 `piece-document` lesson).

**D3 — restore-on-return in the closure, copy at emission.**
`%add-thread-fn` takes the pool and the working row. Stepping thread k
loads `caps-a[k]` into `row` (W words), then closes. At a marker state:
save the old slot value, write `pos`, recurse, restore. When a thread is
EMITTED (a consuming `:match` or an `:accept` lands at `dense[count]`),
copy `row` into `caps[count]` (W words). Cost per position:
(threads stepped + threads emitted) × W word copies + one word per
marker visited — O(input × states × groups), zero allocation, the
working row and pools sized once in `make-simulation`. This is
`execute-backtracking`'s own save/recurse/restore discipline (executor.lisp
lines 46–61), applied inside a closure instead of a search.
*Rejected:* Cox's copy-on-write rows with reference counts — his threads
are heap objects that must share arrays to avoid O(N × W) copies per
step; here the pool is bounded by N entries already, and COW needs a
free list or allocation, which guard 15 forbids. *Option, measured not
assumed:* a dirty flag so a step that crosses no marker emits from the
parent's row without loading `row` — a stage-D number, default off.

**D4 — dedup keeps its meaning; the cut keeps its meaning.** The first
path to reach a state within a closure owns it, and the list is in
priority order, so the row that survives at any state is the
highest-priority path's — which is the leftmost-first group assignment
(`(a|ab)(c|bcd)(d*)` on `"abcd"` is the classic cell; its expected
vector is `:pcre2`'s, pinned in stage B, not written here). At an
accept the thread's row is copied into `best` under the existing rule
(earlier start, or same start and later end — a later accept can only
come from a HIGHER-priority thread still running, so the override is
Pike's rule, not a longest-match rule). `match-result` is built from
`best` only on a hit: the `(1+ G)` vector of conses is the one allocation,
and it is the same allocation `:native` and `:pcre2` make; `match-p`
never builds it.

**D5 — the nullable-star span divergence: FIX the `*` shape, DECLARE the
capture zone.** Trace of the red cell. `x*` compiles as `split → body →
back to split`. When the body matches empty, the closure returns to a
split it has already marked and the path dies; the split's exit (`next2`)
is only added AFTER every lower alternative inside the body has been
explored. PCRE breaks the loop after an empty iteration and continues
PAST it at that path's priority (the rule as pcre2pattern(3) states it
is open item 4 — to extract, not paraphrased into a docstring from
memory). The list order therefore differs: thompson `[d, a, accept]`,
PCRE `[d, accept, a]`, and `a` wins in one and the empty accept in the
other.

The shape is specific to `*` (and the trailing star of `{n,}`): `+`
compiles `body → split`, so an empty iteration's re-entry dies at the
already-marked body start and the split's exit follows immediately at
the same priority — the trace of `(?:x*|b)+` on `"b"` gives `(0 0)` on
both engines. `?` and the unrolled copies of `{n,m}` have no back-edge.

*The mechanism:* the compiler marks the `*` body's accept state — the one
whose `next1` it sets to the split (compiler.lisp line 247, and 297 for
`{n,}`) — as kind `:loop-back` with `next2` = the split's exit. In
`%add-thread-fn`: `(:loop-back (if (marked-p next1) (add next2) (add
next1)))`. Within one closure every visit is at the same position, so
"the split is already marked" is exactly "this iteration consumed
nothing"; and when the mark was set by a higher-priority thread's
closure in the same generation, that closure has already explored the
split's exit too, so the redirected path dies at the exit's mark — the
rule changes nothing outside the empty-iteration case. Written out for
the red cell it yields `[d, accept, a]`. `execute-backtracking` gets a
`:loop-back` clause that follows `next1` — its behaviour unchanged — and
the DFA inherits the rule through `%dfa-close`. A KIND, not a slot: no
`nfa-state` layout change. *Rejected:* detecting back-edges in
`nfa->thompson-program` (fragile; the compiler knows the edge); a
per-thread "loop entry position" (a state-set cannot carry
per-iteration context — that is the line between Pike and
backtracking, and D5's second half is where it bites).

*Declared:* group VALUES under a nullable repetition. `(a*)+` on
`"aaaa"`: the empty second iteration's path dies at the marked inner
split carrying `(4,4)`; PCRE's forcibly-broken path reaches the accept
with it. F&O 3.1 §5.6.1.3 (`#captured-subexpressions`), read verbatim: "it is implementation-dependent
which substring is captured. For example given the regular expression
`(a*)+` and the input string `"aaaa"`, an implementation might
legitimately capture either `"aaaa"` or a zero length string". The span
is not covered by that sentence; the group value is. So: spans must
agree with `:pcre2` everywhere (prediction P3); group vectors must agree
outside the zone the REC names, and the differential CLASSIFIES cells in
that zone (a capturing group inside a repetition whose body is
nullable) as permitted rather than red — tallied, never hidden. The
zone is computable on the AST, which is what D10 needs.

**D6 — group semantics, and who arbitrates.** Pinned from text read in
`specs/functions-and-operators-rec31.xml` this session; the three quoted
sentences were re-found by `(spec-queries:query :find :fn-31 :text …)`
under anchors `captured-subexpressions` (5.6.1.3), `func-replace`
(5.6.4) and headings checked for `func-analyze-string` (5.6.6):
  - §5.6.1.3: "only the last substring that it matched will be
    captured" — `(a)*` on `"aaa"` is `(2,3)`; the row overwrite gives it.
  - §5.6.4 rule 2: a sub-expression "not matched" is replaced by the
    zero-length string — a NIL group; `apply-replacement` already does
    this and `%analyze-string-match-xml` already skips NIL groups.
  - §5.6.4 example, verbatim: `fn:replace("abcd", "(ab)|(a)",
    "[1=$1][2=$2]")` returns `"[1=ab][2=]cd"` — a KNOWN-GOOD cell whose
    failure would mean the priority walk or the restore is broken.
  - §5.6.6: at most one `fn:group` per capturing sub-expression per
    `fn:match`; the group vector's shape (`(1+ G)`, index 0 unused,
    `(start . end)` or NIL) is the one both consumers read today.
Not settled by the REC: a group that did not participate in the LAST
iteration — `^(?:(a)|b)+$` on `"ab"`. Row inheritance RETAINS `(0,1)`,
which is PCRE's answer (JavaScript resets; hypothesis, open item 5). The
oracle is `:pcre2` — the backend `:auto` falls back to and the one guard
18 defines parity against — with `:ppcre` / `:native` as tie-breakers,
under guard 11's standing caveat that a majority can be wrong (case A,
where two backends agreed and both differed from the REC). Saxon HE 13
is consulted for the retention cell and for `(a*)+` (open items 6, 14),
named with its version, as an XPath-level witness rather than an oracle.

**D7 — the lexer contract: maximal munch for the END, leftmost-first for
the groups.** Token patterns are fused by `compile-tagged-alternation`,
each wrapped `^(?:P)` (as the XSD facet wrapper does) so every branch is
start-anchored and the machine is DFA-eligible. The span pass walks the
DFA from the current position recording the last position at which
`accept-open-p` held and the `accept-open-mask` there, until `:dead` or
end of input; the tag is the lowest declaration index in that mask. The
capture pass runs the Pike VM over exactly `[start, end)` with accepts
honoured only at `end`, cutting on the first (declaration-order)
accepting thread whose tag is the chosen one, and returns its row —
skipped entirely when the chosen tag's pattern has no groups.
*Why this shape:* a DFA state is a set and carries no priority, so
longest-prefix is the only END it can answer, and longest-prefix with
declaration-order ties is what lex, flex and re2c do (`if` against
`iffy` must be the identifier). The tagged brief's D1 chose declaration
order WITHOUT a length rule because whole-value matching fixed the
length; the lexer is the case where it does not. Groups over a fixed
span are then exactly what `:pcre2` gives for `^(?:P)$` against the
lexeme — a definition the oracle can execute. This is RE2's published
two-engine split (DFA for the overall span, a submatch engine over the
span only); the Pike run here is the second engine. *Rejected:*
leftmost-first END via `thompson-run` (no DFA, 1.5–2.5x `:pcre2` on the
narrative's short-string numbers, and `a|ab` → `a`, which no lexer
wants); POSIX leftmost-longest SUBmatches (a different algebra, no
consumer).

**D8 — the lexer's door is the byte range.** `stepper-feed` can already
answer longest-prefix for a caller willing to loop and remember the last
`:matched` (guard 12's shape); what is missing is a one-call entry over
`(buffer, start, end)` that does not pay a function call per character
or build a string per token — the cost typed-delivery's stage D measured
at 9x when `%classify-run` built one per run. So the entry decodes into
the borrowed scratch (the `%borrow-scratch` discipline, `%return-scratch`
after the last read) and reports `end` in CHARACTERS relative to the
token; whether the consumer also wants the byte offset is open item 9.
A string entry with the same contract exists for tests and for callers
holding strings. Tagged programs need one addition: each pattern's
groups are numbered from 1 by its own parse, so the fuser records a
per-tag slot base and the returned row is the chosen tag's groups only.

**D9 — the stepper does not capture.** Per-thread rows in RAW/CLOSED
would lose the DFA path (no per-thread data in a DFA state) for the one
use — validation — that needs no groups. A lexer retains the current
lexeme's bytes regardless (it has to emit it), so the two-pass shape IS
the streaming answer: span from the stepper or the DFA walk, groups from
the range entry over the retained bytes. Out of scope, with the reason.

**D10 — routing.** Rule 3 (`group-count = 0`) was a correctness rule;
after this arc it is a performance claim, and performance claims are
decided by numbers, not by the arc that makes them possible. Two
configurations, decided separately:
  - `:pcre2` PRESENT — rule 3 stays unless stage D shows `:thompson`
    within 1.0x of `:pcre2` on the both-ends-anchored grouped
    fn:replace shape for strings in hand (prediction P2 says it will
    not). Note that `scan` on an anchored pattern runs `thompson-run`,
    not the DFA (thompson.lisp header, "SCAN/SCAN-ALL … always use
    THOMPSON-RUN"), so routing a grouped anchored pattern today would
    trade `:pcre2`'s JIT for an NFA simulation with rows: the
    pessimisation rule 4 exists to prevent, one rule over. The
    candidate shape that could pay is `^…$` grouped patterns — DFA
    answers the miss, Pike runs only on a hit — and only a benchmark
    says whether it does.
  - `:pcre2` ABSENT — `*auto-fallback-backend*` is `:native` or
    `:ppcre`, both super-linear; grouped patterns without
    backreferences route to `:thompson` regardless of anchoring, since
    the alternative is the exponential engine. Guard 18's invariant (b)
    becomes configuration-aware: "no grouped pattern reaches `:thompson`
    while the fallback is `:pcre2`" / "no grouped pattern reaches
    `:native` while `:thompson` can express it".
  - In either configuration a pattern with a capturing group under a
    nullable repetition (D5's declared zone) never routes to
    `:thompson`, so `:auto` never changes an answer even where the REC
    permits two.

## Entry points affected

- `xpath-regex-scan` / `scan-all`: rows through `thompson-run`; the
  group vector real. `replace-all` and `split` inherit through scan-all.
  `analyze-string-segments` and `%analyze-string-match-xml` read the
  vector unchanged.
- `xpath-regex-match-p`, the range entry, `match-tagged-all`, the
  stepper, the DFA: NIL pool, no change — checked by the existing
  guards, and by guard 15's zero-byte assertion, which a grouped
  `match-p` must also meet (P1).
- New: the longest-prefix DFA walk (string and range forms) and the
  exact-span capture run; one composite `lex` entry over a tagged
  machine returning `(values tag end groups)`. Three names, each with a
  decode-and-delegate default where a generic is warranted, following
  `xpath-regex-match-range-p`'s ordering (the API before the
  optimisation).
- `%thompson-collect-accepts` / `match-tagged-all`: groups for EVERY
  accepting tag at once is out of scope (a list of rows per query is an
  allocation with no consumer).

## Pre-registered predictions

Judged cold, best-of-5, against baselines captured in stage B BEFORE the
rows exist (the lazy-dfa-baseline.md discipline).

1. **Zero allocation holds.** Guard 15's 20,000-rep `match-p` reads 0
   bytes on `^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$` after the change, and 0
   on the same pattern with three capturing groups (the DFA path
   carries no rows). `scan` on the grouped pattern conses only the
   result vector: within 1.2x of `:native`'s bytes per hit.
2. **Grouped scan on strings in hand LOSES to `:pcre2`.** On
   `^([0-9]{4})-([0-9]{2})-([0-9]{2})$` over 10-character inputs,
   `:thompson` with rows lands at 1.5–3.0x `:pcre2`'s time (the
   narrative measured the rowless NFA at 1.5–2.5x on short strings;
   rows add W-word copies per step). The D10 "within 1.0x" bar for
   relaxing rule 3 with `:pcre2` present is NOT met. Stated so the loss
   reads as a result.
3. **Spans: 19 → 0.** The seed-7 loose differential goes to 0 red after
   D5's `:loop-back` rule; the seed-11 strict set stays 0 of 20,000. A
   residue above 0 is a finding about a shape D5 did not trace, and it
   names the next cell. **Groups:** a seeded group-vector differential
   (same generator, groups on 30–50% of nodes) reads 0 red outside the
   declared zone at 20,000 cells; inside the zone the permitted count
   is reported, not judged.
4. **The wild corpus is unmoved.** The routing verdict's fn:replace row
   (17.4 → 17.4 ms) stays within noise in the `:pcre2`-present
   configuration, because rule 3 stays. If a corpus replace pattern
   turns out to be `^…$`-anchored and grouped (open item 13), that row
   is the D10 benchmark's input.
5. **The lexer beats `:pcre2` on BYTES, not on strings.** A 12-token
   machine over a synthetic byte stream: per group-free token the span
   pass costs 50–150 ns (the DFA's B1 range was 66–132 ns per value);
   per grouped token the capture pass adds 100–400 ns. Against a
   `:pcre2` loop that must hold a string, the range-marshalling tax
   alone is 120–130 ns and ~570 B per value (thompson-stream brief,
   benchmark 3). Against a `:pcre2` loop over a string already in hand,
   the lexer is 0.7–2.0x — it may lose, and open item 10 (is
   `pcre2-scan :start` O(1) or O(subject) per call?) decides which end
   of that range applies.
6. **The fused lexer fits the budget.** A 12-token machine interns
   fewer than 512 DFA states over a realistic stream. If it does not,
   the clear-and-continue path runs per token and throughput degrades
   toward the NFA's — the condition that would change the plan (a
   per-machine budget, or prefix factoring per the tagged brief's
   correction, before the lexer ships).

## Verification design

**Known-bad cells first**, each tied to the mechanism it indicts, each
expected value taken from `:pcre2` in stage B (values named here are
hypotheses, not pins):
  - RESTORE: `(a)(b)|(a)(c)` on `"ac"` — group 1 must be NIL (alt 1's
    marker write must not leak into alt 2's row). Break the restore →
    red.
  - PRIORITY: `(a|ab)(c|bcd)(d*)` on `"abcd"` — the leftmost-first
    vector. Swap next1/next2 in the closure → red, and guard 11 red.
  - LOOP-BACK: `(?:(?:dab)*|a)*` on `"a"` and the other 18 seed-7
    cells. Remove the `:loop-back` clause → red.
  - SLOT: `(a)` on `"a"` writes `pos`, not `pos-1` — every group cell.
  - The REC's own: `(ab)|(a)` on `"abcd"` → `[1=ab][2=]cd`, verbatim
    §5.6.4; `(a)*` on `"aaa"` → `(2,3)`, §5.6.1.3.
  - RETENTION: `^(?:(a)|b)+$` on `"ab"` — arbitrated (open item 6).
  - ZONE: `(a*)+` on `"aaaa"` — recorded, both answers permitted.
  - LEXER: tokens `(:kw "if") (:id "[a-z]+")` on `"iffy"` → `:id`, end 4;
    on `"if "` → `:kw`, end 2 (declaration order breaks the tie);
    `(:num "([0-9]+)(?:\\.([0-9]+))?")` on `"12.5x"` → end 4, groups
    `(0,2) (3,4)`; on `"12x"` → group 2 NIL.

**Falsification, run before the verdict is written:** each break above
is applied deliberately in a scratch tree and the named cell observed
red — GREEN proves nothing (feedback_falsify_the_guard). The
differential's control cell is the RESTORE cell.

**Guards.** 11 grows a group-vector column beside the span column
(`%scan-spans` → spans AND groups), probing the backend list as now.
15 adds the grouped `match-p` and the scan-allocation bound (P1). 17
adds a hammer over `scan` on a shared GROUPED compiled object asserting
group VALUES, not booleans — rows live in the borrowed sim, so the CAS
borrow covers them and this is the check that says so. 18 adds `$1`
replace rows and an analyze-string parity row per grouped pattern, and
its invariant (b) is rewritten per D10. A new guard pins the lexer
cells and the loop-back cells on `:thompson` itself.

**Cold throughout.** `tsim` changes layout; the MCP image is not
restartable from inside a session. Every number and every guard run is
`sbcl --non-interactive --dynamic-space-size 3072`.

## Open items — measure or extract before build; nothing here is settled by this brief

1. Re-run the seed-7 loose differential (5,000 cells) and the seed-11
   strict set (20,000) after the `:loop-back` rule; the numbers behind P3.
2. Restrict the generator to `^`-prefixed patterns and re-run scan-all
   spans: does the nullable-star divergence reach `:auto` TODAY through
   anchored group-free patterns? A count above 0 is a live routing
   defect independent of this arc, fixed by D5 first.
3. `:native` on `(?:a*)*` against `"b"`, explicit backend, cold, under
   `handler-case` for `storage-condition`: `execute-backtracking` has no
   empty-iteration check and the `:split` clause recurses through the
   back-edge at the same position. A crash is a pre-existing `:native`
   defect to book, not to fix here.
4. pcre2pattern(3), the paragraph on repeated groups that can match
   empty ("loop is forcibly broken" or its actual wording) — extract
   verbatim; the `:loop-back` docstring cites it.
5. ECMAScript RepeatMatcher: verify the hypothesis that a min-0
   iteration matching empty FAILS that path — if so, the current
   `:thompson` behaviour coincides with JavaScript's rule and the change
   moves it to PCRE's; worth one sentence in the docstring.
6. Retention cell `^(?:(a)|b)+$` on `"ab"`: `:pcre2`, `:ppcre`,
   `:native`, Saxon HE 13 via `replace('ab','^(?:(a)|b)+$','[$1]')`;
   version named beside each.
7. `:pcre2`'s group vectors for the PRIORITY and ZONE cells — the pins.
8. `%analyze-string-match-xml` writes groups FLAT: for `((a)b)` group 2
   starts inside group 1's already-written extent and the text is
   emitted twice. Probe `analyze-string('ab','((a)b)')` on `:pcre2`
   today, and extract F&O C.1's `fn:group` content model (nested groups
   permitted?) via `tools/spec-queries.lisp`. Backend-independent;
   booked, not this arc's.
9. Byte vs character offsets for the lexer's `end` and groups — ask the
   consumer (typed-delivery's runs are ASCII by the byte seam; a general
   lexer is not).
10. `pcre2-scan` with `:start` on a 1 MB subject: per-call cost O(1) or
    O(subject)? Read cl-pcre2's string marshalling or measure at 1 KB /
    100 KB / 1 MB. Decides P5's range.
11. DFA state count for a 12-token fused machine over a realistic
    stream, and the NFA state count after `^(?:…)` wrapping (P6).
12. Stage-B baselines: `bench-ordinary` extended with grouped anchored
    patterns for the three existing backends; a lexer harness with the
    `:pcre2` loop as its baseline column, both committed before stage C.
13. The workload stylesheets' fn:replace / analyze-string patterns:
    any `^…$`-anchored with groups? XPath over the stylesheet XML
    (`//@select[contains(.,'replace(')]`), not grep.
14. Saxon HE 13 on `(a*)+` / `"aaaa"` — which permitted answer, for the
    record.

## Out of scope

- Backreferences (not regular; refused at compile time, unchanged).
- Lookaround (XPath's dialect has none; nothing to add).
- Named groups (XPath has none — tagged brief tier 2's host-API only
  case; a numbering table over the same rows if ever wanted).
- Captures in the stepper (D9), and groups for every tag at once.
- POSIX leftmost-longest submatches; one-pass / bit-state submatch
  engines (RE2's other two); byte-level automata; minimisation.
- Relaxing rule 3 with `:pcre2` present (D10 — a benchmark's decision,
  pre-registered to go against it).
- The fn:tokenize zero-length-input ordering, left open by the routing
  arc; the flat-groups analyze-string finding (open item 8).

## Staging

- **A:** this brief, reviewed.
- **B:** baselines and harness before any row exists — the group
  differential probe (from the span probe in the scratchpad), the
  known-bad cells with `:pcre2` pins, guard extensions written to read
  the empty vector today and go red the moment groups exist, the lexer
  harness with its `:pcre2` column, open items 1–14 discharged.
- **C1:** D1–D4 — slots on the program, rows in `tsim`, the closure's
  save/recurse/restore, `scan`/`scan-all` returning the vector; guards
  11/15/17 green cold; falsification pass.
- **C2:** D5 — `:loop-back` in the compiler and both executors; open
  item 1's numbers; the anchored-only probe.
- **C3:** D7–D8 — the DFA longest-prefix walk, the exact-span capture
  run, per-tag slot bases, the range door; lexer cells; P5/P6.
- **C4:** D10 — the configuration-aware routing table and guard 18's
  rewrite; the dependency-free build exercised cold with `:pcre2`
  absent from the image.
- **D:** the six predictions judged; ship, hold, or close with numbers.

## Model recommendations per stage

Grounded in this ladder's own record (feedback_model_selection_and_narration).

- **B harness mechanics — SONNET**, with the known-bad cells and the
  falsification list designed FIRST by whoever writes stage A (they are
  above). Precedent: the lazy-DFA stage B and the routing brief's C1
  mechanical half, neither needing a correction pass; the failure mode
  to budget for is guard
  15's, a check that reads as coverage — the cell list is the defence.
- **C1 — OPUS.** Small code in the one function every path shares. The
  arc's own finding is the precedent: one array in the wrong index
  space (`starts` by state id) survived four guards and was found by a
  seeded probe; the row logic has two more index spaces (entry × slot)
  to get wrong in the same quiet way.
- **C2 — OPUS.** A semantic rule touching the compiler and both
  executors' ECASEs, judged against a 19-cell set; the reasoning in D5
  about why the rule is inert outside the empty-iteration case must be
  re-derived at the keyboard, not trusted from this page.
- **C3 — SONNET for the DFA walk** (five lines applying
  `%dfa-match-p`'s own loop), **OPUS for the exact-span run and the
  tagged slot bases** (priority interacting with a fixed end is where
  `a|ab` answers change).
- **C4 — OPUS**, the routing brief's own recommendation for its own
  reason: small code, every regex user downstream.
- **D — FABLE.** Verdict, the D10 decision against P2's number, the
  narrative; the contract-claims exercise of saying exactly what the
  guards attest.

---

# Stage B — the open items, answered (2026-09-14)

Measured cold at `21a20f2`. Probes are scratch scripts; the narrative
(`memory/narrative/pike-vm-captures-2026-09.md`) carries the transcripts.
Oracles named with versions: PCRE2 10.47 (Homebrew `libpcre2-8`, via
cl-pcre2), Saxon HE 13.0 (Homebrew `saxon-he-13.0.jar`, `net.sf.saxon.Query`),
node v26.3.1 (V8 RegExp).

| # | question | answer | changes |
|---|---|---|---|
| 1 | spans after `:loop-back` | baseline recorded: seed 7 loose 19/5,000; seed 11 strict 0/20,000 (post-`3dabe32`). The after-numbers are C2's. | — |
| 2 | does the nullable-star divergence reach `:auto`? | **YES — live.** 20,000 `^`-prefixed group-free patterns, all routed to `:thompson`: 45 give a different fn:replace answer than `:pcre2`. `replace('ac','^a(?:b*|c)*','<$0>')` is `<ac>` on `:auto`, `<a>c` on `:pcre2` and on Saxon HE 13.0 — and the pattern does not match "", so FORX0003 does not intervene. | **C2 moves before C1** and lands on its own gate: it is a conformance fix to the default path, not a capture-tier detail. |
| 3 | `:native` on `(?:a*)*` | **STACK-EXHAUSTED** on `(?:a*)*`/"b", `(?:a*)*`/"aaa", `(?:(?:a)*)*b`/"aaac", `(a*)+`/"aaaa", and `b(a*)+` through fn:analyze-string. `:ppcre` also on the longest nested star. | Strengthens D10's `:pcre2`-absent row: the fallback crashes where `:thompson` answers. Booked. |
| 4 | pcre2pattern(3), empty iterations | "whenever an iteration of such a group matches no characters, matching moves on to the next item in the pattern instead of repeatedly matching an empty string. This does not prevent backtracking into any of the iterations if a subsequent item fails to match." (PCRE2 10.47) | The second sentence is D5's ordering: the exit is tried FIRST, the body's other alternatives are not removed. |
| 5 | ECMAScript | node v26.3.1: `^a(?:b*|c)*`/"ac" → (0 2); `(?:(?:dab)*|a)*`/"a" → (0 1) — **identical to current `:thompson`**. JS also RESETS on retention (`^(?:(a)|b)+$` → group 1 undefined) and captures (0 4) on `(a*)+`. | Hypothesis confirmed: `:thompson` today implements the JS rule; XPath's oracles implement PCRE's. One docstring sentence. |
| 6 | retention `^(?:(a)|b)+$`/"ab" | (0 1) on `:pcre2`, `:ppcre`, `:native`; `[a]` on Saxon HE 13.0 — **RETAINS**, unanimous | Pinned. |
| 7 | PRIORITY, ZONE vectors | PRIORITY `(a|ab)(c|bcd)(d*)`/"abcd": (0 1)(1 4)(4 4), unanimous incl. Saxon `[a][bcd][]`. ZONE `(a*)+`/"aaaa": (4 4) zero-length on `:pcre2`/`:ppcre` (`:native` crashes); JS (0 4). | Pinned. RESTORE `(a)(b)|(a)(c)`/"ac" and the REC's `(ab)|(a)` also unanimous. |
| 8 | analyze-string nested groups | **Defect, default path, backend-independent.** C.1's `group-type` is mixed with nested `fn:group`. `%analyze-string-match-xml` writes groups flat: `analyze-string('ab','((a)b)')` gives `<group nr="1">ab</group><group nr="2">a</group>b`, string value **"abab"**. Saxon HE 13.0 nests. | Fix is independent of this arc (writer only). Booked. |
| 9 | byte vs character offsets for the lexer | **Open — the consumer's decision.** | — |
| 10 | `pcre2-scan :start` per call | **O(subject)**: cl-pcre2 re-encodes the WHOLE input to UTF-8 and the prefix again on every call. 4.5 µs at 1 KB, 419 µs at 100 KB, 4.2 ms at 1 MB; `:thompson` 125–143 ns flat. A per-token `:pcre2` lexer over 1 MB is quadratic. | P5 splits into two baselines: the wrapper as the engine calls it (loses by orders of magnitude) and pre-encoded bytes into `%run-match` (the fair PCRE2 number). |
| 11 | fused lexer state counts | 12-token XPath lexer (`^(?:…)` wrapped): 259 NFA states, stepper on the DFA path; over 518 real expressions (17,775 chars, 5,141 tokens, 0 unlexable) at most **28** DFA states interned, 0 budget clears. | P6 holds with a wide margin. |
| 12 | baselines + lexer harness | next | — |
| 13 | workload stylesheets' regex calls | `$CL_XML_VOCABULARIES_WORKLOAD/*.xsl` (outside the tree): 518 expressions, 36 regex calls with literal patterns (27 distinct), **all fn:matches**. 30 anchored group-free (routed `:thompson`), 5 unanchored group-free, 1 unanchored grouped, **0 anchored grouped**. None has a nullable star. | P4 has no corpus input; D10's relaxation buys this corpus nothing. Item 2 does not reach it (booleans only). |
| 14 | Saxon on `(a*)+` | `replace('baaaa','^b(a*)+$','[$1]')` → `[]`; analyze-string puts an empty `<group nr="1"/>` after `baaaa` — the zero-length capture, as `:pcre2`. | The REC permits both; every XPath oracle measured picks the zero-length one. |

**Revised order.** C2 (`:loop-back`) first, alone, on a gate — it
fixes a wrong fn:replace answer on the default path. The analyze-string
nesting fix is independent and can land beside it. Then the rest of B
(harness, cells), then C1.

---

# Stage B — fixes and baselines (2026-09-14)

## Four defects the open items exposed, fixed first (each on a GREEN gate)

| commit | defect | evidence |
|---|---|---|
| `03210df` | :thompson failed an empty loop iteration (ECMAScript's rule) where PCRE2 and Saxon HE 13.0 move on — `replace('ac','^a(?:b*|c)*','<$0>')` was `<ac>` on the DEFAULT path | differentials 244 / 109 / 19 → 0; mutants 7, 1, 1 of 11 red |
| `8555627` (+ docs `f97caa5`) | fn:analyze-string wrote nested groups flat — string value `abab` for `((a)b)` on "ab" (F&O 3.1 C.1) | gap145, 7 of 11 red before; mutants 4, 2, 1 red |
| `d07e9fc` | :native recursed through ANY empty loop iteration until the stack was gone — `(?:a?)*` on "b" | 666 stack exhaustions → 0 in 5,000 cells; mutants 12 and 1 of 13 red (one equivalent) |
| `8d8289d` | :pcre2's translator let `\]` close a character class, so a `.` after it became a wildcard — `replace('a.]b','[\].]','X')` was `a.]b`, Saxon `aXXb` | guard 11 four-way, 3 red before; found by the lexer harness below |

**D5 is superseded.** Its one-state rule ("the loop's split already visited
⇒ exit") failed its own `+` cell: the empty path dies at the body's
alternation join before it reaches the loop-back, and `+`/`{n,}` re-enter
through the split from their second iteration, so D5's exemption of `+` was
wrong too. What shipped is `compile-unbounded-loop` (compiler.lisp): three
states `:loop-enter` / `:loop-exit` / `:loop-back`; the closure carries K,
the number of innermost loops whose iteration began in it, and dedups
epsilon states by (state, K); the backtracker records each iteration's start
per path instead. **For C1 this matters directly:** a capture row is per-
thread data exactly as K is per-path context, and the (state, K) key is
already the dedup the row closure must respect.

`cl-ppcre`'s nested-star stack exhaustion is **edicl/cl-ppcre#11** (2014,
open, no fix; installed 2.1.2 = master). Minimal:
`(cl-ppcre:scan "(?:(?:a*)*)*b(?:c)?" "aa")`. Not ours; `:ppcre` is never a
default.

## Item 10, amended — the PCRE2 costs, separated

Measured with raw `pcre2_*` calls (PCRE2 10.47):
- a JIT match attempt is **~14 ns, flat** in subject size and start offset;
- the **interpreter** validates the whole subject as UTF-8 on every call —
  4.1 µs at 18 KB, 224 µs at 1 MB — 16 ns with `PCRE2_NO_UTF_CHECK`
  (relevant to any cl-pcre2 call that misses the JIT);
- the **start optimisation** pre-scans for a required character: a
  single-quoted-string attempt at offset 50 of an 18 KB quote-free subject is
  273 ns, 13.7 ns with `PCRE2_NO_START_OPTIMIZE` (compile option, not
  exposed by cl-pcre2);
- cl-pcre2's `%run-match` allocates match data and a result per attempt;
  `pcre2-scan :start` re-encodes the whole subject per call (item 10 as first
  measured).

## Item 12 — baselines, before any row exists

`tools/lexer-bench.lisp` (`(lexer-bench:run)`): the 12-token XPath lexer,
maximal munch, over the 518 real-workload expressions (18,293 chars, 5,647
tokens) and the same text scaled to 1 MB (310,585 tokens). Every column's
(start end lexed-p) sequence is compared; a known-bad column (first match
over the reversed table) DISAGREES (5,689 tokens), so agreement is evidence.

| column | 18 KB, ns/token | 1 MB, ns/token |
|---|---|---|
| `:thompson` stepper (today's capability, no DFA walk entry yet) | 96 | 57 |
| `:pcre2` through `xpath-regex-scan :start` (how engine code reaches it) | 645,051 | not run (quadratic) |
| PCRE2 on bytes via cl-pcre2 `%run-match` | 988 | 4,463 |
| PCRE2 raw: JIT, `NO_START_OPTIMIZE`, preallocated match data | 199 | 228 |

**P5, judged early as a baseline fact, not yet a result:** the stepper is
2.1–4.0× faster than PCRE2 at its best from Lisp, and ~7,000× faster than
the wrapper engine code actually calls — before the DFA walk (C3) exists.
The brief's "0.7–2.0×, may lose" range for a string in hand was too
pessimistic: a maximal-munch lexer must try every pattern at every token,
which a fused DFA does in one walk and PCRE2 cannot.

`tools/regex-backend-bench.lisp` gains `bench-grouped` (section 5):
start-anchored grouped patterns, `scan` and `replace-all "[$1]"`, ns/call:

| input (pattern) | :pcre2 scan | :ppcre | :native | :thompson (span only) | :pcre2 replace | :thompson replace (span only) |
|---|---|---|---|---|---|---|
| 2026-08-20 (`^([0-9]{4})-([0-9]{2})-([0-9]{2})$`) | 408 | 160 | 228 | 339 | 763 | 460 |
| xsl:template (`^(name):(name)$`) | 281 | 223 | 427 | 739 | 705 | 1,026 |
| -12.50 (`^(-?)([0-9]+)(?:\.([0-9]+))?$`) | 229 | 117 | 274 | 452 | 695 | 708 |
| abcd (`^(a|ab)(c|bcd)(d*)$`) | 223 | 96 | 322 | 396 | 612 | 575 |

For P2 ("rows land at 1.5–3.0× :pcre2"): :thompson's span-only scan is
already 0.83–2.6× :pcre2 here, and `:ppcre` — not :pcre2 — is the fastest
backend on short grouped strings. P2's bar should be restated against the
fastest backend when C1 is judged.

## What remains of B

The known-bad capture cells are pinned (items 6, 7, 14, restore, REC) but not
yet a guard; that guard is written at the start of C1, reading today's empty
vector as the expected red. Then C1.

---

# Stage E — verdict (2026-09-15)

Every prediction judged against the numbers the arc recorded (narrative
pike-vm-captures-2026-09; the stage sections above). The arc shipped
through C1–C7 and D′ on green gates.

| | predicted | measured | verdict |
|---|---|---|---|
| P1 zero allocation | 0 bytes on grouped `match-p`; scan within 1.2× `:native`'s bytes | 0 bytes (DFA and THOMPSON-RUN paths, guard 15); scan 141 B/hit vs `:native` 347–664 — **0.19–0.41×** | **BEAT** |
| P2 grouped scan loses to `:pcre2` | 1.5–3.0×; D10's 1.0× bar not met | scan 1.25–3.8× (the identifier pattern at 3.8×); fn:replace shape 1.2–1.8× | **HELD in direction**, the range wrong at both ends; rule 3 stays |
| P3 spans 19 → 0; groups 0 red at 20,000 | 0 outside the zone | spans 0 (both seeds, C2); groups 0 of 20,000 loose and anchored, 0 in the zone | **HELD** |
| P4 the wild corpus unmoved | fn:replace row within noise | item 13: the corpus's 36 regex calls are all fn:matches, so the row is synthetic; rule 3 stays, so the corpus routes as before; `:pcre2`'s grouped replace 612–768 ns (B′) vs 584–824 (D′) | **HELD by construction** |
| P5 the lexer | 50–150 ns per group-free token; +100–400 per grouped token; 0.7–2.0× a `:pcre2` string loop | 42–79 ns per token; **+550–1,040** per grouped token; **2.5–5× faster** than PCRE2's raw JIT (196–221) and ~7,000× the wrapper (item 10: O(subject) per call) | span **HELD**, capture **EXCEEDED**, comparison **BEAT** |
| P6 the fused lexer fits the budget | < 512 DFA states | 28 states over 518 expressions, 0 clears | **HELD** |

The capture-pass miss (P5) and the date pilot's loss (regex-engine-scope P-N6)
share one cause, the Pike VM's ~60–90 ns per character through the
loop-state closure; the one-pass engine is the booked lever.
