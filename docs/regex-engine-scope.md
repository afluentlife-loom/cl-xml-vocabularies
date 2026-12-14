# A regex engine for Common Lisp, with symbol-named captures — re-scope

<!-- audience: contributor -->

**Re-scoped 2026-09-14 on main at `f4f9284`, read-only.** Supersedes the
FRAME of `docs/pike-vm-scope.md` (D1–D10, Stage B tables); keeps its
mechanisms, pins, baselines and guards. Narrative:
`memory/narrative/pike-vm-captures-2026-09.md` ("Re-scope requested").
David: *"This is shaping up as useful outside of xml-vocabularies.
re-scope to include and take advantage of symbol-named capture groups."*

Everything measured below is from Stage B (cold, `21a20f2`–`f4f9284`);
everything marked UNVERIFIED is a claim this pass did not check. No code
is proposed to move in this arc; §3 says what WOULD move and what it
depends on, so the extraction is a decision with a bill attached.

## 1. What changed, in one paragraph

The C1 observation: addressing capture slots through a per-program TABLE
(group → slot) instead of the brief's `2N-2 / 2N-1` arithmetic makes
names, per-tag bases and shared captures across alternatives additions
to a table the VM never reads — the VM sees slot numbers on marker
states and nothing else. Once the table exists, three things the XPath
dialect cannot express become cheap: a capture NAMED by a symbol (EQ,
per feedback_namespace_identity_by_symbol), one logical capture across
alternatives, and a binding form checked at macroexpansion. None of them
is an XPath feature. So the frame widens from "captures for `:thompson`
inside the XPath engine" to "a linear-time regex engine for CL whose
XPath/XSD dialect is one front end", and the XPath consumers keep exactly
the numbered contract they have today.

## 2. The frame — who would use it, and against what

**Uses.** (a) A LEXER: tagged alternation + maximal munch + captures =
lex/re2c in Lisp, over strings or a byte range, streaming. The repo's own
XPath lexer (`src/parser/lexer.lisp`, `deflexer`, 32 rules) is this shape
built on cl-ppcre with `*allow-named-registers*` and groups `g0..g31` to
learn which rule fired — and carries a comment about a 40,000-character
literal exhausting the control stack until the rule was unrolled.
(b) VALIDATION: XSD pattern facets; the stepper's `:dead` at the earliest
unit. (c) STREAMING/RANGE matching: sockets, mmaps, the scanner's text
runs, without building a string. (d) STRUCTURED TEXT → VALUES: dates,
log lines, identifiers, where a capture names a slot of the value built.
(e) The DEPENDENCY-FREE configuration: where `:pcre2` is absent the
pure-CL fallbacks are super-linear (`:native` 2,156 ms at N=26 on
`^(?:a+)+$` vs 3 µs, docs/lazy-dfa-baseline.md) or crash (cl-ppcre
edicl/cl-ppcre#11, 2014, open: `(cl-ppcre:scan "(?:(?:a*)*)*b(?:c)?" "aa")`
on the installed 2.1.2 = master).

**What it offers that cl-ppcre does not:** O(input × states) time with
no stack growth; incremental matching and a byte-range door; a lazy DFA
on anchored programs; tagged alternation with reach sets ("which
patterns are still possible"); symbol-named captures with a shared
capture across alternatives and macroexpansion-time binding checks; a
maximal-munch lexer entry; no foreign library. Stage B's lexer baseline:
the stepper at 96 / 57 ns per token (18 KB / 1 MB) against raw PCRE2 JIT
with `NO_START_OPTIMIZE` and preallocated match data at 199 / 228.

**Where cl-ppcre stays better, said plainly:** on SHORT GROUPED STRINGS
IN HAND it is the fastest backend measured — `bench-grouped`: `:ppcre`
96–223 ns/scan vs `:pcre2` 223–408, `:native` 228–427, `:thompson`
SPAN-ONLY 339–739; rows will add W-word copies per step (P2 restated
against `:ppcre`). It has backreferences, lookaround, `:filter`
functions, parse-tree synonyms, a stable 20-year API, and every CL
library already speaks it. This engine competes on guarantees, streams,
lexing and names, not on the 10-character benchmark.

## 3. Today's code on the layered architecture — the honest map

Target shape (not a move; a classification):

```
  L3 consumers    fn:matches/replace/tokenize/analyze-string, XSD facet,
                  typed-delivery, XSLT analyze-string, tools, [binding macros]
  L2 front ends   XPath/XSD string syntax (+ tier table) | s-expression
                  patterns (names) | [PCRE-ish string syntax — question]
  L1 adapters     pcre2 | ppcre   (optional; translate the XPath dialect)
  L0 core         AST, capture TABLE, NFA compiler, backtracker,
                  Pike/Thompson, lazy DFA, stepper, tagged fusion,
                  match-result, char-predicate seam
```

| file (lines) | layer | what binds it | what would move / open seam |
|---|---|---|---|
| `ast.lisp` (107) | L0 | `rx-xml-class` (`\i \c`), `rx-char-class-subtracted`, `rx-property` NAME string are XSD-flavoured NODES; `rx-group` index fixnum, no name | either the front end lowers XSD nodes to a generic char-set node, or the core keeps them as nodes with a predicate PROVIDER; `rx-group` gains `name` (defstruct change: cold) |
| `unicode.lisp` (313) | L2 (XSD) | `cl-unicode` (via `cl-ppcre-unicode` in the .asd); XSD block table; XSD `\w` = not P/Z/C; `\d \s \w` shorthands are cl-unicode-backed | belongs with the XPath/XSD dialect; the core needs `(char → bool)` closures only |
| `parser.lisp` (529) | L2 (XPath) | the XPath grammar, `(?:` only, escape whitelist, closed-group backrefs, `+regex-dialect-features+` TIERS (`:xpath-2.0/:xpath-3.0/:maximal`) | stays the XPath front end; `*regex-dialect*` today means spec TIER, not front end (N12) |
| `compiler.lisp` (352) | L0 | calls `char-property-test` / `shorthand-test` / `xml-class-test` / `case-fold-char` from unicode.lisp inside `make-member-test` / `make-literal-test` | the ONE core→dialect edge: a predicate-provider seam (a generic, or the node carries its builder) — measure nothing, it is compile-time |
| `executor.lisp` (217) | L0 | `match-result` (start end groups-by-number), backtracker with `%backtrack-loop-state`, `check-assert` | groups array becomes SLOT-indexed; result vector by number built through the table |
| `thompson.lisp` (1489) | L0 | `compile-tagged-alternation` calls `parse-regex` (a dialect door); protocol methods named `xpath-regex-*` | fuser takes ASTs (or a front-end designator); names are a question (Q6) |
| `api.lisp` (523) | mixed | generics + cache + routing (dialect-neutral logic through a dialect parser); native backend; `regex-group-parents` (AST walk — core); `parse-replacement-parts` / `apply-replacement` = F&O §5.6.4 `$N` syntax and raises **err:FORX0004** — an XPath consumer living in the engine file | replacement parsing is L3 (XPath); the FORX0004 raise is the only spec code inside src/regex (FORX0002 is added in `fn/regex.lisp:compile-pattern`, FORX0003 in `fn/json.lisp` and by plain "matches empty string" errors in the `split` methods) |
| `ppcre-backend.lisp` (171) | L1 | translates the XPath STRING dialect to cl-ppcre | an adapter of the XPath dialect, not of the core; a general adapter would print from the AST |
| `pcre2-ffi.lisp` (609) | L1 | same, to PCRE2 via `cl-pcre2` (local-projects); **uses `cl-ppcre:regex-replace-all` twice** (lines 359, 361, the `[\w]`/`[\W]` rewrite) and **falls back to `:ppcre` on any compile error** (line 523) — the pcre2 adapter depends on cl-ppcre | both are removable (a hand loop; a refusal) if the adapters are to be independent |
| `package.lisp` (50) | — | `:depends-on (cl-ppcre cl-ppcre-unicode cl-pcre2)` on the whole system | the split is by SYSTEM: `…/regex-core` (no deps), `…/regex-xpath` (unicode + parser + adapters), umbrella name kept |

In-repo consumers of the protocol (each keeps its numbered contract):
`src/fn/regex.lisp` (matches/replace/tokenize, `analyze-string-segments`),
`src/fn/json.lisp` (`%analyze-string-match-xml`, nests by
`regex-group-parents`), `src/xsd/facet-compiler.lisp` (`:pattern` wraps
`^(?:…)$`, `match-p`), `src/xpath-stream/typed-delivery.lisp`
(`*lex-machine*` = `compile-tagged-alternation` over `xsd:+lex-patterns+`
— five `^(?:…)$` patterns: integer, decimal, true, false, date, all
group-free), XSLT `compile-analyze-string` (through fn), and five tools.
The XPath `deflexer` is NOT a consumer today — it is cl-ppcre direct.

## 4. Decisions

**N1 — names are symbols; the capture TABLE is core, computed from the
AST.** `(capture-table ast)` is a pure function every front end shares:
walks `rx-group` nodes (syntactic number already on the node, `name` a
symbol or NIL), allocates one SLOT PAIR per distinct name (EQ hash) and
one per unnamed group, and returns `group-slot` (fixnum vector, 1..G),
`slot-name` (symbol or NIL per slot pair) and `name->slot` (alist, EQ).
`nfa->thompson-program`'s `slots` array (D1: fixnum per state, -1 none)
is then a PROJECTION of the table onto marker states — D1's per-epsilon
test is unchanged, only the number written is looked up rather than
computed. *Why symbols:* the codebase's own rule (names compare EQ; the
home package is the identity); a symbol can be a CLOS slot name without a
string→symbol step (N10); and a macro can compare a bound name against
the pattern's names at expansion because both are read symbols (N9).
*Rejected:* strings as names (cl-ppcre's choice: `STRING=` per lookup,
no package identity, and `register-groups-bind` cannot use them — it
binds by POSITION and never sees the names; measured by reading api.lisp
lines 328–372, 481–520).

**N2 — syntactic numbers stay; slots are the runtime identity.** Every
open paren keeps its number 1..G (fn:group `@nr`, `regex-group-parents`,
`$N`, `\N` all read it). Two numbers may map to one slot. A consumer
reading by number sees the shared extent under both numbers — stated,
not hidden. The backreference state carries the SLOT (resolved at
compile time from `\N` or `\k<name>`).

**N3 — duplicate names across alternatives = ONE capture (one slot
pair).** `(?<year>\d{4})-\d\d|\d\d/(?<year>\d{4})` binds `year` whichever
branch matched. Pike VM: rows are per-thread; a thread passes at most
one branch of an alternation, so the two marker sets write the same
slots on disjoint threads — no VM change; the (state, K) closure and the
restore-on-return discipline (D3) already cover a marker visited at two
K values. Backtracker: the same slot, the same save/recurse/restore. When
two same-named groups CAN lie on one path (`(?<n>a)(?<n>b)`, or under
repetition) the later write wins — the same rule as `(a)*` (§5.6.1.3
"only the last substring"). A backreference to a duplicated name
references the shared slot. *This is .NET's semantics (same name = same
group), NOT PCRE2's* `(?J)`/DUPNAMES, where the groups stay distinct and
`pcre2_substring_get_byname` returns the first one that is SET, nor
Perl's `%+` — UNVERIFIED wording for both; open item 2 extracts them
before a docstring cites either. The oracle for our cells is DERIVED from
the numbered pins (§7).

**N4 — repetition, retention, nesting: names change nothing.** Retention
RETAINS (Stage B item 6, unanimous across `:pcre2`/`:ppcre`/`:native`/
Saxon HE 13.0); the zone `(a*)+` stays declared; nesting is syntactic by
number (`regex-group-parents`). A named group is a group.

**N5 — MANDATORY analysis on the AST, for the macros.** A name is
mandatory iff every path through the pattern passes a group carrying it:
`seq` → any child mandatory; `alt` → ALL branches; named group → T for
its own name, else its body; quantifier with min ≥ 1 → body, else NIL.
Exact for this dialect (no lookaround). A binding of a mandatory name can
be declared `string`, an optional one `(or null string)`; the shared-name
form above makes `year` mandatory where `(or $1 $2)` could not be typed.

**N6 — front ends.** (a) The XPath/XSD string dialect keeps NUMBERS and
keeps refusing `(?<` as FORX0002 (parser.lisp line 233). F&O 3.1 has no
named groups: `specs/functions-and-operators-rec31.xml` grepped for
"named group", "named capt", "(?<" — nothing (the XPath-indexed
instrument is `spec-queries`; this negative was confirmed by grep as the
memory rule asks). **No 4.0 draft is in `specs/`** — whether XPath/F&O
4.0 adds named captures is open item 1; if it does, the tier table
`+regex-dialect-features+` is exactly where a `:named-groups :since
:xpath-4.0` row goes, and that table already exists. (b) The
S-EXPRESSION front end is the home of names: patterns as data,
cl-ppcre-parse-tree-SHAPED (`:sequence :alternation :register
:greedy-repetition …`) so a cl-ppcre user reads them at sight, with
`(:named-register NAME tree)` taking a SYMBOL where cl-ppcre takes a
string, plus `(:class …)`/`(:property …)` forms the XSD dialect needs.
Whether COMPATIBILITY (a cl-ppcre parse tree runs unchanged on the shared
subset) is a goal is Q5; the subset must be ENUMERATED before it is
promised (open item 8). (c) A PCRE-ish STRING syntax with `(?<name>…)`
is a question (Q4): it needs an interning policy for the name text —
options: intern in a `:name-package` argument (default KEYWORD: EQ,
simple, no namespace identity); accept `pkg::name` spellings; or refuse
strings and route through (b). Recommendation: (b) first; (c) only if a
consumer asks, with KEYWORD default and qualified spellings accepted.

**N7 — tagged fusion: (tag, name) keys, and slots OVERLAP across tags.**
D8's "per-tag slot base" is replaced by one table per tag whose slots
start at 0: two tags are never on one thread's path (branches of the
top-level split are disjoint from the root), so their slots can share
row positions. Row width W = 2 × MAX over tags, not 2 × SUM; the capture
pass cost (∝ W) is then independent of token count (P-N2). Lookup is
`(tag . name)` → slot, or per-tag `name->slot`. The same overlap is
available INSIDE one pattern for alternation branches (slot colouring by
path-disjointness) — deferred until a number asks.

**N8 — result representation.** `match-result` keeps `groups` BY NUMBER
(the shape guards 11/18 and both XPath consumers read) and gains a
reference to the compiled object's table so `(capture m 'year)` needs
only the result; a defstruct change (cold), every backend constructs it.
The lexer entry returns `(values tag end-chars end-bytes row)` per
David's item 9 decision (both offsets); `row` is slot-indexed and read
through the tag's table. No allocation beyond today's `(1+ G)` vector on
a hit; `match-p` and the lexer's group-free tokens allocate nothing (P1).

**N9 — binding macros, checked at macroexpansion.**
`(with-captures ((year #'parse-integer) month (day :extent)) (PATTERN
STRING &key start end) …)` — like `register-groups-bind` but BY NAME
(order irrelevant), with conversion functions per binding and `:extent`
to bind the `(start . end)` pair instead of a substring. `do-captures`
over scan-all. `lex-case` over a tagged machine: `(:num (int frac) …)
(:id (name) …)`. When PATTERN is a literal (a constant form — string or
quoted s-expression; `constantp`), the macro parses at expansion, checks
every bound name exists (error naming the pattern's names), declares
types from N5, and resolves each name to a slot index so the expansion
reads `(aref row K)` — ZERO per-match cost (P-N1). When PATTERN is not a
literal the expansion resolves names at first call through
`name->slot` (an EQ alist) and caches per compiled object — cost per
BINDING SITE, not per match. Parsing at expansion is safe: both parsers
are pure; NOT `#.` (the code-DOM and source-map read this file — the
`rule-regex` note in lexer.lisp). Hygiene per the cl-macros skill;
`load-time-value` for the compiled object where the pattern is constant.

**N10 — capture → CLOS slot: the XSD pilot.** `+lex-pattern-date+`
restated in the s-expression front end with names `year month day tz`
that ARE the slot names of the date value's class (design_xsd_via_clos_mop:
schema slots are symbols in the vocabulary package; `sb-mop:slot-definition-name`
compares EQ). `(read-from-captures class pattern string)` builds the
instance from the row with per-slot readers (digit accumulation over the
extent — no substring). The XPath-dialect string in
`lexical-patterns.lisp` STAYS as the differential's other statement of
the same lexical space, which is that file's declared discipline. Value:
one statement of the lexical grammar that both classifies and reads;
whether it is FASTER than `bytes->atomic` → `dt:parse-date` is P-N6, and
the baseline is measured first (open item 5).

**N11 — the VM stays name-blind; D2–D4 stand.** Rows on list entries in
a preallocated pool, restore-on-return in the closure, copy at emission,
dedup and cut unchanged. D1 is amended (table projection, N1); D5 is
superseded (shipped as `compile-unbounded-loop`, (state, K)); D6–D10 stand.

**N12 — naming collision, surfaced now.** `*regex-dialect*` today is the
XPath spec TIER. This brief uses "front end" for XPath-string /
s-expression / PCRE-ish and "tier" for the existing table; if the tier
variable is renamed (`*regex-spec-level*`), it is a one-line export
change with two readers (parser.lisp, its guard) — Q7.

## 5. What stays internal to xml-vocabularies

The XPath tier table and its 38-case measurement; FORX0001–4 and their
raise sites; `$N` replacement parsing (moves OUT of api.lisp into the fn
layer if the split happens — today it is the one spec code in src/regex);
the analyze-string XML writer and its nesting rule; the XSD facet wrapper;
typed-delivery's demand tables; `:auto` routing's PCRE2-present rule
(D10 — a property of this engine's defaults, not of the library);
Saxon/PCRE2 arbitration as the oracle discipline.

## 6. Staging, revised

- **A′** — this brief, reviewed. Decisions in §11 taken by David.
- **B′** — the remaining Stage B half plus the NAMED cells: capture-cell
  guard (pins from items 6/7/14, RESTORE, REC) written to read today's
  empty vector as red; duplicate-name cells with DERIVED expectations
  (§7); the `dt:parse-date` / `bytes->atomic` date baseline (item 5);
  the deflexer rule census (item 12); open items 1–4 extracted.
- **C0 (new, first)** — the capture TABLE: `capture-table` over the AST,
  `rx-group` `name` slot, `slots` on the program projected from it, the
  backtracker's groups array slot-indexed with the numbered vector built
  through the table, `\N` resolved to a slot at compile time. Numbered
  behaviour identical by construction; guards 11/18 green cold; a mutant
  that maps group 2 to slot 1 must turn the RESTORE cell red.
- **C1** — rows in `tsim`, the closure's save/recurse/restore, scan /
  scan-all returning the vector (D2–D4), addressed by slot. Guards
  11/15/17 extended as the brief says; falsification pass.
- **C2** — DONE (`03210df`, `d07e9fc`); nothing to do.
- **C3** — the DFA longest-prefix walk, the exact-span capture run, the
  lexer door over `(buffer, start, end)` with both offsets; per-tag
  tables with overlapped slots (N7); lexer cells; P5/P6, P-N2.
- **C4** — D10's configuration-aware routing and guard 18's rewrite; the
  dependency-free build exercised cold with `:pcre2` absent.
- **C5 (new)** — the s-expression front end: an enumerated form table
  (mapped / refused / mapped-with-difference), names as symbols, a
  differential against cl-ppcre on the shared subset with known-bad
  controls (P-N5).
- **C6 (new)** — `with-captures` / `do-captures` / `lex-case`; N5 on the
  AST; the misnamed-binding mutant set (P-N4).
- **C7 (new, pilot)** — xs:date by named captures → slots, arbitrated by
  the existing typed-delivery differential; P-N6 judged.
- **C8 (candidate, not committed)** — the XPath `deflexer` on the
  engine's own lexer: 32 rules, PCRE-dialect strings (`\s*` padding,
  `\d`), a first-match-in-declaration-order contract (cl-ppcre's, not
  maximal munch — the census in item 12 says whether the two agree on
  the corpus). Payoff: no cl-ppcre in the XPath parser, no stack hazard.
  A benchmark decides; the parser's own tests are the guard.
- **D′ (packaging)** — the system split (`…/regex-core` with no
  `:depends-on`; `…/regex-xpath`; umbrella name kept; the two cl-ppcre
  calls in pcre2-ffi replaced; the `:ppcre` fallback made a refusal or
  kept behind the adapter) — ONLY after Q1–Q3 are answered. A drift guard
  asserts the load graph: `(asdf:load-system :…/regex-core)` pulls
  neither cl-ppcre nor cl-pcre2 (the same load-graph check
  backlog_dependency_free_core wants for cxml-stp).
- **E** — verdict: predictions judged, the narrative closed, the brief
  amended.

**Model recommendations** (feedback_model_selection_and_narration, this
ladder's record): **B′ SONNET** (harness mechanics; cells designed here).
**C0 OPUS** — an index-space change through both executors, the shape
that hid `(?:cb)?bd` behind four guards. **C1 OPUS**, as before. **C3**
Sonnet for the walk, Opus for the exact-span run and the overlapped
tables. **C4 OPUS**. **C5 SONNET** with the form table fixed first by
whoever reviews A′ — mechanical mapping, differential-judged; the
failure mode is a silently narrowed subset, which the enumerated table
prevents. **C6 OPUS** — macro hygiene plus expansion-time analysis; the
cl-macros skill applies. **C7 SONNET** after C6. **C8** Opus if taken
(the parser's token contract). **D′ SONNET**. **E FABLE.**

## 7. Verification design

**Known-bad cells first**, each tied to its mechanism (expected values
are Stage B's pins; NAMED cells derive theirs):
- TABLE (C0): `(a)(b)` on "ab" with a mutant table `group-slot = #(- 1 1)`
  → group 2 reads (0 1) — red. `(?<n>a)|(?<n>b)` on "b" → `n` = (0 1),
  numbered groups 1 NIL, 2 (0 1) — the shared slot equals the
  PARTICIPATING numbered group's extent: the expectation is COMPUTED from
  the numbered `:pcre2` pin of the same pattern with names stripped, not
  written by hand (feedback_oracle_encoding_from_data). One-path
  duplicates `(?<n>a)(?<n>b)` on "ab" → `n` = (1 2), the LATER write.
- RESTORE / PRIORITY / LOOP-BACK / SLOT / REC / RETENTION / ZONE / LEXER
  — unchanged from the brief, now on both numbered and named spellings.
- MANDATORY (N5): a 12-cell table of patterns × names → T/NIL, with the
  shared-name alternation T and a single-branch name NIL; a mutant that
  treats `alt` as ANY (not ALL) turns two cells red.
- MACRO (N9): 30 mutants (misspelled, removed, extra name; optional name
  declared required) — each must fail AT EXPANSION with the pattern's
  names in the message; the non-literal fallback fails the same 30 at
  first call. Falsification: remove the check, observe 30 runtime
  wrong-substring results instead.
- OVERLAP (N7): a two-tag machine whose tags carry 3 and 1 groups; W must
  be 6, not 8; a mutant that sums must still answer correctly (it is only
  wider) — so the CELL is the width, read from the program.

**Differentials**, seeded, cold, with controls that must read red before
any agreement counts: the group-vector differential (brief P3) on
numbered patterns; a NAME-STRIPPING differential — every generated
pattern gets random symbol names on 30–50% of groups, with duplicates
across alternation branches allowed, and the named result must equal the
function of the numbered result the table defines, 20,000 cells; the
cl-ppcre parse-tree differential for C5 (P-N5), `#11` crashes counted
under `storage-condition` and excluded, nullable-zone cells classified.

**Guards.** 11: group-vector column plus a named column derived from it.
15: `match-p` on a NAMED grouped `^…$` pattern reads 0 bytes; `scan`
named vs unnamed twin equal bytes. 17: the hammer asserts named VALUES
through `with-captures` on a shared compiled object. 18: `$1` rows as
before; names never reach `:auto` (the XPath dialect has none). New: the
capture-table guard (C0 cells), the macro guard (expansion errors as
data — `(handler-case (macroexpand …) (error (c) …))`), the load-graph
guard (D′). **Cold throughout** (`tsim`, `match-result`, `rx-group` all
change layout; the MCP image holds the pre-`3dabe32` layout already).
Cheap checks before any gate: citation-targets, cc-ratchet,
discipline-guards; per-suite diff; landing on `fail 0` only.

## 8. Pre-registered predictions

1. **Names cost zero per match.** Guard 15: 0 bytes on the named grouped
   `match-p`; `scan` on `^(?<y>[0-9]{4})-(?<m>[0-9]{2})-(?<d>[0-9]{2})$`
   within 1.02× the unnamed twin's time and equal bytes, best-of-5 cold.
   FALSIFIED IF the named program's `slots` array, row width, or closure
   differs from the twin's — it must not; the mechanism is that names
   die at compile time, and the number tests it.
2. **W = max, not sum.** The 12-token XPath lexer with groups on its
   numeric tokens interns a row width equal to 2 × the largest single
   token's group count; the capture pass per grouped token stays in
   P5's 100–400 ns and does NOT grow when a 13th grouped token is added.
3. **The derived-oracle differential reads 0 red** outside the declared
   zone at 20,000; a residue names a shape N3 did not trace (a
   same-named group on one path with an empty iteration is the candidate).
4. **30/30 misnamed bindings fail at expansion**, 0 reach runtime.
5. **The s-expression front end agrees with cl-ppcre** on the enumerated
   subset: 0 disagreements at 20,000 trees outside #11 crashes and the
   nullable zone; a deliberately different-mapped form reads red.
6. **The xs:date pilot is 0.6–1.2× the current `bytes->atomic` date
   path** — stated as a RANGE THAT MAY LOSE: the current path is a
   string build + `dt:parse-date`; the capture path is a Pike pass over
   10 characters with 4 groups plus per-slot digit accumulation. The
   value claimed is one grammar statement, not speed; a loss above 1.5×
   would keep the pilot off the fast path and leave it as the second
   statement in the differential.

**What would change the plan:** P1 failing (names are not free) → names
resolve through a side table at result time only, never in the program;
P2 failing (overlap unsafe: a thread crossing two tags) → per-tag bases
as D8 wrote them; P5 failing on a form cl-ppcre users depend on →
compatibility becomes "shaped like", stated; a 4.0 draft with named
groups (item 1) → the XPath front end grows the tier row and the
numbered/named contract is reconciled with the spec's, not ours.

## 9. Open items — measure or extract before build

1. XPath/F&O 4.0 drafts (not in `specs/`): do they add named capture
   groups or change `fn:analyze-string`'s `fn:group`? Fetch the qt4cg
   draft into `specs/retrieved/` and ask by XPath, not memory.
2. PCRE2 DUPNAMES: pcre2api(3) on `pcre2_substring_get_byname` with
   duplicate names — verbatim; Perl `perlre` on `%+` with duplicates;
   .NET's same-name rule. The N3 docstring cites, never paraphrases.
3. cl-ppcre: what a `:back-reference` to a DUPLICATED name matches —
   read `convert.lisp` around the `:back-reference` conversion before
   claiming (this pass read only the register-names return, ~line 876).
4. cl-pcre2 (local-projects): no name table is exposed (`api.lisp`
   grep for "name": none). Confirm by reading, and confirm the design
   needs none (names resolve on our side; the adapter sees numbers).
5. Baseline `bytes->atomic` on dates and `dt:parse-date` alone, ns per
   value, best-of-5 cold — before C7.
6. The overlap safety condition stated as a program property and
   checked at fusion time (no state reachable from two tags' branches
   other than through the root) — a compile-time assertion, cheap.
7. `rx-group` `name` slot vs a side table from the parser: the node is
   the natural home; confirm nothing serialises `rx-*` structs.
8. Enumerate cl-ppcre's parse-tree forms (docs/index.html lists them:
   `:sequence :group :alternation :branch :positive/negative-lookahead
   /lookbehind :greedy/non-greedy-repetition :register :named-register
   :back-reference :regex :char-class :inverted-char-class :range
   :property :inverted-property :flags :standalone :filter :void :everything
   :word-boundary … :start-anchor :end-anchor :modeless-*`) and classify
   each BEFORE C5 — the list is from the doc's headings, unread in full.
9. `cg:callers` over `xpath-regex-*` and `compile-tagged-alternation`
   in a fresh image for the alias plan (this pass counted by file: 4 src
   consumers + 5 tools).
10. The `deflexer` census: which of the 32 rules use constructs outside
    the XPath dialect, and whether first-match order and maximal munch
    agree on the real-workload corpus (the lexer harness already lexes
    it; add the deflexer as a column with its own token sequence).
11. Whether `case-fold-char`'s home and the three predicate builders can
    sit behind ONE generic (`char-set-predicate node`) without a
    measurable compile-time cost — a count of call sites, then a probe.
12. XSD's own named model groups (`specs/xmlschema11-1-rec.xml` matched
    "named") are unrelated to captures — recorded so the grep hit is not
    re-investigated.

## 10. Out of scope

Backreferences in the Pike VM (refused at compile time, unchanged);
lookaround; `:filter` functions; POSIX leftmost-longest; byte-level
automata; captures in the stepper (D9); groups for every tag at once;
changing any numbered XPath answer; a full PCRE-compatible string
dialect; moving files in this arc; the library's name, repository,
licence and API promises (§11); relaxing routing rule 3 with `:pcre2`
present (D10, pre-registered against).

## 11. Questions for David

1. **Name.** The library needs one before a package or a system carries
   it; candidates are yours. (The codebase's convention would make the
   namespace package a URI and the implementation package a name.)
2. **Repository and timing.** (a) split systems IN this repo first
   (`…/regex-core`, `…/regex-xpath`), extract later — recommended: the
   load-graph guard and the gate keep proving separability while the
   consumers stay in reach; (b) extract now to a sibling repo with the
   XPath dialect depending back; (c) stay put, publish nothing yet.
3. **Licence.** The .asd says MIT for `cl-xml-vocabularies/regex`; is
   MIT the public licence, and does the XSD block table / cl-unicode
   edge affect it? (Not checked.)
4. **First-class front ends.** XPath/XSD string (yes, the conformance
   surface) and s-expression (yes, the home of names) are the
   recommendation; a PCRE-ish `(?<name>…)` string syntax only on demand.
   Agree?
5. **cl-ppcre parse-tree COMPATIBILITY** as a goal (a cl-ppcre tree runs
   unchanged on the shared subset, differential-judged) versus
   "shaped like" (familiar spelling, no promise)? Recommendation:
   compatibility on the enumerated subset, refusals loud, names the one
   deliberate difference (symbols).
6. **API stability.** Rename the protocol generics to neutral names with
   `xpath-regex-*` kept as aliases in this repo? Which of `match-result`'s
   layout, the capture table, the lexer's `(values …)` shape and the
   tagged queries are promised? Recommendation: promise the macros and
   the numbered/named result readers; keep structs unexported.
7. **Symbol policy for names.** Symbols only (s-expression front end),
   with string-syntax names interned into KEYWORD by default and
   `pkg::name` accepted — or refuse string names entirely? And rename
   `*regex-dialect*` (the tier) to make room for "front end"?
8. **Duplicate-name semantics.** Shared slot (.NET; one binding, N3) is
   the recommendation and the semantic gain you named; PCRE's
   first-set-wins is the alternative. Confirm.
9. **The XPath `deflexer` (C8)**: in scope as the second in-repo consumer
   after xs:date, or left to a later arc?
10. **Public conformance artefact.** Should the seeded differentials and
    the pinned cells ship as the library's own test suite (the same
    move as the XLink conformance suite carrying influence)?

## 12. If this runs long

Cut, in order: §3's per-file table to a six-line list (keep the two
cl-ppcre edges and the FORX0004 finding); §7's guard paragraph (the
brief's own carries over); §9 items 11–12; §11 items 9–10. Keep every
decision, every prediction with its falsifier, and the derived-oracle
rule — those are what the build reads.

---

## Decisions taken (David, 2026-09-14)

| § 11 | question | answer |
|---|---|---|
| Q2 | repository and timing | **Split systems in this repo** (dependency-free core, XPath dialect, adapters) with the load-graph guard; extract later. |
| Q4 | first-class front ends | **XPath/XSD string + s-expression.** A PCRE-style `(?<name>…)` string syntax only on demand. |
| Q5 | cl-ppcre parse trees | **Compatible on an enumerated subset**, differential-judged against cl-ppcre; other forms refused loudly; symbols for names the one deliberate difference. |
| Q8 | duplicate names | **One shared capture** (N3, .NET's rule). |
| Q1 | name | **`heddle`** (David, 2026-09-15, from the §E menu). In-repo system names unchanged until extraction. |
| Q9 | the XPath `deflexer` | **Ported** (C8, David "start C8" 2026-09-15): the 36 rules are one heddle tagged machine, token extents not captures; results in the C8 section at the end. |

Still open: Q3 licence, Q6 API promises, Q7 string-name symbol policy and
the `*regex-dialect*` rename, Q10 public conformance artefact.

---

# Stage B′ — results (2026-09-15)

## Guards, before any capture row exists

- **Guard 42** (`*capture-cells*`, ten cells: retention, priority, the 5.6.1.3
  zone, restore, the 5.6.4 example, last iteration, nesting, optional group
  present/absent, unset): pinned on `:pcre2`, `:ppcre`, `:native`, which agree
  on all ten (`:native` now answers the zone cell — a side effect of
  `d07e9fc`); `:thompson`'s empty group vector pinned as a STATED GAP naming
  the right answer, which C1 flips deliberately. Control with two wrong pins:
  6 red.
- **Guard 43** (`derive-named-captures`, `*named-capture-cells*`, eleven
  cells): the named-capture ORACLE, before names exist — each name's value
  derived from a numbered backend's groups under N3 (shared capture, later
  write wins: on one path the group ending last, the enclosing group at an
  equal end), checked on all three numbered backends. Mutant rules: first
  write wins 6 red; inner group at a tie 3 red (both needed a cell the first
  table lacked — `(?:(a)|(b))+` on "ab" and `(a(b))` — added). When names land,
  the engine's named answer is judged against this derivation.

## §9 items 1–4 — extracted (sources verbatim in the narrative)

1. **XPath/F&O 4.0 ADDS NAMED GROUPS** (W3C Editor's Draft, 9 September 2026,
   §6.1 "Changes in 4.0"): "Capturing groups can be named, using (?<name>…),
   and a named group can be referenced within the pattern by \k<name>." And
   **forbids duplicates**: "Within a single regular expression, the same name
   must not be used for more than one capturing group" — invalid,
   err:FORX0002. Appendix D.1: `group-type` gains `name` (`xs:NCName`,
   optional); a new `lookahead-group` element (`nr`, `name`, `value`,
   `position`). 4.0 also adds lookahead/lookbehind and comments. §10's
   "lookaround (XPath's dialect has none)" is true of 3.1 only.
2. **Duplicate names elsewhere:** PCRE2 10.47 (`(?J)`/DUPNAMES): `\k<name>`
   and `pcre2_substring_get_byname` use "the first one that is set"; Perl
   5.34: `%+` and `\k<name>` resolve to the leftmost defined group; .NET: "the
   value of the Group object is determined by the last successful capture" —
   N3 and guard 43's derivation are .NET's rule.
3. **cl-ppcre 2.1.2:** duplicate `:named-register` names accepted without a
   check; `register-groups-bind` binds by position and never reads names; a
   `:back-reference` to a duplicated name becomes an alternation of the
   same-named registers, most recently declared FIRST (convert.lisp
   623–670) — neither PCRE2's nor Perl's order.
4. **cl-pcre2:** no name table, no by-name access, no `pcre2_pattern_info`
   binding; exports are numeric. Names resolve on our side, as N1 assumed.

**What item 1 changes.** Nothing in N3 for the library's s-expression front
end (David's decision stands: a shared capture). The XPath string front end
now has TWO tiers: 3.1 refuses `(?<` (as today, FORX0002); a 4.0 tier accepts
names, refuses a duplicate name (FORX0002), writes `fn:group/@name`, and
treats a name as an NCName. That is a row in `+regex-dialect-features+`, and
the capture table is the same object under both front ends — the XPath front
end's only extra is the uniqueness check. New QUESTIONS (below) for the
interning of NCName group names and for 4.0 lookaround, which the linear core
cannot run (a Pike VM has no lookaround; RE2's reasons apply).

## Item 10 — the deflexer census

`xpath2-lexer` (src/parser/lexer.lisp) has **36 rules**, not 32. The XPath regex
dialect accepts **34** of their padded regexes; `\@` and `\,` are refused (not
escapes XPath has — each a one-character rewrite). Over the real-workload
corpus (518 expressions, **6,148 tokens**), cl-ppcre's first match in
declaration order equals maximal munch over the same 36 rules at **every**
token: 0 disagreements. So C8 could replace the deflexer's contract with the
lexer entry's maximal munch without changing a token on this corpus. Not
checked: `\d`/`\s` differ between cl-ppcre (ASCII by default) and the XPath
dialect (Unicode categories) — a differential over non-ASCII names and digits
is the gate for C8.

## Item 5 — the xs:date baseline, before C7

Cold, best-of-5 × 20,000, all paths agreeing on all five values:

| value | `dt:parse-date` | `string->atomic "xs:date"` | `bytes->atomic "xs:date"` |
|---|---|---|---|
| 2026-09-15 | 95.5 ns | 104.3 | 277.2 |
| 1999-12-31Z | 94.3 | 108.3 | 305.8 |
| 2000-02-29+05:30 | 163.3 | 177.2 | 445.1 |
| -0044-03-15 | 97.5 | 110.7 | 310.6 |
| 2024-01-01-12:00 | 165.2 | 166.8 | 441.6 |

Bytes consed per call: `parse-date` 46, `bytes->atomic` 124 (tier 2 builds a
string, classifies it with the tagged machine, then parses it). P-N6's pilot is
judged against the `bytes->atomic` column — the path a capture pass would
replace.

## New questions for David

11. **XPath 4.0 group names as symbols.** An NCName group name from a 4.0
    pattern string needs a home package: KEYWORD, the no-namespace package the
    engine already uses for unprefixed names, or a per-pattern package?
12. **4.0 lookaround.** In scope for the XPath 4.0 tier (routed to the
    backtracker / PCRE2, never to the linear core, stated in routing), or
    deferred until the 4.0 regex tier is its own arc?

**Decisions on 11–12 (David, 2026-09-15).** 11: an XPath 4.0 group name
(an NCName) is interned in the **no-namespace package** the engine already
uses for unprefixed names — the same EQ identity as every other no-namespace
XPath name. 12: **lookaround is deferred** to its own XPath 4.0 regex tier arc
(named groups in the string dialect, lookahead/lookbehind, comments), where
lookaround routes to the backtracker or PCRE2 and never to the linear core.
This arc stays on captures and names; neither decision blocks C0.

---

# Stage C3 — results (2026-09-15)

## What was built

`lex-token (compiled string &key start end captures)` → `(values tag end groups)`
and `lex-token-range (compiled octets start end &key captures)` →
`(values tag byte-end char-length groups)`, on a tagged machine or a plain
`:thompson` regex (tag `T`). The contract, as the section header in
`thompson.lisp` states it:
- `[start, end)` is the token's whole input: `^` holds at START, `$` only at END.
- The end is the longest accepting position; the tag is the first-declared
  pattern accepting there; an empty token is an answer.
- Groups come from a Pike run over exactly the token, seeded at the chosen
  tag's own branch. Its run length makes `$` mean END, not the token's end.
  An accept before the token end is ignored, never a cut.
- Multiline regexes are refused.

Supporting changes:
- **Per-tag capture tables.** Each fragment's states are claimed at compile
  time; a state claimed by two tags is refused (open item 6).
- **Shared row layout.** Row width is the largest group count plus twice the
  largest slot count across tags (N7).
- **Close markers.** A per-state `close-base` gives each close's slot cell.
- **Branch starts.** `tag-starts` records where each tag's branch begins.
- **Scan on a tagged machine.** A tagged machine's ordinary `scan` carries no
  rows.
- **Span pass.** One DFA walk per token over characters or UTF-8 bytes (one
  character decoded per step), plus an NFA walk under `*dfa-enabled*` NIL
  (guard 14's contract).

## Verification

- **Guard 45** (36 checks, each run on both span paths).
  - Nine mutants each turn it red: cut on an early accept; highest tag wins
    a tie; string groups not offset; `$` as the token end (string, and
    range); byte end computed from characters; first accept instead of
    longest (DFA and NFA walks); a shared state not refused.
- **Guard 15:** `lex-token` and `lex-token-range` without captures cons 0
  bytes. It caught 16 bytes per call on the range entry. `check-type` may
  assign its argument, the NFA closure captured it, and SBCL boxed it.
- **Guard 17:** a `lex-token-range` hammer on one shared machine checks group
  values.
- **Seeded differential:** random 1–3-tag tables, string and range entries,
  DFA and NFA walks.
  - Oracle: the longest `e` with `^(?:P)$` matching the lexeme; groups from
    `:pcre2` on the lexeme.
  - 20,000 ASCII cells and 20,000 with a two-byte character: 0 wrong out of
    19,992 and 19,996 judged.
  - Known-bad controls all red: first-match end, highest tag, cut on early
    accept, no offset (string only), byte end from characters (range DFA
    only).
  - Oracle findings:
    - cl-pcre2 on an empty subject drops every group, even `(0 . 0)`, so
      `:ppcre` judges empty lexemes.
    - cl-ppcre#11 overflowed the stack on 12 cells in the two 20,000-cell
      runs, counted unjudgeable.
- **C1 group differential** re-run: 0 wrong, loose and anchored.

## Predictions judged

| | prediction | result |
|---|---|---|
| P5 span | 50–150 ns per group-free token | **Holds.** 77–79 ns at 18 KB, 42 ns at 1 MB. The stepper is 92–94 / 56–62, PCRE2 raw JIT 196–204 / 215–221. The range entry equals the string entry. |
| P5 captures | +100–400 ns per grouped token | **Exceeded.** About 550 ns (integer) to 1,040 ns (`$var:name`); corpus mean ≈ 700–830 ns (5.0 chars). The first cut seeded at the fused root (2,565 ns per integer). The residue is the Pike VM's per-character loop closure: `thompson-run` on `^[0-9]+` over 5 chars is 298 ns group-free and 497 ns grouped. |
| P-N2 | capture cost does not grow with a 13th grouped token | **Holds.** A 13th tag with no more groups than the widest leaves the row width at 12 and cost within 1.5%. A 5-group tag widens it to 15 and costs +3%: cost follows the widest tag, not the count. |
| N7 width cell | 3 and 1 groups → 6, not 8 | Restated for C0's layout (pending starts + slot pairs): **9 overlapped vs 12 summed**, pinned in guard 45. |

---

# Stage C4 — results (2026-09-15)

## The configuration was real, and silent

cl-pcre2 opens libpcre2 lazily, and the `:pcre2` backend compiles with `:ppcre`
on any compile error. In a cold image whose libpcre2 cannot be found,
`*auto-fallback-backend*` still read `:pcre2` and `(a)(b)` compiled to a
`COMPILED-PPCRE-REGEX`: every pattern `:auto` did not route ran on cl-ppcre
(edicl/cl-ppcre#11), with nothing to say so.

## What was built

- **`pcre2-library-available-p`** (exported) tries the load once. The
  `*auto-fallback-backend*` default is `:pcre2` when it succeeds, `:native`
  otherwise.
- **`regex-routing-info` has two tables, keyed on the fallback.**
  - In both: `:backreferences` goes to the fallback. `:expansion` sends a
    pattern whose NFA would unroll past `+nfa-state-limit+` to an engine
    that counts: `:pcre2`, or `:ppcre` without it.
  - With `:pcre2` as fallback, otherwise unchanged. `:capture-groups` is
    now a *performance* rule: D10's bar was not met. `:thompson` on the
    `^…$` grouped `fn:replace` shape runs 1.05–1.93× `:pcre2`.
  - With a backtracking fallback: `:capture-zone` goes to the fallback. It
    covers a capturing group F&O 3.1 §5.6.1.3 leaves implementation-dependent
    (`ast-capture-zone-p`: repetition nested in repetition, or a body that
    can match empty). Everything else is `:linear-time` → `:thompson`:
    grouped, unanchored or multiline.
- **The compile cache key** now includes the fallback under `:auto`.
- **Oversized patterns** are refused by both NFA compilers and tagged fusion
  (`check-nfa-size`), with a message naming the engines that count, instead
  of exhausting the heap.

## Defects found, each hidden behind `:pcre2` until now

| # | defect | found by |
|---|---|---|
| 1 | `:thompson` `replace-all` parsed `$N` against 0 groups (`[$1]` → `[]`); a C1 omission | guard 18 parity, backtracking table |
| 2 | the compile cache ignored the fallback | guard 18 parity, second table |
| 3 | counted repetition unrolled into billions of NFA states: QT3 cbcl-matches-038 `a{2147483647}` exhausted a 3 GB heap; also reachable under the `:pcre2` table as `^(?:a{2147483647})$` | the no-PCRE2 conformance run |
| 4 | `compile-ast` returned a raw AST node for a one-child sequence (only the `q` flag builds one) | QT3 fn-replace-34/49–53, fn-tokenize-31 |
| 5 | `:native` compared backreferences exactly under `i` | QT3 K2-MatchesFunc-17, cbcl-matches-050 |
| 6 | multiline `^` matched after a newline that ends the input (both NFA engines) | QT3 fn-matches-26 |
| 7 | the pure-CL block lookup kept hyphens in the key; PCRE2's drops space, `_` and `-` | XSLT 3.0 regex-syntax-0291/0295 |

## Verification

- **Guard 18, rewritten** (41 checks).
  - Parity against the fallback in both tables, each bound explicitly, on
    match-p, `$0` and `$1` replace, split, and scan's group vector.
  - Per-table invariants with their reason keywords, the zone predicate's
    12 cells, and engine cells for defects 4–7.
  - 13 mutants each turn it red: nine on routing and four on the engine
    fixes. The compile refusal is not mutated: without it the guard's own
    `a{2147483647}` compile would exhaust the heap rather than read red.
- **The conformance surface in two cold images, one without libpcre2.**
  - Coverage: QT3 fn/matches, matches.re, replace, tokenize, analyze-string;
    XSLT 3.0 regex, regex-syntax, regex-classes; 2,402 case lines each.
  - After the fixes the images differ on one case: `re00994`
    `(((((((((((.)))))))))))\119`. It passes without PCRE2 and fails with
    it, a `:pcre2` translation defect.
  - The image with PCRE2 also gained two matches.re passes (998 → 1000).
- **Re-runs:** the C1 group differential and the C3 lexer differential are
  still 0 wrong; backend benchmarks are within noise.

## Open, not C4's

- The `:pcre2` backend's silent `:ppcre` fallback: D′ is to make it a refusal.
- `re00994` in the `:pcre2` translation.

---

# Stage C5 — results (2026-09-15)

## The front end

`compile-sexp-regex (tree &key backend case-insensitive-mode multi-line-mode
single-line-mode)` and `parse-sexp-regex` (src/regex/sexp.lisp) accept a
cl-ppcre parse tree. They compile it on `:thompson`, or on `:native` when it
has a back-reference. The result answers the ordinary protocol and
`match-capture` by symbol. A refused form signals `sexp-regex-refused`,
naming the form and the reason.

**The semantics are cl-ppcre 2.1.2's, read from its source** (convert.lisp,
closures.lisp, util.lisp, repetition-closures.lisp), not the XPath dialect's.
Where the two differ, the front end builds cl-ppcre's character test itself
(`rx-char-predicate`, the char-predicate seam of §3) or cl-ppcre's anchor
kind (`%check-ppcre-assert`).

## The form table

| form | status | cl-ppcre semantics reproduced |
|---|---|---|
| string, character | mapped | literal; under the case flag `char-equal` |
| `:sequence`, `:group`, `:alternation` | mapped | leftmost-first; modes scoped by `:group` and `:register` only (they leak across `:sequence` and `:alternation`) |
| `:register` | mapped | numbered in open order; modes local to the body |
| `:greedy-repetition`, `:non-greedy-repetition` | mapped | an iteration that matched empty moves on (PCRE's rule, as `:loop-back`) |
| `:everything` | mapped | any character but `#\Newline` (XPath's dot also refuses `#\Return`); all under single-line |
| `:digit-class`, `:word-char-class`, `:whitespace-char-class` and `:non-*` | mapped | ASCII `0-9` (not `\p{Nd}`); `alphanumericp` or `_`; exactly Space Tab Linefeed Return Page |
| `:char-class`, `:inverted-char-class` with characters, `(:range a b)`, class keywords | mapped | under the case flag each item is tried on `char-downcase` and, when `both-case-p`, `char-upcase` |
| `:start-anchor` | mapped | the start; multiline also after any `#\Newline`, a trailing one included (XPath's `^` is not) |
| `:end-anchor` | mapped | the end or a final `#\Newline`; multiline the end or any `#\Newline` |
| `:modeless-start-anchor`, `:modeless-end-anchor`, `:modeless-end-anchor-no-newline` | mapped | `\A`, `\Z`, `\z` |
| `:word-boundary`, `:non-word-boundary` | mapped | word characters as above |
| `:void`, the six mode keywords, `(:flags …)` | mapped | as cl-ppcre's flag list |
| `(:back-reference n)` | mapped | case per the flag at that point, `char-equal` |
| `(:named-register name …)`, `(:back-reference name)` | **mapped with a difference** | NAME is a non-keyword **symbol**, compared EQ (N1); a string is refused (Q7). Registers sharing a name are **one capture** (N3), where cl-ppcre keeps them distinct |
| `:positive-lookahead`, `:negative-lookahead`, `:positive-lookbehind`, `:negative-lookbehind`, `:branch`, `:standalone`, `:filter`, `:regex`, `:property`, `:inverted-property` (also inside a class), parse-tree synonyms | **refused** | lookaround, conditionals, atomic groups, filters, embedded strings and resolver-named properties are not in this engine |

An anchor that reads a neighbouring character (every kind but start and end)
marks its program `context-asserts`. Such a program never takes the DFA, and
is refused by the stepper and the lexer entry. That also closes a hole: a
multiline stepper used to read past an empty input.

## Verification

- **Guard 46** (62 checks), against cl-ppcre live.
  - Every mapped semantic above is a cell on `:thompson` and `:native`:
    first match, registers, every match span. Also covered: the refusal
    table, symbol names and the shared-name difference, and context anchors
    kept off the DFA, stepper and lexer.
  - Eleven mutants each turn it red: greedy for non-greedy, dot matching
    newline, strict `$`, case flag ignored, `:alternation` scoping modes,
    `:group` leaking them, `CL:DIGIT-CHAR-P` for `\d`, XPath's `^` rule,
    context anchors on the DFA, lookahead approximated, back-reference
    ignoring case.
- **Seeded differential** (random trees over the mapped subset, modes
  random, subjects with `#\Newline`, both cases, `_`, digits; `copy-tree`
  for cl-ppcre, whose converter mutates its argument).
  - 3,000 trees: 0 wrong. 20,000 trees: one cell outside the zone differs,
    identically on both engines.
  - That cell is a **cl-ppcre defect**: `\z.*`, `\z(.)*` and `\z(?:.)*` never
    match in cl-ppcre, while `\z(a)*` and `x*\z(.)*` do. PCRE2 10.47 answers
    `(2 2)`, as both engines here do.
  - Controls red: greedy 115, dot 50–52, case 22–23, strict `$` 5–6. The
    alternation-scoping control reads 0 in the differential (the generator
    rarely places a mode where a later branch feels it); guard 46's cell
    falsifies it.
- **Re-runs:** C1 group and C3 lexer differentials 0 wrong; the no-PCRE2
  conformance diff unchanged (`re00994` only); benchmarks within noise.

## P-N5, judged

"The s-expression front end agrees with cl-ppcre on the enumerated subset: 0
disagreements at 20,000 trees outside #11 crashes and the nullable zone; a
deliberately different-mapped form reads red" — **holds**. The one
disagreement is cl-ppcre's, arbitrated by PCRE2, and every known-bad mapping
reads red in the guard.

---

# Stage C6 — results (2026-09-15)

## What was built

`with-captures`, `do-captures` and `lex-case` (src/regex/bind.lisp) bind
captures **by name**.

- **Bindings.** A binding is `name` or `(name option…)`. The options are a
  conversion function, `:extent` for the `(start . end)` pair, and
  `:required`, a checked claim that every match sets the capture.
- **A literal pattern (a quoted s-expression) is checked at expansion.**
  - Every bound name must exist, and `:required` must hold under N5; either
    failure signals `capture-binding-error` with the pattern's names.
  - Each name resolves to its group number, so the expansion reads
    `(svref groups N)`.
  - A mandatory capture is declared `string` (or `cons` for an extent), an
    optional one `(or null string)`.
  - The compiled object is a `load-time-value`.
- **A non-literal pattern** (a compiled regex or a tree) resolves at its
  first call, with the same errors, cached per binding site in one
  atomically replaced cons.
- **A string pattern is refused.** The XPath dialect has no named groups
  (4.0's are a deferred tier).
- **`lex-case`** dispatches on `lex-token`'s tag and checks each clause's
  names against that tag's own pattern. A clause for a tag the machine lacks
  is an expansion error. `compile-tagged-alternation` now accepts
  s-expression trees beside strings.

**N5**, `ast-name-mandatory-p`, is recorded in the capture table (its
`mandatory-names`) so the non-literal path needs no AST. A sequence needs any
one mandatory child, an alternation all its branches, a quantifier a minimum
of at least one; a group named NAME is enough on its own.

## Predictions judged

| | prediction | result |
|---|---|---|
| P1 | names cost zero per match: 0 bytes on a named match-p; scan within 1.02× the unnamed twin, equal bytes; falsified if the program differs | **Holds.** The named program's row width and marker arrays equal the twin's (a guard 15 cell); match-p 0 bytes; scan equal bytes; time ratio 0.993–1.000, best of 5 |
| P-N4 | 30/30 misnamed bindings fail at expansion, 0 reach runtime | **Holds.** 30/30 refused at expansion, the pattern's names in every name fault; 30/30 refused on the non-literal path before a body runs |
| N9 | zero per-match cost for a literal pattern | **Holds.** `with-captures` 507 ns against scan plus subseq by hand at 503 ns |
| N5 | an alternation-as-ANY mutant turns two cells red | **Holds exactly:** 2 |

## Verification

- **Guard 47** (24 checks).
  - Literal and non-literal values agree, including one binding site fed two
    patterns that place a name in different groups.
  - Also covered: `:extent`, no body on no match, `do-captures`, `lex-case`,
    N5's 12 cells and the declarations they drive, P-N4's 30, an unknown
    `lex-case` tag, and hygiene.
  - Eight mutants each turn it red.
- **Guard 15:** P1's program-equality, zero-byte and equal-byte cells.
- **Guard 17:** `with-captures` on one shared compiled pattern, 4 threads,
  asserting values.
- **Re-runs:** lexer differential 0 wrong. The s-expression differential
  found a second instance of C5's cl-ppcre defect, `\b.*` on " a 1_\n".
  - The defect generalised: after a zero-width assertion that fails at
    position 0, `.*` never matches in cl-ppcre. `\b.*`, `(?:\b).*`,
    `\b(?:.)*` and `\z.*` all fail, while `\b.+`, `\ba.*` and `\B.*` match.
    PCRE2 10.47 gives (1 5).
  - By its shape, cl-ppcre's leading-`.*` optimisation tries only the first
    position.

---

# Stage C7 — results (2026-09-15)

## What was built

- **`with-range-captures`** (src/regex/bind.lisp) binds the captures of a
  pattern that matches the **whole** UTF-8 range `octets[start, end)` as
  **byte extents**, or passes `(octets start end)` to a per-binding function;
  it builds no string. The name checks are C6's, made at expansion.
  `:slots-of CLASS` requires the pattern's names to be exactly CLASS's slot
  names, read through `sb-mop:class-slots` — N10's capture-to-slot claim,
  checked at expansion.
- **`%date-from-bytes`** (src/xpath-stream/typed-delivery.lisp) is XSD Part
  2's dateLexicalRep as one s-expression.
  - Its fragments are exact: yearFrag, monthFrag, dayFrag, timezoneFrag.
    That is tighter than `+lex-pattern-date+`, which admits `01999`.
  - Its capture names are `dt::xpath-date`'s slot names (the date value is a
    struct; the MOP answers for structure classes).
  - Each slot is read by accumulating digits over its extent. The one rule a
    regular grammar cannot state, the day-of-month constraint, is applied as
    `%parse-date-fields` applies it.

## P-N6, judged

Best of 5 × 20,000, two runs, all paths agreeing:

| value | `dt:parse-date` | `bytes->atomic "xs:date"` | capture reader | ratio to bytes->atomic |
|---|---|---|---|---|
| 2026-09-15 | 101 ns, 46 B | 281 ns, 124 B | 860 ns, 157 B | 3.02–3.09 |
| 1999-12-31Z | 99 | 307 | 961 | 3.12–3.14 |
| 2000-02-29+05:30 | 165 | 434 | 1,224 | 2.80–2.83 |
| -0044-03-15 | 97 | 304 | 912 | 2.96–3.00 |
| 2024-01-01-12:00 | 160 | 434 | 1,278 | 2.88–2.95 |

**It loses: 2.80–3.14×**, beyond the pre-registered 0.6–1.2× range and above
the 1.5× line. By the rule written before the build, the pilot is **not
wired into the fast path**; it stays as the second statement of the date
grammar, held to `dt:parse-date` by guard 48.

**Where the time goes** (on "2026-09-15"):
- The DFA span pass is **44 ns, six times faster than the whole
  `bytes->atomic` path**.
- The Pike capture pass adds about 750 ns (108 NFA states, row width 12).
  The loss is entirely the Pike VM's per-character cost C3 recorded.

The lever is booked, not built. The date grammar is **one-pass** (a single
transition per character), which is RE2's OnePass engine's case: captures at
close to DFA cost.

## Verification

- **Date-space differential** against `dt:parse-date`: 200,000 damaged
  date-shaped strings (59,912 valid), 0 wrong. The controls read red:
  calendar check removed (1,766 of 50,000), leading zeros past four digits
  (1,378), timezone hours to 15 (485).
- **Guard 48** (4 checks): 37 edge strings, a 5,000-string seeded sweep,
  `:slots-of` refusal at expansion, and byte extents over a non-ASCII range.
  Five mutants each turn it red.
- **The typed-delivery differential**, unchanged because the pilot is not
  wired in: sound end to end over 258,228 comparisons.

## Q1 — a name candidate considered

David proposed `cl-pike-thompson`.
- **For it:** it describes the core simulation accurately, and it is
  unclaimed in the two local dists (quicklisp 2025-06-22 and ultralisp; the
  wider ecosystem was not searched).
- **Against it:** it names two *algorithms*, where the library is also a
  lazy DFA, a backtracker for back-references, two front ends, binding
  macros and a lexer. An algorithm name ages when the algorithm set changes,
  and this stage's own finding points at a third engine (one-pass). "regex"
  is absent from it, which costs discoverability.
- **Still open:** the decision is David's.

---

# Stage D′ — results (2026-09-15)

## The split

| system | depends on | holds |
|---|---|---|
| `cl-xml-vocabularies/regex-core` | **nothing** | package, AST and capture table, NFA compiler, backtracker (`:native`), protocol generics (`api-core.lisp`), state-set simulation and lazy DFA with the stepper and lexer door (`thompson.lisp`), the s-expression front end, the binding macros |
| `cl-xml-vocabularies/regex-xpath` | cl-unicode, core | Unicode classes and blocks, the XPath/XSD parser, routing (`:auto`), the cache, `$N` replacement, fn:tokenize's rule, the string compile methods (`api.lisp`, `thompson-xpath.lisp`) |
| `cl-xml-vocabularies/regex-ppcre` | cl-ppcre, cl-ppcre-unicode, xpath | the `:ppcre` adapter |
| `cl-xml-vocabularies/regex-pcre2` | cl-pcre2, xpath | the `:pcre2` adapter |
| `cl-xml-vocabularies/regex` | all four | the umbrella — **same name, so no consumer changed** |

It is still one package; its `pcre2` local nickname is gone.

**The seams**, none of them a global:
1. **Case folding.** `compile-ast`'s case-insensitive argument may be a fold
   function. The XPath front end passes `case-fold-char` (Unicode simple
   folding, with cl-unicode); the core alone knows only `char-downcase`.
   Back-references compare through the same fold.
2. **Dialect character nodes.** XSD's properties, XML classes and shorthands
   compile through a generic, `char-node-test`, whose methods live in
   `unicode.lisp`.
3. **`parse-pattern`.** A generic on the pattern's type: a list is an
   s-expression (core), a string is the XPath dialect. Tagged fusion and the
   binding macros take either without depending on the dialect.
4. **Routing asks which backends are loaded** (`%backend-loaded-p`, through
   `find-method`). The `:auto` fallback defaults to `:native`, and the PCRE2
   adapter raises it to `:pcre2` when its library loads.

**The two library edges the brief named are gone.**
- The PCRE2 adapter's two `cl-ppcre:regex-replace-all` calls are a plain
  substring replacement.
- Its silent `:ppcre` fallback is now a **refusal** when libpcre2 does not
  load (C4's whole-image swap). Where the library loads and PCRE2 rejects a
  pattern, it still falls back to `:ppcre`, but only when that adapter is
  loaded; otherwise that is refused too.

## A dependency found

`cl-unicode/base` **depends on cl-ppcre**. The core is dependency-free, but
the XPath dialect, and the PCRE2 adapter through it, reach cl-ppcre
transitively. For an extracted library, `sb-unicode` could replace cl-unicode
in the dialect, at a portability cost. Recorded, not changed.

## Verification

- **Guard 49** (7 checks).
  - The ASDF closures: core empty; the dialect and the PCRE2 adapter reach
    no regex library except cl-unicode's own cl-ppcre; the ppcre adapter
    never reaches cl-pcre2.
  - A cold image loads the core alone, **force-compiled**. No CL-PPCRE,
    CL-PCRE2 or CL-UNICODE package appears, the compiler reports no
    undefined function, and the core compiles, scans, lexes and binds by
    name.
  - A cold image without libpcre2: the fallback is `:native` and `:pcre2`
    refuses.
  - Four mutants each turn it red. Two first cuts were inert: an in-image
    system mutant was overwritten when ASDF re-read the `.asd`, and the
    undefined-function check could not fail in a gate until the subprocess
    force-compiled, because current FASLs compile nothing and so warn about
    nothing.
- **Guards made configuration-aware.** 11, 12, 42, 43 and 44 now pin against
  `(%oracle-backend)` and the backends that compile, so a no-PCRE2 image runs
  them (322/0) instead of hitting the new refusal.
- **Re-runs:** full discipline guards 763/0. The conformance surface in both
  images (QT3 fn regex sets, XSLT 3.0 regex sets) still differs only on
  `re00994`. The C1 group, C3 lexer and C5 s-expression differentials are
  unchanged. Backend benchmarks are within noise.

## Q1 — a second name candidate considered

David proposed `regex-tools`.
- **For it:** it answers both objections to `cl-pike-thompson`: "regex" is
  in it, and no algorithm is.
- **Against it:**
  - "tools" reads as utilities around another regex library rather than an
    engine.
  - The phrase is generic enough to collide across ecosystems (not
    searched; absent from the two local dists).
  - In this repo it would sit beside `tools/regex-backend-bench.lisp` and its
    siblings.
- **D′ did not need a name.** The in-repo system names keep the choice open
  and make the rename at extraction mechanical. Still open; the decision is
  David's.

---

# Stage E — verdict (2026-09-15)

## §8 predictions, judged

| | predicted | measured | verdict |
|---|---|---|---|
| P1 names cost zero per match | 0 bytes on a named grouped `match-p`; scan within 1.02× the unnamed twin, equal bytes; falsified if the program differs | the named program equals the twin's (row width, markers); 0 bytes; equal bytes; time 0.993–1.000× | **HELD** |
| P2 W = max, not sum | a 13th grouped token leaves the capture pass unchanged | 13th tag with ≤ max groups: W 12 stays, cost +1.5%; a 5-group tag: W 15, +3% | **HELD** |
| P3 the derived-oracle differential reads 0 red at 20,000 | a residue names a shape N3 did not trace — "a same-named group on one path with an empty iteration" | 20,000 trees (6,187 named, 868 with a repeated name, 834 in the zone): **0 wrong** on both engines; controls red (no slot sharing 41, earlier-write oracle 25) | **HELD** — and the predicted residue arrived, in the ORACLE (below) |
| P4 30/30 misnamed bindings fail at expansion | 0 reach runtime | 30/30 at expansion; 30/30 refused on the non-literal path before a body runs | **HELD** |
| P5 the s-expression front end agrees with cl-ppcre | 0 disagreements at 20,000 outside #11 and the zone; a different-mapped form reads red | 1 disagreement, a cl-ppcre defect (zero-width assertion then `.*`), PCRE2-arbitrated; every known-bad mapping red | **HELD** |
| P6 the xs:date pilot at 0.6–1.2× `bytes->atomic` | may lose; > 1.5× keeps it off the fast path | 2.80–3.14× | **LOST**, as pre-registered; off the fast path |

"What would change the plan": P1, P2 and P5 held, so nothing moved. The
4.0 draft does add named groups (B′), so the tier row is booked
(backlog_xpath40_regex_tier), not built.

## The oracle finding under P3

The extent-only derivation (guard 43's `derive-named-captures`: later end
wins; at an equal end the smaller start, "the enclosing group closes last")
read exactly one cell of 20,000 wrong: `(?:(m:[_ ])+?(m:b??))?` on `"_"`,
extents (0 . 1) then (1 . 1). The engine's (1 . 1) is right — the empty
later **sibling** closed last — but from extents alone an empty sibling at
another group's end is indistinguishable from a nested group, which closes
first. Write order is a fact about the syntax; a nesting-aware tie
(`regex-group-parents`) reads 0. Guard 43's cells are all nested or
non-empty siblings, so the guard stands; refining its derivation to take the
parents is booked. The prediction had named nearly this shape and placed it
in the engine.

## Booked, not built

- The Pike per-character cost (~60–90 ns/char): P5's capture half and P-N6
  both bound by it; a one-pass engine (RE2's OnePass case: the date grammar,
  most lexer tokens) is the lever.
- `derive-named-captures` with group parents.
- The XPath 4.0 tier row (named groups, `\k<name>`, FORX0002 on duplicates).
- The Q7 string-name policy (visible as C5's refusal).
- cl-ppcre: zero-width assertion followed by `.*` never matches (two
  sightings, PCRE2-arbitrated; upstream not checked).
- `re00994` in the `:pcre2` translation (`\119`).
- cl-unicode/base depends on cl-ppcre: sb-unicode would make the dialect
  ppcre-free at a portability cost.
- The XPath `deflexer` (C8, Q9): the census says first-match equals maximal
  munch on the corpus; the port waits on David.

## Q1 — name options, generated

Two of David's candidates were considered above. What the library is, for
the name to carry: a regex engine for CL with two front ends (the XPath/XSD
dialect, cl-ppcre parse trees), linear-time engines plus a backtracker for
back-references, a streaming stepper, a lexer entry, and captures bound by
symbol name. Each candidate checked against the two local dists (nothing
close) and one web search (2026-09-15; not a registry search).

| candidate | for | against | found elsewhere |
|---|---|---|---|
| **`heddle`** | one word; the part of a loom that lifts and orders the warp threads — the thread list is the machine; no algorithm, dialect or era in it; the repo already speaks of threads and looms | says nothing about regex (the system description does) | no software by that name found |
| **`linear-regex`** | the guarantee, discoverable, no algorithm named | the `:native` backtracker is not linear (it exists for back-references), so the name over-claims one path | no library by that name; rust's `regex` describes itself so |
| `treadle` | evocative, one word, unclaimed by evidence | weaker association than heddle | nothing found |
| `regex-machines` | descriptive of the DFA/NFA/tagged machines | **collides**: Go and Racket projects of that name, both Russ Cox-lineage teaching engines — the same niche | timtadh/regex-machines, jackfirth/regex-machine |
| `symbolic-regex` | names as symbols | collides in spirit with SRM, .NET's "Symbolic Regex Matcher" | AutomataDotNet/srm |
| `cl-pike-thompson` (David) | accurate for the core | names two algorithms; ages as the engine set grows (a one-pass engine is already booked); no "regex" | unclaimed |
| `regex-tools` (David) | "regex" in it, no algorithm | "tools" reads as utilities around another library; generic; collides with this repo's `tools/regex-*` | not searched |

A neighbour, not a collision: **cl-regex-kit** (nerima-lisp) — "a
from-scratch regular expression engine for SBCL, built on Thompson NFA
construction and Pike's VM for linear-time matching." The niche has a
resident; its API conventions are worth reading before extraction. Booked.

Recommendation, held loosely: `heddle` for the library, with the in-repo
system names unchanged until extraction. The decision is David's.


---

# The neighbour: cl-regex-kit, compared and benchmarked (2026-09-15)

David: "we should have a look at cl-regex-kit to compare and benchmark."
`tools/regex-neighbour-compare.lisp` is the harness; cl-regex-kit 2.0.0
(commit 7ba8b7a, 2026-09-05, MIT) and its five same-org dependencies were
cloned into the session scratchpad, never local-projects.

## What it is

Thompson NFA + Pike VM for the regular subset — the same lineage as heddle's
`:thompson` — with an AST-walking bounded backtracker for backreferences,
lookaround, recursion, callouts and control verbs; fuzzy matching; chunked
and incremental streams; regex sets; byte regexes; Unicode tables of its own
(properties, scripts, age, case folding). 17,583 source lines, 9,276 test
lines, MkDocs site. Rust/RE2 syntax and semantics. **No DFA**, no anchored
at-position NFA entry (`scan-at` scans *from* a position), no lexer entry,
captures by number or string name.

## Speed and bytes (best of 5 × 20,000, one cold image)

| shape | cl-regex-kit | heddle | :pcre2 |
|---|---|---|---|
| match-p anchored, `2026-08-20` | 1,011 ns | **43** (DFA) | 152 |
| match-p `not-a-date` | 528 | **13** | 108 |
| match-p `element-name` | 1,592 | **49** | 198 |
| search `[0-9]+` in "abc 42 def" | 971 | 227 | **140** |
| search an email pattern, 24 chars | 5,070 | 1,579 | **221** |
| grouped scan, the date | 1,615 | 506 | **291** |
| grouped scan `xsl:template` | 2,295 | 1,055 | **262** |
| bytes consed per grouped scan | 4,605 B | **141 B** | — |
| `^(?:a+)+$` on a^30 b | 4 µs | ~0 | — |
| lexer, 12 XPath tokens, maximal munch | 12.6 **ms**/token (`\G`, its backtracker) | **78 ns**/token | 196 (raw JIT) |

Both are linear on the pathological pattern. heddle is 10–30× faster on
anchored match-p (the DFA), ~4× on unanchored search, 1.7–3× on grouped
scan, and conses 33× less per grouped scan. cl-regex-kit cannot lex: without
an entry anchored at a position, each token costs a scan of the rest of the
subject.

## Correctness on the shared string subset

groups-probe's generator (XPath syntax that is also Rust syntax), 20,000
cells, `:pcre2` = `:ppcre` as the arbiter (19,555 judged, 1,118 in the F&O
5.6.1.3 zone), heddle `:thompson` alongside.

- heddle: **0 wrong.**
- cl-regex-kit, **first match** (span and groups): **289 wrong outside the
  zone** (1.5%) — 237 with a *later* start than PCRE's, 15 with no match at
  all, 37 with the same start and a different end or groups; 123 in the zone.
- cl-regex-kit, **all matches**: 2,173 differ, most by Rust's iteration rule
  (an empty match adjacent to the previous match is dropped by design) — not
  a correctness count.

**The defect, reduced.** When a trailing star's next iteration consumes and
then dies, cl-regex-kit drops the accept it already had:

| pattern | input | cl-regex-kit | PCRE2 / Perl / heddle |
|---|---|---|---|
| `(?:ab)*` | "ac" | (1 . 1) | (0 . 0) |
| `(?:dc)*` | "dcdb" | (3 . 3) | (0 . 2) |
| `(c\|a)(?:aab)*` | "dca" | (2 . 3) | (1 . 2) |

Rust's own rule gives PCRE's answers here, so this is a Pike VM cut defect
(an accept must survive the death of higher-priority threads), not a dialect
choice. Reporting it upstream is David's call. The 37 same-start cases
include the empty-iteration rule (`(?:(?:(?:d)?)*?)+` on "db" → (0 . 1)
where PCRE gives (0 . 0)), the class heddle fixed in C2.

## What the comparison says about heddle

- The lazy DFA, the lexer door and the byte entry are what cl-regex-kit
  lacks and what the numbers turn on; the Pike VMs themselves are within
  2–4× of each other on grouped scans.
- cl-regex-kit has what heddle refuses: lookaround, recursion, fuzzy
  matching, regex sets, its own Unicode data. Those are its answers to Q6-
  style questions and the tier arcs heddle deferred.
- Its verification is a test suite; heddle's is guards plus seeded
  differentials with known-bad controls. The differential is what found the
  defect in a day.

---

# Stage C8 — the XPath `deflexer` on heddle (2026-09-15)

David: "start C8". Q9 answered by doing it.

## What was built

`src/parser/lexer.lisp`: `deflexer` no longer builds one fused cl-ppcre
scanner `^(?:(?<g0>\s*R0\s*)|…)`; it builds ONE heddle tagged machine from
the rule strings (`lexer-machine`: tag = declaration index, an empty-token
rule refused through the door itself) and an action vector indexed by the
tag. A rule is `(regex . body)` and the body sees `str start end` — the
token's extent — so no rule asks for a capture (span pass 34 ns/token,
capture pass 439). The 36 rules were rewritten group-free in the XPath
dialect: `\@`/`\,` → `@`/`,` (not escapes the dialect has), the number rules
say `[0-9]` (XPath's Digits) and not the dialect's Unicode `\d` — `١` U+0661
is an NCName (XML [4] reaches #x37F–#x1FFF), and `1١` under `\d+` would be
one number. The `\s*` padding is gone; the closure's whitespace skip is XML S
(`xml-space-p`), so a form feed between tokens is now refused (A.2.4.1 →
XML [3]; #xC cannot arrive from an attribute anyway). `trim-extent` and
`lex-space-p` retired. The rule strings are kept as `*xpath2-lexer-rules*`
for the guard's oracle. `cl-xml-vocabularies/xpath-syntax` depends on
`regex-xpath` and no longer on cl-ppcre (closure checked: regex-xpath does
not reach xpath-syntax).

**Rule selection.** The door's rule is longest accept, first-declared tag at
that end; cl-ppcre's was first alternative in declaration order that matches
at all. Enumerated by first character, every earlier rule sharing a first
character with a later one is ALSO the longer match (`:=`/`::`/`:`,
`||`/`|`, `=>`/`=`, `!=`/`!`, `<<`/`<=`/`<`, `>>`/`>=`/`>`, `..`/`.`/`.5`,
`$Q{…}l`/`$name`, `Q{…}*`/`Q{…}l`/`Q`, double/decimal), so the contracts
coincide on the language — the B′ census's 0/6,148 was the corpus's view of
the same fact. Guard 50(b) keeps it measured.

**Found while pinning** (before a line moved): `.5` — XPath A.2.1
`DecimalLiteral ::= ("." Digits) | …` — made the old action raise
`no non-whitespace characters in string ".5"` through `parse-xpath`, a
non-XPST0003 error from `xpath-read-value`, which refuses the leading-dot
spelling `parse-xnum` accepts. The number action now supplies the leading
zero; the reader itself is booked. The four-value buffered-token path is
dead in the current table (no rule returns four values) and kept — one
branch, and the `synthetic` slot's story.

## Measured (scratch lexer-share.lisp, 518 real-workload expressions, 6,148 tokens, cold)

| | before (`1effff3`) | after |
|---|---|---|
| lexer alone, ns/token | 485.0 | **55.1** |
| parse-xpath, µs over the corpus | 5,295 | **2,632** (**2.01×**) |
| the lexer's share of a parse | 56.3% | 12.9% |
| NFA states in the machine | — | 950 |

The brief's best case was ~2.1×. The 55 vs the bare door's 34 ns is the
closure: whitespace/comment scan, the action funcall, the value subseqs.
XSLT stylesheet compile was measured at 9.5% parse-xpath before C8, so its
ceiling from this stage is ~1.07×; XQuery's PEG reader is untouched.

## Verification

Guard 50 (`test-guard-xpath-lexer-port`, 33 checks): (a) 25 token streams
(name value start end synthetic) pinned from the cl-ppcre lexer at `1effff3`
— every rule, `*` after each kind of neighbour, comments with and without a
leading space, nesting, XML S, two lexical failures, an unterminated
comment, the Q-form near-misses, and `1١`; three cells differ from the pin
by design (`.5` → 1/2, form feed refused, `1.5.3` lexes through). (b) A
seeded differential: the retired fused cl-ppcre scanner over
`*xpath2-lexer-rules*` vs the heddle machine over the same strings, at every
token position of the pinned expressions and 3,000 generated token soups —
0 disagreements over ≥ 12,000 tokens. (c) The control: `|` declared before
`||` parts them (2 of 2). (d) The asd dependency.

Falsified by six in-image source mutants (scratch falsify-c8.lisp; one
textual change each, guard re-run, original restored, 0 red after each
restore): `::?` → `::` red 6; `[0-9]` → `\d` red 7 (the `1١` cell and the
differential — cl-ppcre's `\d` is ASCII); the `.5` leading zero dropped red
2; `:comma` out of the `*` list red 1; form feed admitted to XML S red 1;
`||` declared after `|` in the live table red 2 (the differential, as
designed: heddle's answer does not move, the ordered oracle's does).

Cheap checks under the gate's load: citation-targets 18/0,
ontology-freshness 16/0 after regenerating the three derived docs (one new
citation edge, F&O 3.1 §5.6.1 from the rule table), cc-ratchet: DEFLEXER
left the band, entry removed; the 18 regex guards 489/0.

## Booked

- `xpath-read-value` refuses `"." Digits` (XSD decimal's lexical space
  allows it too: `-.5` is a valid xs:decimal); the lexer works around it.
- cl-ppcre is still in the image through cl-unicode/base (D′ finding); the
  parser no longer names it.
