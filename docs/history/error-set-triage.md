# The XSLT30TS `error` set, triaged — 2026-09-08

<!-- audience: history -->

`backlog_xslt30_ledger_drain` has carried this set as **untriaged since
2026-08-19**, with its own instruction: *"bucket it by code family
before touching anything; the wrong/no-code half of this set repaid
triage-first every round."* This is that bucketing. **No repair was
attempted** — the ledger's reading is that guessing at this set without
the buckets has been the expensive move, and the buckets turn out to
say something that changes the plan.

Reproduce: `(run-xslt30-test-set "error" :verbose t)` — 579 run, 382
pass, **132 fail**, 65 skip (identical in three green gates).

## Outcome classes

| | |
|---|---:|
| raised NOTHING — "transform succeeded" | **109** |
| raised the WRONG code | 19 |
| other shape (2 any-of, 1 multi-line message) | 3 |
| *(131 FAIL lines against a fail count of 132 — one case is tallied without a line)* | |

**83% of the failures are missing refusals, not wrong ones.**

## The 109, by expected code

**109 failures over 71 distinct codes — 1.5 cases per code.** There is
no dominant code: the largest are XTSE0020, XTSE0500 and XTSE0975 at
**four cases each**.

By family: XTSE 60, XTDE 34, XTTE 8, XPST 2, FODF 2, XPTY 1, FOJS 1,
XTMM 1.

## The axis that decides the work — do we raise the code ANYWHERE?

Crossing the 71 codes with the raise-site scanner
(`spec-code-conformance:scan-sources`) and the declared-code table:

| | codes | cases |
|---|---:|---:|
| **genuinely raised** — the check exists and misses these cases | **14** | **22** |
| **declared but never raised** | 5 | 8 |
| **absent** — no raise site | **~53** | **~80** |

> **CORRECTED 2026-09-08, same day.** The first cut of this table said
> 20 codes / 29 cases were "raised somewhere", taken from
> `spec-code-conformance:scan-sources`. That scanner is a LINE scanner
> with no comment awareness — its own header records a single docstring
> mention of FOCA0001 turning its suite red — and this triage inherited
> the hazard. Re-derived against the project's actual raise convention
> (the code OPENS the error-message string: `"XTSE0580 — …"`), **seven
> codes and eight cases were mentions only**: XTDE0410, XTDE0420,
> XTMM9000, XTSE0260, XTSE0810, XTTE1510, XTTE1555. `XTDE0420`'s three
> "sites" are all comments in `src/dom/sink.lisp` explaining the rule.
> They move to the absent bucket. *A code named in a comment is not a
> check.*

- *genuinely raised* (the cheap bucket, 14 codes / 22 cases, each with
  its existing raise site): FODF1310(2) `fn/format-number.lisp:210` ·
  FOJS0006 `fn/json.lisp:451` · XPST0008(2) `xslt/xslt.lisp:1140` ·
  XPTY0004 `array/functions.lisp:29` · XTDE0030 `xslt/instructions.lisp:3452` ·
  XTDE0700 `:2464` · XTDE1490 `:1218` · XTDE3362(2) `xslt/accumulators.lisp:88` ·
  XTSE0010 `xslt/compiler.lisp:303` · XTSE0020(4) `:1350` · XTSE0220 `:4109` ·
  XTSE0580(2) `:4689` · XTSE1080(2) `:7422` · XTSE3070 `:3152`
- *declared, never raised*: XTDE0980 XTSE0080 XTSE0760(2) XTSE0810(2)
  XTTE1100(2)
- *absent, ≥3 cases*: XTSE0500(4) XTSE0975(4) XTDE0044(3) XTDE1270(3)
  XTSE0630(3) XTSE0808(3). **28 absent codes are worth exactly one
  case each.**

## What this means, and it is not what the ledger hoped

The ledger's model for a big failing set was the `xsl:package` cluster:
49 failures that turned out to be **one structural gap** (`xsl:expose`
was never in the vocabulary), worth +36 from a single build. **This set
is the opposite shape.** 51 of 71 codes (46 absent + 5 declared-only)
are simply not implemented, at a median of one case each, and no
mechanism joins them — they are 51 independent static and dynamic
checks that the stylesheet-validity surface never grew.

So `error` is the largest ceiling by 4.7× and **the worst
cases-per-unit-effort on the board**, not the best. Draining it is ~51
small independent builds yielding ~1.5 cases apiece, not one arc.

**Where the value actually is, in order:**

1. **The 14 genuinely-raised codes, 22 cases.** The check exists; it
   does not fire for these inputs. Narrow, diagnosable work of the kind
   that repaid before, and the only bucket where one fix plausibly
   moves several cases (XTSE0020 alone is 4).
2. **The 19 wrong-code cases.** A refusal already happens; only its
   identity is wrong. Several look like one-line table questions —
   `XTSE1290/XTSE1300 → err:FODF1310`, `XTRE1160|XTDE1160 → FODC0002`,
   `XTDE1162 → FODC0002`, `XTDE1460 → FODC0002` — three of which are
   the same FODC0002 substitution and may be one cause.
3. **The 6 absent codes worth ≥3 cases** (20 cases total), if a
   cheap common surface exists among them.

The 28 one-case absent codes are the tail and should be left alone
until everything above is done.
