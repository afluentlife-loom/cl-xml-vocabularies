# Census target: the $timezone argument is out of domain (err:FODT0003)

Consumed by `.claude/skills/judgment-census`. Written 2026-08-31 after
Phase 0/1 were executed — the declarations below are measured.

## Judgment

**One decision: is this `xs:dayTimeDuration` a usable timezone
offset?** Three conditions, one code.

## Spec quote (verbatim, `specs/functions-and-operators-rec31.xhtml`)

F&O 3.1 §9.6.1 `fn:adjust-dateTime-to-timezone`, Error Conditions —
and §9.6.2 and §9.6.3 carry the same sentence for the date and time
forms, which is why the bucket's three anchor sections are one rule:

> A dynamic error is raised [err:FODT0003] if $timezone is less than
> -PT14H or greater than PT14H or is not an integral number of minutes.

**Note the boundary is inclusive**: "greater than PT14H", not "at
least". `PT14H` itself is legal and is a positive control.

## Domain + closure argument

The domain is the value space of `xs:dayTimeDuration?`, partitioned by
the sentence into exactly four regions:

| region | example | verdict |
|---|---|---|
| absent (`()`) | `adjust-date-to-timezone($d, ())` | legal — strips the timezone |
| ≤ −PT14H (exclusive) | `-PT14H1M`, `-PT15H` | **FODT0003** |
| in [−PT14H, PT14H] and integral minutes | `PT14H`, `-PT5H30M`, `PT0S` | legal |
| in range but not integral minutes | `PT13H0M0.001S` | **FODT0003** |
| ≥ PT14H (exclusive) | `PT14H1M`, `PT15H` | **FODT0003** |

Closed by the sentence: it names every way the argument can fail, and
the type system supplies the rest (`xs:dayTimeDuration?` is enforced
by §3.1.5.2 at the call door).

## Edges

The doors are the functions whose signature declares `$timezone`, and
the derived signature table gives them exactly:

| door | arity 1 | arity 2 |
|---|---|---|
| `fn:adjust-dateTime-to-timezone` | implicit tz | `$timezone` |
| `fn:adjust-date-to-timezone` | implicit tz | `$timezone` |
| `fn:adjust-time-to-timezone` | implicit tz | `$timezone` |

Three doors × four out-of-domain conditions = the 12-cell census.

The one-argument forms take the implicit timezone from the dynamic
context, which the engine constructs itself and which cannot be out of
range — they are positive controls, not doors.

## The finding

**Three copies of one expression, and both defects live in it.** Each
adjust function carried its own

    (truncate (duration-total-seconds tz-dur) 60)

- `truncate` **silently discarded the sub-minute remainder**:
  `PT13H0M0.001S` became 780 minutes. That is a WRONG ANSWER, not a
  missing refusal — the engine returned a value with a timezone the
  caller never asked for.
- and nothing anywhere compared the result against ±840.

Measured on `24893d0`: all three functions accepted all four
out-of-domain timezones. **12 cells of 12.**

Repair: one `timezone-duration-minutes` carrying the §9.6.1 sentence,
replacing all three copies.

## Cell sources (mined)

The 9 rows of `*qt3-known-expected-error-skips*`. **Named payoff
cells**: `K-AdjDateToTimezoneFunc-8` and `K-AdjTimeToTimezoneFunc-8`
(the non-integral-minutes condition — the one a range check alone
would miss), and `FODT0003-1`/`-2` (`PT15H` / `-PT15H`).

`cbcl-timezone-from-date-002` reaches the same judgment indirectly, by
computing `PT15H` in a user function and passing it through
`adjust-date-to-timezone` into `timezone-from-date`.

**No `adjust-dateTime-to-timezone` case is in the ledger** even though
§9.6.1 is its anchor section — the corpus tests the rule through the
date and time forms only. The census probes all three anyway, which is
what showed the dateTime door was equally broken and is now equally
fixed.

## A PRIOR THAT WAS RECORDED AND WAS RIGHT

The temporal-lexical census (2026-08-27) *predicted* that a timezone
lexical-range fix would convert these nine rows, and measured that it
did not: all five affected sets were bit-identical before and after,
"because those entries are about a duration ARGUMENT being out of
range, not a lexical zone". That prior is exactly correct and saved
this census from starting in the lexical space. **Predicting an
interaction is cheap and being wrong about it is fine; recording the
measurement is what made it useful eight days later.**

## Oracle

The corpus for the 9. The sentence is unambiguous and arithmetic, so
no Saxon arbitration was needed; the inclusive-boundary controls carry
the risk instead.

## Positive controls (the polarity check)

All 9 mined cells expect a refusal.

| control | must answer |
|---|---|
| **`PT14H` exactly** | the adjusted value — the bound is INCLUSIVE |
| **`-PT14H` exactly** | likewise |
| `PT10H`, `-PT5H30M`, `PT0S` | adjusted |
| `()` | the value with its timezone REMOVED |
| the 1-argument form | adjusted to the implicit timezone |

The two `PT14H` rows are the ones that matter: an off-by-one written
as `<` instead of `<=` refuses two legal timezones, and no refusal
cell could see it.

## Kill floor (on `24893d0`)

All three functions return an adjusted value for `PT14H1M`,
`-PT14H1M`, `PT15H` and `PT13H0M0.001S`; the last silently records a
timezone of 780 minutes.
