# CRAP in the workflow — an open question, and the log that will close it

Opened 2026-08-23. **Status: no data yet.** The tool
(`tools/crap.lisp`, skill `.claude/skills/crap-metric/`) is built,
gated and trustworthy. What is unmeasured is *when reaching for it is
worth the cost* — which is a different question, and one that a tool's
author is in the worst position to answer by introspection.

This file exists so the answer is measured rather than asserted. It
follows [[feedback_prediction_ledger]]'s posture: write the prediction
down first, then record what actually happened, including the times
nothing happened.

## Why this is open rather than obvious

CRAP is reported to be valuable in AI-assisted work — the claim that
prompted this arc. But the claim arrives without the conditions that
make it true, and this codebase differs from the ones it was made
about in ways that plausibly matter:

- **The gate is unusually strong.** 215,087 assertions. "Is this code
  tested?" already has a better answer here than in most projects, so
  the marginal information in a coverage number may be small.
- **The expensive half is genuinely expensive.** ~4 minutes cold, and
  it cannot be folded into the gate (the gate is its workload). Any
  workflow that wants fresh coverage pays that every time.
- **The cheap half is already automated.** `crap-cc-ratchet` runs on
  every gate, so "did I make something more complex" is answered
  without anyone reaching for anything. What remains to be shown is
  whether *reaching* adds something the ratchet does not.

So the honest position is: the instrument is sound, its place in the
loop is unknown, and we will find out by using it and writing down
what happened.

## The four candidate uses, as falsifiable predictions

| # | Use | Prediction | Status |
|---|---|---|---|
| 1 | **Before changing a function**: check CC + coverage; a high score argues for a characterization test first | Will change what gets written *sometimes*, most often on functions above CC 40 that the gate barely covers | untested |
| 2 | **After a change**: the coverage half as a check the CC ratchet cannot do | Will add little — the ratchet already catches complexity growth, and coverage moves slowly | untested |
| 3 | **Choosing where to work**: the 28-entry "CC > 20 and coverage < 50%" list as a refactoring queue | Most likely to pay, because it is a small standing list rather than a per-change cost | untested |
| 4 | **Reviewing**: a high score on touched code as a prompt to look harder | Unclear; risks becoming a number people learn to ignore | untested |

Prediction 3 is the one to try first: it needs no fresh run (the
ledger is checked in) and it is the only candidate whose cost is
already paid.

## What counts as evidence

**A decision that changed because of a CRAP number.** A test written
that would not have been written. A refactor scoped differently. A
review that caught something it would have missed. A function split
because the score made the case.

Not evidence: "the report was interesting", "the numbers look right",
"it found the complex functions" (we knew which those were).

**Record the null results.** A log that only contains the times a tool
helped will always show that the tool helps. If you ran it and it told
you nothing you did not already know, that is the most useful row in
the table.

## The log

One row per time the tool was consulted in the course of real work.

| Date | Situation | What was run | Cost | Did it change a decision? | Notes |
|---|---|---|---|---|---|
| — | *(no entries yet)* | | | | |

## When to decide

Review this file once there are **ten rows**, or at the next arc that
touches a function in the risk ledger, whichever comes first. The
decision to make then:

- Which of the four uses (if any) earned its cost — promote that one
  into the skill as a prescribed workflow rather than a candidate.
- Whether `collect-coverage` is worth scheduling. Today it is
  deliberately unscheduled and the risk ledger ages, with its
  provenance printed on every gate run as the mitigation. Scheduling
  it is a cost decision that needs the usage data this file is
  collecting — not a tool change.
- Whether the bands should follow crap4go and the original paper
  (1–5 / 5–30 / **30+**) instead of the looser reading this repo's
  report currently uses (0–30 / 30–60 / **60+**). Both agree 30 is a
  line; ours is gentler above it and blind below it. Measured here:
  446 functions are "crappy" by the strict reading, 249 are "high
  risk" by ours.

Until then the skill says the question is open, and that is the
accurate thing for it to say.
