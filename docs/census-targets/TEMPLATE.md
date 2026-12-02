# Census target: <judgment name>

Consumed by `.claude/skills/judgment-census`. Every field below is
REQUIRED unless marked optional; the executing model must STOP and
report a hole rather than improvise one. The skill is the procedure;
this file is everything judgment-specific.

## Judgment
One sentence: what single decision does the spec declare?

## Spec quotes (verbatim, with section numbers)
The sentences the code's shape depends on. Extracted from the local
spec copies (tools/spec-prose.lisp), never paraphrased.

## Domain + closure argument
The finite enumeration, or the lattice (axes, chains). State WHY it
is closed. If it is not — say so; that refusal is the deliverable.

## Edges
| edge | surface (how a value arrives) | regime | preprocess | refusal | observes | separator |
One row per path. Surfaces, not functions.

## Cell sources (mined, not invented)
Where the representatives come from: corpus case names, spec grammar
boundary forms. Author additions allowed only on top.

## Oracles, per edge, with warrant
Who arbitrates each edge, and how strong the warrant is (Saxon >
gated corpus > frozen-from-spec). Never blend warrants.

## Kill floor
The KNOWN defect the instrument must rediscover before its novel
findings are trusted — with the commit/build that carries it.

## Ledgers to check first
The declaration lists that may already know the answer.

## Expected friction (optional but honest)
Ratchet pressure points, load-bearing behaviours near the change,
gated cases that assert current behaviour.
