# Superseded — see `../swift-xml-vocabularies/`

This directory is the exploratory Swift port of **2026-07-03**. Its IR
and evaluator have been carried forward into
`../swift-xml-vocabularies/`, which is now the live Swift target.

**Nothing here has been deleted.** It still builds and its nineteen
tests still pass. It is left in place so the merge can be reviewed
against the original rather than against a memory of it; delete it
whenever you are satisfied — git keeps it at `a64fd95` regardless.

## Why it was superseded rather than continued

It predates the August architectural work, and two layers had drifted
far enough to be replaced rather than reconciled:

- **The value model.** `.empty` and `.sequence([])` were two
  representations of the empty sequence, `.sequence` was a case of the
  item enum (so nested sequences were representable), and singletons
  were collapsed back to bare items on the way out. That cluster is
  the shape the engine's gap-32 "leaky boolean" repair removed.

- **The error model.** Errors were descriptive cases
  (`unboundVariable`, `typeMismatch`) carrying no spec codes. QT3
  asserts on codes, so this package could not be attached to the
  conformance oracle at all — which is the single thing the Hybrid
  most needs from the Swift side.

What *was* kept: the IR enum shape, the evaluator's switch structure,
the explicit environment threading (which was ahead of the CL engine),
and all nineteen tests, rewritten against the new types.

`SYNERGY-ASSESSMENT.md` here remains the best account of what carries
between the two languages, and its Recommendation C is the strategy
now being followed. A drift analysis is at
`../swift-xml-vocabularies/docs/PRIOR-ART.md`.
