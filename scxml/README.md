# scxml/ — SCXML 1.0 in the engine family

State Chart XML (SCXML) 1.0 (W3C Recommendation, 1 September 2015;
`specs/scxml-rec20150901.xml`) as a thin facade that answers the
specification exactly, over a statechart core whose parts are an API of
their own (decision of 2026-11-25; internal record of 2026-11-25's design, built by internal record of 2026-11-26).

## The systems

- `cl-xml-vocabularies-scxml`
  - the core (package `cl-xml-vocabularies-scxml/core`): the chart model
    and its builder protocol (`src/chart.lisp`), the data model protocol
    (`src/datamodel-protocol.lisp`), sessions, queues, the clock, the host
    and its loop cap, the run trace (`src/session.lisp`), and SCXML 1.0
    Appendix D's algorithm with SCXML 1.0 §3.13's document order for
    transition content (`src/algorithm.lisp`);
  - the policies: the XPath data model on one XDM document per session,
    written by XQuery Update (`src/xpath-datamodel.lisp`), and the null
    data model of SCXML 1.0 Appendix B.1 (`src/null-datamodel.lisp`);
  - the facade (package `cl-xml-vocabularies-scxml`): the document read
    into a chart (`src/reader.lisp`), executable content, send, cancel and
    invoke through the SCXML Event I/O Processor of SCXML 1.0 Appendix C.1
    (`src/executable.lisp`), the trace written out (`src/trace.lisp`,
    vocabulary `schema/scxml-trace.rnc`).
- `cl-xml-vocabularies-scxml/form-instance`: the XForms-instance data
  model, the project's own policy: a form's instance as the session's data
  model, written through the form's write path (`src/form-instance.lisp`).
- `cl-xml-vocabularies-scxml/machine`: reference-driven machines
  (internal record of 2026-11-29; David's handover "Reference-Driven State Machines for
  Loom", 2026-11-28), in `src/machine.lisp` with its vocabulary
  `urn:loom:machine` described by `schema/machine.xsd`. A machine's
  configuration c is projected by folding log entries through the
  definition version in force. A parent sets a reference r. The error e is
  the shortest path over the chart's configurations, computed with the
  core's own exit and entry sets. The layer also gives unviable-p, the
  state-legality gate, conflict entries, the deployment gate and
  migrate-by-event. The log is an in-memory fixture that Loom's store
  replaces. An object may hold one machine with `<parallel>` regions or
  several machines (internal record of 2026-12-02, which compared the two and decided
  nothing): unviable-p reads the machine's completion, setters conflict
  only within one region, and references and signals name the machine by
  `contract` where an object holds several.
- `cl-xml-vocabularies-scxml/test`: the gate's one `scxml` suite.

## The loop cap

SCXML 1.0 sets no bound on microsteps. A host does: `make-statechart-host
:macrostep-limit N` (2,000 by default) bounds each macrostep, never a
session's life, and exceeding it stops the session and signals
`macrostep-limit-exceeded`, a condition the host catches by its type. It is
a count, so a run reaches it at the same microstep every time; a host whose
charts take longer terminating macrosteps raises it.

## The separation rule

The engine depends on nothing here; every component of these systems lives
under `scxml/`; the gate reaches them through one entry, the suite `scxml`
in `tools/verify-everything.lisp`. `test/separation.lisp` guards all three.

## The golden traces

`test/golden/traces.xml` holds the run trace of every IRP test this system
passes and of the census charts, its SHA-256 pinned in `test/golden.lisp`:
the corpus the Rust and Swift interpreters will be held to, byte for byte.
