<!-- made: ai-drafted -->
# Census target: HTTP/2 stream state × frame (RFC 9113 §5.1)

Consumed by `.claude/skills/judgment-census` (record `internal record of 2026-12-19`;
register rows `927`–`929`). This is the first network census and the first census whose
declaration is a statechart. The chart is `data/http2-stream-states.scxml`,
written from RFC 9113 §5.1, Figure 2 and its prose, and never recovered
from `src/net/http2`. The instrument is `src/net/http2/test/h8.lisp`
(RUN-H8).

## Judgment

Given the state of one stream, as one endpoint sees it, which frame of
which type arrives or leaves, in which direction, and with or without
END_STREAM, the judgment is the stream's next state, or the error the
frame is and its kind (connection or stream, and its code).

## Spec quotes (verbatim, with section numbers)

The tracked copy is `src/net/quic/specs/rfc9113.xml`. The chart carries
one `h2:cite` (a paragraph's pn) and one `h2:quote` per transition: 69
citations over 38 paragraphs. `CHECK-CHART-QUOTES` refuses any quote
that is missing from its paragraph, and it refuses below 60 citations.
These are the quotes the judgment's shape depends on:

- §5.1-4: "the END_STREAM flag is processed as a separate event to the
  frame that bears it". This is why a frame with END_STREAM is two
  events in the chart.
- §5.1-7.2.4 (idle): "Receiving any frame other than HEADERS or PRIORITY
  on a stream in this state MUST be treated as a connection error of
  type PROTOCOL_ERROR."
- §5.1-7.12.2 (half-closed (remote)): "If an endpoint receives additional
  frames, other than WINDOW_UPDATE, PRIORITY, or RST_STREAM, for a stream
  that is in this state, it MUST respond with a stream error of type
  STREAM_CLOSED."
- §5.1-7.14.3 (closed): "An endpoint MUST NOT send frames other than
  PRIORITY on a closed stream."
- §5.1-7.14.3: "An endpoint MAY treat receipt of any other type of frame
  on a closed stream as a connection error of type STREAM_CLOSED, except
  as noted below."
- §5.1-7.14.5: "An endpoint MUST minimally process and then discard any
  frames it receives in this state." This applies after sending
  RST_STREAM.
- §5.1-9: "The rules in this section only apply to frames defined in this
  document. Receipt of frames for which the semantics are unknown cannot
  be treated as an error".
- §5.1.1-2: "An endpoint that receives an unexpected stream identifier
  MUST respond with a connection error of type PROTOCOL_ERROR."
- §5.1.2-3: "An endpoint that receives a HEADERS frame that causes its
  advertised concurrent stream limit to be exceeded MUST treat this as a
  stream error of type PROTOCOL_ERROR or REFUSED_STREAM."

## Domain + closure argument

- **Contexts (13).** These are §5.1's seven states, refined where the
  prose depends on more than the state:
  - idle × {client, server} × {own, peer} (4), because "Sending a
    HEADERS frame as a client, or receiving a HEADERS frame as a server"
    depends on both role and initiator;
  - reserved (local) and reserved (remote);
  - open;
  - half-closed (local) and half-closed (remote);
  - closed × {END_STREAM both ways, RST sent, RST received, skipped}
    (4), because §5.1-7.14.4/5 treats them differently.

  Each context is reached by a path of chart events (`+CONTEXTS+`).
- **Frames (13).** These are §6's ten types, mined from the RFC by XPath
  (`SECTION-6-TYPES`), plus UNKNOWN. DATA and HEADERS can carry
  END_STREAM, which gives 13 variants.
- **Direction.** send or recv.
- **The promised stream (13 × 2).** A PUSH_PROMISE on another stream
  whose promised id is this one.
- **Bounds (3).** These are named states, not errors (register row `928`):
  the concurrency limit (§5.1.2-3) and identifier exhaustion for a
  client and for a server (§5.1.1-4).

The cells are 13 × 13 × 2 + 13 × 2 + 3 = **367**. `CHECK-CLOSURE` walks
every cell through the chart and refuses any cell that finds no
transition (a hole). It also refuses if any outcome goes unreached.
The domain is closed because the chart is: every state ends with its
paragraph's "any other frame" clause, and the planted-hole falsification
(below) shows that the check sees a missing one.

## Edges

| edge | surface (how a value arrives) | regime | preprocess | refusal | observes | separator |
|---|---|---|---|---|---|---|
| server recv | octets into `http2-receive`. Doors: `handle-frame` → `on-headers`/`finish-headers`, `on-data`, `on-rst-stream`, `on-window-update`, `on-priority-update`, `frame-on-ended-stream`; `check-frame-header` (frames.lisp) | §5.1 as the chart | frame decode, HPACK | `fail-stream` (RST_STREAM), `fail-connection` (GOAWAY) | the octets it writes back, and the stream's state | its own sends, composed as send events after the probe; a send the chart forbids is a divergence |
| server send | `send-field-block`, `flush-data`, `fail-stream` | §5.1-7.14.3 etc. | — | — | the same octets | as above |
| client recv | octets into `http2-client-receive` → `client-handle-frame`, `client-finish-block` | §5.1 as the chart | decode, HPACK | RST_STREAM / GOAWAY | octets out, `http2-message` and `http2-response` | an ended stream whose response changes (`:ended-changed`) |
| client send | `client-flush` | as server send | — | — | octets out | as above |

Consumers: none outside these doors. The h2spec runner (h6) observes
the same surfaces but is not part of this census, and this census does
not depend on the separate h2spec run (record `internal record of 2026-12-19`).

## Cell sources (mined, not invented)

- The frame types and END_STREAM carriers come from §6 of the tracked
  RFC, at run time.
- The contexts come from §5.1's state list and the conditions its prose
  names.
- The expectations come from the chart (`CHART-WALK`) and nothing else.
  `PERMITTED` widens closed-discretion to what §5.1-7.14.3 and
  §5.1-7.14.6 allow (stay closed, connection STREAM_CLOSED, connection
  PROTOCOL_ERROR). It widens refused to §5.1.2-3's two codes.
- The probe frames are the author's (`PROBE-FRAME`). A probe is one
  well-formed frame of the type; UNKNOWN is type 0xfa.
- Named payoff cells, which must be present: server closed-rst-received
  × DATA (F5), and server PRIORITY-SELF (F7).

## Oracles, per edge, with warrant

- **Spec text, frozen into the chart.** This is the only oracle, and
  the weaker warrant. There is no reference implementation here in the
  way Saxon is one for XPath.
- **h2spec is NOT used.** It checks RFC 7540, which differs on the one
  cell it would arbitrate (F7).
- **Declared divergences carry their own warrant.** F1–F5 cite the
  sentence outside §5.1 that the endpoint obeys instead.

## Kill floor

The known defect is the regime before **ee42d5d8c** ("A frame on a
stream whose two sides have both ended is now the connection error
STREAM_CLOSED"). In that regime, every frame on a stream that is not
open was the stream error STREAM_CLOSED.

- The kill-floor instrument (`internal record of 2026-12-19`) removes
  `frame-on-ended-stream` back to that regime (tools/falsify.lisp).
- With the removal, exactly 8 cells diverge: closed-es and
  closed-rst-sent × DATA/HEADERS × END_STREAM or not.
- The control (no removal) is byte-identical to the warm base table.

## Ledgers to check first

The net suites have no ledger of known divergences, only `skip`s for
absent tools (h3–h6). This census adds the first one: `+H8-DECLARED+`,
on a double ratchet. An undeclared divergence fails. A declared
missing-information or tension cell that stops diverging also fails. A
program-flaw or misreading rule with no diverging cell left fails too.

## Expected friction

- `client-handle-frame` is the largest function in client.lisp, so the
  CC ratchet bites any edit inside it. Extract helpers instead.
- h2spec checks RFC 7540, whose rules differ on PRIORITY
  self-dependency (F7), and the current answer on closed streams (F6)
  was set while taking h2spec to 146 of 146. Changing either against
  RFC 9113 alone risks an h2spec case this census cannot run, so they
  are R2 and R1, not corrections. (Not measured here.)

## What this target got wrong (written back after the run)

- **A SHOULD outcome.** The first chart had an outcome for §5.1-8's
  SHOULD ("SHOULD treat ... as a connection error"). CHECK-CLOSURE
  measured that no cell reaches it: every frame that SHOULD names is
  already decided by a MUST of its state. The outcome was removed, and
  the chart's header records why.
- **"The client ignores frames on idle streams" (H4)** was registered
  as a guess and was confirmed. It is a flaw, F9 (§5.1-7.2.4).
- **H3's class (c)**, the server resetting an idle stream for a
  self-dependent PRIORITY, is not RFC 9113 at all. The self-dependency
  rule is RFC 7540 §5.3.1, cited in the code as 9113. RFC 9113 §6.3-7
  says PRIORITY does not change state, and §6.4-7 forbids RST_STREAM
  on an idle stream (F7 → R2).
- **The instrument's first comparison ignored the endpoint's own
  replies.** A server answers within the same exchange, so expectations
  must compose the endpoint's sends. The first table scored "agree" on
  cells where the server then sent a forbidden RST_STREAM. This is the
  separator column above.
- **Lossy client observation.** `http2-message` hides a body that
  arrives before the headers, so `http2-response` is snapshotted too. A
  frame on an ended stream is observable only as a change to that
  stream's response (`:ended-changed`).
