# Swift port — synergy assessment

After porting a slice of XPath (literals, variables, arithmetic, value
+ general comparisons, logical, conditional, range, sequence
constructor, for / let / some / every) — 19 tests passing, ~500 lines
of Swift, single session of work. This is an honest assessment of
what carried over vs what needed Swift-idiomatic rewriting vs what
the port will eventually need from scratch.

## What carried over directly (high synergy)

### The IR shape

The CL keyword-tagged-cons IR translated 1:1 to a Swift `indirect
enum` with associated values. Every CL form `(:tag arg1 arg2 ...)`
becomes a Swift case `.tag(arg1, arg2, ...)`. No structural
reshaping was needed. The translation is so mechanical that a future
codegen could produce the Swift IR enum from the CL grammar.

```lisp
(:add <ir> <ir>)        →    case add(XPathIR, XPathIR)
(:if <c> <t> <e>)       →    case `if`(XPathIR, XPathIR, XPathIR)
(:for <bindings> <body>) →    case `for`([Binding], XPathIR)
```

### The dispatcher structure

CL's `(CASE (CAR IR) (:literal ...) (:variable ...) ...)` becomes
Swift's `switch ir { case .literal: ... case .variable: ... }`.
**Exhaustiveness checking is a Swift win** — the compiler catches a
missing case at compile time; CL silently falls through.

### Test cases

The CL test expressions translate directly. The structural-shape
parity is so high that you can read a CL test, mentally substitute
`.tag(...)` for `(:tag ...)`, and the Swift form is right. The
expected values match exactly (15 = 15, "hello" = "hello", etc.).

### The eval-as-pattern-match decomposition

Every eval helper (arithmetic, value-compare, general-compare,
for-loop, quantified) translates as a Swift function with the same
shape. The arithmetic helper is structurally identical to CL's `tm:+`
/ `tm:*` / etc. — a single switch over the operand types.

## What needed Swift-idiomatic rewriting (medium synergy)

### Values

CL's "everything is a value, types are discoverable at runtime"
becomes Swift's "values are strongly typed via an enum". The XDM
value space is the same, but the representation is stricter:

- CL `:true` / `:false` keywords → Swift `Bool`
- CL `nil` (empty sequence) → Swift `.empty` case (distinguished from
  `.sequence([])`)
- CL number unwrapping (`xt:unwrap` returns whatever it was wrapped
  around) → Swift requires explicit cases for `.integer` / `.double`
  / `.decimal`

The CL convention of unwrapping single-item sequences to bare values
(`(list 5)` → `5` for return purposes) requires explicit handling in
Swift via `XPathValue.fromSequence` — but once written, the
convention carries cleanly.

### Errors

CL's condition system (`(define-condition xpath-evaluation-error ...)`
plus `cl-xml-vocabularies/eval:xpath-evaluation-error` raised via
`error` and caught via `handler-case`) becomes Swift's
`Error`-conforming enum and `throws` / `do-catch`. The structural
information is preserved (error code, message), but the catch-by-class
pattern XSLT 3.0's `xsl:catch` uses needs reworking around Swift's
`catch let e as Specific` pattern.

### Environment threading

CL uses the `*environment*` dynamic variable + `*xpath-runtime*`
struct. Swift threads `XPathEnvironment` explicitly through every
call. Slightly more verbose, but the explicit threading is also more
honest about scope and easier to reason about. The CL approach is
better when many functions need the same environment (the dynamic
var is implicit); the Swift approach is better for testability
(every call's environment is visible at the call site).

### Decimal / numeric precision

The CL `xnum` precision-tracking story (xpath-decimal with explicit
precision tracking, NaN keywords, ±∞ sentinels) doesn't map to
Swift's `Foundation.Decimal` directly. A real port needs to either:

1. Reimplement xnum as a Swift struct preserving the precision-
   tracking discipline.
2. Adopt `Decimal` and accept the precision losses for now.
3. Use a Swift big-decimal package (e.g. SignalingDecimal or
   apple/swift-numerics).

The first slice cheats by using `Decimal` directly. For production
this would need addressing.

## What will need genuine rewrite (low synergy)

### The F&O library

The fn module (~30 files in `src/fn/`) is currently CL-idiomatic:
`(defun fn:|fold-left| (seq zero fn) ...)` with CL types and the CL
sequence protocol. Each function needs a Swift counterpart written
against Swift's stdlib. The semantics carry — the implementation
shape doesn't.

Estimated scope: ~3000-5000 lines of Swift, fairly mechanical
translation. Most of these functions are 5-20 lines each.

### The parser

CL uses `cl-yacc` for grammar + a hand-written lexer with regex-
table-driven dispatch. Swift options:

1. **Hand-rolled recursive-descent parser** — most idiomatic, also
   most work.
2. **swift-parsing** (point-free) — combinator-based, similar feel to
   CL's parse combinators.
3. **A separate yacc-like generator** — there are Swift parser
   generators but none are mature.

The grammar itself ports directly (it's a description, not code).
The lexer's regex table ports directly (the regex syntax is the
same). The yacc grammar would need re-expressing in whatever Swift
parser library is chosen.

Estimated scope: ~1500-2000 lines + parser-generator overhead.

### The navigator protocol

The CL navigator (`src/dom/navigator.lisp`) is a CLOS protocol with
implementations for cxml-stp, fxml, and s-xml. Swift's equivalent is
a protocol with associated types, but the *backends* are different —
Swift has Foundation's XML parser, FoundationXML, libxml2 via SwiftNIO,
or third-party libraries like SwiftSoup. No XPath-aware navigator
exists in Swift; we'd be the first.

Estimated scope: ~500 lines for the protocol + each backend a
separate implementation effort. The first backend (probably
FoundationXML) is the slowest; subsequent backends slot in.

### The compile / execute distinction

CL's compile-stylesheet → IR → eval-against-source pipeline ports
cleanly in structure. But the CL implementation leans heavily on:

- macro-driven code patterns (`with-xpath-arith-error`,
  `with-xpath-context`)
- dynamic dispatch for arithmetic, comparison, atomization
- protocol-based DOM access

Swift can express each of these but the expression is different:

- macros → property wrappers / result builders / generic functions
- multiple-dispatch → switch-on-type or generic constraints
- protocol-based DOM → also protocol-based, but with associated types

## Quantitative summary

Of the CL codebase that's *in scope* for an XPath port (excluding
XSLT, SPARQL, RDF, XSD, etc.):

| Component | CL lines | Swift port estimate | Effort multiplier |
|---|---|---|---|
| IR + Value types | ~200 | ~300 (this slice) | **1.5×** |
| Evaluator (arith / compare / control flow) | ~600 | ~500 (this slice) | **0.8×** |
| Path / step / axis evaluation | ~1400 | ~1500 (deferred) | 1.1× |
| F&O library | ~5000 | ~4000 | 0.8× |
| Lexer | ~400 | ~400 | 1.0× |
| Grammar | ~700 | ~700 | 1.0× |
| Type system (xs:* + schema) | ~2000 | ~1500 (deferred) | 0.75× |
| **Total core** | **~10300** | **~9000** | **0.87×** |

The Swift port is **smaller**, not larger, because Swift's exhaustive
enum dispatch + strong typing + Foundation's stdlib eat some CL
boilerplate. The CL implementation pays for runtime dispatch (CLOS
generics), keyword-tagged-list IR (slightly more wire bytes), and
case-by-case macros (`with-xpath-arith-error` is two lines per arith
op in CL).

## What the port reveals about the CL implementation

Doing the port surfaced a few CL-isms worth noting:

1. **The `:true` / `:false` keyword convention** is a CL workaround
   for not having a distinct boolean type without conflating with
   `t` / `nil`. Swift's `Bool` is what we'd have wanted all along.

2. **The "wrap in a list for sequence" / "unwrap single-item lists"
   conventions** are CL ergonomics. They're invisible in the source
   but they cost cognitive load — every function decides whether to
   wrap, every consumer decides whether to unwrap. A typed
   `XPathValue` enum eliminates the question.

3. **The CLOS-generic arithmetic dispatch** (xpath-add as a
   defgeneric with method dispatch) is genuinely cleaner in CL than
   the Swift equivalent. Adding a new operand type means adding a new
   method, vs Swift's "edit the switch in three places". Worth being
   honest that this is a CL win.

4. **Dynamic variables for context** (`*environment*`, `*xpath-
   runtime*`) trade explicit threading for implicit context. Net-net
   in CL this is positive (less boilerplate); in Swift the explicit
   threading is preferred for testability.

## What this run validates

- **The IR is portable.** A future codegen could mechanically
  produce the Swift IR from the CL form. That's a strong shape
  signal — the IR isn't a CL-ism, it's a genuine intermediate
  representation.

- **The evaluator structure is portable.** Pattern-match-on-head
  dispatch is the right shape for both languages.

- **The test cases are portable.** Same expressions, same expected
  values, no semantic translation required for the parts ported.

- **The F&O semantics are portable.** Same spec; same answers; just
  different implementation idioms.

- **The CL-specific machinery is mostly cosmetic.** Macros, dynamic
  vars, keyword booleans, list-as-everything — these are conveniences
  of the CL ecosystem that have Swift equivalents at similar costs.

## What this run doesn't tell us yet

- **The path / step / axis evaluator** is the largest chunk of the
  XPath core that wasn't ported here. It interacts heavily with the
  navigator protocol, which in turn depends on backend choice.
  Synergy here is harder to predict — the structure should carry,
  but the wire-level details depend on the DOM library.

- **Performance** — the Swift port hasn't been benchmarked. Swift's
  exhaustive enum dispatch should compile to a jump table; CL's CASE
  on cons-cell-head should compile to similar dispatch but the
  function-call overhead is higher. Rough expectation: Swift 2-5×
  faster on the same expressions, mostly from avoiding cons-cell
  allocation. But this is speculation until measured.

- **The XSLT layer** is deferred entirely. XSLT 3.0 adds substantial
  surface area (~10K more lines in CL). The port of XPath is a
  precondition; XSLT-on-top-of-Swift-XPath is the next conversation.

## Recommendation

Three positions are defensible:

**A. Keep going incrementally.** Each session adds another slice.
Next-up would be path/step/axis (with a minimal Foundation-XML
backend) — that's where the navigator-protocol port lives and the
gap between "Swift code that compiles" and "Swift code that
processes XML" closes.

**B. Pause and document the gap intentionally.** Write up the
structural translation rules — the IR mapping table, the value-shape
mapping table, the error-class mapping table — so a future
contributor (or a future-you with different time pressures) can
continue without re-discovering them.

**C. Commission a codegen.** The IR translation is so mechanical
that you could write a CL program that walks the CL IR definitions
and emits Swift enum cases. The evaluator dispatcher could similarly
be auto-generated from a per-case spec. The hand-written work would
shrink to "write the per-case body in idiomatic Swift". This is the
biggest leverage but the most upfront investment.

The slice that's running now is the floor. Everything else compounds
on it.
