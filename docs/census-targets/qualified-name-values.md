# Census target: qualified-name values (xs:QName, xs:NOTATION, and their derived types)

Consumed by `.claude/skills/judgment-census`. Opened 2026-09-05 for
the `notation` arc (XSLT30TS `notation` set, 1 pass / 22 fail at
`5fdfcf1`).

## Judgment
A qualified-name value is the pair {namespace name, local part} plus
a retained prefix; a lexical QName becomes one ONLY through a
namespace context — the node's in-scope namespaces for validated
content, the static context for constructors and casts, the schema
document's bindings for enumeration members — and two such values are
equal when namespace name and local part match, whatever the prefixes.

## Spec quotes (verbatim, with section numbers)
- XSD 1.1 Part 2 §3.3.18 (spec:xsd-11-2#QName): "The ·value space· of
  QName is the set of tuples {namespace name, local part}, where
  namespace name is an anyURI and local part is an NCName." "When
  QNames appear in an XML context, the bindings to be used in the
  ·lexical mapping· are those in the [in-scope namespaces] property of
  the relevant element."
- XSD 1.1 Part 2 §3.3.19 (spec:xsd-11-2#NOTATION): "The ·value space·
  of NOTATION is the set of QNames of notations declared in the
  current schema." "The lexical mapping rules for NOTATION are as
  given for QName in QName (§3.3.18)." "only datatypes ·derived· from
  NOTATION by specifying a value for ·enumeration· can be used to
  validate literals."
- XDM 3.1 §3.3.3 (spec:xdm-31#qnames-and-notations): "the value space
  for qualified names contains a local-name, an optional namespace
  URI, and an optional prefix. The prefix is used only when producing
  a lexical representation of the value" "two qualified names are
  equal if their local names and namespace URIs match, regardless
  whether they have the same prefix."
- F&O 3.1 §18.2 (spec:fn-31#constructor-qname-notation): "There is no
  constructor function for xs:NOTATION. Constructors are defined,
  however, for xs:QName, for types derived or constructed from
  xs:QName, and for types derived or constructed from xs:NOTATION.
  When converting from an xs:string, the prefix within the lexical
  xs:QName supplied as the argument is resolved to a namespace URI
  using the statically known namespaces from the static context. If
  the lexical xs:QName has no prefix, the namespace URI of the
  resulting expanded-QName is the default element/type namespace from
  the static context." "A dynamic error is raised [err:FONS0004] if
  the prefix is not bound in the static context."
- F&O 3.1 §19.1.8 (spec:fn-31#casting-to-qname-and-notation): "It is
  also possible to cast from xs:NOTATION to xs:QName, or from xs:QName
  to any type derived by restriction from xs:NOTATION. (Casting to
  xs:NOTATION itself is not allowed, because xs:NOTATION is an
  abstract type.) The resulting xs:QName or xs:NOTATION has the same
  prefix, local name, and namespace URI parts as the supplied value."
- F&O 3.1 §10.2.1 (spec:fn-31#func-NOTATION-equal): "Returns true if
  the two xs:NOTATION values have the same namespace URI and the same
  local part."

## Domain + closure argument
Axis 1, the value's TYPE: xs:QName · derived-from-QName · xs:NOTATION
(abstract, no values) · derived-from-NOTATION. Closed: XSD's atomic
hierarchy has exactly two qualified-name primitives and derivation by
restriction is the only way to add a type. Axis 2, the CONTEXT a
lexical form is read in: node (validated content) · static (constructor,
cast, literal) · schema document (enumeration members). Closed: those
are the three places a lexical QName can occur in this engine. Axis 3,
the QUESTION asked of the value: construct · cast · castable · typed
value · instance of (builtin / user type) · eq/ne · distinct-values ·
string(). Closed by enumeration of the operators F&O defines on the
family (§10.2, §18.2, §19.1.8) plus atomization.

## Edges
| edge | surface | regime | preprocess | refusal | observes | separator |
|---|---|---|---|---|---|---|
| E1 | validated node → typed value | node context | collapse ws | (validator) | lift returns bare xpath-qname, no kind / schema type | `instance of xs:NOTATION`, `instance of user:T` |
| E2 | annotation → type, stylesheet imports nothing | — | — | — | `%xsd-type-of-annotation` reads only `*in-scope-schema-vocabularies*` → untyped | 0303, 0501 (schema not imported) |
| E3 | node operand of `eq` | node context | atomize | XPTY0004 | `data(@a) eq @a` refuses: node side is a string | 0101, 0201 |
| E4 | `user:T('lit')` / `'lit' cast as user:T` | static context | resolve prefix (FONS0004) | FORG0001 | `cast-to-schema-type` parses with the builtin ancestor's parser: NOTATION has none → NaN | 0001, 0401–0404 |
| E5 | enumeration members of a QName-family type | schema document bindings | resolve each member | — | members kept as raw strings, compared as strings | 0401 (smokey:mp3 vs one:mp3) |
| E6 | `xs:QName(…) cast as user:T` / `castable` | — | — | XPTY0004 / XPST0080 | :qname source not castable to :other family | 0003, 0001 |
| E7 | `instance of xs:NOTATION` on a value | — | — | — | the keyword hierarchy / kind of the carrier | 0101–0502 |
| E8 | validator: enumeration facet on a QName-family type | node + schema contexts | — | XTTE1510 | no lexical parser → accept branch skips the facet | (controls) |
| E9 | grouping and keying: `for-each-group/@group-by`, `xsl:key/@use` + `key()` | node context | atomize | — | grouping keys nodes by STRING value and typed values by identity; the key index likewise | 0304, 0305 |

## Cell sources (mined, not invented)
XSLT30TS `notation` set: 0001–0004 (cast/construct), 0101–0103
(eq, instance of, no target namespace), 0201–0202, 0301–0305
(distinct-values, derived types), 0401–0404 (explicit construction,
prefixes differing with the same binding), 0501–0502 (schema not
imported), 0701–0702 (two target namespaces, same prefix). Plus the
author's controls: unbound prefix in a constructor (FONS0004), cast to
xs:NOTATION itself (XPST0080), a member outside the enumeration
(FORG0001), and the validator refusing a literal outside the
enumeration under strict.

## Oracles, per edge, with warrant
E1–E8: the gated XSLT30TS corpus (its expected outputs were written
against Saxon EE; warrant: gated corpus). Saxon HE cannot arbitrate
schema-aware cells (not schema-aware). Constructor/cast cells with no
corpus case: frozen-from-spec (§18.2 / §19.1.8 quoted above).

## Kill floor
`5fdfcf1`: `one:not1-NOTATION-enumeration-Type('one:mp3')` →
`FORG0001 … value :NAN violates :ENUMERATION`; `data(@filetype) eq
@filetype` → XPTY0004 QName vs string. Both must be rediscovered by
the cells before any novel finding is trusted.

## Ledgers to check first
`*xslt30-ceiling-sets*` (`notation` . 22 — a ceiling of 22 for a set
of 23 whose measured height is 1: the entry books FAILS? — read it),
the cast matrix `+cast-matrix+` / `+cast-target-families+`,
`+non-constructor-target-types+` (NOTATION → XPST0080 already),
`+cast-lexical-tests+` ("QName" . lex-qname-p).

## Expected friction
`cast-to-schema-type` and `validate-instance` sit at or near their CC
ceilings (validate-instance 197/199 after the QName arc); the
xpath-qname struct is a defstruct — adding a slot means a cold-only
verification cycle (the image cannot be restarted from a session);
`check-instance-of` / `schema-type-instance-of-p` read
`tv-schema-type`, so the schema type must travel on the value.
