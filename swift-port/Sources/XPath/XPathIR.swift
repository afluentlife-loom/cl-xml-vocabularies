// XPathIR.swift — the compiled-expression IR.
//
// The CL implementation uses keyword-tagged cons cells:
//
//   (:literal "hello")
//   (:number 42)
//   (:+ <ir> <ir>)
//   (:if <cond> <then> <else>)
//   (:filter <primary> <postfix-op>...)
//   (:inline-fn <params> <return-type> <body>)
//
// This translates to Swift as an indirect enum with associated values.
// One enum case per IR keyword. The `indirect` keyword lets cases
// hold the enum recursively without infinite-sized values.
//
// Note: this is a STRUCTURAL port — same nodes, same shape. It is
// NOT trying to be a faster IR or a more strongly-typed one. The
// research question is "does the IR translate cleanly?", not "what
// would an idiomatic Swift IR look like?". A real production port
// would likely use protocols + value-type cases (for visitor-pattern
// extensibility), or even GADT-shape via existential types.
//
// Coverage scope for the first slice:
//   - literals (string, number, true / false sentinels)
//   - variables
//   - arithmetic (+, -, *, div, idiv, mod, neg)
//   - value comparisons (eq, ne, lt, le, gt, ge)
//   - general comparisons (=, !=, <, <=, >, >=)
//   - logical (and, or)
//   - conditional (if/then/else)
//   - let bindings (XPath 3.0)
//   - for/return (XPath 2.0)
//   - sequence constructor (`,`)
//   - range (`to`)
//
// Deferred to later slices:
//   - paths (axis steps + node tests)
//   - filter / predicate / lookup / dynamic-call
//   - function calls (built-in + user-defined)
//   - inline functions + named function references
//   - cast / castable / treat / instance-of
//   - map + array constructors
//   - simple-map (`!`), string-concat (`||`), arrow (`=>`)

import Foundation

/// Compiled XPath expression — the parallel of the CL s-expression IR.
public indirect enum XPathIR: Equatable {
    // --- Primary expressions (§2.4.2) ---
    case literal(String)
    case number(Double)
    case integer(Int64)
    case variable(String)
    case contextItem

    // --- Arithmetic (§3.4) ---
    case add(XPathIR, XPathIR)
    case subtract(XPathIR, XPathIR)
    case multiply(XPathIR, XPathIR)
    case divide(XPathIR, XPathIR)
    case integerDivide(XPathIR, XPathIR)
    case modulo(XPathIR, XPathIR)
    case negate(XPathIR)

    // --- Value comparisons (§3.5.1) ---
    // Single-item-to-single-item, strict type rules.
    case valueEqual(XPathIR, XPathIR)
    case valueNotEqual(XPathIR, XPathIR)
    case valueLessThan(XPathIR, XPathIR)
    case valueLessOrEqual(XPathIR, XPathIR)
    case valueGreaterThan(XPathIR, XPathIR)
    case valueGreaterOrEqual(XPathIR, XPathIR)

    // --- General comparisons (§3.5.2) ---
    // Cartesian-product semantics across sequences.
    case generalEqual(XPathIR, XPathIR)
    case generalNotEqual(XPathIR, XPathIR)
    case generalLessThan(XPathIR, XPathIR)
    case generalLessOrEqual(XPathIR, XPathIR)
    case generalGreaterThan(XPathIR, XPathIR)
    case generalGreaterOrEqual(XPathIR, XPathIR)

    // --- Logical (§3.6) ---
    case and(XPathIR, XPathIR)
    case or(XPathIR, XPathIR)

    // --- Conditional (§3.8) ---
    case `if`(XPathIR, XPathIR, XPathIR)

    // --- Range (§3.3.1) ---
    case range(XPathIR, XPathIR)

    // --- Sequence constructor (`,`) ---
    case sequence([XPathIR])

    // --- For / Let expressions (§3.7 / §3.10) ---
    case `for`([Binding], XPathIR)    // bindings, body
    case `let`([Binding], XPathIR)    // bindings, body

    // --- Some / Every quantified expressions (§3.9) ---
    case some([Binding], XPathIR)
    case every([Binding], XPathIR)

    /// A let/for/some/every binding: name + IR for the value.
    public struct Binding: Equatable {
        public let name: String
        public let value: XPathIR

        public init(name: String, value: XPathIR) {
            self.name = name
            self.value = value
        }
    }
}
