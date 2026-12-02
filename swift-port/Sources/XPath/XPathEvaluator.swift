// XPathEvaluator.swift — evaluate compiled XPath IR against an env.
//
// Structurally mirrors the CL `eval-xpath-ir`:
//   - one switch over the IR head (vs CL's CASE)
//   - per-case helper for non-trivial dispatch (arithmetic, comparisons)
//   - environment-passed-explicitly (vs CL's *environment* dynamic var)
//
// Differences forced by Swift:
//   - errors via `throws` rather than CL's xpath-evaluation-error condition
//   - exhaustive enum match (compiler catches missing cases)
//   - generic arithmetic dispatch via the helper rather than a CLOS
//     generic-function tree (Swift doesn't have multi-dispatch)

import Foundation

/// Lexical environment for XPath evaluation. Tracks variable
/// bindings and the context-item. Threaded explicitly through every
/// call (vs CL's *environment* dynamic variable).
public struct XPathEnvironment {
    public var variables: [String: XPathValue]
    public var contextItem: XPathValue?

    public init(variables: [String: XPathValue] = [:],
                contextItem: XPathValue? = nil) {
        self.variables = variables
        self.contextItem = contextItem
    }

    /// Return a new environment with VARS overlaid on top of the
    /// existing bindings. Used by let / for / some / every.
    public func with(bindings: [(String, XPathValue)]) -> XPathEnvironment {
        var copy = self
        for (n, v) in bindings { copy.variables[n] = v }
        return copy
    }
}

public enum XPathEvaluationError: Error, CustomStringConvertible {
    case unboundVariable(String)
    case typeMismatch(String)
    case divisionByZero
    case unexpectedAtom(String)

    public var description: String {
        switch self {
        case .unboundVariable(let n): return "unbound variable: $\(n)"
        case .typeMismatch(let s): return "type mismatch: \(s)"
        case .divisionByZero: return "division by zero"
        case .unexpectedAtom(let s): return "unexpected atom in IR: \(s)"
        }
    }
}

public enum XPathEvaluator {

    /// Evaluate IR against ENV. Returns the XDM result value.
    /// Throws on type errors, unbound variables, etc.
    public static func eval(_ ir: XPathIR,
                            _ env: XPathEnvironment) throws -> XPathValue {
        switch ir {
        // --- Literals / variables ---
        case .literal(let s):
            return .string(s)
        case .number(let n):
            return .double(n)
        case .integer(let n):
            return .integer(n)
        case .variable(let name):
            guard let v = env.variables[name] else {
                throw XPathEvaluationError.unboundVariable(name)
            }
            return v
        case .contextItem:
            return env.contextItem ?? .empty

        // --- Arithmetic (§3.4) ---
        case .add(let a, let b):
            return try arithmetic(.add, eval(a, env), eval(b, env))
        case .subtract(let a, let b):
            return try arithmetic(.subtract, eval(a, env), eval(b, env))
        case .multiply(let a, let b):
            return try arithmetic(.multiply, eval(a, env), eval(b, env))
        case .divide(let a, let b):
            return try arithmetic(.divide, eval(a, env), eval(b, env))
        case .integerDivide(let a, let b):
            return try arithmetic(.integerDivide, eval(a, env), eval(b, env))
        case .modulo(let a, let b):
            return try arithmetic(.modulo, eval(a, env), eval(b, env))
        case .negate(let a):
            return try negate(try eval(a, env))

        // --- Value comparisons (§3.5.1) ---
        case .valueEqual(let a, let b):
            return .boolean(try valueCompare(.eq, try eval(a, env), try eval(b, env)))
        case .valueNotEqual(let a, let b):
            return .boolean(try valueCompare(.ne, try eval(a, env), try eval(b, env)))
        case .valueLessThan(let a, let b):
            return .boolean(try valueCompare(.lt, try eval(a, env), try eval(b, env)))
        case .valueLessOrEqual(let a, let b):
            return .boolean(try valueCompare(.le, try eval(a, env), try eval(b, env)))
        case .valueGreaterThan(let a, let b):
            return .boolean(try valueCompare(.gt, try eval(a, env), try eval(b, env)))
        case .valueGreaterOrEqual(let a, let b):
            return .boolean(try valueCompare(.ge, try eval(a, env), try eval(b, env)))

        // --- General comparisons (§3.5.2) ---
        case .generalEqual(let a, let b):
            return .boolean(try generalCompare(.eq, try eval(a, env), try eval(b, env)))
        case .generalNotEqual(let a, let b):
            return .boolean(try generalCompare(.ne, try eval(a, env), try eval(b, env)))
        case .generalLessThan(let a, let b):
            return .boolean(try generalCompare(.lt, try eval(a, env), try eval(b, env)))
        case .generalLessOrEqual(let a, let b):
            return .boolean(try generalCompare(.le, try eval(a, env), try eval(b, env)))
        case .generalGreaterThan(let a, let b):
            return .boolean(try generalCompare(.gt, try eval(a, env), try eval(b, env)))
        case .generalGreaterOrEqual(let a, let b):
            return .boolean(try generalCompare(.ge, try eval(a, env), try eval(b, env)))

        // --- Logical (§3.6) — short-circuit ---
        case .and(let a, let b):
            let av = try eval(a, env)
            if !av.effectiveBooleanValue { return .boolean(false) }
            return .boolean(try eval(b, env).effectiveBooleanValue)
        case .or(let a, let b):
            let av = try eval(a, env)
            if av.effectiveBooleanValue { return .boolean(true) }
            return .boolean(try eval(b, env).effectiveBooleanValue)

        // --- Conditional (§3.8) ---
        case .if(let cond, let thenIR, let elseIR):
            return try (eval(cond, env).effectiveBooleanValue
                          ? eval(thenIR, env)
                          : eval(elseIR, env))

        // --- Range (§3.3.1) ---
        case .range(let lo, let hi):
            let a = try eval(lo, env)
            let b = try eval(hi, env)
            guard case .integer(let ai) = a, case .integer(let bi) = b else {
                throw XPathEvaluationError.typeMismatch(
                    "'to' requires xs:integer operands")
            }
            if ai > bi { return .empty }
            return .sequence((ai...bi).map { .integer($0) })

        // --- Sequence constructor (`,`) ---
        case .sequence(let parts):
            var out: XPathSequence = []
            for p in parts {
                out.append(contentsOf: try eval(p, env).asSequence())
            }
            return XPathValue.fromSequence(out)

        // --- Let (§3.10) ---
        case .let(let bindings, let body):
            var sub = env
            for b in bindings {
                let v = try eval(b.value, sub)
                sub.variables[b.name] = v
            }
            return try eval(body, sub)

        // --- For (§3.7) — one binding for now (multi-binding lowers to nested) ---
        case .for(let bindings, let body):
            return try evaluateFor(bindings, body, env)

        // --- Some / Every (§3.9) ---
        case .some(let bindings, let body):
            return .boolean(try evaluateQuantified(.some, bindings, body, env))
        case .every(let bindings, let body):
            return .boolean(try evaluateQuantified(.every, bindings, body, env))
        }
    }

    // ---------------------------------------------------------------
    // Arithmetic dispatch — CL uses CLOS generics, Swift uses
    // explicit pattern-match on the value pair. The cases below
    // mirror tm:+, tm:-, tm:* etc.
    // ---------------------------------------------------------------

    private enum ArithOp { case add, subtract, multiply, divide, integerDivide, modulo }

    private static func arithmetic(_ op: ArithOp,
                                   _ a: XPathValue,
                                   _ b: XPathValue) throws -> XPathValue {
        // Promote integer/double per F&O §4.2.1 type-promotion rules.
        let (ad, bd, bothInt) = try promote(a, b)
        switch op {
        case .add:        return bothInt ? .integer(Int64(ad) + Int64(bd)) : .double(ad + bd)
        case .subtract:   return bothInt ? .integer(Int64(ad) - Int64(bd)) : .double(ad - bd)
        case .multiply:   return bothInt ? .integer(Int64(ad) * Int64(bd)) : .double(ad * bd)
        case .divide:
            // F&O §4.2.4: int/int yields decimal when divisible
            // without remainder, double otherwise. Simplified for the
            // port: always return a double.
            if bd == 0 { throw XPathEvaluationError.divisionByZero }
            return .double(ad / bd)
        case .integerDivide:
            if bd == 0 { throw XPathEvaluationError.divisionByZero }
            return .integer(Int64(truncatingIfNeeded: Int64(ad / bd)))
        case .modulo:
            if bd == 0 { throw XPathEvaluationError.divisionByZero }
            return bothInt
                ? .integer(Int64(ad).quotientAndRemainder(dividingBy: Int64(bd)).remainder)
                : .double(ad.truncatingRemainder(dividingBy: bd))
        }
    }

    private static func promote(_ a: XPathValue,
                                _ b: XPathValue) throws -> (Double, Double, Bool) {
        switch (a, b) {
        case (.integer(let ai), .integer(let bi)):
            return (Double(ai), Double(bi), true)
        case (.integer(let ai), .double(let bd)):
            return (Double(ai), bd, false)
        case (.double(let ad), .integer(let bi)):
            return (ad, Double(bi), false)
        case (.double(let ad), .double(let bd)):
            return (ad, bd, false)
        default:
            throw XPathEvaluationError.typeMismatch(
                "arithmetic operand is not numeric: \(a) / \(b)")
        }
    }

    private static func negate(_ v: XPathValue) throws -> XPathValue {
        switch v {
        case .integer(let n): return .integer(-n)
        case .double(let d): return .double(-d)
        case .decimal(let d): return .decimal(-d)
        default:
            throw XPathEvaluationError.typeMismatch("cannot negate \(v)")
        }
    }

    // ---------------------------------------------------------------
    // Comparisons
    // ---------------------------------------------------------------

    enum CompareOp { case eq, ne, lt, le, gt, ge }

    private static func valueCompare(_ op: CompareOp,
                                     _ a: XPathValue,
                                     _ b: XPathValue) throws -> Bool {
        // Value comparison: operands MUST be single items; type
        // mismatch is an error. We don't implement the full F&O
        // type-promotion rules — just numeric+numeric and string+string.
        switch (a, b) {
        case (.integer(let ai), .integer(let bi)):
            return apply(op, Double(ai), Double(bi))
        case (.integer(let ai), .double(let bd)):
            return apply(op, Double(ai), bd)
        case (.double(let ad), .integer(let bi)):
            return apply(op, ad, Double(bi))
        case (.double(let ad), .double(let bd)):
            return apply(op, ad, bd)
        case (.string(let as_), .string(let bs)):
            return apply(op, as_, bs)
        case (.boolean(let ab), .boolean(let bb)):
            return apply(op, ab ? 1 : 0, bb ? 1 : 0)
        default:
            throw XPathEvaluationError.typeMismatch(
                "value compare: incompatible operand types")
        }
    }

    private static func generalCompare(_ op: CompareOp,
                                       _ a: XPathValue,
                                       _ b: XPathValue) throws -> Bool {
        // Cartesian product: true if ANY pair satisfies. Used for
        // the unprefixed `=`, `<`, etc. operators in XPath.
        let xs = a.asSequence()
        let ys = b.asSequence()
        for x in xs {
            for y in ys {
                if (try? valueCompare(op, x, y)) == true {
                    return true
                }
            }
        }
        return false
    }

    private static func apply(_ op: CompareOp, _ a: Double, _ b: Double) -> Bool {
        switch op {
        case .eq: return a == b
        case .ne: return a != b
        case .lt: return a < b
        case .le: return a <= b
        case .gt: return a > b
        case .ge: return a >= b
        }
    }

    private static func apply(_ op: CompareOp, _ a: String, _ b: String) -> Bool {
        switch op {
        case .eq: return a == b
        case .ne: return a != b
        case .lt: return a < b
        case .le: return a <= b
        case .gt: return a > b
        case .ge: return a >= b
        }
    }

    // ---------------------------------------------------------------
    // For / quantified expressions
    // ---------------------------------------------------------------

    private static func evaluateFor(_ bindings: [XPathIR.Binding],
                                    _ body: XPathIR,
                                    _ env: XPathEnvironment) throws -> XPathValue {
        // for $x in seq1, $y in seq2 return body
        // = nested loop: for each binding, iterate; concatenate body results
        if bindings.isEmpty { return try eval(body, env) }
        let head = bindings[0]
        let tail = Array(bindings.dropFirst())
        let seq = try eval(head.value, env).asSequence()
        var out: XPathSequence = []
        for item in seq {
            let sub = env.with(bindings: [(head.name, item)])
            let part = try evaluateFor(tail, body, sub)
            out.append(contentsOf: part.asSequence())
        }
        return XPathValue.fromSequence(out)
    }

    private enum QuantOp { case some, every }

    private static func evaluateQuantified(_ op: QuantOp,
                                           _ bindings: [XPathIR.Binding],
                                           _ body: XPathIR,
                                           _ env: XPathEnvironment) throws -> Bool {
        if bindings.isEmpty {
            return try eval(body, env).effectiveBooleanValue
        }
        let head = bindings[0]
        let tail = Array(bindings.dropFirst())
        let seq = try eval(head.value, env).asSequence()
        switch op {
        case .some:
            for item in seq {
                let sub = env.with(bindings: [(head.name, item)])
                if try evaluateQuantified(.some, tail, body, sub) { return true }
            }
            return false
        case .every:
            for item in seq {
                let sub = env.with(bindings: [(head.name, item)])
                if !(try evaluateQuantified(.every, tail, body, sub)) {
                    return false
                }
            }
            return true
        }
    }
}
