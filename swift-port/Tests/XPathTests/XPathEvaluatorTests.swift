// XPathEvaluatorTests.swift — parity tests against the CL evaluator.
//
// Each case here mirrors an expression we've already run against the
// CL implementation. The goal is "do the structural and value-level
// semantics match?" — not full F&O conformance.

import XCTest
@testable import XPath

final class XPathEvaluatorTests: XCTestCase {

    // ----------------------------------------------------------------
    // Literals + variables
    // ----------------------------------------------------------------

    func testStringLiteral() throws {
        let r = try XPathEvaluator.eval(.literal("hello"), XPathEnvironment())
        XCTAssertEqual(r, .string("hello"))
    }

    func testIntegerLiteral() throws {
        let r = try XPathEvaluator.eval(.integer(42), XPathEnvironment())
        XCTAssertEqual(r, .integer(42))
    }

    func testUnboundVariable() {
        XCTAssertThrowsError(
            try XPathEvaluator.eval(.variable("missing"), XPathEnvironment())
        ) { error in
            guard case XPathEvaluationError.unboundVariable(let n) = error else {
                XCTFail("expected unbound-variable, got \(error)"); return
            }
            XCTAssertEqual(n, "missing")
        }
    }

    func testBoundVariable() throws {
        let env = XPathEnvironment(variables: ["x": .integer(7)])
        let r = try XPathEvaluator.eval(.variable("x"), env)
        XCTAssertEqual(r, .integer(7))
    }

    // ----------------------------------------------------------------
    // Arithmetic — matches CL evaluator results
    // ----------------------------------------------------------------

    func testBasicArithmetic() throws {
        // 1 + 2 * 3 = 7 (right precedence is in IR shape, not eval)
        let ir: XPathIR = .add(.integer(1), .multiply(.integer(2), .integer(3)))
        XCTAssertEqual(try XPathEvaluator.eval(ir, XPathEnvironment()),
                       .integer(7))
    }

    func testIntegerDivisionRoundsTowardZero() throws {
        let ir: XPathIR = .integerDivide(.integer(7), .integer(2))
        XCTAssertEqual(try XPathEvaluator.eval(ir, XPathEnvironment()),
                       .integer(3))
    }

    func testDivisionByZero() {
        let ir: XPathIR = .divide(.integer(1), .integer(0))
        XCTAssertThrowsError(try XPathEvaluator.eval(ir, XPathEnvironment())) {
            guard case XPathEvaluationError.divisionByZero = $0 else {
                XCTFail("expected division-by-zero, got \($0)"); return
            }
        }
    }

    func testNegate() throws {
        let ir: XPathIR = .negate(.integer(5))
        XCTAssertEqual(try XPathEvaluator.eval(ir, XPathEnvironment()),
                       .integer(-5))
    }

    // ----------------------------------------------------------------
    // Comparisons
    // ----------------------------------------------------------------

    func testValueEqualNumeric() throws {
        let ir: XPathIR = .valueEqual(.integer(3), .integer(3))
        XCTAssertEqual(try XPathEvaluator.eval(ir, XPathEnvironment()),
                       .boolean(true))
    }

    func testValueLessThanString() throws {
        let ir: XPathIR = .valueLessThan(.literal("abc"), .literal("xyz"))
        XCTAssertEqual(try XPathEvaluator.eval(ir, XPathEnvironment()),
                       .boolean(true))
    }

    func testGeneralEqualSequenceMatch() throws {
        // (1, 2, 3) = 2 → true (any item matches)
        let ir: XPathIR = .generalEqual(
            .sequence([.integer(1), .integer(2), .integer(3)]),
            .integer(2)
        )
        XCTAssertEqual(try XPathEvaluator.eval(ir, XPathEnvironment()),
                       .boolean(true))
    }

    // ----------------------------------------------------------------
    // Range + sequence + for
    // ----------------------------------------------------------------

    func testRange() throws {
        let ir: XPathIR = .range(.integer(1), .integer(5))
        let r = try XPathEvaluator.eval(ir, XPathEnvironment())
        XCTAssertEqual(r, .sequence([.integer(1), .integer(2), .integer(3),
                                     .integer(4), .integer(5)]))
    }

    func testForExpression() throws {
        // for $x in 1 to 3 return $x * $x → (1, 4, 9)
        let ir: XPathIR = .for(
            [.init(name: "x", value: .range(.integer(1), .integer(3)))],
            .multiply(.variable("x"), .variable("x"))
        )
        let r = try XPathEvaluator.eval(ir, XPathEnvironment())
        XCTAssertEqual(r, .sequence([.integer(1), .integer(4), .integer(9)]))
    }

    func testLetExpression() throws {
        // let $x := 10 return $x + 5 → 15
        let ir: XPathIR = .let(
            [.init(name: "x", value: .integer(10))],
            .add(.variable("x"), .integer(5))
        )
        XCTAssertEqual(try XPathEvaluator.eval(ir, XPathEnvironment()),
                       .integer(15))
    }

    func testIfTrueBranch() throws {
        let ir: XPathIR = .if(.valueGreaterThan(.integer(5), .integer(3)),
                              .literal("yes"),
                              .literal("no"))
        XCTAssertEqual(try XPathEvaluator.eval(ir, XPathEnvironment()),
                       .string("yes"))
    }

    func testSomeQuantified() throws {
        // some $x in (1, 2, 3) satisfies $x = 2 → true
        let ir: XPathIR = .some(
            [.init(name: "x", value: .sequence([.integer(1), .integer(2), .integer(3)]))],
            .valueEqual(.variable("x"), .integer(2))
        )
        XCTAssertEqual(try XPathEvaluator.eval(ir, XPathEnvironment()),
                       .boolean(true))
    }

    func testEveryQuantified() throws {
        // every $x in (2, 4, 6) satisfies $x mod 2 = 0 → true
        let ir: XPathIR = .every(
            [.init(name: "x", value: .sequence([.integer(2), .integer(4), .integer(6)]))],
            .valueEqual(.modulo(.variable("x"), .integer(2)), .integer(0))
        )
        XCTAssertEqual(try XPathEvaluator.eval(ir, XPathEnvironment()),
                       .boolean(true))
    }

    // ----------------------------------------------------------------
    // Short-circuit logical
    // ----------------------------------------------------------------

    func testAndShortCircuit() throws {
        // false and (1 div 0) → false (no division happens)
        let ir: XPathIR = .and(.literal("") , .divide(.integer(1), .integer(0)))
        // empty string has EBV false; second operand never evaluated.
        XCTAssertEqual(try XPathEvaluator.eval(ir, XPathEnvironment()),
                       .boolean(false))
    }

    func testOrShortCircuit() throws {
        // true or (1 div 0) → true (no division happens)
        let ir: XPathIR = .or(.literal("x"), .divide(.integer(1), .integer(0)))
        XCTAssertEqual(try XPathEvaluator.eval(ir, XPathEnvironment()),
                       .boolean(true))
    }
}
