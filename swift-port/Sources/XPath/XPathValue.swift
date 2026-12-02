// XPathValue.swift — XDM value representation.
//
// XPath / XQuery values are XDM (XML Data Model) items + sequences.
// CL repr: scalars are unwrapped CL values (string, integer, double),
// booleans are :true / :false keywords, sequences are CL lists,
// nodes are protocol-implementing structs (cxml-stp / fxml / s-xml).
//
// Swift port: a single enum with associated values covers every
// item kind; a sequence is just an array of items. This is more
// strongly-typed than CL's "everything is a value, sometimes wrapped"
// approach — pattern-matching against the cases is exhaustive at
// compile time.
//
// Mapping CL → Swift:
//
//   CL "string"          → .string("string")
//   CL 42                → .integer(42)
//   CL 3.14d0            → .double(3.14)
//   CL :true / :false    → .boolean(true / false)
//   CL nil (empty seq)   → .sequence([])
//   CL '(1 2 3)          → .sequence([.integer(1), .integer(2), .integer(3)])
//
// Nodes are deferred to a later port pass — the CL navigator
// protocol abstracts cxml-stp / fxml / s-xml; the Swift equivalent
// is sketched as a protocol-with-associated-types here but not
// implemented in this slice.

import Foundation

/// An XDM item — the atomic unit of an XPath sequence.
public enum XPathValue: Equatable {
    /// xs:string
    case string(String)
    /// xs:integer (plus xs:long / xs:int / xs:short — collapsed to
    /// Int64 here; full subrange dispatch is a later concern).
    case integer(Int64)
    /// xs:double / xs:float (collapsed; the F&O distinction matters
    /// for arithmetic edge cases but not for the structural port).
    case double(Double)
    /// xs:decimal — preserved as a (rational, precision) pair to
    /// match CL's xnum:make-xpath-decimal. Underlying repr is a
    /// Decimal for now; the precision-tracking story can come later.
    case decimal(Decimal)
    /// xs:boolean
    case boolean(Bool)
    /// An XDM sequence. CL flattens nested sequences automatically
    /// (a sequence-of-sequences is illegal in XPath); we enforce
    /// flatness at construction sites.
    case sequence([XPathValue])
    /// xs:anyURI — distinct from string per XPath type rules.
    case uri(String)
    /// The "empty sequence" — distinct from .sequence([]) only in
    /// that some F&O functions distinguish "no value supplied" from
    /// "supplied the empty sequence". For the port's first slice
    /// the two are interchangeable.
    case empty

    /// The XPath effective boolean value (§2.4.3). Used by xs:if,
    /// xs:and, xs:or, predicate truthiness. Mirrors CL's
    /// xpath-effective-boolean-value.
    public var effectiveBooleanValue: Bool {
        switch self {
        case .boolean(let b): return b
        case .string(let s): return !s.isEmpty
        case .integer(let n): return n != 0
        case .double(let d): return d != 0 && !d.isNaN
        case .decimal(let d): return d != 0
        case .uri(let s): return !s.isEmpty
        case .sequence(let xs):
            // EBV of a sequence: per spec, only valid for single-
            // item sequences (errors XPTY0004 otherwise). For the
            // port slice we collapse: empty → false, head only.
            if xs.isEmpty { return false }
            if xs.count == 1 { return xs[0].effectiveBooleanValue }
            // Multi-item sequence: spec says XPTY0004 unless the
            // first item is a node. We return false until node
            // support lands — keep things conservative.
            return false
        case .empty: return false
        }
    }
}

/// A flat XPath sequence: items in order, no nesting. The CL
/// implementation uses an opaque "is-this-a-range?" check to allow
/// 1-to-1000000 to remain lazy; the Swift port can use ArraySlice or
/// LazySequence later — for the slice, a plain [XPathValue] suffices.
public typealias XPathSequence = [XPathValue]

extension XPathValue {
    /// Flatten this value into a sequence. Atomic values become a
    /// one-item sequence; sequences are returned as-is.
    public func asSequence() -> XPathSequence {
        switch self {
        case .sequence(let xs): return xs
        case .empty: return []
        default: return [self]
        }
    }

    /// Wrap a CL-shaped Lisp sequence in an XPathValue. If the array
    /// is exactly one item, returns that item directly (matches CL's
    /// single-item unwrapping convention).
    public static func fromSequence(_ xs: XPathSequence) -> XPathValue {
        switch xs.count {
        case 0: return .empty
        case 1: return xs[0]
        default: return .sequence(xs)
        }
    }
}
