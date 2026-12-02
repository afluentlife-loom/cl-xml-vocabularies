// Marked.swift — the @ReviewAnchor layer, for src/swift-dom/anchor.lisp.
//
// DELIBERATELY DOES NOT COMPILE: `dup` is used as an id twice, which is
// `invalid redeclaration' once the macro expands, and that refusal is the
// whole mechanism. Nothing compiles this file — swift-syntax-xml only
// PARSES it, and the committed Marked.xml is that parse — so the duplicate
// is readable here and lets the suite assert that minting refuses it.

struct Counter {
    @ReviewAnchor("count-slot")
    var count = 0

    @ReviewAnchor("bump-fix")
    func bump() { }

    // the return-type overload pair: labels cannot separate these, and the
    // marker separates one of them without a disambiguator at all
    @ReviewAnchor("describe-int")
    func describe() -> Int { count }
    func describe() -> String { "\(count)" }

    // an unmarked control, to prove the derived layer still stands alone
    func plain() { }

    // a NON-MARKER attribute that also carries a string, and standing FIRST.
    // Matching attributes by position instead of by name mints the wrong id
    // from this one ("use bump") rather than returning nothing, which is the
    // case @available could not catch: its arguments hold no string at all.
    @Deprecated("use bump")
    @ReviewAnchor("deprecated-coexist")
    func bumpTwice() { }

    // another attribute beside the marker: the match must be by NAME
    @available(macOS 14, *)
    @ReviewAnchor("legacy-reset")
    func reset() { count = 0 }
}

@ReviewAnchor("dup")
func first() { }

@ReviewAnchor("dup")
func second() { }
