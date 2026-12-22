;;;; tools/fn40-check.lisp — the F&O 4.0 function slice, and the gate
;;;; that hides it from a 3.1 host.
;;;;
;;;; TWO THINGS ARE UNDER TEST AND THEY FAIL DIFFERENTLY:
;;;;
;;;;   1. THE ANSWERS. Every cell is taken from the REC's own Examples
;;;;      table, not invented — where F&O 4.0 prints
;;;;      `array:empty([ [] ])` => false, that pair is a cell. An
;;;;      example table is a specification's own test suite, and
;;;;      copying it is the cheapest way to be wrong in public rather
;;;;      than in private.
;;;;
;;;;   2. THE VISIBILITY. Every one of these functions must be
;;;;      XPST0017 under :3.1. A 3.1 processor that answers `fn:foot'
;;;;      is not a 3.1 processor, and an engine that quietly gained 22
;;;;      functions for every existing caller would be the
;;;;      silent-overpromise failure the whole 4.0 opt-in exists to
;;;;      avoid. So EVERY cell is run twice and its 3.1 answer is
;;;;      pinned as hard as its 4.0 answer.
;;;;
;;;; AND ONE MEET. The gate set is DERIVED (the set difference of the
;;;; two signature tables, restricted to what this engine has bound),
;;;; so it cannot drift from the tables — but it can drift from the
;;;; SUITE. The meet below requires every gated name to be exercised
;;;; by a cell, so implementing a 4.0 function and writing no cell for
;;;; it is a red rather than a silence.
;;;;
;;;; Run cold:  sbcl --dynamic-space-size 3072 --non-interactive \
;;;;              --eval '(asdf:load-system :cl-xml-vocabularies/impl)' \
;;;;              --load tools/fn40-check.lisp \
;;;;              --eval '(fn40-check:report)'

;; SPEC-COPIES (tools/spec-copies.lisp, internal record of 2026-12-01): a sub-check that reaches
;; a spec copy this tree lacks skips by the copy's name
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-COPIES")
    (asdf:load-system "cl-xml-vocabularies/spec-copies")))

(defpackage #:fn40-check
  (:use #:cl)
  (:local-nicknames (#:ck #:cl-xml-vocabularies/coercion-kernel))
  (:export #:check #:report #:*cells*))

(in-package #:fn40-check)

(defvar *failures* '())
(defvar *checks* 0)
(defvar *exercised* '()
  "Every 4.0-only SYMBOL a cell in this run actually called.")

(defun fail (fmt &rest args)
  (push (apply #'format nil fmt args) *failures*))

(defparameter *cells*
  ;; (NAMES EXPRESSION 4.0-ANSWER LABEL)
  ;;
  ;; NAMES is the set of gated functions the cell exercises, as
  ;; "prefix:local" — written down rather than inferred from the
  ;; expression text, because inferring it would mean parsing, and a
  ;; parser that missed a name would under-report exactly the coverage
  ;; the meet is checking.
  ;;
  ;; The 3.1 answer is not a column: it is XPST0017 for every cell
  ;; whose NAMES are non-empty, which is the point, and is asserted
  ;; from NAMES rather than repeated 40 times.
  '((("fn:identity")  "identity(1 to 3)"                   "(1 2 3)"   "REC: identity(1 to 10)")
    (("fn:identity")  "identity(())"                       "NIL"       "REC: identity(())")
    (("fn:identity")  "parse-xml('<r><a/></r>')!(identity(/) is /)" "(TRUE)"
                      "REC: the NODE is returned, not a copy")
    (("fn:void")      "count(void(1 to 10))"               "0"         "REC: void(1 to 1000000)")
    (("fn:foot")      "foot(1 to 5)"                       "5"         "REC: foot(1 to 5)")
    (("fn:foot")      "foot(())"                           "NIL"       "REC: foot(())")
    (("fn:foot")      "count(foot([1,2,3]))"               "1"         "an array is ONE item")
    (("fn:foot")      "name(foot(parse-xml('<r><a/><b/></r>')/r/*))" "b"
                      "the NODE, not its string-value (:item* convention)")
    (("fn:trunk")     "trunk(1 to 5)"                      "(1 2 3 4)" "REC: trunk(1 to 5)")
    (("fn:trunk")     "trunk('a')"                         "NIL"       "REC: trunk(\"a\")")
    ;; THIS CELL WAS WRONG FIRST TIME AND THE LABEL CAUGHT IT. It was
    ;; written "(1 2)", copied from a RUN rather than from the REC —
    ;; and that run predated the :item* convention, so the array was
    ;; still being atomised into its members and the engine really did
    ;; answer (1 2). The REC prints `trunk([ 1, 2, 3 ])` => `()`,
    ;; because an array is ONE item and a one-item sequence has no
    ;; trunk. An expectation taken from output asserts the bug.
    (("fn:trunk")     "trunk([1,2,3])"                     "NIL"       "REC: trunk([1,2,3]) is ()")
    (("fn:items-at")  "items-at(11 to 20, 4)"              "(14)"      "REC: items-at(11 to 20, 4)")
    (("fn:items-at")  "items-at(11 to 20, (7,3))"          "(17 13)"   "REC: $at ORDER wins, not input order")
    (("fn:items-at")  "items-at(11 to 20, (4 to 6))"       "(14 15 16)" "REC: items-at(11 to 20, 4 to 6)")
    (("fn:items-at")  "items-at((), 832)"                  "NIL"       "REC: items-at((), 832)")
    (("fn:items-at")  "items-at(11 to 20, 99)"             "NIL"       "REC: out of range is IGNORED, not an error")
    (("fn:items-at")  "name(items-at(parse-xml('<r><a/><b/></r>')/r/*, 1))" "a"
                      "the NODE, not its string-value")
    (("fn:replicate") "replicate(('A','B','C'), 3)"        "(A B C A B C A B C)" "REC: replicate")
    (("fn:replicate") "replicate((), 5)"                   "NIL"       "REC: replicate((), 5)")
    (("fn:replicate") "replicate(('A','B','C'), 0)"        "NIL"       "REC: $count 0")
    (("fn:replicate") "count(replicate(parse-xml('<r><a/></r>')/r, 6) | ())" "1"
                      "REC's note: nodes are NOT copied, so the union is 1")
    (("fn:insert-separator") "insert-separator(1 to 5, '|')" "(1 | 2 | 3 | 4 | 5)" "REC")
    (("fn:insert-separator") "insert-separator((), '|')"    "NIL"       "REC: insert-separator((), \"|\")")
    (("fn:insert-separator") "insert-separator('A','|')"    "(A)"       "REC: fewer than two items")
    (("fn:insert-separator") "insert-separator(1 to 3, ('x','y'))" "(1 x y 2 x y 3)"
                      "REC: the separator is a SEQUENCE")
    (("fn:slice")     "slice(('a','b','c','d','e'), 2, 4)" "(b c d)"   "REC: start 2 end 4")
    (("fn:slice")     "slice(('a','b','c','d','e'), 4, 3)" "(d c)"     "REC: end BEFORE start reverses")
    (("fn:slice")     "slice(('a','b','c','d','e'), 2, 5, 2)" "(b d)"  "REC: step 2")
    (("fn:slice")     "slice(('a','b','c','d','e'), 5, 2, -2)" "(e c)" "REC: negative step")
    (("fn:slice")     "slice(('a','b','c','d','e'), 2, 5, -2)" "NIL"   "REC: the empty case")
    (("fn:slice")     "slice(('a','b','c','d','e'), -2, 2)" "(d c b)"  "REC: negative start")
    (("fn:slice")     "slice(('a','b','c','d','e'), -4, -2, 2)" "(b d)" "REC: both negative, step 2")
    (("fn:slice")     "slice((1 to 5), 0, 0, 2)"           "(1 3 5)"   "REC: slice((1 to 5), step := 2)")
    (("fn:is-NaN")    "is-NaN(23)"                         "FALSE"     "REC: is-NaN(23)")
    (("fn:is-NaN")    "is-NaN('NaN')"                      "FALSE"     "REC: the STRING is not NaN")
    (("fn:is-NaN")    "is-NaN(number('twenty-three'))"     "TRUE"      "REC: is-NaN(number(...))")
    (("fn:is-NaN")    "is-NaN(math:sqrt(-1))"              "TRUE"      "REC: is-NaN(math:sqrt(-1))")
    (("array:empty")  "array:empty([])"                    "TRUE"      "REC: array:empty([])")
    (("array:empty")  "array:empty([[]])"                  "FALSE"     "REC: one member, which is an empty array")
    (("array:empty")  "array:empty([()])"                  "FALSE"     "REC: one member, which is ()")
    (("array:empty")  "array:empty(['a'])"                 "FALSE"     "REC: array:empty([\"a\",...])")
    (("array:foot")   "array:foot([5,6,7,8])"              "8"         "REC: array:foot")
    (("array:trunk")  "count(array:trunk([5]))"            "1"         "REC: one member in, EMPTY ARRAY out")
    (("array:items")  "array:items(['one',('two','three')])" "(one two three)" "REC: sequence member expands")
    (("array:items")  "array:items(['one',['two','three']])" "(one #(two three))"
                      "REC: ONE level — the nested array survives")
    (("array:split")  "count(array:split(array{1 to 5}))"  "5"         "REC: five single-member arrays")
    (("array:split")  "count(array:split([]))"             "0"         "REC: array:split([]) is ()")
    (("array:split")  "count(array:split([()]))"           "1"         "REC: array:split([()]) is [()]")
    (("array:split" "array:empty")
                      "deep-equal(['any array'], array:join(array:split(['any array'])))" "TRUE"
                      "REC: split then join is the identity")
    (("array:slice")  "array:slice(['a','b','c','d','e'], 2, 4)" "#(b c d)" "REC: array:slice start 2 end 4")
    (("array:slice")  "array:slice(['a','b','c','d','e'], -2, 2)" "#(d c b)" "REC: negative start")
    (("map:empty")    "map:empty(map{})"                   "TRUE"      "REC: map:empty({})")
    (("map:empty")    "map:empty(map{1:()})"               "FALSE"     "REC: map:empty({1: ()})")
    (("map:items")    "map:items(map{1:'yes',2:'no'})"     "(yes no)"  "REC: map:items")
    (("map:entries")  "count(map:entries(map{1:'yes',0:'no'}))" "2"    "REC: one single-entry map per pair")
    (("math:e")       "math:e()"                           "2.718281828459045d0"
                      "REC: the lexical representation it NAMES, not (exp 1)")
    (("math:sinh")    "math:sinh(1)"                       "1.1752011936438014d0" "REC: math:sinh(1)")
    (("math:cosh")    "math:cosh(0)"                       "1.0d0"     "REC: math:cosh(0)")
    (("math:tanh")    "math:tanh(1)"                       "0.7615941559557649d0" "REC: math:tanh(1)")
    (("math:cosh")    "math:cosh(xs:double('INF'))"        "+INF"      "REC note: cosh is EVEN, so INF not NaN")
    ;; the Rules' IEEE sinh, not the non-normative Notes' NaN (
    ;; spec:fn-40#id-function-signatures-notes “Notes”); NAN here until 2026-10-28, internal record of 2026-10-28 S9
    (("math:sinh")    "math:sinh(xs:double('INF'))"        "+INF"      "REC rule: IEEE 754 sinh(INF) is INF")
    (("math:sinh")    "math:sinh(xs:double('-INF'))"       "-INF"      "REC rule: IEEE 754 sinh(-INF) is -INF")
    (("math:tanh")    "math:tanh(xs:double('-INF'))"       "-1.0d0"    "REC note: tanh SATURATES")
    (("math:sinh")    "math:sinh(())"                      "NIL"       "empty in, empty out")
    ;; --- afl-f4 F1 (2026-10-11): the draft's Examples, `0x' rewritten
    ;; --- decimal (hexadecimal literals are 4.0 syntax this parser refuses)
    (("fn:graphemes") "graphemes('कत')"                    "(क त)"     "REC: graphemes(\"कत\")")
    (("fn:graphemes") "graphemes('')"                      "NIL"       "REC: graphemes(\"\")")
    (("fn:graphemes") "count(graphemes(char(128118) || char(8205) || char(128721)))" "1"
                      "REC: baby + ZWJ + stop sign, three characters, one grapheme")
    (("fn:graphemes") "count(graphemes('क' || char(2364) || char(8205) || char(2381) || 'त'))" "1"
                      "REC: UAX #29 GB9c (Unicode 15.1) — one cluster")
    (("fn:char")      "char('aacute')"                     "á"         "REC: char(\"aacute\")")
    (("fn:char")      "string-to-codepoints(char('NotEqualTilde'))" "(8770 824)"
                      "REC: a name may stand for two codepoints")
    (("fn:char")      "char(32)"                           " "         "REC: char(0x20)")
    (("fn:characters") "characters('Banana') => index-of('a')" "(2 4 6)" "REC")
    (("fn:characters") "characters(())"                    "NIL"       "REC: characters(())")
    ;; --- afl-f4 F2 (2026-10-11): the sequence family, the draft's
    ;; --- Examples where this XPath parser reads them. `fn:every' and
    ;; --- `fn:some' PREFIXED: the parser takes a bare `every(' for the
    ;; --- quantifier keyword (a parser defect, reported).
    (("fn:index-where") "index-where((0, 4, 9), boolean#1)" "(2 3)"   "REC")
    (("fn:take-while") "take-while(('Aardvark', 'Antelope', 'Bison'), starts-with(?, 'A'))"
                      "(Aardvark Antelope)"                          "REC")
    (("fn:subsequence-where") "subsequence-where(('Anna', 'Eliza', 'Freda', 'Gertrude'), starts-with(?, 'E'), starts-with(?, 'F'))"
                      "(Eliza Freda)"                                "REC: from E through F")
    (("fn:do-until")  "do-until(1, function($v, $p) { $v * 2 }, function($v, $p) { $v gt 100 })" "128"
                      "act, then test")
    (("fn:while-do")  "while-do(1, function($v) { $v lt 100 }, function($v) { $v * 2 })" "128"
                      "test, then act")
    ;; --- internal record of 2026-11-04 S3 (2026-11-04): new in the draft of 28 October 2026,
    ;; --- and its widenings to xs:integer
    (("fn:generate")  "generate(1, function($x) { $x + 1 })[1 to 5]" "(1 2 3 4 5)"
                      "REC (fn-40@2026-10-28): `generate(1, fn{.+1})[1 to 100] will deliver the first 100 positive integers and then terminate'")
    ;; internal record of 2026-11-15 S2: the draft of 11 November 2026's $actions form
    (("fn:update")    "serialize(map { 'title': 'Ida Wells', 'price': 39 } => update(function($n) { $n//price }, map { 'value': function($n) { $n * 2 } }), map { 'method': 'json' })"
                      "{\"title\":\"Ida Wells\",\"price\":78}"     "REC: `The value of the entry is replaced, and its key is retained.'")
    (("fn:unix-dateTime") "string(unix-dateTime(-1))"     "1969-12-31T23:59:59.999Z"
                      "REC: `A negative value denotes an instant before 1970-01-01T00:00:00Z'")
    (("fn:parse-csv") "parse-csv('x,y')?get(0, 1)"        ""
                      "REC: `If the value is less than one … the get function returns a zero-length string'")
    (("fn:partition") "partition((1, 2, 3, 4, 5), function($run, $item) { count($run) eq 2 }) ! array:size(.)"
                      "(2 2 1)"                                      "REC note: fixed-size groups")
    (("fn:scan")      "scan((1, 2, 3), 0, function($acc, $item) { $acc + $item }) ! ?*" "(0 1 3 6)"
                      "N+1 accumulators, $init first")
    (("fn:every")     "fn:every((1 = 1, 2 = 2, 3 = 4))"     "FALSE"     "REC")
    (("fn:some")      "fn:some((1 = 1, 2 = 2, 3 = 4))"      "TRUE"      "REC")
    (("fn:all-equal") "all-equal((1, 1.0, 1.0e0))"          "TRUE"      "REC")
    (("fn:all-different") "all-different((1, 1.0, 1.0e0))" "FALSE"     "REC")
    (("fn:duplicate-values") "duplicate-values((1, 2, 1, 1))" "(1)"     "each duplicate ONCE")
    (("fn:starts-with-subsequence") "starts-with-subsequence(1 to 10, 1 to 5)" "TRUE" "REC")
    (("fn:ends-with-subsequence") "ends-with-subsequence(1 to 10, 5 to 10)" "TRUE" "REC")
    (("fn:contains-subsequence") "contains-subsequence(1 to 10, (2, 4, 6))" "FALSE" "REC")
    (("fn:atomic-equal") "atomic-equal(3.1, 3.1e0)"         "FALSE"     "REC")
    (("fn:distinct-ordered-nodes") "distinct-ordered-nodes(parse-xml('<doc><a/><b/></doc>')//b | ()) ! name()"
                      "(b)"                                          "identity dedup, document order")
    (("fn:siblings")  "count(siblings(parse-xml('<r><a/><b/></r>')//b))" "2" "the children of the parent")
    (("array:index-where") "array:index-where([ 0, (), 4, 9 ], boolean#1)" "(3 4)" "REC")
    ;; --- afl-f4 F3 (2026-10-11): sorting; the records in 3.1 map syntax
    (("fn:sort-by")   "sort-by((1, 4, 6, 5, 3), ())"        "(1 3 4 5 6)" "REC: sort-by((1, 4, 6, 5, 3), ())")
    (("fn:sort-by")   "sort-by((1, -2, 5, 10, -10, 10, 8), map{ 'key': abs#1 })"
                      "(1 -2 5 8 10 -10 10)"                        "REC, `{…}' written map{…}")
    (("fn:sort-with") "sort-with((1, -2, 5, 10, -12, 8), function($a, $b) { abs($a) - abs($b) })"
                      "(1 -2 5 8 10 -12)"                           "REC, `fn' written function")
    (("array:sort-by") "array:sort-by([1, 4, 6, 5, 3], map{})" "#(1 3 4 5 6)" "REC, `{}' written map{}")
    (("array:sort-with") "array:sort-with([3, 1, 2], function($a, $b) { $a - $b })" "#(1 2 3)"
                      "members sorted by the comparator")
    ;; --- afl-f4 F4 (2026-10-11): map and array builders
    (("map:build")    "map:build(1 to 10, function($x) { $x mod 3 })?1" "(1 4 7 10)"
                      "REC, the focus function written function($x); combine by default")
    (("map:filter")   "map:keys(map:filter(map{ 1: 'Sunday', 2: 'Monday', 7: 'Saturday' }, function($k, $v) { $k = (1, 7) }))"
                      "(1 7)"                                       "REC, `{…}' written map{…}")
    (("array:build")  "array:build(1 to 5)"                 "#(1 2 3 4 5)" "REC")
    (("array:index-of") "array:index-of([ 10, 20, 30, 30, 20, 10 ], 20)" "(2 5)" "REC")
    ;; --- afl-f4 F5 (2026-10-11): functions as values
    (("fn:op")        "op('+')(2, 3)"                       "5"         "REC: op(\"+\") is fn($x, $y) { $x + $y }")
    (("fn:op")        "op('otherwise')((), 5)"              "5"         "a 4.0 operator, by its XPath 4.0 definition")
    (("fn:partial-apply") "partial-apply(substring#3, map{xs:positiveInteger(2): 2})('abcde', 3)" "bcd"
                      "argument 2 bound; the result takes 1 and 3")
    (("fn:type-of")   "type-of((1, 1.2, 2))"                "(xs:integer|xs:decimal)+" "REC")
    ;; --- afl-fa FA1 (2026-10-17): a built-in has no annotations
    (("fn:function-annotations") "count(function-annotations(true#0))" "0"
                      "REC: function-annotations(true#0) is ()")
    ;; --- afl-f4 F6 (2026-10-11): numbers and strings
    (("fn:parse-integer") "parse-integer('-FFFF_FFFF', 16)" "-4294967295" "REC")
    (("fn:divide-decimals") "string(divide-decimals(-10, 3)?remainder)" "-1" "REC, `{…}' written map{…}")
    (("fn:pad-string") "pad-string('abc', 8, map{ 'side': 'both', 'padding': '*' })" "**abc***"
                      "REC: the odd character at the end")
    (("fn:expanded-QName") "expanded-QName(QName('http://example.com/', 'person'))"
                      "Q{http://example.com/}person"                "REC")
    ;; --- spec:xpath-40#id-item-coercion-rules “Item Coercion Rules” RELABELING, and the arity checking it
    ;; --- unblocked (2026-09-21)
    ;;
    ;; THE REC'S OWN TWO-SIDED EXAMPLE. §3.4.2: "if a function
    ;; parameter is declared with an expected type of
    ;; xs:positiveInteger, then a call that supplies the literal value
    ;; 3 will succeed, whereas a call that supplies -3 will fail. This
    ;; differs from previous versions of this specification, where
    ;; BOTH these calls would fail." fn:replicate declares
    ;; xs:nonNegativeInteger, so it is that sentence with a function
    ;; attached — and the pair is why enforcing 4.0's declared types
    ;; needed the relabeling rule first.
    (("fn:replicate") "replicate((1,2),3)"  "(1 2 1 2 1 2)"
                      "REC §3.4.2: the literal 3 RELABELS to xs:nonNegativeInteger")
    (("fn:replicate") "replicate((1,2),0)"  "NIL"
                      "0 is in the value space; the boundary, not just the sign")
    (("fn:replicate") "replicate((1,2),-3)"
                      "ERROR: XPTY0004: function fn:replicate, argument 2: cannot convert -3 to xs:nonNegativeInteger"
                      "REC §3.4.2: and -3 FAILS — the other half of the same sentence")
    ;; RELABELING IS NOT CASTING, the REC's explicit non-example: the
    ;; xs:decimal 10.1 can be CAST to xs:integer and cannot be
    ;; RELABELED as one, because its datum is outside the value space.
    ;; A cast would truncate and answer yes, which is why the value
    ;; space is asked directly. fn:items-at declares xs:integer*.
    (("fn:items-at") "items-at((1,2,3),2)" "(2)"
                     "an integer needs no relabeling at all")
    (("fn:items-at") "items-at((1,2,3),1.5)"
                     "ERROR: XPTY0004: function fn:items-at, argument 2: cannot convert xs:decimal(\"1.5\") to xs:integer"
                     "REC §3.4.2: a decimal is NOT relabeled to xs:integer (10.1's rule)")
    ;; ARITY, which the signature index now decides from the 4.0 table
    ;; rather than from whatever the CL lambda list happened to allow.
    ;; Each is XPST0017 — §3.1.5's "the expanded QName and number of
    ;; arguments … do not match", the same answer as a name that does
    ;; not exist, because "the function" means name AND arity.
    (("fn:slice") "slice((1,2,3))" "(1 2 3)" "fn:slice#1 is declared (min arity 1)")
    (("fn:slice") "slice((1,2,3),1,2,3,4)" "XPST0017" "fn:slice#5 is NOT — declared arity tops out at 4")
    (("fn:void")  "void()"  "NIL"       "fn:void#0 is declared (its argument defaults to ())")
    (("fn:void")  "void(1,2)" "XPST0017" "fn:void#2 is not")
    (("fn:foot")  "foot()"  "XPST0017"  "fn:foot#0: the argument is required")
    (("array:empty") "array:empty([],1)" "XPST0017" "array:empty#2 is not declared")
    ;; --- fn:parse-uri, three rules the draft STATES and prints no
    ;; --- example for (2026-10-12). Its 27 examples are cells already
    ;; --- (CHECK-DRAFT-EXAMPLES); a variant on each of these three left
    ;; --- all 27 green, so each has a cell written from the sentence.
    (("fn:parse-uri") "parse-uri('http://a/b#x%20y')?fragment" "x y"
                      "spec:fn-40#func-parse-uri “fn:parse-uri”: `If a fragment is present, it is URI decoded'")
    (("fn:parse-uri") "parse-uri('http://a/b?k=a+b')?query-parameters?k" "a b"
                      "spec:fn-40#func-parse-uri “fn:parse-uri”: form decoding, a plus sign is a space — `applied to query parameters only'")
    (("fn:parse-uri") "parse-uri('http://a/a+b')?path" "/a+b"
                      "spec:fn-40#func-parse-uri “fn:parse-uri”: `a plus sign has no special meaning elsewhere in a URI'")
    (("fn:parse-uri") "count(parse-uri('http://u:pw@h/')?userinfo)" "0"
                      "spec:fn-40#func-parse-uri “fn:parse-uri”: userinfo with a non-empty password `is discarded'")
    (("fn:parse-uri") "parse-uri('http://u:pw@h/', map{'allow-deprecated-features': true()})?userinfo" "u:pw"
                      "spec:fn-40#func-parse-uri “fn:parse-uri”: `unless the allow-deprecated-features option is true'")
    ;; --- fn:build-uri: the draft prints ONE example, which exercises the
    ;; --- scheme, the host and the path field. The four encodings and
    ;; --- the authority are stated in prose only; a cell each, written
    ;; --- from the sentence.
    (("fn:build-uri") "build-uri(map{'scheme':'https','host':'h','path-segments':('','a b','c/d','e?f')})"
                      "https://h/a%20b/c%2Fd/e%3Ff"
                      "spec:fn-40#func-build-uri “fn:build-uri”: a path segment's space, solidus and question mark are escaped")
    (("fn:build-uri") "build-uri(map{'scheme':'mailto','path-segments':('a b')})" "mailto:a b"
                      "spec:fn-40#func-build-uri “fn:build-uri”: `If the URI is non-hierarchical, no encoding is performed on the segments'")
    (("fn:build-uri") "build-uri(map{'scheme':'https','host':'h','path':'/p','query-parameters':map{'k':'a=b+c'}})"
                      "https://h/p?k=a%3Db%2Bc"
                      "spec:fn-40#func-build-uri “fn:build-uri”: a query parameter's equal sign and plus sign are escaped")
    (("fn:build-uri") "build-uri(map{'scheme':'https','host':'h','path':'/p','fragment':'x y/z?'})"
                      "https://h/p#x%20y/z?"
                      "spec:fn-40#func-build-uri “fn:build-uri”: a fragment keeps its solidus and question mark")
    (("fn:build-uri") "build-uri(map{'scheme':'https','userinfo':'u','host':'h','port':8443,'path':'/p'})"
                      "https://u@h:8443/p"
                      "spec:fn-40#func-build-uri “fn:build-uri”: the authority from userinfo, host and port")
    (("fn:build-uri") "build-uri(map{'scheme':'https','host':'h','port':443,'path':'/p'}, map{'omit-default-ports':true()})"
                      "https://h/p"
                      "spec:fn-40#func-build-uri “fn:build-uri”: omit-default-ports drops https's 443")
    ;; --- The CSV functions (2026-10-12). Written from the draft's
    ;; --- sentences (spec:fn-40#csv-functions “Functions on CSV Data”), a newline spelled
    ;; --- codepoints-to-string(10): see *DRAFT-EXAMPLE-FUNCTIONS* for why
    ;; --- the draft's own examples cannot carry these.
    (("fn:csv-to-arrays") "csv-to-arrays('a,b' || codepoints-to-string(10) || 'c,d,e')" "(#(a b) #(c d e))"
                          "spec:fn-40@2026-09-15#func-csv-to-arrays “fn:csv-to-arrays”: one array a row; rows may differ in length")
    (("fn:csv-to-arrays") "csv-to-arrays('a,b' || codepoints-to-string((13,10)) || 'c' || codepoints-to-string(13) || 'd')"
                          "(#(a b) #(c) #(d))"
                          "spec:fn-40#csv-functions “Functions on CSV Data”: CR and CRLF are normalized to a newline")
    (("fn:csv-to-arrays") "csv-to-arrays('\"a,1\",\"b \"\"q\"\"\"')" "(#(a,1 b \"q\"))"
                          "spec:fn-40#csv-field-quoting “Field quoting”: a quoted field keeps its separator; a doubled quote is one")
    (("fn:csv-to-arrays") "csv-to-arrays(',a,,' || codepoints-to-string(10) || ',')" "(#( a  ) #( ))"
                          "spec:fn-40@2026-09-15#func-csv-to-arrays “fn:csv-to-arrays”: an empty field is a zero-length string")
    (("fn:csv-to-arrays") "array:size(csv-to-arrays('a' || codepoints-to-string((10,10)) || 'b')[2])" "0"
                          "spec:fn-40@2026-09-15#func-csv-to-arrays “fn:csv-to-arrays”: a blank row is the empty array")
    (("fn:csv-to-arrays") "count(csv-to-arrays('a' || codepoints-to-string(10)))" "1"
                          "spec:fn-40@2026-09-15#func-csv-to-arrays “fn:csv-to-arrays”: `No blank row occurs after the final newline'")
    (("fn:csv-to-arrays") "csv-to-arrays('a;b', map{'separator': ';'})" "(#(a b))"
                          "spec:fn-40@2026-09-15#func-csv-to-arrays “fn:csv-to-arrays”: the separator option")
    (("fn:csv-to-arrays") "csv-to-arrays('|a,b|,c', map{'quote-character': '|'})" "(#(a,b c))"
                          "spec:fn-40@2026-09-15#func-csv-to-arrays “fn:csv-to-arrays”: the quote-character option")
    (("fn:csv-to-arrays") "csv-to-arrays('#x' || codepoints-to-string(10) || 'a', map{'comment-marker': '#'})" "(#(a))"
                          "spec:fn-40#csv-comments “Comments”: a row starting with the comment marker is discarded")
    (("fn:csv-to-arrays") "csv-to-arrays(' a , b ', map{'trim-whitespace': true()})" "(#(a b))"
                          "spec:fn-40@2026-09-15#func-csv-to-arrays “fn:csv-to-arrays”: trim-whitespace trims unquoted fields")
    (("fn:csv-to-arrays") "csv-to-arrays(' a , b ')" "(#( a   b ))"
                          "spec:fn-40@2026-09-15#func-csv-to-arrays “fn:csv-to-arrays”: and by default leaves them intact")
    (("fn:parse-csv") "parse-csv('n,c' || codepoints-to-string(10) || 'x,y', map{'header': true()})?columns" "(n c)"
                      "spec:fn-40#parsed-csv-structure-record “Record fn:parsed-csv-structure-record”: header true takes the names from the first row")
    (("fn:parse-csv") "parse-csv('n,c' || codepoints-to-string(10) || 'x,y', map{'header': true()})?rows" "#(x y)"
                      "spec:fn-40#parsed-csv-structure-record “Record fn:parsed-csv-structure-record”: and omits that row")
    (("fn:parse-csv") "parse-csv('n,c' || codepoints-to-string(10) || 'x,y', map{'header': true()})?column-index?c" "2"
                      "spec:fn-40#parsed-csv-structure-record “Record fn:parsed-csv-structure-record”: column-index maps a name to its 1-based position")
    (("fn:parse-csv") "count(parse-csv('n,c')?columns)" "0"
                      "spec:fn-40#parsed-csv-structure-record “Record fn:parsed-csv-structure-record”: header false (the default): no column names")
    (("fn:parse-csv") "parse-csv('x,y', map{'header': ('p', 'q')})?get(1, 'q')" "y"
                      "spec:fn-40#parsed-csv-structure-record “Record fn:parsed-csv-structure-record”: get by a supplied column name")
    (("fn:parse-csv") "parse-csv('x,y')?get(1, 2)" "y"
                      "spec:fn-40#parsed-csv-structure-record “Record fn:parsed-csv-structure-record”: get by position")
    (("fn:parse-csv") "string-length(parse-csv('x,y')?get(9, 9))" "0"
                      "spec:fn-40#parsed-csv-structure-record “Record fn:parsed-csv-structure-record”: out of range, `the get function returns a zero-length string'")
    (("fn:parse-csv") "parse-csv('a,b,c' || codepoints-to-string(10) || 'd', map{'select-columns': (3, 1, 1)})?rows"
                      "(#(c a a) #( d d))"
                      "spec:fn-40#func-parse-csv “fn:parse-csv”: select-columns reorders, duplicates, and pads a short row")
    (("fn:parse-csv") "parse-csv('a,b' || codepoints-to-string(10) || 'c,d,e' || codepoints-to-string(10) || 'f', map{'trim-rows': true()})?rows"
                      "(#(a b) #(c d) #(f ))"
                      "spec:fn-40#func-parse-csv “fn:parse-csv”: trim-rows gives every row the first row's length")
    (("fn:parse-csv") "parse-csv(' n ,\"\"' || codepoints-to-string(10) || 'x,y', map{'header': true()})?columns ! string-length(.)"
                      "(1 0)"
                      "spec:fn-40#parsed-csv-structure-record “Record fn:parsed-csv-structure-record”: header names are trimmed; a zero-length one is retained")
    (("fn:csv-to-xml") "csv-to-xml('n,c' || codepoints-to-string(10) || 'x,y', map{'header': true()})//*:field/@column/string()"
                       "(n c)"
                       "spec:fn-40#func-csv-to-xml “fn:csv-to-xml”: a field carries its column's name")
    (("fn:csv-to-xml") "csv-to-xml('n,c' || codepoints-to-string(10) || 'x,y', map{'header': true()})/*/*/local-name()"
                       "(columns rows)"
                       "spec:fn-40#csv-represent-as-xml “Representing CSV data as XML”: columns, then rows")
    (("fn:csv-to-xml") "csv-to-xml('x,y')/*/*/local-name()" "(rows)"
                       "spec:fn-40#csv-represent-as-xml “Representing CSV data as XML”: with no column names the columns element is absent")
    (("fn:csv-to-xml") "string(namespace-uri(csv-to-xml('x')/*))" "http://www.w3.org/2005/xpath-functions"
                       "spec:fn-40#func-csv-to-xml “fn:csv-to-xml”: the elements are in the F&O namespace")
    (("fn:csv-to-xml") "count(csv-to-xml('x,y', map{'header': ('', 'q', '')})//*:column)" "2"
                       "spec:fn-40#csv-represent-as-xml “Representing CSV data as XML”: column elements up to the last non-empty name")
    (("fn:csv-to-xml") "count(csv-to-xml('x,y', map{'header': ('', 'q', '')})//*:field/@column)" "1"
                       "spec:fn-40#csv-represent-as-xml “Representing CSV data as XML”: no column attribute for a field whose column has no name")
    (("fn:parse-csv") "map:size(parse-csv('x', map{'header': ('a', '', 'a', 'b')})?column-index)" "2"
                      "spec:fn-40#parsed-csv-structure-record “Record fn:parsed-csv-structure-record”: no entry for a zero-length or a repeated name")
    (("fn:parse-csv") "parse-csv('x', map{'header': ('a', '', 'a', 'b')})?column-index?b" "4"
                      "spec:fn-40#parsed-csv-structure-record “Record fn:parsed-csv-structure-record”: and the position is the name's own")
    (("fn:csv-to-xml") "count(csv-to-xml(()))" "0"
                       "spec:fn-40#func-csv-to-xml “fn:csv-to-xml”: the empty sequence in, the empty sequence out")
    ;; --- the element-to-map family (spec:fn-40#xml-to-json-mappings “Converting elements to maps”, 2026-10-12) ---
    (("fn:element-to-map-plan") "deep-equal(element-to-map-plan(parse-xml('<a><b>3</b><b>4</b></a>')), map{'a': map{'layout':'list','child':'b','type':()}, 'b': map{'layout':'simple','child':(),'type':'integer'}})" "TRUE"
     "spec:fn-40#func-element-to-map-plan “fn:element-to-map-plan”: the draft's first example, a list of integers")
    (("fn:element-to-map-plan") "count(element-to-map-plan(parse-xml('<a>03</a>'))?a?type)" "0"
     "spec:fn-40#id-inferring-data-type “Inferring a data type”: a leading zero selects string, which is omitted")
    (("fn:element-to-map-plan") "element-to-map-plan(parse-xml('<a><b>1.5</b><b>2</b></a>'))?b?type" "decimal"
     "spec:fn-40#id-inferring-data-type “Inferring a data type”: decimal when every string is one")
    (("fn:element-to-map-plan") "element-to-map-plan(parse-xml('<a><b>1e3</b><b>2</b></a>'))?b?type" "double"
     "spec:fn-40#id-inferring-data-type “Inferring a data type”: otherwise double")
    (("fn:element-to-map-plan") "element-to-map-plan(parse-xml('<a><b>true</b><b>0</b></a>'))?b?type" "boolean"
     "spec:fn-40#id-inferring-data-type “Inferring a data type”: boolean when not all are numbers")
    (("fn:element-to-map-plan") "count(element-to-map-plan(parse-xml('<a><b>INF</b><b>2</b></a>'))?b?type)" "0"
     "spec:fn-40#id-inferring-data-type “Inferring a data type”: an infinity is not a number here")
    (("fn:element-to-map-plan") "element-to-map-plan(parse-xml('<a/>'))?a?layout" "empty"
     "spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan”: no children, no attributes")
    (("fn:element-to-map-plan") "element-to-map-plan(parse-xml('<a x=\"1\"/>'))?a?layout" "empty-plus"
     "spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan”: no children, attributes")
    (("fn:element-to-map-plan") "element-to-map-plan(parse-xml('<a x=\"1\">t</a>'))?a?layout" "simple-plus"
     "spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan”: text only, attributes")
    (("fn:element-to-map-plan") "element-to-map-plan(parse-xml('<a><b/><c/></a>'))?a?layout" "record"
     "spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan”: children uniquely named")
    (("fn:element-to-map-plan") "element-to-map-plan(parse-xml('<a><b/></a>'))?a?layout" "record"
     "spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan”: one child is no list")
    (("fn:element-to-map-plan") "element-to-map-plan(parse-xml('<a><b/><b/><c/></a>'))?a?layout" "sequence"
     "spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan”: otherwise sequence")
    (("fn:element-to-map-plan") "element-to-map-plan(parse-xml('<a>x<b/></a>'))?a?layout" "mixed"
     "spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan”: text beside elements")
    (("fn:element-to-map-plan") "element-to-map-plan((parse-xml('<a><b/></a>'), parse-xml('<a x=\"1\"><b/><b/></a>')))?a?layout" "list-plus"
     "spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan”: the elements of one name are judged together")
    (("fn:element-to-map-plan") "element-to-map-plan(parse-xml('<a xmlns:xsi=\"http://www.w3.org/2001/XMLSchema-instance\" xsi:nil=\"true\"/>'))?a?layout" "mixed"
     "spec:fn-40#id-xsi-attributes “Attributes in the xsi namespace”: every element of the name is xsi:nil")
    (("fn:element-to-map-plan") "element-to-map-plan(parse-xml('<a xmlns:xsi=\"http://www.w3.org/2001/XMLSchema-instance\" xsi:type=\"x\"/>'))?a?layout" "empty"
     "spec:fn-40#id-xsi-attributes “Attributes in the xsi namespace”: xsi attributes are not attributes here")
    (("fn:element-to-map-plan") "element-to-map-plan(parse-xml('<a id=\"42\"/>'))?('@id')?type" "integer"
     "spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan”: an attribute name has an entry")
    (("fn:element-to-map-plan") "map:contains(element-to-map-plan(parse-xml('<a id=\"x\"/>')), '@id')" "FALSE"
     "spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan”: a string attribute's entry is omitted")
    (("fn:element-to-map") "count(element-to-map(()))" "0"
     "spec:fn-40#func-element-to-map “fn:element-to-map”: the empty sequence in, the empty sequence out")
    (("fn:element-to-map") "element-to-map(parse-xml('<a>12</a>'))?a instance of xs:integer" "TRUE"
     "spec:fn-40#id-selecting-element-layout “Selecting an element layout”: a planless element is planned from itself")
    (("fn:element-to-map") "element-to-map(parse-xml('<a>03</a>'))?a instance of xs:untypedAtomic" "TRUE"
     "spec:fn-40#element-and-attribute-content “Element and Attribute Content”: no prescribed type, untypedAtomic")
    (("fn:element-to-map") "map:keys(element-to-map(parse-xml('<a xmlns=\"u\"><b xmlns=\"\"/></a>'))?*)" "(Q{}b)"
     "spec:fn-40#func-element-to-map “fn:element-to-map”: a child in no namespace under one in a namespace")
    (("fn:element-to-map") "map:keys(element-to-map(parse-xml('<a xmlns=\"u\"><b/></a>'))?*)" "(b)"
     "spec:fn-40#element-and-attribute-names “Element and Attribute Names”: a child in its parent's namespace is its local name")
    (("fn:element-to-map") "map:keys(element-to-map(parse-xml('<a xmlns=\"u\"><b/></a>'), map{'name-format':'eqname'})?*)" "(Q{u}b)"
     "spec:fn-40#element-and-attribute-names “Element and Attribute Names”: eqname")
    (("fn:element-to-map") "map:keys(element-to-map(parse-xml('<p:a xmlns:p=\"u\"/>'), map{'name-format':'lexical'}))" "(p:a)"
     "spec:fn-40#element-and-attribute-names “Element and Attribute Names”: lexical")
    (("fn:element-to-map") "map:keys(element-to-map(parse-xml('<p:a xmlns:p=\"u\"/>'), map{'name-format':'local'}))" "(a)"
     "spec:fn-40#element-and-attribute-names “Element and Attribute Names”: local")
    (("fn:element-to-map") "map:keys(element-to-map(parse-xml('<a xml:id=\"z\"/>'), map{'name-format':'local'})?a)" "(@xml:id)"
     "spec:fn-40#element-and-attribute-names “Element and Attribute Names”: an xml attribute keeps its prefix")
    (("fn:element-to-map") "map:keys(element-to-map(parse-xml('<a b=\"1\"><b/></a>'), map{'attribute-marker':''})?a)" "(@b b)"
     "spec:fn-40#element-and-attribute-names “Element and Attribute Names”: a conflict reverts the marker")
    (("fn:element-to-map") "map:keys(element-to-map(parse-xml('<a id=\"z\">t</a>'), map{'content-key':'@id'})?a)" "(@id #@id)"
     "spec:fn-40#func-element-to-map “fn:element-to-map”: the content key is made unique")
    (("fn:element-to-map") "array:size(element-to-map(parse-xml('<a><b/><c/><b/></a>'), map{'plan': map{'a': map{'layout':'record'}}})?a?b)" "2"
     "spec:fn-40#id-record-layout “Layout: Record”: like-named children combine")
    (("fn:element-to-map") "deep-equal(element-to-map(parse-xml('<a><b>x</b><b>y</b></a>')), map{'a': ['x','y']})" "TRUE"
     "spec:fn-40#id-list-layout “Layout: Simple List”: list")
    (("fn:element-to-map") "deep-equal(element-to-map(parse-xml('<a i=\"z\"><b>x</b><b>y</b></a>')), map{'a': map{'@i':'z', 'b': ['x','y']}})" "TRUE"
     "spec:fn-40#id-list-plus-layout “Layout: List with Attributes”: list-plus")
    (("fn:element-to-map") "deep-equal(element-to-map(parse-xml('<a i=\"z\"> <h/><p>x</p><p>y</p></a>')), map{'a': [map{'@i':'z'}, map{'h':''}, map{'p':'x'}, map{'p':'y'}]})" "TRUE"
     "spec:fn-40#id-sequence-layout “Layout: Sequence”: sequence drops whitespace")
    (("fn:element-to-map") "deep-equal(element-to-map(parse-xml('<a>x<!--c--><?p d?><b/> </a>')), map{'a': ['x', map{'#comment':'c'}, map{'#processing-instruction': map{'#target':'p', '#data':'d'}}, map{'b':''}, ' ']})" "TRUE"
     "spec:fn-40#id-mixed-layout “Layout: Mixed”: mixed keeps every child")
    (("fn:element-to-map") "element-to-map(parse-xml('<p>a<i>b</i></p>'), map{'plan': map{'p': map{'layout':'xml'}}})?p" "<p>a<i>b</i></p>"
     "spec:fn-40#id-xml-layout “Layout: Serialized XML”: xml")
    (("fn:element-to-map") "element-to-map(parse-xml('<a>x<i/></a>'), map{'plan': map{'a': map{'layout':'simple'}, '*': map{'layout':'xml'}}})?a" "<a>x<i/></a>"
     "spec:fn-40#id-selecting-element-layout “Selecting an element layout”: a failed layout takes the fallback")
    (("fn:element-to-map") "map:keys(element-to-map(parse-xml('<a><b/><c/></a>'), map{'plan': map{'a': map{'layout':'record'}, 'b': map{'layout':'deep-skip'}}})?a)" "(c)"
     "spec:fn-40#id-selecting-element-layout “Selecting an element layout”: deep-skip produces nothing")
    (("fn:element-to-map") "count(element-to-map(parse-xml('<a/>'), map{'plan': map{'a': map{'layout':'deep-skip'}}}))" "0"
     "spec:fn-40#id-selecting-element-layout “Selecting an element layout”: and at the top, the empty sequence")
    (("fn:element-to-map") "element-to-map(parse-xml('<a>1</a>'), map{'plan': map{'a': map{'layout':'simple','type':'boolean'}}})?a instance of xs:boolean" "TRUE"
     "spec:fn-40#element-and-attribute-content “Element and Attribute Content”: a prescribed type is cast to")
    (("fn:element-to-map") "element-to-map(parse-xml('<a>haha</a>'), map{'plan': map{'a': map{'layout':'simple','type':'boolean'}}, 'liberal': true()})?a => string()" "haha"
     "spec:fn-40#element-and-attribute-content “Element and Attribute Content”: liberal keeps the original")
    (("fn:element-to-map") "element-to-map(parse-xml('<a> </a>'), map{'plan': map{'a': map{'layout':'simple','type':'integer'}}})?a instance of xs:untypedAtomic" "TRUE"
     "spec:fn-40#element-and-attribute-content “Element and Attribute Content”: whitespace is never cast")
    (("fn:element-to-map") "map:keys(element-to-map(parse-xml('<a x=\"1\" y=\"2\"/>'), map{'plan': map{'@x': map{'type':'skip'}}})?a)" "(@y)"
     "spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan”: an attribute of type skip is discarded")
    (("fn:element-to-map") "element-to-map(parse-xml('<a x=\"1\"/>'), map{'plan': map{'@x': map{'type':'integer'}}})?a?('@x') instance of xs:integer" "TRUE"
     "spec:fn-40#element-and-attribute-content “Element and Attribute Content”: an attribute's prescribed type")
    (("fn:element-to-map") "map:keys(element-to-map(parse-xml('<a xmlns:xsi=\"http://www.w3.org/2001/XMLSchema-instance\" xsi:type=\"t\" x=\"1\"/>'))?a)" "(@x)"
     "spec:fn-40#id-xsi-attributes “Attributes in the xsi namespace”: xsi attributes are not converted")
    (("fn:element-to-map") "deep-equal(element-to-map(parse-xml('<a/>'), map{'plan': map{'a': map{'layout':'list-plus','child':'b'}}}), map{'a': map{'b': []}})" "TRUE"
     "QT4 element-to-map-504: an empty list-plus keeps the plan's child")
    (("fn:map-to-element") "count(map-to-element(()))" "0"
     "spec:fn-40#func-map-to-element “fn:map-to-element”: the empty sequence in, the empty sequence out")
    (("fn:map-to-element") "deep-equal(map-to-element(map{'price': map{'@currency':'USD', '#content': 12.16}}), parse-xml('<price currency=\"USD\">12.16</price>')/*)" "TRUE"
     "spec:fn-40#func-map-to-element “fn:map-to-element”: the draft's third example")
    (("fn:map-to-element") "empty(map-to-element(map{'a':'x'})/..)" "TRUE"
     "spec:fn-40#func-map-to-element “fn:map-to-element”: the element is parentless")
    (("fn:map-to-element") "deep-equal(map-to-element(map{'n': map{'f':'J', 'm': ['E','M'], 'l':'S'}}), parse-xml('<n><f>J</f><m>E</m><m>M</m><l>S</l></n>')/*)" "TRUE"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: an array value is one child per member")
    (("fn:map-to-element") "deep-equal(map-to-element(map{'p': [map{'@id':'x'}, 'A ', map{'i':'fine'}, map{'#comment':'c'}, map{'#processing-instruction': map{'#target':'t', '#data':'d'}}]}), parse-xml('<p id=\"x\">A <i>fine</i><!--c--><?t d?></p>')/*)" "TRUE"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: an array is the inverse of sequence and mixed")
    (("fn:map-to-element") "deep-equal(map-to-element(map{'ys': ['1','2']}, map{'plan': map{'ys': map{'layout':'list','child':'y'}}}), parse-xml('<ys><y>1</y><y>2</y></ys>')/*)" "TRUE"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: a list layout names the children")
    (("fn:map-to-element") "deep-equal(map-to-element(map{'a': map{'b': ['1','2']}}, map{'plan': map{'b': map{'layout':'list','child':'c'}}}), parse-xml('<a><b><c>1</c><c>2</c></b></a>')/*)" "TRUE"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: a list child takes the whole array")
    (("fn:map-to-element") "local-name(map-to-element(map{'a':'<b x=\"1\"/>'}, map{'plan': map{'a': map{'layout':'xml'}}}))" "b"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: xml layout supplies the name too")
    (("fn:map-to-element") "string(namespace-uri(map-to-element(map{'Q{u}a': map{'b':'x'}})/*))" "u"
     "spec:fn-40#id-converting-maps-to-elements “Converting maps to elements”: default format, a child takes its parent's namespace")
    (("fn:map-to-element") "string(namespace-uri(map-to-element(map{'Q{u}a': map{'b':'x'}}, map{'name-format':'eqname'})/*))" ""
     "spec:fn-40#id-converting-maps-to-elements “Converting maps to elements”: eqname, a local name is in no namespace")
    (("fn:map-to-element") "string(namespace-uri(map-to-element(map{'a': map{'@Q{u}x':'1'}})/@*))" "u"
     "spec:fn-40#id-converting-maps-to-elements “Converting maps to elements”: a Q{} key always yields its namespace")
    (("fn:map-to-element") "map-to-element(map{'a': xs:QName('fn:null')})/@*/string()" "(true)"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: #fn:null is xsi:nil")
    (("fn:map-to-element") "string(map-to-element(map{'a': map{'v':'x'}}, map{'attribute-marker':'v', 'content-key':'v'}))" "x"
     "spec:fn-40#id-converting-maps-to-elements “Converting maps to elements”: the content key wins over the marker")
    (("fn:map-to-element") "string(map-to-element(map{'a': 1e3}))" "1000"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: an atomic item is its lexical form")
    (("fn:element-to-map" "fn:map-to-element") "let $e := parse-xml('<p id=\"x\">a<i>b</i>c</p>')/* return deep-equal($e, map-to-element(element-to-map($e)))" "TRUE"
     "spec:fn-40#id-converting-maps-to-elements “Converting maps to elements”: the round trip, mixed")
    (("fn:element-to-map" "fn:map-to-element" "fn:element-to-map-plan") "let $e := parse-xml('<a><b><c>1</c><c>2</c></b></a>')/* return let $o := map{'plan': element-to-map-plan($e)} return deep-equal($e, map-to-element(element-to-map($e, $o), $o))" "TRUE"
     "spec:fn-40#id-converting-maps-to-elements “Converting maps to elements”: the round trip, a list with its plan")
    ;; internal record of 2026-11-16 (decision of 2026-11-15): the mixed layout's `strings' is any atomic
    ;; item. element-to-map writes text as xs:untypedAtomic, so these round
    ;; trips go red if map-to-element ever takes xs:string alone; the
    ;; xs:string cells are the control, green under either reading.
    (("fn:element-to-map") "let $a := element-to-map(parse-xml('<p id=\"x\">a<i>b</i>c</p>'))?p return string-join(for $i in 1 to array:size($a) return (if ($a($i) instance of map(*)) then 'map' else if ($a($i) instance of xs:untypedAtomic) then 'untyped' else 'other'), ' ')" "map untyped map untyped"
     "spec:fn-40#id-mixed-layout “Layout: Mixed”: `A text node child is represented as an atomic item of type xs:untypedAtomic'")
    (("fn:element-to-map" "fn:map-to-element") "serialize(map-to-element(element-to-map(parse-xml('<a>x<!--c--><b/>y</a>'))))" "<a>x<!--c--><b/>y</a>"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: the round trip of untyped mixed text, with a comment (QT4 map-to-element-120)")
    (("fn:element-to-map" "fn:map-to-element" "fn:element-to-map-plan") "let $e := parse-xml('<p>a<i>b</i>c</p>')/*, $o := map{'plan': element-to-map-plan($e)} return deep-equal($e, map-to-element(element-to-map($e, $o), $o))" "TRUE"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: the round trip of untyped mixed text under its own plan")
    (("fn:map-to-element") "serialize(map-to-element(map{'p': [xs:untypedAtomic('a'), map{'i':'b'}, xs:untypedAtomic('c')]}))" "<p>a<i>b</i>c</p>"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: xs:untypedAtomic members of a mixed array are text")
    (("fn:map-to-element") "serialize(map-to-element(map{'p': [1, map{'i':'b'}]}))" "<p>1<i>b</i></p>"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: an xs:integer member of a mixed array is its lexical form")
    (("fn:map-to-element") "serialize(map-to-element(map{'p': ['a', map{'i':'b'}, 'c']}))" "<p>a<i>b</i>c</p>"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: the control, xs:string members of a mixed array")
    (("fn:map-to-element") "deep-equal(parse-xml('<p id=\"x\">a<i>b</i>c</p>')/*, map-to-element(map{'p': [map{'@id':'x'}, 'a', map{'i':'b'}, 'c']}))" "TRUE"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: the control, the xs:string form of the mixed round trip")
    (("fn:map-to-element") "serialize(map-to-element(map{'a': 1}, map{'plan': map{'a': map{'layout':'xml'}, '*': map{'layout':'simple'}}}))" "<a>1</a>"
     "spec:fn-40#id-map-to-element-plan “Selecting a layout”: a value xml does not match selects the next candidate (internal record of 2026-11-16)")
    ;; --- fn:collation, fn:collation-available, fn:hash (2026-10-12) ---
    (("fn:collation") "collation(map{})" "http://www.w3.org/2013/collation/UCA"
     "spec:fn-40#func-collation “fn:collation”: the draft's first example, no query part")
    (("fn:collation") "collation(map{'lang':'de'})" "http://www.w3.org/2013/collation/UCA?lang=de"
     "spec:fn-40#func-collation “fn:collation”: the draft's second example")
    (("fn:collation") "collation(map{'lang':'de', 'strength':'primary'})" "http://www.w3.org/2013/collation/UCA?lang=de;strength=primary"
     "spec:fn-40#func-collation “fn:collation”: semicolon-separated, one per entry")
    (("fn:collation") "collation(map{'fallback': false(), 'numeric': true()})" "http://www.w3.org/2013/collation/UCA?fallback=no;numeric=yes"
     "spec:fn-40#func-collation “fn:collation”: true and false are yes and no")
    (("fn:collation") "collation(map{'strength': 2})" "http://www.w3.org/2013/collation/UCA?strength=2"
     "spec:fn-40#func-collation “fn:collation”: the value's string value")
    ;; internal record of 2026-11-23: the tracked draft exempts fn:collation from the
    ;; undescribed-key refusal (`except as regards the handling of options
    ;; not defined in this specification'): every string key is written as
    ;; given — the draft's own, the corpus's case-first, and a key no draft
    ;; names (until internal record of 2026-11-23 the second was read as caseFirst and the third
    ;; XPTY0004, X45a).
    (("fn:collation") "collation(map{'caseFirst':'lower'})" "http://www.w3.org/2013/collation/UCA?caseFirst=lower"
     "spec:fn-40#func-collation “fn:collation”: the keyword is the key as given")
    (("fn:collation") "collation(map{'case-first':'lower'})" "http://www.w3.org/2013/collation/UCA?case-first=lower"
     "spec:fn-40#func-collation “fn:collation”: an option not defined produces a URI query parameter (QT4 fn-collation-802)")
    (("fn:collation") "collation(map{'keyword':'x'})" "http://www.w3.org/2013/collation/UCA?keyword=x"
     "spec:fn-40#func-collation “fn:collation”: an option not defined produces a URI query parameter (QT4 fn-collation-UCA-002)")
    (("fn:collation") "compare('abc', 'ABC', collation(map{'strength':'secondary'}))" "0"
     "spec:fn-40#func-collation “fn:collation”: the URI is one the collation layer takes")
    (("fn:collation-available") "collation-available('http://www.w3.org/2013/collation/UCA?lang=de')" "TRUE"
     "spec:fn-40#func-collation-available “fn:collation-available”: the draft's first example")
    (("fn:collation-available") "collation-available('http://www.w3.org/2005/xpath-functions/collation/codepoint')" "TRUE"
     "spec:fn-40#func-collation-available “fn:collation-available”: the codepoint collation")
    (("fn:collation-available") "collation-available('ftp://not-a-collation/')" "FALSE"
     "spec:fn-40#func-collation-available “fn:collation-available”: a URI the resolver refuses")
    (("fn:collation" "fn:collation-available") "collation-available(collation(map{'lang':'de'}))" "TRUE"
     "spec:fn-40#func-collation-available “fn:collation-available”: the draft's second example")
    (("fn:hash") "string(hash('abc'))" "900150983CD24FB0D6963F7D28E17F72"
     "spec:fn-40#func-hash “fn:hash”: MD5 is the default")
    (("fn:hash") "string(hash(''))" "D41D8CD98F00B204E9800998ECF8427E"
     "spec:fn-40#func-hash “fn:hash”: the process is followed for empty input")
    (("fn:hash") "string(hash('ABC', 'SHA-1'))" "3C01BDBB26F358BAB27F267924AA2C9A03FCFDB8"
     "spec:fn-40#func-hash “fn:hash”: SHA-1")
    (("fn:hash") "string(hash('ABC', '  sha-256 '))" "B5D4045C3F466FA91FE2CC6ABE79232A1A57CDF104F7A26E716E0A1E2789DF78"
     "spec:fn-40#func-hash “fn:hash”: the effective algorithm is upper-cased and space-normalized")
    (("fn:hash") "string(hash('input', 'CRC-32'))" "D82832D7"
     "spec:fn-40#func-hash “fn:hash”: CRC-32, big-endian")
    (("fn:hash") "string(hash('', 'CRC-32'))" "00000000"
     "spec:fn-40#func-hash “fn:hash”: CRC-32 of nothing")
    (("fn:hash") "string(hash('abc', ()))" "900150983CD24FB0D6963F7D28E17F72"
     "spec:fn-40#func-hash “fn:hash”: an empty $algorithm is MD5")
    (("fn:hash") "count(hash(()))" "0"
     "spec:fn-40#func-hash “fn:hash”: the empty sequence in, the empty sequence out")
    (("fn:hash") "hash(xs:hexBinary('616263')) eq hash('abc')" "TRUE"
     "spec:fn-40#func-hash “fn:hash”: a binary value is its octets")
    (("fn:hash") "hash(xs:base64Binary('YWJj')) eq hash('abc')" "TRUE"
     "spec:fn-40#func-hash “fn:hash”: base64Binary likewise")
    (("fn:hash") "hash('616263') eq hash('abc')" "FALSE"
     "spec:fn-40#func-hash “fn:hash”: a string is its UTF-8, whatever it spells")
    (("fn:hash") "string(hash(codepoints-to-string(233)))" "66DDCD97CFDEABB2F6FB8A999B4BC76F"
     "spec:fn-40#func-hash “fn:hash”: a string is hashed as UTF-8")
    (("fn:hash") "hash('abc') instance of xs:hexBinary" "TRUE"
     "spec:fn-40#func-hash “fn:hash”: the result is xs:hexBinary")
    ;; --- F&O 4.0's date/time additions (2026-10-12) ---
    (("fn:seconds") "string(seconds(60))" "PT1M"
     "spec:fn-40#func-seconds “fn:seconds”: the draft's third example")
    (("fn:seconds") "string(seconds(0.001))" "PT0.001S"
     "spec:fn-40#func-seconds “fn:seconds”: a fraction of a second")
    (("fn:seconds") "string(seconds(-5400))" "-PT1H30M"
     "spec:fn-40#func-seconds “fn:seconds”: a negative value is a negative duration")
    (("fn:seconds") "string(seconds(1.5e0))" "PT1.5S"
     "spec:xpath-40#id-coercion-rules “Coercion Rules”: an xs:double is cast where xs:decimal is required")
    (("fn:seconds") "count(seconds(()))" "0"
     "spec:fn-40#func-seconds “fn:seconds”: the empty sequence in, the empty sequence out")
    (("fn:seconds") "seconds(1) instance of xs:dayTimeDuration" "TRUE"
     "spec:fn-40#func-seconds “fn:seconds”: the result is an xs:dayTimeDuration")
    (("fn:build-dateTime") "string(build-dateTime(map{'year':1999, 'month':5, 'day':31, 'hours':13, 'minutes':20, 'seconds':0, 'timezone':xs:dayTimeDuration('-PT5H')}))" "1999-05-31T13:20:00-05:00"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: the draft's first example")
    (("fn:build-dateTime") "string(build-dateTime(map{'hours':13, 'minutes':30, 'seconds':4.2678}))" "13:30:04.2678"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: the draft's second example, a time")
    (("fn:build-dateTime") "string(build-dateTime(map{'day':(), 'hours':13, 'minutes':30, 'seconds':4.2678}))" "13:30:04.2678"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: an empty field is an absent one")
    (("fn:build-dateTime") "string(build-dateTime(map{'year':2007, 'month':5, 'timezone':xs:dayTimeDuration('PT0S')}))" "2007-05Z"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: the draft's fourth example, a gYearMonth")
    (("fn:build-dateTime") "string(build-dateTime(map{'year':2007, 'month':5, 'day':9}))" "2007-05-09"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: year, month, day is a date")
    (("fn:build-dateTime") "build-dateTime(map{'year':2007}) instance of xs:gYear" "TRUE"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: year alone is a gYear")
    (("fn:build-dateTime") "string(build-dateTime(map{'month':5}))" "--05"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: month alone is a gMonth")
    (("fn:build-dateTime") "string(build-dateTime(map{'month':10, 'day':8, 'timezone':xs:dayTimeDuration('PT5H30M')}))" "--10-08+05:30"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: month and day, with a timezone")
    (("fn:build-dateTime") "build-dateTime(map{'day':31}) instance of xs:gDay" "TRUE"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: day alone is a gDay")
    (("fn:build-dateTime") "string(build-dateTime(map{'year':0, 'month':7, 'day':1}))" "0000-07-01"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: the year before 0001 CE is numbered zero")
    (("fn:build-dateTime") "string(build-dateTime(map{'year':-1}))" "-0001"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: and the year before that -1")
    (("fn:build-dateTime") "string(build-dateTime(map{'hours':23, 'minutes':0.0, 'seconds':-0.0e0}))" "23:00:00"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: seconds as an xs:double")
    (("fn:build-dateTime") "string(build-dateTime(map{'year': parse-xml('<y>2007</y>')/*, 'month': parse-xml('<m>5</m>')/*}))" "2007-05"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: a field supplied as a node is atomized and cast")
    (("fn:build-dateTime") "count(build-dateTime(()))" "0"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: the empty sequence in, the empty sequence out")
    (("fn:parts-of-dateTime") "parts-of-dateTime(xs:dateTime('1999-05-31T13:20:00-05:00'))?year" "1999"
     "spec:fn-40#func-parts-of-dateTime “fn:parts-of-dateTime”: the draft's first example, the year")
    (("fn:parts-of-dateTime") "string(parts-of-dateTime(xs:dateTime('1999-05-31T13:20:00-05:00'))?timezone)" "-PT5H"
     "spec:fn-40#func-parts-of-dateTime “fn:parts-of-dateTime”: the timezone is a dayTimeDuration")
    (("fn:parts-of-dateTime") "map:size(parts-of-dateTime(xs:time('13:30:04.2678')))" "7"
     "spec:fn-40#func-parts-of-dateTime “fn:parts-of-dateTime”: every field is present")
    (("fn:parts-of-dateTime") "count(parts-of-dateTime(xs:time('13:30:04.2678'))?year)" "0"
     "spec:fn-40#func-parts-of-dateTime “fn:parts-of-dateTime”: a component the value lacks is empty")
    (("fn:parts-of-dateTime") "string(parts-of-dateTime(xs:time('13:30:04.2678'))?seconds)" "4.2678"
     "spec:fn-40#func-parts-of-dateTime “fn:parts-of-dateTime”: the draft's second example, the seconds")
    (("fn:parts-of-dateTime") "parts-of-dateTime(xs:gYearMonth('2007-05Z'))?month" "5"
     "spec:fn-40#func-parts-of-dateTime “fn:parts-of-dateTime”: the draft's third example")
    (("fn:parts-of-dateTime") "string(parts-of-dateTime(xs:gYearMonth('2007-05Z'))?timezone)" "PT0S"
     "spec:fn-40#func-parts-of-dateTime “fn:parts-of-dateTime”: UTC is a zero duration")
    (("fn:parts-of-dateTime") "parts-of-dateTime(xs:gMonthDay('--10-08'))?day" "8"
     "spec:fn-40#func-parts-of-dateTime “fn:parts-of-dateTime”: a gMonthDay")
    (("fn:parts-of-dateTime") "count(parts-of-dateTime(()))" "0"
     "spec:fn-40#func-parts-of-dateTime “fn:parts-of-dateTime”: the empty sequence in, the empty sequence out")
    (("fn:build-dateTime" "fn:parts-of-dateTime") "deep-equal(parts-of-dateTime(build-dateTime(map{'year':1999, 'month':5, 'day':31, 'hours':13, 'minutes':20, 'seconds':0, 'timezone':xs:dayTimeDuration('-PT5H')})), map{'year':1999, 'month':5, 'day':31, 'hours':13, 'minutes':20, 'seconds':0, 'timezone':xs:dayTimeDuration('-PT5H')})" "TRUE"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: deep-equal(parts-of-dateTime($R), $value)")
    (("fn:build-dateTime" "fn:parts-of-dateTime") "deep-equal(build-dateTime(parts-of-dateTime(xs:gDay('---07+02:00'))), xs:gDay('---07+02:00'))" "TRUE"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: and back")
    (("fn:unix-dateTime") "string(unix-dateTime())" "1970-01-01T00:00:00Z"
     "spec:fn-40#func-unix-dateTime “fn:unix-dateTime”: the draft's first example")
    (("fn:unix-dateTime") "string(unix-dateTime(1))" "1970-01-01T00:00:00.001Z"
     "spec:fn-40#func-unix-dateTime “fn:unix-dateTime”: milliseconds")
    (("fn:unix-dateTime") "string(unix-dateTime(86400000))" "1970-01-02T00:00:00Z"
     "spec:fn-40#func-unix-dateTime “fn:unix-dateTime”: every day has 86,400 seconds")
    (("fn:unix-dateTime") "unix-dateTime(()) eq xs:dateTime('1970-01-01T00:00:00Z')" "TRUE"
     "spec:fn-40#func-unix-dateTime “fn:unix-dateTime”: the empty sequence is 0")
    (("fn:unix-dateTime") "unix-dateTime(1706702400000) eq xs:dateTime('2024-01-31T12:00:00Z')" "TRUE"
     "spec:fn-40#func-unix-dateTime “fn:unix-dateTime”: the formal equivalent")
    (("fn:unix-dateTime" "fn:seconds") "unix-dateTime(1500) eq xs:dateTime('1970-01-01T00:00:00Z') + 1500 * seconds(0.001)" "TRUE"
     "spec:fn-40#func-unix-dateTime “fn:unix-dateTime”: the formal equivalent, written out")
    ;; --- the V queue: fn:highest, fn:lowest (2026-10-12) ---
    (("fn:highest") "highest(('red', 'green', 'blue'), (), string-length#1)" "(green)"
     "spec:fn-40#func-highest “fn:highest”: the draft's third example")
    (("fn:highest") "highest(('red', 'orange', 'yellow', 'green', 'blue', 'indigo', 'violet'), (), string-length#1)" "(orange yellow indigo violet)"
     "spec:fn-40#func-highest “fn:highest”: every item with the highest key, in the input's order")
    (("fn:highest") "highest(1 to 25, (), function($i) { $i idiv 10 })" "(20 21 22 23 24 25)"
     "spec:fn-40#func-highest “fn:highest”: the draft's last example")
    (("fn:highest") "highest(parse-xml('<a x=\"10\" y=\"5\" z=\"2\"/>')/*/@*) ! name()" "(x)"
     "spec:fn-40#func-highest “fn:highest”: untyped keys are compared as numbers")
    (("fn:highest") "highest(parse-xml('<a x=\"10\" y=\"5\" z=\"2\"/>')/*/@*, (), string#1) ! name()" "(y)"
     "spec:fn-40#func-highest “fn:highest”: and as strings when the key says so")
    (("fn:highest") "count(highest(()))" "0"
     "spec:fn-40#func-highest “fn:highest”: the empty sequence in, the empty sequence out")
    (("fn:highest") "count(highest((number('NaN'), number('NaN'))))" "2"
     "spec:fn-40#general-seq-funcs “General functions on sequences”: contextual equality takes NaN as equal to NaN")
    (("fn:lowest") "lowest(('red', 'green', 'blue'), (), string-length#1)" "(red)"
     "spec:fn-40#func-lowest “fn:lowest”: the first of the sorted sequence")
    (("fn:lowest") "lowest(1 to 25, (), function($i) { $i idiv 10 })" "(1 2 3 4 5 6 7 8 9)"
     "spec:fn-40#func-lowest “fn:lowest”: every item with the lowest key")
    (("fn:lowest") "lowest(parse-xml('<a x=\"10\" y=\"5\" z=\"2\"/>')/*/@*) ! name()" "(z)"
     "spec:fn-40#func-lowest “fn:lowest”: untyped keys are compared as numbers")
    (("fn:lowest") "lowest(('b', 'A', 'a'), 'http://www.w3.org/2005/xpath-functions/collation/html-ascii-case-insensitive')" "(A a)"
     "spec:fn-40#func-lowest “fn:lowest”: equal under the collation given")
    ;; --- the V queue: names and node sets (2026-10-12) ---
    (("fn:parse-QName") "parse-QName('Q{http://www.example.com/ns}person') eq QName('http://www.example.com/ns', 'person')" "TRUE"
     "spec:fn-40#func-parse-QName “fn:parse-QName”: the draft's first example")
    (("fn:parse-QName") "parse-QName('person') eq QName('', 'person')" "TRUE"
     "spec:fn-40#func-parse-QName “fn:parse-QName”: an NCName is in no namespace")
    (("fn:parse-QName") "parse-QName('Q{}person') eq QName('', 'person')" "TRUE"
     "spec:fn-40#func-parse-QName “fn:parse-QName”: the uri part may be zero-length")
    (("fn:parse-QName") "string(prefix-from-QName(parse-QName('Q{http://www.example.com/ns}xmp:person')))" "xmp"
     "spec:fn-40#func-parse-QName “fn:parse-QName”: Q{uri}prefix:local keeps the prefix")
    (("fn:parse-QName") "string(namespace-uri-from-QName(parse-QName('  xs:integer  ')))" "http://www.w3.org/2001/XMLSchema"
     "spec:fn-40#func-parse-QName “fn:parse-QName”: whitespace stripped; a prefix resolved in the static context")
    (("fn:parse-QName") "count(parse-QName(()))" "0"
     "spec:fn-40#func-parse-QName “fn:parse-QName”: the empty sequence in, the empty sequence out")
    (("fn:in-scope-namespaces") "in-scope-namespaces(parse-xml('<a xmlns=\"u\" xmlns:p=\"v\"><b/></a>')/*)?p => string()" "v"
     "spec:fn-40#func-in-scope-namespaces “fn:in-scope-namespaces”: a prefixed binding")
    (("fn:in-scope-namespaces") "in-scope-namespaces(parse-xml('<a xmlns=\"u\" xmlns:p=\"v\"><b/></a>')/*)?('') => string()" "u"
     "spec:fn-40#func-in-scope-namespaces “fn:in-scope-namespaces”: the default namespace under the zero-length string")
    (("fn:in-scope-namespaces") "in-scope-namespaces(parse-xml('<a/>')/*)?xml => string()" "http://www.w3.org/XML/1998/namespace"
     "spec:fn-40#func-in-scope-namespaces “fn:in-scope-namespaces”: the XML namespace is always in scope")
    (("fn:in-scope-namespaces") "map:size(in-scope-namespaces(parse-xml('<a xmlns=\"u\" xmlns:p=\"v\"><b/></a>')/*/*))" "3"
     "spec:fn-40#func-in-scope-namespaces “fn:in-scope-namespaces”: a child inherits its parent's bindings")
    (("fn:in-scope-namespaces") "map:keys(in-scope-namespaces(parse-xml('<a xmlns=\"u\" xmlns:p=\"v\"><b/></a>')/*))[. = 'p'] instance of xs:NCName" "TRUE"
     "spec:fn-40#func-in-scope-namespaces “fn:in-scope-namespaces”: a prefix is an xs:NCName")
    (("fn:transitive-closure") "transitive-closure(parse-xml('<a><b><c/><c/></b><d/></a>')/*, function($n) { $n/* }) ! name()" "(b c c d)"
     "spec:fn-40#func-transitive-closure “fn:transitive-closure”: every node reachable, in document order")
    (("fn:transitive-closure") "count(transitive-closure(parse-xml('<a><b><c/><c/></b><d/></a>')//c[1], function($n) { $n/.. }))" "3"
     "spec:fn-40#func-transitive-closure “fn:transitive-closure”: one or more steps — the start node is not in the result")
    (("fn:transitive-closure") "count(transitive-closure(parse-xml('<a><b><c/><c/></b><d/></a>')/*, function($n) { $n/*, $n/.. }))" "6"
     "spec:fn-40#func-transitive-closure “fn:transitive-closure”: a cycle ends, duplicates are ignored")
    (("fn:transitive-closure") "count(transitive-closure((), function($n) { $n/* }))" "0"
     "spec:fn-40#func-transitive-closure “fn:transitive-closure”: the empty sequence in, the empty sequence out")
    ;; --- the V queue: resources and messages (2026-10-12; files in CHECK-RESOURCE-READERS) ---
    (("fn:unparsed-binary") "count(unparsed-binary(()))" "0"
     "spec:fn-40#func-unparsed-binary “fn:unparsed-binary”: the empty sequence in, the empty sequence out")
    (("fn:csv-doc") "count(csv-doc(()))" "0"
     "spec:fn-40#func-csv-doc “fn:csv-doc”: the empty sequence in, the empty sequence out")
    (("fn:message") "count(message('x', 'label'))" "0"
     "spec:fn-40#func-message “fn:message”: the function returns the empty sequence")
    (("fn:message") "count(message((1, parse-xml('<a/>'), map{}, [1])))" "0"
     "spec:fn-40#func-message “fn:message”: any items, and the log output raises no error")
    ;; --- the V queue: fn:matching-segments, fn:regex (2026-10-12) ---
    (("fn:matching-segments") "count(matching-segments('a', 'b'))" "0"
     "spec:fn-40#func-matching-segments “fn:matching-segments”: the draft's first example")
    (("fn:matching-segments") "deep-equal(matching-segments('a', '(a)'), map{'substring':'a', 'position':1, 'groups': map{1: map{'value':'a', 'position':1, 'nr':1, 'name':()}}})" "TRUE"
     "spec:fn-40#func-matching-segments “fn:matching-segments”: the draft's third example, a captured group")
    (("fn:matching-segments") "deep-equal(matching-segments('', 'b?'), map{'substring':'', 'position':1, 'groups': map{}})" "TRUE"
     "spec:fn-40#func-matching-segments “fn:matching-segments”: a zero-length segment is a segment")
    (("fn:matching-segments") "deep-equal(matching-segments((), 'b?'), matching-segments('', 'b?'))" "TRUE"
     "spec:fn-40#func-matching-segments “fn:matching-segments”: the empty sequence is the zero-length string")
    (("fn:matching-segments") "matching-segments('The cat sat on the mat.', '\\w+')?position" "(1 5 9 13 16 20)"
     "spec:fn-40#func-matching-segments “fn:matching-segments”: one-based positions, ascending")
    (("fn:matching-segments") "matching-segments('08-12-03', '^(\\d+)\\-(\\d+)\\-(\\d+)$')?groups?*?position" "(1 4 7)"
     "spec:fn-40#captured-group-record “Record fn:captured-group-record”: a group's position is in the original input")
    (("fn:matching-segments") "map:keys(matching-segments('ab', '(a)|(b)')[2]?groups)" "(2)"
     "spec:fn-40#matching-segment-record “Record fn:matching-segment-record”: a group that did not participate is absent")
    (("fn:matching-segments") "matching-segments('ABC', 'b', 'i')?substring" "B"
     "spec:fn-40#func-matching-segments “fn:matching-segments”: the flags are the regex flags")
    ;; heddle regex40 reads `(?<name>…)' (afl-ry RY4, 2026-10-13): what was
    ;; an error cell, FORX0002, is the record spec:fn-40#matching-segment-record “Record fn:matching-segment-record” asks for
    (("fn:matching-segments") "matching-segments('2026', '(?<year>\\d{4})')?groups?year?nr" "1"
     "spec:fn-40#matching-segment-record “Record fn:matching-segment-record”: a named group is keyed by its name, its record carrying nr")
    (("fn:matching-segments") "matching-segments('2026', '(?<year>\\d{4})')?groups?year?name" "year"
     "spec:fn-40#matching-segment-record “Record fn:matching-segment-record”: … and name")
    (("fn:matching-segments") "map:keys(matching-segments('ab', '(?<n>a)(b)')?groups)" "(n 2)"
     "spec:fn-40#matching-segment-record “Record fn:matching-segment-record”: a named group by its name, another by its number")
    (("fn:regex") "regex('aaa')?pattern" "aaa"
     "spec:fn-40#compiled-regex-record “Record fn:compiled-regex-record”: the pattern as supplied")
    (("fn:regex") "regex('aaa')?flags instance of xs:string and regex('aaa')?flags eq ''" "TRUE"
     "spec:fn-40#compiled-regex-record “Record fn:compiled-regex-record”: no flags is the zero-length string")
    (("fn:regex") "regex('A+', 'i')?matches('xaay')" "TRUE"
     "spec:fn-40#compiled-regex-record “Record fn:compiled-regex-record”: matches is fn:matches with the pattern and flags")
    (("fn:regex") "regex(' ')?tokenize('a nice cup')" "(a nice cup)"
     "spec:fn-40#compiled-regex-record “Record fn:compiled-regex-record”: tokenize")
    (("fn:regex") "regex('(.)-(.)')?replace('a-b', '$2/$1')" "b/a"
     "spec:fn-40#compiled-regex-record “Record fn:compiled-regex-record”: replace")
    (("fn:regex") "regex('b')?analyze-string('abc')/*/local-name()" "(non-match match non-match)"
     "spec:fn-40#compiled-regex-record “Record fn:compiled-regex-record”: analyze-string")
    (("fn:regex" "fn:matching-segments") "regex('a')?matching-segments('a nice cup of tea')?position" "(1 17)"
     "spec:fn-40#compiled-regex-record “Record fn:compiled-regex-record”: matching-segments")
    ;; --- the S queue (2026-10-14): schema components as records ---
    (("fn:schema-type") "string(schema-type(xs:QName('xs:long'))?primitive-type()?name)" "xs:decimal"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record” primitive-type: {primitive type definition}")
    (("fn:schema-type") "empty(schema-type(xs:QName('xs:nosuch')))" "TRUE"
     "spec:fn-40#func-schema-type “fn:schema-type”: `Otherwise, the function returns the empty sequence'")
    ;; A field F&O calls ABSENT is the empty sequence, and the record has
    ;; every field: spec:xpath-40#id-record-test “Record Types”, `A record
    ;; always contains an entry for every field declared in its record type;
    ;; a field that is absent from the map supplied on construction is filled
    ;; with the empty sequence (so within a record there is no distinction
    ;; between an absent field and a field whose value is the empty
    ;; sequence)' — the result is fn:schema-type-record (EVAL::BUILTIN-RESULT-
    ;; DOOR, issue #20 call 3). Until 2026-10-19 these cells read the keys
    ;; F&O's `absent' left out.
    (("fn:schema-type") "count(map:keys(schema-type(xs:QName('xs:anySimpleType'))))" "9"
     "spec:xpath-40#id-record-test “Record Types”: a record has every field of its type")
    (("fn:schema-type") "string-join(('variety', 'matches', 'constructor')[empty(schema-type(xs:QName('xs:anySimpleType'))(.))], ' ')"
     "variety matches constructor"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record”: variety `absent … for example for the type xs:anySimpleType'; no matches, no constructor")
    (("fn:schema-type") "string-join(('primitive-type', 'constructor')[empty(schema-type(xs:QName('xs:anyAtomicType'))(.))], ' ')"
     "primitive-type constructor"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record”: primitive-type and constructor absent for xs:anyAtomicType")
    (("fn:schema-type") "empty(schema-type(xs:QName('xs:QName'))?constructor)" "TRUE"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record”: constructor `absent for all namespace-sensitive types'")
    (("fn:schema-type") "string-join(('members', 'constructor', 'matches')[exists(schema-type(xs:QName('xs:NMTOKENS'))(.))], ' ')"
     "members constructor"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record”: a list type has members and a constructor, no matches")
    (("fn:schema-type") "string(schema-type(xs:QName('xs:NMTOKENS'))?members()?name)" "xs:NMTOKEN"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record” members: a list's {item type definition}")
    (("fn:schema-type")
     "let $t := schema-type(xs:QName('xs:anyType')) return (empty($t?base-type()), $t?is-simple, $t?variety)"
     "(TRUE FALSE mixed)"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record” base-type: `the empty sequence in the case of the type xs:anyType'")
    (("fn:schema-type") "schema-type(xs:QName('xs:numeric'))?members()?name ! string()"
     "(xs:double xs:float xs:decimal)"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record” members: a union's member types `in order'; xs:numeric is not in the XSD registry")
    (("fn:schema-type")
     "let $t := schema-type(xs:QName('xs:untyped')) return ($t?is-simple, $t?variety, string($t?base-type()?name))"
     "(FALSE mixed xs:anyType)"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record”: xs:untyped, a complex type XDM defines and the XSD registry does not hold")
    (("fn:schema-type") "schema-type(xs:QName('xs:ENTITIES'))?constructor('abc def') instance of xs:ENTITY+" "TRUE"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record” constructor: a list type's is the cast pipeline's list arm")
    (("fn:schema-type") "schema-type(xs:QName('xs:integer'))?constructor(93.7)" "93"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record” constructor: a constructor call is a cast")
    (("fn:schema-type") "schema-type(xs:QName('xs:numeric'))?constructor('10') instance of xs:double" "TRUE"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record” constructor: xs:numeric of a string is an xs:double")
    (("fn:schema-type") "schema-type(xs:QName('xs:boolean'))?matches(0)" "FALSE"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record” matches: `an instance of this type', not castable to it")
    (("fn:schema-type") "schema-type(xs:QName('xs:numeric'))?matches(xs:float(1))" "TRUE"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record” matches: a pure union is a generalized atomic type")
    (("fn:atomic-type-annotation") "string(atomic-type-annotation(xs:dayTimeDuration('PT1H'))?base-type()?name)"
     "xs:duration"
     "spec:fn-40#func-atomic-type-annotation “fn:atomic-type-annotation”: the value's own type; base-type its {base type definition}")
    (("fn:atomic-type-annotation") "atomic-type-annotation(23)?matches(93.7)" "FALSE"
     "spec:fn-40#func-atomic-type-annotation “fn:atomic-type-annotation”: the draft's example")
    (("fn:atomic-type-annotation") "string(atomic-type-annotation(parse-xml('<a>1</a>')/*)?name)" "xs:untypedAtomic"
     "spec:fn-40#func-atomic-type-annotation “fn:atomic-type-annotation”: a node is atomized")
    (("fn:atomic-type-annotation")
     "let $t := atomic-type-annotation(json-to-xml('[23]', map{'validate': true()})/*/*) return (string($t?name), $t?variety)"
     "(finiteNumberType atomic)"
     "spec:fn-40#func-atomic-type-annotation “fn:atomic-type-annotation”: a validated node's value is of the simple type its annotation carries")
    (("fn:node-type-annotation") "string(node-type-annotation(parse-xml('<a/>')/*)?name)" "xs:untyped"
     "spec:fn-40#func-node-type-annotation “fn:node-type-annotation”: `For an unvalidated element node … xs:untyped'")
    (("fn:node-type-annotation")
     "let $t := node-type-annotation(parse-xml('<a b=\"1\"/>')/*/@b) return ($t?name, $t?primitive-type()?name) ! string()"
     "(xs:untypedAtomic xs:untypedAtomic)"
     "spec:fn-40#func-node-type-annotation “fn:node-type-annotation”: `For an unvalidated attribute node … xs:untypedAtomic'")
    (("fn:node-type-annotation")
     "let $t := node-type-annotation(json-to-xml('[23]', map{'validate': true()})/*) return (string($t?name), $t?variety, $t?is-simple, string($t?base-type()?name))"
     "(arrayType element-only FALSE xs:anyType)"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record” variety: a complex type's {content type}.{variety}")
    (("fn:node-type-annotation")
     "let $t := node-type-annotation(json-to-xml('[23]', map{'validate': true()})/*/*) return (string($t?name), $t?variety, string($t?simple-content-type()?name))"
     "(numberType simple finiteNumberType)"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record” simple-content-type: {content type}.{simple type definition}")
    (("fn:node-type-annotation")
     "let $t := node-type-annotation(json-to-xml('[23]', map{'validate': true()})/*/*) return ($t?base-type()?name, $t?base-type()?base-type()?name) ! string()"
     "(finiteNumberType xs:double)"
     "spec:fn-40#func-node-type-annotation “fn:node-type-annotation”, the draft's last example: a base chain, each step {base type definition}")
    ;; --- the S queue (2026-10-14): fn:xsd-validator ---
    (("fn:xsd-validator")
     "let $s := parse-xml('<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><xs:element name=\"distance\" type=\"xs:decimal\"/><xs:attribute name=\"n\" type=\"xs:integer\"/></xs:schema>')/* return (xsd-validator(map{'schema': $s})(parse-xml('<distance>8.5</distance>')/*)?is-valid, xsd-validator(map{'schema': $s})(parse-xml('<distance>8.5km</distance>')/*)?is-valid)"
     "(TRUE FALSE)"
     "spec:fn-40#func-xsd-validator “fn:xsd-validator”, the draft's first example: a schema from an xs:schema element node")
    (("fn:xsd-validator")
     "let $s := parse-xml('<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><xs:element name=\"distance\" type=\"xs:decimal\"/><xs:attribute name=\"n\" type=\"xs:integer\"/></xs:schema>')/* return data(xsd-validator(map{'schema': $s})(parse-xml('<distance>8.5</distance>')/*)?typed-node) instance of xs:decimal"
     "TRUE"
     "spec:fn-40#func-xsd-validator “fn:xsd-validator”, the draft's second example: typed-node is `augmented with type annotations'")
    (("fn:xsd-validator")
     "let $s := parse-xml('<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><xs:element name=\"distance\" type=\"xs:decimal\"/><xs:attribute name=\"n\" type=\"xs:integer\"/></xs:schema>')/* return let $r := xsd-validator(map{'schema': $s})(parse-xml('<distance>8.5km</distance>')/*) return (map:keys($r), empty($r?typed-node), empty($r?error-details))"
     "(is-valid typed-node error-details TRUE TRUE)"
     "spec:fn-40#func-xsd-validator “fn:xsd-validator”: error-details `is empty unless (a) the option return-error-details was set to true' — the draft followed against QT4 -016, -025, -075, -077, -079, -081, -083, -084")
    (("fn:xsd-validator")
     "let $s := parse-xml('<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><xs:element name=\"distance\" type=\"xs:decimal\"/><xs:attribute name=\"n\" type=\"xs:integer\"/></xs:schema>')/* return let $r := xsd-validator(map{'schema': $s, 'return-error-details': true()})(parse-xml('<distance>8.5km</distance>')/*) return (count($r?error-details), $r?error-details?message instance of xs:string, name($r?error-details?node))"
     "(1 TRUE distance)"
     "spec:fn-40#func-xsd-validator “fn:xsd-validator” error-details: one map per invalidity, with message and node")
    (("fn:xsd-validator")
     "let $s := parse-xml('<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><xs:element name=\"distance\" type=\"xs:decimal\"/><xs:attribute name=\"n\" type=\"xs:integer\"/></xs:schema>')/* return let $r := xsd-validator(map{'schema': $s, 'return-typed-node': false()})(parse-xml('<distance>8.5</distance>')/*) return ($r?is-valid, empty($r?typed-node))"
     "(TRUE TRUE)"
     "spec:fn-40#func-xsd-validator “fn:xsd-validator”: typed-node `is empty unless (a) the option return-typed-node was set … to true'")
    (("fn:xsd-validator")
     "let $s := parse-xml('<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><xs:element name=\"distance\" type=\"xs:decimal\"/><xs:attribute name=\"n\" type=\"xs:integer\"/></xs:schema>')/* return (xsd-validator(map{'schema': $s})(parse-xml('<other/>')/*)?is-valid, xsd-validator(map{'schema': $s, 'validation-mode': 'lax'})(parse-xml('<other/>')/*)?is-valid)"
     "(FALSE TRUE)"
     "spec:fn-40#func-xsd-validator “fn:xsd-validator” validation-mode: strict `This element or attribute declaration must exist'; lax `if it exists'")
    (("fn:xsd-validator")
     "let $s := parse-xml('<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><xs:element name=\"distance\" type=\"xs:decimal\"/><xs:attribute name=\"n\" type=\"xs:integer\"/></xs:schema>')/* return empty(xsd-validator(map{'schema': $s})(()))"
     "TRUE"
     "spec:fn-40#func-xsd-validator “fn:xsd-validator”: `If the argument is the empty sequence then the result of V is also the empty sequence'")
    (("fn:xsd-validator")
     "let $s := parse-xml('<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><xs:element name=\"distance\" type=\"xs:decimal\"/><xs:attribute name=\"n\" type=\"xs:integer\"/></xs:schema>')/* return (xsd-validator(map{'schema': $s})(parse-xml('<e n=\"7\"/>')/*/@n)?is-valid, xsd-validator(map{'schema': $s})(parse-xml('<e n=\"x\"/>')/*/@n)?is-valid)"
     "(TRUE FALSE)"
     "spec:fn-40#xsd-validation “XSD validation”: an attribute operand, by its top-level declaration — the draft followed against QT4 -092, which expects XPTY0004")
    (("fn:xsd-validator")
     "xsd-validator(map{'type': xs:QName('xs:integer')})(parse-xml('<a>42</a>')/*)?typed-node instance of element(*, xs:integer)"
     "TRUE"
     "spec:fn-40#func-xsd-validator “fn:xsd-validator” type: `the governing type', by-type the default with it")
    (("fn:xsd-validator")
     "xsd-validator(map{'type': xs:QName('xs:integer')})(parse-xml('<a>x</a>')/*)?is-valid"
     "FALSE"
     "spec:fn-40#func-xsd-validator “fn:xsd-validator”: invalid is a record, not an error")
    (("fn:xsd-validator")
     "let $r := xsd-validator(map{'type': xs:QName('xs:integer')})(parse-xml('<e a=\"7\"/>')/*/@a) return ($r?is-valid, $r?typed-node instance of attribute(a, xs:integer), empty($r?typed-node/..))"
     "(TRUE TRUE TRUE)"
     "spec:fn-40#xsd-validation “XSD validation”: `a copy of the validated attribute is made, retaining its type annotation, but detaching it'")
    (("fn:xsd-validator")
     "xsd-validator(map{'type': xs:QName('xs:QName')})(parse-xml('<e a=\"x\"/>')/*/@a)?is-valid"
     "FALSE"
     "spec:fn-40#xsd-validation “XSD validation”: `a parentless attribute is considered to be invalid against such a type'")
    (("fn:xsd-validator")
     "(xsd-validator()(parse-xml('<e a=\"x\"/>')/*/@a)?is-valid, xsd-validator(map{'validation-mode':'lax'})(parse-xml('<e a=\"x\"/>')/*/@a)?is-valid)"
     "(FALSE TRUE)"
     "spec:fn-40#func-xsd-validator “fn:xsd-validator”: an undeclared attribute, strict and lax")
    (("fn:xsd-validator")
     "xsd-validator()(parse-xml('<a xmlns:xsi=\"http://www.w3.org/2001/XMLSchema-instance\" xmlns:xs=\"http://www.w3.org/2001/XMLSchema\" xsi:type=\"xs:integer\">42</a>')/*)?is-valid"
     "TRUE"
     "spec:fn-40#xsd-validation “XSD validation” strict: a root must `have a name that matches a top-level element declaration … or have an xsi:type attribute' — the draft followed against QT4 -082")
    (("fn:xsd-validator")
     "let $t := parse-xml('<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\" targetNamespace=\"urn:t\"><xs:simpleType name=\"small\"><xs:restriction base=\"xs:integer\"><xs:maxInclusive value=\"9\"/></xs:restriction></xs:simpleType></xs:schema>')/*, $v := xsd-validator(map{'schema': $t, 'type': QName('urn:t','small')}) return ($v(parse-xml('<a>3</a>')/*)?is-valid, $v(parse-xml('<a>30</a>')/*)?is-valid, string(node-type-annotation($v(parse-xml('<a>3</a>')/*)?typed-node)?name), empty(schema-type(QName('urn:t','small'))))"
     "(TRUE FALSE small TRUE)"
     "spec:fn-40#func-xsd-validator “fn:xsd-validator”: `Schemas loaded using this function … are not added to the static context'; the type option names a type of the assembled schema")
    (("fn:xsd-validator")
     "xsd-validator(map{'use-imported-schema': false(), 'validation-mode': 'lax'})(parse-xml('<a/>'))?is-valid"
     "TRUE"
     "spec:fn-40#xsd-validation “XSD validation”: `Validation against an empty schema … is well defined'; a document operand")
    ;; --- the S queue (2026-10-14): fn:system-properties ---
    (("fn:system-properties") "system-properties()(QName('', 'xpath-version')) eq 4.0" "TRUE"
     "spec:fn-40#func-system-properties “fn:system-properties”: #xpath-version, `The version of XPath supported by the processor'")
    (("fn:system-properties") "system-properties()(QName('', 'xsd-version')) eq 1.1 and system-properties()(QName('', 'xsd-version')) instance of xs:decimal" "TRUE"
     "spec:fn-40#func-system-properties “fn:system-properties”: #xsd-version, the XSLT table's xsl:xsd-version as an xs:decimal")
    (("fn:system-properties") "let $p := system-properties() return ($p(QName('', 'schema-aware')), $p(QName('', 'supports-dtd-validation')), $p(QName('', 'supports-xinclude')))" "(TRUE TRUE TRUE)"
     "spec:fn-40#func-system-properties “fn:system-properties”: each answer from its owner — the XSLT table's is-schema-aware, the validating reader (dtd-validation done, DTD validation V4: FALSE until 2026-10-18), the XInclude processor the XInclude system installs (FN::*XINCLUDE-HOOK*; FALSE until internal record of 2026-11-26)")
    (("fn:system-properties") "map:size(system-properties())" "14"
     "spec:fn-40#func-system-properties “fn:system-properties”: the fourteen no-namespace properties; the XSLT namespace's only `In XSLT'")
    ;; --- the H queue (2026-10-14): fn:parse-html / fn:html-doc, through the seam ---
    (("fn:parse-html") "parse-html('<p>Hello</p>')/*/local-name()" "(html)"
     "spec:fn-40#func-parse-html “fn:parse-html”: the draft's example — `<html …><head/><body><p>Hello</p></body></html>'")
    (("fn:parse-html") "string-join(parse-html('<p>Hello</p>')/*/*/local-name(), ' ')" "head body"
     "spec:fn-40#func-parse-html “fn:parse-html”: the implied head and body")
    (("fn:parse-html") "string(namespace-uri(parse-html('<p>Hi</p>')//*:p))" "http://www.w3.org/1999/xhtml"
     "spec:fn-40#html-node-name-accessor “node-name Accessor”: `If the element is an HTML element, the namespace URI is \"http://www.w3.org/1999/xhtml\"'")
    (("fn:parse-html") "count(parse-html(()))" "0"
     "spec:fn-40#func-parse-html “fn:parse-html”: `If $value is the empty sequence, the function returns the empty sequence.'")
    (("fn:parse-html") "parse-html('<p a\"b=1>x</p>')//*:p/@*/local-name()" "(aU000022b)"
     "spec:fn-40#html-node-name-accessor “node-name Accessor”: a name that is not an NCName gets `an implementation-defined replacement string' — the note's Unnnnnn")
    (("fn:parse-html") "parse-html('<html xml:lang=\"en\"><p>x</p></html>')/*/@*/local-name()" "(xmlU00003Alang)"
     "spec:fn-40#html-node-name-accessor “node-name Accessor”: xml:lang on an HTML element is not `an allowed xlink, xml, or xmlns attribute name' — `That would map : to U00003A'")
    (("fn:parse-html") "parse-html('<svg><a xlink:href=\"u\"/></svg>')//@*/(namespace-uri() || ' ' || local-name())" "(http://www.w3.org/1999/xlink href)"
     "spec:fn-40#html-node-name-accessor “node-name Accessor”: in foreign content the allowed xlink name keeps its namespace")
    (("fn:parse-html") "count(parse-html('<html xmlns=\"http://www.w3.org/1999/xhtml\" lang=\"en\"><p>x</p></html>')/*/@*)" "1"
     "spec:fn-40#html-attributes-accessor “attributes Accessor”: an attribute whose `localName property is \"xmlns\"' is `not included in this sequence'")
    (("fn:parse-html") "count(parse-html('<svg><g id=\"s\"/></svg>')/id('s'))" "1"
     "spec:fn-40#html-is-id-accessor “is-id Accessor”: is-id holds of an id attribute on any element — an SVG one, which fn:id's XHTML host-language rule does not cover")
    (("fn:parse-html") "parse-html('<p id=\"x\">a</p>')/id('x')/string()" "(a)"
     "spec:fn-40#html-is-id-accessor “is-id Accessor”: an attribute named id whose value `is castable to an xs:NCName' is an ID")
    (("fn:parse-html") "parse-html('<p>a</p>')//*:p instance of element(*, xs:untyped)" "TRUE"
     "spec:fn-40#html-type-name-accessor “type-name Accessor”: an element's type-name is xs:untyped")
    (("fn:parse-html") "parse-html(xs:hexBinary('3C703E68693C2F703E'))//*:p/string()" "(hi)"
     "spec:fn-40#func-parse-html “fn:parse-html”: octets given as xs:hexBinary")
    (("fn:parse-html") "parse-html(xs:base64Binary('PHA+aGk8L3A+'), map{'encoding': 'utf-8'})//*:p/string()" "(hi)"
     "spec:fn-40#func-parse-html “fn:parse-html”: octets given as xs:base64Binary, with the encoding option")
    (("fn:parse-html") "parse-html('<template><p>t</p></template>')//*:template/*/local-name()" "(p)"
     "spec:fn-40#html-xdm-mapping “XDM Mapping from HTML DOM Nodes”: template content `appears as an ordinary child node of the template element'")
    (("fn:parse-html") "parse-html('<!doctype html><p>x</p>', map{'fail-on-error': true()})//*:p/string()" "(x)"
     "spec:fn-40#func-parse-html “fn:parse-html” fail-on-error: a document with no parse error is answered")
    ;; --- the H queue (2026-10-14): xs:keyref, XSD 1.1 Part 1 §3.11.4 clause 4.3 ---
    (("fn:xsd-validator")
     "xsd-validator(map{'schema': parse-xml('<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><xs:element name=\"r\"><xs:complexType><xs:sequence><xs:element name=\"k\" maxOccurs=\"unbounded\"><xs:complexType><xs:attribute name=\"id\"/></xs:complexType></xs:element><xs:element name=\"ref\" minOccurs=\"0\" maxOccurs=\"unbounded\"><xs:complexType><xs:attribute name=\"to\"/></xs:complexType></xs:element></xs:sequence></xs:complexType><xs:key name=\"K\"><xs:selector xpath=\"k\"/><xs:field xpath=\"@id\"/></xs:key><xs:keyref name=\"R\" refer=\"K\"><xs:selector xpath=\"ref\"/><xs:field xpath=\"@to\"/></xs:keyref></xs:element></xs:schema>')/*})(parse-xml('<r><k id=\"a\"/><k id=\"b\"/><ref to=\"b\"/></r>')/*)?is-valid"
     "TRUE"
     "XSD 1.1 Part 1 §3.11.4 clause 4.3: a keyref value the referenced key's node table holds")
    (("fn:xsd-validator")
     "xsd-validator(map{'schema': parse-xml('<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><xs:element name=\"r\"><xs:complexType><xs:sequence><xs:element name=\"k\" maxOccurs=\"unbounded\"><xs:complexType><xs:attribute name=\"id\"/></xs:complexType></xs:element><xs:element name=\"ref\" minOccurs=\"0\" maxOccurs=\"unbounded\"><xs:complexType><xs:attribute name=\"to\"/></xs:complexType></xs:element></xs:sequence></xs:complexType><xs:key name=\"K\"><xs:selector xpath=\"k\"/><xs:field xpath=\"@id\"/></xs:key><xs:keyref name=\"R\" refer=\"K\"><xs:selector xpath=\"ref\"/><xs:field xpath=\"@to\"/></xs:keyref></xs:element></xs:schema>')/*})(parse-xml('<r><k id=\"a\"/><ref to=\"q\"/></r>')/*)?is-valid"
     "FALSE"
     "XSD 1.1 Part 1 §3.11.4 clause 4.3: a keyref value no key holds is invalid (QT4 xsd-validator-053, QT3 validate-constraints-3)")
    (("fn:xsd-validator")
     "xsd-validator(map{'schema': parse-xml('<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><xs:element name=\"r\"><xs:complexType><xs:sequence><xs:element name=\"k\" maxOccurs=\"unbounded\"><xs:complexType><xs:attribute name=\"id\"/></xs:complexType></xs:element><xs:element name=\"ref\" minOccurs=\"0\" maxOccurs=\"unbounded\"><xs:complexType><xs:attribute name=\"to\"/></xs:complexType></xs:element></xs:sequence></xs:complexType><xs:key name=\"K\"><xs:selector xpath=\"k\"/><xs:field xpath=\"@id\"/></xs:key><xs:keyref name=\"R\" refer=\"K\"><xs:selector xpath=\"ref\"/><xs:field xpath=\"@to\"/></xs:keyref></xs:element></xs:schema>')/*})(parse-xml('<r><k id=\"a\"/><k id=\"a\"/></r>')/*)?is-valid"
     "FALSE"
     "XSD 1.1 Part 1 §3.11.4 clause 4.2.2: a key's values are distinct")
    (("fn:xsd-validator")
     "xsd-validator(map{'schema': parse-xml('<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><xs:element name=\"r\"><xs:complexType><xs:sequence><xs:element name=\"k\" maxOccurs=\"unbounded\"><xs:complexType><xs:attribute name=\"id\"/></xs:complexType></xs:element><xs:element name=\"ref\" minOccurs=\"0\" maxOccurs=\"unbounded\"><xs:complexType><xs:attribute name=\"to\"/></xs:complexType></xs:element></xs:sequence></xs:complexType><xs:key name=\"K\"><xs:selector xpath=\"k\"/><xs:field xpath=\"@id\"/></xs:key><xs:keyref name=\"R\" refer=\"K\"><xs:selector xpath=\"ref\"/><xs:field xpath=\"@to\"/></xs:keyref></xs:element></xs:schema>')/*})(parse-xml('<r><k/></r>')/*)?is-valid"
     "FALSE"
     "XSD 1.1 Part 1 §3.11.4 clause 4.2.1: every selected element has the key's fields")
    (("fn:xsd-validator")
     "xsd-validator(map{'schema': parse-xml('<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><xs:element name=\"r\"><xs:complexType><xs:sequence><xs:element ref=\"g\" maxOccurs=\"unbounded\"/></xs:sequence></xs:complexType></xs:element><xs:element name=\"g\"><xs:complexType><xs:sequence><xs:element name=\"k\" minOccurs=\"0\" maxOccurs=\"unbounded\"><xs:complexType><xs:attribute name=\"id\"/></xs:complexType></xs:element><xs:element name=\"ref\" minOccurs=\"0\" maxOccurs=\"unbounded\"><xs:complexType><xs:attribute name=\"to\"/></xs:complexType></xs:element></xs:sequence></xs:complexType><xs:key name=\"K\"><xs:selector xpath=\"k\"/><xs:field xpath=\"@id\"/></xs:key><xs:keyref name=\"R\" refer=\"K\"><xs:selector xpath=\"ref\"/><xs:field xpath=\"@to\"/></xs:keyref></xs:element></xs:schema>')/*})(parse-xml('<r><g><k id=\"a\"/></g><g><ref to=\"a\"/></g></r>')/*)?is-valid"
     "FALSE"
     "XSD 1.1 Part 1 §3.11.4, the note to clause 4.3: `only element information items within the sub-tree rooted at the element information item being validated can be referenced successfully' — a sibling g's key does not satisfy this g's keyref")
    (("fn:xsd-validator")
     "xsd-validator(map{'schema': parse-xml('<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><xs:element name=\"r\"><xs:complexType><xs:sequence><xs:element name=\"g\"><xs:complexType><xs:sequence><xs:element name=\"k\" maxOccurs=\"unbounded\"><xs:complexType><xs:attribute name=\"id\"/></xs:complexType></xs:element></xs:sequence></xs:complexType><xs:unique name=\"U\"><xs:selector xpath=\"k\"/><xs:field xpath=\"@id\"/></xs:unique></xs:element></xs:sequence></xs:complexType></xs:element></xs:schema>')/*})(parse-xml('<r><g><k id=\"a\"/><k id=\"a\"/></g></r>')/*)?is-valid"
     "FALSE"
     "XSD 1.1 Part 1 §3.11.4 clause 4.1: a unique declared on a LOCAL element declaration is checked too")
    ;; --- the H queue (2026-10-14): an annotation's type after the OTHER F&O schema validated ---
    (("fn:node-type-annotation")
     "let $j := json-to-xml('[1]', map{'validate': true()}), $a := analyze-string('a', 'a') return (node-type-annotation($j/*)?variety, string(node-type-annotation($j/*)?name))"
     "(element-only arrayType)"
     "XDM 4.0 type-name: the JSON array keeps fn:arrayType after fn:analyze-string validated against F&O 4.0 appendix C.1 (%XSD-TYPE-OF-ANNOTATION keeps looking)")
    (("fn:node-type-annotation")
     "let $j := json-to-xml('[1]', map{'validate': true()}), $a := analyze-string('a', 'a') return data($j/*/*) instance of xs:double and node-type-annotation($j/*/*)?simple-content-type()?name = QName('http://www.w3.org/2005/xpath-functions', 'finiteNumberType')"
     "TRUE"
     "XDM 4.0 typed-value: the JSON number's value stays an xs:double after the other F&O schema validated")
    ;; --- the H queue (2026-10-14): xs:error in the builtin registry ---
    (("fn:schema-type") "let $t := schema-type(xs:QName('xs:error')) return ($t?variety, count($t?members()), $t?matches(1), string($t?base-type()?name))"
     "(union 0 FALSE xs:anySimpleType)"
     "XSD 1.1 Part 1 §3.16.7.3 xs:error: {variety} union, {member type definitions} `The empty sequence', base xs:anySimpleType — `no valid instances'")
    ;; CONTROLS — no gated name, so these must answer the SAME under
    ;; both versions. A gate that refused too much would show here.
    (()               "count(parse-xml('<r><a/><b/></r>')//*)" "3"     "CONTROL: 3.1 paths are untouched")
    (()               "reverse(1 to 3)"                    "(3 2 1)"   "CONTROL: fn:reverse is 3.1 and stays")
    (()               "array:size([1,2,3])"                "3"         "CONTROL: array:size is 3.1 and stays")
    (()               "map:size(map{1:'a'})"               "1"         "CONTROL: map:size is 3.1 and stays")
    (()               "dateTime-record(1999, 5, 31, 13, 20, 0, ())" "XPST0017"
     "F&O 4.0 appendix C: `These built-in named record types do not have an associated constructor function' — unknown under both versions (V3)")
    (()               "fn:sort-key-record()"               "XPST0017"
     "F&O 4.0 appendix C: no constructor for fn:sort-key-record (R queue, 2026-10-14)")
    ;; afl-lz L2 (2026-10-15) made fn:current an XPath function by the
    ;; draft of 15 September; the draft of 13 October gives it back to
    ;; XSLT (day6 item 03), and prod/FunctionCall.xml's two current()
    ;; cases pass
    (()               "current()"                          "XPST0017"
     "F&O 4.0 F.1.1 Functions Defined in XSLT: `fn:current XSLT 1.0 and later', one of the functions `intended to be available only when XPath is used within XSLT, and not in other host language environments'")
    (()               "fn:array-sort-key-record()"         "XPST0017"
     "F&O 4.0 appendix C: no constructor for fn:array-sort-key-record (R queue, 2026-10-14)")
    (()               "fn:division-record(1, 2)"           "XPST0017"
     "F&O 4.0 appendix C: no constructor for fn:division-record (R queue, 2026-10-14)")
    (()               "math:pi()"                          "3.141592653589793d0" "CONTROL: math:pi is 3.1 and stays")
    (()               "contains(serialize(parse-xml('<p a=\"&amp;{x}\"/>'), map{'method': 'html'}), 'a=\"&{x}\"')" "TRUE"
     "CONTROL: Serialization 3.1 §7.2, the HTML method `MUST NOT escape a & character occurring in an attribute value immediately followed by a { character' — a 3.1 rule, both versions (the H2 queue)")
    (()               "contains(serialize(parse-xml('<html><body><m xmlns=\"urn:m\"/></body></html>'), map{'method': 'html'}), '<m xmlns=\"urn:m\"/>')" "TRUE"
     "CONTROL: Serialization 3.1 §7.1, an XML island under the HTML method — `will not output an element differently from the XML output method unless' it is an HTML element — closes as XML does; both versions (the H2 queue)")
    (()               "contains(serialize(parse-xml('<html><head><script>x<p class=\"a&amp;b\">c&amp;d</p></script></head></html>'), map{'method': 'html'}), '<p class=\"a&b\">c&d</p>')" "TRUE"
     "CONTROL: Serialization 3.1 §7.1, `MUST NOT perform escaping for any text node descendant, nor for any attribute of an element node descendant, of a script or style element'; both versions (the H2 queue)")
    (()               "fn:validation-result-record(true())" "XPST0017"
     "F&O 4.0 appendix C: no constructor function for a built-in named record type — unknown under both versions (QT4 xsd-validator-094)")
    ;; --- the J1 queue (2026-10-14): spec:fn-40#functions-on-jnodes “Functions on JNodes” ---
    (("fn:jtree" "fn:jvalue") "jtree([1,2,3]) => jvalue()"   "#(1 2 3)"
     "spec:fn-40#func-jtree “fn:jtree”: `a root JNode whose jvalue property is $input'")
    (("fn:jtree" "fn:jvalue") "jtree((1, 2)) => jvalue()"    "(1 2)"
     "spec:fn-40#func-jtree “fn:jtree”: any value, a sequence too (`Generalized to accept any value as input')")
    (("fn:jtree" "fn:jkey")   "jtree(map{'a': 1}) => jkey()"  "NIL"
     "spec:fn-40#func-jkey “fn:jkey”: `If $input is a root JNode … the function returns the empty sequence'")
    (("fn:jtree" "fn:jposition") "jtree([1]) => jposition()" "NIL"
     "spec:fn-40@2026-09-15#func-jposition “fn:jposition”: a root's jposition is absent")
    (("fn:jkey")      "jkey(())"                             "NIL"       "spec:fn-40#func-jkey “fn:jkey”: () for ()")
    (("fn:jtree")     "jtree([22]) + 21"                     "43"
     "spec:xpath-40#id-atomization “Atomization”: `If the item is a JNode, its jvalue property is atomized'")
    (("fn:jtree")     "string(jtree('abc'))"                 "abc"
     "spec:fn-40#func-string “fn:string”: `the result of string(jvalue($value))'")
    (("fn:jtree")     "boolean(jtree(()))"                   "TRUE"
     "spec:xpath-40#id-ebv “Effective Boolean Value”: `a sequence whose first item is a GNode' — even one wrapping ()")
    ;; --- the J5 queue (2026-10-15): the node functions on JNodes ---
    (("fn:jtree")     "jtree([1,2,3]) => has-children()"     "TRUE"
     "spec:fn-40#func-has-children “fn:has-children”: the draft's eighth example, `fn:exists($node/child::node())'")
    (("fn:jtree")     "jtree([]) => has-children()"          "FALSE"
     "spec:fn-40#func-has-children “fn:has-children”: the draft's last example")
    (("fn:jtree")     "path(jtree(map{'a': 1}))"                "/"
     "spec:fn-40#func-path “fn:path”: `If $node is a document node, or a JNode with no parent, the function returns the string \"/\"'")
    (("fn:jtree" "fn:jvalue") "root(jtree([1, 2])) => jvalue() => array:size()" "2"
     "spec:fn-40#func-root “fn:root”: `can be applied both to XNodes and to JNodes' — a root is its own root")
    (("fn:jtree")     "jtree([]) => generate-id() => matches('^[A-Za-z][A-Za-z0-9]*$')" "TRUE"
     "spec:fn-40#func-generate-id “fn:generate-id”: `must consist of ASCII alphanumeric characters and must start with an alphabetic character'")
    (("fn:jtree")     "generate-id(jtree([1])) eq generate-id(jtree([1]))" "FALSE"
     "spec:fn-40#func-generate-id “fn:generate-id”: `if and only if ($M is $N)' — two fn:jtree calls are two roots")
    (("fn:jtree" "fn:siblings") "count(siblings(jtree([1, 2])))" "1"
     "spec:fn-40#func-siblings “fn:siblings”: `if $node is parentless … the function returns $node'")
    (("fn:jtree" "fn:transitive-closure") "count(transitive-closure(jtree([1]), function($n) { root($n) }))" "1"
     "spec:fn-40#func-transitive-closure “fn:transitive-closure”: `The function works with both XNodes and JNodes'")
    (("fn:jtree")     "deep-equal(jtree(map{'x': 1, 'y': 2}), jtree(map{'y': 2, 'x': 1}))" "TRUE"
     "spec:fn-40#func-deep-equal “fn:deep-equal”: `The jvalue property of $i1 is deep-equal to the jvalue property of $i2'")
    ;; onto main with J3 / J4 (2026-10-15): the two error cells the J5
    ;; bookings waited on, now the answers J3 and J4 give
    (("fn:jtree")     "count(jtree([1, 2])/*)"                "2"
     "spec:xpath-40#id-path-operator “Path Operator (/)”: a path step over a JNode (J3) — `If N is a JNode', E2 selects its children")
    (("fn:jtree")     "let $j := jtree([1]) return $j is $j"  "TRUE"
     "spec:xpath-40#id-node-comparisons “GNode Comparisons”: `A comparison with the is operator is true if the values of two operands are the same GNode' (J4)")
    ;; fn:path's four JNode draft examples (spec:fn-40#func-path “fn:path”), each with the
    ;; implicit wrapping of its array written as fn:jtree — the same root,
    ;; so the same answer — and each `{…}' as `map{…}', so that 3.1's
    ;; refusal is fn:jtree's XPST0017 and not the brace syntax's XPST0003.
    ;; They cannot be a draft-example row: fn:path is an F&O 3.1 name, and
    ;; a row's passing example claims a gated name (see
    ;; *DRAFT-EXAMPLE-FUNCTIONS*); as printed, 3.1 refuses them with a
    ;; syntax error, which no cell can state
    (("fn:jtree")     "let $in := jtree([ map{ \"b\": [ 3, 4 ] } ]) return path($in/*[1]/b/*[2])" "/1/b/2"
     "spec:fn-40#func-path “fn:path”: the draft's example, `\"/1/b/2\"'")
    (("fn:jtree")     "let $in := jtree([ [ map{ 'a': 1 } ], [ map{ 'a': 2 } ] ]) return path($in//a[. = 2])" "/2/1/a"
     "spec:fn-40#func-path “fn:path”: the draft's example, `\"/2/1/a\"'")
    (("fn:jtree")     "let $in := jtree([ map{ \"London\": 1, \"New York\": 2 } ]) return path($in/*/*[. = 2])" "/1/\"New York\""
     "spec:fn-40#func-path “fn:path”: the draft's example — a key not castable to xs:NCName is written quoted")
    (("fn:jtree")     "let $in := jtree([ map{ xs:date('2026-04-18'): 1, xs:date('2026-03-04'): 2 } ]) return path($in/*/*[. = 2])" "/1/child::{xs:date(\"2026-03-04\")}"
     "spec:fn-40#func-path “fn:path”: the draft's example — `child::{xs:T(\"S\")}' for a key of another type")
    (("fn:jtree")     "deep-equal(jtree([1, 2]), [1, 2])"    "FALSE"
     "spec:fn-40#func-deep-equal “fn:deep-equal”: a JNode against an array meets no condition"))
  "Every cell, with the gated names it exercises.")

(defparameter *error-cells*
  ;; (NAMES EXPRESSION CODE LABEL): the 4.0 answer must be an error whose
  ;; message carries CODE; the 3.1 answer XPST0017, as for every gated cell.
  '(
    ;; spec:xpath-40#id-item-coercion-rules “Item Coercion Rules” (13 October 2026): `an xs:double will not be cast to
    ;; type xs:integer', and relabeling needs an instance of xs:decimal — so
    ;; F&O §9.4.2's note `the integral components may be supplied as
    ;; xs:double values' contradicts the coercion rules it cites
    ;; (docs/xslt-40-draft-errata.md item 11). The argument is now coerced to
    ;; fn:dateTime-record (issue #20 call 1), and the normative rule wins, as
    ;; QT4 fn-build-dateTime-gDay-coercion-from-xs-double expects.
    (("fn:build-dateTime") "string(build-dateTime(map{'day':3.1e1}))" "XPTY0004"
     "spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”: an xs:double is not coerced to xs:integer")
    (("fn:csv-to-arrays") "csv-to-arrays('a\"b')" "FOCV0001"
     "spec:fn-40#csv-field-quoting “Field quoting”: a quote character inside an unquoted field")
    (("fn:csv-to-arrays") "csv-to-arrays('\"a\" ,b')" "FOCV0001"
     "spec:fn-40#csv-field-quoting “Field quoting”: `whitespace or other characters occur between a quote character and the nearest separator'")
    (("fn:csv-to-arrays") "csv-to-arrays('\"a')" "FOCV0001"
     "spec:fn-40@2026-09-15#func-csv-to-arrays “fn:csv-to-arrays”: a quoted field that is not closed")
    (("fn:csv-to-arrays") "csv-to-arrays('a', map{'separator': ';;'})" "FOCV0002"
     "spec:fn-40@2026-09-15#func-csv-to-arrays “fn:csv-to-arrays”: an option that `is not a single character'")
    (("fn:csv-to-arrays") "csv-to-arrays('a', map{'separator': '\"'})" "FOCV0002"
     "spec:fn-40#csv-delimiters “CSV separator and quoting”: `the same character is used in multiple roles'")
    (("fn:csv-to-arrays") "csv-to-arrays('a', map{'separator': codepoints-to-string(10)})" "FOCV0002"
     "spec:fn-40@2026-09-15#func-csv-to-arrays “fn:csv-to-arrays”: a newline as a special character")
    (("fn:csv-to-arrays") "csv-to-arrays('a', map{'row-delimiter': ';'})" "XPTY0004"
     "spec:fn-40#options “Options”: an option `whose key is not described in the specification'")
    (("fn:csv-to-arrays") "csv-to-arrays('a', map{'trim-whitespace': 'yes'})" "XPTY0004"
     "spec:fn-40#options “Options”: an option value that is not of the required type")
    (("fn:parse-csv") "parse-csv('x,y', map{'header': ('p', 'q')})?get(1, 'r')" "FOCV0004"
     "spec:fn-40#parsed-csv-structure-record “Record fn:parsed-csv-structure-record”: get by a name that is not in the column index")
    ;; xs:integer since the draft of 28 October 2026, where get(0, 1) is ""
    ;; (*CELLS*); it was xs:positiveInteger, and get(0, 1) this error
    (("fn:parse-csv") "parse-csv('x,y')?get('one', 1)" "XPTY0004"
     "spec:fn-40#parsed-csv-structure-record “Record fn:parsed-csv-structure-record”: $r is an xs:integer")
    (("fn:parse-csv") "parse-csv('x,y', map{'header': 1})" "XPTY0004"
     "spec:fn-40#func-parse-csv “fn:parse-csv”: header is `a single boolean, or a sequence of zero or more strings'")
    ;; `a"b' itself, until internal record of 2026-12-04: a quote character in an unquoted field
    ;; is an ordinary one since the draft of 13 October 2026
    (("fn:csv-to-xml") "csv-to-xml('\"a\"b')" "FOCV0001"
     "spec:fn-40#func-csv-to-xml “fn:csv-to-xml”: `Error Conditions: See fn:parse-csv'")
    ;; --- the element-to-map family ---
    (("fn:element-to-map") "element-to-map(parse-xml('<a><b/></a>'), map{'plan': map{'a': map{'layout':'empty-plus'}}})" "FOJS0008"
     "spec:fn-40#func-element-to-map “fn:element-to-map”: a layout that fails, with no fallback")
    (("fn:element-to-map") "element-to-map(parse-xml('<a><b/></a>'), map{'plan': map{'b': map{'layout':'error'}}})" "FOJS0008"
     "spec:fn-40#func-element-to-map “fn:element-to-map”: the error layout")
    (("fn:element-to-map") "element-to-map(parse-xml('<a>x<i/></a>'), map{'plan': map{'a': map{'layout':'simple'}, '*': map{'layout':'empty'}}})" "FOJS0008"
     "spec:fn-40#id-conversion-plan-structure “Structure of the conversion plan”: a fallback that fails is unrecoverable")
    (("fn:element-to-map") "element-to-map(parse-xml('<a><b/><b/><c/></a>'), map{'plan': map{'a': map{'layout':'list', 'child':'b'}}})" "FOJS0008"
     "spec:fn-40#id-list-layout “Layout: Simple List”: a list of two names fails (the child named since internal record of 2026-11-15: a list entry without one is XPTY0004)")
    (("fn:element-to-map") "element-to-map(parse-xml('<a><b/><b/></a>'), map{'plan': map{'a': map{'layout':'list'}}})" "XPTY0004"
     "spec:fn-40#id-conversion-plan-structure “Structure of the conversion plan”: `The child entry is non-empty if and only if the value of layout is list or list-plus'")
    (("fn:element-to-map") "element-to-map(parse-xml('<a>haha</a>'), map{'plan': map{'a': map{'layout':'simple','type':'boolean'}}})" "FOJS0010"
     "spec:fn-40#func-element-to-map “fn:element-to-map”: the draft's eighth example")
    (("fn:element-to-map") "element-to-map(parse-xml('<a/>'), map{'plan': map{'a': map{'layout':'dramatic'}}})" "XPTY0004"
     "spec:fn-40#func-element-to-map “fn:element-to-map”: an error in the plan is a type error")
    (("fn:element-to-map") "element-to-map(parse-xml('<a/>'), map{'plan': map{'a': map{'layout':'simple'}, 'zz': map{'layout':'nope'}, '*': map{'layout':'xml'}}})" "XPTY0004"
     "spec:fn-40#id-conversion-plan-structure “Structure of the conversion plan”: plan errors are reported even with a fallback")
    (("fn:element-to-map") "element-to-map(parse-xml('<a/>'), map{'plan': map{'a': map{'layout':'record','type':'integer'}}})" "XPTY0004"
     "spec:fn-40#id-conversion-plan-structure “Structure of the conversion plan”: a type belongs to the simple layouts")
    (("fn:element-to-map") "element-to-map(parse-xml('<a/>'), map{'plan': map{'a': map{'layout':'record','child':'b'}}})" "XPTY0004"
     "spec:fn-40#id-conversion-plan-structure “Structure of the conversion plan”: a child belongs to the list layouts")
    (("fn:element-to-map") "element-to-map(parse-xml('<a/>'), map{'name-format':'bad'})" "XPTY0004"
     "spec:fn-40#func-element-to-map “fn:element-to-map”: name-format is one of four")
    (("fn:element-to-map") "element-to-map(parse-xml('<a/>'), map{'colour':'green'})" "XPTY0004"
     "spec:fn-40#options “Options”: an option the section does not describe")
    (("fn:element-to-map") "element-to-map((parse-xml('<a/>')/*, parse-xml('<b/>')/*))" "XPTY0004"
     "spec:fn-40#func-element-to-map “fn:element-to-map”: one node at most")
    (("fn:map-to-element") "map-to-element(map{})" "FOJS0009"
     "spec:fn-40#id-converting-maps-to-elements “Converting maps to elements”: not a single-entry map")
    (("fn:map-to-element") "map-to-element(map{'a': ['x','y']})" "FOJS0009"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: two consecutive atomic members")
    (("fn:map-to-element") "map-to-element(map{'a': ['1','2']}, map{'plan': map{'a': map{'layout':'list'}}})" "XPTY0004"
     "spec:fn-40#id-conversion-plan-structure “Structure of the conversion plan”: `The child entry is non-empty if and only if the value of layout is list or list-plus' (FOJS0009 until internal record of 2026-11-15)")
    (("fn:element-to-map") "element-to-map(parse-xml('<p>x</p>')/*, map{'plan': map{'p': map{'layout':'simple', 'colour':'green'}}})" "XPTY0004"
     "spec:fn-40#id-conversion-plan-structure “Structure of the conversion plan”: a plan entry is an fn:element-conversion-plan-record, no other field")
    (("fn:element-to-map") "element-to-map(parse-xml('<a_xD800_/>')/*, map{'escape-names': true()})" "FOCH0001"
     "spec:fn-40#func-element-to-map “fn:element-to-map”: a decoded escape sequence that is not a valid XML character")
    (("fn:map-to-element") "map-to-element(map{'a': 'x'}, map{'plan': map{'a': map{'layout':'empty'}}})" "FOJS0009"
     "spec:fn-40#id-map-to-element-plan “Selecting a layout”: a value that matches none of its candidate layouts")
    ;; internal record of 2026-11-16 (decision of 2026-11-15): xml layout over a value that is not a
    ;; string is refused by the selection (CHECK-XML-LAYOUT-REFUSAL-OWNER
    ;; pins whose refusal it is), a plan entry of xml layout with a child or
    ;; a type by the plan before any value
    (("fn:map-to-element") "map-to-element(map{'a': 1}, map{'plan': map{'a': map{'layout':'xml'}}})" "FOJS0009"
     "spec:fn-40#id-map-to-element-plan “Selecting a layout”: xml layout matches only a string (QT4 map-to-element-215)")
    (("fn:map-to-element") "map-to-element(map{'a': map{'b':'c'}}, map{'plan': map{'*': map{'layout':'xml'}}})" "FOJS0009"
     "spec:fn-40#id-map-to-element-plan “Selecting a layout”: a map under a fallback of xml layout")
    (("fn:map-to-element") "map-to-element(map{'a': '<b/>'}, map{'plan': map{'a': map{'layout':'xml','child':'b'}}})" "XPTY0004"
     "spec:fn-40#id-conversion-plan-structure “Structure of the conversion plan”: a child belongs to the list layouts, xml's value unread")
    (("fn:map-to-element") "map-to-element(map{'a': '<b/>'}, map{'plan': map{'a': map{'layout':'xml','type':'integer'}}})" "XPTY0004"
     "spec:fn-40#id-conversion-plan-structure “Structure of the conversion plan”: a type belongs to the simple layouts, xml's value unread")
    (("fn:map-to-element") "map-to-element(map{'a b':'x'})" "FOJS0009"
     "spec:fn-40#id-converting-maps-to-elements “Converting maps to elements”: a key that is no name")
    (("fn:map-to-element") "map-to-element(map{'y:a':'x'}, map{'name-format':'lexical'})" "FOJS0009"
     "spec:fn-40#id-converting-maps-to-elements “Converting maps to elements”: a prefix the static context does not bind")
    (("fn:map-to-element") "map-to-element(map{'a': map{'#content':'x', 'b':'y'}})" "FOJS0009"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: simple content combined with child elements")
    (("fn:map-to-element") "map-to-element(map{'a': map{'@x': (1, 2)}})" "FOJS0009"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: an attribute's value is one atomic item")
    (("fn:map-to-element") "map-to-element(map{'a': [map{'#comment':'a--b'}]})" "FOJS0009"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: a comment that would not be well-formed")
    (("fn:map-to-element") "map-to-element(map{'a': [map{'#comment':'ab-'}]})" "FOJS0009"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: nor may a comment end in a hyphen")
    (("fn:map-to-element") "map-to-element(map{'a': [map{'#processing-instruction': map{'#target':'xml', '#data':'d'}}]})" "FOJS0009"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: an invalid processing-instruction target")
    (("fn:map-to-element") "map-to-element(map{'a':'<b/><c/>'}, map{'plan': map{'a': map{'layout':'xml'}}})" "FOJS0009"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: xml layout is one element")
    (("fn:map-to-element") "map-to-element(map{'a':'<!--c--><b/>'}, map{'plan': map{'a': map{'layout':'xml'}}})" "FOJS0009"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: xml layout is the serialization of the element itself")
    (("fn:map-to-element") "map-to-element(map{'a': [map{'@x':'1'}, map{'@x':'2'}]})" "FOJS0009"
     "spec:fn-40#id-map-to-element-value “Reconstructing an element”: the result must be a well-formed element")
    (("fn:map-to-element") "map-to-element('x')" "XPTY0004"
     "spec:fn-40#func-map-to-element “fn:map-to-element”: $map is a map")
    (("fn:map-to-element") "map-to-element(map{'a':'x'}, map{'plan': map{'a': map{'layout':'x'}}})" "XPTY0004"
     "spec:fn-40#func-map-to-element “fn:map-to-element”: an error in the plan is a type error")
    ;; --- fn:collation, fn:collation-available, fn:hash ---
    (("fn:collation") "collation(map{1:'x'})" "XPTY0004"
     "spec:fn-40#func-collation “fn:collation”: a key that is not a string")
    (("fn:collation") "collation(map{'lang': map{}})" "XPTY0004"
     "spec:fn-40#func-collation “fn:collation”: a value not castable to xs:string")
    (("fn:collation") "collation('x')" "XPTY0004"
     "spec:fn-40#func-collation “fn:collation”: $options is a map")
    (("fn:collation-available") "collation-available(123)" "XPTY0004"
     "spec:fn-40#func-collation-available “fn:collation-available”: $collation is a string")
    (("fn:hash") "hash('password123', 'sha-unknown')" "FOHA0001"
     "spec:fn-40#func-hash “fn:hash”: the draft's last example")
    ;; until 2026-10-19 hash('ABC', 'BLAKE3') here, FOHA0001 while the engine
    ;; had no BLAKE3; it has one now (Cloud2 B3), pinned in xqueryx-tests
    (("fn:hash") "hash('ABC', 'BLAKE2')" "FOHA0001"
     "spec:fn-40#func-hash “fn:hash”: an algorithm the draft does not name (MD5, SHA-1, SHA-256, BLAKE3, CRC-32)")
    (("fn:hash") "hash(('a', 'b'))" "XPTY0004"
     "spec:fn-40#func-hash “fn:hash”: one value at most")
    (("fn:hash") "hash(current-date())" "XPTY0004"
     "spec:fn-40#func-hash “fn:hash”: a string or a binary value")
    ;; --- F&O 4.0's date/time additions ---
    (("fn:seconds") "seconds(number('NaN'))" "FOCA0002"
     "spec:xpath-40#id-coercion-rules “Coercion Rules”: a double `is cast to' the required xs:decimal, and NaN has no decimal — the cast's error (QT4 seconds-900 expects XPTY0004)")
    (("fn:seconds") "seconds((30, 90))" "XPTY0004"
     "spec:fn-40#func-seconds “fn:seconds”: one value at most")
    (("fn:build-dateTime") "build-dateTime(map{'hours':12, 'seconds':30})" "FODT0005"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: not one of the eight sets of fields")
    (("fn:build-dateTime") "build-dateTime(map{})" "FODT0005"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: no field at all")
    (("fn:build-dateTime") "build-dateTime(map{'year':2007, 'timezone':xs:dayTimeDuration('PT15H')})" "FODT0003"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: a timezone outside -PT14H to PT14H")
    (("fn:build-dateTime") "build-dateTime(map{'year':1, 'month':13})" "FORG0001"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: a month outside the datatype's range")
    (("fn:build-dateTime") "build-dateTime(map{'year':2023, 'month':2, 'day':30})" "FORG0001"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: `if day is 30 and month is 2'")
    (("fn:build-dateTime") "build-dateTime(map{'hours':24, 'minutes':0, 'seconds':0})" "FORG0001"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: midnight is hours zero, not 24")
    (("fn:build-dateTime") "build-dateTime(map{'hours':0, 'minutes':0, 'seconds':60})" "FORG0001"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: seconds outside the range")
    (("fn:build-dateTime") "build-dateTime(map{'day':'x'})" "XPTY0004"
     "spec:fn-40#func-build-dateTime “fn:build-dateTime”: a field of the wrong type")
    (("fn:parts-of-dateTime") "parts-of-dateTime(xs:dayTimeDuration('PT5H'))" "XPTY0004"
     "spec:fn-40#func-parts-of-dateTime “fn:parts-of-dateTime”: a Gregorian value")
    ;; xs:integer? since the draft of 28 October 2026, where unix-dateTime(-1)
    ;; is an instant of 1969 (*CELLS*); it was xs:nonNegativeInteger?
    (("fn:unix-dateTime") "unix-dateTime('-1')" "XPTY0004"
     "spec:fn-40#func-unix-dateTime “fn:unix-dateTime”: an xs:integer")
    (("fn:civil-timezone") "civil-timezone(xs:dateTime('2024-12-31T23:59:59Z'), 'North/Pole')" "FODT0004"
     "spec:fn-40#func-civil-timezone “fn:civil-timezone”: `the case where the given place is not present in the timezone database' (Cloud1 TZ, 2026-10-19: the engine reads the database; until then every place was FODT0004)")
    (("fn:civil-timezone") "civil-timezone(current-date(), 'Europe/Rome')" "XPTY0004"
     "spec:fn-40#func-civil-timezone “fn:civil-timezone”: $value is an xs:dateTime")
    ;; --- the V queue: fn:highest, fn:lowest ---
    (("fn:highest") "highest(parse-xml('<a x=\"ten\"/>')/*/@*)" "FORG0001"
     "spec:fn-40#func-highest “fn:highest”: an untyped key not castable to xs:double")
    (("fn:lowest") "lowest((1, 'a'))" "XPTY0004"
     "spec:fn-40#func-lowest “fn:lowest”: keys not comparable using lt")
    ;; --- the V queue: names and node sets ---
    (("fn:parse-QName") "parse-QName('a b')" "FOCA0002"
     "spec:fn-40#func-parse-QName “fn:parse-QName”: not an EQName")
    (("fn:parse-QName") "parse-QName('Q{}p:person')" "FOCA0002"
     "spec:fn-40#func-parse-QName “fn:parse-QName”: a prefix with the namespace URI absent")
    (("fn:parse-QName") "parse-QName('nosuchprefix:person')" "FONS0004"
     "spec:fn-40#func-parse-QName “fn:parse-QName”: a prefix the static context does not bind")
    (("fn:in-scope-namespaces") "in-scope-namespaces(parse-xml('<a/>'))" "XPTY0004"
     "spec:fn-40#func-in-scope-namespaces “fn:in-scope-namespaces”: an element node")
    (("fn:transitive-closure") "transitive-closure(parse-xml('<a/>'), function($n) { 1 })" "XPTY0004"
     "spec:fn-40#func-transitive-closure “fn:transitive-closure”: the step function returns nodes")
    ;; --- the V queue: fn:matching-segments, fn:regex ---
    (("fn:matching-segments") "matching-segments('a', '(')" "FORX0002"
     "spec:fn-40#func-matching-segments “fn:matching-segments”: an invalid pattern")
    (("fn:matching-segments") "matching-segments('a', 'a', 'z')" "FORX0001"
     "spec:fn-40#func-matching-segments “fn:matching-segments”: invalid flags")
    (("fn:regex") "regex('(')" "FORX0002"
     "spec:fn-40#func-regex “fn:regex”: the pattern is judged when the record is made")
    (("fn:regex") "regex('a', 'z')" "FORX0001"
     "spec:fn-40#func-regex “fn:regex”: and the flags")
    (("fn:regex") "regex('aaa')?matches(())" "XPTY0004"
     "spec:fn-40#compiled-regex-record “Record fn:compiled-regex-record”: matches is fn($s as xs:string)")
    (("fn:regex") "regex('aaa')?matches('a', 'b')" "XPTY0004"
     "spec:fn-40#compiled-regex-record “Record fn:compiled-regex-record”: of arity one")
    ;; --- the S queue (2026-10-14) ---
    (("fn:node-type-annotation") "node-type-annotation(parse-xml('<a/>'))" "XPTY0004"
     "spec:fn-40#func-node-type-annotation “fn:node-type-annotation”: $node as (element() | attribute())")
    (("fn:atomic-type-annotation") "atomic-type-annotation(())" "XPTY0004"
     "spec:fn-40#func-atomic-type-annotation “fn:atomic-type-annotation”: $value as xs:anyAtomicType, exactly one")
    (("fn:schema-type") "schema-type(xs:QName('xs:integer'))?constructor('x')" "FORG0001"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record” constructor: the cast's own error")
    (("fn:schema-type") "schema-type(xs:QName('xs:integer'))?matches(())" "XPTY0004"
     "spec:fn-40#schema-type-record “Record fn:schema-type-record” matches: fn($v as xs:anyAtomicType)")
    ;; --- the S queue (2026-10-14): fn:xsd-validator ---
    (("fn:xsd-validator") "xsd-validator()(parse-xml-fragment('<a/><b/>'))" "XPTY0004"
     "spec:fn-40#func-xsd-validator “fn:xsd-validator”: $target as document-node(*), spec:xpath-40#node-types “Node Types” `exactly one element node' — the draft followed against QT4 -029 and -089 (XQDY0061), with -026")
    (("fn:xsd-validator") "xsd-validator()(parse-xml-fragment('<a/>text'))" "XPTY0004"
     "spec:xpath-40#node-types “Node Types” document-node(*): `zero text nodes'")
    (("fn:xsd-validator") "xsd-validator()(1)" "XPTY0004"
     "spec:fn-40#func-xsd-validator “fn:xsd-validator”: V's argument is a document, element or attribute node")
    (("fn:xsd-validator") "xsd-validator()((parse-xml('<a/>')/*, parse-xml('<a/>')/*))" "XPTY0004"
     "spec:fn-40#func-xsd-validator “fn:xsd-validator”: … at most one")
    (("fn:xsd-validator") "xsd-validator(map{'type': xs:QName('xs:nosuch')})" "XQST0104"
     "spec:fn-40#func-xsd-validator “fn:xsd-validator” type: `The type must be present in the assembled schema'")
    (("fn:xsd-validator") "xsd-validator(map{'validation-mode': 'loose'})" "XPTY0004"
     "spec:fn-40#func-xsd-validator “fn:xsd-validator” validation-mode: strict, lax or by-type")
    (("fn:xsd-validator") "xsd-validator(map{'validation': 'lax'})" "XPTY0004"
     "spec:fn-40#options “Options”: an option the specification does not describe")
    (("fn:xsd-validator") "xsd-validator(map{'schema': parse-xml('<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\"><xs:element name=\"a\"/><xs:element name=\"a\"/></xs:schema>')/*})" "FODC0015"
     "spec:fn-40#func-xsd-validator “fn:xsd-validator”: `if it is not possible to assemble a valid and consistent schema'")
    ;; --- the H queue (2026-10-14): fn:parse-html ---
    (("fn:parse-html") "parse-html('<p>x</p>', map{'fail-on-error': true()})" "FODC0011"
     "spec:fn-40#func-parse-html “fn:parse-html” fail-on-error: `A parsing error should result in the function failing with a dynamic error' — no doctype is one")
    (("fn:parse-html") "parse-html(xs:hexBinary('00'), map{'encoding': 'nosuch'})" "FODC0011"
     "spec:fn-40#func-parse-html “fn:parse-html”: `This includes the case where $value cannot be decoded using the specified encoding'")
    (("fn:parse-html") "parse-html('<p>x</p>', map{'method': 'html'})" "XPTY0004"
     "spec:fn-40#options “Options”: method is no option of fn:parse-html in this draft")
    (("fn:parse-html") "parse-html(1)" "XPTY0004"
     "spec:fn-40#func-parse-html “fn:parse-html”: $value as (xs:string | xs:hexBinary | xs:base64Binary)?")
    (("fn:node-type-annotation")
     "let $j := json-to-xml('[1]', map{'validate': true()}), $a := analyze-string('a', 'a') return if (exists(node-type-annotation($j/*))) then data($j/*) else ()" "FOTY0012"
     "F&O 3.1 §2.4 fn:data: an element of element-only content has no typed value — still so after the other F&O schema validated")
    ;; --- the J1 queue (2026-10-14) ---
    (("fn:jkey") "parse-xml('<a/>') => jkey()" "XPTY0004"
     "spec:fn-40#func-jkey “fn:jkey”: `not an instance of the sequence type jnode()?' — an XNode is no JNode")
    (("fn:jvalue") "jvalue(1)" "XPTY0004"
     "spec:fn-40#func-jvalue “fn:jvalue”: $input as jnode()?")
    (("fn:jposition") "function() { jposition() }()" "XPDY0002"
     "spec:fn-40@2026-09-15#func-jposition “fn:jposition”: `If the context value is absent, type error [err:XPDY0002]'")
    (("fn:jtree") "string(jtree([1]))" "FOTY0014"
     "spec:fn-40#func-string “fn:string”: `This will fail in the case where jvalue($value) is a map or an array'")
    ;; --- the J5 queue (2026-10-15) ---
    ;; the two refusals the J5 bookings waited on (a path step over a JNode,
    ;; `is' over JNodes) went red when J3 / J4 landed, as they were written
    ;; to; onto main (2026-10-15) they are *CELLS*, with the answers J3 / J4 give
    ;; J6 (2026-10-15): the corpus's record form, refused by the draft's type
    (("array:of-members") "array:of-members(map{'value': 1})" "XPTY0004"
     "spec:fn-40#func-array-of-members “array:of-members”: `$input as jnode()*' — `The input to the function is now a sequence of JNodes' (PR 2814); a record(value) map is no JNode")
    (("fn:jtree" "fn:jvalue") "has-children(jvalue(jtree(map{'a': 1})))" "XPTY0004"
     "spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”: no item coercion rule makes a map a JNode — spec:fn-40@2026-10-28#func-has-children “fn:has-children”'s note that one `will automatically be coerced' is not followed (QT4 fn-has-children-048)")
    (("fn:jtree") "path(jtree([1]), map{'origin': jtree([1])})" "FOPA0001"
     "spec:fn-40#func-path “fn:path”: `If the value of the origin option is a node that is not an ancestor of $node'"))
  "Cells whose 4.0 answer is an error, judged by its code.")

(defun ans (expr version)
  (handler-case
      (let ((ck:*language-version* version))
        (princ-to-string
         (funcall (find-symbol "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL")
                  expr :environment
                  (funcall (find-symbol "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL")))))
    (error (c)
      (let ((s (princ-to-string c)))
        (if (search "XPST0017" s) "XPST0017" (format nil "ERROR: ~a" s))))))

(defun ans-xquery (text version)
  "ANS for a text only the XQuery reader takes — a direct element
   constructor, as F&O 4.0's examples of the element-to-map family write
   their elements. A syntax refusal when no XQuery reader is loaded, so
   that such an example is then counted unreadable, never passed."
  (let ((evaluate (and (find-package "CL-XML-VOCABULARIES/XQUERY")
                       (find-symbol "EVALUATE-XQUERY" "CL-XML-VOCABULARIES/XQUERY"))))
    (if (and evaluate (fboundp evaluate))
        (handler-case
            (let ((ck:*language-version* version))
              (princ-to-string (funcall evaluate text)))
          (error (c)
            (let ((s (princ-to-string c)))
              (if (search "XPST0017" s) "XPST0017" (format nil "ERROR: ~a" s)))))
        "ERROR: XPST0003 (no XQuery reader is loaded)")))

(defun gate-symbol (name)
  "\"prefix:local\" -> the implementation symbol, or NIL."
  (let* ((colon (position #\: name))
         (prefix (subseq name 0 colon))
         (local (subseq name (1+ colon)))
         ;; the home by the registry (internal record of 2026-11-19: no longer a table of names)
         (pkg (funcall (find-symbol "SIGNATURE-PREFIX-HOME" "CL-XML-VOCABULARIES/EVAL")
                       prefix)))
    (and pkg (find-symbol local pkg))))

(defun check-error-cells ()
  (dolist (cell *error-cells*)
    (destructuring-bind (names expr code label) cell
      (incf *checks*)
      (let ((got (ans expr :4.0)))
        ;; a retired function's cell pins its XPST0017 (CHECK-CELLS)
        (unless (if (some #'retired-name-p names)
                    (equal got "XPST0017")
                    (and (eql 0 (search "ERROR:" got)) (search code got)))
          (fail "4.0 ~a [~a]: got ~s, wanted an error ~a" label expr got code)))
      (incf *checks*)
      (let ((got (ans expr :3.1)))
        (unless (equal got "XPST0017")
          (fail "3.1 ~a [~a]: got ~s, wanted XPST0017" label expr got)))
      (dolist (n names)
        (let ((sym (gate-symbol n)))
          (when sym (pushnew sym *exercised*)))))))

(defun check-civil-timezone-seam ()
  "fn:civil-timezone through its seam (2026-10-12). spec:fn-40#func-civil-timezone “fn:civil-timezone”'s `the
   IANA timezone database or an alternative authoritative source' is read
   by default from the engine's own database (EVAL::TZ-CIVIL-TIMEZONE-
   RESOLVER, Cloud1 TZ 2026-10-19), and a host may rebind
   EVAL:*CIVIL-TIMEZONE-RESOLVER* to supply its own, in seconds east of
   UTC. Here a host of two places supplies it —
   America/New_York for 2024 on, with that year's two changes, and
   Asia/Kolkata — and the draft's two examples those places cover are
   asked, with the edges of the seam: the resolver is given the INSTANT
   (a change is found from a value written in another timezone), a place
   it does not know and the default place it does not have are
   err:FODT0004, and so is a date its data `does not cover'."
  (let* ((resolver (find-symbol "*CIVIL-TIMEZONE-RESOLVER*" "CL-XML-VOCABULARIES/EVAL"))
         (seconds (find-symbol "DATETIME-TO-SECONDS-WITH-IMPLICIT-TZ" "CL-XML-VOCABULARIES/FN"))
         (evaluate (find-symbol "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL"))
         (environment (find-symbol "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL")))
    (incf *checks*)
    (unless (and resolver (boundp resolver) seconds evaluate environment)
      (fail "civil-timezone seam: the resolver special does not resolve")
      (return-from check-civil-timezone-seam nil))
    (unless (eq (symbol-value resolver) (find-symbol "TZ-CIVIL-TIMEZONE-RESOLVER" "CL-XML-VOCABULARIES/EVAL"))
      (fail "civil-timezone seam: the default resolver is ~s, not the engine's database" (symbol-value resolver)))
    (flet ((instant (lexical)
             (funcall seconds
                      (funcall evaluate (format nil "xs:dateTime('~a')" lexical)
                               :environment (funcall environment)))))
      (let* ((covered-from (instant "2024-01-01T00:00:00Z"))
             (summer-from (instant "2024-03-10T07:00:00Z"))
             (summer-to (instant "2024-11-03T06:00:00Z"))
             (table (lambda (datetime place)
                      (let ((at (funcall seconds datetime)))
                        (cond ((equal place "Asia/Kolkata") (* 60 330))
                              ;; a probe, not a place: the timezone of the
                              ;; value the resolver was handed
                              ((equal place "Test/Echo")
                               (* 60 (funcall (find-symbol "DT-TIMEZONE" "CL-XML-VOCABULARIES/DATETIME")
                                              datetime)))
                              ((not (equal place "America/New_York")) nil)
                              ((< at covered-from) nil)
                              ((and (<= summer-from at) (< at summer-to)) (* 60 -240))
                              (t (* 60 -300)))))))
        (dolist (cell '(("civil-timezone(xs:dateTime('2024-12-31T23:59:59Z'), 'America/New_York')" "-PT5H"
                         "the draft's first example (written in UTC)")
                        ("civil-timezone(xs:dateTime('2024-06-30T23:59:59Z'), 'America/New_York')" "-PT4H"
                         "the draft's second example (written in UTC)")
                        ("civil-timezone(xs:dateTime('2024-03-10T06:59:59Z'), 'America/New_York')" "-PT5H"
                         "the second before the change")
                        ("civil-timezone(xs:dateTime('2024-03-10T07:00:00Z'), 'America/New_York')" "-PT4H"
                         "the change")
                        ("civil-timezone(xs:dateTime('2024-03-10T16:00:00+09:00'), 'America/New_York')" "-PT4H"
                         "the same instant written in another timezone: `unrelated to the timezone applicable to the requested $place'")
                        ("civil-timezone(xs:dateTime('2024-01-01T12:00:00Z'), 'Asia/Kolkata')" "PT5H30M"
                         "a place with no change")
                        ("civil-timezone(xs:dateTime('2024-01-01T12:00:00'), 'Test/Echo') eq implicit-timezone()" "TRUE"
                         "`If the supplied $value has no timezone then the implicit timezone from the dynamic context is used'")
                        ("civil-timezone(xs:dateTime('2024-01-01T12:00:00Z'), 'North/Pole')" "FODT0004"
                         "a place the host's data does not have")
                        ("civil-timezone(xs:dateTime('1999-01-01T12:00:00Z'), 'America/New_York')" "FODT0004"
                         "a date the host's data does not cover")
                        ("civil-timezone(xs:dateTime('2024-01-01T12:00:00Z'))" "FODT0004"
                         "a default place the host does not have")
                        ("civil-timezone(xs:dateTime('2024-06-30T23:59:59Z'), 'America/New_York') instance of xs:dayTimeDuration" "TRUE"
                         "the result is an xs:dayTimeDuration")))
          (destructuring-bind (expression want label) cell
            (incf *checks*)
            (let ((got (progv (list resolver) (list table)
                         (ans (if (or (string= want "FODT0004") (string= want "TRUE"))
                                  expression
                                  (format nil "string(~a)" expression))
                              :4.0))))
              (unless (if (string= want "FODT0004") (search want got) (equal got want))
                (fail "civil-timezone seam, ~a [~a]: got ~s, wanted ~s" label expression got want)))))
        (let ((sym (gate-symbol "fn:civil-timezone")))
          (when sym (pushnew sym *exercised*)))))))

(defun file-uri (path)
  "PATH (a pathname or an absolute native path) as the file: URI the engine
   itself writes for it (FN::PATH-TO-FILE-URI, internal record of 2026-12-16's one rule): on
   Windows file:///C:/…. Until internal record of 2026-12-16 these cells wrote `file://' + the
   namestring, which on Windows put the drive in the URI's authority, and
   internal record of 2026-12-15's authority rule rightly refused it — 15 of fn40's checks."
  (funcall (find-symbol "PATH-TO-FILE-URI" "CL-XML-VOCABULARIES/FN") path))

(defun check-resource-readers ()
  "fn:unparsed-binary and fn:csv-doc on files this check writes
   (2026-10-12): a cell needs a resource, and *CELLS* has only
   expressions. Three octets no text encoding would leave alone — 0, 255
   and a line feed — come back as their base64 (spec:fn-40#func-unparsed-binary “fn:unparsed-binary”: `the
   binary representation of the resource'), and a CSV file is read as
   fn:unparsed-text => fn:parse-csv reads it (spec:fn-40#func-csv-doc “fn:csv-doc”).
   Each file named by its URI as the engine writes it (FILE-URI, internal record of 2026-12-16)."
  (let* ((directory (uiop:temporary-directory))
         (binary (merge-pathnames "cl-xml-vocabularies-fn40-octets.bin" directory))
         (csv (merge-pathnames "cl-xml-vocabularies-fn40-table.csv" directory))
         (binary-uri (file-uri binary))
         (csv-uri (file-uri csv)))
    (with-open-file (out binary :direction :output :if-exists :supersede
                                :element-type '(unsigned-byte 8))
      (write-sequence #(0 255 10) out))
    (with-open-file (out csv :direction :output :if-exists :supersede :external-format :utf-8)
      (format out "name,city~%Bob,Berlin~%"))
    (dolist (cell `((("fn:unparsed-binary")
                     ,(format nil "string(unparsed-binary('~a'))" binary-uri)
                     "AP8K" "the octets, undecoded")
                    (("fn:unparsed-binary")
                     ,(format nil "unparsed-binary('~a') instance of xs:base64Binary" binary-uri)
                     "TRUE" "the result is xs:base64Binary")
                    (("fn:unparsed-binary")
                     ,(format nil "unparsed-binary('~a#frag')" binary-uri)
                     "FOUT1170" "a fragment identifier is refused")
                    (("fn:unparsed-binary")
                     ,(format nil "unparsed-binary('~a.absent')" binary-uri)
                     "FOUT1170" "a resource that cannot be retrieved")
                    (("fn:csv-doc")
                     ,(format nil "csv-doc('~a', map{'header': true()})?get(1, 'city')" csv-uri)
                     "Berlin" "fn:unparsed-text => fn:parse-csv, with its options")
                    (("fn:csv-doc")
                     ,(format nil "array:size(csv-doc('~a')?rows[1])" csv-uri)
                     "2" "and without them, the header is a row")
                    (("fn:csv-doc")
                     ,(format nil "csv-doc('~a.absent')" csv-uri)
                     "FOUT1170" "fn:unparsed-text's error for a missing resource")
                    (("fn:csv-doc")
                     ,(format nil "csv-doc('~a', map{'separator': ';;'})" csv-uri)
                     "FOCV0002" "fn:parse-csv's error for its options")
                    ;; the S queue (2026-10-14): the octet 255 decodes as no UTF-8
                    (("fn:csv-doc")
                     ,(format nil "csv-doc('~a')" binary-uri)
                     "FOUT1200" "spec:fn-40#id-element-layouts “Element Layouts”: no encoding candidate, and the octets do not decode")
                    (("fn:parse-csv")
                     ,(format nil "parse-csv(unparsed-text('~a', 'utf-8'))" binary-uri)
                     "FOUT1190" "… with an encoding given, fn:unparsed-text's octets that do not decode are FOUT1190")))
      (destructuring-bind (names expression want label) cell
        (incf *checks*)
        (let ((got (ans expression :4.0))
              (error-p (and (= (length want) 8) (every #'alphanumericp want)
                            (digit-char-p (char want 7)) (upper-case-p (char want 0)))))
          (unless (if error-p (search want got) (equal got want))
            (fail "resource readers, ~a [~a]: got ~s, wanted ~s" label expression got want)))
        (incf *checks*)
        (let ((got-31 (ans expression :3.1)))
          (unless (equal got-31 "XPST0017")
            (fail "3.1 resource readers [~a]: got ~s, wanted XPST0017" expression got-31)))
        (dolist (name names)
          (let ((sym (gate-symbol name)))
            (when sym (pushnew sym *exercised*))))))))

(defun check-xinclude-option ()
  "The xinclude option of fn:doc, fn:doc-available and fn:parse-xml through
   the XInclude system's processor (internal record of 2026-11-26, decision of 2026-11-25), over
   test/xinclude's fixtures, the host granting trust-external as the
   conformance harnesses do. spec:fn-40#func-doc “fn:doc”: `Any xi:include
   elements are expanded'; trust-external covers `documents referenced
   using … XInclude elements', so every fetch asks the calling code's
   trust — the option absent under 4.0, a host confining the read cell to a
   directory, untrusted nested code — and is err:FODC0016 refused; stable
   gives one expanded node; a missing include with no xi:fallback is
   err:FODC0002; spec:fn-40#func-parse-xml-fragment
   “fn:parse-xml-fragment” invokes no XInclude processing, err:FODC0013."
  (let* ((dir (namestring (asdf:system-relative-pathname :cl-xml-vocabularies "test/xinclude/")))
         (sub (asdf:system-relative-pathname :cl-xml-vocabularies "test/xinclude/sub/"))
         ;; the fixtures' URIs as the engine writes them (FILE-URI, internal record of 2026-12-16)
         (dir-uri (file-uri dir))
         (host (format nil "~ahost-simple.xml" dir-uri))
         (o "map{'xinclude': true(), 'trust-external': true()}")
         (xi "http://www.w3.org/2001/XInclude")
         (trust (find-symbol "*TRUST-EXTERNAL*" "CL-XML-VOCABULARIES/DOM"))
         (local-files (find-symbol "*TRUST-LOCAL-FILES*" "CL-XML-VOCABULARIES/DOM"))
         (nested (find-symbol "CALL-WITH-NESTED-CODE-TRUST" "CL-XML-VOCABULARIES/DOM")))
    (dolist (cell `((,(format nil "string(count(doc('~a', ~a)//frag))" host o) "1"
                     "the xi:include expanded")
                    (,(format nil "doc('~a', map{'xinclude': true()})" host) "FODC0016"
                     "trust-external absent under 4.0: the include is not fetched")
                    (,(format nil "doc('~a', ~a) is doc('~a', ~a)" host o host o) "TRUE"
                     "stable: one expanded document")
                    (,(format nil "doc('~a', ~a) is doc('~a')" host o host) "FALSE"
                     "the expanded document is not the unexpanded one")
                    (,(format nil "doc-available('~a', map{'xinclude': true(), 'trust-external': false()})" host) "FALSE"
                     "fn:doc-available: fn:doc would raise FODC0016")
                    (,(format nil "doc-available('~a', ~a)" host o) "TRUE"
                     "fn:doc-available: fn:doc would expand it")
                    (,(format nil "doc('~ahost-nofallback.xml', ~a)" dir-uri o) "FODC0002"
                     "a missing include with no xi:fallback")
                    (,(format nil "string(doc('~ahost-fallback.xml', ~a)//oops)" dir-uri o) "fell back"
                     "a missing include falls back")
                    (,(format nil "parse-xml('<h xmlns:xi=\"~a\"><xi:include href=\"~afrag.xml\"/></h>', ~a)" xi dir o) "FODC0016"
                     "a host confining the read cell to sub/: an include outside it" :confined)
                    (,(format nil "string(count(parse-xml('<h xmlns:xi=\"~a\"><xi:include href=\"~aleaf.xml\"/></h>', ~a)/h/*))"
                              xi (cl-xml-vocabularies/fn::path-to-file-uri (namestring sub)) o) "1"
                     "… and one inside it" :confined)
                    (,(format nil "parse-xml('<h xmlns:xi=\"~a\"><xi:include href=\"~afrag.xml\"/></h>', ~a)" xi dir o) "FODC0016"
                     "untrusted nested code reads no file an xi:include names" :untrusted)
                    (,(format nil "parse-xml-fragment('<xi:include xmlns:xi=\"~a\" href=\"~afrag.xml\"/>', map{'xinclude': true()})" xi dir) "FODC0013"
                     "fn:parse-xml-fragment invokes no XInclude processing")))
      (destructuring-bind (expression want label &optional how) cell
        (incf *checks*)
        (let ((got (progv (list trust local-files) (list t (if (eq how :confined) sub t))
                     (if (eq how :untrusted)
                         (funcall nested nil (lambda () (ans expression :4.0)))
                         (ans expression :4.0))))
              (error-p (and (= (length want) 8) (every #'alphanumericp want)
                            (digit-char-p (char want 7)) (upper-case-p (char want 0)))))
          (unless (if error-p (search want got) (equal got want))
            (fail "xinclude option, ~a [~a]: got ~s, wanted ~s" label expression got want)))
        (incf *checks*)
        (let ((got-31 (progv (list trust) (list t) (ans expression :3.1))))
          (unless (equal got-31 "XPST0017")
            (fail "3.1 xinclude option [~a]: got ~s, wanted XPST0017" expression got-31)))))))

(defun retired-name-p (name)
  "Is NAME, \"prefix:local\", a function the tracked draft dropped
   (EVAL::+FN-RETIRED-BY-DRAFT+)? Asked by NAME, as the row is kept: a
   retired function whose definition is gone has no symbol to ask
   (fn:jposition, internal record of 2026-11-11, no longer declared by the fn vocabulary)."
  (let ((colon (position #\: name)))
    (and colon
         (string= (subseq name 0 colon) "fn")
         (member (subseq name (1+ colon))
                 (symbol-value (find-symbol "+FN-RETIRED-BY-DRAFT+" "CL-XML-VOCABULARIES/EVAL"))
                 :test #'string=)
         t)))

(defun retired-symbol-p (sym)
  (funcall (find-symbol "FN-RETIRED-SYMBOL-P" "CL-XML-VOCABULARIES/EVAL") sym))

(defun check-cells ()
  (dolist (cell *cells*)
    (destructuring-bind (names expr want-40 label) cell
      ;; A RETIRED function's cell (the draft of 13 October 2026 dropped
      ;; it; EVAL::+FN-RETIRED-BY-DRAFT+) is kept, as a pin that it is in no
      ;; static context: XPST0017 under 4.0 as under 3.1
      (when (some #'retired-name-p names)
        (setf want-40 "XPST0017"))
      ;; --- the 4.0 answer ---
      (incf *checks*)
      (let ((got (ans expr :4.0)))
        (unless (equal got want-40)
          (fail "4.0 ~a [~a]: got ~s, wanted ~s" label expr got want-40)))
      ;; --- the 3.1 answer: XPST0017 for a gated cell, the SAME
      ;;     answer for a control. Both come from NAMES, so a cell
      ;;     cannot be given a 3.1 expectation by hand that disagrees
      ;;     with what it claims to exercise.
      (incf *checks*)
      (let ((got (ans expr :3.1))
            (want (if names "XPST0017" want-40)))
        (unless (equal got want)
          (fail "3.1 ~a [~a]: got ~s, wanted ~s" label expr got want)))
      (dolist (n names)
        (let ((sym (gate-symbol n)))
          (when sym (pushnew sym *exercised*)))))))

(defparameter *arity-cells*
  '(;; (PREFIX LOCAL ARITY ADMITTED DECIDED)
    ("fn"    "slice"  0 nil t)
    ("fn"    "slice"  1 t   t)
    ("fn"    "slice"  4 t   t)
    ("fn"    "slice"  5 nil t)
    ("fn"    "void"   0 t   t)
    ("fn"    "void"   1 t   t)
    ("fn"    "void"   2 nil t)
    ("fn"    "foot"   0 nil t)
    ("fn"    "foot"   1 t   t)
    ("array" "empty"  1 t   t)
    ("array" "empty"  2 nil t))
  "FN-SIGNATURE-ADMITS-ARITY-P, asked of the 4.0 names directly.

   WHY THIS EXISTS RATHER THAN MORE EXPRESSION CELLS. An expression
   like `slice((1,2,3),1,2,3,4)' answers XPST0017 whether or not the
   signature table knows fn:slice, because the CL lambda list
   `(input &optional start end step)' refuses five arguments by
   itself. Measured: removing the 4.0 rows from the index reds the two
   TYPE cells and leaves every arity cell green. So those cells test
   CL's arity check, not the table's, and claiming otherwise would be
   claiming a guard that is not there.

   DECIDED-P IS THE DISCRIMINATING COLUMN. It is NIL for a name the
   table does not know — the lenient answer that sends the caller back
   to the CL lambda list — and T once the 4.0 rows are indexed. It is
   the only thing that distinguishes `the declaration says so' from
   `the implementation happens to agree', and the two agree today only
   because these eleven lambda lists were written to match.")

(defun check-arity-table ()
  (let ((admits (find-symbol "FN-SIGNATURE-ADMITS-ARITY-P" "CL-XML-VOCABULARIES/EVAL")))
    (dolist (cell *arity-cells*)
      (destructuring-bind (prefix local arity want-admitted want-decided) cell
        (let ((sym (gate-symbol (format nil "~a:~a" prefix local))))
          (incf *checks*)
          (if (not (and sym admits))
              (fail "arity: ~a:~a does not resolve" prefix local)
              (multiple-value-bind (admitted decided) (funcall admits sym arity)
                (unless (and (eq (and admitted t) want-admitted)
                             (eq (and decided t) want-decided))
                  (fail "arity ~a:~a#~d: got (admitted ~a, decided ~a), wanted (~a, ~a)"
                        prefix local arity (and admitted t) (and decided t)
                        want-admitted want-decided)))))))))

(defun check-relabeling-is-version-gated ()
  "The `:4.0' condition on the relabeling arm, asked AT THE CONVERSION
   DOOR rather than through an expression.

   WHY IT CANNOT BE AN EXPRESSION CELL. Under :3.1 every 4.0 function
   is XPST0017, so none of them can show the gate; and measured
   2026-09-21, NO CALLABLE 3.1 FUNCTION declares a derived atomic
   parameter — the 25 derived types in the 3.1 table sit on op: rows,
   constructors and return types. So removing the version check would
   change no answer any expression in this suite can reach, and the
   gate would be an unpinned claim: exactly the hole a falsification
   found in the `line must start with (' guard the same day.

   CONVERT-FN-VALUE is the door itself, so these four cells see the
   arm directly and do not depend on a function existing to carry
   them."
  (let ((convert (find-symbol "CONVERT-FN-VALUE" "CL-XML-VOCABULARIES/EVAL"))
        (seq-ir  (find-symbol "FN-SEQ-TYPE-IR" "CL-XML-VOCABULARIES/EVAL"))
        (unwrap  (find-symbol "UNWRAP" "CL-XML-VOCABULARIES/TYPES")))
    (unless (and convert seq-ir unwrap)
      (incf *checks*)
      (fail "relabeling: the conversion door does not resolve")
      (return-from check-relabeling-is-version-gated nil))
    (flet ((conv (value type version)
             (let ((ck:*language-version* version))
               (handler-case (list :ok (funcall unwrap
                                                (funcall convert value
                                                         (funcall seq-ir type)
                                                         1 "probe")))
                 (error () (list :refused))))))
      ;; (VALUE TYPE 3.1-ANSWER 4.0-ANSWER LABEL)
      (dolist (cell '((3    "xs:nonNegativeInteger" (:refused) (:ok 3)
                       "the literal 3 relabels ONLY under :4.0")
                      (-3   "xs:nonNegativeInteger" (:refused) (:refused)
                       "-3 is outside the value space under BOTH")
                      (3/2  "xs:integer"            (:refused) (:refused)
                       "a decimal is never RELABELED to xs:integer, either version")
                      (3    "xs:integer"            (:ok 3)    (:ok 3)
                       "CONTROL: an instance needs no relabeling and is untouched")
                      ;; spec:xpath-40#id-coercion-rules “Coercion Rules”'s Implicit Casting table (2026-10-12):
                      ;; `J is cast to type R'
                      (2d0  "xs:decimal"            (:refused) (:ok 2)
                       "an xs:double is cast where xs:decimal is required ONLY under :4.0")
                      ("x"  "xs:anyURI"             (:refused) (:ok "x")
                       "an xs:string is cast where xs:anyURI is required ONLY under :4.0")
                      (2d0  "xs:integer"            (:refused) (:refused)
                       "the table's `to' is exact: no entry casts a double to xs:integer")
                      ;; A DERIVED STRING TYPE, and the cell that makes
                      ;; the REC's "J is an instance of P" condition
                      ;; observable. Removing that condition changed no
                      ;; answer among the numeric cells — the facet
                      ;; validators refuse a non-number on min-inclusive
                      ;; anyway — so it looked redundant and is not:
                      ;; XSD PATTERN facets are scoped to the LEXICAL
                      ;; space and SHORT-CIRCUIT TO PASS on a non-string
                      ;; input, so `validate-against-type 3 xs:NCName'
                      ;; answers TRUE (measured 2026-09-21). Without the
                      ;; primitive condition the integer 3 would be
                      ;; relabeled an xs:NCName.
                      ("abc" "xs:NCName"              (:refused) (:ok "abc")
                       "a string relabels to xs:NCName under :4.0")
                      (3     "xs:NCName"              (:refused) (:refused)
                       "an INTEGER does not, though the facets alone would allow it")))
        (destructuring-bind (value type want-31 want-40 label) cell
          (incf *checks*)
          (let ((got (conv value type :3.1)))
            (unless (equal got want-31)
              (fail "relabel 3.1 ~a: got ~s, wanted ~s" label got want-31)))
          (incf *checks*)
          (let ((got (conv value type :4.0)))
            (unless (equal got want-40)
              (fail "relabel 4.0 ~a: got ~s, wanted ~s" label got want-40))))))))

(defparameter *draft-example-functions*
  ;; (ANCHOR NAME PASS UNREADABLE [BLOCKED [XQUERY [BOOKED]]]) — see
  ;; CHECK-DRAFT-EXAMPLES. PASS + UNREADABLE + BLOCKED + BOOKED is every
  ;; example the artefact has for the function. BLOCKED are those that call
  ;; a 4.0 function this tree does not define; XQUERY is how many were
  ;; asked of the XQuery reader because they are not XPath — a row that
  ;; gives no XQUERY count does not ask it; BOOKED is (TEXT COUNT): COUNT
  ;; examples the engine is known to refuse with an error carrying TEXT, or
  ;; to answer with TEXT where the draft prints a form the question as asked
  ;; does not equate (fn:update's document node: "FALSE").
  '(
    ("func-decode-from-uri" "fn:decode-from-uri" 4 0)
    ;; 26 1 -> 27 0 on 2026-10-13 (mac-t T6): the example written as a string
    ;; template holding `&' reads, now that the XPath front end reads templates
    ;; 27 0 -> 10 0 on 2026-11-15 (internal record of 2026-11-15 S2): the draft of 11 November
    ;; 2026 prints ten examples for fn:parse-uri, each passing
    ("func-parse-uri" "fn:parse-uri" 10 0)
    ("func-build-uri" "fn:build-uri" 1 0)
    ;; --- the CSV family: unreadable are examples that enclose an expression in a
    ;; string template or read a variable of their Examples block ---
    ;; 10 4 -> 14 0 on 2026-10-13 (mac-t T6): its four examples that enclose an
    ;; expression in a string template read
    ;; fn:csv-to-arrays is RETIRED: the draft of 13 October 2026 `Absorbed the
    ;; rules of the dropped fn:csv-to-arrays function' into fn:parse-csv (Issue
    ;; 2961), and prints no examples for it (EVAL::+FN-RETIRED-BY-DRAFT+)
    ("func-csv-to-arrays" "fn:csv-to-arrays" 0 0)
    ;; 0 8 -> 7 8 on 2026-10-19 (the 13 October draft's examples), one booked:
    ;; the same draft's `Quote characters in unquoted fields are accepted as
    ;; literal characters' (Issue 2961); 8 8 at internal record of 2026-12-04, which accepts them
    ("func-parse-csv" "fn:parse-csv" 8 8)
    ("func-csv-to-xml" "fn:csv-to-xml" 1 9)
    ("func-collation" "fn:collation" 3 1)
    ("func-collation-available" "fn:collation-available" 2 0)
    ;; fn:hash: three read $doc or $salt; two ask for BLAKE3 (*QT4-BOOKED-CASES*)
    ;; 9 3 0 nil (BLAKE3 2) -> 11 3 on 2026-10-19 (Cloud2 B3): its two BLAKE3
    ;; examples pass, by the repository's own hasher
    ("func-hash" "fn:hash" 11 3)
    ("func-seconds" "fn:seconds" 7 0)
    ("func-build-dateTime" "fn:build-dateTime" 4 0)
    ("func-parts-of-dateTime" "fn:parts-of-dateTime" 3 0)
    ;; 3 0 -> 4 0 on 2026-11-12 (internal record of 2026-11-12): the artefact regenerated from
    ;; the 28 October draft, which adds `unix-dateTime(-1000 * 60 * 60 * 24)'
    ;; and prints its third example as `1000 * 60 * 60 * 24'
    ("func-unix-dateTime" "fn:unix-dateTime" 4 0)
    ;; the element-to-map family writes elements as direct constructors: XQuery
    ("func-element-to-map-plan" "fn:element-to-map-plan" 4 0 0 4)
    ;; 9 0 0 9 and 7 0 0 7, each booked ("escape-names" 1), -> 10 0 0 9 and
    ;; 8 0 0 7 on 2026-11-15 (internal record of 2026-11-15): the 13 October draft's escape-names
    ;; option is built, and its two examples pass
    ("func-element-to-map" "fn:element-to-map" 10 0 0 9)
    ("func-map-to-element" "fn:map-to-element" 8 0 0 7)
    ;; two prose results; the two New York examples pass over the engine's
    ;; time-zone database (Cloud1 TZ, 2026-10-19)
    ("func-civil-timezone" "fn:civil-timezone" 2 2)
    ;; internal record of 2026-11-12 (decision of 2026-11-12): fn:update's 21 examples. Ten are asked of
    ;; the XQuery reader: they write direct element constructors. Booked:
    ;; `update(document { <page><page/></page> }, …)', whose answer is a
    ;; document node — the draft prints its serialization,
    ;; `<section><section/></section>', which deep-equal reads as an
    ;; element, so the question as asked is FALSE.
    ;; 20 0 0 11 -> 20 0 0 10 on 2026-11-13 (internal record of 2026-11-13, decision of 2026-11-12): `fn { * }'
    ;; reads in the XPath reader, which lexed a `*' after `{' as the operator.
    ;; 20 0 0 10 -> 23 0 0 13 on 2026-11-15 (internal record of 2026-11-15 S2): the draft of 11
    ;; November 2026's 24 examples, every one with $actions passing; the
    ;; document node's serialization still booked
    ("func-update" "fn:update" 23 0 0 13 ("FALSE" 1))
    ;; internal record of 2026-11-12 (decision of 2026-11-12): fn:generate's five titled examples, all
    ;; unreadable — four prose results (two of them read $seed, or $fsa and
    ;; $input, which nothing declares), not evaluated since internal record of 2026-11-13
    ;; (decision of 2026-11-12: the even numbers and the Markov walk ran to XPDY0130 at
    ;; +GENERATE-ITEM-LIMIT+ / -BYTE-LIMIT+, 8 s a run), and the Fibonacci
    ;; result `1, 1, 2, …, 55...', which is not XPath
    ("func-generate" "fn:generate" 0 5)
    ;; --- afl-f4's functions (F1-F6), their examples by the same rows (2026-10-12).
    ;; Booked: fn:sort-with's two that call fn:compare on numbers (its 4.0
    ;; signature is not here yet) and fn:partial-apply's one (a map(xs:positiveInteger,
    ;; item()*) argument the call door does not relabel) ---
    ("func-graphemes" "fn:graphemes" 7 0)
    ("func-char" "fn:char" 7 0)
    ("func-characters" "fn:characters" 6 0)
    ("func-index-where" "fn:index-where" 5 0)
    ("func-take-while" "fn:take-while" 9 0)
    ;; RETIRED by the draft of 13 October 2026 (EVAL::+FN-RETIRED-BY-DRAFT+)
    ("func-subsequence-where" "fn:subsequence-where" 0 0)
    ("func-do-until" "fn:do-until" 2 0)
    ("func-while-do" "fn:while-do" 5 0)
    ;; 6 -> 7 on 2026-10-19: the 13 October draft's examples
    ("func-partition" "fn:partition" 7 0)
    ;; 1 2 -> 2 1 on 2026-11-18 (internal record of 2026-11-18, decision of 2026-11-17): the first
    ;; example's `tail($balances)?*' followed by `)' now reads — src/parser
    ;; no longer takes the token after `?*' for an operator — and answers
    ;; the draft's 150, 90, 50, 350, 325
    ("func-scan" "fn:scan" 2 1)
    ;; 0 10 -> 9 1 and 0 9 -> 9 0 on 2026-10-29 (internal record of 2026-10-29 S3): `every(' and
    ;; `some(' are calls, no longer the quantifier (PARSER::QUANTIFIER-CALL-P);
    ;; fn:every's one left writes a direct element constructor, not XPath
    ("func-every" "fn:every" 9 1)
    ("func-some" "fn:some" 9 0)
    ("func-all-equal" "fn:all-equal" 6 2)
    ("func-all-different" "fn:all-different" 5 2)
    ("func-duplicate-values" "fn:duplicate-values" 2 1)
    ("func-starts-with-subsequence" "fn:starts-with-subsequence" 11 0)
    ("func-ends-with-subsequence" "fn:ends-with-subsequence" 11 0)
    ("func-contains-subsequence" "fn:contains-subsequence" 12 0)
    ;; 15 1 -> 16 0 on 2026-10-20 (day2 item 01): `#Q{uri}prefix:name' reads
    ;; (spec:xpath-40#id-namespaces-and-qnames “Namespaces and QNames”, PARSER:URI-QUALIFIED-NAME-PREFIX)
    ("func-atomic-equal" "fn:atomic-equal" 16 0)
    ;; J2a (2026-10-15): `$x/jnode(*, xs:integer)' is no call since `jnode'
    ;; is a type keyword under 4.0; as a step's kind test it is J3's
    ;; (XPST0003, unreadable — it was XPST0017, blocked)
    ;; QI1 (2026-10-18): 1 1 0 -> 2 0 0, a JNodeType reads as a step's node
    ;; test (spec:xpath-40#node-tests “Node Tests”)
    ("func-distinct-ordered-nodes" "fn:distinct-ordered-nodes" 2 0 0)
    ("func-siblings" "fn:siblings" 0 3)
    ("func-sort-by" "fn:sort-by" 3 3)
    ("func-sort-with" "fn:sort-with" 4 1)
    ("func-op" "fn:op" 2 0)
    ;; afl-fl C5 (2026-10-12): the call door now converts a map to a typed
    ;; map test (spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”), relabeling the key 2 — the booking is
    ;; retired, the example passes
    ("func-partial-apply" "fn:partial-apply" 1 0)
    ;; afl-fa FA1 (2026-10-17): two of the three declare a function or annotate
    ;; an inline one — XQuery; one is asked of the reader and passes, the other
    ;; this check counts unreadable. Both evaluate to the draft's answer through
    ;; XQuery: QT4 fo-test-fn-function-annotations-002 / -003 pass
    ("func-function-annotations" "fn:function-annotations" 2 1 0 1)
    ;; type-of(jtree([])) was blocked on fn:jtree; it passes (J1, 2026-10-14)
    ("func-type-of" "fn:type-of" 7 6)
    ("func-parse-integer" "fn:parse-integer" 11 0)
    ("func-divide-decimals" "fn:divide-decimals" 8 0)
    ("func-pad-string" "fn:pad-string" 10 0)
    ("func-expanded-QName" "fn:expanded-QName" 2 0)
    ;; --- new in the draft of 13 October 2026 (day item 01, 2026-10-20) ---
    ("func-drop-while" "fn:drop-while" 6 0)
    ("func-index-of-substring" "fn:index-of-substring" 6 0)
    ("func-trim-space" "fn:trim-space" 6 0)
    ("func-substring-before-last" "fn:substring-before-last" 7 0)
    ("func-substring-after-last" "fn:substring-after-last" 6 0)
    ("func-duration-to-seconds" "fn:duration-to-seconds" 4 0)
    ("func-days-in-month" "fn:days-in-month" 5 0)
    ;; QI1 (2026-10-18): 7 6 -> 7 5 and one booked. The example that writes
    ;; `(ancestor-or-self::jnode(*, map(*)))?name' reads now, and its lookup
    ;; on a JNode is refused: spec:xpath-40#id-postfix-lookup “Postfix Lookup Expressions”,
    ;; `If $V is a JNode then the result (by recursive application of these
    ;; rules) is the value of for $v in jvalue($V) return $v?KS', not built
    ;; then. R1 (2026-10-19): 7 5 + 1 booked -> 8 5. X50e3 (wsl-x50) built it
    ;; — XEVAL::LOOKUP-ONE coerces a JNode through CONVERT-FN-VALUE — and the
    ;; merge is the first tree with both QI1's reading and X50e3's lookup, so
    ;; the example answers the draft's map; with LOOKUP-ONE's JNode arm
    ;; refused again the row returns to the booking (measured, one image).
    ;; Not asked of the XQuery reader: with a 0 in that column the $titles
    ;; example, written with direct constructors, answers there too (9 4 0 1)
    ("func-map-build" "map:build" 8 5)
    ("func-map-filter" "map:filter" 3 0)
    ("func-array-build" "array:build" 6 0)
    ("func-array-index-of" "array:index-of" 4 0)
    ;; --- the V queue (2026-10-12) ---
    ("func-highest" "fn:highest" 4 3)
    ("func-lowest" "fn:lowest" 4 3)
    ("func-parse-QName" "fn:parse-QName" 4 1 0 0)
    ("func-in-scope-namespaces" "fn:in-scope-namespaces" 0 1 0 0)
    ;; 0 -> 1 passing on 2026-10-19: the 13 October draft's examples
    ("func-transitive-closure" "fn:transitive-closure" 1 2 0 0)
    ;; fn:unparsed-binary and fn:csv-doc print no examples
    ("func-message" "fn:message" 0 1)
    ;; fn:matching-segments' lookahead, \\b and named-group examples pass on
    ;; heddle regex40 (afl-ry RY2/RY4, 2026-10-13); the last example selects
    ;; a group by a PATH over the record — `/groups/*[?nr = 2]/value', XPath
    ;; 4.0 steps over maps — which this engine's path steps do not take
    ;; (XPTY0019): not a regex question. J3 (2026-10-15): the record is
    ;; wrapped in a root JNode (spec:fn-40#func-jtree “fn:jtree”) and its name steps select
    ;; (J3c); the predicate's unary lookup `?nr' then has a JNode for its
    ;; context item, and the lookup door does not yet take one —
    ;; spec:xpath-40#id-postfix-lookup “Postfix Lookup Expressions”: `If $V is a JNode then the result (by recursive
    ;; application of these rules) is the value of for $v in jvalue($V)
    ;; return $v?KS' (a lookup door, not a path step: recorded in
    ;; docs/backlog/jnodes.xhtml, section 10). The lookup door takes a
    ;; JNode since X50e3 (2026-10-18, XEVAL::LOOKUP-ONE), and all 12 pass.
    ("func-matching-segments" "fn:matching-segments" 12 0)
    ("func-regex" "fn:regex" 3 1)
    ;; --- the S queue (2026-10-14) ---
    ("func-schema-type" "fn:schema-type" 6 0)
    ("func-atomic-type-annotation" "fn:atomic-type-annotation" 3 0)
    ("func-node-type-annotation" "fn:node-type-annotation" 3 1)
    ("func-xsd-validator" "fn:xsd-validator" 2 0 0 2)
    ;; the other two examples' results are prose (`true for a schema-aware
    ;; processor, otherwise false.')
    ("func-system-properties" "fn:system-properties" 1 2)
    ;; fn:parse-html's examples are prose (`returns an XDM document node
    ;; equivalent to …'): the artefact holds none, and there is no row
    ;; --- the J1 queue (2026-10-14) ---
    ;; Every example but none navigates: a path step over a JNode or a
    ;; map is J3's (XPTY0019 until then), `jnode(*, T)' is J2's type and
    ;; reads as a function call (XPST0017, blocked), `child::{E}' is J3's
    ;; syntax (unreadable), and array:of-members is J6's (blocked).
    ;; J3 (2026-10-15): a map left of `/' is wrapped (spec:fn-40#func-jtree “fn:jtree”, J3a),
    ;; a step selects by jkey and `child::{E}' reads (spec:xpath-40#id-selectors-for-JNodes “Selectors for JNodes”,
    ;; J3c): every example a path step answers passes; what remains is the
    ;; jnode() type (J2, blocked or unreadable) and array:of-members (J6).
    ;; Onto main with J6 (2026-10-15): 5 0 1 -> 6 0 0, the example that
    ;; calls array:of-members passes
    ("func-jtree" "fn:jtree" 6 0 0)
    ;; QI1 (2026-10-18): 2 1 0 -> 3 0 0 and 1 2 0 -> 3 0 0, the examples
    ;; that write jnode(K, T) as a step's node test read and pass
    ("func-jkey" "fn:jkey" 3 0 0)
    ("func-jvalue" "fn:jvalue" 3 0 0)
    ;; RETIRED by the draft of 13 October 2026 (EVAL::+FN-RETIRED-BY-DRAFT+)
    ("func-jposition" "fn:jposition" 0 0 0)
    ;; --- the J5 queue (2026-10-15): the node functions on JNodes. Unreadable
    ;; are the examples that read $e / $emp / $data from their Examples
    ;; block; booked XPTY0019 are those that reach a JNode by a path step
    ;; (J3's: implicit wrapping and the axes over JNodes). A row is for a
    ;; 4.0-only name: an F&O 3.1 function's example that passes is not
    ;; refused under 3.1, so fn:has-children's two JNode examples are
    ;; *CELLS* instead, and fn:deep-equal's are its 4.0 options, not J5's.
    ;; fn:path had a row (0 17 0, its four JNode examples booked XPTY0019:
    ;; they step into an array); onto main with J3 (2026-10-15) those four
    ;; pass, which a row cannot hold for a 3.1 name, so they are *CELLS*
    ;; and the row — whose other 17 examples read $e — is gone
    ("func-siblings" "fn:siblings" 0 3)
    ("func-transitive-closure" "fn:transitive-closure" 1 2)
    ;; --- the J6 queue (2026-10-15): array:members is `jtree($array)/child::*'
    ;; (spec:fn-40#func-array-members “array:members”); array:of-members' second example reaches its
    ;; JNode by a step over a map (`{…}/y', J3's); onto main with J3
    ;; (2026-10-15) it passes: 3 0 0 (XPTY0019 1) -> 4 0 ---
    ("func-array-members" "array:members" 4 0)
    ("func-array-of-members" "array:of-members" 4 0)
    )
  "The functions whose draft examples are cells, with what each row asserts.")

(defparameter *qt4-booked-cases*
  ;; (SET CASES REASON) — QT4 cases this engine is KNOWN not to pass, and
  ;; why. A record, not a gate: no QT4 set runs in the gate. Each reason
  ;; has a cell in *CELLS* or *ERROR-CELLS* that says the same thing of
  ;; the engine, so the record cannot outlive its cause unnoticed.
  '(("fn/hash.xml"
     ("hash-str-041" "hash-str-042" "hash-str-043" "hash-str-044"
      "hash-hexBin-141" "hash-hexBin-142" "hash-hexBin-143"
      "hash-b64Bin-241" "hash-b64Bin-242" "hash-b64Bin-243" "hash-str-045")
     "spec:fn-40#func-hash “fn:hash” requires BLAKE3; this engine does not have it and raises FOHA0001 (2026-10-12)")
    ;; fn/civil-timezone.xml's eight bookings (no time-zone data, 2026-10-12)
    ;; are retired: each passes over the engine's time-zone database
    ;; (Cloud1 TZ, 2026-10-19)
    ;; fn/matching-segments.xml's ten regex bookings (named groups -020 to
    ;; -025, lookaheads -032 to -035) are retired: each passes on heddle
    ;; regex40 with afl-ry RY1/RY2 (2026-10-13)
    ;; --- V3 (2026-10-12): cases in sets this queue owns where the draft and
    ;; the corpus (c459fa05, 19 August 2026) disagree and the draft is followed ---
    ("fn/element-to-map.xml"
     ("element-to-map-334" "element-to-map-335")
     "the corpus expects `()' for a nilled record; spec:fn-40#id-record-layout “Layout: Record”: `Alongside any attributes, the value includes the additional entry \"#content\": #fn:null'")
    ;; fn/collation.xml's fn-collation-UCA-002, -011 and -018 are retired:
    ;; the tracked draft writes an option it does not define into the URI
    ;; (internal record of 2026-11-23), and each passes
    ("fn/seconds.xml"
     ("seconds-900" "seconds-901")
     "the corpus expects XPTY0004 for NaN and INF; spec:xpath-40#id-coercion-rules “Coercion Rules”: an xs:double `is cast to type R', xs:decimal, and the cast's own error is FOCA0002")
    ("fn/build-dateTime.xml"
     (:calling "fn:dateTime-record")
     "65 cases call the record's constructor function; F&O 4.0 appendix C: `These built-in named record types do not have an associated constructor function' (issue 2740, 5 July 2026)")
    ;; --- the R queue (2026-10-14): every other QT4 case that calls a
    ;; built-in record's constructor and fails for it, by name (
    ;; spec:fn-40#id-constructors-for-record-tests “Constructor functions for named record types”: `Constructor functions are optional: a named record type does
    ;; not necessarily have an associated constructor function') ---
    ("fn/dateTime-record.xml"
     ("fn-dateTime-record-empty-record" "fn-dateTime-record-dateTime-with-timezone"
      "fn-dateTime-record-dateTime-with-timezone-using-keywords" "fn-dateTime-record-dateTime-without-timezone"
      "fn-dateTime-record-dateTime-sans-timezone-using-keywords" "fn-dateTime-record-date"
      "fn-dateTime-record-date-omitting-absent-fields" "fn-dateTime-record-date-using-keywords"
      "fn-dateTime-record-time" "fn-dateTime-record-time-using-keywords" "fn-dateTime-record-gYear"
      "fn-dateTime-record-gYearMonth" "fn-dateTime-record-gMonth" "fn-dateTime-record-gMonthDay"
      "fn-dateTime-record-gDay" "fn-dateTime-record-timezone-dayTimeDuration"
      "fn-dateTime-record-timezone-coercion-from-duration-valid"
      "fn-dateTime-record-timezone-coercion-from-duration-invalid" "fn-dateTime-record-empty-sequence"
      "fn-dateTime-record-zero-args" "fn-dateTime-record-string")
     "each calls fn:dateTime-record(…); F&O 4.0 appendix C: `These built-in named record types do not have an associated constructor function' (issue 2740, 5 July 2026)")
    ("fn/sort-by.xml" ("fn-sort-by-108" "fn-sort-by-109" "fn-sort-by-110")
     "each calls fn:sort-key-record(…); F&O 4.0 appendix C: `These built-in named record types do not have an associated constructor function'")
    ("array/sort-by.xml" ("array-sort-by-109" "array-sort-by-110")
     "each calls fn:array-sort-key-record(…); F&O 4.0 appendix C: `These built-in named record types do not have an associated constructor function'")
    ("prod/NamedRecordTypeDecl.xml" ("recordTypeDecl-002")
     "the corpus declares a record's fields as string literals; spec:xquery-40@2026-10-28#id-named-record-types “Labeled Record Types”: `the names must not be written as string literals [err:XPST0003]' (pinned by test-xquery-reader-named-record-types, R2)")
    ("fn/divide-decimals.xml" ("divide-decimals-020")
     "calls fn:division-record(…); F&O 4.0 appendix C: `These built-in named record types do not have an associated constructor function' (divide-decimals-021, which asks XPST0017 of it, passes)")
    ;; --- re-measured on the replay onto cce830aa (2026-10-12) ---
    ("fn/highest.xml" ("highest-120")
     "xs:gYear keys: the sort owner asks whether keys are comparable by `lt' (3.1's rule) where F&O 4.0 sorts by fn:compare, which orders them")
    ("fn/lowest.xml" ("lowest-120")
     "as highest-120")
    ("fn/parse-uri.xml"
     ("fn-parse-uri-008" "fn-parse-uri-036" "fn-parse-uri-042" "fn-parse-uri-043a"
      "fn-parse-uri-043b" "fn-parse-uri-043c" "fn-parse-uri-043d")
     "the expected value is written with string templates holding `&amp;': the template is read with the reference unexpanded, so the comparison fails though fn:parse-uri's answer is the expected one (the reader's / the harness's)")
    ("fn/build-uri.xml"
     ("fn-build-uri-from-parse-008" "fn-build-uri-003" "fn-build-uri-004" "fn-build-uri-006"
      "fn-build-uri-009" "fn-build-uri-010a" "fn-build-uri-010b" "fn-build-uri-010c" "fn-build-uri-010d")
     "as fn/parse-uri.xml: assertions written as string templates, unparseable on the XPath route or read with `&amp;' unexpanded")
    ;; --- the S queue (2026-10-14): fn/xsd-validator.xml, 58 of 73. The
    ;; first five rows are the draft (15 September 2026) followed against
    ;; the corpus (c459fa05); the last two are this engine's ---
    ("fn/xsd-validator.xml"
     ("xsd-validator-016" "xsd-validator-025" "xsd-validator-075" "xsd-validator-077"
      "xsd-validator-079" "xsd-validator-081" "xsd-validator-083" "xsd-validator-084")
     "the corpus reads error-details with no return-error-details option; spec:fn-40#func-xsd-validator “fn:xsd-validator”: `This field is empty unless (a) the option return-error-details was set to true', `Default: false'")
    ("fn/xsd-validator.xml"
     ("xsd-validator-082")
     "the corpus expects a strictly validated undeclared root with an xsi:type to be invalid; spec:fn-40#xsd-validation “XSD validation”: the root must `have a name that matches a top-level element declaration in the effective schema, or have an xsi:type attribute whose value matches the name of a top-level type definition' (and it reads error-details by default, as -081)")
    ("fn/xsd-validator.xml"
     ("xsd-validator-029" "xsd-validator-089")
     "the corpus expects XQDY0061 for a document with two element children — and XPTY0004 for the same shape in -026, which passes; spec:fn-40#func-xsd-validator “fn:xsd-validator”: `The required type of $target is (document-node(*) | element() | attribute())?', spec:xpath-40#node-types “Node Types”: `exactly one element node'")
    ("fn/xsd-validator.xml"
     ("xsd-validator-092")
     "the corpus expects XPTY0004 for an attribute operand (`not allowed'), and validates one in -065 (`now allowed'), which passes; spec:fn-40#func-xsd-validator “fn:xsd-validator”: `validate a document node, element node, or attribute node'")
    ("fn/xsd-validator.xml"
     ("xsd-validator-094")
     "calls fn:validation-result-record; F&O 4.0 appendix C: `These built-in named record types do not have an associated constructor function'")
    ;; xsd-validator-053 un-booked 2026-10-14 (H2): xs:keyref is enforced
    ("fn/xsd-validator.xml"
     ("xsd-validator-074")
     "xs:QName('boot:hatsize') with an undeclared prefix: the corpus expects the static XPST0081 of a constructor call on a literal; the call is made dynamically here and raises FONS0004 — the front end's, before fn:xsd-validator is reached")
    ("fn/unparsed-text.xml"
     ("fn-unparsed-text-045")
     "a 3.1 case: an ISO-8859-1 file read with no encoding, accepting its text or FOUT1190; spec:fn-40#id-element-layouts “Element Layouts” makes it err:FOUT1200 `if the encoding candidate is absent and the string representation of the retrieved resource contains octets that cannot be decoded' — as the 4.0 case fn-unparsed-text-bom-041 expects, which passes")
    ;; afl-z5 Z1's FunctionCall-424, -427, -428 and function-decl-40-009,
    ;; -016, -017, -018 (a default's `.') and afl-lz L2's K-FunctionCall
    ;; Expr-22 and K2-FunctionCallExpr-3 (current() in XQuery) were booked
    ;; here by the draft of 15 September; the draft of 13 October says what
    ;; the corpus says (spec:xquery-40#id-function-parameters “Function Parameters”: `Within a default value, .
    ;; refers to the context value of the caller'; F&O 4.0 F.1.1: fn:current
    ;; is XSLT's), all nine pass and are retired (day6 item 03)
    ;; --- day item 06 (2026-10-20): the small prod/ sets. FunctionCall-058,
    ;; VarDecl066 (function coercion of a matching function), the PR 1432
    ;; self-references, the lone slash before `<' and the JNode call target
    ;; pass (test-d06a..d); what stays ---
    ("prod/VarDecl.xml"
     ("K-InternalVariablesWith-17b" "K-InternalVariablesWith-17c"
      "K-InternalVariablesWith-17d" "K-InternalVariablesWith-17e")
     "a variable whose initializer reaches itself through a function: the corpus accepts true() or XQST0054, a code the 4.0 draft no longer defines; spec:xquery-40#id-variable-declarations “Variable Declaration”: `If it is discovered, during static analysis or during dynamic evaluation, that such a cycle exists, error [err:XQDY0054] must be raised' — raised here, as every prolog variable is evaluated (XQ::FORCE-MODULE-VARIABLES)")
    ;; FunctionCall-030a, -030b (a schema union's members in order,
    ;; EVAL::%COERCE-ATOM-TO-SCHEMA-UNION) and FunctionCall-422 (a partial
    ;; application's supplied arguments checked when it is made,
    ;; EVAL::%CHECK-PARTIAL-SUPPLIED-ARGUMENTS) pass since day6 item 03 —
    ;; retired
    ;; --- the H queue (2026-10-14): misc/HtmlTestSuite.xml through fn:parse-html,
    ;; 1361 of 1379. Every miss is the parser behind the seam
    ;; (cl-html5-parser, html5lib 2019), none the front door's mapping ---
    ("misc/HtmlTestSuite.xml"
     ("html-test-1032" "html-test-1033" "html-test-1048" "html-test-1049" "html-test-1051"
      "html-test-1052" "html-test-1055" "html-test-1056" "html-test-1057" "html-test-1059"
      "html-test-1258")
     "noscript content: the parser runs with the scripting flag enabled and parses it as text; the suite's trees are scripting-disabled (cl-html5-parser: `Need to decide whether to implement the scripting-disabled case')")
    ("misc/HtmlTestSuite.xml"
     ("html-test-0581" "html-test-0590" "html-test-0841" "html-test-1101")
     "HTML standard rules newer than the parser: rb/rt implied end tags in ruby (0581, 0590), main closing an open p (0841), the template insertion mode (1101)")
    ("misc/HtmlTestSuite.xml"
     ("html-test-0077" "html-test-1147")
     "older tokenizer rules: a duplicate attribute keeps the first (0077, style twice on one mspace); `<' inside an attribute name stays in the name (1147, attribute<script)")
    ("misc/HtmlTestSuite.xml"
     ("html-test-0443")
     "a comment of hyphens: the expected tree holds it spaced (`- - -'), which no HTML DOM comment is; spec:fn-40#html-xdm-mapping “XDM Mapping from HTML DOM Nodes” maps the DOM Comment to a comment node as it is")
    ;; --- the H2 queue (2026-10-14): QT4 ser/method-html 64 of 68 and
    ;; ser/method-xhtml 53 of 56 after the chips; what is left ---
    ;; -56 (`TABLE') un-booked 2026-10-15, D1 decided: no-namespace names
    ;; match without regard to case (%SUPPRESS-INDENTATION-MATCH-P). -57
    ;; (`math:MROW') un-booked 2026-10-16, David: "if its in the tests
    ;; someone will expect that behaviour but we should warn. have a strict
    ;; flag that rejects it perhaps" — matched, with a warning, refused
    ;; under *STRICT-READINGS* (readings.lisp)
    ;; Serialization-html-62 / -63 and Serialization-xhtml-69 / -70 (indent-
    ;; unit and line-ending) un-booked 2026-10-16, X40a: implemented through
    ;; every door (DOM::%SERIALIZATION-INDENT-UNIT, -LINE-ENDING, %LINE-ENDED)
    ;; ser/method-xhtml.xml's Serialization-xhtml-72 un-booked by internal record of 2026-12-04:
    ;; the DOCTYPE goes `immediately before the first element'
    ;; (spec:ser-40#XHTML_DOCTYPE), so its newline is written only when
    ;; indenting (DOM::%PLACE-DOCTYPE)
    ;; --- the J1 queue (2026-10-14): JNodes. David's decision on section
    ;; 8 of docs/backlog/jnodes.xhtml — the corpus's `gnode()' is booked
    ;; against the draft's `node()', by name, and fn:jtree follows the
    ;; draft's newer signature ---
    ("fn/jtree.xml"
     ("fn-jtree-003" "fn-jtree-004" "fn-jtree-005")
     "the corpus (c459fa05, 19 August 2026) expects XPTY0004 for jtree(()) and jtree(22) and a map/array-only $input; spec:fn-40#func-jtree “fn:jtree” was `Generalized to accept any value as input' (PR 2840, 25 August 2026): fn:jtree($input as item()*), `a root JNode whose jvalue property is $input'")
    ("misc/BuiltInKeywords.xml"
     ("Keywords-fn-path-1" "Keywords-fn-root-1" "Keywords-fn-has-children-1"
      "Keywords-fn-distinct-ordered-nodes-1" "Keywords-fn-innermost-1" "Keywords-fn-outermost-1"
      "Keywords-fn-siblings-1" "Keywords-fn-generate-id-1" "Keywords-fn-transitive-closure-1")
     "the corpus spells the GNode type `gnode()', a name the draft's grammar does not have; spec:xpath-40#id-generalized-node-types “Generalized Node Types”: `The type node() is equivalent to the choice type jnode() | xnode()'")
    ("misc/Subtyping.xml"
     ("subtyping-027" "subtyping-028" "subtyping-150" "subtyping-154")
     "`gnode()', as above; spec:xpath-40#id-generalized-node-types “Generalized Node Types”: `The type node() is equivalent to the choice type jnode() | xnode()'")
    ("prod/AxisStep.J.xml"
     ("JAxes-332" "JAxes-333" "JAxes-334")
     "`gnode()' as a kind test, as above; spec:xpath-40#id-generalized-node-types “Generalized Node Types”: `The type node() is equivalent to the choice type jnode() | xnode()'")
    ;; --- the J3 queue (2026-10-15): cases that passed only while a JNode's
    ;; name step selected nothing, and now reach an operation a later item
    ;; builds; and one corpus contradiction ---
    ("prod/PathExpr.J.xml"
     ("PathExpr-J-026")
     "the corpus expects XPTY0004 where PathExpr-J-020, the same query, expects the subscript atomized (which passes); spec:xpath-40#id-selectors-for-JNodes “Selectors for JNodes”: `the contained expression E is evaluated with an absent focus and coerced to the required type xs:anyAtomicType*'")
    ;; J4 (2026-10-15) retired jnode-is-003, PathExpr-J-412 and -413: `is',
    ;; `<<' and `>>' compare GNodes (spec:xpath-40#id-node-comparisons “GNode Comparisons”), and all three pass
    ;; onto main with J5 (2026-10-15): generate-id-033, fn-has-children-045,
    ;; -047 and deep-equal-jnode-07 (booked here "until J5") pass — retired.
    ;; fn-innermost-101 / -102 and fn-outermost-101 / -102 ("waits on J2")
    ;; were stopped, once J2 was in, by the 3.1 row (under 4.0 a 3.1 row's
    ;; node()* reads as xnode()* until the name is ADOPTED, so J2d's
    ;; coercion handed the body the JNode's jvalue); F&O 4.0's rows adopted
    ;; in EVAL::+FN-40-SIGNATURES-ADOPTED+ (2026-10-15), all four pass —
    ;; retired
    ;; --- the J5 queue (2026-10-15): the node functions on JNodes are built.
    ;; Booked first as waiting on J3 (a step reaches the JNode) or J4 (`is');
    ;; re-measured onto main with J3 / J4 (2026-10-15): 37 of the 43 named
    ;; here pass and are retired (the J5 report said 44: its J3 row counted
    ;; 40 for 39 names) — fn-root-26 … -29, fn-has-children-042 … -047,
    ;; generate-id-027 … -034, path104 … path110, path113 … path119,
    ;; fn-siblings-101 … -104, deep-equal-jnode-07, type-of-221. Each kept
    ;; case says what it waits on NOW ---
    ("fn/path.xml"
     ("path103" "path111" "path112")
     "`jnode(*, T)' as a step's node test (`//jnode(*, xs:date)'), built by neither J3 nor J4: XPST0003. spec:xpath-40#id-jnode-types “JNode Types”: `jnode(*, array(xs:integer)) matches any JNode whose jvalue property is an array of integers'; spec:xpath-40#id-type-tests “Type Tests”")
    ("fn/transitive-closure.xml" ("trans-closure-025")
     "`$data//jnode(*, map(*))[…]' — `jnode(*, T)' as a step's node test, as fn/path.xml above (spec:xpath-40#id-type-tests “Type Tests”)")
    ;; the draft's own second example of each (spec:fn-40#func-innermost “fn:innermost”, spec:fn-40#func-outermost “fn:outermost”);
    ;; their other JNode cases pass since the rows were adopted
    ("fn/innermost.xml" ("fn-innermost-100")
     "`//jnode(*, array(*))' — `jnode(*, T)' as a step's node test, as fn/path.xml above (spec:xpath-40#id-type-tests “Type Tests”)")
    ("fn/outermost.xml" ("fn-outermost-100")
     "`//self::jnode(*, array(*))' — `jnode(*, T)' as a step's node test, as fn/path.xml above (spec:xpath-40#id-type-tests “Type Tests”)")
    ("fn/siblings.xml" ("fn-siblings-106")
     "no longer a JNode question: J3's `$map/q/*' is () (q's value is an integer), and `() -> siblings()' is the pipeline's empty context value — spec:xpath-40#id-pipeline-operator “Pipeline operator”: `S then serves in turn to provide an inner fixed focus (with the context value set to S)'; this engine reads () as absent (XPDY0002), as in fn-siblings-013")
    ("fn/deep-equal.xml" ("deep-equal-jnode-06")
     "the corpus (c459fa05, 19 August 2026) assumes fn:jtree of a JNode wraps its jvalue; spec:fn-40#func-jtree “fn:jtree” (`Generalized to accept any value as input', PR 2840, 25 August 2026): `it returns a root JNode whose jvalue property is $input' — a root over the JNode, whose jvalue is then no array, and spec:fn-40#func-deep-equal “fn:deep-equal” compares the jvalues")
    ;; --- the J6 queue (2026-10-15): array:members / array:of-members by the
    ;; draft, which changed them from records to JNodes after these cases ---
    ("array/members.xml"
     ("array-members-002" "array-members-004" "array-members-005" "array-members-006")
     "the corpus expects record(value as item()*)* (`?value'); spec:fn-40#func-array-members “array:members”: `The function now returns JNodes' (PR 2814, 23 July 2026), `equivalent to the expression jtree($array)/child::*'")
    ("array/of-members.xml"
     ("array-of-members-002" "array-of-members-003" "array-of-members-004" "array-of-members-005")
     "the corpus passes record(value) maps; spec:fn-40#func-array-of-members “array:of-members”: `$input as jnode()*' — `The input to the function is now a sequence of JNodes' (PR 2814)")
    ("app/fo-spec-examples.xml"
     ("fo-test-array-members-002" "fo-test-array-members-003"
      "fo-test-array-of-members-002" "fo-test-array-of-members-003" "fo-test-array-of-members-004")
     "the examples of an F&O draft before PR 2814 (`?value', `{ 'value': … }'); the current draft's examples are this file's func-array-members / func-array-of-members rows"))
  "QT4 cases booked by name, with the reason.")

(defun check-artefact-current ()
  "THE ARTEFACT IS THE DRAFT'S (decision of 2026-11-11, internal record of 2026-11-12). The examples
   CHECK-DRAFT-EXAMPLES asks are read from test/fn40-examples.xml, never
   from the draft, so a draft moved without regenerating the artefact left
   this suite green on examples the tracked draft no longer prints
   (internal record of 2026-11-11: the 28 October adoption, fn:unix-dateTime's fourth example
   among them). Red when the tracked artefact is not, character for
   character, what tools/fn40-examples.xsl gives from the tracked F&O 4.0
   (FN40-EXAMPLES:FRESH-P, through spec-queries); tools/fn40-examples.sh
   regenerates it."
  (unless (find-package "FN40-EXAMPLES")
    (load (merge-pathnames "tools/fn40-examples.lisp"
                           (asdf:system-source-directory :cl-xml-vocabularies))))
  (incf *checks*)
  (unless (funcall (find-symbol "FRESH-P" "FN40-EXAMPLES"))
    (fail "test/fn40-examples.xml is not what tools/fn40-examples.xsl gives from the tracked F&O 4.0 draft: run tools/fn40-examples.sh and re-record the rows it moves")))

(defun check-draft-examples ()
  "THE DRAFT'S OWN EXAMPLES AS CELLS (2026-10-12). For each function in
   *DRAFT-EXAMPLE-FUNCTIONS*, every example F&O 4.0 prints for it — read
   from test/fn40-examples.xml, which tools/fn40-examples.xsl extracts
   from the tracked draft, never typed — is asked AS PRINTED, as
   `deep-equal((EXPRESSION), (RESULT))' under :4.0, and the same question
   under :3.1 must be refused: XPST0017 for the function, or a syntax
   refusal when the example is written in 4.0 syntax.

   The table records, per function, how many examples pass, and how many
   are not answered and why — the check asserts each number, so an example
   that starts or stops being answered moves a row. An example the reader
   cannot read is UNREADABLE, never passed. (Until the readers took 4.0
   map constructors, 2026-10-12, a refused example was respelled by rule
   and asked again; that respelling is gone.)

   AN EXAMPLE THAT IS NOT XPATH — the element-to-map family's write their
   elements as direct constructors — is asked of the XQuery reader
   (ANS-XQUERY), and the table records how many were.

   AN EXAMPLE WHOSE RESULT IS PROSE — `Raises error FOJS0010.' — passes
   when the expression alone raises an error carrying that code; any
   other prose result is counted unreadable, and its expression is not
   evaluated (decision of 2026-11-12): no answer could change that count."
  (unless (find-package "FN40-EXAMPLES")
    (load (merge-pathnames "tools/fn40-examples.lisp"
                           (asdf:system-source-directory :cl-xml-vocabularies))))
  (dolist (row *draft-example-functions*)
    (destructuring-bind (anchor name want-pass want-unreadable
                         &optional (want-blocked 0) want-xquery want-booked)
        row
      (let ((examples (funcall (find-symbol "EXAMPLES" "FN40-EXAMPLES") anchor))
            (pass 0) (unreadable 0) (blocked 0) (xquery 0) (booked 0))
        (dolist (example examples)
          (let* ((prose (and (consp (cdr example)) (second (cdr example))))
                 (raises (and prose (eql 0 (search "Raises error " prose))
                              (let ((rest (subseq prose (length "Raises error "))))
                                (subseq rest 0 (position-if-not
                                                (lambda (c) (or (alphanumericp c) (find c ":-_")))
                                                rest)))))
                 ;; a prose result has nothing to compare with: the
                 ;; expression alone is asked, and its error is the answer
                 (asked (if prose
                            (format nil "(~a)" (car example))
                            (format nil "deep-equal((~a), (~a))" (car example) (cdr example))))
                 ;; any other prose result is unreadable whatever the
                 ;; answer, so the expression is not asked: fn:generate's
                 ;; unbounded examples cost every run 8 s to the engine's
                 ;; limits (internal record of 2026-11-13, decision of 2026-11-12)
                 (got (if (and prose (not raises)) "" (ans asked :4.0)))
                 (reader #'ans))
            ;; not XPath: through the XQuery reader, counted apart
            (when (and want-xquery (search "XPST0003" got))
              (setf got (ans-xquery asked :4.0)
                    reader #'ans-xquery)
              (unless (search "XPST0003" got) (incf xquery)))
            (cond ((and prose (not raises)) (incf unreadable))
                  ((if raises (search raises got) (equal got "TRUE"))
                   (incf pass)
                   ;; the gate: the same question under 3.1
                   (incf *checks*)
                   (let ((got-31 (funcall reader asked :3.1)))
                     (unless (or (equal got-31 "XPST0017") (search "XPST0003" got-31))
                       (fail "3.1 draft example of ~a [~a]: got ~s, wanted XPST0017 or a syntax refusal"
                             name (car example) got-31))))
                  ((search "XPST0003" got) (incf unreadable))
                  ;; an example that reads a variable its Examples block
                  ;; declares apart (fn:hash's $doc and $salt): the
                  ;; artefact carries rows, not that block — unreadable
                  ((search "XPST0008" got) (incf unreadable))
                  ;; an example that calls a 4.0 function this tree does
                  ;; not define: BLOCKED, counted, never passed
                  ((equal got "XPST0017") (incf blocked))
                  ;; an example this engine is KNOWN not to answer: the
                  ;; row names the text its refusal carries and how many
                  ((and want-booked (search (first want-booked) got)) (incf booked))
                  (t (fail "4.0 draft example of ~a [~a]: got ~s, the draft prints ~a"
                           name (car example) got (cdr example))))))
        (incf *checks*)
        (unless (and (= pass want-pass) (= unreadable want-unreadable)
                     (= blocked want-blocked) (= xquery (or want-xquery 0))
                     (= booked (if want-booked (second want-booked) 0))
                     (= (length examples) (+ pass unreadable blocked booked)))
          (fail "draft examples of ~a: ROW (~s ~s ~d ~d ~d ~d) — ~d in the artefact; recorded pass ~d, unreadable ~d, blocked ~d, XQuery ~d, booked ~d"
                name anchor name pass unreadable blocked xquery
                (length examples) want-pass want-unreadable want-blocked (or want-xquery 0)
                (if want-booked (second want-booked) 0)))
        (when (plusp pass)
          (let ((sym (gate-symbol name)))
            (when sym (pushnew sym *exercised*))))))))

(defparameter *xslt-40-function-cells*
  '((("fn:map-for-key")
     "<xsl:key name='k' match='b' use='i'/>" "<r><b><i>1</i><t>A</t></b><b><i>2</i><t>B</t></b></r>"
     "map:get(map-for-key('k', /), '2')/t" "B"
     "spec:xslt-40#func-map-for-key “fn:map-for-key”: map:get($M, $key) returns the same result as key($key-name, $key, $top)")
    (("fn:apply-templates")
     "<xsl:template match='b'><xsl:sequence select='string(t)'/></xsl:template>"
     "<r><b><t>A</t></b><b><t>B</t></b></r>"
     "apply-templates(//b)" "A B"
     "spec:xslt-40#func-apply-templates “fn:apply-templates”: the result is the sequence concatenation of each item's template rule result"))
  "XSLT 4.0's own new functions (EVAL::+XSLT-40-ONLY-FUNCTIONS+), each
   (NAMES DECLARATIONS SOURCE EXPR EXPECTED LABEL). They are gated like
   F&O 4.0's but exist only for an XSLT host, so the XPath cells cannot
   reach them: these run as a stylesheet, version 4.0 for EXPECTED and
   version 3.0 for XPST0017. X47b, 2026-10-17.")

(defun check-xslt-40-function-cells ()
  "*XSLT-40-FUNCTION-CELLS*: each XSLT 4.0 function answered in a version
   4.0 stylesheet at the 4.0 processor level, and XPST0017 in a version 3.0
   one — and, since decision of 2026-11-29 (internal record of 2026-12-01), in a version 4.0 one at the
   3.0 level, which processes it forwards compatibly (XSLT 3.0 §3.10)."
  (let ((transform (find-symbol "TRANSFORM-TO-STRING" "CL-XML-VOCABULARIES/XSLT"))
        (parse (find-symbol "PARSE-XML" "CL-XML-VOCABULARIES/DOM"))
        (level (find-symbol "*XSLT-PROCESSOR-VERSION*" "CL-XML-VOCABULARIES/EVAL")))
    (dolist (cell *xslt-40-function-cells*)
      (destructuring-bind (names decls source expr expected label) cell
        (flet ((run (version at)
                 (handler-case
                     (let* ((out (progv (list level) (list at)
                                   (funcall transform
                                            (funcall parse
                                                     (format nil "<xsl:transform xmlns:xsl='http://www.w3.org/1999/XSL/Transform' ~
                                                                  xmlns:map='http://www.w3.org/2005/xpath-functions/map' version='~a'>~a~
                                                                  <xsl:template match='/'><out><xsl:value-of select=\"~a\"/></out></xsl:template>~
                                                                  </xsl:transform>" version decls expr))
                                            (funcall parse source))))
                            (a (search "<out" out))
                            (a2 (and a (position #\> out :start a)))
                            (b (search "</out>" out)))
                       (if (and a2 b) (subseq out (1+ a2) b) out))
                   (error (c) (format nil "ERROR: ~a" c)))))
          (incf *checks*)
          (let ((got (if (and transform parse level) (run "4.0" :4.0) "ERROR: the XSLT engine is not loaded")))
            (unless (equal got expected)
              (fail "4.0 ~a [~a]: got ~s" label expr got)))
          (incf *checks*)
          (let ((got (if (and transform parse level) (run "3.0" :3.0) "")))
            (unless (search "XPST0017" got)
              (fail "3.0 ~a [~a]: got ~s, wanted XPST0017" label expr got)))
          (incf *checks*)
          (let ((got (if (and transform parse level) (run "4.0" :3.0) "")))
            (unless (search "XPST0017" got)
              (fail "4.0 at the 3.0 level ~a [~a]: got ~s, wanted XPST0017 (decision of 2026-11-29)" label expr got)))
          (dolist (n names)
            (let ((sym (gate-symbol n)))
              (when sym (pushnew sym *exercised*)))))))))

(defun check-gate-set ()
  "THE MEET: the derived gate set and the cells cover each other."
  (let* ((gated (funcall (find-symbol "FN-40-ONLY-SYMBOLS" "CL-XML-VOCABULARIES/EVAL"))))
    (incf *checks*)
    (let ((unexercised (set-difference gated *exercised*)))
      (when unexercised
        (fail "gated, but no cell calls it: ~s" unexercised)))
    (incf *checks*)
    ;; a retired function's cells call it to pin its XPST0017; it is gated
    ;; by the draft gate, not this set
    (let ((ungated (remove-if #'retired-symbol-p (set-difference *exercised* gated))))
      (when ungated
        (fail "a cell claims a gated name the derivation does not gate: ~s" ungated)))
    ;; The set is NOT EMPTY. Every check above passes vacuously over an
    ;; empty gate set, which is how the slug suite shipped green over
    ;; nothing (2026-09-20); the floor is stated so it cannot recur.
    (incf *checks*)
    (when (< (length gated) 22)
      (fail "the gate set has ~d symbols; the slice implements 22" (length gated)))))

(defun check-the-excused ()
  "THE EXCEPTION LIST IS LIVE, and this is its positive control.

   `fn:current' is new to F&O in 4.0 and is NOT new to this engine —
   XSLT 3.0 §20.4.1 declares it, and gating it would have made
   `current()' raise XPST0017 in every existing stylesheet. The cell
   asserts the opposite of a gate: under :3.1 the name must still
   RESOLVE. Without this, the excuse could be silently removed and
   only an XSLT suite, much later, would notice."
  (let ((excused (symbol-value (find-symbol "+FN-40-DECLARED-BY-ANOTHER-SPEC+"
                                            "CL-XML-VOCABULARIES/EVAL")))
        (gated (funcall (find-symbol "FN-40-ONLY-SYMBOLS" "CL-XML-VOCABULARIES/EVAL"))))
    (incf *checks*)
    (unless excused
      (fail "the exception list is empty; fn:current at least belongs in it"))
    (dolist (entry excused)
      (let ((sym (gate-symbol (format nil "~a:~a" (car entry) (cdr entry)))))
        (incf *checks*)
        (cond ((null sym)
               (fail "excused name ~a:~a resolves to no symbol" (car entry) (cdr entry)))
              ((not (fboundp sym))
               (fail "excused name ~a:~a is not implemented, so the excuse is dead"
                     (car entry) (cdr entry)))
              ((member sym gated)
               (fail "excused name ~a:~a is gated anyway" (car entry) (cdr entry))))))))

(defun check-html-front-door ()
  "fn:parse-html and fn:html-doc reach an HTML parser through ONE door (the
   H queue, 2026-10-14; David's rule: a third-party library behind one
   named seam). Three claims. THE DOOR: with DOM:*HTML-PARSER* bound to a
   stub backend, fn:parse-html answers the stub's tree — so it asks the
   seam and nothing else. THE LIBRARY: the only files under src/ that name
   cl-html5-parser's package are its navigator facade and its backend.
   HTML-DOC: `fn:unparsed-binary($H) => fn:parse-html($M)', on a file this
   check writes."
  (let ((parser (find-symbol "*HTML-PARSER*" "CL-XML-VOCABULARIES/DOM"))
        (generic (find-symbol "HTML-PARSER-PARSE" "CL-XML-VOCABULARIES/DOM"))
        (parse-xml (find-symbol "PARSE-XML" "CL-XML-VOCABULARIES/DOM")))
    (incf *checks*)
    (unless (and parser generic (fboundp (gate-symbol "fn:parse-html")))
      (fail "html front door: fn:parse-html is not defined — cl-xml-vocabularies/html did not load")
      (return-from check-html-front-door nil))
    ;; THE DOOR, through a stub backend class made here
    (unless (find-class 'stub-html-parser nil)
      (eval '(defclass stub-html-parser () ())))
    (eval `(defmethod ,generic ((p stub-html-parser) input &key encoding fail-on-error base-uri)
             (declare (ignore input encoding fail-on-error base-uri))
             (funcall ',parse-xml "<stub/>")))
    (incf *checks*)
    (let ((got (progv (list parser) (list (make-instance 'stub-html-parser))
                 (ans "parse-html('<p>x</p>')/*/local-name()" :4.0))))
      (unless (equal got "(stub)")
        (fail "html front door: with a stub parser installed fn:parse-html answered ~s, not the stub's tree" got)))
    ;; THE LIBRARY, by a scan of src/
    (incf *checks*)
    (let* ((root (asdf:system-source-directory :cl-xml-vocabularies))
           (readers (loop for f in (directory (merge-pathnames "src/**/*.lisp" root))
                          when (search "html5-parser:" (uiop:read-file-string f))
                            collect (enough-namestring f root))))
      (unless (equal (sort (copy-list readers) #'string<)
                     '("src/dom/html5-navigator.lisp" "src/dom/html5-xdm.lisp"))
        (fail "html front door: cl-html5-parser is read outside its two files: ~s" readers)))
    ;; HTML-DOC on a file
    (let ((file (merge-pathnames "cl-xml-vocabularies-fn40-page.html" (uiop:temporary-directory))))
      (with-open-file (out file :direction :output :if-exists :supersede :external-format :utf-8)
        (format out "<title>T</title><p>Hello</p>"))
      (dolist (cell `((,(format nil "html-doc('~a')//*:p/string()" (file-uri file)) "(Hello)")
                      (,(format nil "html-doc('~a')//*:title/string()" (file-uri file)) "(T)")
                      ("count(html-doc(()))" "0")))
        (incf *checks*)
        (let ((got (ans (first cell) :4.0)))
          (unless (equal got (second cell))
            (fail "html-doc ~a: got ~s, wanted ~s" (first cell) got (second cell)))))
      (pushnew (gate-symbol "fn:html-doc") *exercised*))))

(defun check-annotation-lookup ()
  "%XSD-TYPE-OF-ANNOTATION with BOTH of F&O's schema documents in scope —
   appendix C.1 and C.2, one namespace (the H queue, 2026-10-14). Each
   type is found whichever document defines it; until then the first
   vocabulary of the namespace answered, and C.2's mapType, nullType and
   stringType were NIL (the S queue's reproduction)."
  (let ((lookup (find-symbol "%XSD-TYPE-OF-ANNOTATION" "CL-XML-VOCABULARIES/EVAL"))
        (in-scope (find-symbol "*IN-SCOPE-SCHEMA-VOCABULARIES*" "CL-XML-VOCABULARIES/EVAL"))
        (specified (find-symbol "SPECIFIED-SCHEMA-VOCABULARIES" "CL-XML-VOCABULARIES/XSD"))
        (uri "http://www.w3.org/2005/xpath-functions"))
    (dolist (local '("match-type" "analyze-string-result-type" "mapType" "nullType" "stringType"))
      (incf *checks*)
      (unless (and lookup in-scope specified
                   (progv (list in-scope) (list (funcall specified uri))
                     (funcall lookup uri local)))
        (fail "annotation lookup: Q{~a}~a is not found with both F&O documents in scope" uri local)))))

(defun check-validate-untyped ()
  "`validate type xs:untyped' STRIPS rather than validates (
   spec:fn-40#xsd-validation “XSD validation”: `this does not invoke validation (instead, it invokes stripping
   of existing type annotations and re-annotation of nodes as untyped.)'),
   so an element with element children — which a mixed content type with
   no particles would refuse — comes back, untyped. XQuery's validate
   expression, under 3.1 as under 4.0 (the H queue, 2026-10-14)."
  (dolist (version '(:3.1 :4.0))
    (incf *checks*)
    (let ((got (ans-xquery "let $v := validate type xs:untyped { <a><b>1</b></a> } return ($v instance of element(a, xs:untyped), count($v/b))" version)))
      (unless (equal got "(TRUE 1)")
        (fail "validate type xs:untyped under ~a: got ~s, wanted the stripped copy (TRUE 1)" version got)))))

(defun check-xml-layout-refusal-owner ()
  "fn:map-to-element's xml layout over a value that is not a string is
   refused by THE SELECTION (EVAL::%M2E-SELECTED-LAYOUT: `If the value
   matches none of them, the function fails with a dynamic error
   [err:FOJS0009]', spec:fn-40#id-map-to-element-plan “Selecting a
   layout”), whose text names the candidates — not by the layout's own
   reconstruction, whose `is not a string' refusal internal record of 2026-11-16 removed as
   unreachable (decision of 2026-11-15). An integer (QT4 map-to-element-215), a
   boolean, a map, an array, a node and a function item, under the name's
   own entry, the fallback, and a record's child; two strings under the
   first two (a record's child of two items is refused before any layout,
   by its count)."
  (let ((own "map-to-element(map{'a': ~a}, map{'plan': map{'a': map{'layout':'xml'}}})")
        (fallback "map-to-element(map{'a': ~a}, map{'plan': map{'*': map{'layout':'xml'}}})")
        (child "map-to-element(map{'r': map{'a': ~a}}, map{'plan': map{'a': map{'layout':'xml'}}})"))
    ;; the array's member is no string: under a record, an array whose
    ;; members all match the name is one child per member
    (dolist (case `(("1" ,own ,fallback ,child) ("true()" ,own ,fallback ,child)
                    ("map{'b':'c'}" ,own ,fallback ,child) ("[1]" ,own ,fallback ,child)
                    ("parse-xml('<b/>')/*" ,own ,fallback ,child) ("true#0" ,own ,fallback ,child)
                    ("('<b/>','<c/>')" ,own ,fallback)))
      (dolist (form (rest case))
        (incf *checks*)
        (let* ((expr (format nil form (first case)))
               (got (ans expr :4.0)))
          (unless (and (search "FOJS0009" got)
                       (search "matches none of its candidate layouts (xml)" got))
            (fail "xml layout's refusal owner [~a]: got ~s, wanted the selection's FOJS0009" expr got)))))))

(defun check-4.0-set-late-definition ()
  "The version gate's 4.0-only set with the HTML functions loaded BY
   DEFAULT (the H2 queue, 2026-10-14): fn:parse-html and fn:html-doc are
   in the set on the default path, no reset needed. The late-load path
   stays for an alternative backend's system loaded after the first
   resolution, and is pinned here: a set computed WITHOUT fn:parse-html is
   forgotten by EVAL::FORGET-FN-40-ONLY-SYMBOLS and the next resolution
   computes it with fn:parse-html again."
  (let ((only (find-symbol "FN-40-ONLY-SYMBOLS" "CL-XML-VOCABULARIES/EVAL"))
        (forget (find-symbol "FORGET-FN-40-ONLY-SYMBOLS" "CL-XML-VOCABULARIES/EVAL"))
        (cache (find-symbol "*FN-40-ONLY-SYMBOLS*" "CL-XML-VOCABULARIES/EVAL"))
        (table (find-symbol "*FN-40-ONLY-TABLE*" "CL-XML-VOCABULARIES/EVAL"))
        (parse-html (gate-symbol "fn:parse-html")))
    (incf *checks*)
    (unless (and only forget cache table parse-html (member parse-html (funcall only)))
      (fail "4.0 set: fn:parse-html is not in the 4.0-only set on the default load path")
      (return-from check-4.0-set-late-definition nil))
    (incf *checks*)
    (let ((saved (symbol-value cache)) (saved-table (symbol-value table)))
      (unwind-protect
           (progn (setf (symbol-value cache) (remove parse-html (symbol-value cache))
                        (symbol-value table) nil)
                  (funcall forget)
                  (unless (member parse-html (funcall only))
                    (fail "4.0 set: after FORGET-FN-40-ONLY-SYMBOLS the set does not take fn:parse-html again")))
        (setf (symbol-value cache) saved (symbol-value table) saved-table)))))

(defparameter *serialization-version-rows*
  ;; (EXPRESSION 3.1-ANSWER 4.0-ANSWER LABEL): a serialization rule
  ;; Serialization 4.0 changed. Asked under both versions; each must give
  ;; its own answer (the H2 queue, 2026-10-14).
  '(("contains(serialize(parse-xml('<html><p><?pi a--b?></p></html>'), map{'method': 'html', 'html-version': 5}), '<!--?pi a- -b?-->')"
     "FALSE" "TRUE"
     "spec:ser-40#HTML_COMMENTS_AND_PIS “Writing Comments and Processing Instructions”: `With HTML5, a processing instruction must be written as an HTML comment, in the form <!--?target data?-->' — two adjacent hyphens separated")
    ("contains(serialize(parse-xml('<html><p><?pi data?></p></html>'), map{'method': 'html', 'html-version': 5}), '<?pi data>')"
     "TRUE" "FALSE"
     "Serialization 3.1 §7.3: `The HTML output method MUST terminate processing instructions with > rather than ?>' — under 3.1 still")
    ("contains(serialize(parse-xml('<html><head/></html>'), map{'method': 'html', 'html-version': 5}), '<meta charset=\"UTF-8\">')"
     "FALSE" "TRUE"
     "spec:ser-40#HTML_INCLUDE-CONTENT-TYPE “HTML Output Method:include-content-type”: `With HTML5, the generated meta element must take the form … <meta charset=\"EUC-JP\">'")
    ("contains(serialize(parse-xml('<html xmlns=\"http://www.w3.org/1999/xhtml\"><head/></html>'), map{'method': 'xhtml', 'html-version': 5}), '<meta charset=\"UTF-8\"/>')"
     "FALSE" "TRUE"
     "spec:ser-40#XHTML_INCLUDE-CONTENT-TYPE “XHTML Output Method: include-content-type”: the xhtml method's HTML5 form, <meta charset=\"EUC-JP\"/>")
    ("count(tokenize(serialize(parse-xml('<html><head><meta charset=\"x\"/></head></html>'), map{'method': 'html', 'html-version': 5}), '<meta')) - 1"
     "2" "1"
     "spec:ser-40#HTML_INCLUDE-CONTENT-TYPE “HTML Output Method:include-content-type”: an existing meta `having a charset attribute' is discarded too; 3.1 discards http-equiv Content-Type only")
    ("contains(serialize(parse-xml('<html xmlns=\"http://www.w3.org/1999/xhtml\"><body><br/><basefont/></body></html>'), map{'method': 'xhtml'}), '<!DOCTYPE html>')" "FALSE" "TRUE"
     "spec:ser-40#xhtml-output “XHTML Output Method”: `The default value of the html-version serialization parameter for this method is 5.0' — the HTML5 DOCTYPE with no parameter given")
    ("contains(serialize(parse-xml('<html xmlns=\"http://www.w3.org/1999/xhtml\"><body><br/><basefont/></body></html>'), map{'method': 'xhtml'}), '<br/>')" "FALSE" "TRUE"
     "spec:ser-40#xhtml-output “XHTML Output Method”: the space before /> is required only `If the html-version serialization parameter has a value less than 5.0'")
    ("contains(serialize(parse-xml('<html xmlns=\"http://www.w3.org/1999/xhtml\"><body><br/><basefont/></body></html>'), map{'method': 'xhtml'}), '<basefont></basefont>')" "FALSE" "TRUE"
     "spec:ser-40#xhtml-output “XHTML Output Method”: basefont is not among `The void elements of HTML5' — expanded once HTML5 is the default"))
  "Serialization rules whose answer depends on the language version.")

(defun check-serialization-version-rows ()
  (dolist (row *serialization-version-rows*)
    (destructuring-bind (expression want-31 want-40 label) row
      (dolist (version-want (list (cons :3.1 want-31) (cons :4.0 want-40)))
        (incf *checks*)
        (let ((got (ans expression (car version-want))))
          (unless (equal got (cdr version-want))
            (fail "serialization ~a ~a [~a]: got ~s, wanted ~s"
                  (car version-want) label expression got (cdr version-want))))))))

(defun check-octet-sink-script-descendants ()
  "The streaming serializer (the octet sink) and the tree serializer hold
   one rule for script and style descendants (Serialization 3.1 §7.1; the
   H2 queue, 2026-10-14): the same document streamed through a :html sink
   writes the descendant's attribute and text unescaped, and the script
   element's own attribute escaped."
  (let ((parse (find-symbol "PARSE-XML" "CL-XML-VOCABULARIES/DOM"))
        (make (find-symbol "MAKE-OCTET-SINK" "CL-XML-VOCABULARIES/DOM"))
        (sink-var (find-symbol "*SINK*" "CL-XML-VOCABULARIES/DOM"))
        (copy (find-symbol "SINK-COPY" "CL-XML-VOCABULARIES/DOM"))
        (finish (find-symbol "OCTET-SINK-FINISH" "CL-XML-VOCABULARIES/DOM"))
        (as-string (find-symbol "OCTET-SINK-STRING" "CL-XML-VOCABULARIES/DOM")))
    (incf *checks*)
    (let* ((doc (funcall parse "<html><head><script language='J&amp;J'>x<p class='a&amp;b'>c&amp;d</p></script></head></html>"))
           (sink (funcall make :method :html))
           (got (progn (progv (list sink-var) (list sink) (funcall copy doc))
                       (funcall finish sink)
                       (funcall as-string sink))))
      (unless (and (search "<p class=\"a&b\">c&d</p>" got)
                   (search "language=\"J&amp;J\"" got))
        (fail "octet sink, script descendants: got ~s" got)))))

(defun check ()
  "Returns (values PASS REPORT SKIPPED): SKIPPED the sub-checks that reached
   a spec copy this tree lacks (SPEC-COPIES, internal record of 2026-12-01), each named in
   REPORT — abandoned there, neither passed nor failed."
  (let ((*failures* '()) (*checks* 0) (*exercised* '()) (skipped '()))
    (if (find-package "CL-XML-VOCABULARIES/EVAL")
        (dolist (sub '(check-cells check-arity-table
                       check-relabeling-is-version-gated
                       check-artefact-current
                       check-draft-examples
                       check-error-cells
                       check-civil-timezone-seam
                       check-resource-readers
                       check-xinclude-option
                       check-html-front-door
                       check-annotation-lookup
                       check-validate-untyped
                       check-xml-layout-refusal-owner
                       check-4.0-set-late-definition
                       check-serialization-version-rows
                       check-octet-sink-script-descendants
                       check-xslt-40-function-cells
                       check-gate-set check-the-excused))
          (spec-copies:call-skipping-absent
           sub
           (lambda (copy)
             (push (format nil "~(~a~) skipped — ~a" sub (spec-copies:absent-reason copy))
                   skipped))))
        (fail "the evaluator is not loaded; this suite has nothing to ask"))
    (values (null *failures*)
            (format nil "fn40: ~d checks, ~d failure~:p~{~%    ~a~}~{~%    ~a~}"
                    *checks* (length *failures*) (reverse *failures*) (reverse skipped))
            (length skipped))))

(defun report ()
  (multiple-value-bind (pass report) (check)
    (format t "~&~a~%" report)
    (unless pass (sb-ext:exit :code 1))))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;; the H queue (2026-10-14): fn:parse-html and fn:html-doc live in the system
;; that brings an HTML parser — loaded by default through the XPath facade
;; since the H2 queue, so this load is a no-op there; it stays for a host that
;; loaded the evaluator alone
(handler-case (load-without-reload:load-without-reload "cl-xml-vocabularies/html") (error () nil))
