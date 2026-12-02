;;;; coerce-matrix.lisp — the as= COERCE judgment's regression net.
;;;;
;;;; Declared-domain-tables item 5, judgment 3 of 3 (docs/typing-rung-
;;;; scope.md §29/§32): coerce(value, SeqType), XPath 3.1 §3.1.5.2 —
;;;; the function conversion rules, reached from XSLT's `as=`
;;;; attribute on xsl:variable/xsl:param/xsl:function. Like judgment
;;;; 2's matches, this doesn't reduce to a declared lattice — §3.1.5.2
;;;; is a short, fixed rule list (untypedAtomic cast, numeric
;;;; promotion, anyURI promotion, function coercion), applied to
;;;; whichever ItemType the as= string names — so this is cells
;;;; transcribed from live probes, not a table with its own
;;;; cross-check.
;;;;
;;;; COERCE-ITEM-BY-PLAN / AS-ITEM-TYPE-PLAN (src/xslt/instructions.
;;;; lisp) were, before this build, correct for ATOMIC types (the
;;;; four numeric/URI promotion rules plus untypedAtomic casting,
;;;; already carefully reviewed across several prior arcs — cuts 1-3,
;;;; item 15, item 20) but had NO instance-of check at all for three
;;;; ItemType kinds: `map(*)`, `array(*)`, `function(*)` fell straight
;;;; to the permissive `(t value)` floor, so `as="map(*)"
;;;; select="1"` bound 1 unchanged instead of raising XTTE0570. Fixed
;;;; by threading a fifth AS-ITEM-TYPE-PLAN return value, KIND-SHAPE,
;;;; through to COERCE-ITEM-BY-PLAN.
;;;;
;;;; DELIBERATELY NOT extended to node kinds (element/attribute/
;;;; document-node/...): the code's own pre-existing comment records
;;;; why checking those needs a companion fix in
;;;; EVALUATE-BINDING-SOURCE first (a body-valued variable's RTF
;;;; wrapping would make a CORRECT value fail the check) — a
;;;; different, already-tracked repair (XSLT30TS variable-0116/0117),
;;;; not silently rolled into this narrower fix. Nor to TYPED
;;;; map(K,V)/array(ST)/function signatures, which would need this
;;;; file's own `(:kind LOCAL ARGS)` IR bridged to the XPath-side IR
;;;; CHECK-ITEM-TYPE reads — a second representation this build does
;;;; not touch.

(defpackage #:coerce-matrix
  (:use #:cl)
  (:local-nicknames (#:xslt #:cl-xml-vocabularies/xslt))
  (:export #:check #:report))

(in-package #:coerce-matrix)

(defun %run (as-type select)
  "Run one xsl:variable as=AS-TYPE select=SELECT against a minimal
   source document, text-serialised. :ERROR on any raised condition.

   Stylesheet ATTRIBUTE delimiters are DOUBLE quotes: several SELECT
   expressions are XPath string literals in single quotes
   (`xs:untypedAtomic('5')`), and a single-quoted XML attribute would
   terminate at that first internal quote — a self-inflicted, silent
   XML-well-formedness failure that reads as :ERROR for the wrong
   reason (measured 2026-08-25 building this file: two cells
   \"passed\" against a malformed document, not the coercion path).

   The template READS $v (`count($v)'): a global variable is evaluated
   on first reference since 2026-10-06 (EVALUATE-GLOBALS), so a probe
   that never reads it would test the evaluation policy, not the
   coercion — 7 of 19 cells answered \"ok\" the day that landed."
  (handler-case
      (xslt:transform-string
        (format nil "<xsl:stylesheet version=\"3.0\" ~
                     xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" ~
                     xmlns:xs=\"http://www.w3.org/2001/XMLSchema\">~
                     <xsl:output method=\"text\"/>~
                     <xsl:variable name=\"v\" as=\"~a\" select=\"~a\"/>~
                     <xsl:template match=\"/\">~
                     <xsl:value-of select='(count($v), \"ok\")[2]'/>~
                     </xsl:template></xsl:stylesheet>"
                as-type select)
        "<r><x/><y/></r>")
    (error () :error)))

(defparameter *cells*
  '(;; The fix: map(*)/array(*)/function(*) now instance-of check
    ("map(*) vs a real map" "map(*)" "map{}" "ok")
    ("map(*) vs a non-map" "map(*)" "1" :error)
    ("array(*) vs a real array" "array(*)" "[1,2]" "ok")
    ("array(*) vs a non-array" "array(*)" "1" :error)
    ("function(*) vs a real function" "function(*)" "function($x){$x}" "ok")
    ("function(*) vs a non-function" "function(*)" "1" :error)
    ;; Maps/arrays ARE functions (§2.5.5.3) — the fix must not
    ;; over-narrow: function(*) still admits both.
    ("function(*) admits a map" "function(*)" "map{}" "ok")
    ("function(*) admits an array" "function(*)" "[1]" "ok")
    ;; Sequence occurrence composed with the new check
    ("map(*)* over an all-good list" "map(*)*" "(map{}, map{})" "ok")
    ("map(*)* over one bad element" "map(*)*" "(map{}, 1)" :error)
    ("map(*)? over empty" "map(*)?" "()" "ok")
    ;; item() admits every item, so nothing is judged there.
    ("item() still permissive" "item()" "1" "ok")
    ;; CLOSED 2026-09-22 (the Rust tier's step 29): node() is NOT
    ;; permissive — it admits any node and refuses an ATOMIC. It sat
    ;; beside item() in AS-KIND-TEST-IR's exclusion list, so as="node()"
    ;; was unchecked; XSLT30TS variable-0206 hands such a parameter the
    ;; integer 17 and asks for XTTE0590, which SaxonJ-HE 13.0 raises.
    ("node() refuses an atomic" "node()" "1" :error)
    ;; CLOSED 2026-09-06 (import-schema-residue): as= node kind tests
    ;; go through CHECK-ITEM-TYPE (AS-KIND-TEST-IR, instructions.lisp),
    ;; so a y under element(x) is the XTTE0570 the function conversion
    ;; rules give it — the deferral above is retired, not rolled over.
    ("element(x) wrong node" "element(x)" "/r/y" :error)
    ;; Regression net for the ATOMIC coercion path this build did NOT
    ;; touch — confirms the new arm's insertion point (right after
    ;; node()) did not shift dispatch for the pre-existing cases.
    ("xs:integer promotes a fixnum" "xs:integer" "5" "ok")
    ("xs:double promotes an xs:integer" "xs:double" "5" "ok")
    ("xs:string vs a bare integer (XTTE0570)" "xs:string" "5" :error)
    ("xs:integer vs untypedAtomic '5' (casts through)" "xs:integer" "xs:untypedAtomic('5')" "ok")
    ("xs:QName vs untypedAtomic (XPTY0117, never converts)" "xs:QName" "xs:untypedAtomic('a')" :error))
  "(id as-type select expected) — EXPECTED is \"ok\" (no XSLT error
   raised) or :ERROR.")

(defun check (&key verbose)
  "(values PASS FAIL)."
  (let ((pass 0) (fail 0) (samples nil))
    (flet ((sample (&rest r) (when (< (length samples) 12) (push r samples))))
      (dolist (c *cells*)
        (destructuring-bind (id as-type select expected) c
          (let ((got (%run as-type select)))
            (if (equal got expected)
                (incf pass)
                (progn (incf fail) (sample id :want expected :got got)))))))
    (when verbose
      (format t "~&~%  ---- coerce matrix (§3.1.5.2, live-probed) ----~%")
      (format t "  ~d cells~%" (length *cells*))
      (format t "  ~d pass, ~d fail~%" pass fail)
      (dolist (s (reverse samples)) (format t "    ~s~%" s)))
    (values pass fail)))

(defun report () (check :verbose t))
