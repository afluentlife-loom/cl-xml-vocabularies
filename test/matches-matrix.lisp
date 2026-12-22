;;;; matches-matrix.lisp — the instance-of/treat-as MATCHES judgment's
;;;; regression net.
;;;;
;;;; Declared-domain-tables item 5, judgment 2 of 3 (docs/typing-rung-
;;;; scope.md §29/§31): matches(value, ItemType), XPath 3.1 §2.5.5.2.
;;;; CHECK-ITEM-TYPE (src/eval/eval.lisp, CC 47) is the chokepoint;
;;;; guard 1 (test/discipline-guards.lisp) already covers the 7 bare
;;;; node kinds exhaustively in both directions. This file covers
;;;; what guard 1 does not: PARAMETERIZED forms (element/attribute
;;;; name+type+nillable, document-node nesting, typed function/map/
;;;; array tests), the non-node kinds (atomic-type, item(), the
;;;; function family), schema-element/schema-attribute (validation-
;;;; gated), xs:error, and CHECK-INSTANCE-OF's occurrence/empty-
;;;; sequence composition — none of which reduces to a lattice the
;;;; way judgment 1's subtype relation did (matches is fundamentally
;;;; VALUE inspection, not two-ItemType comparison), so this is cells
;;;; transcribed from live probes and the spec text, not a declared
;;;; table with a separate cross-check.
;;;;
;;;; Two real bugs found building this (docs/typing-rung-scope.md
;;;; §31): CHECK-ITEM-TYPE had NO arm for :schema-attribute at all —
;;;; it never matched anything, for any attribute, validated or not
;;;; — and `xs:error` (XPath 3.1 §2.5.5.4, the empty type) raised
;;;; XPST0051 instead of resolving and answering FALSE. Both fixed;
;;;; this file pins them.

(defpackage #:matches-matrix
  (:use #:cl)
  (:local-nicknames (#:xt #:cl-xml-vocabularies/types)
                    (#:xeval #:cl-xml-vocabularies/eval))
  (:export #:check #:report))

(in-package #:matches-matrix)

(defparameter *cells*
  '(;; item() / node() — the two universal tests
    ("1 instance of item()" "1 instance of item()" :true)
    ("map instance of item()" "map{} instance of item()" :true)
    ("1 instance of node()" "1 instance of node()" :false)
    ;; xs:error (§2.5.5.4) — the empty type. §31's fix.
    ("1 instance of xs:error" "1 instance of xs:error" :false)
    ("'x' instance of xs:error" "'x' instance of xs:error" :false)
    ("map instance of xs:error" "map{} instance of xs:error" :false)
    ("() instance of xs:error?" "() instance of xs:error?" :true)
    ;; atomic-type delegation (judgment 1's spine, reached via
    ;; XPATH-TYPE-OF + XPATH-SUBTYPE-P rather than re-implemented)
    ("1 instance of xs:integer" "1 instance of xs:integer" :true)
    ("1 instance of xs:decimal" "1 instance of xs:decimal" :true)
    ("1.5 instance of xs:integer" "1.5 instance of xs:integer" :false)
    ("'x' instance of xs:numeric" "'x' instance of xs:numeric" :false)
    ;; element(name, type, nillable) — guard 1 only checks bare forms
    ("elt named" "fn:parse-xml('<a/>')/* instance of element(a)" :true)
    ("elt wrong name" "fn:parse-xml('<a/>')/* instance of element(b)" :false)
    ("elt wildcard name" "fn:parse-xml('<a/>')/* instance of element(*)" :true)
    ("attr named" "fn:parse-xml('<x a=\"1\"/>')/*/@a instance of attribute(a)" :true)
    ("attr wrong name" "fn:parse-xml('<x a=\"1\"/>')/*/@a instance of attribute(b)" :false)
    ;; document-node([ElementTest]) — cardinality + recursion
    ("doc bare" "fn:parse-xml('<a/>') instance of document-node()" :true)
    ("doc(elt(a)) matches single root" "fn:parse-xml('<a/>') instance of document-node(element(a))" :true)
    ("doc(elt(b)) wrong root name" "fn:parse-xml('<a/>') instance of document-node(element(b))" :false)
    ("elt is not a document-node" "fn:parse-xml('<a/>')/* instance of document-node()" :false)
    ;; schema-element(N) / schema-attribute(N) with NO schema in scope:
    ;; N is not an in-scope element or attribute declaration, a static
    ;; error XPST0008 (XPath 3.1 §2.5.5.4 / §2.5.5.6), raised by the
    ;; static analysis phase whether or not the test is reached (Q1,
    ;; 2026-10-09). These four answered FALSE before there was a static
    ;; phase. The validation-gated matching they stood for, and the §31
    ;; attribute arm, are pinned with a schema in scope: *SCHEMA-CELLS*.
    ("no schema: elt vs schema-element(a)" "fn:parse-xml('<a/>')/* instance of schema-element(a)" :error)
    ("no schema: attr vs schema-attribute(a)" "fn:parse-xml('<x a=\"1\"/>')/*/@a instance of schema-attribute(a)" :error)
    ("no schema: elt vs schema-attribute(a)" "fn:parse-xml('<a/>')/* instance of schema-attribute(a)" :error)
    ("no schema: attr vs schema-element(a)" "fn:parse-xml('<x a=\"1\"/>')/*/@a instance of schema-element(a)" :error)
    ;; ---- kind-test NAME resolution (§2.5.5.3) --------------------
    ;; The Name of element()/attribute()/schema-element()/schema-
    ;; attribute() is an EQName: its prefix resolves against the
    ;; STATICALLY KNOWN NAMESPACES, and the node's EXPANDED QName must
    ;; match, namespace included. Until 2026-08-26 the prefix was
    ;; resolved against the INSTANCE NODE and an unbound one silently
    ;; became the NO-NAMESPACE URI — so `element(j:e)` reported TRUE
    ;; for a no-namespace `<e/>`, failing toward a match. The whole
    ;; family funnels through KIND-TEST-NAME-MATCHES-P, so these cells
    ;; cover all four doors plus document-node's nested ElementTest.
    ;;
    ;; Q{uri}local (not a prefix) carries the POSITIVE cells because
    ;; CHECK evaluates with no static namespace bindings in scope —
    ;; there is nowhere to bind `j` to, which is exactly why the
    ;; unbound-prefix cells below can assert the error.
    ("elt Q{} namespace matches" "fn:parse-xml('<e xmlns=\"urn:x\"/>')/* instance of element(Q{urn:x}e)" :true)
    ("elt Q{} namespace differs" "fn:parse-xml('<e/>')/* instance of element(Q{urn:x}e)" :false)
    ("elt Q{} empty uri is no-namespace" "fn:parse-xml('<e/>')/* instance of element(Q{}e)" :true)
    ("attr Q{} empty uri is no-namespace" "fn:parse-xml('<x a=\"1\"/>')/*/@a instance of attribute(Q{}a)" :true)
    ("elt unbound prefix raises" "fn:parse-xml('<e/>')/* instance of element(j:e)" :error)
    ("attr unbound prefix raises" "fn:parse-xml('<x a=\"1\"/>')/*/@a instance of attribute(j:a)" :error)
    ("schema-elt unbound prefix raises" "fn:parse-xml('<e/>')/* instance of schema-element(j:e)" :error)
    ("schema-attr unbound prefix raises" "fn:parse-xml('<x a=\"1\"/>')/*/@a instance of schema-attribute(j:a)" :error)
    ("doc(elt(unbound prefix)) raises" "fn:parse-xml('<e/>') instance of document-node(element(j:e))" :error)
    ;; The error must not depend on the INSTANCE: an unbound prefix is
    ;; a STATIC error, so it raises even when the local name could
    ;; never have matched. Resolution therefore happens BEFORE the
    ;; local-name comparison (navigator.lisp:1506 makes the same
    ;; argument for the ordinary name test).
    ("unbound prefix raises even on a name mismatch" "fn:parse-xml('<zzz/>')/* instance of element(j:e)" :error)

    ;; ---- the SAME judgment through the PATH door (2026-08-27) -------
    ;; The cells above go through eval.lisp's KIND-TEST-NAME-MATCHES-P
    ;; (`instance of`). A kind test in a STEP goes somewhere else
    ;; entirely -- NAV:RESOLVE-NODE-TEST, then navigator.lisp's
    ;; %KIND-TEST-NAME-MATCHES-P -- and that door was still comparing
    ;; LOCAL NAME ONLY when the instance-of side was fixed. Its own
    ;; docstring said so, on the grounds that "nothing currently
    ;; exercises it"; these cells are what exercises it.
    ;;
    ;; The measured gap was WIDER than the unbound-prefix framing: the
    ;; Q{urn:x} cells below carry no prefix at all and still matched a
    ;; no-namespace element, because the namespace was ignored outright
    ;; rather than merely left unresolved. A suite written only in
    ;; unbound-prefix cells would have reported this door fixed while
    ;; every Q{} test still passed wrongly.
    ;;
    ;; Phrased with EXISTS so the cells stay in this matrix's
    ;; :true/:false/:error vocabulary rather than comparing node sets.
    ("path: unbound prefix raises" "exists(fn:parse-xml('<e/>')/child::element(j:e))" :error)
    ("path: unbound prefix raises on a name mismatch too" "exists(fn:parse-xml('<zzz/>')/child::element(j:e))" :error)
    ;; The sharpest cell in the block: NOTHING to match, and it still
    ;; raises. A static error may not depend on the instance, and with
    ;; an empty input sequence there is no instance to depend on.
    ("path: unbound prefix raises on an EMPTY input sequence" "exists(()/child::element(j:e))" :error)
    ("path: Q{uri} matches its own namespace" "exists(fn:parse-xml('<e xmlns=\"urn:x\"/>')/child::element(Q{urn:x}e))" :true)
    ("path: Q{uri} does NOT match no-namespace" "exists(fn:parse-xml('<e/>')/child::element(Q{urn:x}e))" :false)
    ("path: Q{} matches no-namespace" "exists(fn:parse-xml('<e/>')/child::element(Q{}e))" :true)
    ("path: Q{} does NOT match a namespaced element" "exists(fn:parse-xml('<e xmlns=\"urn:x\"/>')/child::element(Q{}e))" :false)
    ("path: attribute() door raises" "exists(fn:parse-xml('<x a=\"1\"/>')/*/attribute::attribute(j:a))" :error)
    ("path: schema-element() door raises" "exists(fn:parse-xml('<e/>')/child::schema-element(j:e))" :error)
    ;; document-node(element(...)) nests a kind test INSIDE a kind test;
    ;; the resolver has to recurse or the outer form resolves nothing.
    ("path: document-node(element()) nesting raises" "exists(fn:parse-xml('<e/>')/self::document-node(element(j:e)))" :error)
    ;; CONTROLS -- these must not move. A fix that made every kind test
    ;; raise or every one fail to match would satisfy the cells above.
    ("path control: element(*) still matches" "exists(fn:parse-xml('<e xmlns=\"urn:x\"/>')/child::element(*))" :true)
    ;; an unprefixed name is the NO-NAMESPACE name (2026-09-28,
    ;; symbol-identity-node-tests): it matches <e/>, and not <e xmlns="urn:x"/>
    ;; — which it did, through bare XPath's any-namespace leniency
    ("path control: unprefixed name matches the no-namespace element" "exists(fn:parse-xml('<e/>')/child::element(e))" :true)
    ("path control: unprefixed name is not a namespace wildcard" "exists(fn:parse-xml('<e xmlns=\"urn:x\"/>')/child::element(e))" :false)
    ("path control: node() unaffected" "exists(fn:parse-xml('<e/>')/child::node())" :true)
    ("path control: text() unaffected" "exists(fn:parse-xml('<e>t</e>')/child::e/text())" :true)
    ("path control: ordinary name test still raises" "exists(fn:parse-xml('<e/>')/child::j:e)" :error)

    ;; ---- the TYPE argument (2026-08-27 review) ----------------------
    ;; One slot over from the Name just fixed, the SAME defect shape
    ;; survived: eval's type matcher read `(or (resolve ...) "")` --
    ;; character-for-character the code the Name-side fix's own
    ;; docstring condemns -- so `element(e, j:T)` answered empty/false
    ;; instead of raising. Quieter than the Name bug (fails toward NO
    ;; match), same class: a static error depending on the instance.
    ;; The attribute cell is the sharpest: child:: yields no :attribute
    ;; candidate, so before the resolver covered the TYPE slot the type
    ;; hook never ran at all and the swallow was total.
    ("type: unbound type prefix raises (path)" "exists(fn:parse-xml('<e/>')/child::element(e, j:T))" :error)
    ("type: unbound type prefix raises (wildcard name)" "exists(fn:parse-xml('<e/>')/child::element(*, j:T))" :error)
    ("type: unbound type prefix raises (instance-of)" "fn:parse-xml('<e/>')/* instance of element(e, j:T)" :error)
    ("type: unbound type prefix raises with NO candidates" "exists(fn:parse-xml('<e/>')/child::attribute(a, j:T))" :error)
    ("type control: xs: still resolves (path)" "exists(fn:parse-xml('<e/>')/child::element(e, xs:untyped))" :true)
    ("type control: xs: still resolves (instance-of)" "fn:parse-xml('<e/>')/* instance of element(e, xs:untyped)" :true)
    ;; ---- processing-instruction(TARGET) (§2.5.5.5) ---------------
    ;; The argument constrains the PI target. This arm compared
    ;; NODE-TYPE and nothing else, so `processing-instruction(foo)`
    ;; was TRUE for a PI targeted `bar` — while NODE-TEST-MATCHES-P,
    ;; the PATH-side door onto the same judgment, had always checked
    ;; it. Both grammar productions are pinned: bare NCName and the
    ;; quoted-literal form.
    ("PI target matches" "fn:parse-xml('<e><?bar go?></e>')//processing-instruction() instance of processing-instruction(bar)" :true)
    ("PI target differs" "fn:parse-xml('<e><?bar go?></e>')//processing-instruction() instance of processing-instruction(foo)" :false)
    ("PI target literal form" "fn:parse-xml('<e><?bar go?></e>')//processing-instruction() instance of processing-instruction('bar')" :true)
    ("PI bare admits any target" "fn:parse-xml('<e><?bar go?></e>')//processing-instruction() instance of processing-instruction()" :true)
    ;; function(*) / map(*) / array(*) — maps and arrays ARE functions
    ("map(*) on a map" "map{'a':1} instance of map(*)" :true)
    ("map(*) on a non-map" "1 instance of map(*)" :false)
    ("array(*) on an array" "[1,2] instance of array(*)" :true)
    ("array(*) on a non-array" "1 instance of array(*)" :false)
    ("function(*) admits a map" "map{} instance of function(*)" :true)
    ("function(*) admits an array" "[1] instance of function(*)" :true)
    ("array(xs:integer) right member type" "[1,2,3] instance of array(xs:integer)" :true)
    ("array(xs:string) wrong member type" "[1,2,3] instance of array(xs:string)" :false)
    ("map(xs:string,xs:integer) right K/V" "map{'a':1} instance of map(xs:string, xs:integer)" :true)
    ("map(xs:integer,xs:integer) wrong K" "map{'a':1} instance of map(xs:integer, xs:integer)" :false)
    ;; CHECK-INSTANCE-OF's occurrence composition (§2.5.4 + §2.5.5.1)
    ("empty vs item()" "() instance of item()" :false)
    ("empty vs item()?" "() instance of item()?" :true)
    ("empty vs item()+" "() instance of item()+" :false)
    ("empty vs item()*" "() instance of item()*" :true)
    ("two-item vs item()" "(1,2) instance of item()" :false)
    ("two-item vs item()*" "(1,2) instance of item()*" :true)
    ("two-item vs item()+" "(1,2) instance of item()+" :true)
    ("empty-sequence() vs ()" "() instance of empty-sequence()" :true)
    ("empty-sequence() vs (1)" "1 instance of empty-sequence()" :false)
    ;; treat as — a separate call site (APPLY-TREAT-EXPRESSION),
    ;; confirmed delegating to CHECK-INSTANCE-OF rather than a twin
    ("treat as matching type returns value" "(1 treat as xs:integer)" 1)
    ("treat as mismatched type errors" "('a' treat as xs:integer)" :error))
  "(id expr expected) — EXPECTED is :TRUE/:FALSE for a boolean result,
   :ERROR for an expression that must raise, or a literal value for
   one that must evaluate to it (TREAT AS's pass-through case).")

(defparameter *schema-text*
  "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema'><xs:element name='x'><xs:complexType><xs:attribute ref='a'/></xs:complexType></xs:element><xs:element name='a'/><xs:attribute name='a' type='xs:integer'/></xs:schema>"
  "A no-namespace schema for *SCHEMA-CELLS*: element x carrying the global
   attribute a (xs:integer), and a global element also named a, so each
   kind test's name is declared and only the KIND can mismatch.")

(defparameter *schema-cells*
  '(;; §31: CHECK-ITEM-TYPE had no :schema-attribute arm, so a VALIDATED
    ;; attribute never matched. Only a validated node can show it.
    ("validated attr vs schema-attribute(a)" "(validate { <x a='1'/> })/@a instance of schema-attribute(a)" :true)
    ("validated elt vs schema-element(x)" "(validate { <x a='1'/> }) instance of schema-element(x)" :true)
    ("validated attr vs schema-element(a) (kind mismatch)" "(validate { <x a='1'/> })/@a instance of schema-element(a)" :false)
    ("validated elt vs schema-attribute(a) (kind mismatch)" "(validate { <x a='1'/> }) instance of schema-attribute(a)" :false)
    ;; An unvalidated attribute is xs:untypedAtomic (XDM 3.1 §6.3), not
    ;; a's xs:integer: FALSE. The arm's comment names the bug a wrong
    ;; default would bring — every unvalidated attribute matching.
    ("unvalidated attr vs schema-attribute(a)" "<x a='1'/>/@a instance of schema-attribute(a)" :false)
    ("undeclared name vs schema-attribute" "(validate { <x a='1'/> })/@a instance of schema-attribute(nope)" :error))
  "(id query expected) evaluated as XQuery with *SCHEMA-TEXT* imported
   (`import schema default element namespace ''`), so `validate' can
   annotate nodes. EXPECTED as in *CELLS*.")

(defun check (&key verbose)
  "(values PASS FAIL)."
  (let ((pass 0) (fail 0) (samples nil))
    (flet ((sample (&rest r) (when (< (length samples) 12) (push r samples))))
      (dolist (c *cells*)
        (destructuring-bind (id expr expected) c
          (let ((got (handler-case (xeval:evaluate-xpath expr) (error () :error))))
            (if (equal got expected)
                (incf pass)
                (progn (incf fail) (sample id :want expected :got got))))))
      ;; *SCHEMA-CELLS*, through XQuery with the schema imported. Without
      ;; the XQuery layer loaded each cell is a FAIL, never a skip.
      (let ((xquery (find-symbol "EVALUATE-XQUERY" "CL-XML-VOCABULARIES/XQUERY"))
            (path (merge-pathnames "matches-matrix-schema.xsd" (uiop:temporary-directory))))
        (with-open-file (o path :direction :output :if-exists :supersede)
          (write-string *schema-text* o))
        (dolist (c *schema-cells*)
          (destructuring-bind (id query expected) c
            (let ((got (if (and xquery (fboundp xquery))
                           (handler-case
                               (funcall xquery
                                        (format nil "import schema default element namespace '' at '~a'; ~a"
                                                (cl-xml-vocabularies/fn::path-to-file-uri (namestring path)) query))
                             (error () :error))
                           :no-xquery-layer)))
              (if (equal got expected)
                  (incf pass)
                  (progn (incf fail) (sample id :want expected :got got))))))))
    (when verbose
      (format t "~&~%  ---- matches matrix (§2.5.5.2, live-probed) ----~%")
      (format t "  ~d cells~%" (length *cells*))
      (format t "  ~d pass, ~d fail~%" pass fail)
      (dolist (s (reverse samples)) (format t "    ~s~%" s)))
    (values pass fail)))

(defun report () (check :verbose t))
