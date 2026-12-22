;;;; qt3-driver.lisp — Driver for W3C QT3 Test Suite.
;;;;
;;;; Parses QT3TS test-set XML files and runs applicable test cases
;;;; against our function implementations. Since we don't have a full
;;;; XPath evaluator yet, we:
;;;;
;;;;   1. Parse the <test> expression to extract function name and arguments
;;;;   2. Resolve literal argument values (numbers, strings, empty sequence)
;;;;   3. Call our implementation directly
;;;;   4. Check result against <result> assertions
;;;;
;;;; Tests requiring a full XPath evaluator (context nodes, axis
;;;; navigation, complex expressions) are skipped with a count.

(in-package #:cl-xml-vocabularies/test)

;;; ===================================================================
;;; QT3 test-set parser (uses CXML/STP)
;;; ===================================================================

(defun value-to-string (v)
  "Convert an XPath value to its string representation for assertion
   checking.

   DELEGATES to the engine's to-xpath-string. That is not a shortcut:
   QT3 defines assert-string-value as the STRING VALUE of the result,
   i.e. fn:string() applied to it, so the engine's fn:string is the
   correct definition of this comparison rather than an independent
   re-implementation of it.

   This function used to be a third hand-written copy of the value
   renderer (alongside fn::to-xpath-string and eval::val-to-string),
   and it had drifted: with no QName arm, a QName result compared as
   the PRINTED STRUCT, so tests asserting \"ncname\" saw
   #S(XPATH-QNAME ...) and failed for a reason that had nothing to do
   with what they were testing. A renderer that only the harness
   maintains is a renderer nothing keeps honest.

   The fallback keeps the harness alive on any value fn:string cannot
   render — a harness that dies on an unexpected value reports
   nothing, which is worse than reporting a mismatch."
  (handler-case (cl-xml-vocabularies/fn::to-xpath-string v)
    (error () (format nil "~A" v))))

(defun case-value-rendering (value)
  "VALUE, a case's result (an XDM sequence, or a result document), as the
   text the gate's case register digests a wrong value from (harness
   CASE-VALUE-DIGEST; internal record of 2026-11-29): the adaptive output method's serialization
   (Serialization 3.1 section 10, which writes every kind of item — a
   string quoted, a number as a literal, a node as XML, a map or array as a
   constructor), the case's own parameters and base left out, so the
   rendering depends on the value alone. A value adaptive serialization
   refuses is rendered item by item: a node's kind and string value, an
   atomic value's class and string value."
  (handler-case (xq:serialize-query-result value '(("method" . "adaptive")) :static-base-uri nil)
    (error ()
      (with-output-to-string (s)
        (dolist (item (if (listp value) value (list value)))
          (let ((kind (handler-case (nav:node-type item) (error () nil))))
            (format s "~(~a~) ~a|"
                    (or kind (typecase item
                               (string "string")
                               (integer "integer")
                               (t (class-name (class-of item)))))
                    (value-to-string item))))))))

(defparameter *qt3-base-path*
  (corpus-cache:corpus-root :qt3tests))

(defparameter *qt3-namespace* "http://www.w3.org/2010/09/qt-fots-catalog")

(defun qt3-path (relative)
  (merge-pathnames relative *qt3-base-path*))

(defun parse-qt3-file (relative-path)
  "Parse a QT3 test-set XML file — through the scaffold reader since
   2026-08-19; the driver reads it through the navigator either way."
  (nav:parse-xml (pathname (qt3-path relative-path))))

(defun qt3-children (element local-name)
  "Find child elements with given local-name in QT3 namespace."
  (remove-if-not
   (lambda (child)
     (and (elt-p child)
          (string= (nav:local-name child) local-name)
          (string= (nav:namespace-uri child) *qt3-namespace*)))
   (nav:child-nodes element)))

(defun qt3-child (element local-name)
  "Find first child element with given local-name."
  (car (qt3-children element local-name)))

(defun qt3-attr (element attr-name)
  "Get attribute value."
  (attribute-value element attr-name))

(defparameter +engine-unicode-version+ cl-xml-vocabularies/text:+default-unicode-version+
  "The Unicode version the engine answers from when a case asks for none:
   the seam's default (src/unicode/unicode-database.lisp). Until 2026-10-22 it
   was the string \"15.0\" — SB-UNICODE's version, from which only case
   mapping still comes — and a unicode-version dependency was satisfied
   only when it named that string exactly, so every one skipped. The
   engine now ships tables per version (U2): a dependency naming a SHIPPED
   version is satisfied and the case runs at it (QT3-CASE-UNICODE-VERSION),
   one naming another is not applicable.")

(defvar *unicode-tier-2* nil
  "True in the OCCASIONAL Unicode tier (tools/unicode-tier2.lisp, U3), never
   in the default gate: the sets +UNICODE-VERSION-SETS+ marks expensive run
   at their version instead of skipping.")

(defparameter +unicode-version-sets+
  '(;; reclass.xsl compares each class against its 3.1/, 5.2/ and 6.0/
    ;; reference results and passes on any one: the newest, the 6.0 its
    ;; catalogue entry names. 120 cases over every code point, about 24 s:
    ;; in the gate since internal record of 2026-11-13 (David's decision of 2026-11-09), under its own
    ;; ceiling in *XSLT30-CEILING-SETS*.
    ("regex-classes" "6.0.0")
    ;; 1,460 cases counting matches over the whole code space, each
    ;; 14-47 s before 2026-10-22 (about 11 h for the set); 0.0-57 s, about
    ;; 80 min on the x86-64 Intel Mac, since internal record of 2026-11-13's hashed `. = $c'.
    ("unicode-90" "9.0.0" :expensive))
  "THE NAMED TABLE for the sets whose version is not one dependency per
   case (U2, 2026-10-22): SET-NAME, the version it runs at, and :EXPENSIVE
   when it runs only in the occasional tier (*UNICODE-TIER-2*). The XSLT 3.0
   and 4.0 drivers read it; QT3 and QT4 have no such set — every
   unicode-version dependency there is one case's.")

(defparameter +engine-xpath-version+ 31
  "The XPath version this engine implements, as an integer 10*major+
   minor. Used to decide whether a test-case's spec dependency
   applies to us at all.")

(defparameter +engine-xquery-version+ 31
  "The XQuery version this engine implements, as an integer 10*major+
   minor, read against a case's XQ spec tokens (QT3-SPEC-TOKEN-APPLIES-P)
   — 3.1, the version src/xquery reads and evaluates.")

(defparameter +engine-update-facility-version+ 30
  "The XQuery Update Facility version this engine builds, as an integer
   10*major+minor, read against a case's XQUF spec tokens
   (QT3-SPEC-TOKEN-APPLIES-P) — 3.0, the version
   cl-xml-vocabularies/xquery-update transcribes (src/xquery-update/
   grammar.lisp: `Transcribed from XQUF 3.0 Appendix A'). qt4tests states
   it in a spec dependency of its own (`Codes starting with \"XQUF\"
   indicate versions of the XQuery Update Facility … They are given in a
   separate dependency element, as the tokens in a list are alternatives',
   its dependency_meanings.xml): the 44 upd/ sets `XQUF10+' or `XQUF30+',
   one case `XQUF10' alone (internal record of 2026-11-15 D1). Whether the facility is LOADED
   is the `feature XQUpdate' dependency's question, not this one's.")

(defun qt3-spec-token-applies-p (token &optional (language "XP"))
  "Does one spec-dependency TOKEN of LANGUAGE (\"XP\", \"XQ\" or \"XQUF\")
   cover the version of that language this engine implements
   (+ENGINE-XPATH-VERSION+, +ENGINE-XQUERY-VERSION+,
   +ENGINE-UPDATE-FACILITY-VERSION+)? Tokens look like XP20, XP30+, XP31,
   XQ10+, XQUF10+ — a trailing + means `or later`. A token of another
   language never applies: QT3-SPEC-SATISFIED-P asks about XP tokens (the
   text route), QT3-CASE-APPLICABILITY about XQ tokens when a value has no
   XP token at all (2026-10-08; XQ tokens were never read, so an XQ10-only
   case ran as an XQuery case against a 3.1 processor), and about XQUF
   tokens, which qt4tests gives in a dependency of their own (internal record of 2026-11-15
   D1)."
  (let* ((plus (and (plusp (length token))
                    (char= (char token (1- (length token))) #\+)))
         (base (if plus (subseq token 0 (1- (length token))) token))
         (prefix (length language))
         (engine (cond ((string= language "XQUF") +engine-update-facility-version+)
                       ((string= language "XQ") +engine-xquery-version+)
                       (t +engine-xpath-version+))))
    (when (and (= (length base) (+ prefix 2)) (string= language base :end2 prefix))
      (let ((n (ignore-errors (parse-integer (subseq base prefix)))))
        (and n (if plus
                   (>= engine n)
                   (= engine n)))))))

(defun qt3-spec-satisfied-p (value)
  "Does a spec dependency VALUE (space-separated alternatives) admit
   this engine's version? A case marked `XP20 XQ10` asserts behaviour
   SPECIFIC to 2.0 — the versions later specs changed — so running it
   against a 3.1 engine measures nothing. Cases valid across versions
   are marked with a + form and still run."
  (some #'qt3-spec-token-applies-p
        (uiop:split-string value :separator " ")))

(defun qt3-xml-version-admits-p (value mode)
  "Does the xml-version dependency VALUE — space-separated alternatives,
   each a version optionally qualified by edition (\"1.0\", \"1.1\",
   \"1.0:4-\", \"1.0:5+\") — admit MODE, \"1.0\" (5th edition) or \"1.1\"?"
  (some (lambda (alt)
          (if (string= mode "1.1")
              (string= alt "1.1")
              (member alt '("1.0" "1.0:5+") :test #'string=)))
        (uiop:split-string value :separator " ")))

(defun qt3-case-xml-version (tc)
  "The XML version TC runs under — \"1.0\" or \"1.1\" — or NIL when no
   version this engine supports satisfies its xml-version dependencies.

   The engine supports BOTH (X11, 2026-10-15: the reader's version door,
   *XML-CHARACTER-VERSION* for the XPath/XQuery repertoire), so an
   xml-version dependency CHOOSES, the way a spec dependency chooses a
   route: the version that satisfies every one of the case's — a
   satisfied=\"true\" one admitting it, a satisfied=\"false\" one not —
   1.0 when both do (the 1.0 answer is the long-measured one), 1.1 when
   only it does, NIL for a case only an earlier edition satisfies
   (\"1.0:4-\")."
  (let ((deps (remove-if-not (lambda (d) (equal (qt3-attr d "type") "xml-version"))
                             (qt3-children tc "dependency"))))
    (find-if (lambda (mode)
               (every (lambda (d)
                        (let ((admits (qt3-xml-version-admits-p (or (qt3-attr d "value") "") mode)))
                          (if (equal (qt3-attr d "satisfied") "false") (not admits) admits)))
                      deps))
             '("1.0" "1.1"))))

(defun shipped-unicode-version (value)
  "VALUE (a catalogue's \"5.2\") as the version \"5.2.0\" the engine answers
   it from, the stock one or an installed pack; else NIL, and as a second
   value why: :UNICODE-PACK-ABSENT for an installable version whose pack is
   not installed on this host (internal record of 2026-12-08 slice 3: the in-repo sets left, the
   gate hosts build the packs), :UNICODE-VERSION for one not installable."
  (handler-case (cl-xml-vocabularies/text:canonical-unicode-version value)
    (cl-xml-vocabularies/text:unicode-pack-absent () (values nil :unicode-pack-absent))
    (cl-xml-vocabularies/text:unicode-version-refused () (values nil :unicode-version))))

(defun qt3-case-unicode-version (tc)
  "The Unicode version TC runs under (U2, 2026-10-22): the shipped version
   its satisfied unicode-version dependency names, else the engine's
   default. A dependency naming a version not shipped is QT3-UNMET-DEPENDENCY's,
   and the case never gets here."
  (or (loop for d in (qt3-children tc "dependency")
            thereis (and (equal (qt3-attr d "type") "unicode-version")
                         (not (equal (qt3-attr d "satisfied") "false"))
                         (shipped-unicode-version (or (qt3-attr d "value") ""))))
      +engine-unicode-version+))

(defun qt3-text (element)
  "Get text content of an element."
  (with-output-to-string (s)
    (dolist (child (nav:child-nodes element))
      (when (text-p child)
        (write-string (nav:string-value child) s)))))

;;; ===================================================================
;;; Expression parser (extract function calls from simple XPath exprs)
;;; ===================================================================

(defun parse-simple-function-call (expr)
  "Parse a simple function call like 'math:sqrt(2.0e0)' or 'fn:abs(-5)'.
   Returns (VALUES prefix local-name arg-strings) or NIL if too complex."
  (let* ((expr (string-trim '(#\Space #\Tab #\Newline) expr))
         ;; Match: optional-prefix:name(args)
         (paren-pos (position #\( expr))
         (last-paren (position #\) expr :from-end t)))
    (when (and paren-pos last-paren (> last-paren paren-pos))
      (let* ((fname (subseq expr 0 paren-pos))
             (args-str (subseq expr (1+ paren-pos) last-paren))
             (colon-pos (position #\: fname)))
        (if colon-pos
            (values (subseq fname 0 colon-pos)
                    (subseq fname (1+ colon-pos))
                    (split-args args-str))
            (values nil fname (split-args args-str)))))))

(defun split-args (args-str)
  "Split comma-separated argument strings, respecting nested parens and quotes."
  (let ((args '())
        (current (make-string-output-stream))
        (depth 0)
        (in-string nil))
    (loop for c across args-str
          do (cond
               ((and (char= c #\') (not in-string))
                (setf in-string t)
                (write-char c current))
               ((and (char= c #\') in-string)
                (setf in-string nil)
                (write-char c current))
               (in-string
                (write-char c current))
               ((char= c #\()
                (incf depth)
                (write-char c current))
               ((char= c #\))
                (decf depth)
                (write-char c current))
               ((and (char= c #\,) (zerop depth))
                (push (string-trim '(#\Space) (get-output-stream-string current))
                      args)
                (setf current (make-string-output-stream)))
               (t (write-char c current))))
    (let ((last (string-trim '(#\Space) (get-output-stream-string current))))
      (unless (string= last "")
        (push last args)))
    (nreverse args)))

;;; ===================================================================
;;; Argument value parser
;;; ===================================================================

(defun coerce-to-xs-type (value type-name)
  "Coerce a parsed value to match an xs:TYPE constructor: VALUE converted,
   or (values VALUE :UNKNOWN) for a type this table does not convert to. Until
   2026-10-28 such a type returned VALUE as parsed, so the assert-eq
   literal xs:gYear('9999') was the integer 9999, which no gYear result
   equals (QT4 highest-120, lowest-120; internal record of 2026-10-28 S7); PARSE-XPATH-LITERAL
   now leaves it to the evaluator."
  (cond
    ((string= type-name "float")
     (if (numberp value) (coerce value 'single-float) value))
    ((string= type-name "double")
     (if (numberp value) (coerce value 'double-float) value))
    ((string= type-name "decimal")
     (if (numberp value) (rationalize value) value))
    ((member type-name '("integer" "int" "long" "short"
                          "unsignedInt" "unsignedShort" "unsignedLong"
                          "byte" "unsignedByte") :test #'string=)
     (if (numberp value) (round value) value))
    ((string= type-name "boolean")
     (cond ((stringp value) (or (string= value "true") (string= value "1")))
           (t (not (null value)))))
    ((string= type-name "string")
     (if (stringp value) value (princ-to-string value)))
    (t (values value :unknown))))

(defun %xpath-string-literal-value (s)
  "The value of S when S is exactly one XPath string literal — delimited by
   ' or \" with that delimiter inside only doubled (XPath 3.1 [116]
   StringLiteral, EscapeQuot / EscapeApos), the doubling undone — else NIL."
  (when (and (> (length s) 1) (member (char s 0) '(#\' #\")) (char= (char s (1- (length s))) (char s 0)))
    (let ((q (char s 0)) (inner (subseq s 1 (1- (length s)))))
      (with-output-to-string (o)
        (loop with i = 0 while (< i (length inner))
              do (let ((c (char inner i)))
                   (cond ((char/= c q) (write-char c o) (incf i))
                         ((and (< (1+ i) (length inner)) (char= (char inner (1+ i)) q))
                          (write-char q o) (incf i 2))
                         (t (return-from %xpath-string-literal-value nil)))))))))

(defun parse-xpath-literal (s)
  "Parse an XPath literal value string into a CL value.
   Returns (VALUES value success-p)."
  (let ((s (string-trim '(#\Space) s)))
    (cond
      ;; Empty sequence
      ((string= s "()")
       (values nil t))
      ;; A string literal, 'foo' or "foo" — and ONLY one: XPath 3.1 [116]
      ;; StringLiteral admits its delimiter inside only DOUBLED
      ;; (EscapeQuot / EscapeApos). Judged by the first and last character
      ;; alone, `"<out>x"||char(13)||char(10)||"y</out>"' (QT4
      ;; serialize-xml-156, X40a 2026-10-16) read as one literal and the
      ;; expression was never evaluated: an expected value no result can
      ;; equal. An inner lone delimiter now leaves it to the evaluator.
      ((%xpath-string-literal-value s)
       (values (%xpath-string-literal-value s) t))
      ;; xs:TYPE('value') or xs:TYPE("value") — type constructors
      ((and (> (length s) 4)
            (search "xs:" s :end2 3)
            (position #\( s))
       (let* ((paren (position #\( s))
              (type-name (subseq s 3 paren))
              (inner (subseq s (1+ paren) (1- (length s))))
              (val (string-trim "'\"" inner)))
         (cond
           ;; hexBinary/base64Binary (binary-ordering, 2026-08-26): VAL
           ;; is the constructor's own lexical form ("88", "QQ=="), not
           ;; a nested literal to re-parse -- recursing through
           ;; PARSE-XPATH-LITERAL first (as the generic branch below
           ;; does for numeric/boolean types) reads a digit string like
           ;; "88" as the NUMBER 88 before COERCE-TO-XS-TYPE ever sees
           ;; it, so an assert-eq xs:hexBinary('88') compared a real
           ;; hex-binary struct against a bare integer and never
           ;; matched (hexBinary-lt-14).
           ((string= type-name "hexBinary")
            (let ((b (xt:parse-hex-binary val)))
              (if b (values b t) (values nil nil))))
           ((string= type-name "base64Binary")
            (let ((b (xt:parse-base64-binary val)))
              (if b (values b t) (values nil nil))))
           (t
            (multiple-value-bind (parsed ok) (parse-xpath-literal val)
              (multiple-value-bind (value unknown) (and ok (coerce-to-xs-type parsed type-name))
                (if (and ok (not (eq unknown :unknown)))
                    (values value t)
                    (values nil nil))))))))
      ;; Numeric (including NaN, INF, -INF) via xnum reader
      (t (let ((num (xn:parse-xnum s)))
           (if (xn:xnum-p num)
               (values num t)
               (values nil nil)))))))

;;; ===================================================================
;;; Assertion checker
;;; ===================================================================

(defvar *qt3-assertion-namespaces* '()
  "The namespaces the current case's environment declares — the catalogue's
   `<namespace prefix= uri=>' children of the environment the case names,
   declared by its test set or by the catalogue (RESOLVE-QT3-ENVIRONMENT) —
   as (PREFIX . URI) pairs. Bound per case by RUN-QT3-TEST-SET; read only
   through QT3-ASSERTION-NAMESPACE-BINDINGS. NIL outside a case run.")

(defun qt3-assertion-namespace-bindings (namespaces)
  "THE ASSERTION'S STATIC CONTEXT: the statically known namespaces every
   assertion of a case is evaluated with — the prefixes its environment
   declares (NAMESPACES, normally *QT3-ASSERTION-NAMESPACES*), in front of
   whatever is already in scope. The one door: CHECK-QT3-ASSERTION binds
   NAV:*STATIC-NAMESPACE-BINDINGS* to this around the whole assertion tree,
   and every expression an assertion carries (assert, assert-eq,
   assert-deep-eq, assert-permutation) and every SequenceType (assert-type)
   resolves its prefixes through that binding.

   QT3 catalog-schema.xsd, element `namespace': `When this element is
   present in an environment, queries using this environment must have a
   namespace binding in the static context that binds the specified prefix
   to the specified namespace URI.' An assertion is written against the
   same environment: json-to-xml-003 asserts
   `document-node(element(j:array))' under the environment json-ns, which
   declares j. XPath 3.1 §2.1.1 Static Context: `Statically known
   namespaces. This is a mapping from prefix to namespace URI that defines
   all the namespaces that are known during static processing of a given
   expression.' Until 2026-10-15 assertions were evaluated with none of
   them: 11 gated QT3 cases (fn/json-to-xml) and 31 QT4 cases skipped as
   `an assert could not be evaluated' (gap report 2026-10-15, D18, lead L1).

   The zero-length prefix — the environment's DEFAULT element namespace —
   is left out: it governs the query (QT3-DEFAULT-ELEMENT-NAMESPACE), and
   an assertion's unprefixed names (`$result/*/item') are the catalogue
   author's, written in no namespace."
  (append (remove "" namespaces :key #'car :test #'equal)
          nav:*static-namespace-bindings*))

(defvar *qt3-assertion-route* nil
  "The route of the case whose assertions CHECK-QT3-ASSERTION is checking:
   :XQUERY inside RUN-ONE-QT3-XQUERY-TEST (the band's route, the XQuery
   reader or the XQueryX translator), NIL — XPath — everywhere else. Read
   only by QT3-ASSERTION-EXPRESSION-VALUE. internal record of 2026-11-21 (decision of 2026-11-15(a)).")

(defun qt3-assertion-expression-value (text &rest keys)
  "THE ASSERTION'S LANGUAGE: the value of an assertion's expression TEXT
   (assert, assert-eq, assert-deep-eq, assert-permutation), KEYS passed to
   the evaluator (:environment). An assertion is written in the language of
   its test: qt4tests' XQuery-only cases write XQuery's direct constructors
   in one (upd/applyUpdates-030 `<a>AACC</a>, 1'), which XPath refuses as
   XPST0003 — QT3 catalog-schema.xsd says of a test only that it is `an
   XPath or XQuery expression', and of assert-deep-eq nothing more. So TEXT
   is read as XPath first, and only where XPath refuses its SYNTAX
   (XPST0003) and the case is on the XQuery route (*QT3-ASSERTION-ROUTE*)
   as XQuery: every verdict XPath reaches is kept, an XPath-route case's
   assertion stays XPath's, and any other error is the caller's, as
   before. Until internal record of 2026-11-21 (decision of 2026-11-15(a)) every assertion was XPath's,
   and the five such qt4tests cases were booked as the harness's
   (qt4-assertion-xquery-constructors). The refusal's code is read bare
   (internal record of 2026-11-26): a failure of the reader is raised here, never taken for a
   refusal that is not XPST0003."
  (handler-case (apply #'xeval:evaluate-xpath text keys)
    (error (e)
      (if (and (eq *qt3-assertion-route* :xquery)
               (equal (qt3-raised-code e) "XPST0003"))
          (apply #'xq:evaluate-xquery text keys)
          (error e)))))

(defun check-qt3-assertion (result result-element)
  "Check RESULT against QT3 assertion elements. Returns (VALUES pass-p description).
   Every assertion is evaluated in the case environment's statically known
   namespaces (QT3-ASSERTION-NAMESPACE-BINDINGS)."
  (let ((nav:*static-namespace-bindings*
          (qt3-assertion-namespace-bindings *qt3-assertion-namespaces*))
        (assertions (remove-if-not
                     (lambda (c) (elt-p c))
                     (nav:child-nodes result-element))))
    (if (null assertions)
        (values t "no assertions")
        ;; a serialization error an assertion met is the query's raise
        ;; (QT3-SERIALIZATION-ERROR-KIND-P): re-signalled for the raise path
        (multiple-value-bind (pass desc kind) (check-qt3-assertion-element result (car assertions))
          (if (qt3-serialization-error-kind-p kind)
              (error (cdr kind))
              (values pass desc kind))))))

(defun qt3-serialization-error-kind-p (kind)
  "Does KIND — the third value of CHECK-QT3-ASSERTION-ELEMENT — carry a
   serialization error, (:SERIALIZATION-ERROR . CONDITION)? A
   serialization assertion meets one when serializing the result raises
   (X6, X7): the PROCESSOR's raise, so it is the query's, judged by the
   raise path against the case's codes — except that in an any-of a
   sibling that holds still decides first. Reported rather than signalled
   so an any-of can let its siblings speak before it is re-signalled."
  (and (consp kind) (eq (car kind) :serialization-error)))

(defun unwrap-result (result)
  "Unwrap typed-values in a result for assertion checking.
   Handles single values and sequences.

   A lazy RANGE is its items. The engine answers `1 to 5' with one
   seq:xpath-range struct (materialising is the consumer's choice), and
   until 2026-10-04 this function passed it through whole, so every
   assertion saw the struct: `10 to 10' compared as the printed
   \"(10 to 10)\", assert-eq 3 got (3 to 3) — ~22 of op/to's 26 failures
   were this harness and not the engine. A range past the
   materialisation limit still signals XPDY0130 here, as it should."
  (cond ((seq:xpath-range-p result) (seq:materialize result))
        ((xt:typed-value-p result) (xt:tv-value result))
        ((and (consp result) (some #'seq:xpath-range-p result))
         (unwrap-result (cl-xml-vocabularies/fn::as-xpath-sequence result)))
        ((consp result) (mapcar #'unwrap-result result))
        (t result)))

(defun qt3-normalize-space (s)
  "fn:normalize-space semantics: trim, and squeeze internal
   whitespace runs to a single space."
  (let ((out (make-string-output-stream)) (pending nil) (started nil))
    (loop for ch across s
          do (if (member ch '(#\Space #\Tab #\Newline #\Return))
                 (when started (setf pending t))
                 (progn (when pending (write-char #\Space out) (setf pending nil))
                        (write-char ch out)
                        (setf started t))))
    (get-output-stream-string out)))

(defvar *qt3-current-set-file* nil
  "The test-set file of the case currently being checked, bound by
   `run-qt3-test-set` around each case. Read-only context for
   `check-qt3-assertion-element`'s expected-error census — not part
   of the evaluation environment.")

(defvar *qt3-current-case-name* nil
  "The `name` attribute of the test-case currently being checked,
   bound alongside `*qt3-current-set-file*`.")

(defvar *qt3-current-test-case* nil
  "The <test-case> element being run, bound per case by RUN-QT3-TEST-SET.
   Declared HERE, ahead of every function that reads or binds it: its
   defvar sat at the run loop until 2026-10-09, so a binding in an earlier
   function compiled LEXICAL and the readers never saw it
   (QT3-ASSERTION-CELL-HOLDS-P's case for QT3-CASE-SERIALIZATION-
   PARAMETERS, X6) — the defvar-order class the H0 arc met.")

(defvar *qt3-expected-error-log* nil
  "When bound to a one-element list (a mutable cell),
   `qt3-expected-error-outcome` pushes a plist
   `(:set file :case name :code error-code)` onto its CAR for each
   case whose FINAL verdict is `expected an error, got a value`.

   Recorded at the verdict, not at the assertion: an `<error>` inside
   an `any-of` may be reached and still not govern, because a sibling
   disjunct legitimately matched the value. Logging at the assertion
   would put those cases in the ledger as missing refusals when they
   are ordinary passes.

   A genuine raise is caught upstream in `run-one-qt3-test-v2` /
   `run-one-qt3-xquery-test` and scored `:pass` there, so every entry
   here is by construction a refusal the spec demands and the engine
   did not perform. NIL in ordinary runs — the check is one
   unbound-special test, no consing.")

(defun qt3-expected-error-p (kind)
  "Does KIND — the third value of `check-qt3-assertion-element` —
   mark an `expected an error, got a value` verdict? KIND is
   `(:expected-error . CODE)` in that case and NIL otherwise; the
   code rides along so the census can record what the corpus asked
   for without re-reading the XML."
  (and (consp kind) (eq (car kind) :expected-error)))

(defun qt3-expected-code (code)
  "An expected error CODE as QT3-RAISED-CODE renders a raised one: a code
   the catalogue writes as an EQName in the standard error namespace,
   `Q{http://www.w3.org/2005/xqt-errors}XPTY0004', is its local part — the
   same code by identity, as QT3-RAISED-CODE's own first arm reads a raise.
   Every other spelling is returned as written. One case in either corpus
   writes it so (QT4 bin/join.xml EXPath-binary-join-003, measured
   2026-10-23, intel-ex E2), and it could not pass while the comparison
   was by text."
  (let ((prefix "Q{http://www.w3.org/2005/xqt-errors}"))
    (if (and (> (length code) (length prefix)) (string= prefix code :end2 (length prefix)))
        (subseq code (length prefix))
        code)))

(defun qt3-node-error-satisfaction (e)
  "Can a single raise satisfy assertion node E, and with which codes?
   Returns (VALUES satisfiable-p codes wildcard-p). WILDCARD-P is T
   when a contributing `<error>` uses `code=\"*\"`, `code=\"other\"`,
   or omits `code` entirely (all three mean `any error is
   acceptable` per the QT3 catalog schema), in which case CODES
   should be ignored by a caller checking a raised code for a match.

   The ONE place that knows how `error` / `any-of` / `all-of`
   combine. `qt3-result-admits-error-p` and `qt3-collect-error-codes`
   both call this over `result-elem`'s children rather than each
   re-deriving the walk — two independent hand-written mirrors of
   the same tree is exactly how the first draft of the codes walk
   went wrong (task_b55fa495, 2026-08-25): it started its descent one
   level too deep, at RESULT-ELEM itself rather than its children,
   and silently reported \"expected: nothing\" for every plain
   top-level `<error>` case in the corpus — 1,093 false positives
   before the mismatch it CLAIMED to measure was ever real. One
   traversal, walked from the same starting point by both questions,
   cannot drift that way again.

   Satisfiability is COMPOSITIONAL, not a flat descent: `error` is
   satisfied by a raise; `any-of` by any disjunct so satisfied;
   `all-of` only if EVERY conjunct is — a raise produces no value, so
   `all-of(assert-count, error)` is not satisfied by one, and a flat
   contains-an-error-anywhere walk (an EARLIER draft of
   `qt3-result-admits-error-p` itself) would wrongly satisfy it. No
   such conjunction exists in the corpus today (measured); the shape
   is handled because the rule is cheap to state correctly, not
   because a case demands it. ALL-OF's CODES contribution is a
   union of its conjuncts' codes, not the intersection a single raise
   would actually need to satisfy every conjunct with one code — an
   over-approximation that is exact today because that branch is
   unreached, same reasoning as the satisfiability rule above."
  (if (not (elt-p e))
      (values nil nil nil)
      (let ((tag (nav:local-name e)))
        (cond
          ;; assert-serialization-error too: serializing the result is the
          ;; processor's work, and its raise is the query's (X7, 2026-10-09;
          ;; the XSLT30 driver's EXPECTED-ERROR-CODES reads it the same way)
          ((or (string= tag "error") (string= tag "assert-serialization-error"))
           (let ((code (qt3-attr e "code")))
             (if (or (null code) (string= code "*") (string= code "other"))
                 (values t nil t)
                 (values t (list (qt3-expected-code code)) nil))))
          ((string= tag "any-of")
           (let ((sat nil) (codes nil) (wildcard nil))
             (dolist (c (nav:child-nodes e))
               (multiple-value-bind (s cs w) (qt3-node-error-satisfaction c)
                 (when s
                   (setf sat t)
                   (setf codes (union codes cs :test #'string=))
                   (when w (setf wildcard t)))))
             (values sat codes wildcard)))
          ((string= tag "all-of")
           (let ((kids (remove-if-not #'elt-p (nav:child-nodes e))))
             (if (null kids)
                 (values nil nil nil)
                 (let ((all-sat t) (codes nil) (wildcard nil))
                   (dolist (c kids)
                     (multiple-value-bind (s cs w) (qt3-node-error-satisfaction c)
                       (unless s (setf all-sat nil))
                       (setf codes (union codes cs :test #'string=))
                       (when w (setf wildcard t))))
                   (values all-sat codes wildcard)))))
          (t (values nil nil nil))))))

(defun qt3-result-admits-error-p (result-elem)
  "Can RESULT-ELEM's assertion tree be SATISFIED by a raise? The
   raise handlers ask this to decide whether a signalled condition is
   what the case wanted. See `qt3-node-error-satisfaction` for the
   combining rule."
  (and result-elem
       (some (lambda (c) (nth-value 0 (qt3-node-error-satisfaction c)))
             (nav:child-nodes result-elem))
       t))

(defvar *qt3-assert-type-log* nil
  "Census cell for the assert-type ledger, the third of the three and
   the one whose absence let 34 defects hide: QT3-ASSERT-TYPE-OUTCOME
   pushes `(:set file :case name)` onto its CAR for each case whose
   assert-type failure REACHED A VERDICT — declared or not, exactly as
   its two siblings (*QT3-EXPECTED-ERROR-LOG* above,
   *QT3-CODE-MISMATCH-LOG* below) record theirs. An any-of case saved
   by a sibling disjunct never reaches the verdict and is correctly
   not recorded.

   Recorded whether or not declared, because the point is the
   BIDIRECTIONAL ratchet: undeclared entries are already hard
   failures, while STALE declarations (a case that has started
   passing) are invisible without a census. Until this cell existed
   *QT3-KNOWN-ASSERT-TYPE-FAILURES* ratcheted one way only, and a
   fixed assert-type would have kept its declaration silently —
   the ledger claiming coverage it no longer had.")

(defvar *qt3-assert-log* nil
  "Census cell for the fourth ledger, *QT3-KNOWN-ASSERT-FAILURES*: the
   cases whose plain `assert' (an XPath expression over $result) evaluated
   FALSE and reached a verdict, as `(:set file :case name)' on its CAR —
   QT3-ASSERT-OUTCOME pushes, exactly as its three siblings do.")

(defvar *qt3-code-mismatch-log* nil
  "Census cell for the RAISE path's sibling gap to
   *QT3-EXPECTED-ERROR-LOG*: `qt3-raise-path-outcome` pushes
   `(:set file :case name :expected codes :raised code)` onto its CAR
   whenever a case raises *an* error whose code does not match any
   code the corpus declared acceptable — recorded whether or not the
   mismatch is declared in `*qt3-known-code-mismatch-skips*`, so a
   bound log always reflects the FULL current set, which is what
   `run-qt3-ratchet-report` needs to audit the ledger for staleness.
   NIL in ordinary runs.")

(defun qt3-collect-error-codes (result-elem)
  "The set of raw `code` attribute values a raise could satisfy
   anywhere in RESULT-ELEM's assertion tree. Returns (VALUES codes
   wildcard-p) — see `qt3-node-error-satisfaction`, which this
   applies over RESULT-ELEM's children exactly as
   `qt3-result-admits-error-p` does, by construction."
  (let ((codes nil) (wildcard nil))
    (when result-elem
      (dolist (c (nav:child-nodes result-elem))
        (multiple-value-bind (s cs w) (qt3-node-error-satisfaction c)
          (when s
            (setf codes (union codes cs :test #'string=))
            (when w (setf wildcard t))))))
    (values codes wildcard)))

(defun qt3-raised-code (condition)
  "The bare W3C code CONDITION carries (e.g. \"XPTY0004\"), for
   comparison against a QT3 `code` attribute — which is always bare,
   never `err:`-prefixed. Delegates to `xslt:error-code-qname`, the
   SAME extractor `xsl:try`/`xsl:catch` uses in production: it
   already unifies the three condition families this engine raises
   through (the typed `xpath-fn-error` family's string SPEC-CODE, the
   `xpath-evaluation-error` family's keyword-or-string CODE slot, and
   a message-scrape fallback for untyped legacy raises), so this
   function does not re-derive extraction — reinventing it here would
   be exactly the second copy `value-to-string`'s own docstring warns
   a harness-only renderer drifts from.

   A code is rendered BY ITS EXPANDED NAME, as the catalogue writes a
   `code': the local part when it is in the standard error namespace,
   else the EQName `Q{uri}local' (`Q{}local' in no namespace). Until
   2026-10-09 an fn:error code outside that namespace was rendered by its
   LEXICAL form, prefix included, so `fn:error(fn:QName(\"http://www.
   example.com/\", \"example:EXER3141\"))' raised `example:EXER3141' where the
   case asks for `Q{http://www.example.com/}EXER3141' (QT3
   try-catch-fn-error-1), and `QName(\"\",\"USER9999\")' raised `USER9999'
   for `Q{}USER9999' (fn-parse-json-943) — Q2.

   The rendering lives in the engine since internal record of 2026-11-25 (decision of 2026-11-25), moved
   token for token as XSLT:ERROR-CODE-NAME, so tools/pul-wire.lisp reads the
   same answer in an image without this package."
  (xslt:error-code-name condition))

(defun qt3-raised-code-or (condition fallback)
  "QT3-RAISED-CODE's code for a CONDITION that carries one, one value; for a
   condition that carries none, FALLBACK and T — the MARK its caller writes
   where its consumer reads the answer (internal record of 2026-11-26, decision of 2026-11-26).

   Whether a condition carries a code is the ENGINE's judgment, read once:
   XSLT:ERROR-CODE-QNAME with FALLBACK NIL, which answers NIL where channel
   4 would invent err:XTDE0000 / err:XPDY0000 (internal record of 2026-11-26 F2; the engine's
   own bounded scrape, channel 3, counts as a code). Both readers are called
   bare, so a failure of either — unbound, a bug — is raised at the call,
   never answered by FALLBACK as though the condition had named nothing:
   until internal record of 2026-11-26 the tools and tests that read a code with a fallback
   read it inside IGNORE-ERRORS, and since QT3-RAISED-CODE answers a string
   for every condition, their fallback was reached ONLY by such a failure,
   silently (the record's S1 cells)."
  (if (xslt:error-code-qname condition nil)
      (qt3-raised-code condition)
      (values fallback t)))

(defparameter *qt3-known-code-mismatch-skips*
  '(
    ;; fn/exactly-one (3) and fn/one-or-more (5) RETIRED 2026-09-15:
    ;; the raises carry FORG0005 / FORG0004 now (sx-streamability-
    ;; regression, edit 5 — sf-one-or-more's xsl:catch found them
    ;; uncoded); the gate said "now matching — remove".
    ;; ADDED 2026-08-31 by the absent-context-item census. These seven
    ;; ask for a STATIC error and this engine has never implemented the
    ;; check: measured on 00dcc2e each answered NIL — no error at all —
    ;; which is why they sat in the expected-error ledger. Now the
    ;; absent focus is refused they at least REFUSE, with the wrong
    ;; (dynamic) code, so the accurate declaration is a code mismatch.
    ;;
    ;; The ordering itself is correct: XPath 3.1 §2.3.2 says "The
    ;; dynamic evaluation phase can occur only if no errors were
    ;; detected during the static analysis phase", so EVAL-PATH defers
    ;; XPDY0002 until after the step fold has resolved every name test
    ;; — which restores the FIFTEEN sibling cases whose XPST0081 the
    ;; fold does raise. These seven are the residue: their checks
    ;; (unknown schema component, unknown kind test, unknown function)
    ;; are per-NODE match predicates rather than step-time resolution,
    ;; so an empty node set never reaches them. Fixing that is a
    ;; static-analysis-phase job, not an absent-focus one.
    ;; K2-NameTest-37 / -38 RETIRED 2026-10-09 (Q1): the static analysis
    ;; phase asks a SchemaElementTest's / SchemaAttributeTest's name of the
    ;; in-scope declarations (EVAL::SCHEMA-DECLARATION-IN-SCOPE-P, XPST0008).
    ;; K2-NodeTest-10 (`document(*)' is XPST0017) RETIRED 2026-10-07: the
    ;; XSLT-defined functions are not in plain XPath's static context
    ;; (EVAL::*XSLT-FUNCTIONS-VISIBLE*, narrative qt3-frontier-2026-10).
    ;; K2-NodeTest-16 / -18 (XPST0003) RETIRED 2026-10-08 (M3): parse-xpath's
    ;; DocumentTest admits only an ElementTest or a SchemaElementTest (XPath
    ;; 3.1 A.1 EBNF), as the XQuery reader's always did. K2-NodeTest-19 / -20
    ;; RETIRED 2026-10-09 (Q1) with K2-NameTest-37 / -38: the static analysis
    ;; phase (EVAL::REQUIRE-RESOLVABLE-NAMES).
    ;; fn/zero-or-one (2) RETIRED 2026-09-15: the raise carries FORG0003.
    ;; map-for-each-007, map-keys-007, map-size-007 and
    ;; MapConstructor-036..041 (nine, XQDY0137 raised uncoded) RETIRED
    ;; 2026-09-16: EVAL-MAP-CTOR's duplicate-key raise carries the code
    ;; (narrative/hof-maps-drain).
    ;; FOAR0001_5 RETIRED 2026-10-04: %IDIV-VALUES unboxes a decimal
    ;; operand, so its zero divisor raises FOAR0001 rather than a CL
    ;; type-error coded XPTY0004 (narrative engine-gaps-2026-10, arc D).
    ;; RETIRED 2026-08-28 by the cast-error-code census: FOCA0002_1
    ;; (`xs:float('INF') cast as xs:integer`) now raises FOCA0002, the
    ;; code F&O §19.1.2.4 assigns. It was the ONLY entry in this ledger
    ;; whose RAISED code was FORG0001, which is how 93 sibling failures
    ;; in prod/CastExpr.xml stayed undeclared: one declaration, in a
    ;; different set, for a mechanism with 94 instances.
    ;; misc/CombinedErrorCodes FORG0003 / FORG0004 / FORG0005 RETIRED
    ;; 2026-09-15 with the three raises above. FORG0009 RETIRED
    ;; 2026-09-28: fn:resolve-uri refuses a relative-path $base.
    ;; `?1.0' — a KeySpecifier is NCName | IntegerLiteral | ParenthesizedExpr
    ;; | "*", so a decimal there is a SYNTAX error (XPST0003). The parser
    ;; admits it; since the integral-decimal census (2026-10-04) the lookup
    ;; then refuses the decimal key DYNAMICALLY, XPTY0004 — refused, wrong
    ;; code, wrong phase. Moved here from the expected-error ledger.
    ;; XPTY0004_04 RETIRED 2026-10-04: `(1, 2) cast as xs:integer' — the
    ;; cast-as cardinality refusal carries XPTY0004 (arc C).
    ;; K-DayTimeDurationDivide-4, cbcl-divide-dayTimeDuration-001,
    ;; K-YearMonthDurationDivide-4, cbcl-divide-yearMonthDuration-001
    ;; (FODT0002 expected, FOAR0001 raised) RETIRED 2026-10-08 (N2): a
    ;; duration divided by an exact zero is op:divide-*Duration, whose
    ;; zero divisor overflows (F&O 3.1 §8.4.4) — EXACT-DIVISION-P no
    ;; longer claims a duration dividend for numeric division.
    ;; followingsibling-1, following-1, preceding-sibling-1, preceding-1
    ;; (XPTY0019 vs XPTY0020) RETIRED 2026-10-05: the path operator's
    ;; E1 is refused XPTY0019 when it holds a non-node (EVAL-PATH's
    ;; %REFUSE-NON-NODE-E1); all four now answer the expected code.
    ;; K-ForExprWithout-27/-30/-33 (XPST0081 expected, XPST0008 raised)
    ;; RETIRED 2026-10-09: a variable reference's unbound prefix is
    ;; XPST0081 (EVAL::REFUSE-UNBOUND-VARIABLE-PREFIX, the V2 module-import
    ;; item); the gate said "now matching — remove".
    ;; K-FunctionProlog-63 RETIRED 2026-10-09 (Q2): an XQuery-only set's
    ;; case run through the XPath route is asked in XQuery's static context
    ;; (QT3-XPATH-ROUTE-NAMESPACES), where `local' is predeclared — XPST0017.
    ;; K-NameTest-4/5/6 RETIRED 2026-09-28: `nametest : nametest' (spaced,
    ;; either side) is XPST0003 — a QName's parts are adjacent, and the
    ;; lexer no longer joins them across whitespace (it answered XPST0081,
    ;; an unbound prefix `nametest').
    ;; named-function-ref-reserved-function-names-001..006, -008..014,
    ;; -017, -018 (XPST0003 expected, XPDY0000 raised) RETIRED 2026-10-08:
    ;; an unprefixed reserved name before `#' is a token no rule consumes
    ;; in parse-xpath (+XPATH-RESERVED-FUNCTION-NAMES+, XPath 3.1 §A.3), so
    ;; `element#0' is the syntax error the reader already raised.
    ;; K2-NodeTest-28 (`<e/>/(/)//f') RETIRED 2026-10-08: a parenthesised
    ;; `/' as the RIGHT operand of `/' stays one step (PARSER:PATH-FORM), so
    ;; its root is taken per context node and raises XPDY0050.
    ;; try-catch-fn-error-1 RETIRED 2026-10-09 (Q2): a raised code outside
    ;; the error namespace is rendered by its expanded name, the EQName the
    ;; catalogue writes (QT3-RAISED-CODE).
    ;; K2-VersionProlog-4 (`encoding :localName') RETIRED 2026-09-28, the same.
    )
  "Cases whose raise SATISFIES the corpus's assertion tree (an error
   was expected, one was raised) but whose SPECIFIC code does not
   match what the corpus declared — measured 2026-08-25
   (task_b55fa495) via `run-qt3-ratchet-report`. Sibling to
   `*qt3-known-expected-error-skips*`: that ledger is `expected an
   error, got a VALUE`; this one is `expected error X, RAISED error
   Y`. Both are invisible to the gate by the same construction task_
   cc6f6ace found — the corpus's own `<error code=.../>` never checks
   WHICH code satisfied it — until this ratchet.

   Originally 130 (SET CASE EXPECTED RAISED) 4-tuples across 43 sets.
   **87 across 32 sets since task_8c75f7f5 (2026-08-25, same day):**
   of the 130, 43 were RAW CL RUNTIME CRASHES, not code-precision
   gaps — measured by condition CLASS rather than by the code string
   `error-code-qname` degraded each one to (a write-up one commit
   earlier got the class breakdown wrong by eyeballing a sorted
   table instead of summing it; this count is derived, not narrated):
   14 TYPE-ERROR + 9 INVALID-ARRAY-INDEX-ERROR + 7 UNDEFINED-FUNCTION
   + 7 SIMPLE-PROGRAM-ERROR + 6 BOUNDING-INDICES-BAD-ERROR, spanning
   four independent gaps, each fixed at its RAISE site rather than by
   a blanket `handler-case` (which would have converted genuine bugs
   into plausible-looking XPath errors and destroyed the diagnostic):

     - **array module had ZERO bounds/type checking** (`src/array/
       functions.lisp`) — `array:get`/`put`/`head`/`tail`/
       `insert-before`/`subarray` called `AREF`/`SUBSEQ` directly on
       an unchecked `$position`/`$length`, so an out-of-range QT3
       case (F&O's own err:FOAY0001/FOAY0002) surfaced as a raw
       TYPE-ERROR or BOUNDING-INDICES-BAD-ERROR instead. Fixed with
       three shared guards (`%require-array`, `%require-single-
       integer`, `%require-array-bounds`) mirroring the file's own
       `coerce-to-xpath-function` chokepoint idiom. 21 entries.
     - **map:contains/map:get called `gethash` on an unvalidated
       first argument** (`src/map/functions.lisp`) — a sequence of
       strings, an empty sequence, or a function item all reached
       `gethash` directly and raised TYPE-ERROR (M is not a hash
       table) instead of err:XPTY0004. One guard, `%require-map`.
       8 entries.
     - **HOFs never checked a function ITEM's own arity against what
       they were about to call it with** (`coerce-to-xpath-function`,
       `src/fn/sequences.lisp`) — `for-each(seq, starts-with#2)`
       reached `(funcall f x)` with the 2-arg `starts-with#2` and
       raised a raw SB-INT:SIMPLE-PROGRAM-ERROR. F&O types every
       HOF's function parameter with a FIXED arity, so a mismatch is
       err:XPTY0004, not a Lisp-level funcall crash. Fixed with an
       optional EXPECTED-ARITY parameter on the ONE chokepoint every
       caller already routes through; a map or array used AS the
       function item is checked too, at its well-defined implicit
       XPath 3.1 arity of 1. 7 entries — but THIRTEEN call sites,
       not the five the corpus exercises: a review pass probed the
       siblings and found `fn:fold-left`/`fn:fold-right`/
       `array:fold-left`/`array:fold-right`/`map:for-each` still
       raw-crashing on the identical defect, and a SECOND review
       pass found `fn:filter`/`fn:sort`/`array:sort` — recorded as
       \"already correct by another path\" — correct only by
       coincidence: the first probes used integer items, so the
       callee's own xs:string? parameter conversion raised XPTY0004
       before the missing arity check mattered. Type-compatible
       items crashed raw, and a variadic-native key (`concat#3`)
       silently returned a garbage-keyed VALUE. No QT3 case covers
       any of the eight late sites.
     - **fn:uri-collection had NO function bound at all**
       (`src/fn/uri-schemes.lisp`) — every call, right- or
       wrong-arity alike, raised a raw SB-KERNEL:UNDEFINED-FUNCTION.
       Implemented (mirroring the existing `fn:collection`), raising
       err:FODC0002 for the unconfigured default collection rather
       than `fn:collection`'s own silent `NIL` — a second,
       undemonstrated defect in the sibling function this fix does
       not reach into. 7 entries.

   That is the same escape class b75ecf4/ed61cd9 treated as a
   serious defect when it found ONE instance (`fn:avg((true()))`
   reaching `cl:/`); 43 more were invisible until something compared
   raised codes against expected ones. Each of the 43 was verified
   individually — a direct probe confirming the SPECIFIC expected
   code (not merely `some` error) for every case, plus happy-path
   probes confirming no regression — and the full-corpus stale audit
   independently confirmed exactly 43 code-mismatch entries went
   stale with 0 new undeclared entries anywhere.

   The remaining ~20 entries here ARE the code-precision gap the
   ledger's name suggests — one TYPED code raised where another was
   expected (`XPTY0020` for `XPTY0019`, `XPST0081` for `XPST0003`).

   `prod/TryCatchExpr.xml try-catch-fn-error-1` is spot-checked and
   real, not a representation artifact: `fn:error(fn:QName(uri,
   \"example:EXER3141\"))` should surface as Clark notation
   `Q{uri}EXER3141` (what the corpus declares) and our engine's
   fn:error/QName channel instead surfaces the PREFIX:LOCAL lexical
   form — a defect in how `error-code-qname`'s channel 0 renders a
   user error code, not in the raise itself. Left unfixed — outside
   task_8c75f7f5's raw-crash scope.

   EXPECTED may be several codes joined by a comma when the corpus
   declares more than one (only a plain top-level list here — no
   `all-of`/`any-of` case reaches this ledger, per
   `qt3-node-error-satisfaction`'s own zero-count for that shape).
   All four are the lookup key (internal record of 2026-11-29, decision of 2026-11-29):
   `qt3-code-mismatch-known-p' declares a mismatch only when EXPECTED and
   RAISED are the raise's own, so a declared case whose raised code moves
   again is an undeclared mismatch, red, and its entry stale, until it is
   re-declared. Until then SET and CASE alone were the key and EXPECTED and
   RAISED informational: a declared case could raise anything (internal record of 2026-11-29
   S1, plant (e)).

   Diagnosing or fixing any remaining entry is future work; this
   ledger only records that the gap exists and where. Regenerate the
   same way as `*qt3-known-expected-error-skips*`.")

(defun qt3-code-mismatch-known-p (set-file case-name expected raised)
  "Is (SET-FILE . CASE-NAME), EXPECTED (the codes the catalogue lists)
   answered by RAISED, a currently-declared code mismatch? An entry of
   `*qt3-known-code-mismatch-skips*' declares one only when its EXPECTED
   (the codes joined by commas) and its RAISED are this raise's: a raised
   code that moves again is an undeclared mismatch, red, until re-declared
   (internal record of 2026-11-29, decision of 2026-11-29; until then the lookup was SET and CASE only,
   and a declared case could raise anything)."
  (find-if (lambda (e) (and (string= (first e) set-file)
                            (string= (second e) case-name)
                            (equal (third e) (format nil "~{~a~^,~}" expected))
                            (equal (fourth e) raised)))
           *qt3-known-code-mismatch-skips*))

(defparameter +qt-accepted-answers+
  (let ((several "spec:xquery-40#id-kinds-of-errors “Kinds of Errors” (XQuery 3.1 §2.3.1 the same): `If more than one error is present, or if an error condition comes within the scope of more than one error defined in this specification, then any non-empty subset of these errors may be reported.'")
        (limit "spec:xpath-40#id-kinds-of-errors “Kinds of Errors”: `an implementation may raise a dynamic error for a reason beyond the scope of this specification. For example, limitations may exist on the maximum numbers or sizes of various objects. An error must be raised if such a limitation is exceeded [err:XPDY0130].' The limits are documented in docs/performance.md, `Limits on sequences'")
        (location "spec:xquery-40#id-try-catch “Try/Catch Expressions”: $err:module is `The URI (or system ID) of the module containing the expression where the error occurred, or the empty sequence if the information is not available', $err:line-number `The line number within the module where the error occurred, or the empty sequence if the information is not available'; this engine carries no source position into a dynamic error"))
    `(;; T043 (internal record of 2026-12-09 inventory; T086 and Q064 merged into it)
      ("prod/InstanceofExpr.xml" "instanceof117" :raised "XPST0017" "T043"
       ,(concatenate 'string several " — s:gYearMonth names no function (XPST0017) and s:restrictedUnion is XPST0051; QT3 and QT4 alike"))
      ("misc/CombinedErrorCodes.xml" "XPTY0019_3" :raised "XPTY0018" "T043"
       ,(concatenate 'string several " — the inner step returns a node and a non-node, which XQuery 3.1 §3.3.1.1 makes XPTY0018 (QT3)"))
      ("misc/CombinedErrorCodes.xml" "XPTY0019_3a" :raised "XPTY0018" "T043"
       ,(concatenate 'string several " — spec:xpath-40#id-path-operator “Path Operator (/)”: `If the multiple evaluations of E2 return at least one GNode and at least one non-GNode, a type error is raised [err:XPTY0018]' (QT4)"))
      ;; T028 (T067 and Q058 merged into it): the range materialization limit
      ;; (SEQ:*MATERIALIZE-LIMIT*, 10,000,000 items) and fn:generate's
      ;; (+GENERATE-ITEM-LIMIT+, +GENERATE-BYTE-LIMIT+)
      ,@(loop for (set case) in '(("fn/fold-left.xml" "fold-left-022") ("fn/fold-left.xml" "fold-left-023")
                                  ("fn/fold-right.xml" "fold-right-022") ("fn/fold-right.xml" "fold-right-023")
                                  ("fn/drop-while.xml" "drop-while-014")
                                  ("fn/generate.xml" "generate-02") ("fn/generate.xml" "generate-03")
                                  ("fn/generate.xml" "generate-13") ("fn/generate.xml" "generate-14")
                                  ("fn/generate.xml" "generate-15") ("fn/generate.xml" "generate-16"))
              collect (list set case :raised "XPDY0130" "T028" limit))
      ;; T038 (Q062): the engine's root collation for UCA lang=se, fallback=yes
      ("prod/GroupByClause.xml" "group-025" :value
       "[[\"AORTA\"],[\"AORTÄ\"],[\"Aorta\"],[\"aortA\"],[\"aorta\"],[\"ÄORTA\"],[\"äorta\"]]
[[\"AORTA\",\"AORTÄ\",\"Aorta\",\"aortA\",\"aorta\",\"ÄORTA\",\"äorta\"]]
[[\"AORTA\",\"Aorta\",\"aortA\",\"aorta\"],[\"AORTÄ\"],[\"ÄORTA\"],[\"äorta\"]]"
       "T038"
       "spec:fn-40#uca-collations “The Unicode Collation Algorithm”: `If the fallback parameter is omitted or takes the value yes, and if the collation URI is well-formed according to the rules in this section, then the implementation must accept the collation URI, and should use the available collation that most closely reflects the user’s intentions' — this engine has the root collation, where ä and a are equal at primary strength, so the second grouping is one group; the case's own note: `because the collation specifies fallback=yes, other results may be acceptable'")
      ;; T039 (Q063)
      ("prod/TryCatchExpr.xml" "try-catch-map2" :value "" "T039" ,location)
      ("prod/TryCatchExpr.xml" "try-catch-map3" :value
       "<?xml version=\"1.0\" encoding=\"UTF-8\"?><out>#</out>" "T039" ,location)))
  "W3C QT cases whose expected answer is not this engine's, and whose
   ENGINE answer the text allows: ACCEPTED ANSWERS, each (SET CASE KIND
   ANSWER ROW ANCHOR). internal record of 2026-12-10 (decision of 2026-12-09, David: \"Yes, accept
   them\"; internal record of 2026-12-09, `Allowed alternatives: one rule', adopted by decision of 2026-12-09: `A case passes
   when its expected answer is one the project records as conforming … A
   booking is only for an expected answer the project holds does not
   conform'). Until then each was a booked failure (+ANY-OF-SEVERAL-
   ERRORS-BOOKINGS+, +QT4-MATERIALIZATION-LIMIT-BOOKINGS+ and the generate
   and drop-while hand rows, +UCA-TAILORING-FALLBACK-BOOKINGS+,
   +ERR-LOCATION-NOT-AVAILABLE-BOOKINGS+, *QT3-XQUERY-BAND-BOOKED*).

   The XSLT driver's *XSLT30-MEMBERSHIP-VERDICTS* is the pattern: named,
   never blanket; each row carries its evidence; the pass is reported apart
   from a plain one (`+  CASE (accepted answer, ROW)'). And it is EXACT: a
   case passes only when the engine gives ANSWER — KIND :RAISED, the
   raised code by its expanded name (QT3-RAISED-CODE); KIND :VALUE, the
   value's adaptive rendering (CASE-VALUE-RENDERING, the text the case
   register digests). Any other answer is judged as before, so a moved
   answer is red. ROW is the internal record of 2026-12-09 inventory row; ANCHOR the text that
   allows the answer, quoted through spec-queries (internal record of 2026-12-10).")

(defun qt3-accepted-answer-outcome (name verbose marker kind answer)
  "The verdict for the case being judged when +QT-ACCEPTED-ANSWERS+ accepts
   its answer: :PASS, else NIL (the caller judges as before). KIND :RAISED
   with ANSWER the raised code; KIND :VALUE with ANSWER a function of no
   arguments answering the value's rendering, called only when the case has
   a :VALUE row. A raise accepted is recorded with its code
   (NOTE-CASE-PASS-CODE), as a declared code mismatch is."
  (let ((row (find-if (lambda (e) (and (string= (first e) *qt3-current-set-file*)
                                       (string= (second e) *qt3-current-case-name*)
                                       (eq (third e) kind)))
                      +qt-accepted-answers+)))
    (when (and row (equal (fourth row) (if (functionp answer) (funcall answer) answer)))
      (when (eq kind :raised) (note-case-pass-code))
      (when verbose
        (format t "  +  ~A~A (accepted answer, ~A)~%" name marker (fifth row)))
      :pass)))

(defun qt3-raise-path-outcome (name verbose result-elem condition &optional (marker ""))
  "Decide the outcome for a case whose raise SATISFIES its assertion
   tree (`qt3-result-admits-error-p` was already true). Three cases:

     - The raised code matches something the corpus declared, or the
       corpus accepts any code (wildcard) — :PASS, as always.
     - The raised code does NOT match, but the mismatch is DECLARED
       in `*qt3-known-code-mismatch-skips*` — still :PASS. Demoting
       every currently-green declared case to failing on the day this
       ratchet lands would not reflect any code change; the ledger makes the
       gap VISIBLE and trackable without making the gate red for
       something nobody just broke.
     - Undeclared mismatch — a hard :FAIL, named here so a regression
       shows up in the ordinary suite output without needing
       `verbose`. This is the ratchet: a NEW code mismatch (a
       refactor that starts raising the wrong specific error) is
       caught immediately; only entries already on the ledger are
       grandfathered.

   Also the census point for *QT3-CODE-MISMATCH-LOG*, written
   whenever a mismatch is detected — declared or not — so
   `run-qt3-ratchet-report` can audit the ledger for staleness the
   same way it audits `*qt3-known-expected-error-skips*`."
  (multiple-value-bind (expected wildcard) (qt3-collect-error-codes result-elem)
    (if wildcard
        ;; any code passes, so the code is recorded with the pass: a
        ;; move of it is the case register's to see (internal record of 2026-11-29)
        (progn (note-case-pass-code)
               (when verbose (format t "  +  ~A~A (expected error)~%" name marker))
               :pass)
        (let* ((raised (qt3-raised-code condition))
               ;; an accepted answer (+QT-ACCEPTED-ANSWERS+, internal record of 2026-12-10) is a
               ;; pass, judged before the mismatch ledger sees the raise
               (accepted (and (not (member raised expected :test #'string=))
                              (qt3-accepted-answer-outcome name verbose marker :raised raised))))
          (if (or accepted (member raised expected :test #'string=))
              ;; …and so is one of several codes the catalogue lists
              (progn (when (and (not accepted) (rest expected)) (note-case-pass-code))
                     (when (and verbose (not accepted))
                       (format t "  +  ~A~A (expected error)~%" name marker))
                     :pass)
              (progn
                (when *qt3-code-mismatch-log*
                  ;; :CLASS is what makes the ledger's own causal claim
                  ;; checkable rather than asserted. `error-code-qname`
                  ;; returns its LAST-RESORT fallbacks — XTDE0000 when
                  ;; the condition is outside the engine's error
                  ;; hierarchy entirely, XPDY0000 when it is an
                  ;; xpath-evaluation-error carrying no code — and
                  ;; those two dominate this ledger. Which of the two,
                  ;; and therefore whether the engine CRASHED or merely
                  ;; raised untyped, is a question about the CONDITION,
                  ;; not about the code string it degraded to.
                  (push (list :set *qt3-current-set-file* :case *qt3-current-case-name*
                              :expected expected :raised raised
                              :class (type-of condition))
                        (car *qt3-code-mismatch-log*)))
                (if (qt3-code-mismatch-known-p *qt3-current-set-file* *qt3-current-case-name*
                                               expected raised)
                    (progn
                      (note-case-pass-code)
                      (when verbose
                        (format t "  +  ~A~A (expected error, code mismatch declared)~%" name marker))
                      :pass)
                    (progn
                      ;; THE CONDITION CLASS IS ON THE LINE, and it is
                      ;; not decoration. `raised XTDE0000` names
                      ;; ERROR-CODE-QNAME's last-resort fallback, not a
                      ;; decision the engine made, so a transcript
                      ;; carrying only the code says nothing about the
                      ;; CAUSE — and tools/tractability.lisp classifies
                      ;; from the transcript. Measured 2026-08-28 by
                      ;; binding *QT3-CODE-MISMATCH-LOG* and reading its
                      ;; :CLASS field: 160 of the frontier's 204
                      ;; XTDE0000 rows are UNDEFINED-FUNCTION — absent
                      ;; features, which that document's own rule
                      ;; screens as bucket N BEFORE any mechanism — and
                      ;; the row had been classified T1 with the
                      ;; rationale "a site that signals untyped and gets
                      ;; scraped", which is true of the other 44.
                      ;;
                      ;; The class alone would not be enough: ABSENT-P
                      ;; matches the text "is undefined", so the
                      ;; condition's own report goes on the line too.
                      ;; MECHANISM-KEY reads the token after "raised "
                      ;; up to the first space, so the key is unchanged.
                      (format t "  x  ~A~A: expected error ~S, raised ~A [~A: ~A] — ~
                                 undeclared code mismatch~%"
                              name marker expected raised (type-of condition)
                              (let ((s (substitute #\Space #\Newline
                                                   (princ-to-string condition))))
                                (if (> (length s) 90) (subseq s 0 90) s)))
                      :fail))))))))

(defparameter *qt3-known-assert-type-failures*
  '(;; --- fn:abs / ceiling / floor lost xs:float on INF and NaN -------
    ;; fn-abs-more-args-009..012, fn-ceiling-float-8..10 and
    ;; fn-floor-float-8..10 RETIRED 2026-10-08 (N1): the argument door
    ;; unboxed an xs:float special to a bare keyword, which reads as
    ;; xs:double — %NUMERIC-BASE-VALUE now keeps the box for the five
    ;; functions whose result keeps the argument's type, and
    ;; NUMERIC-RESULT-IN-ARGUMENT-TYPE re-annotates their result.
    ;; (fn:round-half-to-even's result type — eleven entries — DRAINED
    ;; 2026-09-25: the Rust tier's step 39 made it round a double's
    ;; exact value and keep a decimal a decimal, a float a float.)
    ;; --- fn:min / fn:max lost the DERIVED subtype --------------------
    ;; fn-min-13/14/15/18 and fn-max-13/14/15/18 RETIRED 2026-10-08
    ;; (N1): the string arm kept the original only for a one-type
    ;; sequence (%MIN-MAX-STRING-RESULT), and two decimal-family
    ;; siblings were "promoted" to xs:float by the kernel's rung search
    ;; (CK:COMMON-PROMOTED-TYPE).
    ;; fn-min-17 / fn-max-17 (xs:anyURI) RETIRED 2026-09-28: MIS-FILED
    ;; here — max((xs:anyURI …)) DOES answer a typed xs:anyURI; the
    ;; HARNESS's UNWRAP-RESULT made it a plain string before assert-type
    ;; saw it (assert-parse-uri).
    ;; --- singleton-vs-sequence, and typed map tests -----------------
    ;; namespace-uri-16 returns ("") where one xs:anyURI is asserted;
    ;; the map case asserts a TYPED map — `map(*)` answers TRUE,
    ;; `map(xs:untypedAtomic, map(*))` does not (nested value type).
    ;; map-entry-004, its sibling here until 2026-09-16, asserted
    ;; `map(xs:untypedAtomic, …)` and failed because the KEY lost its
    ;; type at the map constructor and at map:put/map:entry (the
    ;; :atomic convention's untypedAtomic→string cast); retired on
    ;; the gate's own "now matching" line once the keys kept their
    ;; type (narrative/as-door-function-coercion-2026-09).
    ;; fn-namespace-uri-16 RETIRED 2026-09-28, the same mis-filing: the
    ;; xs:anyURI was typed; the harness unwrapped it.
    ;; map-merge-011 (`map(xs:float, xs:string)' after a use-last merge of
    ;; 3, 3.0e0 and xs:float('3.0')) RETIRED 2026-10-08: use-last keeps the
    ;; last entry's KEY, the xs:float (F&O 3.1 §17.1.2, M1).
    )
  "Cases whose `assert-type` the engine currently FAILS, declared so
   the gate stays honest without staying red.

   WHY THIS LEDGER EXISTS AT ALL. Until 2026-08-26 `assert-type`
   returned `(values t \"… (skipped)\")` — the message said skipped and
   the VALUE said pass. 64 gate cases carry assert-type as their only
   assertion, so 64 cases were green having checked nothing, and no
   skip-based audit could find them because they were never skips.
   Implementing the check turned 0 failures into 34; those 34 are
   REAL, confirmed by asking the engine's own `instance of` the same
   questions directly (see the per-cluster notes above).

   Every entry is one spec concept: A VALUE'S TYPE IDENTITY DOES NOT
   SURVIVE THE FUNCTION THAT PRODUCED IT. That is the same defect
   class the SPARQL aggregates carried until 8259c41, and the same
   reason the engine keeps needing typed values rather than bare host
   ones — see [[feedback_uniform_probe_answer_is_harness]]'s sibling
   lesson about representations that cannot carry what they must.

   Declared entries score :SKIP; anything NOT declared is a hard
   :FAIL. Falsified 2026-08-26 by deleting two entries: exactly those
   two cases turned into gate failures, so the ledger is load-bearing
   rather than decorative.

   BIDIRECTIONAL since 2026-08-26, like its two siblings:
   RUN-QT3-RATCHET-REPORT returns AT-STALE (values 9-10) and the
   `qt3-assert-type-ledger` gate suite fails on it, so FIXING one of
   these defects fails the gate until its declaration is deleted.
   Falsified by declaring a case that does not fail — reported stale
   by name. (This paragraph previously said no such audit existed;
   it shipped one day one-way and was wired the next.)

   WHAT A DECLARATION COSTS, stated because the commit that added
   this ledger did not: an entry silences the WHOLE CASE, not just
   its type conjunct. `fn-abs-more-args-009` is an all-of over
   assert-string-value INF *and* assert-type xs:float; declared, it
   skips — so if fn:abs later regressed its VALUE, that assertion
   would no longer bite. Identical to the expected-error ledger's
   behaviour, and a real coverage trade rather than a free one.")

(defparameter *qt3-known-assert-failures*
  '(;; op/same-key.xml (12: same-key-001, -004..-006, -013..-020) and
    ;; prod/GroupByClause.xml group-019 RETIRED 2026-10-08 (M1, map key
    ;; identity), on four owners: map:merge's use-last keeps the last KEY
    ;; (F&O 3.1 §17.1.2), op:same-key keys the Gregorian types by
    ;; has-timezone + starting instant (F&O 3.1 §17.1.1), the Gregorian eq
    ;; compares starting instants under the implicit timezone
    ;; (F&O 3.1 §9.4.11 and its four siblings), and XQuery's group by
    ;; compares keys by deep-equal through the bucket owner XSLT's
    ;; for-each-group shares (XQuery 3.1 §3.12.7, FN::GROUPING-KEY-BUCKETS).
    ;; (function-literal-020 — base-uri#1 of the context document — retired
    ;; 2026-10-09, Q2: the environment's document records the file it was
    ;; read from as its base URI, PARSE-ENV-SOURCE)
    ;; (function-literal-398, -400 — fn:serialize's space between adjacent
    ;; atomics — retired 2026-10-09: sequence normalization, S2)
    ;; (format-time-025b, -025c — [ZN] timezone names — retired 2026-10-09:
    ;; $place and timezone names, K1)
    ;; (Serialization-xhtml-2 — keygen, an HTML5 void element — retired
    ;; 2026-10-09, S3)
    )
  "Cases whose plain `assert' the engine currently FAILS, declared so the
   gate stays honest without staying red — the fourth ledger, beside
   *QT3-KNOWN-ASSERT-TYPE-FAILURES*, and for the same reason. Until
   2026-10-08 `assert' was an unsupported-assertion SKIP (CHECK-QT3-
   ASSERTION-ELEMENT): 1,481 assertions in the catalogue checked nothing.
   Implementing it turned skips into passes and into these failures, each
   the engine disagreeing with the catalogue — every one a wrong VALUE (none
   signalled: an assertion that will not evaluate is a harness limit and a
   SKIP), the class of each noted. A STALE entry (the case now passes) is
   reported by the gate's qt3-assert-ledger suite.")

(defparameter *qt3-known-expected-error-skips*
  '(
    ;; RETIRED 2026-08-31 by the timezone-duration census — all 9
    ;; FODT0003 rows. F&O §9.6.1 (and §9.6.2/§9.6.3 verbatim): "a
    ;; dynamic error is raised [err:FODT0003] if $timezone is less than
    ;; -PT14H or greater than PT14H or is not an integral number of
    ;; minutes."  Each of the three adjust-* functions carried its own
    ;; `(truncate (duration-total-seconds tz-dur) 60)', where BOTH
    ;; failures lived: `truncate' silently discarded the sub-minute
    ;; remainder (PT13H0M0.001S became 780 minutes — a WRONG ANSWER,
    ;; not a missing refusal) and nothing compared the result against
    ;; ±840.  One TIMEZONE-DURATION-MINUTES now carries the sentence.
    ;; The bound is INCLUSIVE: PT14H itself is legal and is a control.
    ;; RETIRED 2026-08-31 by the mixed-path-step census — all 10
    ;; XPTY0018 rows. XPath 3.1 §3.3.1.1 Path operator is the ONLY section that
    ;; raises the code: "If the multiple evaluations of E2 return at
    ;; least one node and at least one non-node, a type error is
    ;; raised [err:XPTY0018]."  EVAL-EXPRESSION-STEP is the sequence-
    ;; monad arrow that concatenates every evaluation of E2, so the
    ;; whole combined set is in hand there and nowhere earlier; the
    ;; check had simply never been written.  `!' keeps its own arrow
    ;; and stays exempt (XPath 3.1 §3.15), which is the control that matters.
    ;; RETIRED 2026-08-31 by the unsupported-collation census — all
    ;; 10 FOCH0002 rows. F&O §5.3.5 is the ONLY section that raises the
    ;; code, so the bucket was one judgment; COLLATION:PARSE-COLLATION-
    ;; URI already IS that judgment and TEN of the fifteen doors called
    ;; it. The other four — fn:distinct-values, fn:index-of, fn:max,
    ;; fn:min — carried `(declare (ignore collation))', and are exactly
    ;; the four families these ten cases are drawn from.
    ;;
    ;; The door set is CLOSED by the specification's own markup: 15 of
    ;; F&O's 493 `proto' elements declare $collation. A naive regex got
    ;; 12 and looked fine (fn:sort's own function-typed $key parameter
    ;; contains the `)' it stopped at), which no row floor would catch.
    ;;
    ;; VALIDATION IS NOT USE: these four now REFUSE an unsupported
    ;; collation but still ignore a SUPPORTED non-codepoint one, where
    ;; Saxon honours it. Declared, with the measurements, in
    ;; docs/census-targets/unsupported-collation-foch0002.md.
    ;; RETIRED 2026-08-31, XPTY0004 sub-buckets P2c and P3 (8 rows).
    ;; P2c: SORT-KEY-ITEM-LESS-P ended in an unguarded "compare by
    ;; string representation" fallback, which silently ORDERED pairs
    ;; the specification leaves unordered — F&O §14.1.2 makes an
    ;; incomparable key set a type error. The fallback is kept for
    ;; pairs B.2 does order, so no existing ordering moved; the arm
    ;; only added a refusal. P3: EVAL-MAP-CTOR never checked the key's
    ;; CARDINALITY (XPath 3.1 §3.11.1.1, "a type error occurs if the result is
    ;; not a single atomic value"), so a five-item list became one key.
    ;;
    ;; RETIRED 2026-08-31: the nine XPTY0004 rows that remained here
    ;; (fn-filter-{007,016,019,022}, fn-for-each-pair-032,
    ;; fn-function-arity-{010,012}, fn-has-children-{012,013}) were
    ;; never a gap in this engine — every one carries
    ;; `feature="staticTyping"` in the corpus, an OPTIONAL XPath 3.1
    ;; feature (§4.1) this engine does not claim, and their DYNAMIC
    ;; answers are correct (the offending branch is never taken; only
    ;; a static type analysis of the two branch types raises). Moved
    ;; to *QT3-UNSUPPORTED-FEATURES* below, the harness's channel for
    ;; "not applicable" rather than "missing refusal" — see that
    ;; entry's comment, which carries this retire-condition forward.
    ;; RETIRED 2026-08-31 by the XPTY0004 PARTITION, sub-buckets P1
    ;; and P1u (20 rows): XPath 3.1 appendix B.2's ARITHMETIC half had
    ;; no table. compare-table.lisp has held B.2's COMPARISON half as
    ;; data since item 24; B.2 is one table declaring both, and the
    ;; arithmetic dispatch had no way to ask its question. Every
    ;; datetime-arithmetic CLOS method specialises on the BASE class
    ;; xpath-duration, which admits all three duration types where B.2
    ;; declares rows for the two SUBTYPES only — so these answered a
    ;; WRONG VALUE, not merely no refusal. See
    ;; docs/census-targets/ (the partition) and
    ;; src/types/b2-arith-derived.lisp.
    ;; RETIRED 2026-08-31 by the unmatched-signature census — all 12
    ;; XPST0017 rows. Two doors asked the CL LAMBDA LIST whether an
    ;; arity was acceptable, which is a proxy for F&O's declared
    ;; signature and lenient exactly where the implementation chose
    ;; `&rest`/`&optional` (concat(), in-scope-prefixes()); the
    ;; `f#n` door asked nothing at all. Both now ask
    ;; FN-SIGNATURE-ADMITS-ARITY-P, over the derived signature table
    ;; plus its VARARGS-P flag. See
    ;; docs/census-targets/unmatched-function-signature-xpst0017.md.
    ;; RETIRED 2026-08-31 by the absent-context-item census (all 21
    ;; XPDY0002 rows, plus 9 rows declared under OTHER codes that the
    ;; same repair satisfied: fn-has-children-006, externalcontextitem-23,
    ;; K2-NameTest-37/38 and K2-NodeTest-10/16/18/19/20). The engine
    ;; encoded an absent focus TWICE — the +ABSENT+ sentinel in the
    ;; runtime, which ENSURE-FOCUS checked, and NIL in the environment,
    ;; which nothing checked — so `.`, `person`, `element()` and `/foo`
    ;; answered the empty sequence where XPath 3.1 §2.1.2 raises
    ;; XPDY0002. See docs/census-targets/absent-context-item-xpdy0002.md.
    ;; SEVEN of the nine did NOT become passes and moved to
    ;; *QT3-KNOWN-CODE-MISMATCH-SKIPS* instead — see the note there.
    ;; cbcl-avg-003 (FODT0002) RETIRED 2026-10-08 (N2): fn:avg's sum of
    ;; durations asks the duration limit (FN::%DURATION-SUM).
    ;; The four fn:dateTime FORG0008 rows DRAINED 2026-09-13: the
    ;; function now raises the code when the two timezones differ
    ;; (F&O §9.3.1, gap141). They were entered when it combined the two
    ;; with OR and returned a value.
    ;; The four fn:matches FORX0002 rows (fn-matches-37/38,
    ;; fn-matchesErr-5, K2-MatchesFunc-7) RETIRED 2026-10-09, fixed in
    ;; the regex grammar's owner, heddle's XPath parser (heddle branch
    ;; play/heddle-backrefs): a multi-digit back-reference takes its digits
    ;; while group NN has OPENED and must then name a CLOSED group (F&O 3.1
    ;; §5.6.1.4), so `(k\11)' is \11 and refused, not \1 then `1'; and a
    ;; \p{…} name is 'Is' [a-zA-Z0-9#x2D]+ or a category, so the space in
    ;; `\p{ IsBasicLatin}' is refused, not stripped. These rows need that
    ;; heddle on the load path.
    ;; fn-normalize-space-24 and fn-string-length-23 (FOTY0012) RETIRED
    ;; 2026-10-08 (M2): atomizing an element validated against a complex type
    ;; with element-only content raises (XPath 3.1 §2.5.3,
    ;; EVAL::REFUSE-ABSENT-TYPED-VALUE); the hook used to decline and the
    ;; string value came back as xs:untypedAtomic.
    ;; The five fn:replace FORX0003 rows DRAINED 2026-09-24: fn:replace
    ;; now asks F&O 3.1 §5.6.4's zero-length rule (found by the Rust
    ;; tier's regex step, narrative rust-regex-family-2026-09).
    ;; The four FOCA0002 rows DRAINED 2026-09-13: fn:QName and
    ;; fn:resolve-QName now check the lexical form (F&O §10.1.2,
    ;; F&O 3.1 §10.1.1, gap141).
    ;; The two FODC0002 collection rows DRAINED 2026-10-07: fn:collection
    ;; raises FODC0002 for an unmapped URI (narrative qt3-frontier-2026-10).
    ;; FODT0002-6..9 RETIRED 2026-10-08 (N2), with
    ;; cbcl-divide-yearMonthDuration-003 and
    ;; cbcl-subtract-yearMonthDurations-003: a duration operator's result
    ;; beyond the declared limit is FODT0002 (F&O 3.1 §9.7.1;
    ;; EVAL::DURATION-ARITHMETIC-RESULT).
    ;; FORG0008 DRAINED 2026-09-13, same fix as the fn:dateTime rows.
    ;; errors-and-optimization-7 RETIRED 2026-10-09 (Q1): the XPath main
    ;; pass runs the static analysis phase, which asks a binding's name
    ;; (EVAL::VARIABLE-NAME-UNBOUND-PREFIX) in a branch evaluation skips.
    ;; RETIRED 2026-10-04 (gaps-2 arc C, on the measurement): Lookup-163,
    ;; UnaryLookup-047, K-NumericIntegerDivide-43, K-NumericMod-22 — the parser
    ;; now refuses `?2.2' (KeySpecifier is an IntegerLiteral) and `10idiv 3' /
    ;; `10mod 3' (A.2.2 terminal delimitation), and the driver scores a parse
    ;; error as the XPST0003 such a case asks for. (Lookup-018/118 and
    ;; UnaryLookup-018 retired from the code-mismatch ledger the same day.)
    ;; Promoted with their sets 2026-10-04 (engine-gaps arcs B/D). XPST0003:
    ;; the lexer admits `10idiv 3' and `?1.0' (a decimal is no
    ;; IntegerLiteral KeySpecifier) — a parser judgment (the `?1.0' rows
    ;; Lookup-018/118, UnaryLookup-018 MOVED to the code-mismatch ledger the
    ;; same day: refused now, dynamically, with XPTY0004). The three XPTY0004
    ;; rows (Lookup-019/119, UnaryLookup-019: an xs:decimal array key
    ;; `?(1.0)') RETIRED the same day by the integral-decimal census:
    ;; COERCE-INTEGER-ARG's decimal arm is gone (and it was the array
    ;; call's alone — static :integer doors refused already).
    ;; inline-fn-029 (FOTY0015: deep-equal over a function item) and
    ;; MapConstructor-042 (XQDY0137: two xs:time keys at one instant)
    ;; were retired here 2026-09-16 on the gate's own "now matching"
    ;; line — fn:deep-equal refuses function items, and map keys of the
    ;; date/time types follow op:same-key (narrative/hof-maps-drain).
    ;; K-VersionProlog-3-v3 / -4-v3, version_declaration-010-v3 (XQST0087)
    ;; and version_declaration-007 / -008 / -021 (XQST0031) RETIRED
    ;; 2026-10-08 on the gate's own "now matching" line: a version
    ;; declaration is checked (XQuery 3.1 §4.1, XQ:VERSION-DECLARATION).
    ;; RETIRED 2026-08-27 ON THE MEASUREMENT, not on a prediction.
    ;;   ("xs/base64Binary.xml" "base64-906" "FORG0001")  xs:base64Binary("AP9=")
    ;;   ("xs/base64Binary.xml" "base64-907" "FORG0001")  xs:base64Binary("Ay==")
    ;; Both are the corpus's own "wrong character before final =" cases
    ;; — `9` is not a B16char, `y` is not a B04char — and both now
    ;; refuse, because the numeric/binary lexical census implemented
    ;; XSD 1.1 Part 2 §3.3.16's zero-bit rule that neither base64
    ;; implementation had. This ledger is BIDIRECTIONAL and failed the
    ;; gate on the surviving entries, which is how they were found.
    ;;
    ;; Also worth recording: the census target predicted the corpus
    ;; payoff would be ONE case (K-SeqExprCast-129) and reported all
    ;; three QT3 ledgers SILENT on this judgment. Both were true of the
    ;; `CastAs`/`CastableAs`/`K*-SeqExprCast` NAMES it grepped for and
    ;; false of `xs/base64Binary.xml`, which is in the gate's
    ;; *QT3-IMPLEMENTED-SETS* while prod/CastExpr.xml is not. Grep the
    ;; ledgers by MECHANISM, not by the family name the residue was
    ;; counted under.
    ;; fn:collection unions collection-003, -007, -009 (FODC0003, booked
    ;; when `assert' became evaluable, W4) RETIRED 2026-10-08 (M2): a
    ;; standalone XPath or XQuery evaluation is one execution scope for
    ;; fn:doc, whose documents a collection's members are (F&O 3.1 §14.6.1,
    ;; FN::*DOCUMENTS-BY-URI* claimed by EVAL-IR-WITH-ENVIRONMENT and
    ;; EVAL-S-XQUERY), so the union of a collection with itself holds each
    ;; document once and the any-of's count disjunct holds.
    )
  "Cases whose FINAL verdict is `the corpus demands an error here and
   the engine returned a value` — measured 2026-08-25 by running
   *QT3-IMPLEMENTED-SETS* with `*QT3-EXPECTED-ERROR-LOG*` bound (see
   `run-qt3-ratchet-report`). Originally 340 (SET CASE CODE) triples
   across 69 sets. **325 since the first rebase onto the item-3/5
   review's engine fixes (1ee4286): fifteen fn:sum/avg/min/max
   FORG0006 entries went STALE** because those cases now genuinely
   refuse, each one named by the audit and pruned. **323 since
   task_8c75f7f5's arity-check fix (`fn/for-each-pair.xml`
   `for-each-pair-901` / `fn-for-each-pair-037`) made two more cases
   that used to silently return a wrong VALUE start refusing** — an
   unplanned side effect of a fix aimed at the sibling code-mismatch
   ledger, caught by the same stale audit rather than assumed. The
   ledger's shrink direction working twice now, hours apart. By code
   (current, derived by summing the list, not read off a sorted
   table): 116 XPTY0004, 63 FORG0006, 21 XPDY0002, 13 XPST0017, 12
   FORG0001, then a long tail. By set: fn/avg 29, misc/
   CombinedErrorCodes 24, prod/NodeTest 22, fn/boolean 17,
   prod/QuantifiedExpr 14.

   Each entry is a MISSING REFUSAL: a real conformance gap, not a
   harness limitation — chase them, don't paper over them. This list
   is the ratchet's floor, not its ceiling: `run-one-qt3-test-v2` /
   `run-one-qt3-xquery-test` score any (set, case) NOT in this list as
   a hard :FAIL, so a NEW miss reddens the gate immediately. A case
   that starts refusing correctly should be REMOVED — the
   `qt3-expected-error-ledger` suite in verify-everything.lisp flags
   an entry the run no longer reaches as stale, exactly as
   guard33 does for SPARQL (its declared failures, since internal record of 2026-11-24, the
   bookings of *MANIFEST-UNAPPROVED-CEILINGS*).

   ▶ THE FIRST DRAFT OF THIS LIST HAD 436 ENTRIES AND 96 OF THEM WERE
   NOT REAL. It was populated from the `error` assertion branch, which
   an enclosing `any-of` may reach and then not honour — the sibling
   disjunct matched the value, and the case is an ordinary pass
   (fn:contains's collation cases accept `true` OR FOCH0004). Ledger
   entries must be written where the verdict is FINAL, not where the
   assertion is visited; the census now lives in
   `qt3-expected-error-outcome` for exactly that reason. The same
   review found the converse defect in `any-of` itself — see that
   branch — which was scoring 19 of these cases as outright PASSES.

   ▶ **228 SINCE 2026-08-30: the whole FORG0006 BUCKET DRAINED**, 31
   entries across fn/boolean (16), prod/QuantifiedExpr (11), fn/not
   (2), fn/one-or-more (1) and misc/CombinedErrorCodes (1). It was the
   second-largest bucket and it was ONE MISSING RULE: XPath 3.1 §2.4.3
   is six rules and the /types EBV core had five, with the sixth —
   `in all other cases ... [err:FORG0006]` — spelled `(t t)` and
   described in its own docstring as `unknown shapes silently true`. See
   docs/census-targets/ebv-domain-forg0006.md; the guard is
   `test-gap68-ebv-domain`.

   Note what the bucket's SHAPE was worth: fifteen fn:sum/avg/min/max
   FORG0006 entries had already gone stale at 1ee4286 and been pruned,
   so what remained was purely the boolean/quantified side — a single
   judgment behind several doors, which is why one edit retired all 31
   rather than 31 edits retiring one each.

   The CODE is informational (it documents what the case asks for);
   only SET and CASE are the lookup key — `qt3-expected-error-known-p`
   ignores it. Regenerate by running `run-qt3-ratchet-report` after a
   fixing pass and pasting its still-undeclared / still-stale report
   back here."
)

(defun qt3-expected-error-known-p (set-file case-name)
  "Is (SET-FILE . CASE-NAME) a currently-declared missing refusal?
   See `*qt3-known-expected-error-skips*`."
  (find-if (lambda (e) (and (string= (first e) set-file)
                            (string= (second e) case-name)))
           *qt3-known-expected-error-skips*))

(defun qt3-assert-type-known-p (set-file case-name)
  "Is (SET-FILE . CASE-NAME) a currently-declared assert-type failure?
   See `*qt3-known-assert-type-failures*`."
  (find-if (lambda (e) (and (string= (first e) set-file)
                            (string= (second e) case-name)))
           *qt3-known-assert-type-failures*))

(defun qt3-parse-sequence-type (text)
  "The `(:seq-type ITEM-TYPE OCC)` IR for the SequenceType TEXT, or
   NIL when this engine's grammar cannot read it.

   Parsed by the REAL parser rather than re-read here: `() instance of
   TEXT` yields `(:instance-of (:sequence) (:seq-type …))`, whose third element
   is exactly what CHECK-INSTANCE-OF consumes. Reusing the grammar
   means assert-type inherits its type-name resolution and occurrence
   indicators instead of growing a second, divergent reading of one
   production — the shape this codebase keeps finding defects in when
   two readers of the same concept drift.

   `()` as the operand is deliberate: it makes the expression valid
   for EVERY SequenceType (an empty sequence is a legal instance
   question against any of them), so parsing succeeds or fails on the
   TYPE alone, which is the only thing being extracted.

   NIL is a real answer, not an error: a SequenceType whose GRAMMAR
   this engine cannot read is unreadable here, and the caller reports
   that as :SKIP — an unknown verdict, honestly unknown.

   An unbound PREFIX is NOT that case, and an earlier draft of this
   docstring said it was: the parse accepts `myns:widget` happily and
   the prefix is resolved later, inside CHECK-INSTANCE-OF, which
   signals. The caller guards that separately — see its comment.

   The parse goes through the door every host passes its IR through,
   XEVAL::EXPAND-BUILTIN-RECORD-TYPES with EVALUATE-XPATH's own resolver
   (XEVAL::ENVIRONMENT-TYPE-NAME-RESOLVER), so under 4.0 a built-in record
   type (`fn:dateTime-record', `function() as
   fn:random-number-generator-record') is the type the query's own
   `instance of' sees. Until 2026-10-08 it was read bare and reached
   CHECK-INSTANCE-OF as an atomic type name, XPST0051: 12 QT4
   fn/parts-of-dateTime cases skipped `not resolvable' (internal record of 2026-10-26 S1)."
  (handler-case
      (let ((ir (xeval::expand-builtin-record-types
                 (parse:parse-xpath (concatenate 'string "() instance of " text))
                 (xeval::environment-type-name-resolver (xeval:make-environment)))))
        (and (consp ir) (eq (first ir) :instance-of) (third ir)))
    (error () nil)))

(defun qt3-result-as-nodes (result)
  "RESULT, an XDM sequence, as the node list an assert-xml comparison
   reads — the sequence normalisation a constructor's content takes
   (XQuery 3.1 §3.9.1.3): a document node contributes its children,
   other nodes themselves, and each run of adjacent atomic values one
   text node, their string values joined by single spaces."
  (let ((nodes '()) (atoms '()))
    (flet ((flush ()
             (when atoms
               (push (cxml-stp:make-text
                      (format nil "~{~A~^ ~}" (mapcar #'value-to-string (nreverse atoms))))
                     nodes)
               (setf atoms '()))))
      ;; NAV:NODE-TYPE is the representation-neutral node test: the
      ;; XQuery band answers STP nodes, the XPath route slice nodes
      ;; and FXML DOM nodes, and an atomic value has no navigator.
      (dolist (item (if (listp result) result (list result)))
        (case (handler-case (nav:node-type item)
                (nav:navigator-backend-missing () nil))
          (:document (flush) (dolist (c (nav:child-nodes item)) (push c nodes)))
          ((nil) (push item atoms))
          (t (flush) (push item nodes))))
      (flush))
    (nreverse nodes)))

(defun qt3-in-scope-namespaces (element &optional ignore-prefixes)
  "ELEMENT's in-scope namespaces as assert-xml compares them
   (ASSERT-XML-IN-SCOPE-NAMESPACES, the XSLT driver's owner since internal record of 2026-11-30):
   (PREFIX . URI) strings sorted by prefix; with IGNORE-PREFIXES, the URIs
   alone, sorted (internal record of 2026-11-29, decision of 2026-11-29)."
  (let ((bound (assert-xml-in-scope-namespaces element)))
    (if ignore-prefixes
        (sort (remove-duplicates (mapcar #'cdr bound) :test #'string=) #'string<)
        bound)))

(defun qt3-namespace-divergence (expected result &optional ignore-prefixes xml-1.1)
  "The first element whose in-scope namespaces differ between EXPECTED and
   RESULT, as a description, or NIL: ASSERT-XML-NAMESPACE-DIVERGENCE, the one
   comparison both drivers' assert-xml make (internal record of 2026-11-30). QT3
   catalog-schema.xsd, assert-xml: `The assertion is true if the result of
   parsing and canonicalizing the XML given in the body of the assert-xml
   element is the same (byte-for-byte) as the result of canonicalizing the
   XML result of the query', and a canonical form writes each element's
   namespace nodes; the alternative it also allows, fn:deep-equal, compares
   none. David's decision of 2026-11-29 (internal record of 2026-11-29 R3, internal record of 2026-11-29) takes the canonical
   reading. Since internal record of 2026-11-30 each element is compared as an XML 1.0 expected
   can write it — a prefix only its parent binds read as inherited — unless
   XML-1.1. IGNORE-PREFIXES, the assertion's ignore-prefixes=\"true\",
   compares the URIs alone."
  (assert-xml-namespace-divergence expected result
                                   :ignore-prefixes ignore-prefixes :xml-1.1 xml-1.1))

(defun qt3-case-serialization-parameters ()
  "The serialization parameters the current case's query declares — its
   output declarations, ((LOCAL . VALUE) …) — read from the case's own
   text by the XQuery reader (XQ:QUERY-SERIALIZATION-PARAMETERS over
   XQ:PARSE-XQUERY), or NIL. QT3 catalog-schema.xsd, serialization-matches:
   `The result of the query must be serialized using the serialization
   options specified within the query (if any).' The case's text whichever
   runner evaluated it: the XQueryX translator reads the same declarations
   into the same stamp (the reader differential holds the two to one IR)."
  (let* ((tc *qt3-current-test-case*)
         (test (and tc (first (qt3-children tc "test"))))
         (text (and test (qt3-test-query test))))
    (and text (plusp (length text))
         (ignore-errors (xq:query-serialization-parameters (xq:parse-xquery text))))))

(defun qt3-serialize-result (typed params)
  "TYPED, a case's result, serialized as this processor serializes a query's
   result under PARAMS, the case's own output declarations
   (QT3-CASE-SERIALIZATION-PARAMETERS) — XQ:SERIALIZE-QUERY-RESULT, the
   engine's owner of query serialization (S3; built here until then) —
   with the case's static base (QT3-QUERY-STATIC-BASE, as the three routes
   in RUN-QT3-TEST-SET ask it), against which an output:parameter-document
   resolves: assertions are checked after evaluation, outside the
   evaluation context that held the base (L2, 2026-10-09)."
  (let* ((tc *qt3-current-test-case*)
         (test (and tc (first (qt3-children tc "test"))))
         (base (and *qt3-current-set-file*
                    (qt3-query-static-base (and test (qt3-attr test "file")) *qt3-current-set-file*))))
    (if base
        (xq:serialize-query-result typed params :static-base-uri base)
        (xq:serialize-query-result typed params))))

(defun qt3-result-item-count (result)
  "How many items RESULT, a value as the engine returns it, is: a list is a
   sequence of its members, a lazy range or lazy sequence (alone or inside
   the list) of its materialised ones, NIL none, and anything else ONE —
   an XPath array (a CL vector) included. FN::AS-XPATH-SEQUENCE is not
   this count: it opens a non-string vector into its members, so a one-
   array result counted as its members (QT3 json-doc-013's
   `<assert-count>1</assert-count>' over a two-member array, X2)."
  (flet ((size (item)
           (if (or (seq:xpath-range-p item) (seq:xpath-lazy-seq-p item))
               (length (seq:materialize item))
               1)))
    (cond ((null result) 0)
          ((consp result) (reduce #'+ result :key #'size))
          (t (size result)))))

(defun check-qt3-assertion-element (result element)
  "Check a single assertion element.

   Returns (VALUES pass description kind). KIND distinguishes WHY a
   `:skip` happened: `(:expected-error . CODE)` for the `error` tag,
   NIL for every other skip reason (unsupported assertion kind). The
   `all-of` / `any-of` wrappers PROPAGATE it — they must, because
   `:skip` is truthy in CL, so a wrapper that only inspects the first
   value silently treats an unmet `<error>` as satisfied. See the
   `any-of` branch for what that cost. Test it with
   `qt3-expected-error-p`, never with `eq`."
  (let ((typed result)
        (result (unwrap-result result))
        (tag (nav:local-name element))
        (text (string-trim '(#\Newline #\Tab) (qt3-text element))))
    (cond
      ((string= tag "assert-empty")
       (values (null result) "assert-empty"))

      ((string= tag "assert-true")
       ;; Unwrap single-element sequences
       (let ((val (if (and (consp result) (null (cdr result)))
                      (car result)
                      result)))
         (values (and (not (null val)) (not (eq val :false))) "assert-true")))

      ((string= tag "assert-false")
       ;; Unwrap single-element sequences
       (let ((val (if (and (consp result) (null (cdr result)))
                      (car result)
                      result)))
         (values (or (null val) (eq val :false)) "assert-false")))

      ((string= tag "assert-eq")
       (multiple-value-bind (expected ok) (parse-xpath-literal text)
         ;; If not a simple literal, try evaluating as XPath expression
         (unless ok
           (handler-case
             (let ((evaled (qt3-assertion-expression-value text)))
               (setf expected evaled ok t))
             (error () nil)))
         (if ok
             ;; Unwrap single-element sequences for comparison
             (let* ((val (if (and (consp result) (null (cdr result)))
                             (car result)
                             result))
                    ;; Unwrap xpath-decimal to rational for comparison
                    (val (if (xn:xpath-decimal-p val)
                             (xn:xpath-decimal-value val) val)))
               (values (or (equalp val expected)
                           (eql val expected)
                           ;; xnum keyword equality
                           (and (xn:xnum-p val) (xn:xnum-p expected)
                                (xn:xnum= val expected))
                           ;; Float comparison (handles single/double mismatch)
                           (and (floatp val) (floatp expected)
                                (= val expected))
                           ;; Numeric tolerance for different numeric types
                           (and (realp val) (realp expected)
                                (< (abs (- (coerce val 'double-float)
                                           (coerce expected 'double-float)))
                                   (* 1d-6 (max 1.0d0 (abs (coerce expected 'double-float))))))
                           ;; THE eq OPERATOR, which is what QT3 says assert-eq
                           ;; means. EQUALP on the structs is identity of
                           ;; representation: an xs:dateTime at -05:00 and the
                           ;; same instant in Z differ as structs and are eq.
                           ;; Found 2026-10-03 by fn:parse-ietf-date, whose 19
                           ;; offset cases all failed here while the engine's
                           ;; own `eq' answered true. Errors (types eq cannot
                           ;; compare) are a NO, never a pass.
                           (ignore-errors
                            (eq t (xeval::xpath-value-compare :eq val expected))))
                       (format nil "assert-eq ~A" text)))
             (values nil (format nil "assert-eq ~A (unparseable)" text)))))

      ((string= tag "assert-string-value")
       (let* (;; Unwrap single-element sequences
              (val (if (and (consp result) (null (cdr result)))
                       (car result)
                       result))
              ;; Multi-element sequences: concatenate string values with spaces
              (result-str (cond ((and (consp val) (cdr val))
                                ;; Multi-item sequence — space-separated string values
                                (format nil "~{~A~^ ~}"
                                        (mapcar #'value-to-string val)))
                               ((stringp val) val)
                               ((null val) "")
                               (t (value-to-string val)))))
         ;; QT3 assert-string-value carries an optional
         ;; normalize-space attribute; when true, BOTH sides are
         ;; whitespace-normalised before comparison. The driver used
         ;; to ignore it and compare the expected text verbatim,
         ;; including the leading indentation the catalog author put
         ;; there for readability — so the test could not pass no
         ;; matter what the engine returned.
         ;; The expected value VERBATIM, not TEXT: TEXT is trimmed of
         ;; newlines and tabs for the expression assertions' sake, and a
         ;; string value can END in a newline the catalog wrote as
         ;; `&#xA;' (fn-unparsed-text-040's CR LF, 2026-10-07).
         (setf text (qt3-text element))
         (when (let ((ns (qt3-attr element "normalize-space")))
                 (and ns (member (string-trim '(#\Space #\Tab #\Newline #\Return) ns)
                                 '("true" "1") :test #'string=)))
           (setf result-str (qt3-normalize-space result-str)
                 text (qt3-normalize-space text)))
         (values (string= result-str text)
                 (format nil "assert-string-value ~S" text))))

      ((string= tag "assert-type")
       ;; Was `(values t "… (skipped)")` — the message said skipped and
       ;; the VALUE said pass, so every assert-type case scored green
       ;; having checked nothing. 64 gate cases carry assert-type as
       ;; their ONLY assertion (measured 2026-08-26), so 64 cases were
       ;; passing with no verdict at all — and a skip-based audit could
       ;; not see them either, because they were never skips. The old
       ;; comment ("we don't have full type system") went stale when
       ;; declared-domain-tables item 5 landed the three sequence-type
       ;; judgments: CHECK-INSTANCE-OF is the matches judgment, and
       ;; guards 36-38 hold it to a truth table.
       ;;
       ;; The SequenceType is parsed by the REAL parser rather than
       ;; re-read here — see QT3-PARSE-SEQUENCE-TYPE. A type this
       ;; engine cannot parse becomes a genuine :SKIP: an unknown
       ;; verdict reported as unknown, which is the whole point.
       (let ((type-ir (qt3-parse-sequence-type text)))
         (cond
           ((null type-ir)
            (values :skip (format nil "assert-type ~A (type not parseable)" text)
                    :assert-unevaluable))
           ;; GUARDED: the parse does NOT reject an unknown prefix —
           ;; `myns:widget` parses fine to (:atomic-type "myns"
           ;; "widget") and the prefix is resolved later, INSIDE
           ;; CHECK-INSTANCE-OF, which SIGNALS XPST0081/XPST0051 for
           ;; one it cannot bind. Unhandled, that condition escapes
           ;; into the caller's evaluation handlers and a harness-side
           ;; static error gets misattributed as an ENGINE raise —
           ;; routed to QT3-RAISE-PATH-OUTCOME, i.e. a possible false
           ;; PASS or a spurious code-mismatch entry. Currently latent
           ;; (measured: no assert-type text in the corpus signals),
           ;; and wrapped anyway because the sibling implementation in
           ;; test/xslt30-driver.lisp's CHECK-ASSERT-TYPE already
           ;; wraps its own — two readers of one concept, and only one
           ;; of them defended.
           ;; the TYPED result: UNWRAP-RESULT turns an xs:anyURI into a
           ;; plain string, which is xs:string (function-literal-164/416)
           ((handler-case (xeval::check-instance-of typed type-ir)
              (error () (return-from check-qt3-assertion-element
                          (values :skip (format nil "assert-type ~A (type not resolvable)"
                                                text)
                                  :assert-unevaluable))))
            (values t (format nil "assert-type ~A" text)))
           ;; FAILS, and says so with a KIND rather than consulting the
           ;; ledger here. The ledger is a CASE-level verdict, exactly
           ;; as `(:expected-error . CODE)` is: an assertion returning
           ;; :SKIP inside an `all-of` is TRUTHY and gets ignored, so a
           ;; declared failure hidden at this level would vanish into
           ;; its siblings — the very shape of the auto-pass this
           ;; change replaces.
           (t (values nil (format nil "assert-type ~A" text)
                      :assert-type-failure)))))

      ((string= tag "assert-deep-eq")
       ;; XPath 3.1 assert-deep-eq: evaluate expected text in the case's
       ;; language (QT3-ASSERTION-EXPRESSION-VALUE), then
       ;; compare actual vs expected via fn:deep-equal. The fn package uses
       ;; case-preserving names (interned via `fn:|name|`), so find-symbol
       ;; needs the mixed-case string — no surrounding pipes.
       (handler-case
           (let* ((expected (qt3-assertion-expression-value text))
                  ;; fn: functions are interned (case-preserving) in the
                  ;; vocabulary package `com.afluentlife.fn`.
                  (dep-sym (find-symbol "deep-equal" "com.afluentlife.fn"))
                  (ok (and dep-sym
                           (eq (funcall dep-sym result expected) :true))))
             (values ok (format nil "assert-deep-eq ~A" text)))
         (error (c)
           (values nil
                   (format nil "assert-deep-eq ~A (eval error: ~A)"
                           text c)))))

      ((string= tag "assert-permutation")
       ;; The result is the expected sequence in SOME order: each actual
       ;; item claims one deep-equal expected item, and none is left over.
       ;; Added 2026-10-03 with fn:random-number-generator, whose two
       ;; permute cases (17, 18) were the only users and skipped as an
       ;; unsupported assertion — the one property of permute that matters.
       (handler-case
           (let* ((dep-sym (find-symbol "deep-equal" "com.afluentlife.fn"))
                  (as-list (lambda (v) (cl-xml-vocabularies/fn::as-xpath-sequence v)))
                  (pool (funcall as-list (qt3-assertion-expression-value text)))
                  (ok (and dep-sym
                           (every (lambda (item)
                                    (let ((hit (position-if
                                                (lambda (e) (eq (funcall dep-sym item e) :true))
                                                pool)))
                                      (when hit
                                        (setf pool (append (subseq pool 0 hit) (subseq pool (1+ hit))))
                                        t)))
                                  (funcall as-list result))
                           (null pool))))
             (values ok (format nil "assert-permutation ~A" text)))
         (error (c)
           (values nil (format nil "assert-permutation ~A (eval error: ~A)" text c)))))

      ((string= tag "all-of")
       ;; All sub-assertions must hold.
       (let ((all-pass t) (err nil) (unevaluable nil) (serialization-error nil))
         (dolist (child (remove-if-not
                         (lambda (c) (elt-p c))
                         (nav:child-nodes element)))
           (multiple-value-bind (pass desc kind) (check-qt3-assertion-element typed child)
             (declare (ignore desc))
             (cond
               ;; An `assert' that would not evaluate checked nothing: the
               ;; conjunction is a SKIP, never a pass (2026-10-08).
               ((eq kind :assert-unevaluable) (setf unevaluable t))
               ;; a serialization error: the query raised (X7)
               ((qt3-serialization-error-kind-p kind) (setf serialization-error kind all-pass nil))
               ;; An <error> CONJUNCT against a value result: the
               ;; conjunction cannot hold, and the reason is the
               ;; expected-error one. Propagate the kind rather than
               ;; letting the truthiness of :skip decide.
               ((qt3-expected-error-p kind) (setf err kind all-pass nil))
               ;; An assert-type failure is a real unmet conjunct and
               ;; carries its kind up, so the case verdict can consult
               ;; the ledger.
               ((member kind '(:assert-type-failure :assert-failure)) (setf err kind all-pass nil))
               ;; Other :skip kinds (unsupported assertion) stay
               ;; truthy and are ignored, exactly as before.
               ((not pass) (setf all-pass nil)))))
         (when serialization-error
           (return-from check-qt3-assertion-element
             (values :skip "all-of (serializing raised)" serialization-error)))
         (if err
             (values :skip (case err
                             (:assert-failure "all-of (an assert failed)")
                             (:assert-type-failure "all-of (an assert-type failed)")
                             (t "all-of (expected error)"))
                     err)
             (if (and unevaluable all-pass)
                 (values :skip "all-of (an assert could not be evaluated)" :assert-unevaluable)
                 (values all-pass "all-of")))))

      ((string= tag "any-of")
       ;; At least one sub-assertion must hold.
       ;;
       ;; The <error> disjunct is the subtle one. It is satisfied ONLY
       ;; by an actual raise — which is matched upstream and never
       ;; reaches this function — so in the value path it contributes
       ;; NOTHING. Until 2026-08-25 it contributed a pass: the `error`
       ;; branch returns :skip, `:skip` is truthy in CL, and the old
       ;; `(when pass ...)` therefore set any-pass for it. 304 gate
       ;; cases have their <error> only inside an any-of, so all 304
       ;; passed no matter what the engine returned — a silent PASS,
       ;; strictly worse than the silent SKIP task_cc6f6ace was filed
       ;; to close.
       ;;
       ;; A value is NOT automatically wrong here: `any-of` means
       ;; alternatives, and the sibling disjunct may legitimately
       ;; match (fn:contains's collation cases accept either `true` or
       ;; FOCH0004). So the siblings still decide first; only when
       ;; none of them holds does the unsatisfied <error> become the
       ;; verdict.
       (let ((any-pass nil) (err nil) (unevaluable nil) (serialization-error nil))
         (dolist (child (remove-if-not
                         (lambda (c) (elt-p c))
                         (nav:child-nodes element)))
           (multiple-value-bind (pass desc kind) (check-qt3-assertion-element typed child)
             (declare (ignore desc))
             (cond
               ((qt3-expected-error-p kind) (setf err kind))
               ((member kind '(:assert-type-failure :assert-failure)) (setf err kind))
               ;; an `assert' that would not evaluate satisfies nothing
               ((eq kind :assert-unevaluable) (setf unevaluable t))
               ;; a serialization error satisfies nothing here — but if no
               ;; sibling holds, it is the query's raise (X7)
               ((qt3-serialization-error-kind-p kind) (setf serialization-error kind))
               ;; Other :skip kinds stay truthy, as before.
               (pass (setf any-pass t)))))
         (cond (any-pass (values t "any-of"))
               (serialization-error (values :skip "any-of (serializing raised)" serialization-error))
               (err (values :skip "any-of (expected error)" err))
               (unevaluable (values :skip "any-of (an assert could not be evaluated)" :assert-unevaluable))
               (t (values nil "any-of")))))

      ((string= tag "error")
       ;; This branch is reached ONLY when the test returned a VALUE —
       ;; a genuine raise is handled upstream, before this function is
       ;; ever called, by comparing the signalled condition against
       ;; this same <error> element and scoring :pass there. So every
       ;; call here is the corpus asserting a refusal the engine did
       ;; not perform.
       ;;
       ;; Classification only: the census is recorded by
       ;; `qt3-expected-error-outcome`, where the verdict is FINAL.
       ;; Logging here instead would record cases an enclosing
       ;; `any-of` goes on to pass through a sibling disjunct, putting
       ;; entries in the ledger that are not missing refusals at all.
       (let ((code (or (qt3-attr element "code") "*")))
         (values :skip (format nil "error ~A (skipped)" code)
                 (cons :expected-error code))))

      ((string= tag "assert-xml")
       ;; Until 2026-10-02 this fell to the unsupported-assertion
       ;; skip below: 1793 catalogue cases (1222 XQuery-only) could
       ;; not pass whatever the engine returned. The comparison is
       ;; the XSLT driver's TREES-EQUAL-P, the expected side read as
       ;; CHECK-ASSERT-XML reads it (CDATA or `file=`, a leading XML
       ;; declaration stripped, the fragment wrapped).
       (let* ((file-ref (qt3-attr element "file"))
              ;; the expected file in its declared encoding
              ;; (READ-EXPECTED-FILE, internal record of 2026-11-04 S3); one that cannot be read
              ;; so is a harness error, named, never an expectation
              (xml (if file-ref
                       (handler-case
                           (read-expected-file (merge-pathnames
                                                file-ref
                                                (merge-pathnames (or *qt3-current-set-file* "")
                                                                 *qt3-base-path*))
                                               (qt3-attr element "encoding"))
                         (expected-file-unreadable (c)
                           (return-from check-qt3-assertion-element
                             (values :skip (format nil "assert-xml: ~a" c) :assert-unevaluable))))
                       (qt3-text element)))
              ;; read by the XSLT driver's owner, PARSE-EXPECTED-XML: a
              ;; file declared 1.1 is parsed under 1.1 (internal record of 2026-11-14)
              (expected (and xml
                             (handler-case (parse-expected-xml xml)
                               (error () nil)))))
         (if (null expected)
             (values :skip "assert-xml (expected XML unreadable)" :assert-unevaluable)
             (let ((want (significant-top-level-children
                          (nav:child-nodes (nav:document-element expected))))
                   (got (qt3-result-as-nodes result)))
               (multiple-value-bind (ok divergence) (trees-equal-p want got)
                 ;; …and each element's in-scope namespaces, the canonical
                 ;; reading (QT3-NAMESPACE-DIVERGENCE; decision of 2026-11-29)
                 ;; read as the expected's XML version writes it (internal record of 2026-11-30)
                 (let ((ns (and ok (qt3-namespace-divergence
                                    want got (equal (qt3-attr element "ignore-prefixes") "true")
                                    (equal (expected-xml-version xml) "1.1")))))
                   (cond (ns (values nil (format nil "assert-xml: ~a" ns)))
                         (ok (values t "assert-xml"))
                         (t (values nil (format nil "assert-xml: ~a" divergence))))))))))

      ((string= tag "assert")
       ;; QT3 catalog-schema.xsd: `The assert element contains an XPath
       ;; expression whose effective boolean value must be true; usually
       ;; the expression will use the variable $result which references the
       ;; result of the expression.' Until 2026-10-08 it fell to the
       ;; unsupported-assertion skip below (12 cases, among them
       ;; DirElemContent.whitespace's codepoint checks).
       ;;
       ;; As the XSLT30 driver evaluates one (CHECK-ASSERT-XPATH): the
       ;; result is $result AND, when it is one item, the context item —
       ;; QT3 writes both (`/result/impl = "hello"', modules-31) — and an
       ;; assertion that will not evaluate is a HARNESS limit, a :SKIP,
       ;; never a pass or a failure. One that evaluates false carries
       ;; :ASSERT-FAILURE up, so the case verdict consults its ledger
       ;; (*QT3-KNOWN-ASSERT-FAILURES*), as an assert-type failure does.
       (handler-case
           (let* ((env (xeval:env-bind-variable (xeval:make-environment) "result" typed))
                  (one (cond ((and (consp typed) (null (cdr typed))) (car typed))
                             ((consp typed) nil)
                             (t typed)))
                  (env (if one (xeval:env-with-context-item env one) env))
                  (ebv (cl-xml-vocabularies/fn:effective-boolean-value
                        (qt3-assertion-expression-value text :environment env))))
             (if (and ebv (not (eq ebv :false)))
                 (values t (format nil "assert ~A" text))
                 (values nil (format nil "assert ~A" text) :assert-failure)))
         (error (e)
           ;; …a SKIP with its own kind, so an all-of / any-of cannot
           ;; read the truthy :SKIP as a satisfied assertion
           (values :skip (format nil "assert ~A (not evaluable: ~A)" text (type-of e))
                   :assert-unevaluable))))

      ((string= tag "serialization-matches")
       ;; QT3 catalog-schema.xsd: `The assertion is true if the output of the
       ;; serializer (as a string) matches the regular expression, when
       ;; compared using the matches() function with the specified flags.
       ;; Note this is not an anchored match' — the engine's fn:matches, so
       ;; `q' and every other XPath flag mean what they mean (X6). The
       ;; pattern is the element's text with its edge whitespace trimmed: the
       ;; catalogue's formatting, as the XSLT30 driver reads it
       ;; (CHECK-SERIALIZATION-MATCHES). A failure carries :ASSERT-FAILURE to
       ;; the assert ledger,
       ;; as assert-count's does. Until 2026-10-09 an unsupported tag (X5).
       (let ((pattern (string-trim '(#\Space #\Tab #\Newline #\Return)
                                   (nav:string-value element)))
             (flags (or (qt3-attr element "flags") ""))
             (matches (find-symbol "matches" "com.afluentlife.fn"))
             (params (qt3-case-serialization-parameters)))
         ;; an output:parameter-document is the engine's to read
         ;; (XQ:SERIALIZE-QUERY-RESULT; a SKIP here until 2026-10-09, L2)
         ;; A serialization error is the PROCESSOR's raise: reported as
         ;; (:SERIALIZATION-ERROR . E) and re-signalled for the raise path
         ;; (QT3-RAISE-PATH-OUTCOME, the case's codes) unless an any-of
         ;; sibling holds (QT3-SERIALIZATION-ERROR-KIND-P, X7).
         (let ((serialized (handler-case (qt3-serialize-result typed params)
                             (error (e)
                               (return-from check-qt3-assertion-element
                                 (values :skip (format nil "serialization-matches ~S (serializing raised)" pattern)
                                         (cons :serialization-error e)))))))
           (if (eq (funcall matches serialized pattern flags) :true)
               (values t (format nil "serialization-matches ~S" pattern))
               (values nil (format nil "serialization-matches ~S; serialized ~S" pattern serialized)
                       :assert-failure)))))

      ((string= tag "not")
       ;; QT3 catalog-schema.xsd: `Negates an assertion: this assertion is
       ;; satisfied if the contained assertion fails, and vice versa.' A
       ;; child that checked nothing (:ASSERT-UNEVALUABLE) stays a skip that
       ;; satisfies nothing — never a pass; a serialization error passes up
       ;; as it is (the query's raise). A held child is a failure of the
       ;; assert ledger's kind; a failed one — an unmet <error> included, a
       ;; value where a refusal was asked — a pass. Until 2026-10-09 an
       ;; unsupported tag (X5's skip, X8).
       (let ((child (find-if #'elt-p (nav:child-nodes element))))
         (multiple-value-bind (pass desc kind) (check-qt3-assertion-element typed child)
           (cond ((eq kind :assert-unevaluable)
                  (values :skip (format nil "not (~A)" desc) :assert-unevaluable))
                 ((qt3-serialization-error-kind-p kind)
                  (values :skip (format nil "not (~A)" desc) kind))
                 ((eq pass t)
                  (values nil (format nil "not: ~A held" desc) :assert-failure))
                 (t (values t (format nil "not (~A)" desc)))))))

      ((string= tag "assert-serialization-error")
       ;; QT3 catalog-schema.xsd: `Asserts that the query can be executed
       ;; without error, but serializing the result produces a serialization
       ;; error.' Serialized under the case's own output declarations, as
       ;; serialization-matches is (X6). Its own code raised: satisfied.
       ;; Another: the query's raise, reported (QT3-SERIALIZATION-ERROR-
       ;; KIND-P) and judged by the raise path, which counts this
       ;; assertion's code among the case's (QT3-NODE-ERROR-SATISFACTION);
       ;; one that serializes cleanly is a refusal the engine did not make:
       ;; the `error' arm's kind, (:EXPECTED-ERROR . CODE), to its ledger.
       ;; Until 2026-10-09 an unsupported tag (X5's skip); a parameter
       ;; document checked nothing until L2.
       (let ((code (or (qt3-attr element "code") "*"))
             (params (qt3-case-serialization-parameters)))
         (handler-case (qt3-serialize-result typed params)
           (error (e)
             ;; this assertion's own code: satisfied here; another: the
             ;; query's raise, for the raise path (QT3-SERIALIZATION-ERROR-KIND-P)
             (return-from check-qt3-assertion-element
               (if (or (string= code "*") (equal (qt3-raised-code e) code))
                   (values t (format nil "assert-serialization-error ~A" code))
                   (values :skip (format nil "assert-serialization-error ~A (raised another)" code)
                           (cons :serialization-error e))))))
         (values :skip (format nil "assert-serialization-error ~A (serialized without error)" code)
                 (cons :expected-error code))))

      ((string= tag "assert-count")
       ;; QT3 catalog-schema.xsd: `Asserts that the result must be a
       ;; sequence containing a given number of items. The value of the
       ;; element is an integer giving the expected length of the
       ;; sequence.' Until 2026-10-09 it fell to the unsupported skip
       ;; below, and inside an all-of / any-of that truthy :SKIP read as
       ;; satisfied: 113 gate cases passed whatever their count (X2). A
       ;; wrong count carries :ASSERT-FAILURE up, to the same ledger a
       ;; false `assert' does (*QT3-KNOWN-ASSERT-FAILURES*).
       (let ((expected (parse-integer text))
             (got (qt3-result-item-count typed)))
         (if (= got expected)
             (values t (format nil "assert-count ~D" expected))
             (values nil (format nil "assert-count ~D (got ~D)" expected got) :assert-failure))))

      ;; A tag this harness does not evaluate checked NOTHING: a SKIP of
      ;; the :ASSERT-UNEVALUABLE kind, which an all-of / any-of never reads
      ;; as satisfied — the kind a non-evaluable `assert' carries (W4).
      ;; Until 2026-10-09 (X5) it was a kind-NIL :SKIP, truthy, so an
      ;; all-of passed on its other conjuncts and an any-of on it alone:
      ;; serialization-matches, assert-serialization-error and `not' passed
      ;; whatever the result (the X2 census). The same for this function's
      ;; own skips above — a type it cannot parse or resolve, expected XML
      ;; it cannot read.
      (t
       (values :skip (format nil "~A (unsupported assertion)" tag) :assert-unevaluable)))))

;;; ===================================================================
;;; Updated test runner — uses parser + IR evaluator
;;; ===================================================================
;;;
;;; The legacy local IR evaluator this section once held (eval-xpath-ir,
;;; eval-for-bindings, eval-quantified, check-instance-of,
;;; resolve-qt3-function, resolve-function-symbol) is gone
;;; (2026-08-25, item-3 xnum sweep): eval-qt3-test-expr below has
;;; evaluated every case through the real engine (xeval:evaluate-xpath)
;;; since before that cluster had any caller left, so it was ~325 lines
;;; of unreachable code — confirmed via clgrep (zero callers into the
;;; cluster from anywhere in src/, test/, tools/) before deletion. Its
;;; removal is what let xnum+/-/*/xnum-mod finally leave src/xnum/
;;; xnum.lisp; see docs/typing-rung-scope.md §28.

(defstruct (qt3-environment-schemas (:constructor make-qt3-environment-schemas (vocabularies scope)))
  "An environment's <schema> vocabularies WITH the vocabulary scope they
   were walked into (XSD:*VOCABULARY-SCOPE*) — what an environment spec's
   :SCHEMAS is, passed whole to WITH-QT3-EVALUATION-CONTEXT, which binds
   both for the cases that use the environment.

   The scope is the point. Until 2026-10-11 QT3-ENVIRONMENT-SPEC walked
   every environment's schemas with no scope bound, so they landed in the
   image registry and stayed for the rest of the image: whatever ran
   later found them there by namespace. Two order dependences came of it
   (XSLT30TS json-to-xml-typed-001..007 after QT3 fn/analyze-string; the
   engine's own analyze-string schema re-declared over an environment's),
   and eighteen cases passed only because a schema their environment's
   schema xs:imports was findable through the registry
   (XSD:FIND-VOCABULARY), which the in-scope list they were handed does
   not hold. The scope holds exactly those, and ends with the
   environment."
  vocabularies
  scope)

(defstruct (qt3-environment-refusal (:constructor make-qt3-environment-refusal (condition)))
  "An environment whose <schema> was REFUSED while it was walked — a
   DOM:SKIPPED-REC-FEATURE-REFUSED, which only *STRICT-READINGS* makes —
   in place of its QT3-ENVIRONMENT-SCHEMAS: CONDITION is the refusal, and
   binding the environment's schemas for a case re-signals it
   (ENVIRONMENT-SCHEMA-BINDINGS), so the refusal is the case's result.
   Until internal record of 2026-11-14 (decision of 2026-11-14) the schema was dropped as one that will
   not load, and the case ran without it (XQDY0084, `no top-level
   declaration'). A schema that errs any other way is still dropped."
  condition)

(defstruct (qt3-environment-invalid-source
            (:constructor make-qt3-environment-invalid-source (sources)))
  "An environment one of whose <source validation=\"strict\"> documents FAILED
   strict validation against the environment's schemas, in place of its
   QT3-ENVIRONMENT-SCHEMAS: SOURCES is a list of (FILE VIOLATION…), one per
   failing source, the violations the validator gave. Binding the
   environment's schemas for a case signals QT3-INVALID-ENVIRONMENT-SOURCE
   (ENVIRONMENT-SCHEMA-BINDINGS), which each case runner records as a FAIL
   whatever the case expects (internal record of 2026-11-23, decision of 2026-11-23). The catalogue's
   validationAttr: the source `is to be validated against the schema defined
   for that environment' (catalog-schema.xsd), and a strict assessment that
   finds it invalid leaves no environment to run the case in. Until internal record of 2026-11-23
   every validated source was assessed LAX and the violations were dropped,
   an error inside the assessment falling back to the unvalidated parse."
  sources)

(define-condition qt3-invalid-environment-source (error)
  ((sources :initarg :sources :reader qt3-invalid-environment-source-sources))
  (:report (lambda (c stream)
             (format stream "environment source validation=strict failed:~{ ~{~a:~@{ ~a~^;~}~}~^ |~}"
                     (qt3-invalid-environment-source-sources c))))
  (:documentation
   "Signalled for a case whose environment holds a source that failed
    strict validation (QT3-ENVIRONMENT-INVALID-SOURCE). Not an XPath error
    and carrying no error code, so no expected-error assertion can pass on
    it: the case runners record it as a FAIL before their ERROR clause."))

(defun environment-schema-bindings (schemas)
  "The two values WITH-QT3-EVALUATION-CONTEXT binds from its SCHEMAS
   argument: the in-scope schema vocabularies, and the vocabulary scope to
   evaluate under. SCHEMAS is an environment's QT3-ENVIRONMENT-SCHEMAS —
   its vocabularies and the scope they were walked into — or a plain list
   of vocabularies from a caller that walked its own (a unit test), which
   are in scope as given, under whatever scope is already bound. An
   environment whose schema was refused while walked (a
   QT3-ENVIRONMENT-REFUSAL) re-signals that refusal here, as the case's
   result (internal record of 2026-11-14, decision of 2026-11-14). One whose source failed strict
   validation (a QT3-ENVIRONMENT-INVALID-SOURCE) signals
   QT3-INVALID-ENVIRONMENT-SOURCE, the case's recorded failure (internal record of 2026-11-23)."
  (cond ((qt3-environment-refusal-p schemas)
         (error (qt3-environment-refusal-condition schemas)))
        ((qt3-environment-invalid-source-p schemas)
         (error 'qt3-invalid-environment-source
                :sources (qt3-environment-invalid-source-sources schemas)))
        ((qt3-environment-schemas-p schemas)
         (values (qt3-environment-schemas-vocabularies schemas)
                 (qt3-environment-schemas-scope schemas)))
        (t (values schemas cl-xml-vocabularies/xsd:*vocabulary-scope*))))

(defvar *qt3-current-default-collation* nil
  "The URI of the default collation the current case's environment
   declares (`<collation uri=… default=\"true\"/>'), or NIL when it
   declares none. Bound per case by RUN-QT3-TEST-SET from
   QT3-CASE-DEFAULT-COLLATION; WITH-QT3-EVALUATION-CONTEXT puts it into
   effect for the query's evaluation, on both routes. Until 2026-10-10
   (K3) the driver read no environment collation, so QT3
   fo-test-fn-compare-002 and -004 compared under the codepoint
   collation and failed, while the same calls with the collation passed
   explicitly answered as expected. DECLARED HERE, above
   WITH-QT3-EVALUATION-CONTEXT, its first reader.")

(defun qt3-environment-default-collation (env)
  "The URI of the default collation the <environment> element ENV declares
   (`<collation uri=… default=\"true\"/>'), or NIL.
   XPath 3.1 §2.1.1 Static Context: `[Definition: Default collation. This
   identifies one of the collations in statically known collations as the
   collation to be used by functions and operators for comparing and
   ordering values of type xs:string and xs:anyURI (and types derived from
   them) when no explicit collation is specified.]'"
  (let ((c (find "true" (qt3-children env "collation")
                 :key (lambda (c) (qt3-attr c "default")) :test #'equal)))
    (and c (qt3-attr c "uri"))))

(defun qt3-set-default-collations (root)
  "((NAME . URI) …) for the named environments of the test set ROOT that
   declare a default collation (QT3-ENVIRONMENT-DEFAULT-COLLATION) — read
   ONCE per set, so a case naming an environment by `ref' looks it up
   rather than walking the set's children again (2026-10-10: the per-case
   walk put prod/TryCatchExpr over its consing ceiling, fn/abs +20%).
   catalog.xml's shared environments declare no collation in this corpus
   (qt3tests 83993587), so they are not read."
  (loop for env in (qt3-children root "environment")
        for uri = (qt3-environment-default-collation env)
        when uri collect (cons (qt3-attr env "name") uri)))

(defun qt3-case-default-collation (tc set-collations)
  "The URI of the default collation TC's environment declares, or NIL: its
   own <environment>'s, or, for one that names its environment by `ref',
   that environment's in SET-COLLATIONS (QT3-SET-DEFAULT-COLLATIONS)."
  (let ((env (qt3-child tc "environment")))
    (when env
      (let ((ref (qt3-attr env "ref")))
        (if ref
            (cdr (assoc ref set-collations :test #'equal))
            (qt3-environment-default-collation env))))))

(defmacro with-qt3-environment-schemas ((schemas) &body body)
  "BODY with the environment's <schema> vocabularies as the in-scope schema
   types (EVAL:*IN-SCOPE-SCHEMA-VOCABULARIES*) and the scope they were walked
   into (XSD:*VOCABULARY-SCOPE*) — the static-context half of
   WITH-QT3-EVALUATION-CONTEXT, which binds it around the query. The
   assertions are bound by it too: the QT3 catalogue writes them in the
   environment's static context (QT3-ASSERTION-NAMESPACES makes the same
   point for its namespaces), so `<assert-type>Q{…userDefinedTypes}hatsize'
   names the environment's type. Until 2026-10-08 the assertions ran outside
   it and such a type was `not resolvable' — a skip (internal record of 2026-10-26 S8, QT4
   choice-type-200, -201, -206)."
  (let ((bindings (gensym "SCHEMA-BINDINGS")))
    `(let* ((,bindings (multiple-value-list (environment-schema-bindings ,schemas)))
            (cl-xml-vocabularies/eval:*in-scope-schema-vocabularies* (first ,bindings))
            (cl-xml-vocabularies/xsd:*vocabulary-scope* (second ,bindings)))
       ,@body)))

(defmacro with-qt3-evaluation-context ((&key uri-map base-dir decimal-formats
                                             schemas)
                                       &body body)
  "Establish the dynamic context a QT3 case is evaluated in.

   Extracted from `eval-qt3-test-expr` when the XQuery band arrived
   (2026-08-18): the XPath and XQuery front ends must see the SAME
   context or the two halves of the suite are not comparable, and the
   surest way to guarantee that is for there to be one definition of
   it. URI-MAP carries the `<resource>`/`<source uri>` overrides so
   `fn:doc` and `fn:unparsed-text` hit local fixtures; BASE-DIR sets
   the static base URI; DECIMAL-FORMATS populates the registry
   `fn:format-number` reads; SCHEMAS (arc 5) are the environment's
   `<schema>` vocabularies, which ARE the static context's in-scope
   schema types — the same role, through the same variable, that
   xsl:import-schema plays for a stylesheet. The default collation is the
   environment's when it declares one (*QT3-CURRENT-DEFAULT-COLLATION*,
   2026-10-10), bound around the query and not around its assertions;
   the schemas are bound around both (WITH-QT3-ENVIRONMENT-SCHEMAS)."
  (let ((formats (gensym "FORMATS")))
    ;; The environment's schemas AND the scope they were walked into
    ;; (ENVIRONMENT-SCHEMA-BINDINGS): a schema one of them xs:imports is
    ;; found through that scope, not through the image registry.
    `(with-qt3-environment-schemas (,schemas)
       (let* ((cl-xml-vocabularies/collation:*default-collation*
                (if *qt3-current-default-collation*
                    (cl-xml-vocabularies/collation:resolve-collation
                     *qt3-current-default-collation* :base-uri ,base-dir)
                    cl-xml-vocabularies/collation:*default-collation*))
              (,formats ,decimal-formats)
              (cl-xml-vocabularies/fn::*decimal-formats-registry*
                (when ,formats
                  (let ((h (make-hash-table :test 'equal)))
                    (loop for (name . df) in ,formats
                          do (setf (gethash name h) df))
                    h)))
              (cl-xml-vocabularies/fn:*uri-resource-overrides* ,uri-map)
              (cl-xml-vocabularies/fn:*xpath-runtime*
                (let ((rt (cl-xml-vocabularies/fn:copy-xpath-runtime
                            cl-xml-vocabularies/fn:*xpath-runtime*)))
                  (when ,base-dir
                    (setf (cl-xml-vocabularies/fn::xpath-runtime-xslt-base-uri rt)
                          ,base-dir))
                  rt)))
         ,@body))))

(defun qt3-default-element-namespace (namespaces)
  "The DEFAULT element namespace an environment declares — its
   `<namespace prefix=\"\" uri=…/>' — or \"\" (no namespace) when none.
   The catalog writes the default as an empty prefix; the static context
   keeps it apart from the prefixes. Until 2026-09-28 it was passed as a
   ( \"\" . uri) PREFIX binding, which nothing reads as the default, and
   bare XPath's any-namespace leniency answered instead (fn-nilled-33 …
   under `nillable', whose instance is in that namespace)."
  (or (cdr (assoc "" namespaces :test #'equal)) ""))

(defun qt3-environment (context-item variables namespaces)
  "The evaluation environment for a case, or NIL when the case needs
   none (the default environment is then used). The empty prefix is the
   DEFAULT element namespace (QT3-DEFAULT-ELEMENT-NAMESPACE), bound by
   the caller, not a prefix binding."
  (let ((prefixes (remove "" namespaces :key #'car :test #'equal)))
    (when (or context-item variables prefixes)
      (xeval:make-environment :context-item context-item
                              :variables variables
                              :namespace-bindings prefixes))))

(defvar *qt3-ir-shape* (list :violations '() :heads '() :validated 0)
  "What the IR shape validator (src/eval/ir-shape.lisp) found over
   every expression this driver parsed: a plist of :violations (the
   (HEAD KIND DETAIL) triples, most recent first), :heads (every head
   seen, deduplicated on read) and :validated (expressions walked).
   Recorded by EVAL-QT3-TEST-EXPR in the same pass as the evaluation;
   read by test/ir-shape-suite.lisp, so the gate's ir-shape-conformance
   suite adds no corpus pass.")

(defvar *qt3-ir-shape-bytes* 0
  "Bytes the IR shape recording has consed in this image, to the byte
   (BYTES-CONSED-EXACTLY around it in EVAL-QT3-TEST-EXPR): the second
   parse and the VALIDATE-IR-TREE walk. RUN-QT3-ALL-IMPLEMENTED reads it
   before and after each set and leaves the difference out of the set's
   *QT3-CONSING* figure (internal record of 2026-11-10, David's decision of 2026-11-10): the recording
   is the harness's cost, not the engine's — 26% of fn/compare.xml and
   32% of fn/dateTime.xml in gate order at 6be02b4c (internal record of 2026-11-10 S1,
   internal record of 2026-11-10 S1).")

(defun eval-qt3-test-expr (test-expr &key context-item variables uri-map
                                          base-dir namespaces decimal-formats
                                          schemas)
  "Parse and evaluate a QT3 test expression using the eval module.
   CONTEXT-ITEM is the context node (.); VARIABLES the environment's
   <param> bindings; URI-MAP the <resource>/<source uri> overrides
   bound around evaluation so fn:doc / fn:unparsed-text hit local
   fixtures; SCHEMAS the environment's in-scope schema vocabularies."
  ;; The IR shape recording (src/eval/ir-shape.lisp): parse the
  ;; expression once more and validate the tree. A parse that fails
  ;; is the evaluation's business (the case may expect a static
  ;; error), so it is not a violation here. Cheap beside evaluation,
  ;; and it puts every QT3 expression under the shape column. Its bytes
  ;; are read exactly into *QT3-IR-SHAPE-BYTES*, which the set's consing
  ;; figure leaves out (internal record of 2026-11-10).
  (when (fboundp 'xeval::validate-ir-tree)
    (let ((before (bytes-consed-exactly)))
      (handler-case
          (multiple-value-bind (violations heads legacy)
              (xeval::validate-ir-tree (cl-xml-vocabularies/parser::parse-xpath test-expr))
            (setf (getf *qt3-ir-shape* :violations)
                  (nconc violations (getf *qt3-ir-shape* :violations))
                  (getf *qt3-ir-shape* :heads)
                  (nconc heads (getf *qt3-ir-shape* :heads)))
            (incf (getf *qt3-ir-shape* :validated))
            ;; Calls in the pre-:call spelling — the ratchet the call-head
            ;; migration (2026-09-17) drives to zero.
            (incf (getf *qt3-ir-shape* :legacy-calls 0) legacy))
        (error () nil))
      (incf *qt3-ir-shape-bytes* (- (bytes-consed-exactly) before))))
  (with-qt3-evaluation-context (:uri-map uri-map :base-dir base-dir
                                :decimal-formats decimal-formats
                                :schemas schemas)
    (let ((env (qt3-environment context-item variables namespaces))
          (nav:*default-element-namespace* (qt3-default-element-namespace namespaces)))
      (if env
          (xeval:evaluate-xpath test-expr :environment env)
          (xeval:evaluate-xpath test-expr)))))

;;; ===================================================================
;;; The XQuery band — cases reached through XQueryX rather than text
;;; ===================================================================
;;;
;;; ~8,900 QT3 cases are marked XQuery-only, and this driver has always
;;; skipped them by construction: their `<test>` bodies are XQuery
;;; surface syntax and there is no surface-syntax parser. That was the
;;; correct call while it was the only one available, but it left the
;;; largest single band of the suite unmeasured.
;;;
;;; QT3 also ships `xqueryx/` — the same queries as XML, one file per
;;; case, machine-converted by the W3C. `xqx:translate-file` turns
;;; those into the engine's own IR (see src/xquery/xqueryx.lisp), so
;;; the band becomes runnable with no lexer and no grammar: same
;;; environment, same assertions, same result checking, different front
;;; end.
;;;
;;; The cases are counted into the ordinary run/pass/fail/skip totals,
;;; because they are ordinary test cases and the whole point is that
;;; they now count. `*qt3-xquery-tally*` additionally records them
;;; separately so the band's own progress is legible and can be
;;; ratcheted; it is a special variable rather than a fifth return
;;; value because `run-qt3-survey` appends its own timing value with
;;; `multiple-value-call`, and a new return value would silently
;;; displace it.

(defparameter *qt3-run-xquery-band* :gated
  "How much of the XQuery band to run through the XQueryX translator.

     :gated  — only sets listed in `*qt3-xquery-band-sets*` (default)
     t       — every set, failures and all (survey mode)
     nil     — none; the pre-2026-08-18 behaviour

   The default is `:gated` for the same reason `*qt3-implemented-sets*`
   exists: this project's ratchet convention admits a set to the gate
   only when it passes with ZERO failures, so coverage can grow but a
   failure is never tolerated. Running the whole band in the gate
   would import ~425 genuine conformance failures at once and turn a
   green gate into a permanently red one, which is how a gate stops
   being read. Surveying with `t` is how the list grows.")

(defparameter *qt3-xquery-band-sets*
  '(
    "app/FunctxFn.xml" ; 95
    "app/UseCaseNLP.xml" ; 6
    "app/UseCaseSEQ.xml" ; 4
    "app/UseCaseSTRING.xml" ; 3
    "array/flatten.xml" ; 3
    "array/get.xml" ; 1
    "array/head.xml" ; 1
    "array/insert-before.xml" ; 3
    "array/join.xml" ; 1
    "array/put.xml" ; 3
    "array/remove.xml" ; 1
    "array/subarray.xml" ; 2
    "array/tail.xml" ; 1
    "fn/abs.xml" ; 5
    "fn/available-environment-variables.xml" ; 1
    "fn/avg.xml" ; 1
    "fn/boolean.xml" ; 5
    "fn/codepoint-equal.xml" ; 6
    "fn/codepoints-to-string.xml" ; 6
    "fn/contains-token.xml" ; 7
    "fn/contains.xml" ; 8
    "fn/count.xml" ; 241
    "fn/distinct-values.xml" ; 14
    "fn/empty.xml" ; 2
    "fn/error.xml" ; 7
    "fn/exactly-one.xml" ; 4
    "fn/exists.xml" ; 2
    "fn/filter.xml" ; 2
    "fn/fold-left.xml" ; 9
    "fn/fold-right.xml" ; 5
    "fn/for-each.xml" ; 2
    "fn/format-date.xml" ; 1
    "fn/format-time.xml" ; 3
    "fn/function-arity.xml" ; 2
    "fn/function-name.xml" ; 3
    "fn/innermost.xml" ; 4
    "fn/iri-to-uri.xml" ; 1
    "fn/last.xml" ; 15
    "fn/matches.xml" ; 3
    "fn/max.xml" ; 19
    "fn/min.xml" ; 19
    "fn/namespace-uri-for-prefix.xml" ; 27
    "fn/namespace-uri-from-QName.xml" ; 4
    "fn/namespace-uri.xml" ; 17
    "fn/nilled.xml" ; 33
    ;; 3: -11 (Unicode 5.2), -11-6-0, -11-6-2, XQuery-only (spec XQ10+). U2
    ;; (ccc74eb3) met their unicode-version dependency, which uncovered
    ;; :XQUERY-ONLY behind it, and measured them passing under band T; the
    ;; gate runs :GATED, so until the set was listed here (2026-10-23) they
    ;; were skipped in the gate while the skip ceiling said they ran.
    "fn/normalize-unicode.xml" ; 3
    "fn/not.xml" ; 3
    "fn/one-or-more.xml" ; 3
    "fn/outermost.xml" ; 5
    "fn/path.xml" ; 5
    "fn/random-number-generator.xml" ; 3
    "fn/replace.xml" ; 1
    "fn/resolve-QName.xml" ; 23
    "fn/reverse.xml" ; 4
    "fn/root.xml" ; 26
    "fn/string-join.xml" ; 5
    "fn/subsequence.xml" ; 1
    "fn/tail.xml" ; 1
    "fn/timezone-from-date.xml" ; 5
    "fn/tokenize.xml" ; 1
    "fn/unordered.xml" ; 1
    "fn/zero-or-one.xml" ; 2
    "map/for-each.xml" ; 1
    "misc/ErrorsAndOptimization.xml" ; 1
    "misc/Surrogates.xml" ; 15
    ;; misc/XMLEdition.xml moved to *QT3-XQUERY-BAND-BOOKED* 2026-10-15
    ;; (X11): its xml-version 1.1 cases run now, three booked by name
    ;; (four with XML11-c0-001; the booking emptied 2026-10-21, day6 item 00)
    "op/QName-equal.xml" ; 2
    "op/add-dayTimeDuration-to-date.xml" ; 5
    "op/add-dayTimeDuration-to-dateTime.xml" ; 3
    "op/add-dayTimeDuration-to-time.xml" ; 2
    "op/add-dayTimeDurations.xml" ; 19
    "op/add-yearMonthDuration-to-date.xml" ; 3
    "op/add-yearMonthDuration-to-dateTime.xml" ; 3
    "op/add-yearMonthDurations.xml" ; 3
    "op/base64Binary-equal.xml" ; 3
    "op/base64Binary-greater-than.xml" ; 4
    "op/base64Binary-less-than.xml" ; 4
    "op/boolean-equal.xml" ; 6
    "op/boolean-greater-than.xml" ; 10
    "op/boolean-less-than.xml" ; 10
    "op/date-equal.xml" ; 8
    "op/date-greater-than.xml" ; 9
    "op/date-less-than.xml" ; 9
    "op/dateTime-equal.xml" ; 10
    "op/dateTime-greater-than.xml" ; 8
    "op/dateTime-less-than.xml" ; 8
    "op/dayTimeDuration-greater-than.xml" ; 18
    "op/dayTimeDuration-less-than.xml" ; 12
    "op/divide-dayTimeDuration.xml" ; 18
    "op/divide-yearMonthDuration.xml" ; 2
    "op/duration-equal.xml" ; 14
    "op/except.xml" ; 47
    "op/gMonth-equal.xml" ; 6
    "op/gYear-equal.xml" ; 6
    "op/gYearMonth-equal.xml" ; 6
    "op/hexBinary-equal.xml" ; 3
    "op/hexBinary-greater-than.xml" ; 4
    "op/hexBinary-less-than.xml" ; 4
    "op/intersect.xml" ; 43
    "op/is-same-node.xml" ; 16
    "op/multiply-dayTimeDuration.xml" ; 14
    "op/multiply-yearMonthDuration.xml" ; 4
    "op/numeric-add.xml" ; 24
    "op/numeric-divide.xml" ; 21
    "op/numeric-equal.xml" ; 18
    "op/numeric-greater-than.xml" ; 26
    "op/numeric-less-than.xml" ; 29
    "op/numeric-mod.xml" ; 8
    "op/numeric-multiply.xml" ; 31
    "op/numeric-subtract.xml" ; 13
    "op/numeric-unary-minus.xml" ; 4
    "op/numeric-unary-plus.xml" ; 3
    "op/string-equal.xml" ; 6
    "op/subtract-dayTimeDuration-from-date.xml" ; 2
    "op/subtract-dayTimeDuration-from-dateTime.xml" ; 2
    "op/subtract-dayTimeDuration-from-time.xml" ; 1
    "op/subtract-dayTimeDurations.xml" ; 24
    "op/subtract-yearMonthDuration-from-date.xml" ; 2
    "op/subtract-yearMonthDuration-from-dateTime.xml" ; 2
    "op/subtract-yearMonthDurations.xml" ; 2
    "op/time-equal.xml" ; 6
    "op/time-greater-than.xml" ; 6
    "op/time-less-than.xml" ; 6
    "op/to.xml" ; 2
    "op/union.xml" ; 54
    "op/yearMonthDuration-greater-than.xml" ; 6
    "op/yearMonthDuration-less-than.xml" ; 6
    "prod/AxisStep.abbr.xml" ; 2
    "prod/AxisStep.following-sibling.xml" ; 7
    "prod/AxisStep.following.xml" ; 4
    "prod/AxisStep.preceding-sibling.xml" ; 10
    "prod/AxisStep.preceding.xml" ; 8
    "prod/BoundarySpaceDecl.xml" ; 24
    "prod/Comment.xml" ; 18
    "prod/CompCommentConstructor.xml" ; 26
    "prod/CompTextConstructor.xml" ; 36
    "prod/ContextItemExpr.xml" ; 2
    "prod/CurlyArrayConstructor.xml" ; 3
    "prod/ExtensionExpr.xml" ; 45 — zero failures since 2026-10-08 (was 45/1:
                             ; K-ExtensionExpression-4 is spec XQ10 only)
    "prod/GeneralComp.eq.xml" ; 74
    "prod/GeneralComp.ge.xml" ; 54
    "prod/GeneralComp.gt.xml" ; 51
    "prod/GeneralComp.le.xml" ; 51
    "prod/GeneralComp.lt.xml" ; 59
    "prod/GeneralComp.ne.xml" ; 51
    "prod/GroupByClause.xml" ; 30
    "prod/IfExpr.xml" ; 13
    "prod/InlineFunctionExpr.xml" ; 1
    "prod/LetClause.xml" ; 66
    "prod/Lookup.xml" ; 11
    "prod/MapConstructor.xml" ; 20
    "prod/NamedFunctionRef.xml" ; 10
    "prod/NodeTest.xml" ; 5
    "prod/OrExpr.xml" ; 42
    "prod/ParenthesizedExpr.xml" ; 6
    "prod/PositionalVar.xml" ; 33
    "prod/Predicate.xml" ; 40
    "prod/QuantifiedExpr.xml" ; 42
    "prod/ReturnClause.xml" ; 6
    "prod/SquareArrayConstructor.xml" ; 3
    "prod/StringConstructor.xml" ; 29
    "prod/SwitchExpr.xml" ; 15
    "prod/TreatExpr.xml" ; 11
    "prod/UnaryLookup.xml" ; 5
    "prod/VersionDecl.xml" ; 15
    "prod/WhereClause.xml" ; 78
    "ser/method-xhtml.xml" ; 36
    "xs/anyURI.xml" ; 4
    "xs/error.xml" ; 15
    "xs/normalizedString.xml" ; 1
    "xs/numeric.xml" ; 1
    "xs/token.xml" ; 1
    ;; op/same-key.xml joined 2026-10-08 (E1c): its band did not finish while
    ;; map:put copied the whole table (same-key-023's 421,875 puts, ~4.7 h
    ;; projected); with the persistent map it runs 17/17 in 3.7 s.
    "op/same-key.xml" ; 17
    ;; joined 2026-10-09 (Q3, the band survey): clean band-on in the gate's
    ;; order, and their main-pass consing stays under its ceiling
    "fn/static-base-uri.xml" ; 13
    "prod/Literal.xml" ; 56
    "prod/PathExpr.xml" ; 9
    "prod/StepExpr.xml" ; 55
    ;; joined 2026-10-10 (W3): band 19/6 -> 25/0 once function conversion
    ;; refused xs:untypedAtomic for a schema's namespace-sensitive type
    ;; (XPTY0117) and accepted a validated node's typed value of one; its
    ;; skip ceiling moves 46 -> 21 with it (test/skip-ceilings.lisp)
    "prod/CastExpr.xml" ; 25
    ;; joined 2026-10-10 (G1) with their sets' admission to
    ;; *QT3-IMPLEMENTED-SETS*: in no gate list until then, clean band-on
    ;; after the gate-order pass
    "app/XMark.xml" ; 21
    "fn/matches.re.xml" ; 4
    ;; joined 2026-10-10 (H1) with their sets' admission to
    ;; *QT3-IMPLEMENTED-SETS*, moved from *QT3-XQUERY-BAND-BOOKED*, where
    ;; each was judged booking nothing
    "fn/format-number.xml" ; 15
    "fn/generate-id.xml" ; 8
    ;; joined 2026-10-10 (H2): gated sets whose XQuery cases no suite
    ;; judged. fn/id's band was clean as it stood (31/0, after C5 and X3);
    ;; prod/AxisStep's 109/3 -> 112/0 once K2-Axes-68, -70 and Axes112 ran
    ;; their own text (H2a, +READER-CORPUS-CATALOGUE-REVISIONS+). Skip
    ;; ceilings move with them (test/skip-ceilings.lisp).
    "fn/id.xml" ; 31
    "prod/AxisStep.xml" ; 112
    ;; joined 2026-10-15 (DQ4, David's D14) with their sets' admission to
    ;; *QT3-IMPLEMENTED-SETS*: every case passes band on; Demos' itunes is
    ;; kept out (+QT3-CASES-KEPT-OUT+). Measured: Demos 10.7 s, 15.4 GB
    ;; consed; CatalogCheck 8.0 s, 7.7 GB
    "app/Demos.xml" ; 4
    "app/CatalogCheck.xml" ; 14
    )
  "Test-sets whose XQuery band passes with NO failures, and the case
   count each contributes (2026-08-18 measurement).

   Populated by measurement, never by hand — `run-qt3-xquery-survey`
   prints this list ready to paste. Same contract as
   `*qt3-implemented-sets*`: a skip is a known limit and is tracked; a
   failure is the engine disagreeing with the spec and is not
   tolerated, so a set joins only when its band is clean.

   73 sets, 737 cases (2026-08-18, third measurement; 68/712 at
   admission). The counts are comments rather than data because they
   are evidence of the measurement, not inputs to it — if one drifts,
   the set's membership is what needs rechecking.

   ▶ The backlog is the other 38 sets, which run 1,238 passes against
   300 failures (was 43 sets, 1,152/425). Those failures are genuine
   XQuery-surface conformance gaps, not translator faults. The
   largest remaining: `base-uri` (35), `NamedFunctionRef` (33),
   `deep-equal` (32), `in-scope-prefixes` (23), `TryCatchExpr` (19).

   ▶ `TryCatchExpr` was 110 failures and is now 19; what it cost is
   recorded in narrative/xqueryx-translator-2026-08.md, because the
   shape of the mistake generalises. Four of the five defects were
   ONE module rebuilding a shape another module owns — a catch list
   read with the name reader, an order-by spec wrapped one list too
   deep, a typeswitch case built by hand in the wrong argument order,
   and argument conventions that only ever applied to `fn:`.

   REGENERATED 2026-10-08 from a survey, ON THE SETS' GATE ORDER: every set
   whose band ran clean (fail 0, pass > 0) in RUN-QT3-XQUERY-SURVEY's loop was
   then checked by binding this list to old ∪ candidates and running the
   gate's main pass (RUN-QT3-RATCHET-REPORT) with the band outcome log bound;
   all 96 were clean there too, and joined (171 sets now).
   prod/BoundarySpaceDecl moved here from *QT3-XQUERY-BAND-BOOKED*, where its
   list was empty. op/same-key was kept OUT because its band run did not
   terminate; it joined once map:put stopped copying the map (172 sets).")

(defun qt3-band-enabled-p (test-set-file)
  (case *qt3-run-xquery-band*
    ((nil) nil)
    ((:gated) (and (member test-set-file *qt3-xquery-band-sets* :test #'string=) t))
    (t t)))

(defvar *qt3-band-outcome-log* nil
  "When bound to a cell (a CONS whose CAR is a list),
   RUN-QT3-CASE-VIA-XQUERYX pushes (SET-FILE CASE-NAME OUTCOME) onto it
   for every XQuery-band case it runs — the per-case record the booked
   band (`*qt3-xquery-band-booked*`) is judged against. Added 2026-10-08;
   NIL, the default, records nothing.

   DECLARED HERE, above QT3-BAND-OUTCOMES, its first binder: a special
   bound above its defvar is a LEXICAL binding when the file compiles, and
   the case runner then pushed onto the global NIL — the booking seeded
   empty and the gate suite judged nothing (2026-10-08, H0).")

(defparameter *qt3-xquery-band-booked*
  '(
  ;; app/FunctxFunctx.xml joined 2026-10-10 (W1): its band went 598/29 ->
  ;; 627/0 once duration div duration answered the xs:decimal F&O 3.1
  ;; §8.4.10 and F&O 3.1 §8.4.5 declare (every functx
  ;; total-*-from-duration function returns `as xs:decimal?'). Judged
  ;; here, booking nothing, for fn/format-number's reason: it is not in
  ;; *QT3-IMPLEMENTED-SETS*, so *QT3-XQUERY-BAND-SETS* would not run it.
  ("app/FunctxFunctx.xml")
  ;; prod/CastableExpr.xml joined 2026-10-10 (W2): its band went 95/10 ->
  ;; 105/0 once a cast to a union judged the union's own facets and left
  ;; its list members to a supplied string (F&O 3.1 §19.3.5,
  ;; EVAL::CAST-TO-UNION-TYPE). Not in *QT3-IMPLEMENTED-SETS*, so judged
  ;; here, booking nothing.
  ("prod/CastableExpr.xml")
  ("prod/InstanceofExpr.xml"
   ;; booked 2026-10-10 (W4): 31 pass, 5 fail, each classified.
   ;; instanceof136-141 un-booked the day they were booked: function-test
   ;; subtyping through a user union's membership (XPath 3.1 §2.5.6.2,
   ;; EVAL::ATOMIC-ITEM-TYPE-SUBTYPE-P).
   ;; instanceof113, -114, -115, -120 (a SequenceType naming a union
   ;; derived by restriction is XPST0051, XPath 3.1 §2.5.5.2) were booked
   ;; here against a base without T2; retired at integration 2026-10-10,
   ;; T2 having landed.
   ;; two static errors, XPST0017 (s:gYearMonth names no function) and
   ;; XPST0051 (s:restrictedUnion); the catalogue lists XPST0051 alone and
   ;; we raise XPST0017. XQuery 3.1 §2.3.1 Kinds of Errors: "If more than
   ;; one error is present … then any non-empty subset of these errors
   ;; may be reported" — conformant either way, so booked, not reordered.
   ;; UN-BOOKED 2026-12-10 (internal record of 2026-12-10, decision of 2026-12-09): an accepted answer,
   ;; +QT-ACCEPTED-ANSWERS+ (internal record of 2026-12-09 inventory T043)
   )
  ;; misc/XMLEdition.xml booked 2026-10-15 (X11, X3) its three xml-version
  ;; 1.1 line endings and XML11-c0-001, each failing through an XQueryX
  ;; conversion made under XML 1.0 rules. EMPTIED 2026-10-21 (David, day6
  ;; item 00, option (a)): the four run from their text through the XQuery
  ;; reader (+QT3-XQUERYX-CONVERSIONS-NOT-THE-ORACLE+) and pass, 17/17.
  ("misc/XMLEdition.xml")
  ("misc/CombinedErrorCodes.xml"
   ;; booked 2026-10-10 (H2): its band, judged by no suite until then, went
   ;; 129/3 -> 131/1 (XQST0088_2, H2b; XQST0085, H2c).
   ;; `$x/b/(foo:something(position()))/a' — the inner step's evaluations
   ;; return 1 for one b and <a/> for the other, and XQuery 3.1 §3.3.1.1
   ;; Path operator says of exactly that: `If the multiple evaluations of E2
   ;; return at least one node and at least one non-node, a type error is
   ;; raised [err:XPTY0018]'. We raise XPTY0018; the catalogue lists only
   ;; XPTY0019, the outer step's error for the same mixed sequence (`if the
   ;; result is not a (possibly empty) sequence S of nodes'), which a
   ;; processor that streams the inner step into the outer one meets first.
   ;; XQuery 3.1 §2.3.1 Kinds of Errors: `If more than one error is present
   ;; … any non-empty subset of these errors may be reported' — conformant
   ;; either way, so booked, not reordered (instanceof117's reason).
   ;; UN-BOOKED 2026-12-10 (internal record of 2026-12-10, decision of 2026-12-09): an accepted answer,
   ;; +QT-ACCEPTED-ANSWERS+ (internal record of 2026-12-09 inventory T043)
   )
  ;; ser/method-html.xml joined 2026-10-16 (Q3R): in no list until then,
  ;; so its passes were judged nowhere. Measured on 8b3f395b + Q3R-0 +
  ;; Q3R-1, band on: 64 run, 64 pass — the 15 stale [xq] conversions read
  ;; from their XQuery text since DQ3, -56 since D1, -57 by David's reading
  ;; beyond the REC (2026-10-16; %SUPPRESS-INDENTATION-MATCH-P, warned,
  ;; refused under *STRICT-READINGS*). All XQuery route — its XPath route
  ;; runs nothing (*QT3-XPATH-ROUTE-UNJUDGED*) — so judged here, booking
  ;; nothing.
  ("ser/method-html.xml")
  ;; fn/format-number.xml was judged here, booking nothing, from 2026-10-09
  ;; (D1) until 2026-10-10 (H1), when it joined *QT3-IMPLEMENTED-SETS* and
  ;; its band *QT3-XQUERY-BAND-SETS*.
  ("prod/Annotation.xml")
  ("prod/BaseURIDecl.xml"
   ;; 25 cases un-booked 2026-10-08, when `declare base-uri' became the
   ;; static base (test-xquery-reader-static-base-uri).
   ;; K2-BaseURIProlog-5 un-booked 2026-10-09 (T4): `declare base-uri ""'
   ;; resolves to the external base, which the driver set to the set's
   ;; DIRECTORY where the catalogue says the file holding the query's
   ;; text (QT3-QUERY-STATIC-BASE)
   )
  ("prod/ConstructionDecl.xml")
  ("prod/ConstructionDecl.schema.xml")
  ("prod/ContextItemDecl.xml"
   ;; contextDecl-016/017/055 un-booked 2026-10-08 (V1): an initializer's
   ;; singleton focus on the initial context item (XQuery 3.1 §4.17) —
   ;; fn:position(), and function-lookup's local-name#0
   ;; contextDecl-029/032/033/048/052 un-booked 2026-10-09 (S4,
   ;; test-xquery-reader-context-item-scope): the body's singleton focus,
   ;; item() as the default type checked against a default value too, and
   ;; XQST0113 for a library module's value.
   )
  ("prod/CopyNamespacesDecl.xml"
   ;; K-CopyNamespacesProlog-1, copynamespace-1 (XQST0055) and
   ;; copynamespace-7, -9, -16, -20 (no-preserve) un-booked 2026-10-08
   ;; (test-xquery-reader-copy-namespaces). K2-CopyNamespacesProlog-9,
   ;; copynamespace-3, -17, -18, -21, -22 un-booked 2026-10-09 (C2):
   ;; no-inherit (XQuery 3.1 §3.9.1.3) is a scope root on the copy
   ;; (XQ::PE-EMIT-COPY, DOM:PB-MARK-COPY-NOT-INHERITING), kept when the
   ;; copy is copied again (DOM::%PB-COPY-INHERITED).
   ;; K2-CopyNamespacesProlog-1 and -7 booked 2026-11-29 (internal record of 2026-11-29,
   ;; decision of 2026-11-29): assert-xml compares in-scope namespaces
   ;; (QT3-NAMESPACE-DIVERGENCE), and their results' differ — <b> holds
   ;; p, <c> holds unused, the expected neither (internal record of 2026-11-29 R3).
   ;; Both un-booked 2026-11-30 (internal record of 2026-11-30): the XQueryX translator reads
   ;; elementContent's <xqx:sequenceExpr><xqx:elementConstructor> as the
   ;; enclosed `{<b/>}' it is (the XQueryX 3.1 stylesheet), so b is a copy
   )
  ("prod/DecimalFormatDecl.xml"
   ;; all 30 un-booked 2026-10-08, when `declare decimal-format' reached
   ;; fn:format-number and was judged (test-xquery-reader-decimal-formats)
   )
  ("prod/DefaultCollationDecl.xml")
  ("prod/DefaultNamespaceDecl.xml"
   ;; K2-DefaultNamespaceProlog-12a un-booked 2026-10-09 (T3): `cast as
   ;; byte' in the XSL namespace is XQST0052, XQuery 3.1 §3.18.3 Cast and
   ;; XPath 3.1 §3.14.2 Cast alike — the cast door's code in every host
   ;; (EVAL::RESOLVE-CAST-TARGET-TYPE; test-xquery-reader-cast-unknown-type).
   ;; QT3 gives XQ10's XPST0051 to the XQ10-only twin, which this driver
   ;; skips (:OTHER-XQUERY-VERSION).
   )
  ("prod/EmptyOrderDecl.xml"
   ;; K-EmptyOrderProlog-3, emptyorderdecl-1 un-booked 2026-10-08: XQST0069
   ;; (test-xquery-reader-prolog-settings)
   )
  ("prod/FunctionDecl.xml"
   ;; K-FunctionProlog-34/35/51 un-booked 2026-10-08 (V1): a missing local:f
   ;; is XPST0017 now — the module runs with XQuery's predeclared prefixes
   ;; (XQuery 3.1 §4.13, CALL-IN-MODULE-NAMESPACES), so `local' is bound
   ;; and the evaluator no longer answers XPST0081
   ;; K-FunctionProlog-37/-38 and K2-FunctionProlog-38 un-booked 2026-10-09
   ;; (U1, test-xquery-reader-static-function-bodies): XPST0008 / XPST0017
   ;; in a body nothing calls — XQ::REQUIRE-RESOLVABLE-FUNCTION-BODIES
   )
  ("prod/ModuleImport.xml"
   ;; cbcl-module-002 un-booked 2026-10-08: a node a library constructs
   ;; takes the library's declared base (test-xquery-reader-static-base-uri)
   ;; K-ModuleImport-1, -2, modules-15, modules-emptyns un-booked 2026-10-08
   ;; (V2): an empty target namespace in a module import or a module
   ;; declaration is XQST0088 (XQuery 3.1 §4.12, §4.2) at
   ;; XQ:MODULE-DECLARATIONS — XQST0059/XQST0060 before.
   ;; modules-3 un-booked 2026-10-08 (V2): a variable reference whose
   ;; prefix no in-scope namespace binds is XPST0081 (XPath 3.1 Appendix F),
   ;; raised before the unbound-variable XPST0008
   )
  ("prod/NamespaceDecl.xml"
   ;; K2-NamespaceProlog-4, -8..-12 un-booked 2026-10-08 (F2): a prefix
   ;; bound to "" is no binding (XQuery 3.1 §4.13), so the call's prefix is
   ;; XPST0081 (EVAL::STATIC-PREFIX-BOUND-P)
   )
  ("prod/OptionDecl.xml"
   ;; K-OptionDeclarationProlog-5, optiondeclprolog-2 un-booked 2026-10-09
   ;; (X6): an option's prefix that nothing binds is XPST0081 (XQuery 3.1
   ;; §4.19, XQ:OPTION-EXPANDED-NAME).
   )
  ("prod/OptionDecl.serialization.xml"
   ;; Serialization-003, -004, -005, -023 un-booked 2026-10-09 (X6): output
   ;; declarations are read (XQuery 3.1 §2.2.4, XQ:OUTPUT-DECLARATIONS) —
   ;; XQST0108 / XQST0109 / XQST0110.
   ;;
   ;; Serialization-028 un-booked 2026-10-09 (S2): fn:serialize writes ONE
   ;; normalized document (Serialization 3.1 §2), so SEPM0004 sees both
   ;; elements under the doctype-system.
   ;;
   ;; DESIGN CALL (S2, 2026-10-09) — standalone="yes" over (<a/>, <b/>)
   ;; (026) and over "banana" (027): SEPM0009 where the case offers SEPM0004
   ;; (or a serialization WITH an XML declaration). fn:serialize omits the
   ;; declaration by default, and omit-xml-declaration with standalone is
   ;; SEPM0009, checked first; the cases assume query serialization keeps
   ;; the declaration. XQuery 3.1 C.1 makes that default implementation-
   ;; defined. Measured: query serialization defaulting omit-xml-declaration
   ;; to `no' passes both and moves no other QT3 outcome; checking SEPM0004
   ;; ahead of SEPM0009 instead breaks Serialization-031, -032. 027 passed
   ;; before S2 only because an all-atomic sequence skipped the method's
   ;; parameter checks.
   ;; Serialization-026, -027 un-booked 2026-10-09 (S2a): query
   ;; serialization keeps the XML declaration unless the query omits it —
   ;; XQuery 3.1 C.1's implementation-defined default, David's call
   ;; (XQ:SERIALIZE-QUERY-RESULT) — so standalone="yes" meets SEPM0004
   ;; rather than omit-xml-declaration's SEPM0009.
   )
  ("prod/OrderingModeDecl.xml"
   ;; K-DefaultOrderingProlog-3, orderDecl-1 un-booked 2026-10-08: XQST0065
   ;; (test-xquery-reader-prolog-settings)
   )
  ("prod/SchemaImport.xml"
   ;; Un-booked 2026-10-09 (V3), test-xquery-reader-schema-import:
   ;; schema-import-2, -3 — XQST0058 / XQST0057 (XQuery 3.1 §4.11) at
   ;; XQ:REFUSE-SCHEMA-IMPORT-CONFLICTS, XQST0059 before;
   ;; qischema072-01..04, qischema90703-err — XQDY0027 for XSD 1.1 Part 1
   ;; cvc-elt 2 (abstract), 5.2.2 (fixed), 4 (xsi:type override);
   ;; qischema040, -040a — an untypedAtomic converted to a schema's atomic
   ;; type is cast by that type (CAST-UNTYPED-TO-ATOMIC-TYPE), NaN before;
   ;; qischema041 — every location hint's resource is assembled.
   ;;
   ;; cbcl-default-attribute-1, cbcl-fixed-attribute-1 un-booked
   ;; 2026-10-09 (X4): the defaulted attribute was there for `@*' and not
   ;; for `@attr' — the scaffold's name-test walker
   ;; (NAV:SLICE-MATCHING-ATTRIBUTES) now asks the materializer on a miss.
   ;; qischema083 un-booked 2026-10-09 (R1): `not(in-scope-prefixes($result/*)
   ;; = "one")' was false. T2 read <two:two> nested in <one:one> as a COPY
   ;; inheriting `one'; it is not one — XQuery 3.1 §3.9.1.3: `Each nested
   ;; direct constructor is evaluated … The parent property of the resulting
   ;; node is then set to the newly constructed element node', and XQuery
   ;; 3.1 §3.9.4: `Copy-namespaces mode does not affect the namespace
   ;; bindings of a newly constructed element node.' A prefix the parent's
   ;; NAME implies is no binding of the child's
   ;; (XQ::PLACE-IN-CONSTRUCTOR-SCOPE).
   ;; qischema265 un-booked 2026-10-09 (C1b): a constructed element is
   ;; annotated xs:anyType under `declare construction preserve' (XQuery
   ;; 3.1 §3.9.1.3) — recorded once per constructed tree
   ;; (XQ::CONSTRUCTION-BUILDER; test-xquery-reader-construction-annotation)
   ;; qischema90631-err un-booked 2026-10-09 (C3): a simpleContent
   ;; restriction's facets are its {content type}'s (XSD 1.1 Part 1
   ;; §3.4.2.2, XSD::SIMPLE-CONTENT-RESTRICTION-TYPE), so -1234 against
   ;; minInclusive 0 is XQDY0027 (test-xquery-reader-simple-content-facets)
   )
  ("prod/VarDecl.xml"
   ;; vardeclwithtype-12 un-booked 2026-10-08 (W3): XQST0049 at the static door.
   ;; The rest un-booked 2026-10-08 (V1): vardeclwithtype-13,
   ;; K-InternalVariablesWith-5/13/14, K2-InternalVariablesWith-1 — a declared
   ;; type now matched (XPTY0004; both front ends dropped it);
   ;; K2-InternalVariablesWithout-11/12 — the predeclared `local' in an
   ;; initializer (XPST0017, not XPST0081). test-xquery-reader-variable-declarations.
   )
  ("prod/VarDecl.external.xml"
   ;; K2-ExternalVariablesWith-1..6, -20, -21 and K2-ExternalVariablesWithout-1,
   ;; -2 un-booked 2026-10-08 (W3): each declares one variable twice, now
   ;; XQST0049 at the static door both front ends ask (XQ:MODULE-DECLARATIONS).
   ;; extvardeclwithtype-23 un-booked 2026-10-08: CONSTRUCTOR-FORM-P took
   ;; the step argument of local:isComplexType(@type) for an attribute
   ;; constructor (test-xquery-reader-constructor-vs-step).
   ;; Un-booked 2026-10-08 (V1): K2-ExternalVariablesWith-12..19, extvardeclwithtype-19
   ;; — a declared type matched, the query environment's value too (XPTY0004);
   ;; K2-ExternalVariablesWith-7/8, K2-ExternalVariablesWithout-4/5,
   ;; extvardeclwithouttype-23 — an external with no value is XPDY0002 where
   ;; referenced, not an unbound variable (XPST0008).
   ;; K2-ExternalVariablesWith-22 un-booked 2026-10-09 (C1b): <e/> under the
   ;; default `construction preserve' is annotated xs:anyType, so
   ;; `element(*, xs:untyped?)+' does not match it (XPTY0004)
   ;; (test-xquery-reader-construction-annotation).
   ;; K2-ExternalVariablesWithout-3 un-booked 2026-10-09 (C4): `declare
   ;; namespace prefix = ""' removes the binding (XQuery 3.1 §4.13), and a
   ;; declared variable's name is now asked of the owner a reference asks
   ;; (EVAL::REFUSE-UNBOUND-VARIABLE-PREFIX at XQ::BIND-MODULE-VARIABLE):
   ;; XPST0081 (test-xquery-reader-variable-declarations)
   )
  ("prod/VarDefaultValue.xml"
   ;; extvardef-010/010a/011/011a un-booked 2026-10-08 (W1): a default
   ;; naming a later variable is lazy now, as XQuery 3.1 §4.16 makes it
   ;; an initializing expression (test-xquery-reader-external-defaults).
   ;; The rest un-booked 2026-10-08 (V1): extvardef-002b/026/027 — a declared
   ;; type matched (XPTY0004); extvardef-008 — XPDY0002 for an external with
   ;; no value; extvardef-016a/b — a singleton focus for an initializer
   ;; (XQuery 3.1 §4.17: position() = last() = 1).
   )
  ;; prod/VersionDecl.xml left 2026-10-09 (Q3): its list was empty and it is
  ;; in *QT3-XQUERY-BAND-SETS* too, so the gate ran its band twice
  ;; (TEST-XQUERY-READER-Q3-BAND-LISTS: the lists are disjoint)
  ("prod/OrderByClause.xml"
   ;; orderBy60 un-booked 2026-10-08: its relative collation now resolves
   ;; against the declared static base (test-xquery-reader-static-base-uri).
   ;; The other 8 un-booked 2026-10-08 (test-xquery-reader-order-by):
   ;; K2-OrderbyExprWithout-2, -3 — an orderspec's collation is resolved
   ;; when the clause is entered, so one tuple is XQST0076 too; orderBy45,
   ;; -55, orderbylocal-45, -55, orderbywithout-30, -37 — the xs:float
   ;; nearest 0.000001 prints in decimal notation (XNUM-TO-STRING)
   )
  ("fn/load-xquery-module.xml"
   ;; fn-load-xquery-module-038 un-booked 2026-10-08 (V1): a module that loads
   ;; itself reads its own "variables" map, whose entries are now each
   ;; variable's VALUE, forced (REFERENCED-VALUE in LOAD-LIBRARY-MODULE) —
   ;; a lazy cell could stand in the map before
   )
  ;; JOINED 2026-10-09 (Q3, the band survey): every set with XQuery-route
  ;; cases in neither gate list, measured band-on in the gate's order (the
  ;; main pass, then QT3-BAND-BOOKING, one image). These book nothing.
  ;; array/sort, fn/analyze-string and fn/sort are clean too, and are here
  ;; rather than in *QT3-XQUERY-BAND-SETS* because their band would put
  ;; their main-pass consing over its ceiling (5.8 / 4.0, 6.9 / 5.0,
  ;; 4.7 / 3.0 MB).
  ("app/UseCaseCompoundValues.xml")
  ("app/UseCasePARTS.xml")
  ("fn/resolve-uri.xml")
  ("fn/name.xml")
  ("prod/MapTest.xml")
  ("fn/apply.xml")
  ("fn/format-dateTime.xml")
  ("prod/ValueComp.xml")
  ("app/UseCaseTREE.xml")
  ("fn/doc.xml")
  ("op/gDay-equal.xml")
  ("op/gMonthDay-equal.xml")
  ("fn/json-to-xml.xml")
  ("app/UseCaseNS.xml")
  ("fn/function-lookup.xml")
  ("misc/AnnexE.xml")
  ("app/UseCaseJSON.xml")
  ("fn/QName.xml")
  ("op/node-after.xml")
  ("fn/data.xml")
  ("op/node-before.xml")
  ("app/UseCaseSGML.xml")
  ("app/UseCaseXMP.xml")
  ("prod/CountClause.xml")
  ("app/Duplicates.xml")
  ("app/UseCaseR.xml")
  ("prod/AllowingEmpty.xml")
  ("fn/local-name.xml")
  ("prod/EQName.xml")
  ("op/NOTATION-equal.xml")
  ("prod/UnorderedExpr.xml")
  ("prod/DirElemContent.whitespace.xml")
  ("app/fo-spec-examples.xml")
  ("misc/JsonTestSuite.xml")
  ("array/sort.xml")
  ("fn/analyze-string.xml")
  ("fn/sort.xml")
  ;; …and these book their failures, each set's shape classified (Q3):
  ;; JOINED 2026-10-09 (U3), after test-xquery-reader-u3-shared-causes
  ;; fixed what their failures shared (partial application of a declared
  ;; function, a dynamic partial application's arity, XQST0039 for inline
  ;; parameters, an array to an atomic parameter, XPST0051 for a list or
  ;; impure union): each set's remaining band failures, classified.
  ("prod/FunctionCall.xml"
   ;; FunctionCall-041 (XPTY0117: an untypedAtomic converted to a
   ;; namespace-sensitive union) retired at integration 2026-10-10: W3's
   ;; NAMESPACE-SENSITIVE-ITEM-TYPE-P refuses it.
   ;; FunctionCall-051 un-booked 2026-10-10 (Y4): element(*, U) ⊑
   ;; element(*, V) by derives-from between the TypeNames (XPath 3.1
   ;; §2.5.6.2, EVAL::KIND-TEST-TYPE-SUBTYPE-P)
   )
  ("misc/HigherOrderFunctions.xml"
   ;; function-item-5 un-booked 2026-10-10 (Y4): a function item in an
   ;; element constructor's content is XQTY0105, refused before
   ;; atomization (XQuery 3.1 §3.9.1.3, XQ::REFUSE-FUNCTION-IN-CONTENT).
   ;; hof-039, hof-053 un-booked 2026-10-10 (Y4): element(e) is
   ;; element(e, xs:anyType?), and a TypeName derives from its base
   ;; (EVAL::KIND-TEST-TYPE-SUBTYPE-P) — it was positions 4-5 (hof-039) and
   ;; 6-9 (hof-053) that answered false, not the last
   )
  ("app/UseCaseR31.xml"
   ;; booked EMPTY 2026-10-09: -023 un-booked by R3 (its XQueryX is of an
   ;; older text, +READER-CORPUS-CATALOGUE-REVISIONS+; its own text passes);
   ;; -026, -027 un-booked by U2 (a catalogue <collection> defined by a
   ;; <query> is a collection of ITEMS — QT3-COLLECTION-ENTRY,
   ;; FN::%COLLECTION-RESOURCES; XPath 3.1 §2.1.2)
   )
  ("app/Walmsley.xml"
   ;; d1e78807 un-booked 2026-10-09 (U2): a relative stylesheet-location
   ;; is looked up under its URI absolutized against the static base
   ;; (F&O 3.1 §16.3.2, XSLT::%FN-TRANSFORM-RESOLVE through
   ;; FN::%OVERRIDE-KEY) — the working directory before. Kept booked
   ;; EMPTY, as fn/ceiling is.
   )
  ("fn/base-uri.xml"
   ;; clean since V (2026-10-09): a constructor heading a path is no axis step
   )
  ("fn/ceiling.xml"
   ;; booked EMPTY 2026-10-09: fn-ceiling-float-8-dyn (a float NaN's result
   ;; type) passes since N1 (f5a048e7, numeric result types keep their
   ;; argument's type), which landed after Q3's base; kept booked rather
   ;; than band-gated so its main-pass consing is unchanged
   )
  ("fn/collection.xml"
   ;; cbcl-collection-002, -003, -004 un-booked 2026-10-09 (U2,
   ;; test-xquery-reader-u2-one-offs): the catalogue's <collection><query>
   ;; is read, its value the collection's items (QT3-COLLECTION-ENTRY).
   ;; Kept booked EMPTY, as fn/ceiling is.
   )
  ("fn/deep-equal.xml"
   ;; K2-SeqDeepEqualFunc-36, -38, -39, -42 un-booked 2026-10-09 (U1,
   ;; test-xquery-reader-wrong-values): two elements compare by their
   ;; annotation's content variety (F&O 3.1 §14.2.3,
   ;; FN::DEEP-EQUAL-ELEMENT-CONTENT-P), `mixed="1"' is mixed and an empty
   ;; <xs:sequence/> is empty content (XSD 1.1 Part 1 §3.4.2.3.3). Kept
   ;; booked EMPTY, as fn/ceiling is, so its main-pass consing is unchanged.
   )
  ("fn/document-uri.xml"
   ;; clean since V (2026-10-09): a constructor heading a path is no axis step
   )
  ("fn/in-scope-prefixes.xml"
   ;; clean since R1 (2026-10-09): -18/-25 a constructed element's in-scope
   ;; namespaces (XQ::CONSTRUCTOR-INHERITED-NAMESPACES); -11/-12 stale
   ;; XQueryX (+READER-CORPUS-CATALOGUE-REVISIONS+).
   ;; K2-InScopePrefixesFunc-30 booked 2026-11-29 (internal record of 2026-11-29, decision
   ;; 1093): <a>'s in-scope namespaces lacked the default
   ;; http://www.example.com/ the expected declares; un-booked 2026-11-30
   ;; (internal record of 2026-11-30): it passes on i370 c6d0134a, main since 248278af
   )
  ("fn/lang.xml"
   ;; clean since V (2026-10-09): an absent focus is XPDY0002 before the short form's type check
   )
  ("fn/node-name.xml"
   ;; clean since V (2026-10-09): a namespace constructor heading a path is no axis step
   )
  ("fn/parse-json.xml"
   ;; fn-parse-json-946 un-booked 2026-10-09 (U2): a node option value is
   ;; atomized by the function conversion rules (F&O 3.1 §1.5,
   ;; FN::%OPTION-STRING since internal record of 2026-12-06). Kept booked EMPTY, as fn/ceiling is.
   )
  ("fn/serialize.xml"
   ;; clean since S1 (2026-10-09): SEPM0018 / SEPM0019 refused by
   ;; PARAMETER-ELEMENT-PARAMS
   )
  ;; clean since C6 (2026-10-12): fn-transform-19's refusal is raised by
  ;; the FOXT0002 invocation checks. The set stays booked, with no case,
  ;; because its XPath route is unjudged (*QT3-XPATH-ROUTE-UNJUDGED*)
  ("fn/transform.xml")
  ("fn/xml-to-json.xml"
   ;; FOJS0006 raised for an `escaped' attribute on a map, which the case
   ;; admits. A SPEC QUESTION, not a defect (U2, 2026-10-09): the tracked
   ;; F&O 3.1 C.2 schema gives mapType only `anyAttribute
   ;; namespace="##other"', and F&O 3.1 §17.5.4 raises FOJS0006 for input
   ;; `not valid according to the schema'; the case cites bug 30077's
   ;; later resolution. Which text governs is a design call.
   ;; internal record of 2026-12-10 (decision of 2026-12-09): the latest text governs — the F&O 4.0 schema
   ;; still gives mapType only that anyAttribute — so the booking is
   ;; spec-correct (test/cause-classes.lisp)
   "xml-to-json-065")
  ;; misc/StaticContext static-context-1 passes since T2 (2026-10-08): the
  ;; static phase asks a kind test's TYPE name of the in-scope schema types
  ("misc/StaticContext.xml")
  ;; op/numeric-integer-divide cbcl-numeric-idivide-003 passes since T3
  ;; (2026-10-08): an xs:float overflow is an xs:float INF, so the function's
  ;; `as xs:float' admits it and idiv raises FOAR0002
  ("op/numeric-integer-divide.xml")
  ("prod/ArrayTest.xml"
   ;; ArrayTest-028, -050 un-booked 2026-10-09 (U1,
   ;; test-xquery-reader-wrong-values): an array operand of arithmetic, and
   ;; a range member of an array, atomize to their members (XPath 3.1
   ;; §2.4.2; EVAL::%ATOMIZE-FOR-ARITHMETIC-1, EVAL::%ATOMIZE-ARRAY). Kept
   ;; booked EMPTY, as fn/ceiling is.
   )
  ("prod/AxisStep.ancestor-or-self.xml"
   ;; -1, -2, -4 un-booked 2026-10-15 (DQ3, D2): their stale conversions
   ;; (no <out> wrapper) are routed to the reader
   ;; (+QT3-XQUERYX-CONVERSIONS-NOT-THE-ORACLE+) and pass from the case's
   ;; text; -3 clean since V (2026-10-09). Kept booked EMPTY, as fn/ceiling is.
   )
  ("prod/AxisStep.ancestor.xml"
   ;; clean since V (2026-10-09): an attribute constructor heading a path is no axis step
   )
  ("prod/CastExpr.derived.xml"
   ;; cbcl-cast-derived-001 un-booked 2026-10-21 (day5 item 03): `"---01"
   ;; cast as derivedType:gDay' against its minInclusive was FORG0001, the
   ;; ordered facets refusing every gregorian type; they compare by
   ;; starting instant now, XSD 1.1 Part 2 §3.3.13.2 `ordered by their
   ;; first moments' (XSD::PARSE-TEMPORAL-BOUND-LIKE). Its base64Binary
   ;; length and derived NOTATION lines pass since T3 (2026-10-08). Kept
   ;; booked EMPTY, as fn/ceiling is.
   )
  ("prod/CastExpr.schema.xml"
   ;; booked 2026-10-10 (Y5): band 122/8 -> 128/2. Fixed: a value already
   ;; an instance of a union member and of the union is cast unchanged
   ;; (F&O 3.1 §19.3.5, EVAL::CAST-TO-UNION-TYPE; CastAs-UnionType-20),
   ;; a node operand is atomized before a schema cast
   ;; (EVAL::SCHEMA-CAST-OPERAND; -33), and a list restriction's pattern
   ;; holds on the whole literal (XSD 1.1 Part 2 §2.4.1.2,
   ;; XSD::LIST-PATTERNS-HOLD-P; CastAs-ListType-3, -23, -25, -31).
   ;; CastAs-UnionType-9 and -15 un-booked 2026-10-10 (G2): a schema type's
   ;; constructor partially applied, `s:myUnionType1(?)', was XPST0017 —
   ;; the partial door's value-level twin (EVAL::APPLY-NAMED-FUNCTION) had
   ;; the xs: constructors only; both doors now share
   ;; EVAL::APPLY-CONSTRUCTOR-FUNCTION. -15's namespace context was booked
   ;; as a design call and is the spec's: F&O 3.1 §18.2, `the namespace
   ;; bindings that are relevant are those from the static context of the
   ;; literal function item or partial function application'
   ;; (EVAL::EVAL-PARTIAL-APPLICATION captures them). The set books nothing.
   )
  ("prod/CompAttrConstructor.xml"
   ;; booked 2026-10-09 (R4), 12 failing at Q3. R2 fixed nine: the name
   ;; expression's type and cardinality (Constr-compattr-compname-1..7,
   ;; XQ::NAME-EXPRESSION-ATOM) and xml:id normalization
   ;; (Constr-compattr-id-2, K2-ComputeConAttr-48). V1 (2026-10-09)
   ;; fixed Constr-compattr-parent-1, `(attribute attr {})/..': a
   ;; computed constructor heading a path is no longer read as an
   ;; attribute:: step (AXIS-HEAD-CONSTRUCTOR-P); retired at integration
   ;; 2026-10-10. K2-ComputeConAttr-55, -56 (an UNPREFIXED QName in the
   ;; XML namespace, XQDY0044 here while the cases ask for the generated
   ;; prefix to be xml) retired 2026-10-12, afl-b B3:
   ;; XQ::XML-NAMESPACE-PREFIXED-NAME gives such a name the prefix `xml'
   ;; before the reserved-name check.
   )
  ("prod/CompElemConstructor.xml"
   ;; booked empty 2026-10-09 (R4): its 7 Q3 failures were
   ;; Constr-compelem-compname-1..7, the name expression's type and
   ;; cardinality (R2, XQ::NAME-EXPRESSION-ATOM)
   )
  ("prod/CompDocConstructor.xml"
   ;; clean since R3 (2026-10-09): a document's content is an element's
   ;; (XQ::EVAL-DOCUMENT-CONSTRUCTOR through PE-ADD-CONTENT), adjacent
   ;; atomic values joined by a space (Constr-docnode-enclexpr-2, -3, -4)
   )
  ("prod/CompNamespaceConstructor.xml"
   ;; clean since P4 (2026-10-11): nscons-040's `xsi:type="xs:int"' on an
   ;; element with no binding for xs is XQDY0027
   ;; (XSD::INSTANCE-QNAME-NAMESPACE). nscons-043 un-booked 2026-10-09
   ;; (R2): an xs:anyURI prefix expression is XPTY0004
   ;; (XQ::NAME-EXPRESSION-ATOM).
   ;; nscons-036 booked 2026-11-29 (internal record of 2026-11-29, decision of 2026-11-29): <inner>'s
   ;; in-scope namespaces lack the out binding the expected inherits.
   ;; Un-booked 2026-11-30 (internal record of 2026-11-30): the library builds in its own
   ;; copy-namespaces mode (XQ::MODULE-FORM-WITH-DEFAULT-COPY-NAMESPACES)
   )
  ("prod/CompPIConstructor.xml"
   ;; clean since R2 (2026-10-09): Constr-comppi-compname-20's xs:anyURI
   ;; target is XPTY0004 (XQ::NAME-EXPRESSION-ATOM)
   )
  ("prod/DirAttributeList.xml"
   ;; clean since R2 (2026-10-09): Constr-attr-id-2's xml:id value is
   ;; normalized (XQ::XML-ID-NORMALIZED-VALUE) — the any-of's value branch
   )
  ("prod/DirElemConstructor.xml"
   ;; clean since R2 (2026-10-09): K2-DirectConElem-51, xml:id normalized
   ;; (XQ::XML-ID-NORMALIZED-VALUE)
   )
  ;; prod/DirElemContent.namespace Constr-namespace-29 passes since T2
  ;; (2026-10-08): the static phase asks an ordinary name test's prefix
  ("prod/DirElemContent.namespace.xml")
  ("prod/DirElemContent.xml"
   ;; clean since R2 (2026-10-09): Constr-cont-nsmode-7, -8, -10 refuse a
   ;; QName-typed attribute copied without its parent under construction
   ;; preserve, XQTY0086 (XQ::REFUSE-NAMESPACE-SENSITIVE-CONTENT)
   )
  ("prod/DirectConstructor.xml"
   ;; clean since R2 (2026-10-09): K2-DirectConOther-48, xml:id normalized
   ;; (XQ::XML-ID-NORMALIZED-VALUE)
   )
  ;; prod/FLWORExpr step-expr-si-2 passes since T1 (2026-10-08): a validated
  ;; source's element-only content drops its whitespace text (PARSE-ENV-SOURCE)
  ("prod/FLWORExpr.xml")
  ("prod/ForClause.xml"
   ;; 057 un-booked 2026-10-15 (DQ3, D2): the CORPUS XQueryX is a stale
   ;; conversion — the case was modified 2017-03-17 ("avoid reliance on
   ;; implicit document node creation") to wrap its FLWOR in
   ;; `document{…}'; the conversion predates that and returns the three
   ;; text nodes bare — so it is routed to the reader
   ;; (+QT3-XQUERYX-CONVERSIONS-NOT-THE-ORACLE+) and passes from its text.
   ;; Booked until 2026-10-10 (K6) as an engine defect, then as a stale
   ;; conversion. ForExprType024 passes since T1: an untyped attribute is
   ;; attribute(N, xs:anySimpleType). Kept booked EMPTY.
   )
  ("prod/TryCatchExpr.xml"
   ;; clean since V (2026-10-09): an attribute constructor heading a path is no axis step
   )
  ("prod/TypeswitchExpr.xml"
   ;; booked EMPTY 2026-10-09: typeswitch-113..-115 pass since T2 (a
   ;; SequenceType naming a type that is not a generalized atomic type is
   ;; XPST0051 in the static phase); typeswitch-118 un-booked by R3 (its
   ;; XQueryX is of an older text, `$z(…)' for `$z[…]'; its own text passes)
   )
  ;; prod/WindowClause TumblingWindowExpr553-555 pass since T1 (2026-10-08):
  ;; `1 to 10' matches its declared xs:integer* (a range is many items)
  ("prod/ValidateExpr.xml"
   ;; booked 2026-10-11 (O2): 81 pass, 3 fail, each classified.
   ;; validateexpr-34 and cbcl-validateexpr-17 un-booked the same day
   ;; (P4): an xsi:type whose prefix the element has not in scope names
   ;; no type (XSD::INSTANCE-QNAME-NAMESPACE; the validator's fallbacks
   ;; for such a prefix are gone)
   ;; validate-constraints-3 un-booked 2026-10-14 (H2): xs:keyref is
   ;; enforced (src/xsd/identity-constraints.lisp).
   ;; validate-constraints-4 and cbcl-validateexpr-2 booked 2026-11-29
   ;; (internal record of 2026-11-29, decision of 2026-11-29): the validated copy's in-scope namespaces
   ;; lack bindings the expected holds (constraints; xsi);
   ;; cbcl-validateexpr-2 un-booked 2026-11-30 (internal record of 2026-11-30): it passes on
   ;; i370 c6d0134a; validate-constraints-4 un-booked 2026-11-30
   ;; (internal record of 2026-11-30): its b lacks only its parent's constraints, which an XML
   ;; 1.0 expected cannot write (ASSERT-XML-NAMESPACE-DIVERGENCE), and the
   ;; specification's tree lacks it too (XQuery 3.1 §3.9.4)
   )
  ("prod/WindowClause.xml")
  ("fn/idref.xml"
   ;; clean since X3 (2026-10-10): is-idrefs by the typed value for list
   ;; and union types (-32, -33), and attributes a strict wildcard admits
   ;; validated against their global declarations (-30, -31, -34).
   ;; -30..-34 booked 2026-11-23 by internal record of 2026-11-23 (id/id2.xml validated strict
   ;; failed on the validator's ID table) and un-booked the same day by
   ;; internal record of 2026-11-23 (decision of 2026-11-23): an ID through a union member is in the
   ;; table (XSD::ID-TABLE-VALUES, XSD 1.1 Part 1 §3.17.5.2)
   )
  ("prod/NameTest.xml"
   ;; clean since X3 (2026-10-10): a PI test whose target is not an NCName
   ;; is XPTY0004 (K2-NameTest-21, -23)
   )
  ("ser/method-adaptive.xml"
   ;; clean since X1 (2026-10-10), 89 of 89: Serialization 3.1 §10's
   ;; atomic values by primitive type — xs:TYPE("VAL") for the dates, the
   ;; binaries and xs:float (19 cases), a QName as Q{uri}local (-19, -78),
   ;; a free-standing attribute escaped as the XML method's (-88)
   )
  ("ser/method-json.xml"
   ;; clean since S1 (2026-10-09): SENR0001 for a node (-30), Serialization
   ;; 3.1 §9's escaping and normalization (-31, -33, -57)
   )
  ("ser/method-text.xml"
   ;; clean since DF1 (2026-10-11): `document { 1 to 5 }' — the range
   ;; reached the content door as ONE atomic value and was written
   ;; "(1 to 5)", not a missing space (Serialization-text-15); -11 and -13
   ;; clean since S1 (2026-10-09)
   )
  ("ser/method-xml.xml"
   ;; clean since DF1 (2026-10-11), 43 of 43: K2-Serialization-15, the
   ;; range in `document { 1 to 5 }' written as its printed form
   ))
  "Test-sets whose XQuery band runs in the gate WITH failures, each
   failure BOOKED by case name: (SET-FILE CASE-NAME …).

   `*qt3-xquery-band-sets*` admits a set only at ZERO failures, so the
   sets an arc is actually changing — the prolog declarations, module
   import — never ran in the gate: on 2026-10-08 prod/VarDecl ran 4 of
   147 cases there, FunctionDecl 12 of 173, ModuleImport 3 of 128, while
   a queue of module-evaluation changes landed. This table is the second
   tier: the set runs, and the gate (RUN-QT3-XQUERY-BAND-BOOKED) is red
   when a case FAILS that is not booked here (a regression) AND when a
   booked case no longer fails (it passes, skips, or is gone — remove it,
   as the code-mismatch ledger asks). Booking by NAME, not by count: a
   fix and a break in one set would cancel in a count. A set whose list
   empties belongs in `*qt3-xquery-band-sets*`.

   Seeded by (qt3-band-booking SETS), which runs the sets and prints this
   form; never edited by hand except to remove a case that now passes.

   SEEDED 2026-10-08 on 6ed040af + this suite: the 21 prolog-declaration
   sets, prod/OrderByClause and fn/load-xquery-module — 23 sets, 200 cases
   (and prod/OptionDecl.serialization, 4 more, added the same day),
   one of them (ModuleImport cbcl-module-001) booked in the gate's order:
   after the main QT3 pass, not in a fresh image. Un-booked the same day,
   when a re-walk of one schema file stopped minting a second type object
   for one name (XSD:REGISTER-TOP-LEVEL-TYPE): it passes in either order.
   Four sets book nothing (Annotation, BoundarySpaceDecl,
   ConstructionDecl.schema, VersionDecl): they are judged here all the same,
   so a first failure in them is a REGRESSION. Only the XQuery band is
   judged: a set's text-route failures are the main QT3 pass's
   (fn/load-xquery-module has 21 failures there and one here).")

(defun qt3-band-outcomes (sets &key verbose)
  "Run each of SETS with the whole XQuery band on, recording every band
   case's outcome. Returns an alist (SET-FILE . ((CASE . OUTCOME) …)),
   one entry per set in SETS order, OUTCOME :pass / :fail / :skip; and,
   second, the cases the sets SKIPPED, every route's (RUN-QT3-TEST-SET's
   fourth value, summed; a set that did not run counts none) — what the
   sets' records itemise as skipped in the results stream (decision of 2026-11-27,
   internal record of 2026-11-27)."
  (let ((cell (list nil)) (skipped 0))
    (let ((*qt3-run-xquery-band* t)
          (*qt3-band-outcome-log* cell))
      (dolist (set sets)
        (handler-case (incf skipped (nth-value 3 (run-qt3-test-set set :verbose verbose)))
          (error (e)
            (push (list set "<set did not run>" :fail) (car cell))
            (format t "~&  qt3 band: ~A did not run: ~A~%" set e)))))
    (values (mapcar (lambda (set)
                      (cons set (loop for (s case outcome) in (reverse (car cell))
                                      when (string= s set) collect (cons case outcome))))
                    sets)
            skipped)))

(defun run-qt3-xquery-band-booked (&key verbose (booked *qt3-xquery-band-booked*))
  "The gate's judgement of the booked XQuery band: every set in BOOKED
   runs with the band on, and its failing cases must be EXACTLY the
   booked ones. Prints, per set, `qt3 band set S: pass P fail F (booked B)',
   then a REGRESSION line for each unbooked failure and a `now passing —
   remove' line for each booked case that no longer fails.
   Returns (VALUES PASS FAIL SKIP BOOKED) in CASES: PASS the band cases that
   pass unbooked, BOOKED the booked failures (counted in PASS until
   2026-11-09; internal record of 2026-11-09, review H2), FAIL the regressions plus the stale
   bookings — a stale booking is red, so a gain is recorded the day it
   happens and cannot be lost unseen. SKIP the cases the sets skipped, as
   their records in the results stream itemise them (QT3-BAND-OUTCOMES'
   second value; 0 by contract until internal record of 2026-11-27, decision of 2026-11-27, while the
   stream itemised 163 at i332)."
  (multiple-value-bind (entries skipped)
      (qt3-band-outcomes (mapcar #'first booked) :verbose verbose)
    (let ((pass 0) (fail 0) (booked-failing 0))
      (dolist (entry entries)
        (destructuring-bind (set . outcomes) entry
          (let* ((wanted (rest (assoc set booked :test #'string=)))
                 (failing (loop for (case . outcome) in outcomes
                                when (eq outcome :fail) collect case))
                 (regressions (set-difference failing wanted :test #'string=))
                 (stale (set-difference wanted failing :test #'string=)))
            (format t "~&  qt3 band set ~A: pass ~D fail ~D (booked ~D)~%"
                    set (count :pass outcomes :key #'cdr) (length failing) (length wanted))
            (dolist (c (sort (copy-list regressions) #'string<))
              (format t "~&    REGRESSION ~A / ~A fails and is not booked~%" set c))
            (dolist (c (sort (copy-list stale) #'string<))
              (format t "~&    now passing (or not reached) — remove from *QT3-XQUERY-BAND-BOOKED*: ~A / ~A (~(~A~))~%"
                      set c (or (cdr (assoc c outcomes :test #'string=)) :unreached)))
            ;; CASES, as every other gate total counts (2026-10-08; until
            ;; then PASS counted sets): a pass unbooked is a PASS, a booked
            ;; failure is BOOKED (internal record of 2026-11-09; until 2026-11-09 a pass too)
            (incf pass (loop for (case . outcome) in outcomes
                             count (and (eq outcome :pass)
                                        (not (member case wanted :test #'string=)))))
            (incf booked-failing (- (length failing) (length regressions)))
            (incf fail (+ (length regressions) (length stale))))))
      (values pass fail skipped booked-failing))))

(defun qt3-band-booking (sets &key (stream *standard-output*))
  "Run SETS with the XQuery band on and print the `*qt3-xquery-band-booked*'
   value that books exactly their current failures — the seed, and the
   rewrite after a measured change. Returns the booking."
  (let ((booking (mapcar (lambda (entry)
                           (cons (car entry)
                                 (sort (loop for (case . outcome) in (cdr entry)
                                             when (eq outcome :fail) collect case)
                                       #'string<)))
                         (qt3-band-outcomes sets))))
    (format stream "~&'(")
    (dolist (b booking)
      (format stream "~&  (~S~{~%   ~S~})" (car b) (cdr b)))
    (format stream ")~%")
    booking))

(defvar *qt3-xquery-tally* nil
  "When bound to a plist cell, accumulates :run/:pass/:fail/:skip for
   XQuery-band cases only. NIL disables the separate tally.")

(defparameter *qt3-xqueryx-root*
  (corpus-cache:corpus-root :qt3tests "xqueryx/")
  "Root of the QT3 XQueryX corpus.")

(defun qt3-tally (key)
  (when *qt3-xquery-tally*
    (incf (getf (cdr *qt3-xquery-tally*) key 0))))

(defvar *qt3-exhausted-cases* '()
  "(SET-FILE CASE CONDITION-TYPE) for every case whose evaluation ran out
   of a host resource — the control stack or the heap, a STORAGE-CONDITION
   — newest first. Its own outcome class (X50a, 2026-10-18): until then the
   driver scored such a case a SKIP printed only under :VERBOSE, `(memory
   limit)', so an answer that depended on the host's stack size was
   invisible: JSONTestSuite n_structure_100000_opening_arrays and
   n_structure_open_array_object were skips at SBCL's default stack and
   answers at 64 MB (X49a). RUN-QT3-RATCHET-REPORT clears it and names
   what it holds.")

(defun qt3-exhausted-outcome (name condition &optional (marker ""))
  "The outcome of case NAME whose evaluation signalled CONDITION, a
   STORAGE-CONDITION: recorded on *QT3-EXHAUSTED-CASES*, tallied
   :EXHAUSTED, printed whatever :VERBOSE says, and scored :FAIL — a host
   limit is not the case's answer, and neither is a skip, which no
   failure count sees. Scored :FAIL rather than a fourth outcome because
   every consumer of the outcome (the per-set totals, the band tallies,
   the booked failure lists) already names a :FAIL; the class is the log."
  (push (list *qt3-current-set-file* name (type-of condition)) *qt3-exhausted-cases*)
  (qt3-tally :exhausted)
  (format t "  x  ~A~A: EXHAUSTED ~A — a host resource limit (stack or heap), not the case's answer~%"
          name marker (type-of condition))
  :fail)

(defparameter +reader-corpus-catalogue-revisions+
  '(
    ;; app-CatalogCheck
    ("app/app-CatalogCheck/Catalog005.xml" :CALL :AND)
    ("app/app-CatalogCheck/Catalog006.xml" :CALL :AND)
    ("app/app-CatalogCheck/Catalog013.xml" :FILTER :CALL)
    ("app/app-CatalogCheck/Catalog014.xml" :FLWOR :FLWOR)
    ;; app-UseCaseR31
    ("app/app-UseCaseR31/UseCaseR31-023.xml" :LET :FLWOR)
    ;; fn-function-lookup
    ("fn/fn-function-lookup/fn-function-lookup-018.xml" :PATH :LET)
    ("fn/fn-function-lookup/fn-function-lookup-020.xml" :FILTER :LET)
    ("fn/fn-function-lookup/fn-function-lookup-022.xml" :PATH :LET)
    ("fn/fn-function-lookup/fn-function-lookup-766a.xml" :NUMBER :MAP-CTOR)
    ;; fn-in-scope-prefixes
    ("fn/fn-in-scope-prefixes/K2-InScopePrefixesFunc-11.xml" :SEQUENCE :SEQUENCE)
    ("fn/fn-in-scope-prefixes/K2-InScopePrefixesFunc-12.xml" :SEQUENCE :SEQUENCE)
    ;; fn-json-to-xml
    ("fn/fn-json-to-xml/json-to-xml-039.xml" :VARIABLE :CALL)
    ;; fn-load-xquery-module
    ("fn/fn-load-xquery-module/fn-load-xquery-module-007.xml" :CALL :LET)
    ("fn/fn-load-xquery-module/fn-load-xquery-module-008.xml" :CALL :LET)
    ("fn/fn-load-xquery-module/fn-load-xquery-module-009.xml" :CALL :LET)
    ("fn/fn-load-xquery-module/fn-load-xquery-module-010.xml" :CALL :LET)
    ("fn/fn-load-xquery-module/fn-load-xquery-module-012.xml" :CALL :LET)
    ("fn/fn-load-xquery-module/fn-load-xquery-module-060.xml" :CALL :LET)
    ;; fn-matches.re
    ("fn/fn-matches.re/re00288.xml" :STRING :STRING)
    ("fn/fn-matches.re/re00370.xml" :STRING :STRING)
    ("fn/fn-matches.re/re00984.xml" :STRING :STRING)
    ;; fn-parse-xml-fragment
    ("fn/fn-parse-xml-fragment/parse-xml-fragment-011.xml" :STRING :STRING)
    ("fn/fn-parse-xml-fragment/parse-xml-fragment-012.xml" :STRING :STRING)
    ;; fn-root
    ("fn/fn-root/K-NodeRootFunc-2.xml" :CALL :FILTER)
    ;; fn-transform
    ("fn/fn-transform/fn-transform-14.xml" :CALL :CALL)
    ("fn/fn-transform/fn-transform-15.xml" :ELEMENT :PATH)
    ("fn/fn-transform/fn-transform-28.xml" :CALL :LITERAL)
    ("fn/fn-transform/fn-transform-29.xml" :CALL :LITERAL)
    ("fn/fn-transform/fn-transform-30.xml" :CALL :LITERAL)
    ("fn/fn-transform/fn-transform-31.xml" :CALL :LITERAL)
    ("fn/fn-transform/fn-transform-32.xml" :BINDING nil)
    ("fn/fn-transform/fn-transform-34.xml" :STRING :STRING)
    ("fn/fn-transform/fn-transform-35.xml" :STRING :STRING)
    ("fn/fn-transform/fn-transform-36.xml" :STRING :STRING)
    ("fn/fn-transform/fn-transform-36a.xml" :STRING :STRING)
    ("fn/fn-transform/fn-transform-38.xml" :CALL :LET)
    ("fn/fn-transform/fn-transform-39.xml" :CALL :LET)
    ("fn/fn-transform/fn-transform-4.xml" :CALL :LITERAL)
    ("fn/fn-transform/fn-transform-40.xml" :STRING :STRING)
    ("fn/fn-transform/fn-transform-8.xml" :STRING :STRING)
    ("fn/fn-transform/fn-transform-err-10.xml" :CALL :LET)
    ("fn/fn-transform/fn-transform-err-11.xml" :CALL :LET)
    ("fn/fn-transform/fn-transform-err-12.xml" :CALL :LET)
    ("fn/fn-transform/fn-transform-err-13.xml" :CALL :FILTER)
    ("fn/fn-transform/fn-transform-err-14.xml" :CALL :FILTER)
    ("fn/fn-transform/fn-transform-err-7.xml" :CALL :FILTER)
    ("fn/fn-transform/fn-transform-err-8.xml" :MAP-CTOR :MAP-CTOR)
    ;; map-merge
    ("map/map-merge/map-merge-006d.xml" :STRING :STRING)
    ;; prod-AxisStep
    ("prod/prod-AxisStep/K2-Axes-86.xml" :SEQUENCE :ELEMENT)
    ;; 2026-10-10 (H2), for the driver: the differential reaches these
    ;; under another verdict first — K2-Axes-68 / -70 are
    ;; :corpus-catalogue-wrapper (the text wraps the conversion's query in
    ;; <out>, `avoid reliance on serialization', 2017), Axes112 a required
    ;; reader refusal (+READER-CORPUS-STATIC-REFUSALS+, XQST0134; its
    ;; conversion spells child::namespace-node(), which the text does not)
    ("prod/prod-AxisStep/K2-Axes-68.xml" :SEQUENCE :ELEMENT)
    ("prod/prod-AxisStep/K2-Axes-70.xml" :SEQUENCE :ELEMENT)
    ("prod/prod-AxisStep/Axes112.xml" :PATH nil)
    ;; prod-CastExpr.derived
    ("prod/prod-CastExpr.derived/cbcl-cast-dayTimeDuration-002.xml" :STRING :STRING)
    ;; prod-Predicate
    ("prod/prod-Predicate/K2-FilterExpr-5.xml" :SEQUENCE :LET)
    ;; prod-QuantifiedExpr
    ("prod/prod-QuantifiedExpr/K-QuantExprWith-10.xml" :NUMBER :TO)
    ("prod/prod-QuantifiedExpr/K-QuantExprWith-9.xml" :NUMBER :TO)
    ;; prod-TypeswitchExpr
    ("prod/prod-TypeswitchExpr/typeswitch-118.xml" :DYNAMIC-CALL :LT)
    ;; prod-VarDecl
    ("prod/prod-VarDecl/K-InternalVariablesWith-17a.xml" :NUMBER :+)
    ;; method-html
    ("ser/method-html/Serialization-html-2.xml" :ELEMENT nil))
  "Reader disagreements where the QT3 CATALOGUE TEXT was revised after its
   XQueryX conversion was generated, each arbitrated 2026-10-09 (X1) by
   reading the case's catalogue text against both IRs: the reader's IR is
   the text's, the translator's the older query's. Keyed (PATH X-HEAD
   R-HEAD) — the corpus file and the heads of the pair FIRST-IR-DIFFERENCE
   parts at (READER-IR-HEAD) — so a file whose IRs part anywhere else is
   :unclassified again. The revisions by set: CatalogCheck, UseCaseR31,
   function-lookup, load-xquery-module, fn-transform-38/39/err-10..12 bind
   with `let' what the conversion inlined (and several changed beyond);
   fn-transform-4, -28..31 key serialization-params by string where the
   conversion has QName('', …), -34..40 deliver `document' / `serialized'
   where it has `saved'; re00288, -370, -984 changed their token lists
   (supplementary characters gone from the text); parse-xml-fragment-011,
   -012 and K-NodeRootFunc-2 gained an outer call or predicate;
   K-QuantExprWith-9, -10 and K-InternalVariablesWith-17a changed an
   operand; typeswitch-118's conversion is of `$z(…)', the text's
   `$z[…]'; Serialization-html-2 dropped <command/>; map-merge-006d's
   `use-any', cbcl-cast-dayTimeDuration-002's `dayTimeDuration'.

   TWO READERS since 2026-10-09 (R3): the differential's classifier
   (READER-DISAGREEMENT-CLASS, test/xqueryx-tests.lisp), and QT3-XQUERYX-
   FILE, which answers NIL for a listed file so the case runs from its own
   text through the XQuery reader — the case's <test> is the authority, its
   XQueryX derived from an older one. Moved here from xqueryx-tests.lisp, the
   file loaded after this one, so the driver can read it. Until then the
   band ran each listed case's OLD query: K2-InScopePrefixesFunc-11/12
   answered five items where the text asks four (R1 kept a two-entry list
   of its own, *QT3-STALE-XQUERYX-CASES*, retired here); Catalog005, -006,
   -014, UseCaseR31-023, typeswitch-118, K2-Axes-86 and
   Serialization-html-2 pass from their text; K2-FilterExpr-5 passed from
   its stale XQueryX and from its text since R3's document content.

   A ROW THE CLASSIFIER NEVER REACHES (2026-10-10, H2): a file whose
   conversion is not its case's query under ANOTHER verdict the differential
   reaches first — the wrapper class, or a static error the reader must
   raise on the text — is listed here for the driver alone. Until then the
   band ran K2-Axes-68 / -70's pre-2017 query and Axes112's
   child::namespace-node(), and failed all three; from the text, the first
   two answer the catalogue's <out>1<e/>1</out> and the third XQST0134.")

(defparameter +qt3-xqueryx-conversions-not-the-oracle+
  '(;; ser/method-html: the 2016 placeholder `()' (<xqx:sequenceExpr/>,
    ;; 403 bytes, the same in all fifteen); each case was `a dummy
    ;; place-holder' until its query was written (2018-07-15, 2020-11-25)
    ("ser/method-html/Serialization-html-5.xml" "qt3tests 83993587: XQueryX conversion empty")
    ("ser/method-html/Serialization-html-6.xml" "qt3tests 83993587: XQueryX conversion empty")
    ("ser/method-html/Serialization-html-7.xml" "qt3tests 83993587: XQueryX conversion empty")
    ("ser/method-html/Serialization-html-8.xml" "qt3tests 83993587: XQueryX conversion empty")
    ("ser/method-html/Serialization-html-9.xml" "qt3tests 83993587: XQueryX conversion empty")
    ("ser/method-html/Serialization-html-10.xml" "qt3tests 83993587: XQueryX conversion empty")
    ("ser/method-html/Serialization-html-11.xml" "qt3tests 83993587: XQueryX conversion empty")
    ("ser/method-html/Serialization-html-12.xml" "qt3tests 83993587: XQueryX conversion empty")
    ("ser/method-html/Serialization-html-13.xml" "qt3tests 83993587: XQueryX conversion empty")
    ("ser/method-html/Serialization-html-14.xml" "qt3tests 83993587: XQueryX conversion empty")
    ("ser/method-html/Serialization-html-15.xml" "qt3tests 83993587: XQueryX conversion empty")
    ("ser/method-html/Serialization-html-16.xml" "qt3tests 83993587: XQueryX conversion empty")
    ("ser/method-html/Serialization-html-17.xml" "qt3tests 83993587: XQueryX conversion empty")
    ("ser/method-html/Serialization-html-43.xml" "qt3tests 83993587: XQueryX conversion empty")
    ("ser/method-html/Serialization-html-44.xml" "qt3tests 83993587: XQueryX conversion empty")
    ;; the case's text was wrapped in <out>…</out> (2017-01-03, `avoid
    ;; reliance on serialization'); the conversion is of the bare sequence
    ("prod/prod-AxisStep.ancestor-or-self/K2-ancestor-or-selfAxis-1.xml" "qt3tests 83993587: XQueryX conversion stale")
    ("prod/prod-AxisStep.ancestor-or-self/K2-ancestor-or-selfAxis-2.xml" "qt3tests 83993587: XQueryX conversion stale")
    ("prod/prod-AxisStep.ancestor-or-self/K2-ancestor-or-selfAxis-4.xml" "qt3tests 83993587: XQueryX conversion stale")
    ;; the case's FLWOR was wrapped in document{…} (2017-03-17, `avoid
    ;; reliance on implicit document node creation'); the conversion is not
    ("prod/prod-ForClause/ForExprType057.xml" "qt3tests 83993587: XQueryX conversion stale")
    ;; David, 2026-10-21 (day5 item 03's question, option (a)): converted
    ;; under XML 1.0 rules. Q004-Q006's query text carries line breaks XQuery
    ;; 3.1 §A.2.3.2 XML 1.1 End-of-Line Handling makes one line feed, and the
    ;; conversion holds the 1.0 reading (Q004's is `\n&#133;'); XML11-c0-001's
    ;; conversion has no XML declaration, so it is XML 1.0 (XML 1.1 §4.3.4),
    ;; and writes the query's C0 control as `&#x7;', not well-formed there
    ("misc/misc-XMLEdition/line-ending-Q004.xml" "qt3tests 83993587: XQueryX conversion made under XML 1.0 rules")
    ("misc/misc-XMLEdition/line-ending-Q005.xml" "qt3tests 83993587: XQueryX conversion made under XML 1.0 rules")
    ("misc/misc-XMLEdition/line-ending-Q006.xml" "qt3tests 83993587: XQueryX conversion made under XML 1.0 rules")
    ("misc/misc-XMLEdition/XML11-c0-001.xml" "qt3tests 83993587: XQueryX conversion made under XML 1.0 rules"))
  "The QT3 cases whose corpus XQueryX is NOT their query, each with its
   reason: (PATH REASON), PATH as +READER-CORPUS-CATALOGUE-REVISIONS+ keys
   it (`<group>/<set-name>/<case>.xml'). Read by the driver alone, through
   QT3-XQUERYX-CONVERSION-SUPERSEDED-P: a listed case runs from its own
   catalogue text through the XQuery reader. The differential does not
   read this table (it walks the corpus itself), so it still compares the
   reader with the translator on every one of these files.

   David's decision D2 (2026-10-15), `update': the 19 conversions the gap
   report of 2026-10-15 names (sections 1.2, 1.3). Upstream checked first —
   github.com/w3c/qt3tests at 201a6e46 (2026-05-14), one commit after the
   pinned 83993587 (2025-12-18), changes ser/method-json.xml alone; its
   xqueryx.zip is the pinned one, so none of the nineteen is regenerated
   there. An updated conversion of OUR OWN is no oracle (it would test the
   emitter against itself), so each case reads its text instead (the
   report's option (a)). Until 2026-10-15 the fifteen method-html cases ran
   the placeholder and serialized \"\", and the four stale ones were booked
   in *QT3-XQUERY-BAND-BOOKED*. A row whose conversion upstream fixes, once
   the corpus pin moves, is to be removed: the translator is then the
   oracle again.

   David, 2026-10-21 (day6 item 00, option (a)): four more, misc/
   XMLEdition's line-ending-Q004, -Q005, -Q006 and XML11-c0-001, whose
   conversions were made under XML 1.0 rules; until then they were booked
   in *QT3-XQUERY-BAND-BOOKED*.")

(defun qt3-xqueryx-conversion-superseded-p (key)
  "Is the corpus XQueryX file KEY (`<group>/<set-name>/<case>.xml') not its
   case's query, so the case runs from its own text? The one door
   QT3-XQUERYX-FILE asks: a catalogue revision the differential arbitrated
   (+READER-CORPUS-CATALOGUE-REVISIONS+), or a conversion empty or stale
   upstream (+QT3-XQUERYX-CONVERSIONS-NOT-THE-ORACLE+, D2, 2026-10-15)."
  (and (or (assoc key +reader-corpus-catalogue-revisions+ :test #'string=)
           (assoc key +qt3-xqueryx-conversions-not-the-oracle+ :test #'string=))
       t))

(defun qt3-xqueryx-file (test-set-file set-name case-name)
  "The XQueryX file for one case, or NIL if the corpus has none.

   The corpus is laid out as `xqueryx/<group>/<set-name>/<case>.xml`
   where the group is the test-set file's own directory and the set
   name is the catalog's — `fn/count.xml` named `fn-count` becomes
   `xqueryx/fn/fn-count/`. Both halves are needed: neither the path
   nor the name alone determines the directory.

   Returns NIL rather than signalling for a missing file, and also for
   a ZERO-BYTE one: the W3C converter left 19 empty files where a case
   failed to convert, and those are absences dressed as presences — and
   for a file that converts another query than the case's own
   (QT3-XQUERYX-CONVERSION-SUPERSEDED-P), which is no presence either."
  (let* ((group (first (last (pathname-directory (pathname test-set-file)))))
         (path (and group set-name
                    (merge-pathnames (format nil "~a/~a/~a.xml"
                                             group set-name case-name)
                                     *qt3-xqueryx-root*))))
    (when (and path (probe-file path)
               (not (qt3-xqueryx-conversion-superseded-p
                     (format nil "~a/~a/~a.xml" group set-name case-name))))
      (with-open-file (s path :element-type '(unsigned-byte 8))
        (when (plusp (file-length s)) path)))))

(defun qt3-xquery-case-source (xqueryx-file test-expr)
  "The source an XQuery-only case runs from: its XQueryX file when the
   corpus ships one, else (:TEXT TEST-EXPR) — the case's own text, for the
   XQuery reader. Until 2026-10-08 a case with no XQueryX file was skipped
   without a word (QT3 modules-30/31/32 among them), though the reader reads
   XQuery text and is the front end such a case is written for."
  (or xqueryx-file
      (and test-expr (plusp (length test-expr)) (list :text test-expr))))

(defparameter +qt4-optional-extensions+
  '(("cl-xml-vocabularies/xquery-update" . :xquery-update))
  "The optional extensions the QT4 gate measures ON, (SYSTEM . KEY): the
   corpus's upd/ sets need the XQuery Update Facility (their XQUpdate
   feature dependency). Every other suite in a gate image measures the
   core, so the key is on only inside CALL-WITH-QT4-CORPUS (test/gate-40.lisp)
   and the pins that ask for it (2026-10-23, docs/backlog/xquery-update.xhtml).")

(defun ensure-qt4-optional-extensions ()
  "Load each of +QT4-OPTIONAL-EXTENSIONS+ and answer their keys, leaving a
   key OFF in the global EVAL::*LOADED-EXTENSIONS* when it was off before
   the load: loading the system turns it on, and this image's other suites
   measure the core grammar and evaluator."
  (loop for (system . key) in +qt4-optional-extensions+
        do (let ((on-before (member key cl-xml-vocabularies/eval::*loaded-extensions*)))
             (unless (asdf:component-loaded-p (asdf:find-system system))
               (asdf:load-system system))
             (unless on-before
               (setf cl-xml-vocabularies/eval::*loaded-extensions*
                     (remove key cl-xml-vocabularies/eval::*loaded-extensions*))))
        collect key))

(defvar *qt3-update-steps* '()
  "The queries a multi-step case runs BEFORE the one its result judges, in
   order — the QT4 catalogue's update cases (upd/): a `<test update=\"true\">'
   then one or more `<test>', each evaluated over the same sources once the
   one before it has applied its pending updates (XQUF 3.0 §2.5: a query is
   a snapshot). Bound per case by %RUN-QT3-TEST-SET; EVAL-QT3-XQUERY-CASE
   runs them. Added 2026-10-23 (the x86-64 Linux machine day12 item 01).")

(defun eval-qt3-xquery-case (source &key context-item variables uri-map
                                         base-dir namespaces decimal-formats
                                         schemas)
  "Read and evaluate one XQuery-band case under the QT3 context. SOURCE is
   the case's XQueryX file, translated (XQX:TRANSLATE-FILE), or (:TEXT
   QUERY), the case's own text read by the XQuery reader (XQ:PARSE-XQUERY)
   when the corpus ships no XQueryX for it (QT3-XQUERY-CASE-SOURCE). Both
   front ends answer (values FORM MODULE-NAMESPACES), and from there the
   case is ONE: the same environment, the same namespace merge.

   The query's own `declare namespace` bindings are merged UNDER the
   test environment's, so a prefix the environment defines wins — the
   environment is the harness speaking about the fixture, and the
   prolog is the query speaking about itself. Without this merge every
   query using a prefix it declared itself raised XPST0081, which was
   the single largest failure class when the band was first run."
  ;; a multi-step case's earlier queries first, each its own snapshot over
  ;; the same sources; an error one raises is the case's (*QT3-UPDATE-STEPS*)
  (dolist (step *qt3-update-steps*)
    (let ((*qt3-update-steps* '()))
      (eval-qt3-xquery-case (list :text step)
                            :context-item context-item :variables variables :uri-map uri-map
                            :base-dir base-dir :namespaces namespaces
                            :decimal-formats decimal-formats :schemas schemas)))
  (multiple-value-bind (form module-namespaces)
      (if (and (consp source) (eq (first source) :text))
          (xq:parse-xquery (second source))
          (xqx:translate-file source))
    (with-qt3-evaluation-context (:uri-map uri-map :base-dir base-dir
                                  :decimal-formats decimal-formats
                                  :schemas schemas)
      (let ((nav:*default-element-namespace* (qt3-default-element-namespace namespaces)))
        (xq:eval-s-xquery
         form
         :environment (qt3-environment context-item variables
                                       (append namespaces module-namespaces)))))))

(defun run-qt3-case-via-xqueryx (xqueryx-file result-elem name verbose
                                 env-spec context-item env-params base-dir)
  "Run one XQuery-band case and tally it. XQUERYX-FILE is its source: the
   XQueryX file, or (:TEXT QUERY) for the XQuery reader when the corpus
   ships none (QT3-XQUERY-CASE-SOURCE, 2026-10-08) — one band, one log.

   Returns :pass / :fail / :skip — the same contract as the text
   route, so `run-qt3-test-set` counts both the same way and the
   suite's totals mean one thing rather than two."
  (let ((outcome (run-one-qt3-xquery-test
                  xqueryx-file result-elem name verbose
                  :context-item context-item
                  :variables env-params
                  :uri-map (getf env-spec :uri-map)
                  :base-dir base-dir
                  :namespaces (getf env-spec :namespaces)
                  :decimal-formats (getf env-spec :decimal-formats)
                  :schemas (getf env-spec :schemas))))
    (when *qt3-band-outcome-log*
      (push (list *qt3-current-set-file* name outcome) (car *qt3-band-outcome-log*)))
    (qt3-tally (ecase outcome (:pass :pass) (:fail :fail) (:skip :skip)))
    (unless (eq outcome :skip) (qt3-tally :run))
    outcome))

(defun qt3-expected-error-outcome (name desc result kind verbose &optional (marker ""))
  "The shared decision for an expected-error verdict — the corpus
   wanted a refusal and the engine returned RESULT instead. A
   declared case (`*qt3-known-expected-error-skips*`) stays a SKIP,
   unchanged from before this ratchet existed; anything else is a
   hard :FAIL, named here so a regression shows up in the ordinary
   suite output without needing `verbose`.

   Also the census point: this is where the verdict is FINAL, so it
   is where `*qt3-expected-error-log*` is written. MARKER tags the
   front end (\" [xq]\" for the XQueryX route) so a red line says
   which one produced it."
  (when *qt3-expected-error-log*
    (push (list :set *qt3-current-set-file* :case *qt3-current-case-name*
                :code (cdr kind))
          (car *qt3-expected-error-log*)))
  (if (qt3-expected-error-known-p *qt3-current-set-file* *qt3-current-case-name*)
      (progn (when verbose (format t "  SKIP ~A~A (~A)~%" name marker desc)) :skip)
      (progn (format t "  x  ~A~A: ~A — undeclared missing refusal (got ~S)~%"
                      name marker desc result)
             :fail)))

(defun qt3-assert-type-outcome (name desc result verbose &optional (marker ""))
  "The verdict for a case whose `assert-type` did not hold. A DECLARED
   case (`*qt3-known-assert-type-failures*`) stays a SKIP; anything
   else is a hard :FAIL.

   Case-level, deliberately, and for the same reason
   QT3-EXPECTED-ERROR-OUTCOME is: an `all-of` treats a truthy :SKIP as
   a satisfied conjunct, so a declared failure resolved at the
   ASSERTION level would be swallowed by its siblings and the case
   would score green again — which is precisely the auto-pass this
   whole change exists to remove."
  (when *qt3-assert-type-log*
    (push (list :set *qt3-current-set-file* :case *qt3-current-case-name*)
          (car *qt3-assert-type-log*)))
  (if (qt3-assert-type-known-p *qt3-current-set-file* *qt3-current-case-name*)
      (progn (when verbose (format t "  SKIP ~A~A (~A, declared)~%" name marker desc))
             :skip)
      (progn (format t "  x  ~A~A: ~A — undeclared assert-type failure (got ~S)~%"
                     name marker desc result)
             :fail)))

(defun qt3-assert-outcome (name desc result verbose &optional (marker ""))
  "The verdict for a case whose plain `assert' evaluated false. A DECLARED
   case (*QT3-KNOWN-ASSERT-FAILURES*) stays a SKIP; anything else is a hard
   :FAIL. Case-level, for QT3-ASSERT-TYPE-OUTCOME's reason: an `all-of'
   treats a truthy :SKIP as a satisfied conjunct."
  (when *qt3-assert-log*
    (push (list :set *qt3-current-set-file* :case *qt3-current-case-name*)
          (car *qt3-assert-log*)))
  (if (find-if (lambda (e) (and (string= (first e) *qt3-current-set-file*)
                                (string= (second e) *qt3-current-case-name*)))
               *qt3-known-assert-failures*)
      (progn (when verbose (format t "  SKIP ~A~A (~A, declared)~%" name marker desc))
             :skip)
      (progn (format t "  x  ~A~A: ~A — undeclared assert failure (got ~S)~%"
                     name marker desc result)
             :fail)))

(defun run-one-qt3-xquery-test (source result-elem name verbose
                                &key context-item variables uri-map base-dir
                                     namespaces decimal-formats schemas)
  "Run one XQuery-band case from SOURCE — its XQueryX file, or (:TEXT
   QUERY) for the XQuery reader (QT3-XQUERY-CASE-SOURCE). Mirrors
   `run-one-qt3-test-v2`'s outcome contract exactly — :pass / :fail /
   :skip, expected errors honoured — so the front ends produce comparable
   numbers. Lines say which front end read the case: [xq] the XQueryX
   translator, [xr] the XQuery reader.

   A translation failure is a SKIP rather than a fail: it means the
   corpus has a shape the translator does not cover, which is a gap in
   our reach and not a wrong answer from the engine. The translator's
   own suite is what holds coverage to account (it asserts zero
   unsupported productions across all 29,027 files); counting the same
   gap as a failure here would double-count it and, worse, would make
   this suite's number move for a reason that has nothing to do with
   conformance. The reader has no such class: what it cannot read raises
   a QT3 error code (XPST0003), judged like any other."
  (let ((marker (if (and (consp source) (eq (first source) :text)) " [xr]" " [xq]")))
    (handler-case
        (let ((result (eval-qt3-xquery-case source
                                            :context-item context-item
                                            :variables variables
                                            :uri-map uri-map
                                            :base-dir base-dir
                                            :namespaces namespaces
                                            :decimal-formats decimal-formats
                                            :schemas schemas)))
          ;; its value, for a failure's digest (internal record of 2026-11-29)
          (note-case-value result #'case-value-rendering)
          (multiple-value-bind (pass desc kind) (with-qt3-environment-schemas (schemas)
                                                  ;; its assertions in its language
                                                  ;; (QT3-ASSERTION-EXPRESSION-VALUE)
                                                  (let ((*qt3-assertion-route* :xquery))
                                                    (check-qt3-assertion result result-elem)))
            (cond
              ;; an accepted value (+QT-ACCEPTED-ANSWERS+, internal record of 2026-12-10) is a pass
              ((and (null pass)
                    (qt3-accepted-answer-outcome name verbose marker :value
                                                 (lambda () (case-value-rendering result)))))
              ((qt3-expected-error-p kind)
               (qt3-expected-error-outcome name desc result kind verbose marker))
              ((eq kind :assert-type-failure)
               (qt3-assert-type-outcome name desc result verbose marker))
              ((eq kind :assert-failure)
               (qt3-assert-outcome name desc result verbose marker))
              ((eq pass :skip)
               (when verbose (format t "  SKIP ~A (~A)~%" name desc))
               :skip)
              (pass (when verbose (format t "  +  ~A~A~%" name marker)) :pass)
              (t (format t "  x  ~A~A: ~A (got ~S)~%" name marker desc result)
                 :fail))))
      (xqx:xqueryx-error (e)
        (note-case-reason :translation)
        (when verbose (format t "  SKIP ~A~A (translation: ~A)~%" name marker e))
        :skip)
      (storage-condition (c)
        (qt3-exhausted-outcome name c marker))
      ;; its environment's source failed strict validation: a FAIL, whatever
      ;; the case expects (QT3-INVALID-ENVIRONMENT-SOURCE; internal record of 2026-11-23)
      (qt3-invalid-environment-source (e)
        (note-case-reason :environment-source-invalid)
        (format t "  x  ~A~A: ~A~%" name marker e)
        :fail)
      (error (e)
        (note-case-code e)
        ;; An expected error is a pass — the case may exist precisely to
        ;; assert that this query raises. Whether it stays a pass, given
        ;; the RAISED code, is `qt3-raise-path-outcome`'s decision.
        (if (qt3-result-admits-error-p result-elem)
            (qt3-raise-path-outcome name verbose result-elem e marker)
            ;; an accepted raise (+QT-ACCEPTED-ANSWERS+, internal record of 2026-12-10) is a pass
            (or (qt3-accepted-answer-outcome name verbose marker :raised (qt3-raised-code e))
                (progn (format t "  x  ~A~A: signaled ~A~%" name marker e) :fail)))))))

(defun run-one-qt3-test-v2 (test-expr result-elem name verbose
                            &key context-item variables uri-map base-dir
                                 namespaces decimal-formats schemas)
  "Run one test case using the full parser pipeline."
  (handler-case
      (let ((result (eval-qt3-test-expr test-expr :context-item context-item
                                        :variables variables
                                        :uri-map uri-map
                                        :base-dir base-dir
                                        :namespaces namespaces
                                        :decimal-formats decimal-formats
                                        :schemas schemas)))
        ;; its value, for a failure's digest (internal record of 2026-11-29)
        (note-case-value result #'case-value-rendering)
        (multiple-value-bind (pass desc kind)
            (with-qt3-environment-schemas (schemas)
              (check-qt3-assertion result result-elem))
          (cond
            ;; an accepted value (+QT-ACCEPTED-ANSWERS+, internal record of 2026-12-10) is a pass
            ((and (null pass)
                  (qt3-accepted-answer-outcome name verbose "" :value
                                               (lambda () (case-value-rendering result)))))
            ((qt3-expected-error-p kind)
             (qt3-expected-error-outcome name desc result kind verbose))
            ((eq kind :assert-type-failure)
             (qt3-assert-type-outcome name desc result verbose))
            ((eq kind :assert-failure)
             (qt3-assert-outcome name desc result verbose))
            ((eq pass :skip)
             (when verbose (format t "  SKIP ~A (~A)~%" name desc))
             :skip)
            (pass
             (when verbose (format t "  +  ~A~%" name))
             :pass)
            (t
             (format t "  x  ~A: ~A (got ~S)~%" name desc result)
             :fail))))
    (cl-xml-vocabularies/parser:xpath-parse-error (e)
      (declare (ignore e))
      ;; Distinguished from a plain :skip so the caller can RETRY the
      ;; case through XQueryX.
      ;;
      ;; The `spec="XQ…"` dependency undercounts the XQuery band: a
      ;; case can be declared applicable to XPath and still have a
      ;; `<test>` body the XPath grammar cannot read — the whole of
      ;; prod-FLWORExpr is like this, 21 cases marked applicable that
      ;; this driver has always recorded as parse-error skips. The
      ;; dependency says what the case is ABOUT; only trying to parse
      ;; it says what front end can reach it.
      (when verbose
        (format t "  SKIP ~A (parse error)~%" name))
      :skip-parse)
    (cl-xml-vocabularies/eval:xpath-evaluation-error (e)
      (note-case-code e)
      ;; Typed XPath error — does the case admit one anywhere in its
      ;; assertion tree? Same question as the generic handler below.
      ;; Whether it stays a pass, given the RAISED code, is
      ;; `qt3-raise-path-outcome`'s decision.
      (if (qt3-result-admits-error-p result-elem)
          (qt3-raise-path-outcome name verbose result-elem e)
          ;; an accepted raise (+QT-ACCEPTED-ANSWERS+, internal record of 2026-12-10) is a pass
          (or (qt3-accepted-answer-outcome name verbose "" :raised (qt3-raised-code e))
              (progn
                (format t "  x  ~A: signaled ~A~%" name e)
                :fail))))
    (storage-condition (e)
      (qt3-exhausted-outcome name e))
    ;; its environment's source failed strict validation: a FAIL, whatever
    ;; the case expects (QT3-INVALID-ENVIRONMENT-SOURCE; internal record of 2026-11-23)
    (qt3-invalid-environment-source (e)
      (note-case-reason :environment-source-invalid)
      (format t "  x  ~A: ~A~%" name e)
      :fail)
    (error (e)
      (note-case-code e)
      (if (qt3-result-admits-error-p result-elem)
          (qt3-raise-path-outcome name verbose result-elem e)
          ;; an accepted raise (+QT-ACCEPTED-ANSWERS+, internal record of 2026-12-10) is a pass
          (or (qt3-accepted-answer-outcome name verbose "" :raised (qt3-raised-code e))
              (progn
                (format t "  x  ~A: signaled ~A~%" name e)
                :fail))))))

;;; ===================================================================
;;; Run a single test-set file (v2 — uses parser)
;;; ===================================================================

(defun parse-env-source (source-file base-dir &optional schemas (mode :lax))
  "Parse a source XML file for an environment. Returns a document or
   NIL, and as a second value the VIOLATIONS of a STRICT validation (NIL
   when it found none, or when MODE is :LAX).

   ONE READER: the slice scaffold, from the file
   (NAV:PARSE-FILE-WITH-BASE-URI) — the tree fn:doc, the XSLT 3.0
   driver and every production parse build, so a QT3 case runs on the
   document production gets and the octet routes (NAV:NODE-CONTENT-OCTETS
   and its consumers) can answer for it.

   Until 2026-10-10 an UNVALIDATED source — the overwhelming majority —
   was read by the FXML DOM builder instead, a tree production never
   builds. Measured over the whole corpus before the switch (afl-qs QS0,
   QS1): not one gated or booked case changed outcome; 8 ungated cases
   went FAIL -> PASS (fn:name of an unnamed node, order across two
   documents); and every structural difference between the two trees
   over the 186 sources had the scaffold on the spec's side — element
   content whitespace discarded (XDM 3.1 §6.7.3), one text node across a
   CDATA section (XDM 3.1 §6.2.3), xml:id normalised (XDM 3.1 §6.3.3), an
   XML 1.1 prefix undeclaration read. No case needs the old reader, so
   there is no exception table.

   WITH schemas (arc 5) the source is also validated, mirroring what
   TRANSFORM does for a stylesheet with imported schemas
   (src/xslt/xslt.lisp's *SOURCED-DOCUMENT-VALIDATOR* binding): type
   annotations live in the scaffold's and the piece table's own type
   columns, and an unvalidated tree answers DEFAULT-TYPE-ANNOTATION for
   everything (see NAV:TYPE-ANNOTATION's docstring).

   IN THE DECLARED MODE (internal record of 2026-11-23, decision of 2026-11-23). MODE is the source's
   validation= (QT3-ENVIRONMENT-SPEC reads the catalogue's
   validationAttr). :LAX types what validates and leaves the rest alone,
   which is the mode's whole definition, so its violations are not
   reported and an error inside it falls back to the unvalidated parse.
   :STRICT reports: what the assessment finds wrong — its violations, its
   document-level ones, the error it raised, or no schema to assess
   against — is the second value, for the environment to record
   (QT3-ENVIRONMENT-INVALID-SOURCE); the document is still returned.
   Until internal record of 2026-11-23 every validated source was assessed :LAX whatever it
   declared and nothing was reported; the XSLT driver has honoured the
   declared mode since 2026-09-04 (VALIDATE-SOURCE-DOCUMENT)."
  (when source-file
    (let ((source-path (merge-pathnames source-file base-dir)))
      (when (probe-file source-path)
        (handler-case
            (let* ((parsed (nav:parse-file-with-base-uri source-path))
                   (violations '())
                   (doc (cond
                          ;; validated in place, or a copy with each element's schema
                          ;; default as its text (the engine's owner; L1b, 2026-10-09)
                          ;; and, as the XSLT host builds its PSVI, without the
                          ;; whitespace text the validation marked insignificant
                          ;; in element-only content: XDM 3.1 §6.7.4 Construction
                          ;; from a PSVI empties such a text node, and an empty
                          ;; text node is discarded. Until 2026-10-08 QT3 kept
                          ;; them, so `$e/node()' under a restricted complex
                          ;; type was three nodes, not one (step-expr-si-2)
                          ((and (eq mode :strict) (null schemas))
                           (setf violations
                                 (list "validation=strict, and the environment has no schema to assess against"))
                           parsed)
                          ((eq mode :strict)
                           (handler-case
                               (multiple-value-bind (result found root-found-p document-violations)
                                   (cl-xml-vocabularies/xslt::validate-document-applying-defaults
                                    parsed schemas :mode :strict)
                                 (declare (ignore root-found-p))
                                 (setf violations (append found document-violations))
                                 (cl-xml-vocabularies/xslt::%discard-emptied-whitespace result))
                             (error (e)
                               (setf violations (list (princ-to-string e)))
                               parsed)))
                          (schemas
                           (or (ignore-errors
                                (cl-xml-vocabularies/xslt::%discard-emptied-whitespace
                                 (cl-xml-vocabularies/xslt::validate-document-applying-defaults
                                  parsed schemas :mode :lax)))
                               parsed))
                          (t parsed))))
              ;; The document node's base-uri is its [base URI] — the file
              ;; it was read from (XDM 3.1 §6.1.3 Construction from an
              ;; Infoset; NAV:PARSE-FILE-WITH-BASE-URI records the same, by
              ;; the same owner) — set again here for the validated COPY,
              ;; which is a new document: no source recorded one until
              ;; 2026-10-09, so base-uri(/) was () beside a document-uri,
              ;; however it was called (QT3 function-literal-020, Q2)
              (when doc
                (setf (nav:base-uri doc) (namestring source-path)))
              (values doc violations))
          (error () nil))))))

(defun qt3-decimal-format (elem)
  "Build a decimal-format struct from a QT3 <decimal-format>
   declaration. Character-valued attributes take their first
   character (an empty one is skipped); infinity / NaN are strings.
   The property → slot map is FN::SET-DECIMAL-FORMAT-PROPERTY, the one the
   XSLT compiler and XQuery's `declare decimal-format' set through
   (2026-10-08)."
  (let ((df (cl-xml-vocabularies/fn::make-decimal-format)))
    (dolist (attr '("decimal-separator" "grouping-separator" "digit" "zero-digit"
                    "pattern-separator" "minus-sign" "percent" "per-mille"
                    "exponent-separator" "infinity" "NaN"))
      (let ((v (qt3-attr elem attr)))
        (when (and v (or (plusp (length v)) (member attr '("infinity" "NaN") :test #'string=)))
          (cl-xml-vocabularies/fn::set-decimal-format-property df attr v))))
    df))

(defun qt3-param-name (param)
  "The name a <param> binds, as the engine names a variable: a prefix the
   element's in-scope namespaces bind becomes `Q{uri}local' — the name a
   query's `$p:local' resolves to (the XQueryX translator's QNAME-STRING,
   the text reader's VAR-SYMBOL). Kept lexical when the prefix is not
   bound there. Until 2026-10-02 every prefixed param bound the lexical
   `p:local', which no prefixed reference ever named (QT3
   fn-load-xquery-module-032/038: <param name=\"evm:var3\" xmlns:evm=…>)."
  (let* ((name (qt3-attr param "name"))
         (colon (and name (position #\: name)))
         (uri (and colon (cdr (assoc (subseq name 0 colon)
                                     (nav:in-scope-namespace-bindings param)
                                     :test #'equal)))))
    (if (and uri (plusp (length uri)))
        (format nil "Q{~a}~a" uri (subseq name (1+ colon)))
        name)))

(defun qt3-collection-entry (collection base-dir uri-map)
  "One catalogue <collection uri=…> as an FN:*AVAILABLE-COLLECTIONS* entry.
   Its <source file=…> members are file: URIs, retrieved as documents; its
   <query> members are expressions whose VALUES are the collection's items
   (the catalogue's `integer-collection': <query>1 to 10</query>), so a
   collection with any query is an item collection (URI :ITEMS . ITEMS) —
   each query evaluated as XPath with the environment's resources and
   BASE-DIR as its static base, the sources' documents in order among
   them. XPath 3.1 §2.1.2: available collections map a URI to `sequences
   of items'. Until 2026-10-09 the queries were not read and the
   collection was empty (QT3 cbcl-collection-002..004, UseCaseR31-026,
   -027). A query that raises contributes nothing, so the cases that use
   it fail on their own terms."
  (let ((uri (or (qt3-attr collection "uri") ""))
        (files (loop for s in (qt3-children collection "source")
                     for f = (qt3-attr s "file")
                     when f
                       ;; the engine's rendering (internal record of 2026-12-16): on Windows
                       ;; file:///C:/…, where `file://' + the namestring
                       ;; made the drive an authority, refused
                       ;; …the path rendered, a catalogue fragment kept as written
                       collect (let ((hash (position #\# f)))
                                 (concatenate 'string
                                              (cl-xml-vocabularies/fn::path-to-file-uri
                                               (merge-pathnames (subseq f 0 hash) base-dir))
                                              (if hash (subseq f hash) ""))))))
    (if (null (qt3-children collection "query"))
        (cons uri files)
        (list* uri :items
               (with-qt3-evaluation-context (:uri-map uri-map :base-dir base-dir)
                 (append
                  ;; fn:doc, |com.afluentlife.fn|'s (internal record of 2026-12-12: the name
                  ;; CL-XML-VOCABULARIES/FN::|doc| names no function; SBCL
                  ;; never took it, every such collection having no source,
                  ;; and Clozure CL refused #' of it at once)
                  (mapcar #'fn:|doc| files)
                  (loop for q in (qt3-children collection "query")
                        append (handler-case
                                   (let ((v (xeval:evaluate-xpath
                                             (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                          (nav:string-value q)))))
                                     ;; a range (`1 to 10') is a carrier for
                                     ;; its integers, not one item
                                     (loop for item in (if (listp v) v (list v))
                                           append (if (cl-xml-vocabularies/sequences:xpath-range-p item)
                                                      (cl-xml-vocabularies/sequences:materialize item)
                                                      (list item))))
                                 (error () nil)))))))))

(defun qt3-resource-override (uri path media-type encoding)
  "One catalogue <resource uri= file=> as a FN:*URI-RESOURCE-OVERRIDES*
   entry: (URI . PATH), or, when the resource declares an ENCODING, (URI
   :path PATH :media-type MEDIA-TYPE :charset ENCODING) — the catalogue's
   statement of what a transport would say, which the engine reads as
   external encoding information (FN:URI-OVERRIDE-METADATA).
   spec:fn-40#func-unparsed-text “fn:unparsed-text”: `The encoding candidate is chosen as follows:
   external encoding information if available', and FOUT1200 is raised
   only `if the encoding candidate is absent'. Until 2026-10-28 the
   declaration was dropped, so text-plain-iso-8859-1.txt was decoded as
   UTF-8 — FOUT1190 under 3.1 (which QT3 fn-unparsed-text-045 accepts),
   FOUT1200 under 4.0 (which QT4's -045 does not; internal record of 2026-10-28 S12)."
  (if encoding
      (list uri :path path :media-type media-type :charset encoding)
      (cons uri path)))

(defun qt3-environment-spec (env-elem base-dir)
  "Materialize one <environment>: (:context dom-or-nil :params alist).
   PARAMS are <param name select> declarations evaluated as
   context-free XPath (gap-29: fn/document-uri and friends bind
   $uri this way — before this, every such test died with
   `unbound variable`)."
  (let* ((source-elem (qt3-child env-elem "source"))
         ;; The environment's own vocabulary scope, bound from here on:
         ;; its schemas are walked INTO it, its sources validated under
         ;; it, and the spec carries it to the cases that use the
         ;; environment (QT3-ENVIRONMENT-SCHEMAS). Nothing is left in the
         ;; image registry. An environment with no <schema> binds none.
         (scope (and (qt3-children env-elem "schema")
                     (cl-xml-vocabularies/xsd:make-vocabulary-scope)))
         (cl-xml-vocabularies/xsd:*vocabulary-scope*
           (or scope cl-xml-vocabularies/xsd:*vocabulary-scope*))
         ;; <schema uri file> — the QT3 catalog's own mechanism for a
         ;; schema-aware environment, and until arc 5 the driver read
         ;; it not at all: every case whose types come from an
         ;; environment schema was gated out by
         ;; *QT3-UNSUPPORTED-FEATURES* instead, so nothing ever noticed
         ;; the reader was missing. These vocabularies become the XPath
         ;; static context's IN-SCOPE SCHEMA TYPES — the same role
         ;; xsl:import-schema plays for a stylesheet (see
         ;; src/xslt/xslt.lisp's *IN-SCOPE-SCHEMA-VOCABULARIES*
         ;; binding, which this deliberately mirrors rather than
         ;; inventing a second path).
         ;;
         ;; Bound BEFORE the source document, because it decides which
         ;; BACKEND that document gets parsed with — see
         ;; PARSE-ENV-SOURCE.
         ;;
         ;; A schema that will not load is DROPPED, not raised: the
         ;; walker's robustness on arbitrary third-party schemas is
         ;; its own tracked residue, and a loader defect must show up
         ;; as the dependent cases failing on their own terms rather
         ;; than as an error escaping environment construction and
         ;; taking the whole test-set's other cases with it. A schema
         ;; REFUSED under *STRICT-READINGS* is not that: the refusal is
         ;; kept and is each case's result (QT3-ENVIRONMENT-REFUSAL;
         ;; internal record of 2026-11-14, decision of 2026-11-14).
         ;;
         ;; A <schema role="import"> with NO file names a schema the
         ;; processor ships — the catalogue's json-ns, `Either the test
         ;; driver or the product under test is expected to recognize this
         ;; URI … XPath test drivers are expected to recognize
         ;; role='import'' — found as XQuery's `import schema' finds one
         ;; (XSD:BUILTIN-SCHEMA-PATHNAME). Unread until 2026-10-09 (Q1),
         ;; when the static analysis phase began to ask the in-scope
         ;; element declarations and `schema-element(j:array)' found none
         ;; (QT3 json-to-xml-017, -037, -038).
         (refusals '())
         (schemas
           (loop for s in (qt3-children env-elem "schema")
                 for sfile = (qt3-attr s "file")
                 for path = (cond (sfile (merge-pathnames sfile base-dir))
                                  ((equal (qt3-attr s "role") "import")
                                   (cl-xml-vocabularies/xsd:builtin-schema-pathname
                                    (qt3-attr s "uri"))))
                 when path
                   append (handler-case
                              (list (cl-xml-vocabularies/xsd:walk-xsd-pathname path))
                            ;; REFUSED while walked (*STRICT-READINGS*): kept,
                            ;; and the environment's cases answer it
                            ;; (QT3-ENVIRONMENT-REFUSAL; internal record of 2026-11-14, decision of 2026-11-14)
                            (nav:skipped-rec-feature-refused (c)
                              (push c refusals)
                              nil)
                            (error () nil))))
         ;; SOURCES, all of them. This read `(qt3-child env-elem
         ;; "source")` -- the FIRST source only -- and only role=".".
         ;; Two defects in one shape (2026-08-27, tractability S1b
         ;; residue): a second <source> of ANY role was dropped, and a
         ;; `role="$name"` source -- the QT3 catalog's mechanism for
         ;; binding a DOCUMENT to a VARIABLE (works-and-staff binds
         ;; $works and $staff this way) -- was never read at all. 83 of
         ;; the 103 post-19b8bc7 unbound-variable failures were exactly
         ;; $works; the interning fix repaired <param> bindings and
         ;; could not touch these because the driver never produced
         ;; them.
         (dom nil)
         ;; the sources that FAILED strict validation, (FILE VIOLATION…)
         ;; each: the environment's recorded failure (internal record of 2026-11-23)
         (invalid-sources '())
         (var-sources
           (loop for s-elem in (qt3-children env-elem "source")
                 for role = (qt3-attr s-elem "role")
                 ;; VALIDATED only when the source asks: the catalogue's
                 ;; @validation `indicates … whether the source document is
                 ;; to be validated against the schema defined for that
                 ;; environment' (catalog-schema.xsd, validationAttr), and
                 ;; one with none is not. Every source of a schema-bearing
                 ;; environment was validated until 2026-10-09 (R2): QT3
                 ;; qischema032's unvalidated @type read as an xs:QName, and
                 ;; XQTY0086 refused its copy. IN THE MODE IT DECLARES, strict
                 ;; or lax (PARSE-ENV-SOURCE): every one was assessed lax, and a
                 ;; strict failure dropped, until internal record of 2026-11-23 (decision of 2026-11-23)
                 for mode = (cdr (assoc (qt3-attr s-elem "validation")
                                        '(("strict" . :strict) ("lax" . :lax))
                                        :test #'equal))
                 for (parsed violations) = (multiple-value-list
                                            (parse-env-source (qt3-attr s-elem "file")
                                                              base-dir
                                                              (and mode schemas)
                                                              (or mode :lax)))
                 ;; a source the catalogue marks mutable="true" (`subject to
                 ;; XQuery update', catalog-schema.xsd) enters edit mode: a
                 ;; piece document of its own, which the update facility's
                 ;; edits act on in place (DOM:PD-FROM-SCAFFOLD, 2026-10-23)
                 for d = (if (and parsed (equal (qt3-attr s-elem "mutable") "true"))
                             (nav:pd-from-scaffold parsed)
                             parsed)
                 ;; The document URI is the source's declared uri, else
                 ;; the file it was read from (XDM 3.1 dm:document-uri: the
                 ;; absolute URI of the resource it was constructed
                 ;; from). Recorded only for a declared uri until
                 ;; 2026-10-07, so document-uri(/) of a plain
                 ;; <source file=...> was empty (QT3 fn-document-uri-
                 ;; 20/21/36/37, fn-doc-available-5).
                 do (when violations
                      (push (cons (qt3-attr s-elem "file") violations) invalid-sources))
                    (when d
                      (cl-xml-vocabularies/fn:record-document-uri
                        d (or (qt3-attr s-elem "uri")
                              (cl-xml-vocabularies/fn::path-to-file-uri
                               (merge-pathnames (qt3-attr s-elem "file") base-dir))))
                      ;; An ABSOLUTE declared uri is the base URI too: the
                      ;; catalogue's uriAttr is the URI `used in a call to
                      ;; the doc() function to retrieve this source document'
                      ;; (catalog-schema.xsd), and a document retrieved from
                      ;; a URI has it as its [base URI] (XDM 3.1 §6.1.3) — as
                      ;; fn-transform-21 already sees through
                      ;; stylesheet-location. Until 2026-10-21 the base stayed
                      ;; the file's path, so a stylesheet-node's static base
                      ;; URI was a local path (fn-transform-42). A relative
                      ;; declared uri (fn/doc's id/…) keeps the file's.
                      (let ((declared (qt3-attr s-elem "uri")))
                        (when (and declared
                                   (cl-xml-vocabularies/fn::parse-uri-scheme declared))
                          (setf (nav:base-uri d) declared))))
                 when (and d role (string= role ".") (null dom))
                   do (setf dom d)
                 when (and d role (> (length role) 1)
                           (char= (char role 0) #\$))
                   collect (cons (subseq role 1) d)))
         (params
           (append
            var-sources
            (loop for p in (qt3-children env-elem "param")
                  for pname = (qt3-param-name p)
                  for select = (qt3-attr p "select")
                  when (and pname select)
                    collect (cons pname
                                  (handler-case
                                      (xeval:evaluate-xpath select)
                                    (error () select))))))
         ;; <namespace prefix uri> — the test's STATIC context. A
         ;; test-set declares the prefixes its expressions use, and
         ;; nothing was reading them: name tests fell back to the
         ;; source document's own declarations, which is a different
         ;; context that merely tends to agree.
         (namespaces
           (loop for n in (qt3-children env-elem "namespace")
                 for prefix = (qt3-attr n "prefix")
                 for uri = (qt3-attr n "uri")
                 when (and prefix uri) collect (cons prefix uri)))
         ;; <decimal-format> declarations (gap-40): each becomes a
         ;; decimal-format struct in the registry the format-number
         ;; family consults; an unnamed declaration is the default.
         (decimal-formats
           (loop for d in (qt3-children env-elem "decimal-format")
                 ;; keyed by EXPANDED name, as the engine's registry is
                 ;; (FN::DECIMAL-FORMAT-KEY). A prefix resolves in the
                 ;; <decimal-format> element's OWN namespaces — the catalog
                 ;; writes `xmlns:x="http://a.ns/" name="x:one"' on it
                 ;; (numberformat83/87/88) — then in the environment's
                 ;; <namespace> declarations.
                 collect (cons (let ((name (qt3-attr d "name")))
                                 (and name
                                      (or (cl-xml-vocabularies/fn::decimal-format-name-key
                                           name (lambda (p)
                                                  (or (cdr (assoc p (nav:in-scope-namespace-bindings d)
                                                                  :test #'equal))
                                                      (cdr (assoc p namespaces :test #'equal)))))
                                          name)))
                               (qt3-decimal-format d))))
         ;; <resource uri file> and <source uri file> map remote URIs
         ;; onto local fixtures — fn:doc/fn:unparsed-text resolve
         ;; through the engine's *uri-resource-overrides* (gap-30).
         ;; EVERY <source uri file>, not the first: the same first-only
         ;; shape VAR-SOURCES above was fixed for (2026-08-27) survived
         ;; here, so a second source never reached the override table —
         ;; fn/transform's works-mod-uri2 declares render.xsl as its SECOND
         ;; source, and 16 cases merged its URI onto a directory as a path
         ;; (FOXT0002, 2026-10-04; the 2026-10-03 engine fix to
         ;; %FN-TRANSFORM-RESOLVE consults this table, which never held it).
         (uri-map
           (append
             (loop for s-elem in (qt3-children env-elem "source")
                   for suri = (qt3-attr s-elem "uri")
                   for sfile = (qt3-attr s-elem "file")
                   when (and suri sfile)
                     collect (cons suri (merge-pathnames sfile base-dir)))
             (loop for r in (qt3-children env-elem "resource")
                   for ruri = (qt3-attr r "uri")
                   for rfile = (qt3-attr r "file")
                   when (and ruri rfile)
                     collect (qt3-resource-override ruri (merge-pathnames rfile base-dir)
                                                    (qt3-attr r "media-type")
                                                    (qt3-attr r "encoding"))))))
    ;; <context-item select="…"/> — the environment's context item as an
    ;; expression rather than a source document. Never read until
    ;; 2026-10-02: QT3 ContextItemDecl's `external' cases ran with no
    ;; context item. A role="." source, when present, still wins.
    (unless dom
      (let* ((ci (qt3-child env-elem "context-item"))
             (select (and ci (qt3-attr ci "select"))))
        (when select
          (setf dom (handler-case
                        (let ((v (xeval:evaluate-xpath select)))
                          (if (and (consp v) (null (cdr v))) (car v) v))
                      (error () nil))))))
    (list :context dom :params params :uri-map uri-map
          :namespaces namespaces
          ;; <collection uri="…"> — the environment's available
          ;; collections, uri="" the DEFAULT; each member a source file,
          ;; as a file: URI. Never read until 2026-09-28 (fn:collection#0
          ;; in function-literal-370/372 answered nothing). A <query>
          ;; member makes it a collection of items (QT3-COLLECTION-ENTRY).
          :collections (loop for c in (qt3-children env-elem "collection")
                             collect (qt3-collection-entry c base-dir uri-map))
          :decimal-formats decimal-formats
          :schemas (cond (refusals (make-qt3-environment-refusal (car (last refusals))))
                         ;; a source that failed strict validation: each
                         ;; case's recorded FAIL (QT3-ENVIRONMENT-INVALID-SOURCE)
                         (invalid-sources
                          (make-qt3-environment-invalid-source (reverse invalid-sources)))
                         (schemas (make-qt3-environment-schemas schemas scope)))
          ;; <static-base-uri uri="…"/> — the environment's STATIC BASE
          ;; URI, which until 2026-09-02 the driver never read: every
          ;; case's base was the test-set file's directory. The two
          ;; cases that declare one (fn-substring-before-23 / -after-23,
          ;; "Use relative collation URI") resolve `collation/codepoint'
          ;; against it (F&O 3.1 §5.3.5 arm 3) — and passed before only
          ;; because the recogniser matched `codepoint' by substring.
          :static-base-uri (let ((sb (qt3-child env-elem "static-base-uri")))
                             (and sb (qt3-attr sb "uri")))
          ;; <sandpit path="…"/> — a directory the case may modify: the
          ;; driver copies it fresh for each case (QT3-CASE-SANDPIT; QT4
          ;; file/file.xml, intel-ex E3 2026-10-23)
          :sandpit (let ((s (qt3-child env-elem "sandpit")))
                     (and s (uiop:merge-pathnames* (uiop:ensure-directory-pathname (qt3-attr s "path"))
                                                   (uiop:ensure-directory-pathname base-dir)))))))

(defun collect-environments-from-element (root base-dir)
  "Collect environment definitions from an XML element.
   Returns an alist of (name . environment-spec)."
  (let ((envs nil))
    (dolist (env-elem (qt3-children root "environment"))
      (let ((env-name (qt3-attr env-elem "name")))
        (when env-name
          (let ((spec (qt3-environment-spec env-elem base-dir)))
            ;; Keep the environment when it declares ANYTHING.
            ;;
            ;; This used to enumerate context / params / uri-map —
            ;; the three kinds that existed when it was written — so
            ;; an environment carrying only <namespace> declarations
            ;; was silently discarded, and every test referencing it
            ;; ran with no static context at all. Enumerating what
            ;; exists today would repeat the bug the next time the
            ;; spec grows a kind, so ask whether the spec is empty
            ;; instead of listing what makes it non-empty.
            (when (loop for (nil value) on spec by #'cddr thereis value)
              (push (cons env-name spec) envs))))))
    (nreverse envs)))

(defvar *catalog-environments* nil
  "Cached catalog-level environments loaded from catalog.xml.")

(defun ensure-catalog-environments ()
  "Load catalog-level environments on first use."
  (unless *catalog-environments*
    (handler-case
        (let* ((doc (parse-qt3-file "catalog.xml"))
               (root (nav:document-element doc))
               (base-dir (namestring *qt3-base-path*)))
          (setf *catalog-environments*
                (collect-environments-from-element root base-dir)))
      (error () (setf *catalog-environments* (list nil)))))
  *catalog-environments*)

(defun collect-qt3-environments (root file-path)
  "Collect environment definitions from a QT3 test-set root element.
   Merges with catalog-level environments as fallback."
  (let* ((base-dir (directory-namestring (qt3-path file-path)))
         (local-envs (collect-environments-from-element root base-dir))
         (catalog-envs (ensure-catalog-environments)))
    ;; Local envs take precedence, catalog as fallback
    (append local-envs catalog-envs)))

(defun resolve-qt3-environment (tc environments &optional base-dir)
  "Environment spec (:context dom :params alist) for a test case —
   named reference or inline definition. NIL when the test declares
   no environment."
  (let ((env-elem (qt3-child tc "environment")))
    (when env-elem
      (let ((ref (qt3-attr env-elem "ref")))
        (if ref
            (cdr (assoc ref environments :test #'string=))
            (when base-dir
              (qt3-environment-spec env-elem base-dir)))))))

(defparameter *qt3-unsupported-features*
  '(;; "advanced-uca-fallback" REMOVED 2026-09-02 (collation census, Arc
    ;; 4): the comparator applies every F&O §5.3.3 parameter over CLDR
    ;; root tables, so these cases are measured, not declared away.
    ;; "non_unicode_codepoint_collation" likewise — the test-suite
    ;; case-blind collation is provided.
    ;; schemaValidation / schemaImport REMOVED 2026-08-21 (schema-aware
    ;; arc 5). They gated 486 dependency declarations (~839 cases)
    ;; behind "this engine is not schema-aware", which stopped being
    ;; true across arcs 1-4: imported schema types reach the XPath
    ;; static context, the validator is real, typed kind tests check
    ;; their type argument. The harness half landed with the same
    ;; commit — QT3EnvironmentSpec now reads `<schema>` and binds it as
    ;; *IN-SCOPE-SCHEMA-VOCABULARIES* — because lifting the gate
    ;; without a schema reader would have converted skips into noise
    ;; rather than into a measurement.
    ;;
    ;; The exposed cases are NOT all passing, and that is the intended
    ;; state: the gate now reports the real residue (XQuery
    ;; `import schema` / `validate{}` syntax, atomic user-type identity
    ;; pending the type-unification design, xs:keyref, xs:redefine)
    ;; instead of hiding it behind a skip. Do not re-add these to make
    ;; the gate green — the number is the point.
    ;; "non_unicode_codepoint_collation" — provided since Arc 4 (see above).
    ;; "namespace-axis" REMOVED 2026-10-15 (DQ2, David's D8): the engine
    ;; declares the axis supported — the implementation-defined rule
    ;; :XPATH31-NAMESPACE-AXIS (:ours :supported) and the system property
    ;; supports-namespace-axis = "yes" — and XPath 3.1 §3.3.2.1 Axes makes
    ;; that the implementation's choice: `If XPath 1.0 compatibility mode
    ;; is false, then support for the namespace axis is
    ;; implementation-defined.' Declined here, the 36 QT3 cases that
    ;; depend on it measured nothing; run, all 36 pass. The comment this
    ;; replaces (`nav:axis-namespace is a stub returning NIL') was stale.
    ;; docs/backlog/namespace-axis-declarations.xhtml.
    ;; RETIRED FROM *QT3-KNOWN-EXPECTED-ERROR-SKIPS* 2026-08-31 (see
    ;; docs/static-typing-scope.md, option A). staticTyping is an
    ;; OPTIONAL XPath 3.1 feature (§4.1) this engine does not claim —
    ;; no static type inference over branch expressions. The nine
    ;; cases that declared it (fn-filter-{007,016,019,022},
    ;; fn-for-each-pair-032, fn-function-arity-{010,012},
    ;; fn-has-children-{012,013}) all have CORRECT dynamic answers:
    ;; the branch a static analysis would reject on its type is never
    ;; the one actually taken. They are not missing refusals; retire
    ;; this entry — and re-derive whether they then need to move back
    ;; — only if static typing is ever implemented. Case-level only:
    ;; `qt3-case-applicability` reads TEST-CASE dependencies, so a
    ;; SET-level `staticTyping` declaration (prod/AxisStep.static-
    ;; typing.xml, prod/FLWORExpr.static-typing.xml) is caught since
    ;; 2026-10-07, when QT3-CASE-APPLICABILITY began reading the set's
    ;; feature dependencies; both sets are now gated, FLWORExpr's (2026-10-10)
    ;; with all 28 cases skipped here.
    "staticTyping"
    ;; XQuery and XPath Full Text (internal record of 2026-11-15 D2, David's decision of 2026-11-09):
    ;; qt4tests 69636709 ships 84 ft/ sets (685 cases), each declaring
    ;; `feature fullText' at set level; QT3 shipped none. The engine
    ;; claims no Full Text — the reader has no FTContainsExpr, so all but
    ;; 23 refuse on syntax (XPST0003, internal record of 2026-11-14 S1) — and a failure booked
    ;; for each would measure an unclaimed specification, not a gap in a
    ;; claimed one. Retire it only with a Full Text implementation.
    "fullText")
  "Features this engine does not implement. A case depending on one
   is not applicable — never a failure.")

(defvar *qt3-set-spec-dependencies* nil
  "Whether a test set's own SPEC <dependency> applies to its cases, as a
   case's own does (QT3-SET-FEATURE-DEPENDENCIES, read by
   QT3-CASE-APPLICABILITY). The catalogue schema: `A dependency at the level
   of a test-set applies to all test cases in that test-set.'

   NIL, the default, is QT3's convention since 2026-10-07: 152 QT3 sets
   declare a set-level spec, and reading it moves XPath-compatible cases
   this driver runs and passes through the XPath route onto the XQuery
   route (the note in QT3-CASE-APPLICABILITY). Measured 2026-10-10 (K7) on
   the gate's main pass: 1,738 cases become XQuery-only, the run falls from
   24,067 to 23,823, 27 skip ceilings and 9 consing ceilings go red, and
   the booked band gains 2 failures.

   T is for a catalogue whose XQuery-only sets state their spec ONLY at set
   level and ship no XQueryX — QT4 (the gap report's lead L13 and its D15).
   A case's own spec then REPLACES its set's (QT3-CASE-APPLICABILITY). Added
   2026-10-10 (K7); no gate binds it.

   What it buys, measured 2026-10-10 over all 645 QT4 sets (band on, the
   reader for every XQuery case, :4.0): NOTHING on this base. NIL 31,982
   pass / 11,486 fail / 1,291 skip; T 31,980 / 11,488 / 1,291. The report's
   2,160 (on 1314c0b7) were cases the XPath parser refused, and since H3 the
   driver hands a refused case to the reader in a band-on set either way.
   The two it costs are reader defects it exposes:
   K2-ExtensionExpression-9 and -10 (`(# (:comment:)ex:… #)') raise
   XPST0081 on the reader where XPST0003 is due; with NIL the parser's
   XPST0003 answers them.")

(defvar *qt3-set-feature-dependencies-memo* (cons nil nil)
  "(set-element spec-p . its <dependency> elements), the last set asked
   about and whether *QT3-SET-SPEC-DEPENDENCIES* was on — see
   QT3-SET-FEATURE-DEPENDENCIES.")

(defun qt3-set-feature-dependencies (set)
  "SET's own feature <dependency> children, and its spec ones too when
   *QT3-SET-SPEC-DEPENDENCIES* is true (K7, 2026-10-10). Computed once per
   set rather than once per case: walking and filtering them for every case
   of a set ran inside each set's consing measurement and put thirteen QT3
   sets over their ceilings, 5-15%, in gate x30-axfcb (2026-10-07). The memo
   is keyed on the switch as well, so binding it never reads a stale list."
  (when set
    (let ((memo *qt3-set-feature-dependencies-memo*)
          (spec-p (and *qt3-set-spec-dependencies* t)))
      (if (and (eq (car memo) set) (eq (cadr memo) spec-p))
          (cddr memo)
          (let ((deps (remove-if-not (lambda (d)
                                       (let ((type (qt3-attr d "type")))
                                         ;; …and the Update Facility's two, which
                                         ;; QT4's upd/ sets declare per set
                                         ;; (RevalidationDeclaration*Unsupported)
                                         (or (member type '("feature" "revalidation" "put")
                                                     :test #'equal)
                                             (and spec-p (equal type "spec")))))
                                     (qt3-children set "dependency"))))
            (setf *qt3-set-feature-dependencies-memo* (list* set spec-p deps))
            deps)))))

(defparameter +qt3-modeled-dependency-types+
  ;; xml-version left 2026-10-15 (X11): it chooses a version rather than
  ;; gating one (QT3-CASE-XML-VERSION), satisfied="false" included
  '("feature" "xsd-version" "unicode-version" "unicode-normalization-form"
    "default-language"
    ;; the XQuery Update Facility's (QT4 upd/, 2026-10-23)
    "put" "revalidation")
  "The QT3 dependency types whose state this harness KNOWS
   (QT3-UNMET-DEPENDENCY). A case is skipped only on a known state.
   default-language joined 2026-10-10 (G2): the engine's is a fixed
   constant (QT3-ENGINE-DEFAULT-LANGUAGE), so its state is known. Every
   other type — calendar, language, format-integer-sequence, limits … —
   the harness does not model: a
   satisfied=\"true\" one counts as met, as it always has, and a
   satisfied=\"false\" one does not skip, since nothing here knows the
   engine lacks it. For the five satisfied=\"false\" cases of those types
   that is also the engine's own answer (2026-10-08): calendar CB is
   :FALLBACK in fn:format-date (only AD, ISO and CE are supported),
   language xib falls back to en, and the sequence U+FBF4 to decimal
   digits.")

(defun qt3-engine-default-language ()
  "The engine's default language as a string — what fn:default-language()
   answers when no host has set another, asked of the function itself so the
   harness and the engine cannot disagree. A case naming another is not
   declined: the harness binds it (QT3-CASE-DEFAULT-LANGUAGE, internal record of 2026-11-09 S2)."
  (xt:unwrap (fn:|default-language|)))

(defun qt3-default-language-dependency (elem)
  "The value of ELEM's own <dependency type=\"default-language\">, or NIL.
   ELEM is a test-case, or a test-set read ONCE per set: asking a set's
   children per case walks the whole set for every case, which put twelve
   QT3 sets over their consing ceilings when first written so (internal record of 2026-11-09 S3,
   prod/CastableExpr.xml 26 -> 46 MB). The children are scanned in place —
   FIND-IF, not QT3-CHILDREN's filtered copy — so the per-case read conses
   nothing (fn/filter.xml was 3.1 MB against a 3.0 ceiling with the copy)."
  (let ((d (find-if (lambda (c)
                      (and (elt-p c)
                           (string= (nav:local-name c) "dependency")
                           (string= (nav:namespace-uri c) *qt3-namespace*)
                           (equal (qt3-attr c "type") "default-language")))
                    (nav:child-nodes elem))))
    (and d (qt3-attr d "value"))))

(defun qt3-case-default-language (tc set-language)
  "The default language TC's <dependency type=\"default-language\"> names —
   the case's own, else SET-LANGUAGE, its test set's
   (QT3-DEFAULT-LANGUAGE-DEPENDENCY, read once per set) — or NIL. The harness
   binds the dynamic context's component to it for the case
   (FN::*DEFAULT-LANGUAGE*): `the natural language used when creating
   human-readable output', spec:xpath-31#dt-default-language “Default
   language”, is the host's to supply (internal record of 2026-11-09 S2)."
  (or (qt3-default-language-dependency tc) set-language))

(defparameter +qt3-optional-extension-features+
  '(("binary" . "http://expath.org/ns/binary")
    ("expath-file" . "http://expath.org/ns/file"))
  "The catalogue's features an OPTIONAL extension system provides, each
   with the namespace whose registered library (EVAL:FUNCTION-LIBRARY)
   satisfies it: EXPath Binary and EXPath File (intel-ex E4, 2026-10-23).
   Loaded, the cases run; not loaded, QT3-UNMET-DEPENDENCY answers
   :OPTIONAL-EXTENSION-NOT-LOADED — out of scope by David's decision that
   these are optional systems, so a gap figure taken without them does not
   count them.")

(defparameter +qt3-function-features+
  '(("fn-invisible-xml" . "invisible-xml")
    ("fn-load-xquery-module" . "load-xquery-module")
    ("fn-transform-XSLT" . "transform"))
  "The catalogue's features that are one fn: function's support, each with the
   function's name (qt4tests' dependency_meanings.xml).")

(defun qt3-function-feature-lacking-p (type value)
  "Is the dependency TYPE / VALUE a feature that is one function's support
   (+QT3-FUNCTION-FEATURES+) which this image does not define? Asked of a
   satisfied=\"false\" dependency alone (QT3-CASE-APPLICABILITY): the case for a
   processor without the function is this one's, and runs. The satisfied ones
   run too and fail as the booked gap they are, where declining the feature
   would skip them. Until internal record of 2026-12-04 the image's having the function was taken
   for granted, and QT4's fn-system-properties-supports-invisible-xml-false was
   skipped as another processor's."
  (let ((name (and (equal type "feature")
                   (cdr (assoc value +qt3-function-features+ :test #'equal)))))
    (and name
         (let ((symbol (find-symbol name "com.afluentlife.fn")))
           (not (and symbol (fboundp symbol)))))))

(defun qt3-unmet-dependency (type value)
  "A keyword saying why this engine does NOT satisfy the QT3 <dependency>
   TYPE / VALUE, or NIL when it does — or when TYPE is one the harness does
   not model (+QT3-MODELED-DEPENDENCY-TYPES+). The ONE judgment both
   readings of a dependency ask (QT3-CASE-APPLICABILITY): a case runs when
   its satisfied=\"true\" dependencies are met and its satisfied=\"false\"
   ones are not. Spec dependencies are not here: they choose a route as
   well as gate one, and stay in QT3-CASE-APPLICABILITY."
  (cond
    ;; Features we do not implement.
    ((and (equal type "feature") value
          (member value *qt3-unsupported-features* :test #'string=))
     :unsupported-feature)
    ;; The XQuery Update Facility, an OPTIONAL extension
    ;; (cl-xml-vocabularies/xquery-update, docs/backlog/xquery-update.xhtml):
    ;; met when its system is loaded and on, else its own keyword, so a skip
    ;; census reads the case as needing an extension this image lacks
    ((and (equal type "feature") (equal value "XQUpdate"))
     (unless (member :xquery-update cl-xml-vocabularies/eval::*loaded-extensions*)
       :optional-extension-not-loaded))
    ;; …and two of its implementation choices the catalogue gates on: the
    ;; node kinds fn:put stores (XQUF 3.0 §6.1, `the implementation does
    ;; not support fn:put on the given node kind' is FOUP0001), documents
    ;; and elements here; and the revalidation modes (XQUF 3.0 §3.1, §4.1
    ;; XUST0026), all three since internal record of 2026-11-23 (strict and lax through
    ;; upd:revalidate), so every revalidation dependency is met and a
    ;; satisfied="false" one is another processor's case
    ;; (:dependency-satisfied); until then skip only, the others
    ;; :revalidation-mode-not-supported
    ((equal type "put")
     (unless (member value '("document" "element") :test #'equal)
       :put-node-kind-not-supported))
    ((equal type "revalidation") nil)
    ;; A feature an OPTIONAL extension provides, while its system is not
    ;; loaded (+QT3-OPTIONAL-EXTENSION-FEATURES+, intel-ex E4)
    ((and (equal type "feature") value
          (let ((uri (cdr (assoc value +qt3-optional-extension-features+ :test #'string=))))
            (and uri (not (cl-xml-vocabularies/eval:function-library uri)))))
     :optional-extension-not-loaded)
    ;; The network is MET: the harness's transport is the network mock
    ;; (test/network-mock.lisp; internal record of 2026-11-27, decision of 2026-11-27), deterministic —
    ;; a per-case table and a refusal by name, nothing fetched. Declined
    ;; here from G2 (2026-10-10) until then, :REMOTE-HTTP-DECLINED: a
    ;; third-party host's availability is not the engine's. A case whose
    ;; body no suite ships is QT3-CASE-APPLICABILITY's to skip, by name
    ;; (NETWORK-MOCK-UNSHIPPED), not this judgment's, which has no case.
    ((and (equal type "feature") (equal value "remote_http"))
     nil)
    ;; A default language is never unmet: it is the dynamic context's
    ;; component, which the harness SETS for the case (QT3-CASE-DEFAULT-
    ;; LANGUAGE, bound in %RUN-QT3-TEST-SET). Until internal record of 2026-11-09 S2
    ;; (2026-11-09) the engine's was a constant, and default-language-006
    ;; (fr-CA) was declined here as :DEFAULT-LANGUAGE.
    ;; xml-version is not judged here, one dependency at a time: the
    ;; engine supports 1.0 and 1.1, so the case's xml-version
    ;; dependencies together CHOOSE the version it runs under
    ;; (QT3-CASE-XML-VERSION, read by QT3-CASE-APPLICABILITY), X11 2026-10-15.
    ;; XSD 1.1 relaxed character-class rules that 1.0 forbids —
    ;; `[0-9-.]` is legal there and FORX0002 here — and
    ;; F&O 3.1 §5.6.1 takes its regex syntax from XML Schema 1.1,
    ;; so that is the grammar this engine implements. A case
    ;; pinned to 1.0 asserts the other answer and is not ours to
    ;; pass. (Reflowed 2026-08-30, whitespace only: the document
    ;; name was on the previous LINE, and `declared-spec-in-line`
    ;; scans backwards within one line, so the declaration this
    ;; citation already made was invisible to the extractor.)
    ((and (equal type "xsd-version") value
          (not (string= value "1.1")))
     :xsd-version)
    ;; Pinned to a Unicode version the engine does not ship. The catalog
    ;; added these deps (bugs #29444, #29630) because case and
    ;; normalization tables move between Unicode versions. Since U2
    ;; (2026-10-22) a SHIPPED version is satisfied, and the case runs at
    ;; it (QT3-CASE-UNICODE-VERSION); only another is not applicable.
    ;; Since internal record of 2026-12-08 slice 3 an older version is a pack: where it is not
    ;; installed the case is not applicable for THAT reason
    ;; (:UNICODE-PACK-ABSENT), apart from a version not installable at all.
    ((and (equal type "unicode-version") value)
     (nth-value 1 (shipped-unicode-version value)))
    ;; A normalization form this engine does not implement.
    ;; F&O §5.4.6 (fn:normalize-unicode) requires NFC and makes
    ;; the rest optional
    ;; (appendix D entries 25/52, declared in
    ;; :FO30-D-NORMALIZATION-FORMS as :nfc-plus-others); we
    ;; support NFC/NFD/NFKC/NFKD and, since 2026-10-29 (internal record of 2026-10-29
    ;; S5, the definition F&O 3.1 §5.4.6 and spec:fn-40#func-normalize-unicode “fn:normalize-unicode”
    ;; (func-normalize-unicode) state identically, an optional form in
    ;; both), FULLY-NORMALIZED,
    ;; and REFUSE anything else with err:FOCH0003. The corpus declares which form a case needs
    ;; precisely so a processor lacking it can stand down.
    ;;
    ;; Found 2026-08-28 by the survey: `cbcl-fn-normalize-
    ;; unicode-001` and `-006` require FULLY-NORMALIZED and were
    ;; being RUN, so our correct refusal counted as a failure of
    ;; an engine the case does not apply to — the exact
    ;; miscount this function's own docstring was written about.
    ;; Four cases name FULLY-NORMALIZED: -001 and -006 require it,
    ;; and RUN since 2026-10-29; -001a and -006a are their
    ;; satisfied="false" twins, which ran from 2026-10-08 and are
    ;; now :DEPENDENCY-SATISFIED. Three require NFD/NFKC/NFKD
    ;; and must still RUN, which is why this tests membership rather
    ;; than skipping the dependency wholesale.
    ((and (equal type "unicode-normalization-form") value
          (not (member value '("NFC" "NFD" "NFKC" "NFKD" "FULLY-NORMALIZED")
                       :test #'string-equal)))
     :unsupported-normalization-form)))

(defparameter +qt3-cases-kept-out+
  '(("app-Demos" "itunes"
     "allocates ~105 GB in 90 s of 120 s (engine gap report 2026-10-15, section 1.5); kept out by David, 2026-10-15"))
  ;; QT4 duplicate-values-509 was kept out here (DQ6, 2026-10-15) because
  ;; fn:duplicate-values over 50,000 values was quadratic; it runs and is
  ;; judged in qt4-gate since the keyed walk (afl-el EL1, 2026-10-16).
  "Cases the gate never runs although the engine runs them — by a decision,
   or because the case does not finish (a defect booked, not hidden) — each
   with its reason: (SET-NAME CASE-NAME REASON), SET-NAME the
   catalogue's own (the test-set's `name', `app-Demos'). Read only by
   QT3-CASE-KEPT-OUT, which QT3-CASE-APPLICABILITY asks first, so every
   reader of the corpus skips the same cases. Added 2026-10-15 (DQ4, David's
   D14): app/Demos and app/CatalogCheck are gated except Demos' itunes,
   which passes but allocates as much as the rest of the QT3 gate together.
   A cost decision, not a defect: the case is not booked as failing, and a
   streaming reformulation is investigated outside the gate (REPORT of DQ4).")

(defun qt3-case-kept-out (tc)
  "The reason test case TC is kept out of every run (+QT3-CASES-KEPT-OUT+),
   or NIL. Keyed by the catalogue's set name and the case's name."
  (let ((set-name (qt3-attr (nav:parent-node tc) "name"))
        (name (qt3-attr tc "name")))
    (third (find-if (lambda (row)
                      (and (equal (first row) set-name) (equal (second row) name)))
                    +qt3-cases-kept-out+))))

(defparameter +qt3-unicode-version-contradicted+
  '(("qt3" "fn-lower-case" "fn-lower-case-19"
     "the case names Unicode 7.0 and its expected codepoints leave U+037F unmapped — Unicode 6's answer — where UnicodeData-7.0.0.txt maps U+037F to U+03F3")
    ("qt3" "fn-upper-case" "fn-upper-case-19"
     "the case names Unicode 7.0 and its expected codepoints leave U+03F3 unmapped — Unicode 6's answer — where UnicodeData-7.0.0.txt maps U+03F3 to U+037F"))
  "Cases that expect another answer than the Unicode version they name gives,
   so that no processor passes them at it: (CORPUS SET-NAME CASE-NAME REASON),
   CORPUS the records' (*CASE-CORPUS*, qt3 when it is NIL). Skipped as
   :UNICODE-VERSION-CONTRADICTED (QT3-CASE-APPLICABILITY), a defect of the
   suite in test/cause-classes.lisp. QT4 corrected its copies in February 2024
   (Set upper-case mapping of 1011 to 895, and the reverse), and they run and
   pass there. Until internal record of 2026-12-04 the table had no CORPUS, skipped QT4's as well,
   and gave as the reason an engine gap, that case mapping is not versioned
   (sb-unicode, src/text/case-mapping.lisp): true, and not why any case here
   fails.")

(defparameter +qt3-xsd-10-undeclared+
  '(("qt3" "prod-CastableExpr" "CastableAs653"
     "expects XML Schema 1.0's canonical decimal form, `12.0', and declares no xsd-version: QT4 declares its copy xsd-version 1.0 and adds CastableAs653a for 1.1, `the canonical decimal representation of 12 has no decimal point'")
    ("qt3" "prod-CastableExpr" "CastableAs654"
     "the same of -12: QT4's copy is xsd-version 1.0, and CastableAs654a the 1.1 case"))
  "Cases that expect XML Schema 1.0's answer without declaring the xsd-version
   that would skip them in an engine that has 1.1 alone (decision of 2026-11-23):
   (CORPUS SET-NAME CASE-NAME REASON), read as +QT3-UNICODE-VERSION-
   CONTRADICTED+ is. Skipped as :XSD-VERSION (QT3-CASE-APPLICABILITY),
   another processor's case. They passed until internal record of 2026-12-04 only because a cast
   asked no pattern of a number: spec:fn-40#casting-within-branch “Casting
   within a branch of the type hierarchy” tests it against the canonical
   representation, XSD 1.1's.")

(defparameter +qt3-sub-tests-dropped+
  '(("fn-matches" "fn-matches-50" "xsd-version" "1.0" ("p888" "p889" "p890" "p891")
     "four perl-tests sub-tests assume XML Schema 1.0's hyphen rule (the case's comment: `See bug 30029 - four of the subtests assume XSD 1.0 rules on hyphens'): `([\\d-z]+)' and `([\\d-\\s]+)' expect an error, which XML Schema 1.0 Part 2's regex grammar gives and XML Schema 1.1 Part 2's — F&O 3.1 §5.6.1's, the one this engine implements — does not, reading the hyphen as a literal; measured internal record of 2026-11-22 S1 (decision of 2026-11-15)")
    ("fn-matches" "fn-matches-50a" "xsd-version" "1.0" ("p888" "p889" "p890" "p891")
     "QT4's fn-matches-50 for 4.0: the same four sub-tests, the same rule; measured internal record of 2026-11-22 S1 (decision of 2026-11-15)"))
  "Composite cases run WITHOUT the sub-tests that carry a dependency this
   engine does not meet (decision of 2026-11-15, internal record of 2026-11-22; internal record of 2026-11-20 R2):
   (SET-NAME CASE-NAME TYPE VALUE IDS REASON). The case's dependency TYPE /
   VALUE is answered by the rule rather than skipping the whole case
   (QT3-DEPENDENCIES-NOT-ANSWERED, read by QT3-CASE-APPLICABILITY), and the
   case runs over its `.' source without the children of its document
   element whose `id' is among IDS (QT3-CASE-CONTEXT-ITEM, bound by
   %RUN-QT3-TEST-SET) — the one way the catalogue's composite case, a query
   over a file of sub-tests, can be asked of the others. SET-NAME is the
   catalogue's own (`fn-matches' in QT3 and QT4 alike). Until 2026-11-22
   QT3 fn-matches-50 and QT4 fn-matches-50a were skipped whole on
   xsd-version 1.0, and no gate run asked their other 1,637 sub-tests —
   among them QT3 perl-tests p294, p295 and p303, a back-reference to a
   group that captured nothing (internal record of 2026-11-20's first finding). QT4
   fn-matches-50 (spec `XQ30 XQ31') is not here: under qt4-gate's 4.0 it
   is :OTHER-XQUERY-VERSION before its xsd-version dependency is read.")

(defun qt3-case-sub-tests-dropped (tc)
  "The +QT3-SUB-TESTS-DROPPED+ row for test case TC, or NIL. Keyed by the
   catalogue's set name and the case's name."
  (let ((set-name (qt3-attr (nav:parent-node tc) "name"))
        (name (qt3-attr tc "name")))
    (find-if (lambda (row)
               (and (equal (first row) set-name) (equal (second row) name)))
             +qt3-sub-tests-dropped+)))

(defun qt3-dependencies-not-answered (tc deps)
  "DEPS, TC's dependency elements, without the one its
   +QT3-SUB-TESTS-DROPPED+ row answers (that row's TYPE and VALUE)."
  (let ((row (qt3-case-sub-tests-dropped tc)))
    (if row
        (remove-if (lambda (dep)
                     (and (equal (qt3-attr dep "type") (third row))
                          (equal (qt3-attr dep "value") (fourth row))))
                   deps)
        deps)))

(defun qt3-case-context-item (tc context-item)
  "CONTEXT-ITEM, the context item TC's environment gives — or, when a
   +QT3-SUB-TESTS-DROPPED+ row names TC and it is a document, a new document
   without the children of its document element whose `id' the row drops.
   The kept children are serialized by the engine's serializer
   (XQ:SERIALIZE-QUERY-RESULT, omit-xml-declaration yes: its default for a
   query is `no', XQuery 3.1 §C.1) inside an element of the
   document element's name and read back by the scaffold reader
   (NAV:PARSE-XML): the regex code the case asks is not used to build its
   input. The new document takes the source's base URI; the document
   element's attributes are not carried (perl-tests.xml's `tests' has none)."
  (let ((row (qt3-case-sub-tests-dropped tc)))
    (if (and row (nav:node-p context-item) (eq :document (nav:node-type context-item)))
        (let* ((root (nav:document-element context-item))
               (kept (remove-if (lambda (child)
                                  (and (elt-p child)
                                       (member (attribute-value child "id") (fifth row)
                                               :test #'equal)))
                                (nav:child-nodes root)))
               (doc (nav:parse-xml (format nil "<~a>~a</~a>"
                                           (nav:local-name root)
                                           (xq:serialize-query-result
                                            kept '(("omit-xml-declaration" . "yes")))
                                           (nav:local-name root)))))
          (setf (nav:base-uri doc) (nav:base-uri context-item))
          doc)
        context-item)))

(defun qt3-case-applicability (tc)
  "NIL when TC applies to this engine, else a keyword saying why not.

   Single-sourced deliberately. These gates used to live inline in
   RUN-QT3-TEST-SET, so the Swift exporter — which reads the same
   corpus through a different path — had no gates at all and counted
   21 advanced-uca-fallback cases, 2 XQuery-only cases and 1
   XPath-2.0-only case as FAILURES of an engine they do not apply to.
   Two readers of one corpus must not disagree about what is in
   scope.

   A dependency's `satisfied' attribute is read (2026-10-08). The QT3
   catalogue schema: `The default value \"true\" indicates that the
   dependency must be satisified for the test to run' and `The setting
   \"false\" indicates that the test should only be run if the dependency
   is NOT satisfied'. So one judgment, QT3-UNMET-DEPENDENCY, is read both
   ways: a satisfied=\"true\" dependency the engine lacks skips with its
   reason; a satisfied=\"false\" one the engine HAS skips as
   :DEPENDENCY-SATISFIED — only for a type the harness models
   (+QT3-MODELED-DEPENDENCY-TYPES+). Until then the attribute was
   ignored: fn-load-xquery-module-903..914, cases for a processor without
   that function, ran here and failed, and the FULLY-NORMALIZED twins
   -001a/-006a, for a processor without that form, were skipped."
  ;; The case's dependencies AND its test set's FEATURE dependencies: a
  ;; set-level feature applies to every case in the set. Read at case level
  ;; only until 2026-10-07, so prod/AxisStep.static-typing.xml's set-level
  ;; staticTyping ran fifteen cases this engine does not claim (the comment
  ;; at *QT3-UNSUPPORTED-FEATURES* foresaw exactly this).
  ;;
  ;; NOT the set-level SPEC dependency. Reading it too was measured the
  ;; same day: seventeen gated sets declare spec="XQ10+" at set level
  ;; (CombinedErrorCodes, BaseURIDecl, FunctionDecl, ...), and 289 of their
  ;; cases — XPath-compatible expressions this driver has always run, and
  ;; passed, through the XPath route — became XQueryX-or-skip. The spec
  ;; gate stays per case, where it decides that route — unless
  ;; *QT3-SET-SPEC-DEPENDENCIES* is bound true (K7, 2026-10-10: for QT4,
  ;; whose XQuery-only sets state their spec at set level alone), when the
  ;; set's spec dependency arrives here with its features and is read
  ;; exactly as a case's own.
  ;;
  ;; XQUERY-ONLY IS DECIDED LAST (2026-10-08): it names a ROUTE, not a
  ;; reason to skip, so it must not end the scan. Returned at the first
  ;; spec dependency, it hid every dependency after it — an XQuery-only
  ;; case with an unsupported feature, or with a satisfied="false" one this
  ;; engine has, ran through the XQueryX route regardless.
  ;;
  ;; A CASE'S OWN SPEC REPLACES ITS SET'S (K7, 2026-10-10), when the set's is
  ;; read at all: QT4 typeswitch-in-xpath declares spec XP40+ in a set
  ;; declaring XQ40+, and asks for the XPath parser's XPST0003. Read as a
  ;; conjunction it became XQuery-only and the reader accepted it.
  ;;
  ;; A CASE KEPT OUT BY DECISION is asked first (QT3-CASE-KEPT-OUT, DQ4,
  ;; 2026-10-15): it is not run whatever its dependencies say.
  (when (qt3-case-kept-out tc)
    (return-from qt3-case-applicability :kept-out))
  ;; …and a case whose expectation is not the Unicode version's it names
  ;; (+QT3-UNICODE-VERSION-CONTRADICTED+): the suite's defect, by corpus,
  ;; since QT4 corrected its copies (internal record of 2026-12-04)
  (when (find-if (lambda (row) (and (equal (first row) (or *case-corpus* "qt3"))
                                    (equal (second row) (qt3-attr (nav:parent-node tc) "name"))
                                    (equal (third row) (qt3-attr tc "name"))))
                 +qt3-unicode-version-contradicted+)
    (return-from qt3-case-applicability :unicode-version-contradicted))
  ;; …and one that expects XML Schema 1.0's answer and does not say so
  ;; (+QT3-XSD-10-UNDECLARED+, internal record of 2026-12-04): another processor's
  (when (find-if (lambda (row) (and (equal (first row) (or *case-corpus* "qt3"))
                                    (equal (second row) (qt3-attr (nav:parent-node tc) "name"))
                                    (equal (third row) (qt3-attr tc "name"))))
                 +qt3-xsd-10-undeclared+)
    (return-from qt3-case-applicability :xsd-version))
  ;;
  ;; A DEPENDENCY A DROP RULE ANSWERS is not read (+QT3-SUB-TESTS-DROPPED+,
  ;; decision of 2026-11-15): the case runs without the sub-tests that carry it.
  (let ((deps (qt3-dependencies-not-answered
               tc
               (let ((own (qt3-children tc "dependency"))
                     (set (qt3-set-feature-dependencies (nav:parent-node tc))))
                 (append own
                         (if (and *qt3-set-spec-dependencies*
                                  (some (lambda (d) (equal (qt3-attr d "type") "spec")) own))
                             (remove-if (lambda (d) (equal (qt3-attr d "type") "spec")) set)
                             set)))))
        (xquery-only nil))
    ;; xml-version decided with the route, after every other dependency:
    ;; a case no supported version satisfies (an earlier edition's) is not
    ;; ours (QT3-CASE-XML-VERSION)
    (dolist (dep deps (cond ((null (qt3-case-xml-version tc)) :xml-version)
                            (xquery-only :xquery-only)))
      (let ((type (qt3-attr dep "type"))
            (value (qt3-attr dep "value")))
        (cond
          ;; The XQuery Update Facility's version (spec="XQUF10+",
          ;; "XQUF30+", "XQUF10"; internal record of 2026-11-15 D1), a dependency of its own in
          ;; qt4tests: read against +ENGINE-UPDATE-FACILITY-VERSION+, and an
          ;; update case is an XQuery case. Before this arm such a value
          ;; fell to the XQ arm below (it holds `XQ' and no `XP'), no token
          ;; of it read as XQ, and 711 upd/ cases skipped as another XQuery
          ;; version (internal record of 2026-11-14 S2).
          ((and (equal type "spec") value (search "XQUF" value))
           (if (some (lambda (token) (qt3-spec-token-applies-p token "XQUF"))
                     (uiop:split-string value :separator " "))
               (setf xquery-only t)
               (return :other-update-facility-version)))
          ;; XQuery-only (dependency spec="XQ10+" etc.) — when an XQ token
          ;; admits this engine's XQuery; a value naming only OTHER XQuery
          ;; versions (spec="XQ10", "XQ10 XQ30") is not ours, as an
          ;; XP20-only one is not (2026-10-08: it ran as an XQuery case).
          ((and (equal type "spec") value
                (search "XQ" value) (not (search "XP" value)))
           (if (some (lambda (token) (qt3-spec-token-applies-p token "XQ"))
                     (uiop:split-string value :separator " "))
               (setf xquery-only t)
               (return :other-xquery-version)))
          ;; A spec dependency that excludes our XPath version.
          ;; Without this the harness ran 2.0-ONLY cases against a 3.1
          ;; engine and counted the disagreement as a failure —
          ;; CastableAs648 (`$var castable as xs:QName`, spec="XP20
          ;; XQ10") is false in 2.0 and true in 3.0+, and CastAs673b
          ;; asserts the 3.0 answer for the same expression. Both
          ;; cannot hold; only one applies to us.
          ((and (equal type "spec") value
                (search "XP" value) (not (qt3-spec-satisfied-p value)))
           (return :other-xpath-version))
          ((equal type "spec"))
          ;; remote_http is met by the network mock (QT3-UNMET-DEPENDENCY),
          ;; except for a case retrieving a body no suite ships: skipped by
          ;; name (NETWORK-MOCK-UNSHIPPED; internal record of 2026-11-27, decision of 2026-11-27)
          ((and (equal type "feature") (equal value "remote_http")
                (not (equal (qt3-attr dep "satisfied") "false"))
                (network-mock-unshipped (qt3-attr tc "name")))
           (return :network-body-unshipped))
          (t
           (let ((unmet (qt3-unmet-dependency type value)))
             (if (equal (qt3-attr dep "satisfied") "false")
                 (when (and (null unmet)
                            (member type +qt3-modeled-dependency-types+ :test #'equal)
                            (not (qt3-function-feature-lacking-p type value)))
                   (return :dependency-satisfied))
                 (when unmet (return unmet))))))))))

(defparameter *qt3-applicability-pins*
  '(;; xml-version CHOOSES a version (X11, 2026-10-15): a 1.1 case is for
    ;; us, run as 1.1 (through the XQuery route: it is XQuery-only); one
    ;; only an earlier edition satisfies is not
    ("misc/XMLEdition.xml" "XML11-c0-001" :xquery-only)
    ("misc/XMLEdition.xml" "XML10-4ed-Excluded-char-1" :xml-version)
    ;; an expectation that is not the named Unicode version's (internal record of 2026-12-04)
    ("fn/lower-case.xml" "fn-lower-case-19" :unicode-version-contradicted)
    ;; satisfied="false", a feature this engine has: not for us
    ("fn/load-xquery-module.xml" "fn-load-xquery-module-905" :dependency-satisfied)
    ("fn/collection.xml" "collection-004" :dependency-satisfied)
    ;; satisfied="false", a form / feature this engine lacks: for us
    ("fn/parse-xml-fragment.xml" "parse-xml-fragment-022" nil)
    ;; FULLY-NORMALIZED, built 2026-10-29 (internal record of 2026-10-29 S5): the
    ;; satisfied="false" twin is now not for us, the satisfied="true" one is
    ("fn/normalize-unicode.xml" "cbcl-fn-normalize-unicode-001a" :dependency-satisfied)
    ("fn/normalize-unicode.xml" "cbcl-fn-normalize-unicode-001" nil)
    ;; satisfied="false", a type the harness does not model: runs
    ("fn/format-date.xml" "format-date-en152" nil)
    ;; XQuery-only AND a dependency after the spec one: that one decides
    ("prod/OptionDecl.serialization.xml" "Serialization-026a" :dependency-satisfied)
    ("prod/SchemaImport.xml" "substitution-001" :xsd-version)
    ;; a dependency a drop rule answers is not read (+QT3-SUB-TESTS-DROPPED+,
    ;; decision of 2026-11-15): the composite runs, XQuery-only, without its four
    ;; XSD 1.0 sub-tests; another xsd-version 1.0 case of its set still
    ;; skips (control)
    ("fn/matches.xml" "fn-matches-50" :xquery-only)
    ("fn/matches.xml" "K2-MatchesFunc-16a" :xsd-version)
    ("fn/data.xml" "ST-Data001" :unsupported-feature)
    ;; XQuery-only with nothing else against it: the route (control)
    ("prod/ModuleImport.xml" "modules-1" :xquery-only)
    ;; spec naming only XQuery versions other than ours: not for us, as an
    ;; XP20-only case is not (spec="XQ10", "XQ10 XQ30")…
    ("prod/AxisStep.xml" "Axes127" :other-xquery-version)
    ("prod/CompCommentConstructor.xml" "K2-ComputeConComment-4" :other-xquery-version)
    ;; …while an exact XQ31 is ours (control)
    ("app/fo-spec-examples.xml" "fo-test-fn-string-007" :xquery-only)
    ;; a default language other than the engine's: for us, the harness
    ;; sets it (internal record of 2026-11-09 S2; :DEFAULT-LANGUAGE until then)…
    ("fn/default-language.xml" "default-language-006" nil)
    ;; …while one naming it runs (control; 12 gated format-integer cases)
    ("fn/format-integer.xml" "format-integer-016" nil)
    ;; the network, declined by the harness (2026-10-10)
    ;; its body no suite ships (internal record of 2026-11-27, decision of 2026-11-27);
    ;; :remote-http-declined until then
    ("fn/unparsed-text.xml" "fn-unparsed-text-054a" :network-body-unshipped))
  "Named QT3 cases and the QT3-CASE-APPLICABILITY answer each must get —
   one or two per rule, with controls (2026-10-08): the dependency
   `satisfied' attribute read both ways through QT3-UNMET-DEPENDENCY, an
   unmodeled type never skipping, :XQUERY-ONLY decided after every
   other dependency, and an XQ-only spec value read against this engine's
   XQuery version (:OTHER-XQUERY-VERSION). Judged by RUN-QT3-APPLICABILITY-PINS, the gate suite
   qt3-applicability-pins.")

(defparameter *qt3-reader-route-pins*
  '(("prod/ModuleImport.xml" "modules-30" "modules-31" "modules-32"))
  "XQuery-only cases the corpus ships no XQueryX for, which must be REACHED
   through the XQuery reader (QT3-XQUERY-CASE-SOURCE) and pass: (SET-FILE
   CASE …). modules-30/31/32 — two modules of one target namespace — were
   skipped without a word until 2026-10-08 and are the cases that found the
   gap. Judged with the band on by RUN-QT3-APPLICABILITY-PINS; a case that
   is skipped or not reached is red, so the route cannot vanish unseen.")

(defparameter *qt3-test-file-pins*
  '(("prod/DirectConstructor.xml" "K2-DirectConOther-49")    ; XQuery-only → its XQueryX
    ("prod/DirAttributeList.xml" "K2-DirectConElemAttr-75")  ; text route → parse → XQueryX retry
    ("app/Demos.xml" "RexParser"))                           ; XQuery-only, no XQueryX → the reader
  "Cases whose query is a <test file=…> (QT3-TEST-QUERY), one per route the
   41 such cases take, each of which must be reached and pass: (SET-FILE
   CASE …). All 41 were skipped before any route until 2026-10-08. Judged
   with the band on by RUN-QT3-APPLICABILITY-PINS, as the reader-route
   pins are.")

(defparameter *qt3-assert-pins*
  '(("prod/DirElemContent.whitespace.xml" "Constr-ws-nobound-2") ; XQueryX; string-to-codepoints($result)
    ("prod/DirElemContent.whitespace.xml" "Constr-ws-genchref-2") ; the text route
    ("prod/Literal.xml" "K2-Literals-28")                         ; a <test file=…> case
    ("prod/ModuleImport.xml" "modules-31"))                       ; `/result/impl': the result is the context item
  "Cases whose verdict is a plain `assert' (CHECK-QT3-ASSERTION-ELEMENT), each
   of which must be reached and PASS: (SET-FILE CASE …). The 12 cases H6
   left as `assert (unsupported assertion)' skips pass since 2026-10-08;
   modules-31 holds the convention the XSLT30 driver keeps — $result is also
   the context item. Judged with the band on by RUN-QT3-APPLICABILITY-PINS.")

(defparameter *qt3-assertion-cells*
  '(("(1, 2, 3)" "<assert-count>3</assert-count>" t)
    ;; a wrong count is a failure of the assert ledger's kind
    ("(1, 2, 3)" "<assert-count>2</assert-count>" nil :assert-failure)
    ("(1, 2, 3)" "<assert-count> 3 </assert-count>" t)
    ;; ONE array of two members is one item (json-doc-013's shape)
    ("[1, 2]" "<assert-count>1</assert-count>" t)
    ("[1, 2]" "<assert-count>2</assert-count>" nil)
    ("()" "<assert-count>0</assert-count>" t)
    ("1 to 4" "<assert-count>4</assert-count>" t)
    ("(1 to 3, 7)" "<assert-count>4</assert-count>" t)
    ;; the vacuous pass X2 closed: inside all-of a wrong count must fail
    ;; the conjunction, not be read as a satisfied skip
    ("true()" "<all-of><assert-count>5</assert-count><assert-true/></all-of>" nil)
    ("true()" "<all-of><assert-count>1</assert-count><assert-true/></all-of>" t)
    ("true()" "<any-of><assert-count>5</assert-count><assert-false/></any-of>" nil)
    ;; X5 (2026-10-09): a tag the harness does not evaluate checked nothing —
    ;; a SKIP of kind :ASSERT-UNEVALUABLE, never satisfied: alone, in an
    ;; all-of whose other conjuncts hold, in an any-of with no other
    ;; disjunct holding. A sibling that holds still decides an any-of, and
    ;; one that fails still fails an all-of. (A tag no catalogue has, so
    ;; these hold whatever tags are implemented later.)
    ("true()" "<no-such-assertion/>" nil :assert-unevaluable)
    ("true()" "<all-of><no-such-assertion/><assert-true/></all-of>" nil :assert-unevaluable)
    ("true()" "<any-of><no-such-assertion/><assert-false/></any-of>" nil :assert-unevaluable)
    ("true()" "<any-of><no-such-assertion/><assert-true/></any-of>" t)
    ("true()" "<all-of><no-such-assertion/><assert-false/></all-of>" nil)
    ;; …and this function's own skips: a type it cannot parse, expected XML
    ;; it cannot read
    ("true()" "<all-of><assert-type>((</assert-type><assert-true/></all-of>" nil :assert-unevaluable)
    ("true()" "<all-of><assert-type>nosuch:widget</assert-type><assert-true/></all-of>" nil :assert-unevaluable)
    ("true()" "<all-of><assert-xml>&lt;a</assert-xml><assert-true/></all-of>" nil :assert-unevaluable)
    ;; X6 (2026-10-09): serialization-matches — the query's output
    ;; declarations applied (here html-version 5's DOCTYPE), the XPath flags
    ;; (`i'), a non-match a failure of the assert ledger's kind, a parameter
    ;; document the harness cannot read a non-satisfying skip, and a
    ;; serialization error the query's own raise
    ((:query "declare namespace output = 'http://www.w3.org/2010/xslt-xquery-serialization'; declare option output:method 'xhtml'; declare option output:html-version '5.0'; <html/>")
     "<serialization-matches>&lt;!DOCTYPE html&gt;</serialization-matches>" t)
    ((:query "declare namespace output = 'http://www.w3.org/2010/xslt-xquery-serialization'; declare option output:method 'xhtml'; declare option output:html-version '5.0'; <html/>")
     "<serialization-matches flags='i'>&lt;!doctype HTML&gt;</serialization-matches>" t)
    ((:query "<a/>") "<serialization-matches>&lt;!DOCTYPE</serialization-matches>" nil :assert-failure)
    ;; S2a: the query's result carries an XML declaration unless the query
    ;; omits it (XQuery 3.1 C.1, XQ:SERIALIZE-QUERY-RESULT)
    ((:query "<a/>") "<serialization-matches>^&lt;\\?xml[^>]*\\?&gt;&lt;a/&gt;$</serialization-matches>" t)
    ((:query "declare namespace output = 'http://www.w3.org/2010/xslt-xquery-serialization'; declare option output:omit-xml-declaration 'yes'; <a/>")
     "<serialization-matches>^&lt;a/&gt;$</serialization-matches>" t)
    ;; L2: a parameter document the engine cannot read is the query's own
    ;; XQST0119 (XQ:SERIALIZE-QUERY-RESULT) — a SKIP until 2026-10-09
    ((:query "declare namespace output = 'http://www.w3.org/2010/xslt-xquery-serialization'; declare option output:parameter-document 'no-such-parameters.xml'; <a/>")
     "<serialization-matches>a</serialization-matches>" :raises)
    ((:query "declare namespace output = 'http://www.w3.org/2010/xslt-xquery-serialization'; declare option output:method 'xml'; declare option output:standalone 'yes'; (<a/>, <b/>)")
     "<serialization-matches>a</serialization-matches>" :raises)
    ;; X7 (2026-10-09): assert-serialization-error — serialized cleanly, the
    ;; `error' arm's kind; its own code raised, satisfied; another code, the
    ;; query's raise. In an any-of a sibling that holds decides first; with
    ;; none holding, and in an all-of, the serialization error rises.
    ((:query "<a/>") "<assert-serialization-error code='SEPM0004'/>" nil (:expected-error . "SEPM0004"))
    ((:query "declare namespace output = 'http://www.w3.org/2010/xslt-xquery-serialization'; declare option output:method 'xml'; declare option output:standalone 'yes'; (<a/>, <b/>)")
     "<assert-serialization-error code='SEPM0004'/>" t)
    ((:query "declare namespace output = 'http://www.w3.org/2010/xslt-xquery-serialization'; declare option output:method 'xml'; declare option output:standalone 'yes'; (<a/>, <b/>)")
     "<assert-serialization-error code='SEPM0009'/>" :raises)
    ;; (doctype-system over two elements: SEPM0004 at serialization, S2)
    ((:query "declare namespace output = 'http://www.w3.org/2010/xslt-xquery-serialization'; declare option output:doctype-system 'x.dtd'; (<a/>, <b/>)")
     "<any-of><assert-count>2</assert-count><assert-serialization-error code='SEPM9999'/></any-of>" t)
    ((:query "declare namespace output = 'http://www.w3.org/2010/xslt-xquery-serialization'; declare option output:doctype-system 'x.dtd'; (<a/>, <b/>)")
     "<any-of><assert-count>3</assert-count><assert-serialization-error code='SEPM9999'/></any-of>" :raises)
    ((:query "declare namespace output = 'http://www.w3.org/2010/xslt-xquery-serialization'; declare option output:method 'xml'; declare option output:standalone 'yes'; (<a/>, <b/>)")
     "<all-of><serialization-matches>a</serialization-matches></all-of>" :raises)
    ((:query "declare namespace output = 'http://www.w3.org/2010/xslt-xquery-serialization'; declare option output:parameter-document 'no-such-parameters.xml'; <a/>")
     "<assert-serialization-error code='XQST0119'/>" t)
    ;; X8 (2026-10-09): `not' — a held child fails it (the assert ledger's
    ;; kind), a failed one (an assert-type's, an unmet value) satisfies it,
    ;; an unevaluated one leaves it a skip, a serialization error rises
    ("true()" "<not><assert-true/></not>" nil :assert-failure)
    ("true()" "<not><assert-false/></not>" t)
    ("1" "<not><assert-type>xs:string</assert-type></not>" t)
    ("true()" "<not><no-such-assertion/></not>" nil :assert-unevaluable)
    ("true()" "<all-of><assert-true/><not><assert-false/></not></all-of>" t)
    ((:query "declare namespace output = 'http://www.w3.org/2010/xslt-xquery-serialization'; declare option output:method 'xml'; declare option output:standalone 'yes'; (<a/>, <b/>)")
     "<not><serialization-matches>a</serialization-matches></not>" :raises)
    ;; S3: an invalid output declaration value is SEPM0016 where the result
    ;; is serialized (XQ:SERIALIZE-QUERY-RESULT)
    ((:query "declare namespace output = 'http://www.w3.org/2010/xslt-xquery-serialization'; declare option output:indent 'INVALID'; <result>ok</result>")
     "<assert-serialization-error code='SEPM0016'/>" t)
    ;; serialization-matches's own serialization error waits for its any-of
    ;; siblings too
    ((:query "declare namespace output = 'http://www.w3.org/2010/xslt-xquery-serialization'; declare option output:doctype-system 'x.dtd'; (<a/>, <b/>)")
     "<any-of><assert-count>2</assert-count><serialization-matches>x</serialization-matches></any-of>" t))
  "(XPATH ASSERTION EXPECTED [KIND]) cells for CHECK-QT3-ASSERTION-ELEMENT:
   its assert-count (QT3 catalog-schema.xsd: `Asserts that the result must
   be a sequence containing a given number of items.'), and an assertion it
   does not evaluate (X5) inside and outside all-of / any-of. The value XPATH
   evaluates to, checked against the catalogue-namespace ASSERTION, must
   pass (EXPECTED T) or not (NIL — a non-T first value), KIND when given
   being its third value. Until 2026-10-09
   (X2) assert-count was an unsupported-assertion :SKIP, truthy inside
   all-of / any-of. Run by RUN-QT3-APPLICABILITY-PINS.")

(defun qt3-assertion-cell-holds-p (xpath assertion expected &optional kind)
  "Does CHECK-QT3-ASSERTION-ELEMENT answer EXPECTED (and KIND, when given)
   for ASSERTION (catalogue markup, its namespace supplied here) over
   XPATH's value? XPATH may be (:QUERY TEXT): the value is the XQuery TEXT's,
   and the current case is one whose test is TEXT — what a serialization
   assertion reads its output declarations from (X6). EXPECTED :RAISES: the
   check signals (a serialization error is the query's)."
  (let* ((doc (nav:parse-xml (format nil "<r xmlns='http://www.w3.org/2010/09/qt-fots-catalog'>~a</r>" assertion)))
         (element (find-if #'elt-p (nav:child-nodes (nav:document-element doc))))
         (query (and (consp xpath) (eq (first xpath) :query) (second xpath)))
         (*qt3-current-test-case*
           (if query
               (nav:document-element
                (nav:parse-xml (format nil "<test-case xmlns='http://www.w3.org/2010/09/qt-fots-catalog'><test>~a</test></test-case>"
                                       (qt3-xml-text-escape query))))
               *qt3-current-test-case*)))
    (if (eq expected :raises)
        ;; through the TOP-LEVEL entry, where a serialization error is
        ;; re-signalled for the raise path
        (handler-case (progn (check-qt3-assertion (xq:evaluate-xquery query) (nav:document-element doc)) nil)
          (error () t))
        (let ((got (multiple-value-list
                    (check-qt3-assertion-element
                     (if query (xq:evaluate-xquery query) (xeval:evaluate-xpath xpath))
                     element))))
          (and (eq (eq (first got) t) expected)
               (or (null kind) (equal (third got) kind)))))))

(defun qt3-xml-text-escape (s)
  "S with the characters element content cannot hold as written escaped."
  (with-output-to-string (out)
    (loop for c across s
          do (case c
               (#\& (write-string "&amp;" out))
               (#\< (write-string "&lt;" out))
               (t (write-char c out))))))

(defun run-qt3-applicability-pins (&key (pins *qt3-applicability-pins*)
                                        (reader-route (append *qt3-reader-route-pins*
                                                              *qt3-test-file-pins*
                                                              *qt3-assert-pins*)))
  "Check every pin of PINS — (SET-FILE CASE-NAME EXPECTED) — against
   QT3-CASE-APPLICABILITY on the corpus's own case, and every case of
   READER-ROUTE — (SET-FILE CASE …) — for a :PASS through the band (the
   XQuery reader route), printing a line for each that differs, or whose
   case is gone; and the three set lists against QT3-SET-ROSTER-VIOLATIONS
   (one FAIL per violation). Returns (VALUES PASS FAIL) in cases."
  (let ((pass 0) (fail 0))
    (loop for (set name expected) in pins
          do (let* ((root (nav:document-element (parse-qt3-file set)))
                    (tc (find name (qt3-children root "test-case")
                              :key (lambda (c) (qt3-attr c "name")) :test #'string=))
                    (*qt3-set-feature-dependencies-memo* nil)
                    (got (if tc (qt3-case-applicability tc) :case-not-found)))
               (if (eq got expected)
                   (incf pass)
                   (progn (incf fail)
                          (format t "~&  qt3 applicability: ~A / ~A is ~S, pinned ~S~%"
                                  set name got expected)))))
    (loop for (set . outcomes) in (let ((*standard-output* (make-broadcast-stream)))
                                    (qt3-band-outcomes (mapcar #'first reader-route)))
          do (dolist (name (rest (assoc set reader-route :test #'string=)))
               (let ((got (or (cdr (assoc name outcomes :test #'string=)) :unreached)))
                 (if (eq got :pass)
                     (incf pass)
                     (progn (incf fail)
                            (format t "~&  qt3 route pin: ~A / ~A is ~(~A~), pinned pass~%"
                                    set name got))))))
    ;; the raise path counts assert-serialization-error's code among a
    ;; case's (QT3-NODE-ERROR-SATISFACTION, X7)
    (let ((result (nav:document-element
                   (nav:parse-xml "<result xmlns='http://www.w3.org/2010/09/qt-fots-catalog'><any-of><assert-true/><assert-serialization-error code='SEPM0004'/></any-of></result>"))))
      (if (and (qt3-result-admits-error-p result)
               (member "SEPM0004" (nth-value 1 (qt3-node-error-satisfaction
                                                (find-if #'elt-p (nav:child-nodes result))))
                       :test #'equal))
          (incf pass)
          (progn (incf fail)
                 (format t "~&  qt3 assertion cell: assert-serialization-error's code is not one a raise satisfies~%"))))
    ;; assert-count evaluated (X2), an unevaluated tag never satisfied (X5)
    (loop for (xpath assertion expected kind) in *qt3-assertion-cells*
          do (if (ignore-errors (qt3-assertion-cell-holds-p xpath assertion expected kind))
                 (incf pass)
                 (progn (incf fail)
                        (format t "~&  qt3 assertion cell: ~A over ~A is not ~:[a failure~;a pass~]~%"
                                assertion xpath expected))))
    ;; the three set lists agree with what the gate counts (K1, 2026-10-10)
    (let ((violations (qt3-set-roster-violations)))
      (if violations
          (dolist (v violations)
            (incf fail)
            (format t "~&  qt3 set roster: ~A~%" v))
          (incf pass)))
    (values pass fail)))

(defun qt3-module-locations (tc base-dir)
  "A test case's <module uri=\"…\" file=\"…\"/> elements as
   ((URI . PATHNAMES) …), each file resolved against BASE-DIR — the
   processor's knowledge of library modules for this case, bound into
   CL-XML-VOCABULARIES/XQUERY::*MODULE-LOCATIONS*."
  (let ((out '()))
    (dolist (m (qt3-children tc "module") (nreverse out))
      (let* ((uri (qt3-attr m "uri"))
             (path (merge-pathnames (qt3-attr m "file") base-dir))
             (entry (assoc uri out :test #'equal)))
        (if entry
            (setf (cdr entry) (append (cdr entry) (list path)))
            (push (list uri path) out))))))

(defun qt3-current-module-paths (uri)
  "The pathnames of the CURRENT test case's <module> elements for the
   target namespace URI — the driver's module locator, installed once as
   CL-XML-VOCABULARIES/XQUERY::*MODULE-LOCATIONS*. Lazy: a case consults
   it only when its query loads a module."
  (and *qt3-current-test-case* *qt3-current-set-file*
       (cdr (assoc uri (qt3-module-locations *qt3-current-test-case*
                                             (directory-namestring (qt3-path *qt3-current-set-file*)))
                   :test #'equal))))

(setf cl-xml-vocabularies/xquery::*module-locations* #'qt3-current-module-paths)

(defparameter +qt3-environment-variables+
  '(("QTTEST" . "42") ("QTTEST2" . "other") ("QTTESTEMPTY" . ""))
  "The environment variables a QT3 run's dynamic context holds: the three
   the catalog's cases are written against — environment-variable-005
   expects `() or $QTTEST = 42', -006 `$QTTEST2 is \"other\"', -007 an
   empty QTTESTEMPTY distinguished from an unset variable — and
   nothing of the host's own environment, which is no business of a
   conformance case. Bound as FN::*ENVIRONMENT-VARIABLES* per case.")

(defun qt3-test-query (test-elem)
  "The query a case's <test> element holds: its text, or — when it names
   one by its `file' attribute — that file's text, resolved against the
   test set's directory as an assertion's `file=' is (CHECK-QT3-ASSERTION-
   ELEMENT) and read by SLURP-FILE, whose CRLF → LF is XQuery 3.1 §A.2.3
   End-of-Line Handling. Until 2026-10-08 the attribute was not read:
   QT3-TEXT answered \"\" for all 41 such cases in the corpus, and each was
   skipped before any route was tried — 38 of them XQuery-only cases that
   ship XQueryX.

   NIL, not \"\", when the referenced file cannot be read (2026-10-10, H4):
   \"\" is a query — the empty one, which QT3 K-Literals-29 (`<test/>')
   asks to be refused, XPST0003 — and NIL is no query at all, which
   RUN-QT3-TEST-SET skips. The file resolves against *QT3-CURRENT-SET-FILE*,
   so a caller outside RUN-QT3-TEST-SET must bind it: G4's census of
   `cases with no query text' (17 gated, 22 ungated) called this with it
   unbound, and every one of those was a <test file=…> the driver reads."
  (let ((file-ref (qt3-attr test-elem "file")))
    (if (and file-ref (plusp (length file-ref)))
        (handler-case
            (slurp-file (merge-pathnames file-ref
                                         (merge-pathnames (or *qt3-current-set-file* "")
                                                          *qt3-base-path*)))
          (error () nil))
        (qt3-text test-elem))))

(defun qt3-query-static-base (file-ref file-path)
  "The static base URI a QT3 case's query runs with when its environment
   names none: the catalogue's rule (catalog-schema.xsd, `static-base-uri'):
   `In the absence of this element, or of a base URI declaration in the
   query prolog, the static base URI of a query is the file containing the
   text of the query.' That is the test's own query file when its <test>
   has a FILE-REF, else the test-set FILE-PATH, whose text it is.

   Until 2026-10-08 both routes passed the set's DIRECTORY. Every relative
   reference resolves the same against a file as against its directory
   (RFC 3986's merge drops the base's last segment), so only
   fn:static-base-uri()'s own value differed — and K2-BaseURIProlog-5,
   `declare base-uri \"\"' then `ends-with(fn:static-base-uri(),
   \"prod/BaseURIDecl.xml\")', asks for exactly that value (XQuery 3.1
   §4.5: a relative declared base is resolved against the base the query
   came with)."
  (let ((set-file (qt3-path file-path)))
    (namestring (if (and file-ref (plusp (length file-ref)))
                    (merge-pathnames file-ref set-file)
                    set-file))))

(defun qt3-set-xquery-only-p (set)
  "Does SET's own spec <dependency> name XQuery only (`XQ10+', never an XP
   token)? Asked once per set (RUN-QT3-TEST-SET): such a set's cases still
   run through the XPath route when parse-xpath reads them — the set-level
   spec dependency does not decide the route (QT3-CASE-APPLICABILITY) — and
   QT3-XPATH-ROUTE-NAMESPACES gives them an XQuery static context."
  (some (lambda (dep)
          (let ((value (qt3-attr dep "value")))
            (and (equal (qt3-attr dep "type") "spec") value
                 (search "XQ" value) (not (search "XP" value)) t)))
        (qt3-children set "dependency")))

(defun qt3-xpath-route-namespaces (namespaces xquery-only-p)
  "The statically known namespaces a case takes through the XPath route:
   the environment's NAMESPACES, and — in a set XQUERY-ONLY-P
   (QT3-SET-XQUERY-ONLY-P) — behind them the prefixes XQuery predeclares
   (XQ::+XQUERY-PREDECLARED-NAMESPACES+, XQuery 3.1 §4.13: `XQuery has
   several predeclared namespace prefixes that are present in the
   statically known namespaces before each query is processed'). Each such
   case is an XQuery query, so it is asked in an XQuery static context.
   Until 2026-10-09 `local:myFunction(1)' was asked in XPath's, where
   `local' is unbound — XPST0081, where the query's own answer is XPST0017
   (QT3 K-FunctionProlog-63, Q2)."
  (if xquery-only-p
      (append namespaces
              (remove-if (lambda (binding) (assoc (car binding) namespaces :test #'equal))
                         ;; the generation's own list (XQ::XQUERY-PREDECLARED-
                         ;; NAMESPACES, 2026-10-15: spec:xquery-40#id-namespaces-and-qnames “Namespaces and QNames” adds xq, output)
                         (xq::xquery-predeclared-namespaces)))
      namespaces))

(defun qt3-case-xpath-1.0-compat-p (tc)
  "Does test case TC ask for XPath 1.0 compatibility mode — a
   `<dependency type=\"feature\" value=\"xpath-1.0-compatibility\">', on the
   case or on its set, whose `satisfied' is not \"false\"? RUN-QT3-TEST-SET
   binds EVAL:*XPATH-1.0-COMPAT* to the answer for that case. Until
   2026-10-08 the feature was neither modeled nor bound: the five cases that
   declare it (numberformat15, -38, -41, -42; generate-id-018) ran in the
   engine's default mode, where `format-number('foo', …)' and
   `generate-id(//*)' are type errors (XPTY0004), and failed. The engine has
   the mode (XSLT's version=\"1.0\" stylesheets run under it); only the
   harness never asked for it.

   Asked once per case, so the case's children are walked, not collected
   (QT3-CHILDREN conses a list): a per-case walk is what put thirteen sets
   over their consing ceilings in 2026-10-07 (QT3-SET-FEATURE-DEPENDENCIES)."
  (flet ((compat-p (dep)
           (and (equal (qt3-attr dep "type") "feature")
                (equal (qt3-attr dep "value") "xpath-1.0-compatibility")
                (not (equal (qt3-attr dep "satisfied") "false")))))
    (and (or (some (lambda (child)
                     (and (elt-p child)
                          (string= (nav:local-name child) "dependency")
                          (string= (nav:namespace-uri child) *qt3-namespace*)
                          (compat-p child)))
                   (nav:child-nodes tc))
             (some #'compat-p (qt3-set-feature-dependencies (nav:parent-node tc))))
         t)))

(defvar *qt3-xpath-outcome-log* nil
  "When bound to a cell (a CONS whose CAR is a list), RUN-QT3-TEST-SET pushes
   (SET-FILE CASE-NAME OUTCOME) onto it for every case it judges on the
   XPATH route (OUTCOME :pass / :fail / :skip) — the per-case record the
   miscellaneous band (RUN-QT3-MISC-BAND) is judged against, as
   *QT3-BAND-OUTCOME-LOG* is the XQuery band's. NIL, the default, records
   nothing. Declared above RUN-QT3-TEST-SET and every binder (the H0 lesson
   at *QT3-BAND-OUTCOME-LOG*). Added 2026-10-15 (DQ5).")

(defun qt3-note-xpath-outcome (set-file case-name outcome)
  "Record one XPath-route verdict on *QT3-XPATH-OUTCOME-LOG* when it is bound."
  (when *qt3-xpath-outcome-log*
    (push (list set-file case-name outcome) (car *qt3-xpath-outcome-log*))))

(defvar *qt3-sandpits* :off
  "The temporary roots QT3-CASE-SANDPIT made in the set being run, a list
   inside CALL-WITH-QT3-SANDPITS (which deletes them when the set ends),
   :OFF outside one — where a sandpit is refused rather than left behind.")

(defun copy-directory-tree (from to)
  "Copy the directory FROM, recursively, to the new directory TO."
  (ensure-directories-exist to)
  (dolist (f (uiop:directory-files from))
    (uiop:copy-file f (merge-pathnames (file-namestring f) to)))
  (dolist (d (uiop:subdirectories from))
    (copy-directory-tree d (merge-pathnames (concatenate 'string (car (last (pathname-directory d))) "/") to))))

(defun qt3-case-sandpit (env-spec)
  "For a case whose environment has a <sandpit>, a FRESH copy of it: a new
   temporary root holding `sandpit/', the copy. The catalogue: \"The sandpit
   element in the environment instructs the test driver to copy that folder
   to a `sandpit' directory in a temporary location and set the current
   working directory to that temporary location\" (QT4 file/file.xml) — so
   the case runs with *DEFAULT-PATHNAME-DEFAULTS* the copy and EXPath File
   trusted WITHIN the root (DOM:*TRUST-EXPATH-FILE* a directory: the
   sandbox), and `../sandpit' resolves. One copy per case, since the cases
   create and delete what they find. Returns the root, or NIL."
  (let ((src (getf env-spec :sandpit)))
    (when src
      (when (eq *qt3-sandpits* :off)
        (error "qt3-case-sandpit: a sandpit outside CALL-WITH-QT3-SANDPITS would not be removed"))
      (let* ((root (uiop:ensure-directory-pathname
                    ;; a state seeded per image: the default *RANDOM-STATE*
                    ;; starts alike in every cold image, and two runs at
                    ;; once would share a root (measured 2026-10-23)
                    (merge-pathnames (format nil "cxv-qt3-sandpit-~36r"
                                             (random (expt 36 10) (load-time-value (make-random-state t))))
                                     (uiop:temporary-directory)))))
        (push root *qt3-sandpits*)
        (copy-directory-tree src (merge-pathnames "sandpit/" root))
        root))))

(defun call-with-qt3-sandpits (thunk)
  "THUNK with *QT3-SANDPITS* collecting, every sandpit root it made deleted
   afterwards however it ends — the harness creates the sandbox and
   removes it (intel-ex E3)."
  (let ((*qt3-sandpits* '()))
    (unwind-protect (funcall thunk)
      (dolist (root *qt3-sandpits*)
        (ignore-errors (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))))

(defun run-qt3-test-set (file-path &key verbose)
  "Run all applicable test cases from a QT3 test-set file.
   Returns (VALUES total-run passed failed skipped) — exactly four: see
   %RUN-QT3-TEST-SET.

   Every case the body tallies it also NOTE-CASEs, so *CASE-OBSERVER* gets
   one record per case for the set, the counts and the records being one
   decision rather than two (afl-tog T1, 2026-10-22).

   The corpus's documents are this harness's own, so it GRANTS the parse
   trust, DOM:*TRUST-EXTERNAL* T, for the set: their external DTD subsets
   and entities read as the catalogue means them. The engine's default is
   NIL (decision of 2026-11-21, internal record of 2026-11-21); a case's own 4.0 trust-external option
   still narrows it.

   The set's http(s) is the network mock (WITH-NETWORK-MOCK; internal record of 2026-11-27,
   decision of 2026-11-27): a per-case table, every other remote URI refused by
   name, nothing fetched."
  (with-case-records ("qt3" file-path)
    ;; a case's <sandpit> copy lives until the set ends (CALL-WITH-QT3-SANDPITS)
    (let ((cl-xml-vocabularies/dom:*trust-external* t))
      (with-network-mock ()
        (call-with-qt3-sandpits
         (lambda () (%run-qt3-test-set file-path :verbose verbose)))))))

(defun %run-qt3-test-set (file-path &key verbose)
  "The body of RUN-QT3-TEST-SET, which collects the records its NOTE-CASE
   calls make. Call that, not this.
   Returns (VALUES total-run passed failed skipped).

   ▶ The arity of the return is load-bearing: `run-qt3-survey` appends
   its own timing value with `multiple-value-call`, so a fifth value
   here would silently displace it. XQuery-band counts therefore go to
   the special `*qt3-xquery-tally*`, not to a new return value."
  (let* ((doc (parse-qt3-file file-path))
         (root (nav:document-element doc))
         ;; The catalog's name for this set — needed to find the
         ;; XQueryX directory, which is keyed by it rather than by the
         ;; file path (`fn/count.xml` is named `fn-count`).
         (set-name (qt3-attr root "name"))
         (test-cases (qt3-children root "test-case"))
         (environments (collect-qt3-environments root file-path))
         ;; once per set: an XQuery-only set's XPath route takes XQuery's
         ;; predeclared prefixes (QT3-XPATH-ROUTE-NAMESPACES)
         (xquery-only-set (qt3-set-xquery-only-p root))
         ;; once per set: its named environments' default collations (K3)
         (set-collations (qt3-set-default-collations root))
         ;; once per set: its default-language dependency (internal record of 2026-11-09 S3)
         (set-default-language (qt3-default-language-dependency root))
         (run 0) (passed 0) (failed 0) (skipped 0))
    (dolist (tc test-cases)
      (block continue
        ;; a band's selection first, before the case does any work
        ;; (*CASE-SELECTOR*; internal record of 2026-11-28): not its case, or a route's skip
        (let ((selected (case-selected file-path tc)))
          (cond ((null selected) (return-from continue))
                ((keywordp selected)
                 (note-case (qt3-attr tc "name") :skipped :reason selected)
                 (incf skipped)
                 (return-from continue))))
        (let* ((name (qt3-attr tc "name"))
               (*qt3-current-set-file* file-path)
               (*qt3-current-case-name* name)
               ;; the key the network mock's table is scoped by (internal record of 2026-11-27)
               (*network-mock-case* name)
               ;; a multi-step case (QT4 upd/) is judged on its LAST test;
               ;; the ones before it run first (*QT3-UPDATE-STEPS*)
               (tests (qt3-children tc "test"))
               (test-elem (car (last tests)))
               (*qt3-update-steps*
                 (loop for step in (butlast tests)
                       collect (string-trim '(#\Space #\Tab #\Newline #\Return)
                                            (or (qt3-test-query step) ""))))
               (result-elem (qt3-child tc "result"))
               ;; NIL when the case has no query (no <test>, or a file it
               ;; names that cannot be read); "" is the EMPTY query, which
               ;; runs (QT3-TEST-QUERY, 2026-10-10)
               (test-expr (let ((query (and test-elem (qt3-test-query test-elem))))
                            (and query
                                 (string-trim '(#\Space #\Tab #\Newline #\Return) query))))
               (env-spec (resolve-qt3-environment tc environments
                           (directory-namestring (qt3-path file-path))))
               ;; the assertions' statically known namespaces: the
               ;; environment's own (QT3-ASSERTION-NAMESPACE-BINDINGS, D18)
               (*qt3-assertion-namespaces* (getf env-spec :namespaces))
               (env-params (getf env-spec :params))
               ;; a multi-step case's later queries read the updated source
               ;; as `.' when the environment names no `.' source — 246 of
               ;; QT4's upd/ cases bind only $input-context and then ask
               ;; `./works[1]/employee[1]' (2026-10-23, measured over upd/)
               ;; …and a composite case a drop rule names runs over its
               ;; source without the dropped sub-tests (QT3-CASE-CONTEXT-ITEM,
               ;; decision of 2026-11-15)
               (context-item (qt3-case-context-item
                              tc
                              (or (getf env-spec :context)
                                  (and *qt3-update-steps*
                                       (let ((first (cdr (first env-params))))
                                         (and (nav:node-p first) first))))))
               ;; the case element, for the module locator — read only
               ;; when a query asks for a module (QT3-CURRENT-MODULE-PATHS)
               (*qt3-current-test-case* tc)
               ;; the dynamic context's environment variables: the two
               ;; the catalog's cases assume (+QT3-ENVIRONMENT-VARIABLES+)
               (cl-xml-vocabularies/fn::*environment-variables* +qt3-environment-variables+)
               ;; XPath 1.0 compatibility mode, when the case or its set
               ;; asks for it (QT3-CASE-XPATH-1.0-COMPAT-P)
               (cl-xml-vocabularies/eval:*xpath-1.0-compat* (qt3-case-xpath-1.0-compat-p tc))
               ;; the environment's default collation, put into effect
               ;; around the query (WITH-QT3-EVALUATION-CONTEXT, K3)
               (*qt3-current-default-collation* (qt3-case-default-collation tc set-collations))
               ;; the dynamic context's default language, when the case
               ;; names one (QT3-CASE-DEFAULT-LANGUAGE, internal record of 2026-11-09 S2)
               (cl-xml-vocabularies/fn::*default-language*
                 (or (qt3-case-default-language tc set-default-language)
                     cl-xml-vocabularies/fn::*default-language*)))
          ;; Until 2026-10-10 an EMPTY query was skipped here too, so QT3
          ;; K-Literals-29 — `<test/>', which asks for XPST0003 — never ran
          (unless test-expr
            (note-case name :skipped :reason :no-query)
            (incf skipped)
            (return-from continue))
          (let* ((cl-xml-vocabularies/fn:*available-collections* (getf env-spec :collections))
                 ;; a <sandpit>: a fresh copy, the working directory, and
                 ;; EXPath File trusted within its root (QT3-CASE-SANDPIT)
                 (sandpit (qt3-case-sandpit env-spec))
                 (*default-pathname-defaults*
                   (if sandpit (merge-pathnames "sandpit/" sandpit) *default-pathname-defaults*))
                 (cl-xml-vocabularies/dom:*trust-expath-file*
                   (or sandpit cl-xml-vocabularies/dom:*trust-expath-file*))
                 (why (qt3-case-applicability tc))
                 ;; the XML version the case's dependencies chose — the
                 ;; engine's repertoire for literals, character references
                 ;; and fn:codepoints-to-string (QT3-CASE-XML-VERSION)
                 (cl-xml-vocabularies/fn::*xml-character-version*
                   (or (qt3-case-xml-version tc) "1.0"))
                 ;; …and the version its result is serialized as: a 1.1
                 ;; case's C0 controls are written as references, not
                 ;; refused SERE0006 (K2-Serialization-7, -8). Separate
                 ;; from the engine's version since internal record of 2026-11-14 (decision
                 ;; 345), whose default output version is 1.0.
                 (cl-xml-vocabularies/fn::*default-output-version*
                   (or (qt3-case-xml-version tc) "1.0"))
                 ;; the Unicode version the case's dependency chose (U2)
                 (cl-xml-vocabularies/text:*unicode-version* (qt3-case-unicode-version tc))
                 (xqueryx (and (qt3-band-enabled-p file-path)
                               (qt3-xqueryx-file file-path set-name name))))
            (flet ((run-band (source)
                     ;; ONE runner for every XQuery-band route — the
                     ;; XQuery-only case, and the parser's refusal with an
                     ;; XQueryX file or (2026-10-10, H3) without one — with
                     ;; the base the XPath route takes too; the refusal's
                     ;; route ignored the environment's base until 2026-10-08
                     (ecase (run-qt3-case-via-xqueryx
                             source result-elem name verbose env-spec
                             context-item env-params
                             (or (getf env-spec :static-base-uri)
                                 (qt3-query-static-base (qt3-attr test-elem "file") file-path)))
                       (:pass (note-case name :pass) (incf run) (incf passed))
                       (:fail (note-case name :fail) (incf run) (incf failed))
                       ;; a translator's refusal left its reason; any
                       ;; other band skip is the assertion's own
                       (:skip (if *case-reason*
                                  (note-case name :refused)
                                  (note-case name :skipped :reason :assertion))
                              (incf skipped)))))
              ;; A multi-step case is XQuery Update's (QT4 upd/): its steps
              ;; are XQuery snapshots, and the XPath route would read its
              ;; last query alone, over sources no update had touched
              (when (and *qt3-update-steps* (null why) (qt3-band-enabled-p file-path))
                (run-band (qt3-xquery-case-source nil test-expr))
                (return-from continue))
              ;; An XQuery-only case is not INAPPLICABLE — it is
              ;; unreachable through the TEXT front end. Where the
              ;; corpus ships its XQueryX, translate and run it; where it
              ;; ships none, the XQuery reader reads the case's own text
              ;; (QT3-XQUERY-CASE-SOURCE, 2026-10-08). Every other reason to
              ;; skip still skips.
              (when why
                (unless (and (eq why :xquery-only) (qt3-band-enabled-p file-path)
                             (qt3-xquery-case-source xqueryx test-expr))
                  ;; a case kept out by decision is EXCLUDED; every other
                  ;; inapplicable case is skipped with its keyword
                  (note-case name (if (eq why :kept-out) :excluded :skipped)
                             :reason why)
                  ;; one whose Unicode pack this host has not built is not
                  ;; applicable HERE (internal record of 2026-12-08 slice 3): recorded by name
                  ;; with the reason, counted against no skip ceiling
                  (unless (eq why :unicode-pack-absent) (incf skipped))
                  (return-from continue))
                (run-band (qt3-xquery-case-source xqueryx test-expr))
                (return-from continue))
              (incf run)
              (let ((outcome (run-one-qt3-test-v2 test-expr result-elem
                                                  name verbose
                                                  :context-item context-item
                                                  :variables env-params
                                                  :uri-map (getf env-spec :uri-map)
                                                  :base-dir (or (getf env-spec :static-base-uri)
                                                                (qt3-query-static-base
                                                                 (qt3-attr test-elem "file")
                                                                 file-path))
                                                  :namespaces
                                                    (qt3-xpath-route-namespaces
                                                     (getf env-spec :namespaces) xquery-only-set)
                                                  :decimal-formats
                                                    (getf env-spec :decimal-formats)
                                                  :schemas
                                                    (getf env-spec :schemas))))
                ;; the XPath route's verdict, for the misc band (DQ5)
                (unless (eq outcome :skip-parse)
                  (qt3-note-xpath-outcome file-path name outcome))
                (ecase outcome
                  (:pass (note-case name :pass) (incf passed))
                  (:fail (note-case name :fail) (incf failed))
                  (:skip (note-case name :skipped :reason :assertion)
                         (incf skipped) (decf run))
                  (:skip-parse
                   ;; The text front end could not read this case. If
                   ;; the corpus ships its XQueryX, the case is not out
                   ;; of reach — only out of reach of the PARSER.
                   (decf run)
                   (cond
                     (xqueryx (run-band xqueryx))
                     ;; A SYNTAX ERROR THE CASE ASKS FOR. XQueryX can express
                     ;; only a syntactically valid query, so a case that ships
                     ;; NONE (asked of the FILE, not the band-gated XQUERYX
                     ;; above) has a body that is no valid XQuery either — and
                     ;; the parser's refusal (always XPST0003, PARSE-ERROR*)
                     ;; is then the answer, scored against the case's codes.
                     ;; Until 2026-10-04 every such case was a SKIP: the
                     ;; driver read a parse error as `out of the text front
                     ;; end's reach', so an XPST0003 case could never pass
                     ;; here (QT3 Lookup-018/118/163, UnaryLookup-018/047,
                     ;; K-NumericIntegerDivide-43, K-NumericMod-22 — found the
                     ;; day the parser started refusing them, the gaps-2 arc).
                     ;; A case WITH an XQueryX file keeps the retry: there the
                     ;; parse error means an XQuery body, not a syntax error.
                     ((and (null (qt3-xqueryx-file file-path set-name name))
                           (member "XPST0003" (qt3-collect-error-codes result-elem)
                                   :test #'string=))
                      (when verbose (format t "  +  ~A (XPST0003 from the parser)~%" name))
                      (qt3-note-xpath-outcome file-path name :pass)
                      (note-case name :pass)
                      (incf run) (incf passed))
                     ;; THE XQUERY READER, when the parser refused the text, the
                     ;; set is band-gated and no XQueryX file was shipped
                     ;; (2026-10-10, H3). A case the catalogue does not mark
                     ;; XQuery-only can still be one — `string{…}', `switch',
                     ;; `group by' and a direct constructor are XQuery syntax —
                     ;; and its own text is what the reader reads
                     ;; (QT3-XQUERY-CASE-SOURCE). Until then such a case was
                     ;; skipped without any front end that could read it being
                     ;; asked (20 gated cases: StringConstructor 8, SwitchExpr
                     ;; 5, GroupByClause 4, BoundarySpaceDecl 2, WhereClause 1).
                     ((and (qt3-band-enabled-p file-path)
                           (qt3-xquery-case-source nil test-expr))
                      (run-band (qt3-xquery-case-source nil test-expr)))
                     ;; …and no front end asked: the parser refused the text
                     ;; in a set whose band is off. Counted, so RECORDED
                     ;; (decision of 2026-11-27, internal record of 2026-11-27): until then this was the one
                     ;; skip with no record, 1,172 of qt3-implemented's 3,823
                     ;; at i332, every one in an XQuery-only set (its spec
                     ;; dependency at set level, which QT3 does not read as a
                     ;; case's: *QT3-SET-SPEC-DEPENDENCIES*), so the band's
                     ;; decided scope; a refusal in any other set is a parse gap
                     (t (note-case name :skipped
                                   :reason (if xquery-only-set :xquery-only-set :parse))
                        (incf skipped)))))))))))
    (values run passed failed skipped)))

;;; ===================================================================
;;; Run specific namespaces
;;; ===================================================================

(defun run-qt3-math (&key (verbose t))
  "Run all QT3 math function tests."
  (format t "~%=== QT3 Math Tests ===~%")
  (let ((total-run 0) (total-pass 0) (total-fail 0) (total-skip 0))
    (dolist (file '("math/math-pi.xml" "math/math-sqrt.xml" "math/math-exp.xml"
                    "math/math-exp10.xml" "math/math-log.xml" "math/math-log10.xml"
                    "math/math-pow.xml" "math/math-sin.xml" "math/math-cos.xml"
                    "math/math-tan.xml" "math/math-asin.xml" "math/math-acos.xml"
                    "math/math-atan.xml" "math/math-atan2.xml"))
      (format t "~%--- ~A ---~%" file)
      (multiple-value-bind (run pass fail skip) (run-qt3-test-set file :verbose verbose)
        (incf total-run run) (incf total-pass pass)
        (incf total-fail fail) (incf total-skip skip)))
    (format t "~%Math totals: ~D run, ~D passed, ~D failed, ~D skipped~%"
            total-run total-pass total-fail total-skip)
    (values total-run total-pass total-fail total-skip)))

(defun run-qt3-fn (function-name &key (verbose t))
  "Run QT3 tests for a specific fn: function (e.g., \"abs\", \"concat\")."
  (let ((file (format nil "fn/~A.xml" function-name)))
    (format t "~%=== QT3 fn:~A Tests ===~%" function-name)
    (multiple-value-bind (run pass fail skip) (run-qt3-test-set file :verbose verbose)
      (format t "~%fn:~A totals: ~D run, ~D passed, ~D failed, ~D skipped~%"
              function-name run pass fail skip)
      (values run pass fail skip))))

(defparameter *qt3-implemented-sets*
  '(;; Promoted 2026-10-07 (narrative qt3-frontier-2026-10): the full
    ;; QT3 survey at e4bd34e5 (all 428 sets, remote) found these 32
    ;; ungated sets clean under the strict accounting: 527 run, 527 pass,
    ;; 0 fail, 1681 skip. Admission measured by RUN-QT3-RATCHET-REPORT after
    ;; adding them, per the protocol below.
    "fn/local-name-from-QName.xml"
    "fn/namespace-uri-from-QName.xml"
    "fn/prefix-from-QName.xml"
    "op/numeric-divide.xml"
    "op/to.xml"
    "prod/AxisStep.ancestor-or-self.xml"
    "prod/AxisStep.ancestor.xml"
    "prod/CompAttrConstructor.xml"
    "prod/CompCommentConstructor.xml"
    "prod/CompDocConstructor.xml"
    "prod/CompElemConstructor.xml"
    "prod/CompPIConstructor.xml"
    "prod/CompTextConstructor.xml"
    "prod/ContextItemDecl.xml"
    "prod/DefaultCollationDecl.xml"
    "prod/DirAttributeList.xml"
    "prod/DirElemConstructor.xml"
    "prod/DirElemContent.xml"
    "prod/DirectConstructor.xml"
    "prod/ExtensionExpr.xml"
    "prod/GroupByClause.xml"
    "prod/NamespaceDecl.xml"
    "prod/OptionDecl.xml"
    "prod/OrderByClause.xml"
    "prod/PositionalVar.xml"
    "prod/StepExpr.xml"
    "prod/StringConstructor.xml"
    "prod/SwitchExpr.xml"
    "prod/VarDecl.xml"
    "prod/VarDefaultValue.xml"
    "prod/WhereClause.xml"
    "ser/method-xhtml.xml"
    ;; Promoted 2026-10-07 with the resource-access cluster they measure
    ;; (narrative qt3-frontier-2026-10): fn:collection's FODC0002 and
    ;; static-base resolution, relative URIs against the resource mirror,
    ;; a source's file: document URI, json-doc's fallback check and
    ;; directory read, the dynamic context's environment variables. Each
    ;; zero-fail under the strict accounting after the fix; admission
    ;; measured by RUN-QT3-RATCHET-REPORT.
    "fn/collection.xml"
    "fn/unparsed-text-lines.xml"
    "fn/unparsed-text-available.xml"
    "fn/json-doc.xml"
    "fn/document-uri.xml"
    "fn/doc-available.xml"
    "fn/environment-variable.xml"
    "fn/available-environment-variables.xml"
    "app/FunctxFn.xml"
    ;; Promoted 2026-10-07 with the fixes that drained them (narrative
    ;; qt3-frontier-2026-10): XSLT-defined functions out of plain XPath and
    ;; XQuery (XPST0017), reserved function names and wildcard adjacency
    ;; (XPST0003), and set-level feature dependencies — the static-typing
    ;; set runs nothing, and is gated so that it keeps running nothing.
    "prod/FunctionCall.xml"
    "prod/AxisStep.xml"
    "prod/AxisStep.static-typing.xml"
    ;; Promoted 2026-08-27 from run-qt3-survey's frontier measurement:
    ;; 27 sets across the fn/op/prod/xs/app families, each independently
    ;; re-run and confirmed clean (zero fail) before being added --
    ;; individually 757 run, 757 pass, 0 fail, 366 skip. Per this
    ;; project's own promotion protocol, admission is validated by
    ;; MEASURING run-qt3-ratchet-report's ee/cm/at-undeclared counts
    ;; after adding these, not by trusting the survey's summary number:
    ;; the survey's "CLEAN" classification already applies the strict
    ;; un-gated accounting (an expected-error mismatch or a code
    ;; mismatch would already show as FAIL for a set not yet in either
    ;; ledger), so these 27 could not be CLEAN and still be hiding an
    ;; undeclared entry -- confirmed empirically, not merely inferred.
    "app/UseCaseNLP.xml"
    "xs/token.xml"
    "xs/normalizedString.xml"
    "xs/float.xml"
    "xs/double.xml"
    "xs/anyURI.xml"
    ;; xs:numeric as the union (2026-10-03, CAST-TO-NUMERIC-UNION): 10 -> 21/21
    ;; under the strict un-gated accounting, so no ledger entry hides here.
    "xs/numeric.xml"
    "prod/LetClause.xml"
    "prod/CastExpr.derived.xml"
    "prod/AxisStep.unabbr.xml"
    "prod/AxisStep.abbr.xml"
    "op/union.xml"
    "op/time-less-than.xml"
    "op/time-greater-than.xml"
    "op/subtract-yearMonthDuration-from-dateTime.xml"
    "op/subtract-yearMonthDuration-from-date.xml"
    "op/numeric-unary-minus.xml"
    "op/intersect.xml"
    "op/hexBinary-equal.xml"
    "op/gYearMonth-equal.xml"
    "op/gYear-equal.xml"
    "op/gMonth-equal.xml"
    "op/except.xml"
    "op/base64Binary-equal.xml"
    "op/bang.xml"
    "fn/trace.xml"
    "fn/resolve-QName.xml"
    "fn/last.xml"
    ;; Gate additions 2026-08-12: both were reached by tools/select-
    ;; tests.lisp on its first run and both had real failures — the
    ;; third time this session that an ungated set turned out to be
    ;; hiding defects. They enter the gate only now they are at zero.
    "fn/iri-to-uri.xml"
    "fn/string.xml"
    "math/math-pi.xml"
    "math/math-sqrt.xml"
    "math/math-exp.xml"
    "math/math-exp10.xml"
    ;; Added 2026-08-11 after the Swift port's exporter reached sets
    ;; this list did not. The three below are GREEN; sixteen more that
    ;; the exporter covers are not yet, and are listed in the narrative
    ;; with their counts rather than added here — a red gate ratchets
    ;; nothing.
    "op/add-yearMonthDuration-to-date.xml"
    "op/add-yearMonthDuration-to-dateTime.xml"
    "op/divide-yearMonthDuration-by-yearMonthDuration.xml"
    "op/multiply-yearMonthDuration.xml"
    "op/subtract-times.xml"
    "op/subtract-dates.xml"
    "op/subtract-dateTimes.xml"
    "array/flatten.xml"
    "array/remove.xml"
    "fn/number.xml"
    "map/contains.xml"
    "map/get.xml"
    "map/remove.xml"
    "op/add-yearMonthDurations.xml"
    "op/divide-dayTimeDuration.xml"
    "op/divide-yearMonthDuration.xml"
    "op/multiply-dayTimeDuration.xml"
    "op/subtract-yearMonthDurations.xml"
    "prod/InstanceofExpr.xml"
    "math/math-log.xml"
    "math/math-log10.xml"
    "math/math-pow.xml"
    "math/math-sin.xml"
    "math/math-cos.xml"
    "math/math-tan.xml"
    "math/math-asin.xml"
    "math/math-acos.xml"
    "math/math-atan.xml"
    "math/math-atan2.xml"
    "fn/concat.xml"
    "fn/contains.xml"
    "fn/starts-with.xml"
    "fn/ends-with.xml"
    "fn/string-length.xml"
    "fn/substring.xml"
    "fn/substring-before.xml"
    "fn/substring-after.xml"
    "fn/upper-case.xml"
    "fn/lower-case.xml"
    "fn/normalize-space.xml"
    "fn/translate.xml"
    "fn/string-to-codepoints.xml"
    "fn/codepoints-to-string.xml"
    "fn/codepoint-equal.xml"
    "fn/compare.xml"
    "fn/encode-for-uri.xml"
    "fn/matches.xml"
    "fn/replace.xml"
    "fn/tokenize.xml"
    "fn/abs.xml"
    "fn/ceiling.xml"
    "fn/floor.xml"
    "fn/round.xml"
    "fn/round-half-to-even.xml"
    "fn/count.xml"
    "fn/empty.xml"
    "fn/exists.xml"
    "fn/head.xml"
    "fn/tail.xml"
    "fn/reverse.xml"
    "fn/subsequence.xml"
    "fn/distinct-values.xml"
    "fn/index-of.xml"
    "fn/insert-before.xml"
    "fn/remove.xml"
    "fn/deep-equal.xml"
    "fn/zero-or-one.xml"
    "fn/one-or-more.xml"
    "fn/exactly-one.xml"
    "fn/sum.xml"
    "fn/avg.xml"
    "fn/min.xml"
    "fn/max.xml"
    "fn/sort.xml"
    "fn/for-each.xml"
    "fn/filter.xml"
    "fn/fold-left.xml"
    "fn/fold-right.xml"
    "fn/for-each-pair.xml"
    "fn/year-from-dateTime.xml"
    "fn/month-from-dateTime.xml"
    "fn/day-from-dateTime.xml"
    "fn/hours-from-dateTime.xml"
    "fn/minutes-from-dateTime.xml"
    "fn/seconds-from-dateTime.xml"
    "fn/timezone-from-dateTime.xml"
    "fn/year-from-date.xml"
    "fn/month-from-date.xml"
    "fn/day-from-date.xml"
    "fn/timezone-from-date.xml"
    "fn/hours-from-time.xml"
    "fn/minutes-from-time.xml"
    "fn/seconds-from-time.xml"
    "fn/timezone-from-time.xml"
    "fn/years-from-duration.xml"
    "fn/months-from-duration.xml"
    "fn/days-from-duration.xml"
    "fn/hours-from-duration.xml"
    "fn/minutes-from-duration.xml"
    "fn/seconds-from-duration.xml"
    "fn/dateTime.xml"
    "fn/current-dateTime.xml"
    "fn/current-date.xml"
    "fn/current-time.xml"
    "fn/true.xml"
    "fn/false.xml"
    "fn/not.xml"
    "fn/boolean.xml"
    ;; Promoted from the 2026-08-07 full-catalog survey (zero-fail
    ;; on first contact; the ratchet only grows):
    "array/append.xml"
    "array/get.xml"
    "array/head.xml"
    "array/insert-before.xml"
    "array/put.xml"
    "array/reverse.xml"
    "array/size.xml"
    "array/subarray.xml"
    "array/tail.xml"
    "fn/adjust-date-to-timezone.xml"
    "fn/adjust-time-to-timezone.xml"
    "fn/default-collation.xml"
    "fn/error.xml"
    "fn/escape-html-uri.xml"
    "fn/function-arity.xml"
    "fn/in-scope-prefixes.xml"
    "fn/namespace-uri-for-prefix.xml"
    "fn/namespace-uri.xml"
    "fn/node-name.xml"
    "fn/position.xml"
    "fn/string-join.xml"
    "fn/uri-collection.xml"
    "map/entry.xml"
    "map/keys.xml"
    "misc/AppendixA4.xml"
    "misc/CombinedErrorCodes.xml"
    "misc/ErrorsAndOptimization.xml"
    "misc/Surrogates.xml"
    "misc/XMLEdition.xml"
    "op/add-dayTimeDuration-to-date.xml"
    "op/add-dayTimeDuration-to-dateTime.xml"
    "op/add-dayTimeDuration-to-time.xml"
    "op/add-dayTimeDurations.xml"
    "op/anyURI-equal.xml"
    "op/anyURI-greater-than.xml"
    "op/anyURI-less-than.xml"
    "op/boolean-equal.xml"
    "op/boolean-greater-than.xml"
    "op/boolean-less-than.xml"
    "op/concat.xml"
    "op/date-equal.xml"
    "op/date-greater-than.xml"
    "op/date-less-than.xml"
    "op/dateTime-equal.xml"
    "op/dateTime-greater-than.xml"
    "op/dateTime-less-than.xml"
    "op/dayTimeDuration-greater-than.xml"
    "op/dayTimeDuration-less-than.xml"
    "op/divide-dayTimeDuration-by-dayTimeDuration.xml"
    "op/duration-equal.xml"
    "op/numeric-equal.xml"
    "op/numeric-greater-than.xml"
    "op/numeric-less-than.xml"
    "op/numeric-mod.xml"
    "op/numeric-multiply.xml"
    "op/numeric-unary-plus.xml"
    "op/string-equal.xml"
    "op/string-greater-than.xml"
    "op/string-less-than.xml"
    "op/subtract-dayTimeDuration-from-date.xml"
    "op/subtract-dayTimeDuration-from-dateTime.xml"
    "op/subtract-dayTimeDuration-from-time.xml"
    "op/subtract-dayTimeDurations.xml"
    "op/time-equal.xml"
    "op/yearMonthDuration-greater-than.xml"
    "op/yearMonthDuration-less-than.xml"
    "prod/ArrowPostfix.xml"
    "prod/AxisStep.following-sibling.xml"
    "prod/AxisStep.following.xml"
    "prod/AxisStep.preceding-sibling.xml"
    "prod/AxisStep.preceding.xml"
    "prod/Comment.xml"
    "prod/ContextItemExpr.xml"
    "prod/CurlyArrayConstructor.xml"
    "prod/DecimalFormatDecl.xml"
    "prod/ForClause.xml"
    "prod/FunctionDecl.xml"
    "prod/InlineFunctionExpr.xml"
    "prod/MapConstructor.xml"
    "prod/NameTest.xml"
    "prod/NamedFunctionRef.xml"
    "prod/NodeTest.xml"
    "prod/ParenthesizedExpr.xml"
    "prod/QuantifiedExpr.xml"
    "prod/ReturnClause.xml"
    "prod/SequenceType.xml"
    "prod/SquareArrayConstructor.xml"
    "prod/TreatExpr.xml"
    "prod/TryCatchExpr.xml"
    "prod/TypeswitchExpr.xml"
    "prod/VersionDecl.xml"
    "xs/hexBinary.xml"
   
    ;; Promoted 2026-08-07 gap-28 (absent-function track):
    "array/filter.xml"
    "array/fold-left.xml"
    "array/fold-right.xml"
    "array/for-each.xml"
    "array/for-each-pair.xml"
    "array/sort.xml"
    "fn/contains-token.xml"
    "fn/unordered.xml"
    "fn/root.xml"
    "fn/base-uri.xml"
    "fn/has-children.xml"
    "fn/nilled.xml"
   
    ;; Promoted 2026-08-07 gap-29 (same-key + carrier shapes):
    "map/merge.xml"
    "map/put.xml"
    "map/size.xml"
    ;; map/keys.xml was listed here a second time until 2026-10-10 (K1):
    ;; the main pass ran it twice and counted its 14 cases twice. It is
    ;; listed once, above. QT3-SET-ROSTER-VIOLATIONS now refuses a repeat.
    "map/for-each.xml"
    "array/join.xml"
   
    ;; Promoted 2026-08-07 gap-30 (environment resources):
    "map/find.xml"
   
    ;; Promoted 2026-08-07 gap-31 (casting matrix + binary types).
    ;; xs/hexBinary.xml was listed here a second time until 2026-10-10
    ;; (K1), as map/keys.xml was: it is listed once, above.
    "xs/base64Binary.xml"
   
    ;; Promoted 2026-08-07 gap-42 (regex family clean):
    "fn/analyze-string.xml"

    ;; Added 2026-08-26 (binary-ordering, gap-31's other half): these
    ;; four declare XP31+ XQ31+ per their own dependency element and
    ;; +ENGINE-XPATH-VERSION+ is 31, but none had ever been wired into
    ;; this ratchet, so op:hexBinary-less-than / op:base64Binary-less-than
    ;; raising XPTY0004 unconditionally went uncaught. Went RED before
    ;; the fix (as intended), GREEN after.
    "op/hexBinary-less-than.xml"
    "op/hexBinary-greater-than.xml"
    "op/base64Binary-less-than.xml"
    "op/base64Binary-greater-than.xml"
    ;; Added 2026-10-03 (engine-gaps, play): fn:parse-ietf-date built
    ;; that day, 0 → 105 of 105 — 37 of them FORG0010 refusals. 19 of
    ;; the 105 also needed this driver's assert-eq to mean the eq
    ;; operator rather than struct equality (an instant at -05:00 vs Z).
    "fn/parse-ietf-date.xml"
    ;; Added 2026-10-03 (engine-gaps, play): fn:random-number-generator
    ;; built that day, 0 → 41 of 41. Two of them needed this driver's
    ;; assert-permutation, which it did not have.
    "fn/random-number-generator.xml"
    ;; Added 2026-10-03 (engine-gaps, play): fn:format-integer's picture
    ;; rebuilt from F&O 3.1 §4.6.1's own rules, 44 → 77 of 77.
    "fn/format-integer.xml"
    ;; Added 2026-10-04 (engine-gaps, gap-closure arcs B/C/D with the
    ;; literate session): constructor functions unary (XPST0017), the
    ;; lookup operator as the dynamic call `.($k)', idiv's boxed
    ;; decimals. CastExpr 45 → 0 fails; idiv 12 → 1, Lookup 28 → 5,
    ;; UnaryLookup 11 → 3, each residue a missing refusal DECLARED in
    ;; *QT3-KNOWN-EXPECTED-ERROR-SKIPS* (parser XPST0003, and the decimal
    ;; array key — COERCE-INTEGER-ARG's boxed-integral leniency, a census
    ;; of its own). op/to (26 → 2) is NOT here: RangeExpr-409c/d are
    ;; raises where a value is due (a general comparison materialises a
    ;; 10M-item range), which no ledger declares.
    "prod/CastExpr.xml"
    "op/numeric-integer-divide.xml"
    "prod/Lookup.xml"
    "prod/UnaryLookup.xml"
    ;; Added 2026-10-04 (David: "promote the 46 clean QT3 sets"): the survey
    ;; on main d306432b (the Apple M4 Max machine, run-qt3-survey, its strict un-gated
    ;; accounting — an undeclared refusal counts as a FAIL there) printed
    ;; these 46 as CLEAN; each runs at least one case (checked: none is clean
    ;; vacuously). Admission measured by the ratchet report after adding,
    ;; per the protocol above, not by the survey's word.
    "app/UseCaseSTRING.xml"
    "app/UseCaseSEQ.xml"
    "xs/error.xml"
    "misc/UCACollation.xml"
    "map/call.xml"
    "prod/VarDecl.external.xml"
    "prod/ValidateExpr.xml"
    "prod/Predicate.xml"
    "prod/PathExpr.xml"
    "prod/OrderingModeDecl.xml"
    "prod/OrExpr.xml"
    "prod/ModuleImport.xml"
    "prod/Literal.xml"
    "prod/IfExpr.xml"
    "prod/GeneralComp.ne.xml"
    "prod/GeneralComp.lt.xml"
    "prod/GeneralComp.le.xml"
    "prod/GeneralComp.gt.xml"
    "prod/GeneralComp.ge.xml"
    "prod/GeneralComp.eq.xml"
    "prod/DefaultNamespaceDecl.xml"
    "prod/CopyNamespacesDecl.xml"
    "prod/ConstructionDecl.xml"
    "prod/CastExpr.schema.xml"
    "prod/BoundarySpaceDecl.xml"
    "prod/BaseURIDecl.xml"
    "op/same-key.xml"
    "op/numeric-subtract.xml"
    "op/numeric-add.xml"
    "op/is-same-node.xml"
    "op/concatenate.xml"
    "op/QName-equal.xml"
    "fn/xml-to-json.xml"
    "fn/static-base-uri.xml"
    "fn/path.xml"
    "fn/parse-xml-fragment.xml"
    "fn/outermost.xml"
    "fn/normalize-unicode.xml"
    "fn/innermost.xml"
    "fn/idref.xml"
    "fn/id.xml"
    "fn/function-name.xml"
    "fn/format-time.xml"
    "fn/format-date.xml"
    "fn/collation-key.xml"
    "fn/adjust-dateTime-to-timezone.xml"
    ;; Promoted 2026-10-10 (G1): the four catalogue sets in no gate list
    ;; that ran clean band-on after the gate-order pass (G0: 12 ungated
    ;; sets; these 1,054 run, 1,054 pass, 0 fail, 31 skip).
    ;; FLWORExpr.static-typing runs nothing — its set-level staticTyping
    ;; skips all 28 — and is admitted for its skip ceiling, so a driver
    ;; change that starts running it is seen. app/XMark and fn/matches.re
    ;; carry XQuery cases and joined *QT3-XQUERY-BAND-SETS* the same day.
    "fn/implicit-timezone.xml"
    "fn/matches.re.xml"
    "app/XMark.xml"
    "prod/FLWORExpr.static-typing.xml"
    ;; Promoted 2026-10-10 (G2): 3/3 failing -> 6/6 once xs:dateTimeStamp
    ;; joined xs:dateTime's cast family (EVAL:+CAST-TARGET-FAMILIES+)
    "xs/dateTimeStamp.xml"
    ;; Promoted 2026-10-10 (G2): clean once QT3-UNMET-DEPENDENCY declined
    ;; a default language other than the engine's (default-language-006)
    ;; and the network (fn-unparsed-text-054, -054a), which a gate must
    ;; not depend on
    "fn/default-language.xml"
    "fn/unparsed-text.xml"
    ;; Promoted 2026-10-10 (G2): 15/2 -> 17/0 once fn:parse-xml parsed
    ;; and stamped its document under the static base of the call
    ;; (FN::%PARSE-XML-TEXT, FN::%STAMP-STATIC-BASE)
    "fn/parse-xml.xml"
    ;; fn/element-with-id.xml, promoted 2026-10-10 (G2: 3/2 -> 5/0 once is-id
    ;; was read from a list or union type's typed value,
    ;; EVAL::%TYPED-VALUE-ID-KIND, and the element door asked it,
    ;; FN::%ELEMENT-IS-ID-VALUE), LEFT 2026-11-23 (internal record of 2026-11-23, decision of 2026-11-23):
    ;; its five cases read id/id2.xml, declared validation="strict" and now so
    ;; assessed, and the validator's ID table does not take the ID a union
    ;; member gives (XSD::XS-ID-TYPE-P), which the XDM layer above already
    ;; does — 5/0 -> 0/5, booked in the misc band (+QT3-MISC-BOOKED+);
    ;; BACK the same day (internal record of 2026-11-23, decision of 2026-11-23): the table takes each
    ;; value's ID values by its validating type (XSD::ID-TABLE-VALUES), the
    ;; source is valid, 0/5 -> 5/0, the misc band's move reversed
    "fn/element-with-id.xml"
    ;; Promoted 2026-10-10 (G2): its XPath route 46/1 -> 47/0 once an
    ;; EQName in the xmlns namespace was XQST0070 in the static analysis
    ;; phase (EVAL::IR-HEAD-XMLNS-EQNAME, QT3 eqname-910); its XQuery band
    ;; stays judged by *QT3-XQUERY-BAND-BOOKED*
    "prod/EQName.xml"
    ;; Promoted 2026-10-10 (H1): each failed only its xpath-1.0-compatibility
    ;; cases (format-number 248/4, generate-id 18/1), which the harness ran
    ;; outside that mode; with EVAL:*XPATH-1.0-COMPAT* bound per case
    ;; (QT3-CASE-XPATH-1.0-COMPAT-P) both run clean, band on and off. Their
    ;; XQuery bands join *QT3-XQUERY-BAND-SETS* the same day.
    "fn/format-number.xml"
    "fn/generate-id.xml"

    ;; Admitted 2026-10-10 (K2): sets that were only in
    ;; *QT3-XQUERY-BAND-BOOKED*, so their XQuery band was judged and their
    ;; XPath route by no suite (the gap report's lead L2). Each ran its
    ;; XPath route clean, measured with main-pass semantics; the band stays
    ;; booked where it is. The booked-only sets whose XPath route is EMPTY
    ;; (every case XQuery-only or refused by the parser, 31 sets) are not
    ;; here: the main pass would parse them and judge nothing.
    "app/UseCaseJSON.xml"
    "fn/QName.xml"
    "fn/apply.xml"
    "fn/data.xml"
    "fn/doc.xml"
    "fn/format-dateTime.xml"
    "fn/function-lookup.xml"
    "fn/json-to-xml.xml"
    "fn/lang.xml"
    "fn/load-xquery-module.xml"
    "fn/local-name.xml"
    "fn/name.xml"
    "fn/parse-json.xml"
    "fn/resolve-uri.xml"
    "fn/serialize.xml"
    "misc/HigherOrderFunctions.xml"
    "op/gDay-equal.xml"
    "op/gMonthDay-equal.xml"
    "op/node-after.xml"
    "op/node-before.xml"
    "prod/ArrayTest.xml"
    "prod/MapTest.xml"
    "prod/ValueComp.xml"
    ;; S3 (2026-10-11): two more booked sets' XPath routes, clean once
    ;; DF2/DF3/DF4 landed (arrays as items, castable atomizes, log10) and
    ;; S3 made a collation's substring-after end its match at the last
    ;; matched character (fo-test-fn-substring-after-005, -006):
    ;; app/fo-spec-examples 550 run, 550 pass; prod/CastableExpr 846/846
    "app/fo-spec-examples.xml"
    "prod/CastableExpr.xml"
    ;; DQ4 (2026-10-15, David's D14): the two app sets outside every list,
    ;; with their XQuery route in *QT3-XQUERY-BAND-SETS*; Demos' itunes is
    ;; kept out by decision (+QT3-CASES-KEPT-OUT+)
    "app/Demos.xml"
    "app/CatalogCheck.xml"
   )
  "The GATE set — QT3 test-set files the engine must keep clean.
   This is a ratchet: run-qt3-survey measures the unwired frontier
   (whole catalog families), and sets proven clean migrate in here.
   Never remove an entry to make the gate pass.")

(defparameter *qt3-xpath-route-unjudged*
  '(;; fn/transform.xml and app/Walmsley.xml, whose XPath route RUNS cases
    ;; and fails some, left this record 2026-10-15 (DQ5) for the misc band
    ;; (*QT3-MISC-SETS*), their failures booked there by name with their
    ;; reasons (+QT3-MISC-BOOKED+). fn/transform's 26 failures of S3 were 3
    ;; by then (-27, -42, -err-6).
    ;;
    ;; THE XPATH ROUTE HAS NO CASE: every case is XQuery-only, or the XPath
    ;; parser refuses it, so the booked suite's band judges every case the
    ;; set has (measured 2026-10-11, S3: 0 XPath-route cases run in each).
    ;; Not admitted: the main pass would parse each set for nothing — K2
    ;; measured 22.6 MB for app/FunctxFunctx.
    ;; ser/method-html.xml joined 2026-10-16 (Q3R): band off it runs 0 of
    ;; 64 (measured on 8b3f395b), every case being XQuery-only.
    ("ser/method-html.xml" "no XPath-route case")
    ("app/Duplicates.xml" "no XPath-route case")
    ("app/FunctxFunctx.xml" "no XPath-route case")
    ("app/UseCaseCompoundValues.xml" "no XPath-route case")
    ("app/UseCaseNS.xml" "no XPath-route case")
    ("app/UseCasePARTS.xml" "no XPath-route case")
    ("app/UseCaseR.xml" "no XPath-route case")
    ("app/UseCaseR31.xml" "no XPath-route case")
    ("app/UseCaseSGML.xml" "no XPath-route case")
    ("app/UseCaseTREE.xml" "no XPath-route case")
    ("app/UseCaseXMP.xml" "no XPath-route case")
    ("misc/AnnexE.xml" "no XPath-route case")
    ("misc/JsonTestSuite.xml" "no XPath-route case")
    ("misc/StaticContext.xml" "no XPath-route case")
    ("op/NOTATION-equal.xml" "no XPath-route case")
    ("prod/AllowingEmpty.xml" "no XPath-route case")
    ("prod/Annotation.xml" "no XPath-route case")
    ("prod/CompNamespaceConstructor.xml" "no XPath-route case")
    ("prod/ConstructionDecl.schema.xml" "no XPath-route case")
    ("prod/CountClause.xml" "no XPath-route case")
    ("prod/DirElemContent.namespace.xml" "no XPath-route case")
    ("prod/DirElemContent.whitespace.xml" "no XPath-route case")
    ("prod/EmptyOrderDecl.xml" "no XPath-route case")
    ("prod/FLWORExpr.xml" "no XPath-route case")
    ("prod/OptionDecl.serialization.xml" "no XPath-route case")
    ("prod/SchemaImport.xml" "no XPath-route case")
    ("prod/UnorderedExpr.xml" "no XPath-route case")
    ("prod/WindowClause.xml" "no XPath-route case")
    ("ser/method-adaptive.xml" "no XPath-route case")
    ("ser/method-json.xml" "no XPath-route case")
    ("ser/method-text.xml" "no XPath-route case")
    ("ser/method-xml.xml" "no XPath-route case"))
  "EVERY set in *QT3-XQUERY-BAND-BOOKED* whose XPath route is not in
   *QT3-IMPLEMENTED-SETS*, with the reason that route is judged by no suite:
   (SET-FILE REASON). K2 (2026-10-10) named the four whose route fails; S3
   (2026-10-11) admitted two of them (app/fo-spec-examples,
   prod/CastableExpr) and named the 31 whose route has no case, so the record
   is complete: QT3-SET-ROSTER-VIOLATIONS refuses a booked set that is
   neither implemented nor named here, an entry that is implemented, and an
   entry that is not booked. The failing two of S3 are judged by the misc
   band since 2026-10-15 (DQ5, the gap report's D12), so what is left here
   is the 31 sets with no XPath-route case.")

(defparameter *qt3-misc-sets*
  '(("fn/transform.xml" . 118)
    ("app/Walmsley.xml" . 91))
  "THE MISCELLANEOUS BAND (DQ5, 2026-10-15, David's D12): the XPath route of
   the sets that are only booked — in *QT3-XQUERY-BAND-BOOKED*, not in
   *QT3-IMPLEMENTED-SETS* — and that HAVE an XPath-route case; the other 31
   booked-only sets have none (*QT3-XPATH-ROUTE-UNJUDGED*). (SET-FILE .
   RUN-FLOOR): RUN-FLOOR the XPath-route cases the set judged when booked, so
   a case that stops being evaluated (pass -> skip) is red; a higher count
   says tighten. Measured 2026-10-15 on 39bfcf60 + DQ1-DQ4: fn/transform 118
   run (115 pass; -27, -42, -err-6 fail; -43 skips), app/Walmsley 91 run (90
   pass; d1e74610 fails). Judged by RUN-QT3-MISC-BAND, its own gate suite,
   after the booked band.")

(defparameter +qt3-misc-booked+
  '(("fn/transform.xml" "fn-transform-27"
     "a static current-dateTime() compared across two cache:false() transforms, asserted different. Classified 2026-10-16 (afl-el EL4): each compile evaluates its static variable in its own execution scope (XSLT 3.0 §9.7 Static Expressions: `This need not be the same execution scope as that used for static expressions in other stylesheet modules'), as the case needs; but the engine's clock is GET-UNIVERSAL-TIME, whole seconds (COMPUTE-CURRENT-DATETIME), and the pair of transforms takes ~60 ms, so the two values differ only when a second boundary falls between them. F&O 3.1 §15.3 fn:current-dateTime: `The precise instant during the query or transformation represented by the value of fn:current-dateTime() is implementation-dependent' — no precision is required, so not an engine defect; sub-second clock resolution would be an enhancement. F&O 3.1 §16.3.2 fn:transform"
     :unstable t)
    ;; fn-transform-42 and fn-transform-err-6 un-booked 2026-10-21 (day5
    ;; item 03): a stylesheet node's base URI is the default static base
    ;; (F&O 3.1 §16.3.2 fn:transform, XSLT::%FN-TRANSFORM-STYLESHEET-BASE,
    ;; and the environment source's absolute declared uri is its base URI);
    ;; initial-template with initial-mode is FOXT0002
    ;; (XSLT::%FN-TRANSFORM-CHECK-INVOCATION)
    ("app/Walmsley.xml" "d1e74610"
     "fn:sort: the catalogue's expected fragment ends in a whitespace text node after four elements and the assert-xml fragment rule counts it; four sorted elements cannot produce it — a corpus arbitration not taken (SIGNIFICANT-TOP-LEVEL-CHILDREN)")
    ;; fn-element-with-id-1..5, booked here 2026-11-23 by internal record of 2026-11-23 (id/id2.xml
    ;; validated strict failed on the validator's ID table), un-booked the
    ;; same day by internal record of 2026-11-23 (decision of 2026-11-23): the table takes an ID through a
    ;; union member (XSD::ID-TABLE-VALUES), so the set is clean and back in
    ;; *QT3-IMPLEMENTED-SETS*
    )
  "The misc band's known failures, each with its reason: (SET-FILE CASE
   REASON &key UNSTABLE). A booked case must fail; one that passes is STALE
   and red, so a gain is recorded the day it happens. UNSTABLE T accepts
   either outcome (the case is still required to run): fn-transform-27's
   answer depends on the clock, and a stale check on it would make the gate
   flaky — the one row of that kind, a choice made 2026-10-15 (DQ5) and
   changed by removing the key.")

(defparameter +qt3-misc-yields+
  '()
  "David's rule for the misc band (2026-10-15, D12): `allow to regress if
   any block a more specific claim'. A misc case that goes pass -> fail is
   NOT red when it is YIELDED here: (SET-FILE CASE CLAIM REASON), CLAIM the
   more specific claim it yields to — a gated set, a spec suite, or a
   decision — and REASON why the two cannot both hold. Unexplained, the same
   regression IS red. A yielded case that passes again is STALE and red, as
   every ledger's stale row is. Empty when the band was booked.")

(defun qt3-misc-verdict (outcomes &key (booked +qt3-misc-booked+) (yields +qt3-misc-yields+))
  "THE MISC BAND'S RULE, the one owner (DQ5). OUTCOMES is a list of
   (SET-FILE CASE OUTCOME), OUTCOME :pass / :fail / :skip. Returns a list of
   findings (KIND SET-FILE CASE DETAIL), every booked or yielded row
   accounted for:
   - :regression — a case fails, neither booked nor yielded (RED);
   - :booked-stale — a booked case passes, or is not reached (RED);
   - :yield-stale — a yielded case passes, or is not reached (RED);
   - :double — a case both booked and yielded: one reason each (RED);
   - :booked, :yielded, :unstable — a failure the tables explain (green).
   An :unstable booking is satisfied by either outcome but must be reached."
  (let ((findings '()))
    (flet ((outcome-of (set case)
             (third (find-if (lambda (o) (and (string= (first o) set) (string= (second o) case)))
                             outcomes)))
           (row-of (set case rows)
             (find-if (lambda (r) (and (string= (first r) set) (string= (second r) case))) rows)))
      ;; every failure: explained, or a regression
      (dolist (o outcomes)
        (destructuring-bind (set case outcome) o
          (when (eq outcome :fail)
            (let ((b (row-of set case booked)) (y (row-of set case yields)))
              (push (cond ((and b y) (list :double set case "booked and yielded"))
                          (y (list :yielded set case (third y)))
                          ((and b (getf (cdddr b) :unstable)) (list :unstable set case (third b)))
                          (b (list :booked set case (third b)))
                          (t (list :regression set case "fails, not booked or yielded")))
                    findings)))))
      ;; every booked and yielded row: still earned
      (dolist (b booked)
        (destructuring-bind (set case reason &key unstable) b
          (let ((outcome (outcome-of set case)))
            (cond ((not (member outcome '(:pass :fail)))
                   (push (list :booked-stale set case
                               (format nil "not reached (~(~A~))" (or outcome :absent)))
                         findings))
                  ((and (eq outcome :pass) unstable)
                   (push (list :unstable set case reason) findings))
                  ((eq outcome :pass)
                   (push (list :booked-stale set case "passes — remove from +QT3-MISC-BOOKED+")
                         findings))))))
      (dolist (y yields)
        (let ((outcome (outcome-of (first y) (second y))))
          (unless (eq outcome :fail)
            (push (list :yield-stale (first y) (second y)
                        (if (eq outcome :pass)
                            "passes again — remove from +QT3-MISC-YIELDS+"
                            (format nil "not reached (~(~A~))" (or outcome :absent))))
                  findings)))))
    (nreverse findings)))

(defun qt3-set-roster-violations (&key (implemented *qt3-implemented-sets*)
                                       (band *qt3-xquery-band-sets*)
                                       (booked (mapcar #'first *qt3-xquery-band-booked*))
                                       (unjudged (mapcar #'first *qt3-xpath-route-unjudged*))
                                       (misc (mapcar #'car *qt3-misc-sets*)))
  "Each way the three QT3 set lists disagree with what the gate counts, as a
   list of strings (NIL when they agree). Added 2026-10-10 (K1), when
   map/keys.xml and xs/hexBinary.xml had been in *QT3-IMPLEMENTED-SETS*
   twice since 2026-08-07, so the main pass ran them twice and counted 15
   cases twice. The rules:
   - no set appears twice in any one list;
   - no set is in two lists that judge the same route: the XQuery route is
     judged by *QT3-XQUERY-BAND-SETS* (inside the main pass, fail 0) and by
     *QT3-XQUERY-BAND-BOOKED* (its own pass, failures booked by name), so
     a set in both would be judged twice, by different rules;
   - every band set is also implemented: the band list is read only inside
     the main pass, so a band set that pass does not run is judged nowhere;
   - a set named in *QT3-XPATH-ROUTE-UNJUDGED* is booked and NOT
     implemented — the record of an unjudged XPath route goes stale the day
     its set is admitted (K2, 2026-10-10);
   - every booked set is implemented or named in *QT3-XPATH-ROUTE-UNJUDGED*
     or in the misc band (*QT3-MISC-SETS*), so no XPath route is judged by
     nothing without a recorded reason (S3, 2026-10-11; the misc band DQ5,
     2026-10-15);
   - a misc set is booked, not implemented, and not named unjudged: the
     band judges exactly the XPath route no other list does (DQ5).
   Judged by RUN-QT3-APPLICABILITY-PINS (the gate suite qt3-applicability-pins)."
  (let ((out '()))
    (flet ((repeats (name list)
             (let ((seen '()))
               (dolist (s list)
                 (if (member s seen :test #'string=)
                     (push (format nil "~A is listed twice in ~A" s name) out)
                     (push s seen))))))
      (repeats "*QT3-IMPLEMENTED-SETS*" implemented)
      (repeats "*QT3-XQUERY-BAND-SETS*" band)
      (repeats "*QT3-XQUERY-BAND-BOOKED*" booked))
    (dolist (s (intersection band booked :test #'string=))
      (push (format nil "~A is in both *QT3-XQUERY-BAND-SETS* and *QT3-XQUERY-BAND-BOOKED*, which judge the same route" s)
            out))
    (dolist (s (set-difference band implemented :test #'string=))
      (push (format nil "~A is in *QT3-XQUERY-BAND-SETS* but not *QT3-IMPLEMENTED-SETS*, so no pass judges its band" s)
            out))
    (dolist (s unjudged)
      (cond ((member s implemented :test #'string=)
             (push (format nil "~A is in *QT3-XPATH-ROUTE-UNJUDGED* but its XPath route is implemented — remove it" s)
                   out))
            ((not (member s booked :test #'string=))
             (push (format nil "~A is in *QT3-XPATH-ROUTE-UNJUDGED* but not booked" s)
                   out))))
    ;; …and the record is COMPLETE (S3, 2026-10-11): a booked set whose
    ;; XPath route no pass runs is named there, with its reason
    (dolist (s misc)
      (cond ((not (member s booked :test #'string=))
             (push (format nil "~A is in *QT3-MISC-SETS* but not booked" s) out))
            ((member s implemented :test #'string=)
             (push (format nil "~A is in *QT3-MISC-SETS* but its XPath route is implemented — remove it" s) out))
            ((member s unjudged :test #'string=)
             (push (format nil "~A is in *QT3-MISC-SETS* and *QT3-XPATH-ROUTE-UNJUDGED*" s) out))))
    (dolist (s (remove-duplicates
                (set-difference (set-difference (set-difference booked implemented :test #'string=)
                                                unjudged :test #'string=)
                                misc :test #'string=)
                :test #'string=))
      (push (format nil "~A is booked, not implemented, not in *QT3-XPATH-ROUTE-UNJUDGED* or *QT3-MISC-SETS*: its XPath route is judged by nothing, and nothing says why" s)
            out))
    (nreverse out)))

(defun run-qt3-misc-band (&key verbose (sets *qt3-misc-sets*)
                                (booked +qt3-misc-booked+) (yields +qt3-misc-yields+))
  "The gate's judgement of the MISCELLANEOUS band (DQ5, 2026-10-15): the XPath
   route of each of SETS (*QT3-MISC-SETS*), band off, every verdict recorded
   (*QT3-XPATH-OUTCOME-LOG*) and judged by QT3-MISC-VERDICT against BOOKED
   and YIELDS. Prints per set `qt3 misc set S: R run (floor F), pass P', a
   line for each red finding, and for each yield (always — a yield is a
   claim the gate is making). Red: a regression, a stale booking or yield, a
   case both booked and yielded, a set under its run floor. Returns (VALUES
   PASS FAIL SKIP): PASS the run cases whose outcome is what the tables say,
   FAIL the red findings, SKIP the cases the sets skipped (RUN-QT3-TEST-SET's
   fourth value, summed; a set that did not run counts none) — what their
   records itemise in the results stream (decision of 2026-11-27, internal record of 2026-11-28: 137 at
   its base, uncounted until then)."
  (let ((cell (list nil)) (fail 0) (skipped 0))
    (let ((*qt3-run-xquery-band* nil)
          (*qt3-xpath-outcome-log* cell))
      (dolist (entry sets)
        (handler-case (incf skipped (nth-value 3 (run-qt3-test-set (car entry) :verbose verbose)))
          (error (e)
            (incf fail)
            (format t "~&  qt3 misc: ~A did not run: ~A~%" (car entry) e)))))
    (let* ((outcomes (reverse (car cell)))
           (findings (qt3-misc-verdict outcomes :booked booked :yields yields))
           (red (remove-if-not (lambda (f) (member (first f) '(:regression :booked-stale :yield-stale :double)))
                               findings))
           (run-cases (remove-if-not (lambda (o) (member (third o) '(:pass :fail))) outcomes)))
      (dolist (entry sets)
        (destructuring-bind (set . floor) entry
          (let ((run (count set run-cases :key #'first :test #'string=)))
            (format t "~&  qt3 misc set ~A: ~D run (floor ~D), pass ~D~%" set run floor
                    (count-if (lambda (o) (and (string= (first o) set) (eq (third o) :pass))) outcomes))
            (cond ((< run floor)
                   (incf fail)
                   (format t "~&    BELOW FLOOR ~A: ~D run, floor ~D (a case stopped being evaluated)~%"
                           set run floor))
                  ((> run floor)
                   (format t "~&    ~A: ~D run over floor ~D — tighten *QT3-MISC-SETS*~%" set run floor))))))
      (dolist (f findings)
        (destructuring-bind (kind set case detail) f
          (cond ((member f red)
                 (format t "~&    ~A ~A / ~A: ~A~%" kind set case detail))
                ((eq kind :yielded)
                 (format t "~&    yielded ~A / ~A: ~A~%" set case detail)))))
      (incf fail (length red))
      (values (count-if-not (lambda (o)
                              (find-if (lambda (f) (and (string= (second f) (first o))
                                                        (string= (third f) (second o))))
                                       red))
                            run-cases)
              fail
              skipped))))

(defun run-qt3-xquery-survey (&key (sets *qt3-implemented-sets*) (verbose nil))
  "Measure the XQuery band across SETS with the gate OFF, and print
   the clean ones as a ready-to-paste `*qt3-xquery-band-sets*`.

   The ratchet has to be regenerated by measurement or it rots: a set
   admitted by hand is a claim, a set admitted by this function is an
   observation. Run it after any change that could move the band —
   translator clauses, evaluator fixes, a corpus refresh — and paste
   the result.

   Returns (values clean dirty), each a list of
   (set-file passes fails)."
  (let ((*qt3-run-xquery-band* t)
        (clean '()) (dirty '()))
    (dolist (file sets)
      (let ((*qt3-xquery-tally* (list :tally)))
        (handler-case
            (let ((*standard-output* (if verbose *standard-output*
                                         (make-broadcast-stream))))
              (run-qt3-test-set file :verbose nil))
          (error (c) (format t "  !! ~a: ~a~%" file c)))
        (let* ((tally (cdr *qt3-xquery-tally*))
               (passes (or (getf tally :pass) 0))
               (fails (or (getf tally :fail) 0)))
          (cond ((and (zerop passes) (zerop fails)) nil) ; no band here
                ((zerop fails) (push (list file passes fails) clean))
                (t (push (list file passes fails) dirty))))))
    (setf clean (sort clean #'string< :key #'first)
          dirty (sort dirty #'> :key #'third))
    (format t "~%=== XQuery band survey ===~%")
    (format t "CLEAN ~d sets / ~d cases~%DIRTY ~d sets (~d pass, ~d fail)~%"
            (length clean) (reduce #'+ clean :key #'second :initial-value 0)
            (length dirty) (reduce #'+ dirty :key #'second :initial-value 0)
            (reduce #'+ dirty :key #'third :initial-value 0))
    (format t "~%(defparameter *qt3-xquery-band-sets*~%  '(~%")
    (dolist (c clean) (format t "    ~s ; ~d~%" (first c) (second c)))
    (format t "    ))~%~%Backlog (band failures, largest first):~%")
    (dolist (d dirty) (format t "  ~a  pass ~d fail ~d~%" (first d) (second d) (third d)))
    (values clean dirty)))

(defvar *qt3-consing* '()
  "Set file → bytes consed by its most recent run in this image, most
   recent first, pushed by RUN-QT3-ALL-IMPLEMENTED. Read by
   test/consing-ceilings.lisp, so the consing suite adds no corpus
   pass of its own.")

(defvar *qt3-ir-shape-consing* '()
  "Set file → bytes its IR shape recording consed (*QT3-IR-SHAPE-BYTES*)
   in its most recent run in this image, most recent first, pushed by
   RUN-QT3-ALL-IMPLEMENTED beside *QT3-CONSING*, whose figure leaves them
   out (internal record of 2026-11-10): what a set's figure would carry with the recording
   in, set + this, is kept, so the exclusion can be read back.")

(defvar *qt3-skips* '()
  "Set file → cases SKIPPED by its most recent run in this image, most
   recent first, pushed by RUN-QT3-ALL-IMPLEMENTED beside *QT3-CONSING*.
   Read by test/skip-ceilings.lisp: a case that stops being evaluable
   moves from pass to skip with fail unchanged, which no fail count sees
   (2026-10-09, XSLT 3.0 validation-1601… under the static phase).")

(defun qt3-warm-unicode-tables ()
  "Read the Unicode table sets the QT3 sets ask for (TEXT::UNICODE-DATABASE,
   each read once and kept): the default (15.1.0 until internal record of 2026-12-08 slice 3,
   2,918,272 B, charged to prod/ContextItemDecl.xml in a QT3-only image),
   and 5.2.0, 6.0.0 and 6.2.0, which fn/normalize-unicode.xml's cases name
   (8,148,512 B). internal record of 2026-11-11 S1, the Apple M5 Max machine. Each of the three where its pack is
   installed: where it is not, those cases are not applicable and never
   read it (internal record of 2026-12-08 slice 3)."
  (cl-xml-vocabularies/text::unicode-database)
  (dolist (version '("5.2.0" "6.0.0" "6.2.0"))
    (handler-case (cl-xml-vocabularies/text::unicode-database version)
      (cl-xml-vocabularies/text:unicode-pack-absent () nil))))

(defun qt3-warm-rbnf-locales ()
  "Read the CLDR rbnf locales fn/format-integer.xml's spelled-out cases ask
   for (FN::RBNF-RULE-SETS, each file read and parsed once and kept): en,
   de, fr, it, 2,840,592 B charged to that set in a QT3-only image, enough
   to put it over its row (internal record of 2026-11-11 S1)."
  (dolist (locale '("en" "de" "fr" "it"))
    (cl-xml-vocabularies/fn::rbnf-rule-sets locale)))

(defun qt3-warm-schema-constructors ()
  "Walk and finalise one small schema, in a scope of its own, so the schema
   finaliser's MAKE-INSTANCE sites each compile their PCL optimized
   constructor (SB-PCL::INSTALL-OPTIMIZED-CONSTRUCTOR, 0.5-1.0 MB each, at a
   site's first call): list and union types and restrictions of each
   (prod/ContextItemDecl.xml, 3,253,248 B in a QT3-only image), an attribute
   group with an attribute use and a wildcard, a named group's particles,
   an any wildcard (fn/nilled.xml, 4,451,248 B), a global element reached by
   ref (prod/OrderByClause.xml), an attribute declaration
   (misc/CombinedErrorCodes.xml). internal record of 2026-11-11 S1. Each construct is here for
   a site; the schema means nothing else."
  (let ((xsd:*vocabulary-scope* (xsd:make-vocabulary-scope)))
    (xsd:walk-xsd-element
     (nav:document-element
      (nav:parse-xml
       "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema'
                   xmlns:w='urn:cl-xml-vocabularies:qt3-warm'
                   targetNamespace='urn:cl-xml-vocabularies:qt3-warm'
                   elementFormDefault='qualified'>
         <xs:simpleType name='l'><xs:list itemType='xs:integer'/></xs:simpleType>
         <xs:simpleType name='u'><xs:union memberTypes='xs:integer w:l'/></xs:simpleType>
         <xs:simpleType name='lr'><xs:restriction base='w:l'><xs:maxLength value='3'/></xs:restriction></xs:simpleType>
         <xs:simpleType name='ur'><xs:restriction base='w:u'><xs:enumeration value='1'/></xs:restriction></xs:simpleType>
         <xs:attributeGroup name='ag'>
           <xs:attribute name='a' type='w:u'/>
           <xs:anyAttribute namespace='##other' processContents='lax'/>
         </xs:attributeGroup>
         <xs:group name='g'><xs:sequence>
           <xs:element name='c' type='xs:string' nillable='true'/>
           <xs:any namespace='##other' processContents='lax' minOccurs='0'/>
         </xs:sequence></xs:group>
         <xs:attribute name='t' type='xs:string'/>
         <xs:element name='e'><xs:complexType>
           <xs:group ref='w:g'/><xs:attributeGroup ref='w:ag'/><xs:attribute ref='w:t'/>
         </xs:complexType></xs:element>
         <xs:element name='r'><xs:complexType>
           <xs:sequence>
             <xs:element ref='w:e'/>
             <xs:element name='v'><xs:simpleType><xs:list><xs:simpleType>
               <xs:union memberTypes='xs:integer'>
                 <xs:simpleType><xs:restriction base='xs:string'/></xs:simpleType>
               </xs:union>
             </xs:simpleType></xs:list></xs:simpleType></xs:element>
           </xs:sequence>
           <xs:anyAttribute processContents='skip'/>
         </xs:complexType></xs:element>
       </xs:schema>")))))

(defun qt3-warm-sink-dispatch ()
  "Send the node-construction sink's events into a constructor's builder
   (XQ::BUILD-DETACHED, as an XQuery constructor does) — start element,
   attribute, comment, and copies of parsed and constructed nodes — so the
   sink's generic functions compile their discriminating functions
   (SB-PCL::INITIAL-DFUN at a generic function's first call):
   NAV:%SINK-ATTRIBUTE and NAV:%SINK-COPY, 2,852,208 B charged to
   prod/CompCommentConstructor.xml in a QT3-only image, enough to put it
   over its row; NAV:%SINK-START-ELEMENT, fn/namespace-uri-from-QName.xml's
   1.3 MB. internal record of 2026-11-11 S1."
  (let* ((parsed (nav:document-element (nav:parse-xml "<a b='c'><!--d--><e f='g'/></a>")))
         (made (xq::build-detached
                (lambda ()
                  (nav:sink-start-element "" "a" nil)
                  (nav:sink-attribute "" "b" nil "c")
                  (nav:sink-comment "d")
                  (nav:sink-end-element)))))
    (xq::build-detached
     (lambda ()
       (nav:sink-start-element "" "x" nil)
       (nav:sink-attribute "" "y" nil "z")
       (dolist (node (append (nav:attributes parsed) (nav:child-nodes parsed) (list parsed made)
                             (nav:attributes made) (nav:child-nodes made)))
         (nav:sink-copy node))
       (nav:sink-end-element)))))

(defun qt3-warm-regex-dispatch ()
  "Build heddle's \\w and \\d charsets under the default Unicode tables
   (TEXT::SEAM-CHARSET, each a walk of the code space, kept), negated and
   not — fn/matches.re.xml's 192,416 B in a QT3-only image — and replace
   through a compiled pattern, so HEDDLE:XPATH-REGEX-REPLACE-ALL compiles
   its discriminating function (app/FunctxFn.xml's 0.8 MB). internal record of 2026-11-11 S1."
  (let ((db (cl-xml-vocabularies/text::unicode-database)))
    (dolist (negated '(nil t))
      (cl-xml-vocabularies/text::seam-charset db :shorthand :w negated)
      (cl-xml-vocabularies/text::seam-charset db :shorthand :d negated)))
  (heddle:xpath-regex-replace-all (cl-xml-vocabularies/fn::compile-pattern "b" "") "abc" "x"))

(defun qt3-warm-sequence-dispatch ()
  "Call the sequence protocol's generic functions on a range and a list, so
   each compiles its discriminating function (SB-PCL::INITIAL-DFUN at its
   first call): SEQ:SUBSEQUENCE* and SEQ:REMOVE* (op/to.xml, 2,142,032 B in
   a QT3-only image), SEQ:HEAD (op/intersect.xml), SEQ:FILTER
   (fn/filter.xml), SEQ:FOLD-LEFT (op/except.xml). internal record of 2026-11-11 S1."
  (dolist (s (list (seq::make-xpath-range :start 1 :end 3) (list 1 2 3)))
    (seq:subsequence* s 2 1)
    (seq:head s)
    (seq:fold-left #'+ s 0)
    (seq:filter #'oddp s))
  (seq:remove* (list 1 2 3) 1))

(defun qt3-warm-uri-dispatch ()
  "Resolve, merge and parse URIs as the engine does, so PURI's constructors
   and generic functions and the RFC 3986 split's regex scan compile once
   (PCL optimized constructors and discriminating functions at their first
   call): fn:resolve-uri's split (FN::%URI-COMPONENTS, HEDDLE:XPATH-REGEX-SCAN)
   and PURI:URI (fn/collection.xml, 2,826,464 B in a QT3-only image),
   PURI:MERGE-URIS (fn/substring-before.xml, 1.7 MB), PURI:URN
   (fn/resolve-uri.xml, 1.3 MB), and NAV:ENTITY-BASE-URI (app/FunctxFn.xml,
   0.7 MB). internal record of 2026-11-11 S1."
  (fn:|resolve-uri| "b?q#f" "http://example.org/a/")
  (puri:merge-uris "b" "http://example.org/a")
  (puri:parse-uri "urn:example:a")
  (nav:entity-base-uri (nav:document-element (nav:parse-xml "<a/>"))))

(defun qt3-warm-one-time-state ()
  "Do the image's one-time initialisations BEFORE any set is measured, so
   each set's consing (*QT3-CONSING*, test/consing-ceilings.lisp) is the
   set's own and not a charge on whichever set happens to run first.
   Measured 2026-10-08 by allocation profiling, a QT3 set cold vs warm in a
   fresh image (fn/contains 54.6 → 5.4 MB, fn/replace 58.5 → 5.0,
   fn/subsequence 57.4 → 7.1, fn/filter 51.2 → 3.8, AxisStep.preceding
   54.9 → 5.4):
   - ENSURE-CATALOG-ENVIRONMENTS, the harness's own: the catalogue's shared
     environments, their source documents and schemas parsed and walked
     once (~38 MB) by the first set that resolves an environment;
   - COLLATION:ENSURE-COLLATION-LOADED, the engine's: every UCA block
     loaded on the first collation-sensitive call (~10 MB; fn/contains);
   - the first XEVAL::FN-SEQ-TYPE-IR expansion, the engine's: F&O 4.0's
     built-in record types (BUILTIN-RECORD-ENTRIES) built for whatever type
     is asked first, 8,382,480 B once an image (internal record of 2026-11-10 S1, ad35c5ef),
     charged in a QT3-only image to fn/local-name-from-QName.xml (13.1 MB
     against 4.2 in gate order, where an earlier suite pays it; internal record of 2026-11-10,
     David's decision of 2026-11-10). Its memo keeps the one type asked;
   - and the next charges (internal record of 2026-11-11, David's decision of 2026-11-11), each by the
     mechanism that builds it once, measured on the Apple M5 Max machine as a set's QT3-only
     figure less its gate-order one: Unicode table sets and CLDR rbnf
     locales read once (QT3-WARM-UNICODE-TABLES, QT3-WARM-RBNF-LOCALES:
     fn/normalize-unicode +8.1 MB, prod/ContextItemDecl, fn/format-integer
     over its row), and SBCL's PCL compiling a MAKE-INSTANCE site's
     optimized constructor or a generic function's discriminating function
     at its first call, 0.5-1.4 MB each (QT3-WARM-SCHEMA-CONSTRUCTORS,
     -SINK-DISPATCH, -REGEX-DISPATCH, -SEQUENCE-DISPATCH, -URI-DISPATCH:
     fn/nilled, prod/CompCommentConstructor over its row, fn/collection,
     op/to and eleven smaller). Each touches its mechanism; none runs a
     set. Left as they were (internal record of 2026-11-11 S2): a PCL cache miss under
     fn:deep-equal (prod/GroupByClause, its size varying between images)
     and three charges under 1 MB (FN::DECIMAL-FORMATS-OF,
     HEDDLE::COMPILE-AST-EXTENSION, fn/doc).
   All are idempotent; calling them here only moves the charge."
  (ensure-catalog-environments)
  (cl-xml-vocabularies/collation:ensure-collation-loaded)
  (xeval::fn-seq-type-ir "item()*")
  (qt3-warm-unicode-tables)
  (qt3-warm-rbnf-locales)
  (qt3-warm-schema-constructors)
  (qt3-warm-sink-dispatch)
  (qt3-warm-regex-dispatch)
  (qt3-warm-sequence-dispatch)
  (qt3-warm-uri-dispatch))

(defun run-qt3-all-implemented (&key (verbose nil))
  "Run the gate set (*qt3-implemented-sets*). Same totals contract
   as always: (values run pass fail skip)."
  (format t "~%========================================~%")
  (format t "  QT3 Test Suite — Implemented Functions~%")
  (format t "========================================~%")
  ;; one-time initialisations first, so no set's consing pays for them
  (qt3-warm-one-time-state)
  (let ((total-run 0) (total-pass 0) (total-fail 0) (total-skip 0))
    (dolist (file *qt3-implemented-sets*)
      (multiple-value-bind (run pass fail skip elapsed)
          (let ((start (get-internal-real-time))
                (recorded *qt3-ir-shape-bytes*)
                (before (bytes-consed-exactly)))
            (multiple-value-call #'values
              (multiple-value-prog1 (run-qt3-test-set file :verbose verbose)
                ;; Bytes consed per set, for the consing ceilings
                ;; (test/consing-ceilings.lisp) — same pass, no rerun.
                ;; Exact, not by closed region (BYTES-CONSED-EXACTLY).
                ;; Less the harness's IR shape recording, read exactly
                ;; around it (*QT3-IR-SHAPE-BYTES*, internal record of 2026-11-10).
                (let ((consed (- (bytes-consed-exactly) before))
                      (recording (- *qt3-ir-shape-bytes* recorded)))
                  (push (cons file recording) *qt3-ir-shape-consing*)
                  (push (cons file (- consed recording)) *qt3-consing*)))
              (/ (float (- (get-internal-real-time) start))
                 internal-time-units-per-second)))
        ;; Cases skipped per set, for the skip ceilings
        ;; (test/skip-ceilings.lisp) — same pass, no rerun.
        (push (cons file skip) *qt3-skips*)
        ;; The per-set second is here so the gate's cost can be
        ;; located rather than guessed at. Cost telemetry was absent
        ;; for the whole life of this gate, and its first absence cost
        ;; a wrong optimisation aimed at 2% of a mismeasured set.
        (format t "  ~A: ~D run, ~D pass, ~D fail, ~D skip  [~,1F s]~%"
                file run pass fail skip elapsed)
        (incf total-run run) (incf total-pass pass)
        (incf total-fail fail) (incf total-skip skip)))
    (format t "~%TOTAL: ~D run, ~D passed, ~D failed, ~D skipped~%"
            total-run total-pass total-fail total-skip)
    (values total-run total-pass total-fail total-skip)))

(defun run-qt3-ratchet-report (&key (verbose nil))
  "Run *QT3-IMPLEMENTED-SETS* ONCE, binding BOTH
   `*qt3-expected-error-log*` and `*qt3-code-mismatch-log*`, so a
   single ~12,000-case corpus pass reports the ordinary gate totals
   AND both ledgers' health — not three passes for three questions.
   (Named `run-qt3-ratchet-report`, not
   `run-qt3-expected-error-ratchet-report`, since task_b55fa495 added
   a second ledger to the same pass; the old name would have kept
   describing only half of what it returns.)

   Returns (VALUES run pass fail skip
                    ee-undeclared ee-stale
                    cm-undeclared cm-stale
                    at-undeclared at-stale
                    as-undeclared as-stale):

     AS-UNDECLARED / AS-STALE — `*qt3-known-assert-failures*` (a plain
       `assert' evaluated false): the fourth ledger, the same shape,
       added 2026-10-08 when `assert' stopped being an unsupported
       skip; returned last so the first ten values are unchanged.

     EE-UNDECLARED / EE-STALE — `*qt3-known-expected-error-skips*`
       (expected an error, got a VALUE): UNDECLARED is (set case)
       pairs this run hit the :expected-error branch for but which
       are NOT declared — these already show up as ordinary :FAIL in
       PASS/FAIL above (`qt3-expected-error-outcome`), grouped here
       for a worklist. STALE is declared entries this run never
       reached — the case now refuses correctly, was renamed, or the
       corpus changed; remove these or the ledger claims coverage it
       no longer has.

     CM-UNDECLARED / CM-STALE — `*qt3-known-code-mismatch-skips*`
       (expected error X, RAISED error Y): same shape, one level
       down the raise path. UNDECLARED entries already show up as
       ordinary :FAIL (`qt3-raise-path-outcome`); STALE entries are
       cases that now raise the expected code and should be removed.

     AT-UNDECLARED / AT-STALE — `*qt3-known-assert-type-failures*`
       (the asserted SequenceType does not hold): same shape again.
       UNDECLARED entries are already hard :FAILs
       (`qt3-assert-type-outcome`); STALE entries are cases whose type
       identity has started surviving the function that produces it,
       and should be removed. Added 2026-08-26 — the ledger shipped
       one-way the day before, which its own docstring said plainly
       rather than implying the guarantee it did not yet have.

   All three STALE checks are also the inertness tripwire for their
   ledger — see the `qt3-expected-error-ledger` /
   `qt3-code-mismatch-ledger` suite comments in
   tools/verify-everything.lisp for why, and
   [[feedback_falsify_the_guard]] for how that was verified rather
   than assumed."
  (let* ((ee-cell (list nil))
         (cm-cell (list nil))
         (at-cell (list nil))
         (as-cell (list nil))
         (*qt3-expected-error-log* ee-cell)
         (*qt3-code-mismatch-log* cm-cell)
         (*qt3-assert-type-log* at-cell)
         (*qt3-assert-log* as-cell))
    (setf *qt3-exhausted-cases* '())
    (multiple-value-bind (run pass fail skip)
        (multiple-value-prog1 (run-qt3-all-implemented :verbose verbose)
          ;; the outcome class of its own: named here, every run, and
          ;; already counted in FAIL
          (format t "~&QT3 EXHAUSTED: ~d case(s), scored :fail~{~%  ~{~a | ~a | ~a~}~}~%"
                  (length *qt3-exhausted-cases*) (reverse *qt3-exhausted-cases*)))
      (flet ((seen-pairs (cell) (remove-duplicates
                                  (mapcar (lambda (e) (list (getf e :set) (getf e :case))) (car cell))
                                  :test #'equal))
             (declared-pairs (ledger) (mapcar (lambda (e) (list (first e) (second e))) ledger)))
        (let* ((ee-seen (seen-pairs ee-cell))
               (ee-declared (declared-pairs *qt3-known-expected-error-skips*))
               (ee-undeclared (set-difference ee-seen ee-declared :test #'equal))
               (ee-stale (set-difference ee-declared ee-seen :test #'equal))
               ;; the code-mismatch ledger by (SET CASE EXPECTED RAISED): an
               ;; entry whose raise moved is stale, its case undeclared
               ;; (internal record of 2026-11-29, decision of 2026-11-29)
               (cm-seen (remove-duplicates
                         (mapcar (lambda (e) (list (getf e :set) (getf e :case)
                                                   (format nil "~{~a~^,~}" (getf e :expected))
                                                   (getf e :raised)))
                                 (car cm-cell))
                         :test #'equal))
               (cm-declared (mapcar (lambda (e) (subseq e 0 4)) *qt3-known-code-mismatch-skips*))
               (cm-undeclared (set-difference cm-seen cm-declared :test #'equal))
               (cm-stale (set-difference cm-declared cm-seen :test #'equal))
               (at-seen (seen-pairs at-cell))
               (at-declared (declared-pairs *qt3-known-assert-type-failures*))
               (at-undeclared (set-difference at-seen at-declared :test #'equal))
               (at-stale (set-difference at-declared at-seen :test #'equal))
               (as-seen (seen-pairs as-cell))
               (as-declared (declared-pairs *qt3-known-assert-failures*)))
          ;; the fourth ledger's pair comes last, so a caller binding the
          ;; first ten values is unchanged
          (values run pass fail skip ee-undeclared ee-stale cm-undeclared cm-stale
                  at-undeclared at-stale
                  (set-difference as-seen as-declared :test #'equal)
                  (set-difference as-declared as-seen :test #'equal)))))))

(defun qt3-catalog-sets (subdir)
  "All test-set files under SUBDIR of the QT3 catalog, as
   \"subdir/file.xml\" strings, sorted."
  (sort (mapcar (lambda (p)
                  (format nil "~a/~a.~a" subdir
                          (pathname-name p) (pathname-type p)))
                (directory (merge-pathnames
                             (format nil "~a/*.xml" subdir)
                             *qt3-base-path*)))
        #'string<))

(defun run-qt3-survey (&key (families '("fn" "math" "op" "prod" "map"
                                         "array" "misc" "xs" "app"))
                            (include-gated nil) (verbose nil))
  "Measure the QT3 frontier: run every catalog set in FAMILIES that
   is NOT already in the gate (*qt3-implemented-sets*), unless
   INCLUDE-GATED. Reports per-family rollups and returns
   (values results clean) where RESULTS is a list of
   (file run pass fail skip) and CLEAN lists the zero-fail sets
   with at least one run test — the promotion candidates for the
   gate ratchet. A set whose CATALOG FILE errors outright is
   recorded as (file 0 0 1 0) so harness gaps read as failures,
   not silence.

   ▶ CLEAN got STRICTER on 2026-08-25 and surveys are now noisier —
   TWICE, for the same reason, and the second time is easy to forget
   because it lands on cases that currently read as ordinary passes.
   BOTH ledgers are measured over the GATE sets only, so for any set
   NOT yet in the gate every entry in either is undeclared:

     - `*qt3-known-expected-error-skips*` — every `expected an error,
       got a value` case surveys as a FAIL rather than a skip.
     - `*qt3-known-code-mismatch-skips*` — every `expected error X,
       raised error Y` case surveys as a FAIL rather than a PASS.
       Sets can therefore drop out of CLEAN having previously looked
       perfectly green, since a code mismatch was invisible before
       task_b55fa495 rather than merely miscounted.

   A set carrying missing refusals or wrong-code refusals no longer
   reads as a promotion candidate. That is the point: promotion used
   to hide both until after the set joined the gate, at which point
   they became somebody else's red. Admission to
   `*qt3-implemented-sets*` and to `*qt3-xquery-band-sets*` now means
   what it says. Promoting a set means measuring its entries into the
   relevant ledger first, exactly as the gate sets were."
  (let ((results nil))
    (dolist (family families)
      (let ((fam-run 0) (fam-pass 0) (fam-fail 0) (fam-skip 0) (fam-sets 0))
        (dolist (file (qt3-catalog-sets family))
          (unless (and (not include-gated)
                       (member file *qt3-implemented-sets* :test #'string=))
            (incf fam-sets)
            (multiple-value-bind (run pass fail skip)
                (handler-case (run-qt3-test-set file :verbose verbose)
                  (error (c)
                    (format t "  !! ~a: set-level error: ~a~%" file c)
                    (values 0 0 1 0)))
              (push (list file run pass fail skip) results)
              (incf fam-run run) (incf fam-pass pass)
              (incf fam-fail fail) (incf fam-skip skip))))
        (when (plusp fam-sets)
          (format t "~%SURVEY ~a: ~d sets, ~d run, ~d pass, ~d fail, ~d skip~%"
                  family fam-sets fam-run fam-pass fam-fail fam-skip))))
    (let ((clean (loop for (file run pass fail skip) in results
                       when (and (zerop fail) (plusp run))
                         collect file)))
      ;; Print the NAMES, not just the count. Measured 2026-09-01: a
      ;; survey run under `> log 2>&1` left the promotion-candidate
      ;; list existing only in a return value nobody captured — the
      ;; same "measurement in someone's /tmp" failure this function's
      ;; docstring exists to prevent. Per-set rows too, for the same
      ;; reason: fail counts per set were otherwise unrecoverable from
      ;; the log.
      (format t "~%SURVEY SETS (file run pass fail skip):~%")
      (loop for (file run pass fail skip) in (reverse results)
            do (format t "  ~a ~d ~d ~d ~d~%" file run pass fail skip))
      (format t "~%SURVEY CLEAN (promotion candidates): ~d sets~{~%  ~a~}~%"
              (length clean) clean)
      (values (nreverse results) clean))))
