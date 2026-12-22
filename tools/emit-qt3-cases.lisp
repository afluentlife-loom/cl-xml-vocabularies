;;;; tools/emit-qt3-cases.lisp — export QT3 cases as IR + expectation.
;;;;
;;;; WHY THIS SHAPE
;;;;
;;;; QT3 test cases are XPath expressions in TEXT. The Swift side has
;;;; no parser — it has an IR and an evaluator. So "run Swift against
;;;; QT3" cannot mean handing it expression text.
;;;;
;;;; What it can mean, and what this does: the CL engine acts as the
;;;; FRONT END. Each case's expression is parsed here into IR, and the
;;;; IR is emitted as JSON along with a simplified expectation. Swift
;;;; decodes the IR, evaluates, and checks the expectation itself.
;;;;
;;;; That is worth more than a convenience. The whole generate-don't-
;;;; port thesis rests on the claim that the IR crosses cleanly; this
;;;; is that claim under test against several thousand real cases
;;;; rather than against the dozen hand-written ones. An IR form that
;;;; does not survive the crossing shows up as a decode failure with a
;;;; name attached.
;;;;
;;;; WHAT IS EXPORTED (version 2, plan-0014 S2, 2026-10-26)
;;;;
;;;; THE UNIVERSE, not a hand list: every QT3 case the CL engine passes
;;;; on the XPath route and that needs no schema (EXPORT-CASES). Version
;;;; 1 exported a hand-picked list of sets and left out every case with
;;;; an environment; it measured 3,979 of the 22,502. *SETS* is kept as a
;;;; named quick subset (EXPORT-SETS), under the same rules.
;;;;
;;;; With each case, its ENVIRONMENT (sources, params, namespaces,
;;;; resources, collections, decimal formats, collations, static base
;;;; URI), the files it reads as bytes, and IR whose names are RESOLVED
;;;; in the case's static context, so a consumer needs no namespace
;;;; table to read one. A case the export cannot express is written with
;;;; its reason ("unsupported"), never left out, so the denominator a
;;;; consumer counts against is the universe and not what translated.
;;;;
;;;; VERSION 3 (internal record of 2026-10-28, 2026-10-28; internal record of 2026-10-27's Q1-Q5) adds to a
;;;; case its "dependencies" (the xml-version and unicode-version the CL
;;;; driver chose) and its "reads" (what each literal URI it passes to a
;;;; reading function names: a file, a directory's files, or none), with
;;;; those files among the documents. In both 2 and 3 now: a string-value
;;;; expectation's "normalize-space": true; element(p:n)'s name as "name";
;;;; a double literal past the range as xs:double("INF"). EXPORT-CASES
;;;; :VERSION 2 writes the version-2 shape for a reader that knows no
;;;; more (+FORMAT-VERSION+ says why).
;;;;
;;;; VERSION 4 (internal record of 2026-10-28, 2026-10-28; the ports' front ends) is
;;;; ADDITIVE: EXPORT-ALL writes the three XPath files exactly as version 3
;;;; did, labelled 3, and beside them qt3-xquery-cases.json, the cases the
;;;; CL engine passes in its XQuery band with the XQuery READER's IR, and
;;;; the grammar that reader reads, as data (tools/emit-xquery-grammar.lisp).
;;;; A version-3 reader refuses any other version at the header, so the
;;;; XQuery rows are a file of their own (+EXPORT-VERSION+).
;;;;
;;;; THE CASE'S STATIC CONTEXT (internal record of 2026-11-14, David's decisions of 2026-11-09, 2026-11-09;
;;;; version 3 kept, the members added to rows that need them): the
;;;; dependencies carry the default language the driver binds (the case's
;;;; or its set's), and a case of an XQuery-only set carries the prefixes
;;;; its XPath route binds beyond the environment's ("static-namespaces"),
;;;; so a port reading the TEXT reads it in the context the IR was
;;;; resolved in (APPLIED-DEPENDENCIES-JSON, ROUTE-NAMESPACES-JSON).
;;;;
;;;; Usage (a cold pinned sbcl; writes the three files the Swift harness
;;;; reads):
;;;;   sbcl --non-interactive \
;;;;        --eval '(load "tools/emit-qt3-cases.lisp")' \
;;;;        --eval '(cl-xml-vocabularies/qt3-export:export-all "…/Tests/XPathTests/Resources/")'

(unless (find-package "CL-XML-VOCABULARIES/EVAL")
  (asdf:load-system "cl-xml-vocabularies/impl"))
(unless (find-package "CL-XML-VOCABULARIES/TEST")
  (asdf:load-system "cl-xml-vocabularies/test"))

(defpackage #:cl-xml-vocabularies/qt3-export
  (:nicknames #:qt3-export)
  (:use #:cl)
  (:local-nicknames (#:qt #:cl-xml-vocabularies/test))
  (:export #:export-sets #:export-cases #:export-all #:universe-verdicts
           #:export-xquery-cases #:xquery-verdicts
           #:export-qt4-oracle #:export-qt4-universe #:emit-generated-tables
           #:export-catalogue-cases
           #:*sets* #:*regex-sets* #:*output-file*))

(in-package #:cl-xml-vocabularies/qt3-export)

(defparameter *sets*
  '("fn/upper-case" "fn/lower-case" "fn/concat" "fn/string-length"
    "fn/normalize-space" "fn/contains" "fn/starts-with" "fn/ends-with"
    "fn/substring-before" "fn/substring-after" "fn/substring"
    "fn/count" "fn/empty" "fn/exists" "fn/reverse" "fn/head" "fn/tail"
    "fn/subsequence" "fn/abs" "fn/ceiling" "fn/floor" "fn/round"
    "fn/sum" "fn/number" "fn/boolean" "fn/not" "fn/true" "fn/false"
    ;; Date/time arithmetic and ordering — added once step 2 of the
    ;; family landed, so the new code is measured against the corpus
    ;; rather than only against its own unit tests.
    "op/add-dayTimeDuration-to-date" "op/add-dayTimeDuration-to-dateTime"
    "op/add-dayTimeDuration-to-time" "op/add-dayTimeDurations"
    "op/add-yearMonthDuration-to-date" "op/add-yearMonthDuration-to-dateTime"
    "op/add-yearMonthDurations"
    "op/subtract-dates" "op/subtract-dateTimes" "op/subtract-times"
    "op/subtract-dayTimeDurations" "op/subtract-yearMonthDurations"
    "op/multiply-dayTimeDuration" "op/multiply-yearMonthDuration"
    "op/divide-dayTimeDuration" "op/divide-yearMonthDuration"
    "op/divide-dayTimeDuration-by-dayTimeDuration"
    "op/divide-yearMonthDuration-by-yearMonthDuration"
    "op/date-equal" "op/date-less-than" "op/date-greater-than"
    "op/dateTime-equal" "op/dateTime-less-than" "op/dateTime-greater-than"
    "op/duration-equal"
    ;; instance-of, once sequence-type matching landed on the Swift
    ;; side — and once `*` parsed at all (see the grammar fix).
    "prod/InstanceofExpr" "op/numeric-equal"
    ;; Maps and arrays — 11 + 18 sets, ~429 cases, and zero coverage
    ;; until the Swift side had the item kinds.
    "map/size" "map/get" "map/contains" "map/keys" "map/put" "map/remove"
    "map/entry" "map/merge"
    "array/size" "array/get" "array/put" "array/append" "array/head"
    "array/tail" "array/reverse" "array/subarray" "array/remove"
    "array/insert-before" "array/flatten" "array/join")
  "Test sets to export — chosen as the ones whose functions the Swift
   library actually implements. Naming them explicitly (rather than
   filtering by what passes) keeps the denominator honest.")

(defparameter *output-file*
  (merge-pathnames "swift-xml-vocabularies/Tests/XPathTests/Resources/qt3-cases.json"
                   (asdf:system-source-directory "cl-xml-vocabularies")))

(defparameter +format-version+ 3
  "The version of the JSON this writes by default. 1 was a bare array of
   cases with no environments; 2 (plan-0014 S2, 2026-10-26) is an object —
   {format, version, subset, corpus, documents, environments, cases} —
   whose IR carries RESOLVED names (a prefix arrives with its URI, a
   variable as `local' or `Q{uri}local') and whose cases name an
   environment. A reader that sees no version is reading 1.
   3 (internal record of 2026-10-28, 2026-10-28) is 2 with two more keys on a case,
   \"dependencies\" and \"reads\". A key added is not backward compatible
   for every version-2 reader: the Rust one decodes a case's keys as a
   closed set and refused the 65 cases that carried them (internal record of 2026-10-28 H4).
   EXPORT-CASES :VERSION 2 still writes version 2 for such a reader,
   without those two keys. What else internal record of 2026-10-28 changed crosses in both:
   \"normalize-space\" inside an expectation and \"name\" for
   element(p:n), which version-2 readers already tolerate, an infinite
   literal as an expression every reader evaluates, and more documents.")

(defvar *format-version* +format-version+
  "The version EXPORT-CASES is writing: 2 leaves out the keys version 3
   added to a case (CASE-JSON).")

(defvar *static-namespaces* nil
  "Prefix → URI for the case being exported: XPath's predeclared
   prefixes (DOM::+IMPLICIT-NAMESPACE-BINDINGS+), then the environment's
   <namespace> declarations and, in an XQuery-only set, XQuery's — the
   static context QT3-XPATH-ROUTE-NAMESPACES gives the case on the CL
   side. The CL IR keeps prefixes and resolves them at evaluation; the
   IR that crosses is resolved HERE, so a consumer needs no namespace
   table to read a name.")

(defvar *default-element-namespace* ""
  "The default element namespace of the case being exported: its
   environment's <namespace prefix=\"\">, else none
   (QT3-DEFAULT-ELEMENT-NAMESPACE). Applied to an unprefixed name test
   on an element axis and to an unprefixed element name in a kind
   test.")

(defparameter +virtual-root+ "file:///qt3tests/"
  "Where the exported corpus lives as far as a consumer can tell: every
   document, resource and default static base URI is this root plus the
   file's path under the QT3 corpus, so the JSON names no path of the
   machine it was made on.")

(defparameter +fn-uri+ "http://www.w3.org/2005/xpath-functions"
  "The default function namespace, which an unprefixed call resolves to.")

;;; ===================================================================
;;; IR → JSON
;;; ===================================================================
;;;
;;; A node is {"h": head, "a": [args]}; atoms are JSON scalars. Head
;;; names are the CL spellings, because the Swift side already keeps a
;;; table keyed by exactly those (IRCoverage) — so the bridge has one
;;; vocabulary, not two.

(defun json-escape (s)
  (with-output-to-string (out)
    (loop for ch across s
          do (case ch
               (#\" (write-string "\\\"" out))
               (#\\ (write-string "\\\\" out))
               (#\Newline (write-string "\\n" out))
               (#\Return (write-string "\\r" out))
               (#\Tab (write-string "\\t" out))
               ;; a lone surrogate code point (SBCL strings may hold one:
               ;; the corpus writes some as character references) has no
               ;; UTF-8 encoding, so it travels as its JSON escape
               (t (if (or (< (char-code ch) 32) (<= #xD800 (char-code ch) #xDFFF))
                      (format out "\\u~4,'0x" (char-code ch))
                      (write-char ch out)))))))

(defun json-string (s) (format nil "\"~a\"" (json-escape (princ-to-string s))))

(defun json-double (value)
  "A double as JSON. CL prints double-floats with the `d0` exponent
   marker (1.5d0), which is not JSON — binding the default float
   format drops it. NaN and the infinities have no JSON spelling at
   all, so those cases are refused rather than emitted as something a
   decoder would misread."
  (let ((d (float value 1d0)))
    (when (or (sb-ext:float-nan-p d) (sb-ext:float-infinity-p d))
      (error 'untranslatable :form value))
    (let ((*read-default-float-format* 'double-float))
      (format nil "~a" d))))

(defun rational->decimal-string (r &optional (max-digits 40))
  "An exact rational as a decimal string.

   XPath's `1.5` is an xs:decimal, and the CL parser represents it as
   the exact ratio 3/2 — so running it through a double loses the
   decimal-NESS, not just precision, and `1.5 instance of xs:decimal`
   comes out false on the far side. A decimal literal always has a
   terminating expansion (its denominator factors into 2s and 5s), so
   long division ends; MAX-DIGITS is a guard, not an expectation."
  (let* ((negative (minusp r))
         (r (abs r)))
    (multiple-value-bind (whole remainder) (truncate r)
      (if (zerop remainder)
          (format nil "~@[-~*~]~d" negative whole)
          (let ((digits (make-string-output-stream)))
            (loop repeat max-digits
                  until (zerop remainder)
                  do (setf remainder (* remainder 10))
                     (multiple-value-bind (digit rest) (truncate remainder)
                       (write-char (digit-char digit) digits)
                       (setf remainder rest)))
            (format nil "~@[-~*~]~d.~a" negative whole
                    (get-output-stream-string digits)))))))

(define-condition untranslatable (error)
  ((form :initarg :form :reader untranslatable-form)))

(defun prefix-uri (prefix)
  "The URI PREFIX names in *STATIC-NAMESPACES*: a string prefix looked up,
   a (:URI u) — the parser's form of Q{u}local — read as itself. NIL when
   the prefix is unbound."
  (cond ((and (consp prefix) (eq (first prefix) :uri)) (second prefix))
        ((stringp prefix) (cdr (assoc prefix *static-namespaces* :test #'string=)))))

(defun resolved-fields (prefix &optional (unprefixed ""))
  "The JSON fields `\"uri\":…' for a name written with PREFIX — UNPREFIXED
   when it has none — or `\"unbound\":true' when the prefix is bound
   nowhere, which is XPST0081 for the consumer to raise: the CL side
   raises it at evaluation, where the prefix is looked up."
  (if (or (null prefix) (equal prefix ""))
      (format nil "\"uri\":~a" (json-string unprefixed))
      (let ((uri (prefix-uri prefix)))
        (if uri
            (format nil "\"uri\":~a" (json-string uri))
            (format nil "\"unbound\":true,\"prefix\":~a" (json-string prefix))))))

(defun variable-name-json (name)
  "A variable's name as one JSON string, as the engine names variables:
   `local' in no namespace, `Q{uri}local' in one (QT3-PARAM-NAME's
   spelling, so a <param> and the reference that reads it agree). The
   parser interns an unprefixed name as a symbol of the no-namespace
   package and keeps a prefixed one LEXICAL (\"p:x\"), resolving it at
   evaluation; it is resolved here. An unbound prefix stays lexical —
   no binding can then match it, which is the consumer's XPST0008.

   A symbol's URI is EQNAME:NAME-URI's, the registered namespace of its
   package: the XQuery reader resolves `$fn:x' at parse, into the fn:
   vocabulary's package, whose NAME is com.afluentlife.fn and not the
   namespace (internal record of 2026-10-28 S1: 11 universe cases spell a variable so). The
   package name was written until internal record of 2026-10-28 S3; no XPath row met it."
  (json-string
   (cond ((and (symbolp name) name)
          (let ((uri (cl-xml-vocabularies/eqname:name-uri name)))
            (if (string= uri "")
                (symbol-name name)
                (format nil "Q{~a}~a" uri (symbol-name name)))))
         ((and (stringp name) (position #\: name))
          (let* ((colon (position #\: name))
                 (uri (prefix-uri (subseq name 0 colon))))
            (if uri (format nil "Q{~a}~a" uri (subseq name (1+ colon))) name)))
         ((stringp name) name)
         (t (error 'untranslatable :form name)))))

;; The name and node-test writers below recurse into IR->JSON.
(declaim (ftype function ir->json))

(defun qname-json (prefix local &optional (unprefixed ""))
  "{\"h\":\"qname\",\"a\":[prefix, local], \"uri\":…} — a name resolved
   (RESOLVED-FIELDS), the prefix kept for messages."
  (format nil "{\"h\":\"qname\",\"a\":[~a,~a],~a}"
          (json-string (if (stringp prefix) prefix ""))
          (json-string local) (resolved-fields prefix unprefixed)))

(defun kind-test-json (form)
  "(:KIND-TEST kind . rest) as {\"h\":\"kind-test\",\"a\":[{\"h\":kind}], …}:
   the kind first, as version 1 sent it, then what qualifies it —
   \"name\" (a qname node, or \"*\"), \"type\" (a qname node), \"nillable\",
   \"inner\" (document-node's element test) and \"target\" (a processing
   instruction's). The parser writes an element NAME as a one-element
   list — (\"b\") or ((:QNAME p l)) — which the generic walker read as a
   call to a function named b; this is why element(b) never crossed."
  (destructuring-bind (kind &rest rest) (rest form)
    (let ((fields '())
          (element-like (member kind '(:element :schema-element))))
      (dolist (part rest)
        (cond
          ((eq part '*) (push "\"name\":\"*\"" fields))
          ((eq part :nillable) (push "\"nillable\":true" fields))
          ((and (consp part) (eq (first part) :kind-test))
           (push (format nil "\"inner\":~a" (kind-test-json part)) fields))
          ;; p:local and Q{uri}local, bare in either place: the NAME when
          ;; it comes first, the TYPE after a name. The parser writes
          ;; element(p:n) as (:QNAME "p" "n") — not in a list, as it
          ;; writes element(n) — and this clause named every such part
          ;; "type" until internal record of 2026-10-28 S2 (internal record of 2026-10-27 Q3): element(j:map)
          ;; read as a type to a consumer that reads "type" as one, and
          ;; element(p:n, xs:string) carried "type" twice.
          ((and (consp part) (eq (first part) :qname))
           (push (format nil "~:[\"name\"~;\"type\"~]:~a"
                         (find-if (lambda (f) (eql 0 (search "\"name\"" f))) fields)
                         (qname-json (second part) (third part)))
                 fields))
          ((and (consp part) (eq (first part) :qname-uri))
           (push (format nil "~:[\"name\"~;\"type\"~]:~a"
                         (find-if (lambda (f) (eql 0 (search "\"name\"" f))) fields)
                         (ir->json part))
                 fields))
          ((and (consp part) (stringp (first part)) (null (rest part)))
           (push (format nil "\"name\":~a"
                         (qname-json nil (first part)
                                     (if element-like *default-element-namespace* "")))
                 fields))
          ((and (consp part) (consp (first part)) (eq (first (first part)) :qname))
           (push (format nil "\"name\":~a"
                         (qname-json (second (first part)) (third (first part))))
                 fields))
          ((stringp part) (push (format nil "\"target\":~a" (json-string part)) fields))
          (t (error 'untranslatable :form form))))
      (format nil "{\"h\":\"kind-test\",\"a\":[{\"h\":~a,\"a\":[]}]~{,~a~}}"
              (json-string (string-downcase (symbol-name kind)))
              (nreverse fields)))))

(defparameter +axes+
  '(:child :descendant :descendant-or-self :parent :ancestor :ancestor-or-self
    :following-sibling :preceding-sibling :following :preceding :self
    :attribute :namespace)
  "The heads that are axis steps, (AXIS node-test predicate…).")

(defun node-test-json (test axis)
  "An axis step's node TEST, resolved: an unprefixed name takes the
   default element namespace on an element axis and none on the
   attribute and namespace axes (\"name\" with its \"uri\"); a prefixed
   one its prefix's (\"qname\"); `p:*' is \"ns-wildcard\" with the
   prefix's URI — the parser spells it (:NAMESPACE p), the head the
   namespace AXIS also has, so it is told apart only here, by position."
  (cond
    ((stringp test)
     (format nil "{\"h\":\"name\",\"a\":[~a],\"uri\":~a}" (json-string test)
             (json-string (if (member axis '(:attribute :namespace)) "" *default-element-namespace*))))
    ((eq test '*) "{\"h\":\"wildcard\",\"a\":[]}")
    ((and (consp test) (eq (first test) :qname))
     (qname-json (second test) (third test)))
    ((and (consp test) (eq (first test) :namespace))
     (format nil "{\"h\":\"ns-wildcard\",\"a\":[~a],~a}"
             (json-string (second test)) (resolved-fields (second test))))
    ;; Q{uri}* — the parser's (:NAMESPACE-URI uri)
    ((and (consp test) (eq (first test) :namespace-uri))
     (format nil "{\"h\":\"ns-wildcard\",\"a\":[\"\"],\"uri\":~a}" (json-string (second test))))
    (t (ir->json test))))

(defun binding-json (ir)
  "The wire form of a binding IR, (:BINDING V E [OPTION VALUE]…): {\"h\":
   \"binding\",\"a\":[V,E]}, V sent as one resolved string
   (VARIABLE-NAME-JSON). A for binding over the members of arrays or the
   entries of maps, (:BINDING V E :OVER O [:VALUE V2] [:TYPE T]
   [:VALUE-TYPE T2]) (PARSER:FOR-BINDING-40), keeps what it is over beside
   \"a\": \"over\" (members, keys, values or entries), the key's \"value\"
   variable sent as V is, and each declared type. Until internal record of 2026-11-18
   (decision of 2026-11-18) the wire held V and E alone, so a port read `for member
   $m in E' as `for $m in E' (internal record of 2026-11-18's group O). Any other binding — a
   typed plain one among them — is written as before, byte for byte."
  (let ((opts (cdddr ir)))
    (if (getf opts :over)
        (format nil "{\"h\":\"binding\",\"a\":[~a,~a],\"over\":~a~@[,\"value\":~a~]~@[,\"type\":~a~]~@[,\"value-type\":~a~]}"
                (variable-name-json (second ir)) (ir->json (third ir))
                (json-string (string-downcase (symbol-name (getf opts :over))))
                (and (getf opts :value) (variable-name-json (getf opts :value)))
                (and (getf opts :type) (ir->json (getf opts :type)))
                (and (getf opts :value-type) (ir->json (getf opts :value-type))))
        (format nil "{\"h\":\"binding\",\"a\":[~a,~a]}"
                (variable-name-json (second ir)) (ir->json (third ir))))))

(defun ir->json (ir)
  "IR s-expression to JSON. Signals UNTRANSLATABLE on anything whose
   shape this bridge does not model — deliberately, so the case is
   reported as unexported rather than silently mangled."
  (cond
    ((null ir) "{\"h\":\"empty-sequence\",\"a\":[]}")
    ((eq ir t) "{\"h\":\"literal\",\"a\":[true]}")
    ;; A WRAPPED decimal — the integral case, which the reader now
    ;; tags so `2.0` does not arrive as the integer 2. Unwrapped here
    ;; rather than left to the generic walker, which would see a
    ;; struct and refuse the whole expression: 75 cases dropped out of
    ;; the export the moment the wrapper appeared.
    ((cl-xml-vocabularies/xnum:xpath-decimal-p ir)
     (format nil "{\"h\":\"decimal\",\"a\":[~a]}"
             (json-string (rational->decimal-string
                           (cl-xml-vocabularies/xnum:xpath-decimal-value ir)))))
    ((integerp ir) (format nil "{\"h\":\"integer\",\"a\":[~a]}" ir))
    ((and (rationalp ir) (not (integerp ir)))
     (format nil "{\"h\":\"decimal\",\"a\":[~a]}"
             (json-string (rational->decimal-string ir))))
    ((floatp ir) (format nil "{\"h\":\"number\",\"a\":[~a]}" (json-double ir)))
    ((stringp ir) (format nil "{\"h\":\"literal\",\"a\":[~a]}" (json-string ir)))
    ;; `*' — a wildcard test (@*, element(*)) or the lookup `?*'. The
    ;; symbol CL:*, which the generic walker below refused.
    ((eq ir '*) "{\"h\":\"wildcard\",\"a\":[]}")
    ((keywordp ir) (format nil "{\"h\":~a,\"a\":[]}"
                           (json-string (string-downcase (symbol-name ir)))))
    ;; Literals are flattened rather than wrapped, so the Swift
    ;; decoder sees {"h":"integer","a":[1]} instead of a number node
    ;; containing an integer node.
    ((and (consp ir) (eq (first ir) :number)
          (cl-xml-vocabularies/xnum:xpath-decimal-p (second ir)))
     (format nil "{\"h\":\"decimal\",\"a\":[~a]}"
             (json-string (rational->decimal-string
                           (cl-xml-vocabularies/xnum:xpath-decimal-value (second ir))))))
    ((and (consp ir) (eq (first ir) :number) (integerp (second ir)))
     (format nil "{\"h\":\"integer\",\"a\":[~a]}" (second ir)))
    ;; A NON-INTEGER RATIONAL is an xs:decimal literal; only floats
    ;; are xs:double. The bridge used to send both as JSON numbers,
    ;; which made every decimal literal arrive as a double.
    ((and (consp ir) (eq (first ir) :number) (rationalp (second ir)))
     (format nil "{\"h\":\"decimal\",\"a\":[~a]}"
             (json-string (rational->decimal-string (second ir)))))
    ;; A double literal past the double range — `2e308', K2-Literals-8's
    ;; 125 nines E10^56 — is read as the double it rounds to, the engine's
    ;; :+INF (XPath 3.1 §3.1.1 lets it be that or FOAR0002). JSON has no
    ;; infinity, and JSON-DOUBLE's (FLOAT :+INF 1D0) was the Lisp
    ;; TYPE-ERROR these three cases were exported under (internal record of 2026-10-27 Q5,
    ;; internal record of 2026-10-28 S1). Written as xs:double("INF"): the same double, as
    ;; an expression every version-2 reader already evaluates.
    ((and (consp ir) (eq (first ir) :number) (member (second ir) '(:+inf :-inf)))
     (ir->json `(:call (:qfunc "xs" "double")
                       (:literal ,(if (eq (second ir) :+inf) "INF" "-INF")))))
    ((and (consp ir) (eq (first ir) :number))
     (format nil "{\"h\":\"number\",\"a\":[~a]}" (json-double (second ir))))
    ((and (consp ir) (eq (first ir) :literal) (stringp (second ir)))
     (format nil "{\"h\":\"literal\",\"a\":[~a]}" (json-string (second ir))))

    ;; NAMES (version 2). A variable name is a symbol or a lexical
    ;; "p:x", which the walker refused: every let, for, quantifier,
    ;; variable reference and inline-function parameter stayed out of
    ;; the export, which is why the bridge never met those heads
    ;; (plan-0004 R4). Each is sent as one resolved string.
    ((and (consp ir) (eq (first ir) :variable))
     (format nil "{\"h\":\"variable\",\"a\":[~a]}" (variable-name-json (second ir))))
    ((and (consp ir) (eq (first ir) :binding)) (binding-json ir))
    ((and (consp ir) (eq (first ir) :fn-param))
     (format nil "{\"h\":\"fn-param\",\"a\":[~a~@[,~a~]]}"
             (variable-name-json (second ir))
             (and (cddr ir) (ir->json (third ir)))))
    ((and (consp ir) (eq (first ir) :kind-test)) (kind-test-json ir))
    ;; An axis step: its node test is resolved by position
    ;; (NODE-TEST-JSON); the rest are predicates.
    ((and (consp ir) (member (first ir) +axes+) (rest ir))
     (format nil "{\"h\":~a,\"a\":[~a~{,~a~}]}"
             (json-string (string-downcase (symbol-name (first ir))))
             (node-test-json (second ir) (first ir))
             (mapcar #'ir->json (cddr ir))))
    ((and (consp ir) (eq (first ir) :qname)) (qname-json (second ir) (third ir)))
    ;; Q{uri}local — the name already resolved by the writer
    ((and (consp ir) (eq (first ir) :qname-uri))
     (qname-json (list :uri (second ir)) (third ir)))
    ;; (:ATOMIC-TYPE prefix local): the old two literal arguments, and
    ;; the type's namespace beside them
    ((and (consp ir) (eq (first ir) :atomic-type))
     (format nil "{\"h\":\"atomic-type\",\"a\":[~a,~a],~a}"
             (ir->json (if (stringp (second ir)) (second ir) ""))
             (ir->json (third ir))
             (resolved-fields (second ir) *default-element-namespace*)))
    ;; name#arity: the old arguments, and the resolved name beside them
    ((and (consp ir) (eq (first ir) :named-fn-ref))
     (let* ((name (second ir))
            (prefix (and (consp name) (second name)))
            (local (if (consp name) (third name) name)))
       (format nil "{\"h\":\"named-fn-ref\",\"a\":[~a,{\"h\":\"integer\",\"a\":[~a]}],\"name\":~a,~a}"
               (ir->json name) (third ir) (json-string local)
               (resolved-fields prefix +fn-uri+))))

    ;; (:MAP-CTOR (key-ir . value-ir) ...) — the entries are CONSES,
    ;; not IR forms, so the generic walker below would try to read a
    ;; head out of the key expression and refuse the whole case. This
    ;; is why map-ctor showed up as unsupported rather than as a
    ;; failure.
    ((and (consp ir) (eq (first ir) :map-ctor))
     (format nil "{\"h\":\"map-ctor\",\"a\":[~{~a~^,~}]}"
             (mapcar (lambda (entry)
                       (format nil "{\"h\":\"map-entry\",\"a\":[~a,~a]}"
                               (ir->json (car entry)) (ir->json (cdr entry))))
                     (rest ir))))

    ;; Two shapes only the XQuery READER's IR holds (internal record of 2026-10-28 S3), which
    ;; no XPath row meets: a variable's NAME bare in a FLWOR clause or a
    ;; window's variable list, sent as the one resolved string a :binding
    ;; sends (VARIABLE-NAME-JSON); and a dotted pair — a direct
    ;; constructor's namespace binding (\"p\" . \"uri\") — which the call
    ;; clause below read as a call to p and failed on: {\"h\":\"pair\"}.
    ((and ir (symbolp ir) (not (keywordp ir))) (variable-name-json ir))
    ;; A direct element constructor's namespace attributes, (:ELEMENT …
    ;; :namespaces ((p . uri) …) …), are in scope in its content (XQuery 3.1
    ;; §3.9.1.2): a name written there with p resolves to that URI, and an
    ;; unprefixed element name to the default its "" binding declares. The
    ;; form itself is written as the generic keyword clause writes it.
    ((and (consp ir) (eq (first ir) :element) (consp (getf (rest ir) :namespaces)))
     (let* ((bindings (getf (rest ir) :namespaces))
            (*static-namespaces* (append (remove "" bindings :key #'car :test #'equal) *static-namespaces*))
            (*default-element-namespace* (or (cdr (assoc "" bindings :test #'equal)) *default-element-namespace*)))
       (format nil "{\"h\":\"element\",\"a\":[~{~a~^,~}]}" (mapcar #'ir->json (rest ir)))))
    ((and (consp ir) (not (alexandria:proper-list-p ir)))
     (format nil "{\"h\":\"pair\",\"a\":[~a,~a]}" (ir->json (car ir)) (ir->json (cdr ir))))

    ((consp ir)
     (let ((head (first ir)))
       (cond
         ;; The (:call NAME . ARGS) head (2026-09-17): the WIRE shape
         ;; Swift reads is the legacy one — (NAME . ARGS) — so this
         ;; form's cdr goes through the two clauses below unchanged.
         ;; The Swift side gains a `.call` head when it classifies the
         ;; new manifest row; until then the export is stable.
         ((eq head :call) (ir->json (cdr ir)))
         ;; Unprefixed function call: ("upper-case" args...)
         ((stringp head)
          (format nil "{\"h\":\"call\",\"ns\":\"fn\",\"uri\":~a,\"name\":~a,\"a\":[~{~a~^,~}]}"
                  (json-string +fn-uri+) (json-string head) (mapcar #'ir->json (rest ir))))

         ;; Prefixed call: ((:qfunc "fn" "upper-case") args...)
         ((and (consp head) (eq (first head) :qfunc))
          (let ((prefix (second head))
                (local (third head)))
            ;; Version 1 bridged fn:, xs:, map: and array: and refused
            ;; every other prefix, so that a reader mapping prefixes
            ;; could not turn math:pi into a wrong fn: answer. The name
            ;; now arrives RESOLVED (\"uri\", or \"unbound\" for XPST0081),
            ;; so nothing is left for a reader to guess and nothing is
            ;; refused; \"ns\" stays for a version-1 reader.
            (format nil "{\"h\":\"call\",\"ns\":~a,~a,\"name\":~a,\"a\":[~{~a~^,~}]}"
                    (json-string (if (stringp prefix) prefix ""))
                    (resolved-fields prefix +fn-uri+)
                    (json-string local) (mapcar #'ir->json (rest ir)))))

         ;; A LIST OF FORMS — let/for/quantifier bindings, inline-function
         ;; parameters, a typed function test's parameter types — as a
         ;; JSON array. Read as a call whose name was a form, and refused.
         ((consp head)
          (format nil "[~{~a~^,~}]" (mapcar #'ir->json ir)))
         ;; …and a list headed by a NAME, the reader's group-by key
         ;; `(key :collation uri)' (internal record of 2026-10-28 S3): an array, its name first
         ((and head (symbolp head) (not (keywordp head)))
          (format nil "[~{~a~^,~}]" (mapcar #'ir->json ir)))

         ((keywordp head)
          (format nil "{\"h\":~a,\"a\":[~{~a~^,~}]}"
                  (json-string (string-downcase (symbol-name head)))
                  (mapcar #'ir->json (rest ir))))

         (t (error 'untranslatable :form ir)))))
    (t (error 'untranslatable :form ir))))

(defvar *catalog-environments* nil
  "Environments declared in the QT3 catalog, read once.")

(defun catalog-environments ()
  "The catalog's own <environment> elements.

   Needed because a test-set may reference an environment it does not
   define — `map` and `array-and-map`, the two that gate the whole
   map/array corpus, live in catalog.xml and declare nothing but a
   prefix binding. Treating an unresolvable ref as \"needed\" was the
   right default, but it left ~429 cases outside the corpus for want
   of looking one file further up."
  (or *catalog-environments*
      (setf *catalog-environments*
            (handler-case
                (cl-xml-vocabularies/test::qt3-children
                 (cl-xml-vocabularies/dom:document-element
                  (cl-xml-vocabularies/test::parse-qt3-file "catalog.xml"))
                 "environment")
              (error () :unavailable)))))

(defun sequence-type-json (type-text)
  "The (:SEQ-TYPE ...) node for a type written as text.

   Parsed with the engine's own XPath parser rather than a
   hand-written type reader — `() instance of T` yields exactly the
   IR shape the Swift decoder already handles for `instance of`, so
   assert-type costs no new parsing on either side."
  (let ((ir (cl-xml-vocabularies/parser:parse-xpath
             (format nil "() instance of ~a" type-text))))
    (when (and (consp ir) (eq (first ir) :instance-of))
      (ir->json (third ir)))))

;;; THE ORACLE FILE (internal record of 2026-10-28 S1). The ports' XPath parity is held to the
;;; IR the export carries. Until internal record of 2026-10-28 that was src/parser's alone; the
;;; reader's XPath mode (XQ::PARSE-XPATH-31, the peg interpreter over
;;; grammar-xpath-31, generated from the XPath 3.1 REC) reads the same
;;; expressions, and qt3-xpath-oracle.json carries its IR beside
;;; src/parser's, with a parity line. Every existing file is written as
;;; before: the oracle is gathered while the universe is written, and
;;; written apart.
(defvar *oracle* nil
  "While EXPORT-CASES writes the oracle file: a cons whose CAR collects
   each case's oracle entry (CASE-JSON), newest first. NIL otherwise, and
   then nothing is gathered.")

(defvar *oracle-sink* nil
  "While the oracle is gathered, a cons whose CAR collects (TEXT
   PARSER-JSON XPATH-MODE-JSON), newest first, for each expression
   EXPRESSION-IR-JSON translates: a case's assertion operands, or an
   environment's selects and queries. NIL otherwise.")

(defvar *oracle-environments* nil
  "While the oracle is gathered: environment id → its sink's entries, in
   the order ENVIRONMENT-JSON read them.")

(defvar *xpath-mode-reader* 'xq::parse-xpath-31
  "The reader's XPath mode XPATH-MODE-IR-JSON reads by: XQ::PARSE-XPATH-31
   for qt3-xpath-oracle.json, XQ::PARSE-XPATH-40 while the 4.0 oracle file
   is gathered (EXPORT-QT4-ORACLE, internal record of 2026-10-29 S6).")

(defun xpath-mode-ir-json (text)
  "TEXT read by the reader's XPath mode (*XPATH-MODE-READER*,
   XQ::PARSE-XPATH-31 unless the 4.0 oracle file is gathered) and
   translated in the case's static context, as EXPRESSION-IR-JSON
   translates src/parser's IR. A text the XPath mode refuses is the static
   error it raised, by the code the QT3 driver reads off a condition
   (QT3-RAISED-CODE-OR, the reader bare: internal record of 2026-11-26), XPST0003 when it names
   none, the node then marked \"fallback\":true; NIL when the IR does
   not translate. The XPath mode is given the case's statically known
   namespaces (*STATIC-NAMESPACES*, the table the wire resolves names by),
   so a prefixed variable is the expanded Q{uri}local in its IR as on the
   wire (internal record of 2026-10-28 S4)."
  (let ((ir (handler-case (funcall *xpath-mode-reader* text :namespaces *static-namespaces*)
              (error (c)
                (return-from xpath-mode-ir-json
                  (multiple-value-bind (code fallback) (qt::qt3-raised-code-or c "XPST0003")
                    (format nil "{\"h\":\"static-error\",\"a\":[~a]~:[~;,\"fallback\":true~]}"
                            (json-string code) fallback)))))))
    (handler-case (ir->json ir) (error () nil))))

(defun expression-ir-json (text)
  "TEXT parsed as XPath by the engine and translated, in the case's static
   context; NIL when it does not parse or translate. For the assertions
   whose operand is an expression (assert-eq, assert-deep-equal,
   assert-permutation, assert), so the consumer evaluates the operand
   rather than guessing at its text. While the oracle is gathered
   (*ORACLE-SINK*), TEXT read by the XPath mode is collected beside it."
  (let ((json (handler-case (ir->json (cl-xml-vocabularies/parser:parse-xpath text))
                (error () nil))))
    (when *oracle-sink*
      (push (list text json (xpath-mode-ir-json text)) (car *oracle-sink*)))
    json))

(defun assertion->json (element)
  "A simplified expectation, or NIL when this bridge does not model
   the assertion kind (counted as skipped, never as a pass)."
  (let ((tag (cl-xml-vocabularies/dom:local-name element))
        (text (string-trim '(#\Space #\Newline #\Tab #\Return)
                           (cl-xml-vocabularies/test::qt3-text element))))
    (cond
      ((string= tag "assert-empty") "{\"kind\":\"empty\"}")
      ((string= tag "assert-true") "{\"kind\":\"true\"}")
      ((string= tag "assert-false") "{\"kind\":\"false\"}")
      ;; The operand is an EXPRESSION; version 2 sends its IR beside the
      ;; text (null when it would not translate), and a reader that
      ;; compares texts can keep doing so.
      ((string= tag "assert-eq")
       (format nil "{\"kind\":\"eq\",\"value\":~a,\"ir\":~a}" (json-string text)
               (or (expression-ir-json text) "null")))
      ;; Version 2: the assertions whose operand is an expression, each
      ;; refused (NIL) when the expression would not translate.
      ((member tag '("assert-deep-eq" "assert-permutation" "assert") :test #'string=)
       (let ((ir (expression-ir-json text)))
         (when ir
           (format nil "{\"kind\":~a,\"value\":~a,\"ir\":~a}"
                   (json-string (cond ((string= tag "assert") "assert")
                                      ((string= tag "assert-permutation") "permutation")
                                      (t "deep-equal")))
                   (json-string text) ir))))
      ;; assert-xml: the expected serialization, from the element or the
      ;; file it names; comparing needs a serializer on the reader's side
      ((string= tag "assert-xml")
       (let* ((file (cl-xml-vocabularies/test::qt3-attr element "file"))
              (value (if file
                         (handler-case
                             (uiop:read-file-string
                              (merge-pathnames file (cl-xml-vocabularies/test::qt3-path
                                                     cl-xml-vocabularies/test::*qt3-current-set-file*))
                              :external-format :utf-8)
                           (error () nil))
                         (cl-xml-vocabularies/test::qt3-text element))))
         (when value
           (format nil "{\"kind\":\"xml\",\"value\":~a,\"ignore-prefixes\":~:[false~;true~]}"
                   (json-string value)
                   (equal "true" (cl-xml-vocabularies/test::qt3-attr element "ignore-prefixes"))))))
      ((string= tag "assert-serialization-error")
       (format nil "{\"kind\":\"serialization-error\",\"value\":~a}"
               (json-string (or (cl-xml-vocabularies/test::qt3-attr element "code") ""))))
      ;; serialization-matches (internal record of 2026-10-28 S3; 314 XQuery cases, no XPath
      ;; one): the pattern, its edge white space trimmed, and fn:matches'
      ;; flags, as the CL driver reads them; the result is serialized under
      ;; the query's own output declarations, its row's
      ;; settings.serialization-parameters
      ((string= tag "serialization-matches")
       (format nil "{\"kind\":\"serialization-matches\",\"value\":~a,\"flags\":~a}"
               (json-string text)
               (json-string (or (cl-xml-vocabularies/test::qt3-attr element "flags") ""))))
      ((string= tag "assert-string-value")
       ;; UNTRIMMED. The expected value of
       ;; <assert-string-value> car</assert-string-value> is " car",
       ;; leading space included — fn:substring("motor car", 6) is the
       ;; spec's own example and returns exactly that. Trimming turned
       ;; the assertion into a different one and the case into a
       ;; failure of the engine rather than of the reader.
       ;;
       ;; The normalize-space ATTRIBUTE is how the corpus asks for
       ;; trimming, and it is honoured here instead — read as the CL
       ;; driver reads it ("true" or "1", trimmed). The driver normalizes
       ;; the RESULT too, so the flag crosses with the expectation
       ;; ("normalize-space": true, written only when asked): until
       ;; internal record of 2026-10-28 S2 (internal record of 2026-10-27 Q1) a consumer compared a result
       ;; with insignificant white space against the normalized text.
       (let* ((raw (cl-xml-vocabularies/test::qt3-text element))
              (normalize (let ((ns (cl-xml-vocabularies/test::qt3-attr element "normalize-space")))
                           (and ns (member (string-trim '(#\Space #\Tab #\Newline #\Return) ns)
                                           '("true" "1") :test #'string=)
                                t)))
              (value (if normalize (cl-xml-vocabularies/test::qt3-normalize-space raw) raw)))
         (format nil "{\"kind\":\"string-value\",\"value\":~a~:[~;,\"normalize-space\":true~]}"
                 (json-string value) normalize)))
      ((string= tag "assert-count")
       ;; QUOTED. Emitted bare, this was the one `value` in the whole
       ;; bridge that arrived as a JSON number while every other kind
       ;; sent a string — so the Swift side's `as? String` returned nil
       ;; and every assert-count compared against the empty string.
       ;; Invisible while assert-count was rare; the moment <all-of>
       ;; was modelled it became the single largest failure family.
       (format nil "{\"kind\":\"count\",\"value\":~a}" (json-string text)))
      ((string= tag "error")
       (format nil "{\"kind\":\"error\",\"value\":~a}"
               (json-string (or (cl-xml-vocabularies/test::qt3-attr element "code") ""))))
      ((string= tag "assert-type")
       (let ((seq-type (handler-case (sequence-type-json text) (error () nil))))
         (when seq-type
           (format nil "{\"kind\":\"type\",\"seqType\":~a}" seq-type))))
      ;; Compound assertions are modelled only when EVERY child is —
      ;; a partial reading of an all-of would let a case pass on the
      ;; strength of the assertions we happen to understand, which is
      ;; the same failure mode the parity check exists to prevent.
      ((member tag '("all-of" "any-of" "not") :test #'string=)
       (let* ((children (remove-if-not #'cl-xml-vocabularies/test::elt-p
                                       (cl-xml-vocabularies/dom:child-nodes element)))
              (parts (mapcar #'assertion->json children)))
         (when (and children (notany #'null parts))
           (format nil "{\"kind\":~a,\"parts\":[~{~a~^,~}]}"
                   (json-string tag) parts))))
      (t nil))))

(defun case-expectation (result-element)
  "The single assertion under <result>, which may itself be an
   all-of / any-of tree."
  (let ((elements (remove-if-not #'cl-xml-vocabularies/test::elt-p
                                 (cl-xml-vocabularies/dom:child-nodes result-element))))
    (when (= 1 (length elements))
      (assertion->json (first elements)))))

(defun unmodelled-assertion (result-element)
  "Why RESULT-ELEMENT has no expectation (CASE-EXPECTATION answered NIL):
   the tag of the first assertion, at any depth, that ASSERTION->JSON
   does not model — `assert-eq' when its operand would not translate —
   or `result-shape' when <result> does not hold exactly one. The name
   a consumer reports the case as unsupported under."
  (let ((elements (remove-if-not #'cl-xml-vocabularies/test::elt-p
                                 (cl-xml-vocabularies/dom:child-nodes result-element))))
    (labels ((first-unmodelled (element)
               (let ((tag (cl-xml-vocabularies/dom:local-name element)))
                 (if (member tag '("all-of" "any-of" "not") :test #'string=)
                     (or (some #'first-unmodelled
                               (remove-if-not #'cl-xml-vocabularies/test::elt-p
                                              (cl-xml-vocabularies/dom:child-nodes element)))
                         tag)
                     (and (null (assertion->json element)) tag)))))
      (if (= 1 (length elements))
          (or (first-unmodelled (first elements)) "unknown")
          "result-shape"))))

(defparameter *regex-sets*
  '("fn/matches" "fn/matches.re" "fn/replace" "fn/tokenize" "fn/analyze-string")
  "The sets qt3-regex-cases.json holds, exported apart so the two regex
   engines of the Swift side can be compared on them.")

(defvar *documents* nil
  "The files the cases being exported read — sources, resources,
   collection members — as a table from the path under the QT3 corpus
   to the file, written once into the JSON's `documents'.")

(defun corpus-relative (path)
  "PATH's place under the QT3 corpus, as a /-separated string, both read
   by truename so a `../' in a catalogue path resolves. NIL when the file
   does not exist or lies outside the corpus."
  (let ((file (probe-file path))
        (root (probe-file qt::*qt3-base-path*)))
    (when file
      (let ((full (namestring file)) (base (namestring root)))
        (and (eql 0 (search base full)) (subseq full (length base)))))))

(defun document-ref (file base-dir)
  "FILE (a catalogue path, relative to BASE-DIR) registered in *DOCUMENTS*,
   as its JSON string; null when the file is not there."
  (let ((rel (and file (corpus-relative (merge-pathnames file base-dir)))))
    (cond (rel (setf (gethash rel *documents*) (merge-pathnames file base-dir))
               (json-string rel))
          (t "null"))))

(defun base64-file (path)
  "The octets of PATH in base64: a document travels as its bytes, so its
   encoding declaration, byte order mark and line ends reach the
   consumer's XML reader exactly as they reach the CL one."
  (let* ((octets (with-open-file (in path :element-type '(unsigned-byte 8))
                   (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
                     (read-sequence v in) v)))
         (alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
         (n (length octets)))
    (with-output-to-string (out)
      (loop for i from 0 below n by 3
            do (let* ((b0 (aref octets i))
                      (b1 (if (< (+ i 1) n) (aref octets (+ i 1)) 0))
                      (b2 (if (< (+ i 2) n) (aref octets (+ i 2)) 0))
                      (word (logior (ash b0 16) (ash b1 8) b2)))
                 (write-char (char alphabet (ldb (byte 6 18) word)) out)
                 (write-char (char alphabet (ldb (byte 6 12) word)) out)
                 (write-char (if (< (+ i 1) n) (char alphabet (ldb (byte 6 6) word)) #\=) out)
                 (write-char (if (< (+ i 2) n) (char alphabet (ldb (byte 6 0) word)) #\=) out))))))

(defun virtual-uri (path)
  "PATH as a URI under +VIRTUAL-ROOT+, or its file: URI when it lies
   outside the corpus."
  (let ((rel (corpus-relative path)))
    (if rel
        (concatenate 'string +virtual-root+ rel)
        (cl-xml-vocabularies/fn::path-to-file-uri (namestring path)))))

(defun environment-namespaces (def)
  "The <namespace prefix uri> declarations of the environment element
   DEF, in order, the empty prefix (the default element namespace)
   included."
  (and def
       (loop for n in (qt::qt3-children def "namespace")
             for prefix = (qt::qt3-attr n "prefix")
             for uri = (qt::qt3-attr n "uri")
             when (and prefix uri) collect (cons prefix uri))))

(defun environment-of (tc root set-file)
  "The environment test case TC runs in, as (VALUES element base-dir id):
   its own <environment>, or the one it names by `ref' — the test set's,
   else the catalogue's — with the directory its files resolve against
   (the set's, or the corpus root for the catalogue's) and an id unique
   across the export (SET#NAME, catalog#NAME, or SET#CASE for one written
   inline). NIL when the case has none; :UNRESOLVED as the element when
   it names one nobody defines."
  (let ((env (qt::qt3-child tc "environment"))
        (set-dir (directory-namestring (qt::qt3-path set-file)))
        (set-name (subseq set-file 0 (- (length set-file) 4))))
    (when env
      (let ((ref (qt::qt3-attr env "ref")))
        (flet ((named (elements)
                 (find ref elements :key (lambda (e) (qt::qt3-attr e "name")) :test #'equal)))
          (cond ((null ref)
                 (values env set-dir (format nil "~a#~a" set-name (qt::qt3-attr tc "name"))))
                ((named (qt::qt3-children root "environment"))
                 (values (named (qt::qt3-children root "environment")) set-dir
                         (format nil "~a#~a" set-name ref)))
                ((and (listp (catalog-environments)) (named (catalog-environments)))
                 (values (named (catalog-environments))
                         (namestring qt::*qt3-base-path*)
                         (format nil "catalog#~a" ref)))
                (t (values :unresolved nil (format nil "unresolved#~a" ref)))))))))

(defparameter +modelled-environment-children+
  '("namespace" "source" "param" "context-item" "resource" "collection"
    "decimal-format" "collation" "static-base-uri")
  "The <environment> children ENVIRONMENT-JSON carries. Any other (schema,
   function-library, sandpit …) is listed in the environment's
   \"unmodelled\", so a consumer can refuse the case by name rather than
   run it without what it asked for.")

(defun environment-json (def base-dir)
  "The environment element DEF as JSON, its files registered in
   *DOCUMENTS* and named by their path under the corpus. Read as
   QT3-ENVIRONMENT-SPEC reads it — every <source>, its role (`.', `$name'
   or none), its declared uri; <param name select as> with the select's
   IR; <context-item select>; <resource uri file media-type encoding>;
   <collection uri> with its <source> files and <query> IRs;
   <decimal-format> by expanded name with its properties; <collation uri
   default>; <static-base-uri uri> — but nothing evaluated: what the CL
   driver computes from these, a consumer computes from the same."
  (let* ((namespaces (environment-namespaces def))
         (*static-namespaces* (append (remove "" namespaces :key #'car :test #'equal)
                                      cl-xml-vocabularies/dom::+implicit-namespace-bindings+))
         (*default-element-namespace* (or (cdr (assoc "" namespaces :test #'equal)) ""))
         (fields '()))
    (flet ((field (name format-control &rest args)
             (push (format nil "~a:~?" (json-string name) format-control args) fields))
           (attr (element name)
             (let ((v (qt::qt3-attr element name))) (if v (json-string v) "null")))
           (children (name) (qt::qt3-children def name)))
      (field "namespaces" "[~{~a~^,~}]"
             (loop for (p . u) in namespaces
                   collect (format nil "[~a,~a]" (json-string p) (json-string u))))
      (field "sources" "[~{~a~^,~}]"
             (loop for s in (children "source")
                   collect (format nil "{\"role\":~a,\"file\":~a,\"uri\":~a,\"validation\":~a}"
                                   (attr s "role") (document-ref (qt::qt3-attr s "file") base-dir)
                                   (attr s "uri") (attr s "validation"))))
      (field "params" "[~{~a~^,~}]"
             (loop for p in (children "param")
                   for select = (qt::qt3-attr p "select")
                   collect (format nil "{\"name\":~a,\"select\":~a,\"ir\":~a,\"as\":~a,\"as-type\":~a}"
                                   (json-string (qt::qt3-param-name p)) (attr p "select")
                                   (or (and select (expression-ir-json select)) "null")
                                   (attr p "as")
                                   (or (let ((as (qt::qt3-attr p "as")))
                                         (and as (handler-case (sequence-type-json as)
                                                   (error () nil))))
                                       "null"))))
      (let* ((ci (first (children "context-item")))
             (select (and ci (qt::qt3-attr ci "select"))))
        (field "context-item" "~a"
               (if select
                   (format nil "{\"select\":~a,\"ir\":~a}" (json-string select)
                           (or (expression-ir-json select) "null"))
                   "null")))
      (field "resources" "[~{~a~^,~}]"
             (loop for r in (children "resource")
                   collect (format nil "{\"uri\":~a,\"file\":~a,\"media-type\":~a,\"encoding\":~a}"
                                   (attr r "uri") (document-ref (qt::qt3-attr r "file") base-dir)
                                   (attr r "media-type") (attr r "encoding"))))
      (field "collections" "[~{~a~^,~}]"
             (loop for c in (children "collection")
                   collect (format nil "{\"uri\":~a,\"sources\":[~{~a~^,~}],\"queries\":[~{~a~^,~}]}"
                                   (json-string (or (qt::qt3-attr c "uri") ""))
                                   (loop for s in (qt::qt3-children c "source")
                                         collect (document-ref (qt::qt3-attr s "file") base-dir))
                                   (loop for q in (qt::qt3-children c "query")
                                         collect (or (expression-ir-json
                                                      (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                                   (qt::qt3-text q)))
                                                     "null")))))
      (field "decimal-formats" "[~{~a~^,~}]"
             (loop for d in (children "decimal-format")
                   for name = (qt::qt3-attr d "name")
                   collect (format nil "{\"name\":~a,\"properties\":{~{~a~^,~}}}"
                                   (if name
                                       (json-string
                                        (or (cl-xml-vocabularies/fn::decimal-format-name-key
                                             name (lambda (p)
                                                    (or (cdr (assoc p (cl-xml-vocabularies/dom:in-scope-namespace-bindings d)
                                                                    :test #'equal))
                                                        (cdr (assoc p namespaces :test #'equal)))))
                                            name))
                                       "null")
                                   (loop for property in '("decimal-separator" "grouping-separator" "digit"
                                                           "zero-digit" "pattern-separator" "minus-sign"
                                                           "percent" "per-mille" "exponent-separator"
                                                           "infinity" "NaN")
                                         for v = (qt::qt3-attr d property)
                                         when v collect (format nil "~a:~a" (json-string property)
                                                                (json-string v))))))
      (field "collations" "[~{~a~^,~}]"
             (loop for c in (children "collation")
                   collect (format nil "{\"uri\":~a,\"default\":~:[false~;true~]}"
                                   (attr c "uri") (equal "true" (qt::qt3-attr c "default")))))
      (let ((sb (first (children "static-base-uri"))))
        (field "static-base-uri" "~a" (if sb (attr sb "uri") "null")))
      (field "unmodelled" "[~{~a~^,~}]"
             (remove-duplicates
              (loop for c in (cl-xml-vocabularies/dom:child-nodes def)
                    when (and (qt::elt-p c)
                              (not (member (cl-xml-vocabularies/dom:local-name c)
                                           +modelled-environment-children+ :test #'string=)))
                      collect (json-string (cl-xml-vocabularies/dom:local-name c)))
              :test #'string=))
      (format nil "{~{~a~^,~}}" (nreverse fields)))))

(defparameter +schema-features+ '("schemaImport" "schemaValidation" "schemaAware" "typedData")
  "The QT3 features only a schema-aware processor meets.")

(defun needs-schema-p (tc def)
  "Does test case TC need a schema-aware processor: its environment DEF
   declares a <schema>, or it or its set depends on a schema feature
   (+SCHEMA-FEATURES+, satisfied not \"false\")? Such a case is outside
   the universe of an XPath 3.1 processor without schema awareness, which
   is what the Swift port is (plan-0014 S1)."
  (or (and def (not (eq def :unresolved)) (qt::qt3-children def "schema") t)
      (some (lambda (d) (and (equal (qt::qt3-attr d "type") "feature")
                             (member (qt::qt3-attr d "value") +schema-features+ :test #'equal)
                             (not (equal (qt::qt3-attr d "satisfied") "false"))))
            (append (qt::qt3-children tc "dependency")
                    (qt::qt3-set-feature-dependencies (cl-xml-vocabularies/dom:parent-node tc))))))

(defun universe-verdicts (set-file)
  "The CL engine's XPath-route verdict on every case of SET-FILE, as a
   table from case name to :PASS / :FAIL / :SKIP — RUN-QT3-TEST-SET with
   the XQuery band off and *QT3-XPATH-OUTCOME-LOG* bound, so a case is
   judged by the same driver, environment and assertions as in the gate.
   A case missing from the table was never judged on the XPath route
   (inapplicable, or an XQuery body the parser refused). A set that
   raises answers an empty table: none of its cases is in the universe."
  (let ((log (list nil))
        (table (make-hash-table :test #'equal)))
    (let ((qt::*qt3-run-xquery-band* nil)
          (qt::*qt3-xpath-outcome-log* log)
          (*standard-output* (make-broadcast-stream)))
      (handler-case (qt::run-qt3-test-set set-file) (error () nil)))
    (dolist (entry (car log) table)
      (setf (gethash (second entry) table) (third entry)))))

(defparameter +reading-functions+
  '("doc" "doc-available" "json-doc" "unparsed-text" "unparsed-text-lines"
    "unparsed-text-available" "collection" "uri-collection")
  "The fn: functions whose first argument is the URI of a resource they
   read: a literal there names a file of the corpus, or names none
   (LITERAL-READS).")

(defun literal-uri-arguments (ir)
  "Every string literal in IR passed as the first argument of a call to one
   of +READING-FUNCTIONS+ (unprefixed or fn:), as (LITERAL . FUNCTION), in
   order, a literal once (with the first function it is passed to:
   CondExpr022 gives `nodocument.xml' to doc and doc-available). The
   three call shapes the parser writes: (:CALL
   NAME . ARGS), (NAME . ARGS) with NAME a string, ((:QFUNC p l) . ARGS)."
  (let ((out '()))
    (labels ((fn-local (name)
               (cond ((stringp name) name)
                     ((and (consp name) (eq (first name) :qfunc) (equal (second name) "fn"))
                      (third name))))
             (walk (form)
               (when (consp form)
                 (multiple-value-bind (name args)
                     (if (eq (first form) :call)
                         (values (fn-local (second form)) (cddr form))
                         (values (fn-local (first form)) (rest form)))
                   ;; ARGS a list: a dotted binding (PREFIX . URI), as
                   ;; (:PROLOG-NAMESPACES …) carries (internal record of 2026-11-05 S3), is no call
                   (let ((arg (and (consp args) (first args))))
                     (when (and name (member name +reading-functions+ :test #'string=)
                                (consp arg) (eq (first arg) :literal) (stringp (second arg)))
                       (pushnew (cons (second arg) name) out :key #'car :test #'string=))))
                 (loop for tail on form
                       do (walk (car tail))
                       while (consp (cdr tail))))))
      (walk ir))
    (nreverse out)))

(defun string-literals (ir)
  "Every string literal (:LITERAL s) in IR."
  (let ((out '()))
    (labels ((walk (form)
               (when (consp form)
                 (if (and (eq (first form) :literal) (stringp (second form)))
                     (push (second form) out)
                     (loop for tail on form
                           do (walk (car tail))
                           while (consp (cdr tail)))))))
      (walk ir))
    (nreverse out)))

(defun system-identifiers (text)
  "The quoted system identifiers of the external entities a DTD in TEXT
   declares: SYSTEM 'parse-xml/foo.entity' gives parse-xml/foo.entity."
  (loop with start = 0
        for at = (search "SYSTEM" text :start2 start)
        while at
        collect (let* ((q (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                                           text :start (+ at 6)))
                       (quote-char (and q (char text q)))
                       (end (and (member quote-char '(#\' #\")) (position quote-char text :start (1+ q)))))
                  (and end (subseq text (1+ q) end)))
          into ids
        do (setf start (+ at 6))
        finally (return (remove nil ids))))

(defun virtual-resolve (literal base)
  "LITERAL resolved against BASE by fn:resolve-uri, as (VALUES uri rel):
   the absolute URI (NIL when it does not resolve) and, when it lies under
   +VIRTUAL-ROOT+, its path under the corpus."
  (let* ((v (handler-case (|com.afluentlife.fn|:|resolve-uri| literal base)
              (error () nil)))
         (uri (cond ((null v) nil)
                    ((stringp v) v)
                    (t (princ-to-string (cl-xml-vocabularies/types:tv-value v))))))
    (values uri
            (and uri (eql 0 (search +virtual-root+ uri))
                 (subseq uri (length +virtual-root+))))))

(defun corpus-path (rel)
  "The corpus file or directory REL names, or NIL. A name with a
   character no corpus path holds (a backslash, a wildcard, a `%' escape)
   names nothing."
  (unless (find-if (lambda (c) (member c '(#\\ #\* #\? #\[ #\%))) rel)
    (let ((path (merge-pathnames (uiop:parse-unix-namestring rel) qt::*qt3-base-path*)))
      (or (uiop:directory-exists-p (uiop:ensure-directory-pathname path))
          (and (plusp (length (file-namestring path))) (uiop:file-exists-p path))))))

(defun literal-reads-json (ir base def)
  "What the case whose IR is IR reads by a literal URI, resolved against
   BASE (its static base URI), as a JSON array, or NIL when nothing: one
   entry per literal first argument of a reading function
   (LITERAL-URI-ARGUMENTS) that resolves under +VIRTUAL-ROOT+ and that its
   environment DEF does not map (a source, resource or collection whose
   uri is the literal or its resolution — the CL driver's URI map, read as
   written first) —
     {\"literal\", \"uri\", \"file\": PATH}       a file of the corpus,
     {\"literal\", \"uri\", \"files\": [PATH…]}   a directory's files, for
                                              collection and uri-collection
                                              (the CL engine's directory
                                              collection: every file in it),
     {\"literal\", \"uri\", \"file\": null}       no file of the corpus —
   each PATH registered in *DOCUMENTS*. The third is what lets a consumer
   tell a file the corpus lacks (fn-doc-3's FODC0002) from one the export
   left out. Also registered, without an entry: the files the system
   identifiers in its string literals name (parse-xml-010's external
   entity). internal record of 2026-10-28 S3, internal record of 2026-10-27 Q2."
  (let ((mapped (and def (not (eq def :unresolved))
                     (loop for kind in '("source" "resource" "collection")
                           append (loop for e in (qt::qt3-children def kind)
                                        for u = (qt::qt3-attr e "uri")
                                        when u collect u))))
        (entries '()))
    (flet ((register (rel path) (setf (gethash rel *documents*) path)))
      (loop for (literal . function) in (literal-uri-arguments ir)
            do (multiple-value-bind (uri rel) (virtual-resolve literal base)
                 (when (and rel (not (member literal mapped :test #'string=))
                            (not (member uri mapped :test #'string=)))
                   (let ((found (corpus-path rel))
                         (head (format nil "\"literal\":~a,\"uri\":~a" (json-string literal) (json-string uri))))
                     (push
                      (cond ((and found (uiop:directory-pathname-p found)
                                  (member function '("collection" "uri-collection") :test #'string=))
                             (let ((files (sort (mapcar (lambda (f) (corpus-relative f))
                                                        (uiop:directory-files found))
                                                #'string<)))
                               (dolist (f files) (register f (merge-pathnames f qt::*qt3-base-path*)))
                               (format nil "{~a,\"files\":[~{~a~^,~}]}" head (mapcar #'json-string files))))
                            ((and found (not (uiop:directory-pathname-p found)))
                             (let ((r (corpus-relative found)))
                               (register r found)
                               (format nil "{~a,\"file\":~a}" head (json-string r))))
                            (t (format nil "{~a,\"file\":null}" head)))
                      entries)))))
      (dolist (literal (string-literals ir))
        (dolist (id (system-identifiers literal))
          (multiple-value-bind (uri rel) (virtual-resolve id base)
            (declare (ignore uri))
            (let ((found (and rel (corpus-path rel))))
              (when (and found (not (uiop:directory-pathname-p found)))
                (register (corpus-relative found) found)))))))
    (and entries (format nil "[~{~a~^,~}]" (nreverse entries)))))

(defun applied-dependencies-json (tc &optional set-language)
  "The dependencies of test case TC that the CL driver APPLIES — that
   choose how the case runs rather than whether it runs — as a JSON
   object, or NIL when TC applies none (the key is then left out, and the
   defaults hold: XML 1.0, the engine's Unicode version, the engine's
   default language). Three such types (internal record of 2026-10-28 S2, internal record of 2026-10-27 Q4;
   internal record of 2026-11-14), each written as the value the driver chose:
     - xml-version, QT3-CASE-XML-VERSION: \"1.0\" or \"1.1\", the
       character rules of literals, character references and
       fn:codepoints-to-string (K-CodepointToStringFunc-8a's 1.1 against
       -8's 1.0, the same expression);
     - unicode-version, QT3-CASE-UNICODE-VERSION: the shipped table set;
     - default-language, QT3-CASE-DEFAULT-LANGUAGE: the case's own
       default-language dependency, else its SET's — SET-LANGUAGE,
       QT3-DEFAULT-LANGUAGE-DEPENDENCY of the test-set, read once per set by
       the caller as the driver reads it — which the driver binds as the
       dynamic context's default language (FN::*DEFAULT-LANGUAGE*, internal record of 2026-11-09
       S2/S3). Until internal record of 2026-11-14 (David's decision of 2026-11-09) it was not carried,
       and default-language-006 crossed with no word of its fr-CA
       (internal record of 2026-11-13 R2).
   Every other type only gates (QT3-CASE-APPLICABILITY): a case of the
   universe already met it. The route a spec dependency chooses is
   the XPath route for every exported case, and XPath 1.0 compatibility
   crosses as \"xpath10\"."
  (let ((types (remove-duplicates
                (loop for d in (qt::qt3-children tc "dependency")
                      for type = (qt::qt3-attr d "type")
                      when (member type '("xml-version" "unicode-version") :test #'equal)
                        collect type)
                :test #'equal))
        (language (qt::qt3-case-default-language tc set-language)))
    (when (or types language)
      (format nil "{~{~a~^,~}}"
              (append
               (loop for type in '("xml-version" "unicode-version")
                     when (member type types :test #'equal)
                       collect (format nil "~a:~a" (json-string type)
                                       (json-string
                                        (if (equal type "xml-version")
                                            (qt::qt3-case-xml-version tc)
                                            (qt::qt3-case-unicode-version tc)))))
               (and language
                    (list (format nil "~a:~a" (json-string "default-language")
                                  (json-string language)))))))))

(defun route-namespaces-json (environment-namespaces xquery-only)
  "The prefixes the CL driver's XPath route binds for a case beyond its
   ENVIRONMENT-NAMESPACES (the environment's own, the default element
   namespace removed) and XPath's predeclared ones, as a JSON array of
   [prefix, uri] pairs in the route's order, or NIL when there are none:
   QT3-XPATH-ROUTE-NAMESPACES' answer less the environment's — in a set
   XQUERY-ONLY (QT3-SET-XQUERY-ONLY-P) the prefixes XQuery predeclares
   beyond XPath's (xsi, local; under 4.0 output and xq too), which the
   route binds because the case is an XQuery query. The IR is already
   RESOLVED in that context; the pairs let a port reading the TEXT read it
   in the same one. Until internal record of 2026-11-14 (David's decision of 2026-11-09) they were not
   carried, and K-FunctionProlog-63's `local:myFunction(1)' read from
   text was XPST0081 where the route reads XPST0017 (internal record of 2026-11-13). The other
   per-case static context the driver binds already crosses: the
   environment (its namespaces, decimal formats, collections, static base
   URI), \"base\", \"xpath10\", \"default-collation\" and the dependencies."
  (let ((added (remove-if (lambda (binding)
                            (member binding environment-namespaces :test #'equal))
                          (qt::qt3-xpath-route-namespaces environment-namespaces xquery-only))))
    (and added
         (format nil "[~{~a~^,~}]"
                 (loop for (p . u) in added
                       collect (format nil "[~a,~a]" (json-string p) (json-string u)))))))

(defun case-json (tc root set-file environments &key xquery-only set-collations set-language cl)
  "One case of the universe as JSON: name, set, expression, the id of
   its environment (its JSON put into ENVIRONMENTS, a table from id to
   JSON, on first use), its default static base URI, XPath 1.0
   compatibility, its default collation, the dependencies the driver
   applies (APPLIED-DEPENDENCIES-JSON, SET-LANGUAGE the set's default
   language), the prefixes the driver's XPath route binds beyond the
   environment's (\"static-namespaces\", ROUTE-NAMESPACES-JSON), the IR
   and the expectation.
   A case the export cannot express is STILL written — with null IR or
   expectation and \"unsupported\" naming why — so the denominator a
   consumer counts against is the universe, not what happened to
   translate. A query the engine's parser refuses is written as the
   static error the CL driver scores it as (XPST0003), the front end's
   verdict crossing like any other.
   CL, a string, is written after the expectation as \"cl\": the CL
   engine's XPath-route verdict on a case OUTSIDE the universe (EXPORT-CASES
   :OUTSIDE; internal record of 2026-11-18, decision of 2026-11-18), so a port judging it against the W3C
   expectation reads three answers — the expectation, CL's, its own. A
   universe case passes NIL and is written as before, byte for byte. No
   frozen Saxon answer exists in the QT3 or qt4tests corpus, so no case
   carries one."
  (let* ((name (qt::qt3-attr tc "name"))
         (set-name (subseq set-file 0 (- (length set-file) 4)))
         (qt::*qt3-current-set-file* set-file)
         (test-elem (car (last (qt::qt3-children tc "test"))))
         (expr (and test-elem (qt::qt3-test-query test-elem)))
         (expr (and expr (string-trim '(#\Space #\Tab #\Newline #\Return) expr)))
         (unsupported nil))
    (multiple-value-bind (def base-dir env-id) (environment-of tc root set-file)
      (let* ((namespaces (and (not (eq def :unresolved)) (environment-namespaces def)))
             (*static-namespaces*
               (append (qt::qt3-xpath-route-namespaces
                        (remove "" namespaces :key #'car :test #'equal) xquery-only)
                       cl-xml-vocabularies/dom::+implicit-namespace-bindings+))
             (*default-element-namespace* (or (cdr (assoc "" namespaces :test #'equal)) ""))
             ;; the case's assertion operands, while the oracle is gathered
             (*oracle-sink* (and *oracle* (list nil))))
        (cond ((eq def :unresolved) (setf unsupported "environment: unresolved"))
              (def (unless (gethash env-id environments)
                     ;; the environment's selects, gathered as its own
                     (let ((*oracle-sink* (and *oracle* (list nil))))
                       (setf (gethash env-id environments) (environment-json def base-dir))
                       (when *oracle-sink*
                         (setf (gethash env-id *oracle-environments*)
                               (reverse (car *oracle-sink*))))))))
        (let* ((ir (handler-case (ir->json (cl-xml-vocabularies/parser:parse-xpath expr))
                     (cl-xml-vocabularies/parser:xpath-parse-error ()
                       "{\"h\":\"static-error\",\"a\":[\"XPST0003\"]}")
                     (untranslatable (c)
                       (let ((form (untranslatable-form c)))
                         (setf unsupported
                               (or unsupported
                                   (format nil "ir: ~a"
                                           (if (and (consp form) (symbolp (first form)))
                                               (string-downcase (symbol-name (first form)))
                                               (type-of form))))))
                       nil)
                     (error (c)
                       (setf unsupported (or unsupported (format nil "parse: ~a" (type-of c))))
                       nil)))
               (result-elem (qt::qt3-child tc "result"))
               (expect (and result-elem (case-expectation result-elem)))
               (base (virtual-uri (qt::qt3-query-static-base
                                   (and test-elem (qt::qt3-attr test-elem "file"))
                                   set-file)))
               ;; what the case reads by a literal URI, resolved against
               ;; its static base: the environment's when it declares one
               (reads (handler-case
                          (literal-reads-json
                           (cl-xml-vocabularies/parser:parse-xpath expr)
                           (or (and def (not (eq def :unresolved))
                                    (let ((sb (qt::qt3-child def "static-base-uri")))
                                      (and sb (qt::qt3-attr sb "uri"))))
                               base)
                           def)
                        (error () nil))))
          (unless expect
            (setf unsupported
                  (or unsupported
                      (format nil "assert: ~a"
                              (if result-elem (unmodelled-assertion result-elem) "none")))))
          (when *oracle*
            (push (list set-name name (and def (not (eq def :unresolved)) env-id)
                        ir (and expr (xpath-mode-ir-json expr)) (reverse (car *oracle-sink*)))
                  (car *oracle*)))
          (format nil "{\"name\":~a,\"set\":~a,\"expr\":~a,\"env\":~a,\"base\":~a,\"xpath10\":~:[false~;true~],\"default-collation\":~a~@[,\"dependencies\":~a~]~@[,\"static-namespaces\":~a~]~@[,\"reads\":~a~],\"ir\":~a,\"expect\":~a~@[,\"cl\":~a~]~@[,\"unsupported\":~a~]}"
                  (json-string name) (json-string set-name) (json-string (or expr ""))
                  (if (and def (not (eq def :unresolved))) (json-string env-id) "null")
                  (json-string base)
                  (qt::qt3-case-xpath-1.0-compat-p tc)
                  (let ((c (qt::qt3-case-default-collation tc set-collations)))
                    (if c (json-string c) "null"))
                  (and (>= *format-version* 3) (applied-dependencies-json tc set-language))
                  (and (>= *format-version* 3)
                       (route-namespaces-json (remove "" namespaces :key #'car :test #'equal)
                                              xquery-only))
                  (and (>= *format-version* 3) reads)
                  (or ir "null") (or expect "null")
                  (and cl (json-string cl))
                  (and unsupported (json-string unsupported))))))))

(defun static-error-json-p (json)
  "True when JSON is the IR of a refusal, {\"h\":\"static-error\",…}."
  (and json (eql 0 (search "{\"h\":\"static-error\"" json))))

(defun write-oracle (output entries environments)
  "Write qt3-xpath-oracle.json to OUTPUT (internal record of 2026-10-28 S1): for each universe
   case of ENTRIES (CASE-JSON's, in the order written) the XPath mode's IR
   of its body and of its assertion operands, for each environment of
   ENVIRONMENTS the XPath mode's IR of its selects and queries, and the
   PARITY line against src/parser's IR as qt3-universe.json carries it.
   Two IRs are the same when their JSON is the same string; a refusal
   is its static error by code, so two refusals with different codes are
   counted apart (\"refused-both-codes-differ\"). Returns the parity as a
   plist."
  (let ((cases 0) (cases-same 0) (codes-differ 0)
        (operands 0) (operands-same 0) (selects 0) (selects-same 0)
        (differ '()))
    (dolist (e entries)
      (destructuring-bind (set name env parser xpath ops) e
        (declare (ignore env))
        (incf cases)
        (cond ((equal parser xpath) (incf cases-same))
              (t (when (and (static-error-json-p parser) (static-error-json-p xpath))
                   (incf codes-differ))
                 (push (format nil "~a/~a" set name) differ)))
        (dolist (o ops)
          (incf operands)
          (if (equal (second o) (third o))
              (incf operands-same)
              (push (format nil "~a/~a operand" set name) differ)))))
    (let ((ids (sort (loop for k being the hash-keys of environments collect k) #'string<)))
      (dolist (id ids)
        (dolist (s (gethash id environments))
          (incf selects)
          (if (equal (second s) (third s))
              (incf selects-same)
              (push (format nil "environment ~a select" id) differ))))
      (flet ((exprs (list)
               (format nil "[~{~a~^,~}]"
                       (mapcar (lambda (o) (format nil "{\"text\":~a,\"ir\":~a}"
                                                   (json-string (first o)) (or (third o) "null")))
                               list))))
        (ensure-directories-exist output)
        (with-open-file (out output :direction :output :if-exists :supersede
                                    :if-does-not-exist :create :external-format :utf-8)
          ;; every member after the first on a line of its own: THE HEADER
          ;; LAYOUT RULE, tools/export-manifest.lisp (internal record of 2026-10-31 S3)
          (format out "{\"format\":\"qt3-xpath-oracle\",~%\"version\":4,~%\"grammar\":\"xpath-31\",~%\"start\":\"XPath\",~%")
          (format out "\"parity\":{\"against\":\"qt3-universe.json\",\"cases\":~d,\"cases-same\":~d,\"refused-both-codes-differ\":~d,\"operands\":~d,\"operands-same\":~d,\"selects\":~d,\"selects-same\":~d,\"differ\":[~{~a~^,~}]},~%"
                  cases cases-same codes-differ operands operands-same selects selects-same
                  (mapcar #'json-string (reverse differ)))
          (format out "\"environments\":{~%~{~a~^,~%~}},~%"
                  (loop for id in ids
                        collect (format nil "~a:~a" (json-string id) (exprs (gethash id environments)))))
          (format out "\"cases\":[~%~{~a~^,~%~}~%]}~%"
                  (loop for (set name env parser xpath ops) in entries
                        collect (format nil "{\"name\":~a,\"set\":~a,\"env\":~a,\"ir\":~a,\"same\":~:[false~;true~],\"operands\":~a}"
                                        (json-string name) (json-string set)
                                        (if env (json-string env) "null")
                                        (or xpath "null") (equal parser xpath) (exprs ops)))))))
    (list :cases cases :cases-same cases-same :refused-both-codes-differ codes-differ
          :operands operands :operands-same operands-same
          :selects selects :selects-same selects-same :differ (reverse differ))))

;;; THE 4.0 ORACLE FILE (internal record of 2026-10-29 S6). The ports' XPath 4.0 parity is held
;;; to the generated XPath 4.0 grammar's reading (David, 2026-10-29, on
;;; internal record of 2026-10-28's questions). The export carries no QT4 universe, so this file
;;; carries both IRs of each case body itself: the XPath 4.0 mode's
;;; (XQ::PARSE-XPATH-40) and src/parser's under :4.0, with the expression,
;;; a "same" flag and a parity line, in qt3-xpath-oracle.json's shape.

(defun qt4-oracle-parser-json (text)
  "TEXT read by src/parser (PARSER:PARSE-XPATH, the generation in force)
   and translated in the case's static context, as CASE-JSON translates a
   universe body — but a refusal is its static error by the code it
   raised (QT3-RAISED-CODE-OR, the reader bare: internal record of 2026-11-26), as
   XPATH-MODE-IR-JSON writes the XPath mode's — XPST0003 marked
   \"fallback\":true for a refusal naming none — so two refusals compare
   by code. NIL when the IR does not translate."
  (let ((ir (handler-case (cl-xml-vocabularies/parser:parse-xpath text)
              (error (c)
                (return-from qt4-oracle-parser-json
                  (multiple-value-bind (code fallback) (qt::qt3-raised-code-or c "XPST0003")
                    (format nil "{\"h\":\"static-error\",\"a\":[~a]~:[~;,\"fallback\":true~]}"
                            (json-string code) fallback)))))))
    (handler-case (ir->json ir) (error () nil))))

(defun qt4-oracle-entry (tc root set-file text environments)
  "TC's oracle entry, (SET NAME ENV TEXT PARSER XPATH OPERANDS): its body
   TEXT read by both front ends in the case's static context (its
   environment's namespaces, as CASE-JSON binds them), and its assertion
   operands (CASE-EXPECTATION, through EXPRESSION-IR-JSON's sink); its
   environment's selects gathered into ENVIRONMENTS on first use."
  (let ((set-name (subseq set-file 0 (- (length set-file) 4)))
        (xquery-only (qt::qt3-set-xquery-only-p root)))
    (multiple-value-bind (def base-dir env-id) (environment-of tc root set-file)
      (let* ((namespaces (and def (not (eq def :unresolved)) (environment-namespaces def)))
             (*static-namespaces*
               (append (qt::qt3-xpath-route-namespaces
                        (remove "" namespaces :key #'car :test #'equal) xquery-only)
                       cl-xml-vocabularies/dom::+implicit-namespace-bindings+))
             (*default-element-namespace* (or (cdr (assoc "" namespaces :test #'equal)) ""))
             (*oracle-sink* (list nil)))
        (when (and def (not (eq def :unresolved)) (not (nth-value 1 (gethash env-id environments))))
          (let ((*oracle-sink* (list nil)))
            (ignore-errors (environment-json def base-dir))
            (setf (gethash env-id environments) (reverse (car *oracle-sink*)))))
        (let ((parser (qt4-oracle-parser-json text))
              (xpath (xpath-mode-ir-json text))
              (result (qt::qt3-child tc "result")))
          (when result (ignore-errors (case-expectation result)))
          (list set-name (qt::qt3-attr tc "name")
                (and def (not (eq def :unresolved)) env-id)
                text parser xpath (reverse (car *oracle-sink*))
                ;; the static context the body was read in (internal record of 2026-10-30 S6,
                ;; Swift plan-0046 Q5): the environment's namespaces, the
                ;; empty prefix its default element namespace, and whether
                ;; the set is XQuery-only (XQuery's predeclared prefixes)
                namespaces xquery-only))))))

(defun export-qt4-oracle (output &key (verbose t) sets)
  "Write qt4-xpath-oracle.json to OUTPUT (internal record of 2026-10-29 S6): every qt4tests
   case the QT3 driver, pointed at QT4 (CALL-WITH-QT4-CORPUS), finds
   applicable with one test — the XPath-route bodies internal record of 2026-10-28 S5 and
   internal record of 2026-10-29 measured — its expression, the XPath 4.0 mode's IR (\"ir\"),
   src/parser's under :4.0 (\"parser\"), \"same\" when the two JSON texts
   are one (a refusal is its static error by code), and its assertion
   operands read by the XPath 4.0 mode; per environment its selects; the
   corpus it was measured from (data/corpora.sexp's commit and digest); and
   the PARITY line. SETS, set files as QT4-CATALOG-SETS names them
   (\"prod/NamespaceDecl.xml\"), narrows it to those, for a pin. Returns the
   parity as a plist."
  (unless (find-symbol "CALL-WITH-QT4-CORPUS" "CL-XML-VOCABULARIES/TEST")
    (load (asdf:system-relative-pathname :cl-xml-vocabularies "test/gate-40.lisp")))
  (let ((entries '()) (environments (make-hash-table :test #'equal))
        (corpus (funcall (find-symbol "ENTRY" "CORPUS-CACHE") :qt4tests)))
    (funcall
     (find-symbol "CALL-WITH-QT4-CORPUS" "CL-XML-VOCABULARIES/TEST")
     (lambda ()
       (let ((*xpath-mode-reader* 'xq::parse-xpath-40)
             (*catalog-environments* nil)
             (*documents* (make-hash-table :test #'equal))
             (*format-version* 3)
             (*oracle* (list nil)))
         (dolist (set-file (let ((all (funcall (find-symbol "QT4-CATALOG-SETS" "CL-XML-VOCABULARIES/TEST"))))
                             (if sets (remove-if-not (lambda (f) (member f sets :test #'string=)) all) all)))
           (let ((root (cl-xml-vocabularies/dom:document-element (qt::parse-qt3-file set-file))))
             (dolist (tc (qt::qt3-children root "test-case"))
               (let* ((qt::*qt3-current-set-file* set-file)
                      (tests (qt::qt3-children tc "test"))
                      (text (and (= (length tests) 1)
                                 (null (ignore-errors (qt::qt3-case-applicability tc)))
                                 (let ((q (ignore-errors (qt::qt3-test-query (first tests)))))
                                   (and q (string-trim '(#\Space #\Tab #\Newline #\Return) q))))))
                 (when text
                   (push (qt4-oracle-entry tc root set-file text environments) entries)))))))))
    (setf entries (nreverse entries))
    (let ((cases 0) (parser-reads 0) (same 0) (refused-both 0) (codes-differ 0)
          (refused-xpath 0) (refused-parser 0) (read-differ 0) (untranslated 0)
          (operands 0) (operands-same 0) (selects 0) (selects-same 0) (differ '()))
      (dolist (e entries)
        (destructuring-bind (set name env text parser xpath ops namespaces xquery-only) e
          (declare (ignore env text namespaces xquery-only))
          (incf cases)
          (let ((pe (static-error-json-p parser)) (xe (static-error-json-p xpath)))
            (unless pe (incf parser-reads))
            (cond ((or (null parser) (null xpath)) (incf untranslated))
                  ((and pe xe) (if (equal parser xpath) (incf refused-both) (incf codes-differ)))
                  (pe (incf refused-parser))
                  (xe (incf refused-xpath))
                  ((equal parser xpath) (incf same))
                  (t (incf read-differ))))
          (unless (and parser (equal parser xpath))
            (push (format nil "~a/~a" set name) differ))
          (dolist (o ops)
            (incf operands)
            (if (equal (second o) (third o))
                (incf operands-same)
                (push (format nil "~a/~a operand" set name) differ)))))
      (let ((ids (sort (loop for k being the hash-keys of environments collect k) #'string<)))
        (dolist (id ids)
          (dolist (s (gethash id environments))
            (incf selects)
            (if (equal (second s) (third s))
                (incf selects-same)
                (push (format nil "environment ~a select" id) differ))))
        (flet ((exprs (list)
                 (format nil "[~{~a~^,~}]"
                         (mapcar (lambda (o) (format nil "{\"text\":~a,\"ir\":~a}"
                                                     (json-string (first o)) (or (third o) "null")))
                                 list))))
          (ensure-directories-exist output)
          (with-open-file (out output :direction :output :if-exists :supersede
                                      :if-does-not-exist :create :external-format :utf-8)
            ;; every member after the first on a line of its own: THE HEADER
            ;; LAYOUT RULE, tools/export-manifest.lisp (internal record of 2026-10-31 S3)
            (format out "{\"format\":\"qt4-xpath-oracle\",~%\"version\":4,~%\"grammar\":\"xpath-40\",~%\"start\":\"XPath\",~%")
            (format out "\"corpus\":{\"name\":\"qt4tests\",\"upstream\":~a,\"commit\":~a,\"digest\":~a},~%"
                    (json-string (getf corpus :upstream)) (json-string (getf corpus :commit))
                    (json-string (getf corpus :digest)))
            (format out "\"parity\":{\"against\":\"src/parser under 4.0\",\"cases\":~d,\"parser-reads\":~d,\"cases-same\":~d,\"read-same\":~d,\"refused-both\":~d,\"refused-both-codes-differ\":~d,\"refused-by-xpath-40\":~d,\"refused-by-parser\":~d,\"read-differ\":~d,\"untranslated\":~d,\"operands\":~d,\"operands-same\":~d,\"selects\":~d,\"selects-same\":~d,\"differ\":[~{~a~^,~}]},~%"
                    cases parser-reads (+ same refused-both) same refused-both codes-differ refused-xpath refused-parser
                    read-differ untranslated operands operands-same selects selects-same
                    (mapcar #'json-string (reverse differ)))
            (format out "\"environments\":{~%~{~a~^,~%~}},~%"
                    (loop for id in ids
                          collect (format nil "~a:~a" (json-string id) (exprs (gethash id environments)))))
            (format out "\"cases\":[~%~{~a~^,~%~}~%]}~%"
                    (loop for (set name env text parser xpath ops namespaces xquery-only) in entries
                          collect (format nil "{\"name\":~a,\"set\":~a,\"env\":~a,\"expr\":~a,\"ir\":~a,\"parser\":~a,\"same\":~:[false~;true~],\"operands\":~a,\"namespaces\":[~{~a~^,~}],\"xquery-only\":~:[false~;true~]}"
                                          (json-string name) (json-string set)
                                          (if env (json-string env) "null")
                                          (json-string text)
                                          (or xpath "null") (or parser "null")
                                          (and parser (equal parser xpath)) (exprs ops)
                                          ;; as ENVIRONMENT-JSON writes an environment's
                                          (loop for (p . u) in namespaces
                                                collect (format nil "[~a,~a]" (json-string p) (json-string u)))
                                          xquery-only))))))
        (let ((parity (list :cases cases :parser-reads parser-reads
                            :cases-same (+ same refused-both) :read-same same
                            :refused-both refused-both :refused-both-codes-differ codes-differ
                            :refused-by-xpath-40 refused-xpath :refused-by-parser refused-parser
                            :read-differ read-differ :untranslated untranslated
                            :operands operands :operands-same operands-same
                            :selects selects :selects-same selects-same)))
          (when verbose
            (format t "~&exported ~a qt4tests XPath-route case bodies to ~a: ~s~%"
                    cases (file-namestring output) parity))
          parity))))

(defun export-qt4-universe (output &key (verbose t) sets outside)
  "Write qt4-universe.json to OUTPUT (internal record of 2026-10-30 S6; Swift plan-0046 Q6):
   the qt4tests universe a port's 4.0 evaluation is measured against —
   every applicable qt4tests case the CL engine passes on the XPath route
   that needs no schema, EXPORT-CASES' rules and shape (version 3,
   subset \"qt4-universe\") with the QT3 driver pointed at QT4
   (CALL-WITH-QT4-CORPUS). This is plan-0046's emit-qt4-universe.lisp
   brought into the exporter: at 98ae45c8 it writes that script's file
   byte for byte (fb194c25…, 30,298 cases; measured here, the script
   itself reconstructed from its QUESTIONS 6). SETS, as QT4-CATALOG-SETS
   names them, narrows it, for a pin. OUTSIDE writes the applicable cases
   CL does not pass instead (EXPORT-CASES :OUTSIDE; internal record of 2026-11-18, decision
   620), subset \"qt4-outside-universe\". Returns (VALUES written read)."
  (unless (find-symbol "CALL-WITH-QT4-CORPUS" "CL-XML-VOCABULARIES/TEST")
    (load (asdf:system-relative-pathname :cl-xml-vocabularies "test/gate-40.lisp")))
  (funcall (find-symbol "CALL-WITH-QT4-CORPUS" "CL-XML-VOCABULARIES/TEST")
           (lambda ()
             (export-cases :sets (or sets (funcall (find-symbol "QT4-CATALOG-SETS" "CL-XML-VOCABULARIES/TEST")))
                           :output output :verbose verbose :outside outside
                           :subset (if outside "qt4-outside-universe" "qt4-universe")))))

(defparameter +excluded-cases+
  '(("fn/transform" "fn-transform-27"
     "Its verdict is decided by the clock, not by the engine: it compares the current-dateTime() two fn:transform compilations read into a static variable (`Slow the transform down a bit to ensure the times are different', the corpus's 2021 note) and expects false, so a run passes it only when the clock moved between them. Rust plan-0049 F1: 22,503 cases on one machine's first run, 22,502 on its second and on another machine's. Out of the universe by name, in every run (internal record of 2026-10-30 S5); the same body in qt4tests."))
  "(SET NAME REASON) for each case kept out of an exported universe BY NAME,
   whatever its verdict, because its membership would otherwise depend on
   the run (Rust plan-0049 P3a, R-C3; the orchestrator chose exclusion over
   a booked verdict, 2026-10-30). SET is the set file without `.xml', in
   either corpus. Each is counted in the parity as excluded and named in the
   header's \"excluded\" with its reason.")

(defun excluded-case (set-file name)
  "The +EXCLUDED-CASES+ row of case NAME in SET-FILE (`fn/transform.xml'), or NIL."
  (let ((set (subseq set-file 0 (- (length set-file) 4))))
    (find-if (lambda (x) (and (string= (first x) set) (string= (second x) name)))
             +excluded-cases+)))

(defun environment-variables-json ()
  "The run's environment variables as a JSON object, name to value, in the
   order of the constant the QT3 driver binds as FN::*ENVIRONMENT-VARIABLES*
   for every case (TEST::+QT3-ENVIRONMENT-VARIABLES+: QTTEST 42, QTTEST2
   other, QTTESTEMPTY empty) — read from that constant, the one owner, so
   the export cannot say other than what the cases were run with. A
   constant of the run, not of a case, so it crosses once per file, as the
   version-3 header's \"environment-variables\" (internal record of 2026-11-14, decision of 2026-11-09;
   additive, decision of 2026-11-09) and since internal record of 2026-11-15 (decision of 2026-11-14) the version-4
   XQuery file's too, both by WRITE-ENVIRONMENT-VARIABLES-MEMBER: a port
   running environment-variable-005..007 from the export reads them there
   (internal record of 2026-11-14 Q3)."
  (format nil "{~{~a~^,~}}"
          (loop for (name . value) in qt::+qt3-environment-variables+
                collect (format nil "~a:~a" (json-string name) (json-string value)))))

(defun write-environment-variables-member (out)
  "Write the header member \"environment-variables\" — ENVIRONMENT-VARIABLES-JSON,
   the driver's constant — to OUT as a line of its own ending in `,' (THE
   HEADER LAYOUT RULE, tools/export-manifest.lisp). THE ONE WRITER of it:
   EXPORT-CASES' version-3 header (internal record of 2026-11-14, decision of 2026-11-09) and
   EXPORT-XQUERY-CASES' version-4 header (internal record of 2026-11-15, decision of 2026-11-14), so the
   XQuery file says what the XPath files say. Additive in both (decision
   373): a reader that knows no more passes it by."
  (format out "\"environment-variables\":~a,~%" (environment-variables-json)))

(defun outside-verdict (verdict)
  "CL's XPath-route VERDICT on a case outside the universe, as the \"cl\"
   member writes it (internal record of 2026-11-18, decision of 2026-11-18): \"fail\" or \"skip\", the
   driver's word for any other."
  (case verdict
    (:fail "fail")
    (:skip "skip")
    (t (string-downcase (symbol-name verdict)))))

;;; ===================================================================
;;; Export
;;; ===================================================================

(defun export-cases (&key sets (output *output-file*) (subset "universe") (verbose t)
                          (version +format-version+) oracle outside)
  "Write the QT3 XPath universe of SETS (test-set files, with or without
   `.xml'; every catalogue set when NIL) to OUTPUT as JSON of VERSION, 3
   by default or 2 for a reader that knows no more (+FORMAT-VERSION+).

   THE UNIVERSE (plan-0014 S1): a case is in it when the CL engine
   passes it on the XPath route (UNIVERSE-VERDICTS) and it needs no
   schema (NEEDS-SCHEMA-P) — the cases an XPath 3.1 processor without
   schema awareness can be held to, measured rather than chosen. Until
   2026-10-26 the hand list of sets, and the environments and assertions
   the bridge modelled, chose the denominator; now a case of the universe
   is written whatever it needs, and what the bridge cannot express is
   named on the case (CASE-JSON) for the consumer to count.

   ORACLE, a pathname, also writes there the oracle file, the XPath
   mode's IR of the same cases with its parity line (WRITE-ORACLE,
   internal record of 2026-10-28 S1); OUTPUT is written as without it.

   OUTSIDE true writes the other side of the same line (internal record of 2026-11-18,
   decision of 2026-11-18): every applicable case, not excluded by name and needing
   no schema, that the CL engine judges on the XPath route and does NOT
   pass — the cases a port was never shown — each with CL's verdict as
   \"cl\" (OUTSIDE-VERDICT), so a port can be right where CL is wrong. The
   passed cases are then the skipped bucket, and a case the route never
   judged is counted apart and not written: its body is XQuery, which the
   XPath parser refuses and the XQuery band judges (at 1e38a50f every one of
   QT3's 2,154 is in qt3-xquery-cases.json, a case CL passes there). The
   parity holds as before.

   Returns (VALUES written read)."
  (let* ((sets (if sets
                   (mapcar (lambda (s) (if (search ".xml" s) s (format nil "~a.xml" s))) sets)
                   (loop for family in '("app" "array" "fn" "map" "math" "misc" "op" "prod" "xs")
                         append (qt::qt3-catalog-sets family))))
         (*documents* (make-hash-table :test #'equal))
         (*format-version* (if (member version '(2 3))
                               version
                               (error "qt3-export: no version ~s (2 or 3)" version)))
         (environments (make-hash-table :test #'equal))
         (*oracle* (and oracle (list nil)))
         (*oracle-environments* (and oracle (make-hash-table :test #'equal)))
         (entries '())
         (seen 0) (written 0) (unsupported 0)
         (skipped-na 0) (skipped-unpassed 0) (skipped-schema 0) (skipped-unjudged 0) (missing-sets 0)
         (excluded '()))
    (dolist (set-file sets)
      (if (not (probe-file (qt::qt3-path set-file)))
          (progn (incf missing-sets)
                 (when verbose (format t "~&  (no such set: ~a)~%" set-file)))
          (let* ((verdicts (universe-verdicts set-file))
                 (root (cl-xml-vocabularies/dom:document-element (qt::parse-qt3-file set-file)))
                 (xquery-only (qt::qt3-set-xquery-only-p root))
                 (set-collations (qt::qt3-set-default-collations root))
                 ;; once per set, as the driver reads it (internal record of 2026-11-09 S3)
                 (set-language (qt::qt3-default-language-dependency root)))
            (dolist (tc (qt::qt3-children root "test-case"))
              (incf seen)
              (let ((name (qt::qt3-attr tc "name")))
                (cond
                  ((qt::qt3-case-applicability tc) (incf skipped-na))
                  ;; by name, before the verdict is asked (+EXCLUDED-CASES+)
                  ((excluded-case set-file name)
                   (push (excluded-case set-file name) excluded))
                  ((if outside
                       (eq (gethash name verdicts) :pass)
                       (not (eq (gethash name verdicts) :pass)))
                   (incf skipped-unpassed))
                  ;; never judged on the route: an XQuery body the XPath
                  ;; parser refuses, which the XQuery band judges instead
                  ((and outside (null (gethash name verdicts))) (incf skipped-unjudged))
                  ((needs-schema-p tc (environment-of tc root set-file)) (incf skipped-schema))
                  (t
                   (let ((json (case-json tc root set-file environments
                                          :xquery-only xquery-only
                                          :set-collations set-collations
                                          :set-language set-language
                                          :cl (and outside
                                                   (outside-verdict (gethash name verdicts))))))
                     (when (search "\"unsupported\":" json) (incf unsupported))
                     (push json entries)
                     (incf written)))))))))
    (ensure-directories-exist output)
    (with-open-file (out output :direction :output :if-exists :supersede
                                :if-does-not-exist :create :external-format :utf-8)
      ;; every member after the first on a line of its own: THE HEADER
      ;; LAYOUT RULE, tools/export-manifest.lisp (internal record of 2026-10-31 S3)
      (format out "{\"format\":\"qt3-ir-cases\",~%\"version\":~d,~%\"subset\":~a,~%\"corpus\":~a,~%"
              *format-version* (json-string subset)
              (json-string (car (last (pathname-directory qt::*qt3-base-path*)))))
      (format out "\"virtual-root\":~a,~%" (json-string +virtual-root+))
      ;; additive (internal record of 2026-10-30 S5): the cases out by name, each with its
      ;; reason; version 2's header as it was, for a reader that knows no more
      (when (>= *format-version* 3)
        (format out "\"excluded\":[~{~a~^,~}],~%"
                (loop for (set name reason) in (reverse excluded)
                      collect (format nil "{\"set\":~a,\"name\":~a,\"reason\":~a}"
                                      (json-string set) (json-string name) (json-string reason))))
        ;; additive (internal record of 2026-11-14, decision of 2026-11-09): the run's environment
        ;; variables, the driver's own constant (ENVIRONMENT-VARIABLES-JSON),
        ;; by its one writer (internal record of 2026-11-15)
        (write-environment-variables-member out))
      (format out "\"documents\":{~%")
      (let ((first t))
        (dolist (rel (sort (loop for k being the hash-keys of *documents* collect k) #'string<))
          (format out "~:[,~%~;~]~a:{\"base64\":\"~a\"}" first (json-string rel)
                  (base64-file (gethash rel *documents*)))
          (setf first nil)))
      (format out "},~%\"environments\":{~%")
      (let ((first t))
        (dolist (id (sort (loop for k being the hash-keys of environments collect k) #'string<))
          (format out "~:[,~%~;~]~a:~a" first (json-string id) (gethash id environments))
          (setf first nil)))
      (format out "},~%\"cases\":[~%~{~a~^,~%~}~%]}~%" (nreverse entries)))
    (when verbose
      (format t "~&exported ~a case~:P (~a with a named unsupported part) to ~a~%"
              written unsupported (file-namestring output))
      (format t "  ~:[outside the universe~;not written~]: ~a not applicable, ~a excluded by name, ~a ~:[not ~;~]passed by CL on the ~
                 XPath route, ~@[~a never judged on it (XQuery bodies), ~]~a needing a schema~@[; ~a set~:P missing~]~%"
              outside skipped-na (length excluded) skipped-unpassed outside
              (and outside skipped-unjudged) skipped-schema
              (and (plusp missing-sets) missing-sets))
      (format t "  ~a environment~:P, ~a document~:P~%"
              (hash-table-count environments) (hash-table-count *documents*)))
    (when oracle
      (let ((parity (write-oracle oracle (reverse (car *oracle*)) *oracle-environments*)))
        (when verbose
          (format t "  oracle ~a: case bodies ~a/~a the same (~a refused by both, codes differing), ~
                     operands ~a/~a, selects ~a/~a~%"
                  (file-namestring oracle)
                  (getf parity :cases-same) (getf parity :cases) (getf parity :refused-both-codes-differ)
                  (getf parity :operands-same) (getf parity :operands)
                  (getf parity :selects-same) (getf parity :selects)))))
    ;; PARITY. Every test-case read is written or counted in one of the
    ;; skip buckets: a case that falls through silently shrinks the
    ;; denominator downstream and RAISES the apparent pass rate — the one
    ;; direction a conformance number must not be able to drift in.
    ;; Checked here as well as in the consumer's harness, because a case
    ;; can be lost at either end and the two counts are independent.
    (let ((accounted (+ written skipped-na (length excluded) skipped-unpassed skipped-schema
                       skipped-unjudged)))
      (when verbose
        (format t "  parity: ~a/~a test-cases accounted for~a~%"
                accounted seen (if (= accounted seen) " OK" " *** MISMATCH ***")))
      (unless (= accounted seen)
        (error "qt3-export parity failure: read ~a test-cases but accounted for ~a"
               seen accounted)))
    (values written seen)))

(defun export-sets (&key (sets *sets*) (output *output-file*) (verbose t)
                         (version +format-version+))
  "The hand list *SETS* — the quick subset — through EXPORT-CASES: the
   universe's cases in those sets, with the same rules as the whole."
  (export-cases :sets sets :output output :subset "hand" :verbose verbose :version version))

;;; ===================================================================
;;; The XQuery cases (version 4, internal record of 2026-10-28 S3)
;;; ===================================================================
;;;
;;; The ports parse XQuery once they have the reader (docs/backlog/
;;; port-front-ends.xhtml), so the cases the CL engine passes in its
;;; XQuery band cross too, with the READER's IR: the parity target of a
;;; port's generated parser. They go into a file of their own,
;;; qt3-xquery-cases.json, and leave the XPath files as version 3 wrote
;;; them, because a version-3 reader refuses any other version at the
;;; header (Rust's Export::parse, internal record of 2026-10-28 H4).

(defparameter +export-version+ 4
  "The version EXPORT-ALL writes by default. 4 (internal record of 2026-10-28, 2026-10-28) is
   3's three XPath files, unchanged and still labelled 3, and beside them
   qt3-xquery-cases.json (labelled 4) and the grammar the reader reads,
   xquery-grammar-31.json and xquery-grammar-40.json
   (tools/emit-xquery-grammar.lisp). :VERSION 3 or 2 writes what that
   version wrote, and nothing else.")

(defun xquery-band-sets ()
  "The sets whose XQuery band is on, in the gate's order: the gated
   *QT3-XQUERY-BAND-SETS* (the XQuery-only sets among them), then the sets
   RUN-QT3-XQUERY-BAND-BOOKED runs with the band on."
  (remove-duplicates (append qt::*qt3-xquery-band-sets*
                             (mapcar #'first qt::*qt3-xquery-band-booked*))
                     :test #'string= :from-end t))

(defun xquery-verdicts (set-file)
  "The CL driver's XQuery-band verdict on every case of SET-FILE that ran
   in the band, as a table from case name to :PASS / :FAIL / :SKIP —
   RUN-QT3-TEST-SET with the band on and *QT3-BAND-OUTCOME-LOG* bound,
   UNIVERSE-VERDICTS' counterpart. A case missing from it did not run in
   the band (the XPath route took it, or it was skipped)."
  (let ((log (list nil))
        (table (make-hash-table :test #'equal)))
    (let ((qt::*qt3-run-xquery-band* t)
          (qt::*qt3-band-outcome-log* log)
          (*standard-output* (make-broadcast-stream)))
      (handler-case (qt::run-qt3-test-set set-file) (error () nil)))
    (dolist (entry (car log) table)
      (setf (gethash (second entry) table) (third entry)))))

(defparameter +stamp-heads+
  '(:serialization-parameters :construction-mode :import-schemas :static-base-uri
    :default-collation :default-order-empty :element-namespace-fixed
    :default-element-namespace :decimal-formats :copy-namespaces :revalidation)
  "The heads of the static-context stamps a module's IR wears, each (HEAD
   VALUE INNER), outermost first (XQ::MODULE-EXPRESSION-STAMP). Their
   values are settings, not IR, so a row carries them once as \"settings\"
   and the IR without them (PEEL-STAMPS). :REVALIDATION, XQUF 3.0 §3.1's
   revalidation mode, joined with internal record of 2026-11-23: a row whose module declares
   one carries it as the setting \"revalidation\".")

(defparameter +carried-stamp-heads+ '(:prolog-namespaces)
  "Stamps a module's IR wears whose value a row already carries in a member
   of its own, so PEEL-STAMPS takes them off and records nothing: since
   internal record of 2026-11-05 S3, (:PROLOG-NAMESPACES BINDINGS IR) (XQ::PROLOG-NAMESPACES-STAMP),
   whose bindings are the row's \"namespaces\". Unpeeled, it hid the
   (:MAIN-MODULE …) inside it from MODULE-JSON-FIELDS, which wrote the whole
   module through IR->JSON: a declared variable without its value, a
   declared function as an fn: call, the row without its \"prolog\",
   \"settings\", \"externals\" and \"reads\" (Rust plan-0093, Swift plan-0094;
   internal record of 2026-11-06 S1). Every head the reader's stamp producers write is in this
   list or in +STAMP-HEADS+, or is :LANGUAGE-VERSION, which
   MODULE-JSON-FIELDS takes off first (TEST-PLAN-0096-STAMP-HEADS).")

(defun peel-stamps (ir)
  "IR without its stamp chain, and the chain as a plist in its order (a
   +CARRIED-STAMP-HEADS+ stamp peeled and left out)."
  (let ((settings '()))
    (loop while (and (consp ir) (or (member (first ir) +stamp-heads+)
                                    (member (first ir) +carried-stamp-heads+)))
          do (unless (member (first ir) +carried-stamp-heads+)
               (push (first ir) settings)
               (push (second ir) settings))
             (setf ir (third ir)))
    (values ir (nreverse settings))))

(defun datum-json (datum)
  "A setting's value as JSON, kept whole: a string, an integer, true for T,
   null for NIL, a keyword or a symbol by its name (Q{uri}local for a
   name in a namespace), a proper list an array, a dotted pair [car, cdr]."
  (cond ((null datum) "null")
        ((eq datum t) "true")
        ((stringp datum) (json-string datum))
        ((integerp datum) (format nil "~d" datum))
        ((floatp datum) (json-double datum))
        ((keywordp datum) (json-string (string-downcase (symbol-name datum))))
        ((symbolp datum) (json-string (cl-xml-vocabularies/eqname:name-string datum)))
        ((and (consp datum) (alexandria:proper-list-p datum))
         (format nil "[~{~a~^,~}]" (mapcar #'datum-json datum)))
        ((consp datum) (format nil "[~a,~a]" (datum-json (car datum)) (datum-json (cdr datum))))
        (t (error 'untranslatable :form datum))))

(defun settings-json (settings)
  "A stamp plist (PEEL-STAMPS) as a JSON object, its heads as keys; NIL
   when there are none."
  (and settings
       (format nil "{~{~a~^,~}}"
               (loop for (head value) on settings by #'cddr
                     collect (format nil "~a:~a" (json-string (string-downcase (symbol-name head)))
                                     (datum-json value))))))

(defvar *module-settings* nil
  "A cell (CONS) whose CAR is the per-expression stamp plist of the module
   being written, :UNSET until its first stamped expression is peeled. A
   declaration's expression carries the same stamps as the body
   (XQ::MODULE-DECLARATIONS); one that differs is refused rather than
   written under the wrong settings (DECLARED-EXPRESSION-JSON).")

(defun declared-expression-json (ir)
  "IR, an expression of a declaration (an initializer, a function body, a
   context value, a default), as IR->JSON writes it, its stamps peeled and
   checked against the module's (*MODULE-SETTINGS*)."
  (multiple-value-bind (inner settings) (peel-stamps ir)
    (cond ((eq (car *module-settings*) :unset) (setf (car *module-settings*) settings))
          ((not (equal settings (car *module-settings*)))
           (error 'untranslatable :form (list :stamps settings))))
    (ir->json inner)))

(defun function-name-json (name)
  "A declared function's name as the reader writes it — (PREFIX LOCAL), a
   PREFIX that is a string or the parser's (:URI u) — as
   `\"local\":…,\"uri\":…' (RESOLVED-FIELDS), the prefix kept when it has
   one."
  (destructuring-bind (prefix local) (if (stringp name) (list nil name) name)
    (format nil "\"local\":~a,~a~@[,\"prefix\":~a~]"
            (json-string local) (resolved-fields prefix +fn-uri+)
            (and (stringp prefix) (json-string prefix)))))

(defun parameter-json (parameter)
  "A declared function's parameter, NAME or (NAME :type T [:default E]), as
   {\"name\", \"type\", \"default\"}."
  (destructuring-bind (name &key type (default nil default-p))
      (if (consp parameter) parameter (list parameter))
    (format nil "{\"name\":~a~@[,\"type\":~a~]~@[,\"default\":~a~]}"
            (variable-name-json name) (and type (ir->json type))
            (and default-p (declared-expression-json default)))))

(defun annotation-json (annotation)
  "An annotation as the reader keeps it, ((URI . LOCAL) literal…), as
   {\"uri\", \"local\", \"a\": [literals]}."
  (destructuring-bind ((uri . local) &rest values) annotation
    (format nil "{\"uri\":~a,\"local\":~a,\"a\":[~{~a~^,~}]}"
            (json-string uri) (json-string local) (mapcar #'ir->json values))))

(defun declaration-json (decl)
  "One prolog declaration of the reader's module IR as a JSON object:
     (:variable NAME . keys)        {\"h\":\"var-decl\", \"name\", …}
     (:function NAME . keys)        {\"h\":\"function-decl\", \"local\", \"uri\", …}
     (:context-item-decl . keys)    {\"h\":\"context-item-decl\", …}
     (:import-module P URI AT)      {\"h\":\"import-module\", \"prefix\", \"uri\", \"at\"}
   the keys :=, :body and :value expressions (\"value\", \"body\"), :type and
   :return-type sequence types, :params, :annotations, :private and
   :external (true, with the variable's \"default\" when it has one). A
   kind or a key this does not know is UNTRANSLATABLE — the case is
   written with its reason, never with the declaration half read."
  (labels ((keys-json (plist)
             (loop for (key value) on plist by #'cddr
                   collect (case key
                             ((:= :value) (format nil "\"value\":~a" (declared-expression-json value)))
                             (:body (format nil "\"body\":~a" (declared-expression-json value)))
                             (:type (format nil "\"type\":~a" (ir->json value)))
                             (:return-type (format nil "\"return-type\":~a" (ir->json value)))
                             (:params (format nil "\"params\":[~{~a~^,~}]" (mapcar #'parameter-json value)))
                             (:annotations (format nil "\"annotations\":[~{~a~^,~}]"
                                                   (mapcar #'annotation-json value)))
                             (:private (format nil "\"private\":~:[false~;true~]" value))
                             (:external (if (or (null value) (eq value t))
                                            "\"external\":true"
                                            (format nil "\"external\":true,\"default\":~a"
                                                    (declared-expression-json value))))
                             (t (error 'untranslatable :form (list (first decl) key)))))))
    (case (and (consp decl) (first decl))
      (:variable
       (format nil "{\"h\":\"var-decl\",\"name\":~a~{,~a~}}"
               (variable-name-json (second decl)) (keys-json (cddr decl))))
      (:function
       (format nil "{\"h\":\"function-decl\",~a~{,~a~}}"
               (function-name-json (second decl)) (keys-json (cddr decl))))
      (:context-item-decl
       (format nil "{\"h\":\"context-item-decl\"~{,~a~}}" (keys-json (rest decl))))
      (:import-module
       (destructuring-bind (prefix uri locations) (rest decl)
         (format nil "{\"h\":\"import-module\",\"prefix\":~a,\"uri\":~a,\"at\":[~{~a~^,~}]}"
                 (if prefix (json-string prefix) "null") (json-string uri)
                 (mapcar #'json-string locations))))
      (t (error 'untranslatable :form decl)))))

(defun module-json-fields (ir)
  "The reader's IR of a module as the JSON members a row carries, a list of
   `\"key\":json' strings, and the body's JSON (NIL for a library module) —
   (VALUES members body). The IR is, outermost first: a 4.0 module's
   (:LANGUAGE-VERSION :4.0 X) (XQ::MAIN-MODULE-LANGUAGE-STAMP), the stamp
   chain (+STAMP-HEADS+), then (:MAIN-MODULE :prolog DECLS :body BODY),
   (:MODULE :prefix :uri :prolog DECLS) for a library, or the body alone
   when the prolog declares nothing. The members: \"language\", \"settings\"
   (every stamp, module-wide and per-expression, once — a library's, which
   has no body, the stamps its declarations carry, written since internal record of 2026-11-25,
   decision of 2026-11-25, so a consumer knows its static context: until then a
   library's settings were peeled and written nowhere), \"library\" (its
   prefix and URI), \"prolog\" (DECLARATION-JSON each) and \"externals\" —
   the names of the external variables and whether the context item is
   external, what a consumer binds from the environment's params."
  (let ((language nil))
    (when (and (consp ir) (eq (first ir) :language-version))
      (setf language (second ir) ir (third ir)))
    (multiple-value-bind (inner top) (peel-stamps ir)
      (let* ((main (and (consp inner) (eq (first inner) :main-module)))
             (library (and (consp inner) (eq (first inner) :module)))
             (prolog (and (or main library) (getf (rest inner) :prolog)))
             (*module-settings* (list :unset))
             (body nil)
             (settings top))
        (cond (main (multiple-value-bind (b per) (peel-stamps (getf (rest inner) :body))
                      (setf body (ir->json b)
                            settings (append top per)
                            (car *module-settings*) per)))
              (library)
              (t (setf body (ir->json inner))))
        (let ((declarations (mapcar #'declaration-json prolog))
              (externals (flet ((external-p (plist)
                                  (loop for (key) on plist by #'cddr thereis (eq key :external))))
                           (loop for d in prolog
                                 when (and (consp d) (eq (first d) :variable) (external-p (cddr d)))
                                   collect (variable-name-json (second d))
                                 when (and (consp d) (eq (first d) :context-item-decl) (external-p (rest d)))
                                   collect (json-string ".")))))
          ;; a library's settings are the stamps its declarations carry,
          ;; the plist DECLARED-EXPRESSION-JSON held each of them to
          ;; (internal record of 2026-11-25, decision of 2026-11-25); none when no declaration carries an
          ;; expression
          (when (and library (not (eq (car *module-settings*) :unset)))
            (setf settings (car *module-settings*)))
          (values
           (remove nil
                   (list (and language (format nil "\"language\":~a" (json-string (string-trim ":" (princ-to-string language)))))
                         (and settings (format nil "\"settings\":~a" (settings-json settings)))
                         (and library (format nil "\"library\":{\"prefix\":~a,\"uri\":~a}"
                                              (json-string (getf (rest inner) :prefix))
                                              (json-string (getf (rest inner) :uri))))
                         (and prolog (format nil "\"prolog\":[~{~a~^,~}]" declarations))
                         (and externals (format nil "\"externals\":[~{~a~^,~}]" externals))))
           body))))))

(defun reader-namespaces (module-namespaces environment-namespaces &optional ir)
  "The statically known namespaces a query read by the reader is written
   in: the environment's, then the prolog's own (PARSE-XQUERY's second
   value, merged under the environment's as EVAL-QT3-XQUERY-CASE merges
   them), then XQuery's predeclared prefixes and XPath's implicit ones.
   When IR is a library module's, (:MODULE :prefix p :uri u …), its own
   prefix comes first: the reader binds it first (its [4] LibraryModule
   action), and PARSE-XQUERY's second value does not carry it."
  (append environment-namespaces
          (and (consp ir) (eq (first ir) :module)
               (list (cons (getf (rest ir) :prefix) (getf (rest ir) :uri))))
          module-namespaces
          (xq::xquery-predeclared-namespaces)
          cl-xml-vocabularies/dom::+implicit-namespace-bindings+))

(defun case-modules-json (tc set-file)
  "TC's <module uri file/> elements — the library modules the driver
   locates for an `import module' (QT3-MODULE-LOCATIONS) — as a JSON
   array, or NIL when it has none: per module its target namespace, its
   file (a document of the export, read as bytes) and the reader's IR of
   it (MODULE-JSON-FIELDS), or \"refused\" with the code the reader raised
   (QT3-RAISED-CODE-OR, the reader bare: internal record of 2026-11-26) — for a refusal naming
   none (a module file the corpus lacks), the condition's type, marked
   \"fallback\":true."
  (let ((dir (directory-namestring (qt::qt3-path set-file))))
    (and (qt::qt3-children tc "module")
         (format nil "[~{~a~^,~}]"
                 (loop for m in (qt::qt3-children tc "module")
                       for file = (qt::qt3-attr m "file")
                       for path = (merge-pathnames file dir)
                       collect (format nil "{\"uri\":~a,\"file\":~a,~a}"
                                       (json-string (or (qt::qt3-attr m "uri") ""))
                                       (document-ref file dir)
                                       (handler-case
                                           (multiple-value-bind (ir namespaces)
                                               (cl-xml-vocabularies/xquery:parse-xquery
                                                (uiop:read-file-string path :external-format :utf-8))
                                             (let ((*static-namespaces* (reader-namespaces namespaces nil ir)))
                                               (format nil "\"module\":{~{~a~^,~}}" (module-json-fields ir))))
                                         (error (c)
                                           (multiple-value-bind (code fallback)
                                               (qt::qt3-raised-code-or c (string-downcase (symbol-name (type-of c))))
                                             (format nil "\"module\":null,\"refused\":~a~:[~;,\"fallback\":true~]"
                                                     (json-string code) fallback))))))))))

(defun band-dependencies-json (tc)
  "What the XQuery band reads of TC's dependencies and its set's beyond
   APPLIED-DEPENDENCIES-JSON, as `\"key\":json' members: \"spec\", the spec
   value the case declares or else its set's (XQ10+, XQ31 …, which put
   the case in the band), and \"features\", every feature dependency of
   the case and its set that is not satisfied=\"false\" (moduleImport,
   staticTyping, serialization …), in order, once each."
  (let* ((set (cl-xml-vocabularies/dom:parent-node tc))
         (own (qt::qt3-children tc "dependency"))
         (inherited (qt::qt3-children set "dependency"))
         (spec (flet ((spec-of (deps)
                        (loop for d in deps when (equal (qt::qt3-attr d "type") "spec")
                              return (qt::qt3-attr d "value"))))
                 (or (spec-of own) (spec-of inherited))))
         (features (remove-duplicates
                    (loop for d in (append own inherited)
                          when (and (equal (qt::qt3-attr d "type") "feature")
                                    (not (equal (qt::qt3-attr d "satisfied") "false")))
                            collect (qt::qt3-attr d "value"))
                    :test #'equal :from-end t)))
    (remove nil (list (and spec (format nil "\"spec\":~a" (json-string spec)))
                      (and features (format nil "\"features\":~a"
                                            (format nil "[~{~a~^,~}]" (mapcar #'json-string features))))))))

(defun parameter-document-ref (ir static-base)
  "The file the output:parameter-document of a main module's IR names,
   registered in *DOCUMENTS* by its path under the corpus, as its JSON
   string, or NIL when the module declares none (or names an absolute
   URI, or a file the corpus lacks). XQuery 3.1 §2.2.4 Serialization:
   the value `is treated as a URI literal' and `the value is a location
   hint'; the processor reads it where the result is serialized
   (XQ::SERIALIZE-QUERY-RESULT, PARAMETER-DOCUMENT-PARAMETERS). The hint
   is resolved against STATIC-BASE, the query's own file
   (QT3-QUERY-STATIC-BASE), as a port's loader resolves a module hint
   against the row's \"base\", so the document is where that loader
   already reads: the export's \"documents\" (internal record of 2026-12-07, decision of 2026-12-07;
   until then the Rust port carried the seven files as a supplement,
   its internal record of 2026-12-06 F1)."
  (let ((hint (cdr (assoc "parameter-document"
                          (cl-xml-vocabularies/xquery::query-serialization-parameters ir)
                          :test #'equal))))
    (and (stringp hint) (plusp (length hint))
         (not (cl-xml-vocabularies/fn::parse-uri-scheme hint))
         (let ((ref (document-ref hint (directory-namestring static-base))))
           (and (string/= ref "null") ref)))))

(defun xquery-case-json (tc root set-file environments &key set-collations set-language parameter-documents)
  "One case of the XQuery universe as JSON, in CASE-JSON's row shape —
   name, set, expr, env, base, xpath10, default-collation, dependencies,
   reads, ir, expect, unsupported — with what an XQuery case needs beside
   it: \"spec\" and \"features\" (BAND-DEPENDENCIES-JSON); \"route\", the
   front end the CL band read it with (\"xqueryx\" when the corpus ships
   its XQueryX file, else \"reader\"), so a consumer knows which reading
   the CL verdict is of; the prolog's \"namespaces\"; the members
   MODULE-JSON-FIELDS writes (language, settings, library, prolog,
   externals); and \"modules\" (CASE-MODULES-JSON). \"ir\" is the READER's
   IR of the query body (XQ:PARSE-XQUERY, under the case's XML version),
   written by IR->JSON as an XPath case's is. A query the reader refuses
   with a code the case expects is written as that static error, the
   front end's verdict crossing as XPST0003 does for an XPath case; one it
   refuses otherwise has null IR and \"unsupported\" \"reader: CODE\". The
   code is QT3-RAISED-CODE-OR's, the reader bare (internal record of 2026-11-26): a refusal
   naming no code is the code \"\", and the row (or the static-error node)
   says so with \"fallback\":true. With PARAMETER-DOCUMENTS, the file the
   query's output:parameter-document names joins the export's documents
   (PARAMETER-DOCUMENT-REF; internal record of 2026-12-07), the row itself unchanged."
  (let* ((name (qt::qt3-attr tc "name"))
         (set-name (subseq set-file 0 (- (length set-file) 4)))
         (qt::*qt3-current-set-file* set-file)
         (test-elem (car (last (qt::qt3-children tc "test"))))
         (expr (and test-elem (qt::qt3-test-query test-elem)))
         (expr (and expr (string-trim '(#\Space #\Tab #\Newline #\Return) expr)))
         (result-elem (qt::qt3-child tc "result"))
         (unsupported nil)
         ;; the reader's refusal named no code: its "reader: " reason is
         ;; QT3-RAISED-CODE-OR's fallback, marked (internal record of 2026-11-26)
         (reader-fallback nil))
    (multiple-value-bind (def base-dir env-id) (environment-of tc root set-file)
      (let* ((namespaces (and (not (eq def :unresolved)) (environment-namespaces def)))
             (environment-namespaces (remove "" namespaces :key #'car :test #'equal))
             (*default-element-namespace* (or (cdr (assoc "" namespaces :test #'equal)) ""))
             (cl-xml-vocabularies/fn::*xml-character-version* (or (qt::qt3-case-xml-version tc) "1.0"))
             (route (if (qt::qt3-xqueryx-file set-file (qt::qt3-attr root "name") name) "xqueryx" "reader"))
             (module-fields '())
             (module-namespaces '())
             (reader-ir nil))
        (cond ((eq def :unresolved) (setf unsupported "environment: unresolved"))
              (def (unless (gethash env-id environments)
                     (let ((*static-namespaces* (append environment-namespaces
                                                        cl-xml-vocabularies/dom::+implicit-namespace-bindings+)))
                       (setf (gethash env-id environments) (environment-json def base-dir))))))
        (let* ((ir (handler-case
                       (multiple-value-bind (form bindings) (cl-xml-vocabularies/xquery:parse-xquery expr)
                         (setf reader-ir form module-namespaces bindings)
                         (let ((*static-namespaces* (reader-namespaces bindings environment-namespaces form)))
                           (multiple-value-bind (fields body) (module-json-fields form)
                             (setf module-fields fields)
                             (or body (progn (setf unsupported "query: a library module") nil)))))
                     (untranslatable (c)
                       (let ((form (untranslatable-form c)))
                         (setf unsupported
                               (or unsupported
                                   (format nil "ir: ~a"
                                           (if (and (consp form) (symbolp (first form)))
                                               (string-downcase (symbol-name (first form)))
                                               (type-of form))))))
                       nil)
                     (error (c)
                       ;; the reader bare (internal record of 2026-11-26): its failure raised; a
                       ;; refusal naming no code the fallback "", marked
                       (multiple-value-bind (code fallback) (qt::qt3-raised-code-or c "")
                         (multiple-value-bind (codes wildcard) (and result-elem (qt::qt3-collect-error-codes result-elem))
                           (cond
                             ;; read, and refused on the way out: the export's
                             (reader-ir
                              (setf unsupported (or unsupported (format nil "ir: ~(~a~)" (type-of c))))
                              nil)
                             ((or wildcard (member code codes :test #'string=))
                              (format nil "{\"h\":\"static-error\",\"a\":[~a]~:[~;,\"fallback\":true~]}"
                                      (json-string code) fallback))
                             (t (unless unsupported
                                  (setf unsupported (format nil "reader: ~a" code)
                                        reader-fallback fallback))
                                nil)))))))
               (*static-namespaces* (reader-namespaces module-namespaces environment-namespaces))
               (expect (and result-elem (case-expectation result-elem)))
               (static-base (qt::qt3-query-static-base
                             (and test-elem (qt::qt3-attr test-elem "file"))
                             set-file))
               (base (virtual-uri static-base))
               (reads (and reader-ir
                           (handler-case
                               (literal-reads-json
                                reader-ir
                                (or (and def (not (eq def :unresolved))
                                         (let ((sb (qt::qt3-child def "static-base-uri")))
                                           (and sb (qt::qt3-attr sb "uri"))))
                                    base)
                                def)
                             (error () nil))))
               ;; bare: a module's refusal is its own (CASE-MODULES-JSON); a
               ;; failure that leaves it ends the export, never a `modules:
               ;; TYPE' reason (internal record of 2026-11-27, decision of 2026-11-26)
               (modules (case-modules-json tc set-file)))
          ;; the file its output:parameter-document names, among the
          ;; documents (internal record of 2026-12-07): only when the caller asks — both exports
          ;; do since internal record of 2026-12-07 (decision of 2026-12-07)
          (when (and parameter-documents reader-ir)
            (parameter-document-ref reader-ir static-base))
          (unless expect
            (setf unsupported
                  (or unsupported
                      (format nil "assert: ~a"
                              (if result-elem (unmodelled-assertion result-elem) "none")))))
          (format nil "{\"name\":~a,\"set\":~a,\"expr\":~a,\"env\":~a,\"base\":~a,\"xpath10\":~:[false~;true~],\"default-collation\":~a~@[,\"dependencies\":~a~]~@[,\"reads\":~a~]~{,~a~},\"route\":~a~@[,\"namespaces\":~a~]~{,~a~}~@[,\"modules\":~a~],\"ir\":~a,\"expect\":~a~@[,\"unsupported\":~a~]~:[~;,\"fallback\":true~]}"
                  (json-string name) (json-string set-name) (json-string (or expr ""))
                  (if (and def (not (eq def :unresolved))) (json-string env-id) "null")
                  (json-string base)
                  (qt::qt3-case-xpath-1.0-compat-p tc)
                  (let ((c (qt::qt3-case-default-collation tc set-collations)))
                    (if c (json-string c) "null"))
                  (applied-dependencies-json tc set-language)
                  reads
                  (band-dependencies-json tc)
                  (json-string route)
                  (and module-namespaces
                       (format nil "[~{~a~^,~}]"
                               (loop for (p . u) in module-namespaces
                                     collect (format nil "[~a,~a]" (json-string p) (json-string u)))))
                  module-fields
                  modules
                  (or ir "null") (or expect "null")
                  (and unsupported (json-string unsupported))
                  reader-fallback))))))

(defun export-xquery-cases (&key sets (output "qt3-xquery-cases.json") (verbose t)
                                 (parameter-documents t))
  "Write the QT3 XQUERY universe of SETS (the band's sets, XQUERY-BAND-SETS,
   when NIL) to OUTPUT, version 5 (version 4's rows, and `\"fallback\":true'
   beside a code that is a tool's fallback, internal record of 2026-11-26; decision of 2026-11-26,
   internal record of 2026-11-27): every case the CL driver passes in its
   XQuery band (XQUERY-VERDICTS) that needs no schema (NEEDS-SCHEMA-P),
   each with the reader's IR (XQUERY-CASE-JSON), in EXPORT-CASES' layout —
   {format, version, subset, corpus, virtual-root, grammars,
   environment-variables (internal record of 2026-11-15, decision of 2026-11-14), documents, environments,
   cases} — so one decoder reads both files. Since internal record of 2026-12-07 (decision
   1575) the documents hold, beside the files the rows read, each file a
   case's output:parameter-document names (PARAMETER-DOCUMENT-REF);
   PARAMETER-DOCUMENTS NIL leaves them out, the file as before it. The band's cases and the XPath
   universe's are disjoint: the band runs a case only when the XPath route
   does not (an XQuery-only case, or one the XPath parser refuses).

   PARITY, as EXPORT-CASES': every test case of SETS is written or counted
   as not run in the band, not passed in it, or needing a schema.
   Returns (VALUES written read)."
  (let* ((sets (if sets
                   (mapcar (lambda (s) (if (search ".xml" s) s (format nil "~a.xml" s))) sets)
                   (xquery-band-sets)))
         (*documents* (make-hash-table :test #'equal))
         (*format-version* 4)
         (environments (make-hash-table :test #'equal))
         (entries '())
         (seen 0) (written 0) (unsupported 0)
         (not-band 0) (unpassed 0) (schema 0) (missing-sets 0))
    (dolist (set-file sets)
      (if (not (probe-file (qt::qt3-path set-file)))
          (progn (incf missing-sets)
                 (when verbose (format t "~&  (no such set: ~a)~%" set-file)))
          (let* ((verdicts (xquery-verdicts set-file))
                 (root (cl-xml-vocabularies/dom:document-element (qt::parse-qt3-file set-file)))
                 (set-collations (qt::qt3-set-default-collations root))
                 ;; once per set, as the driver reads it (internal record of 2026-11-09 S3)
                 (set-language (qt::qt3-default-language-dependency root)))
            (dolist (tc (qt::qt3-children root "test-case"))
              (incf seen)
              (let ((verdict (gethash (qt::qt3-attr tc "name") verdicts)))
                (cond
                  ((null verdict) (incf not-band))
                  ((not (eq verdict :pass)) (incf unpassed))
                  ((needs-schema-p tc (environment-of tc root set-file)) (incf schema))
                  (t
                   (let ((json (xquery-case-json tc root set-file environments
                                                 :set-collations set-collations
                                                 :set-language set-language
                                                 :parameter-documents parameter-documents)))
                     (when (search "\"unsupported\":" json) (incf unsupported))
                     (push json entries)
                     (incf written)))))))))
    (ensure-directories-exist output)
    (with-open-file (out output :direction :output :if-exists :supersede
                                :if-does-not-exist :create :external-format :utf-8)
      ;; every member after the first on a line of its own: THE HEADER
      ;; LAYOUT RULE, tools/export-manifest.lisp (internal record of 2026-10-31 S3)
      ;; version 5 since internal record of 2026-11-27 (decision of 2026-11-26): version 4's rows, and
      ;; `"fallback":true' beside a code that is a tool's fallback (internal record of 2026-11-26)
      (format out "{\"format\":\"qt3-xquery-cases\",~%\"version\":5,~%\"subset\":\"xquery\",~%\"corpus\":~a,~%"
              (json-string (car (last (pathname-directory qt::*qt3-base-path*)))))
      (format out "\"virtual-root\":~a,~%\"grammars\":[\"xquery-grammar-31.json\",\"xquery-grammar-40.json\"],~%"
              (json-string +virtual-root+))
      ;; additive (internal record of 2026-11-15, decision of 2026-11-14): the run's environment
      ;; variables, as the version-3 files carry them, by the same writer
      (write-environment-variables-member out)
      (format out "\"documents\":{~%")
      (let ((first t))
        (dolist (rel (sort (loop for k being the hash-keys of *documents* collect k) #'string<))
          (format out "~:[,~%~;~]~a:{\"base64\":\"~a\"}" first (json-string rel)
                  (base64-file (gethash rel *documents*)))
          (setf first nil)))
      (format out "},~%\"environments\":{~%")
      (let ((first t))
        (dolist (id (sort (loop for k being the hash-keys of environments collect k) #'string<))
          (format out "~:[,~%~;~]~a:~a" first (json-string id) (gethash id environments))
          (setf first nil)))
      (format out "},~%\"cases\":[~%~{~a~^,~%~}~%]}~%" (nreverse entries)))
    (when verbose
      (format t "~&exported ~a XQuery case~:P (~a with a named unsupported part) to ~a~%"
              written unsupported (file-namestring output))
      (format t "  outside the universe: ~a not run in the XQuery band, ~a not passed in it, ~
                 ~a needing a schema~@[; ~a set~:P missing~]~%"
              not-band unpassed schema (and (plusp missing-sets) missing-sets))
      (format t "  ~a environment~:P, ~a document~:P~%"
              (hash-table-count environments) (hash-table-count *documents*)))
    (let ((accounted (+ written not-band unpassed schema)))
      (when verbose
        (format t "  parity: ~a/~a test-cases accounted for~a~%"
                accounted seen (if (= accounted seen) " OK" " *** MISMATCH ***")))
      (unless (= accounted seen)
        (error "qt3-export parity failure (XQuery): read ~a test-cases but accounted for ~a"
               seen accounted)))
    (values written seen)))

(defun emit-generated-tables (dir)
  "Write the generated tables the ports compile into DIR/generated/
   (internal record of 2026-10-30 S4; Rust plan-0049 P2): tools/emit-rust.lisp's EMIT-ALL into
   generated/rust/ and tools/emit-swift.lisp's into generated/swift/
   (XDMGenerated/, XDM/, XPath/, its three targets). Answers the files
   written, as EXPORT-ALL's manifest rows (PATH KIND EMITTER VERSION).
   EXPORT-ALL calls this BEFORE any case runs, so the tables are the cold
   image's whatever the image does next (Rust plan-0049 F2)."
  (unless (let ((p (find-package "CL-XML-VOCABULARIES/RUST-EMIT")))
            (and p (fboundp (find-symbol "EMIT-ALL" p))))
    (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/emit-rust.lisp")))
  (flet ((emit (package root kind emitter)
           ;; EMIT-ALL answers ((path . bytes) ...)
           (loop for entry in (funcall (find-symbol "EMIT-ALL" package)
                                       :output-root (merge-pathnames root dir) :verbose nil)
                 collect (list (car entry) kind emitter
                               (symbol-value (find-symbol "*EMITTER-VERSION*" package))))))
    (append (emit "CL-XML-VOCABULARIES/RUST-EMIT" "generated/rust/" "generated-rust" "tools/emit-rust.lisp")
            (emit "CL-XML-VOCABULARIES/SWIFT-EMIT" "generated/swift/XDMGenerated/" "generated-swift"
                  "tools/emit-swift.lisp"))))

;;; ===================================================================
;;; The update cases with their pending update lists (internal record of 2026-11-21,
;;; decision of 2026-11-21(a); internal record of 2026-11-21 R1): every upd/ row of the qt4 catalogue
;;; and every XQUF pin cell, each with the lists the engine applied
;;; (`updates', tools/pul-wire.lisp's form, version 2) and the trees after
;;; each (`after'), so a port is judged as a RECEIVER of each list and as
;;; an EVALUATOR of each query, each half alone (internal record of 2026-11-21 F1 (b)).
;;; ===================================================================

(defparameter +xquf-pins+
  '("TEST-XQUF-U1-OFF" "TEST-XQUF-U2-ON" "TEST-XQUF-U3-CORE-FIGURE" "TEST-XQUF-G1-TYPES"
    "TEST-XQUF-G2-NO-INHERIT" "TEST-PLAN-0228-XQUF-TOKENS-AND-FULL-TEXT"
    "TEST-PLAN-0331-XQUF-TRY-CATCH" "TEST-PLAN-0332-XQUF-REST" "TEST-PLAN-0340-XQUF-WALKER"
    "TEST-PLAN-0348-XQUF-DOORS" "TEST-PLAN-0348-TRY-RELOAD" "TEST-PLAN-0354-XQUF-DOORS"
    "TEST-PLAN-0362-XQUF-FLAG-AND-LIBRARIES" "TEST-PLAN-0373-XQUF-REPLACE-THEN-DELETE"
    "TEST-PLAN-0367-UPDATING-SET-BY-NAME" "TEST-PLAN-0432-PUT-PARAMS" "TEST-PLAN-0440-APPLY-ATOMIC")
  "The XQUF pins whose cells the update export carries, in the
   cl-xml-vocabularies/test package: the fifteen internal record of 2026-11-21 S1 counted
   (internal record of 2026-11-21), internal record of 2026-11-21's own and
   internal record of 2026-11-21's — every pin that evaluates XQuery Update.")

(defun pul-wire (name &rest args)
  "Call NAME of tools/pul-wire.lisp with ARGS, the tool loaded on first
   use (its package is made by loading it, so it is named here, never read)."
  (unless (let ((p (find-package "PUL-WIRE")))
            (and p (fboundp (find-symbol (symbol-name name) p))))
    (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/pul-wire.lisp")))
  (apply (find-symbol (symbol-name name) "PUL-WIRE") args))

(defun xquf-virtual-text (text)
  "TEXT, a query or a put's URI, naming no path of the host it was
   exported on, so the file is the same from run to run: a path under the
   corpus written under +VIRTUAL-ROOT+, the temporary directory as {tmp}/
   (a pin writes its fixtures there, XQUF G1's schema among them), and a
   directory a pin made for itself under /tmp with a name of its own
   choosing (internal record of 2026-11-18's, internal record of 2026-11-18's: cxvp362…) as {tmp}/{dir}/."
  (flet ((swap (text from to)
           (loop for i = (search from text)
                 while i
                 do (setf text (concatenate 'string (subseq text 0 i) to (subseq text (+ i (length from)))))
                 finally (return text))))
    (let ((corpus (namestring (or (probe-file qt::*qt3-base-path*) qt::*qt3-base-path*)))
          (tmp (namestring (uiop:temporary-directory))))
      (cl-ppcre:regex-replace-all
       "(?:file://)?(?:/private)?/tmp/[A-Za-z0-9._-]+/"
       (swap (swap (swap text (cl-xml-vocabularies/fn::path-to-file-uri corpus) +virtual-root+)
                   corpus +virtual-root+)
             tmp "{tmp}/")
       "{tmp}/{dir}/"))))

(defun xquf-case-sources (tc root set-file context-item env-params)
  "The live roots of TC's environment's <source> elements, in their order
   (ENVIRONMENT-JSON's `sources'), as the qt4 driver bound them — role `.'
   the context item, `$name' that external variable (QT3-ENVIRONMENT-SPEC;
   a mutable one a piece document of its own) — NIL for one bound neither
   way, and NIL for one the driver VALIDATED (@validation strict or lax):
   the receiver parses a named source itself from the export's document,
   which no parse makes typed, so a validated source's base carries its
   typed tree instead (pul-wire's BASE-JSON), as internal record of 2026-11-21 S2 found the
   28 rows of upd/RevalidationDeclarationSkip.xml need."
  (let ((def (and tc (environment-of tc root set-file))))
    (when (and def (not (eq def :unresolved)))
      (loop for s in (qt::qt3-children def "source")
            for role = (qt::qt3-attr s "role")
            collect (let ((node (cond ((member (qt::qt3-attr s "validation") '("strict" "lax") :test #'equal)
                                       nil)
                                      ((equal role ".") context-item)
                                      ((and role (> (length role) 1) (char= (char role 0) #\$))
                                       (cdr (assoc (subseq role 1) env-params :test #'equal))))))
                      (and (cl-xml-vocabularies/dom:node-p node) (cl-xml-vocabularies/dom:root node)))))))

(defun xquf-set-captures (set-file root)
  "Run SET-FILE in the XQuery band as the gate runs it (inside
   CALL-WITH-QT4-CORPUS), each case's evaluation (QT::RUN-QT3-CASE-VIA-XQUERYX,
   its earlier steps included) under pul-wire's CAPTURE-PUL with the
   case's sources (XQUF-CASE-SOURCES). A table from case name to (:VERDICT
   the driver's :PASS / :FAIL / :SKIP :ENTRIES CAPTURE-PUL's, in the order
   applied). The capture is an encapsulation for the case's extent: the
   engine applies every list itself, so no verdict can move by it."
  (let ((captures (make-hash-table :test #'equal)))
    (sb-int:encapsulate 'qt::run-qt3-case-via-xqueryx 'xquf-export
                        (lambda (run file result name verbose env-spec context-item env-params base-dir)
                          (let ((sources (xquf-case-sources qt::*qt3-current-test-case* root set-file
                                                            context-item env-params))
                                (verdict nil))
                            (multiple-value-bind (value entries)
                                (pul-wire :capture-pul
                                          (lambda ()
                                            (setf verdict (funcall run file result name verbose env-spec
                                                                   context-item env-params base-dir)))
                                          :sources (lambda () sources))
                              (declare (ignore value))
                              (setf (gethash name captures) (list :verdict verdict :entries entries))
                              verdict))))
    (unwind-protect
         (let ((qt::*qt3-run-xquery-band* t)
               (*standard-output* (make-broadcast-stream)))
           (handler-case (qt::run-qt3-test-set set-file) (error () nil)))
      (sb-int:unencapsulate 'qt::run-qt3-case-via-xqueryx 'xquf-export))
    captures))

(defun xquf-lists-members (entries)
  "ENTRIES, CAPTURE-PUL's for one row, as the row's members, a string
   beginning with a comma: `updates', the lists' forms, and `after', each
   list's AFTER, in the order applied ([] for a row that applied none). A
   row with a list whose form could not be written, or whose AFTER was not
   recorded (the apply left by a non-local exit that is no error), has
   both null and `refused' its reason. Second value: the reason or NIL."
  (let ((refused (or (let ((e (find-if (lambda (e) (getf e :refused)) entries)))
                       (and e (format nil "form: ~a" (getf e :refused))))
                     (and (find-if-not (lambda (e) (getf e :after)) entries)
                          "after: not recorded"))))
    (if refused
        (values (format nil ",\"updates\":null,\"after\":null,\"refused\":~a" (json-string refused)) refused)
        (values (format nil ",\"updates\":~a,\"after\":~a"
                        (pul-wire :json-text (cons :arr (mapcar (lambda (e) (getf e :form)) entries)))
                        (pul-wire :json-text (cons :arr (mapcar (lambda (e) (getf e :after)) entries))))
                nil))))

(defun xquf-xqueryx-json (text)
  "The canonical XQueryX of TEXT, a query of the update export, as a JSON
   value (internal record of 2026-11-23, decision of 2026-11-23): the document EMIT-XQUERYX writes from
   the reader's IR and its prolog namespaces (XQ:PARSE-XQUERY's two
   values), as a string — the update forms as XQUF 3.0 Appendix E spells
   them, the facility loaded — or {\"no-standard-spelling\": REASON} for a
   form XQUF 3.0 Appendix E.1 cannot spell (XQUERYX-NO-STANDARD-SPELLING:
   transform with whose modify is no single update expression, `invoke
   updating' over no named function reference of its arity; internal record of 2026-11-24,
   decision of 2026-11-23), REASON what the schema holds where the form needs more —
   a port compares such a row by its text — or {\"refused\": REASON}:
   `emit: HEAD' for a form the emitter has no emitter for (an XQuery 4.0
   head, …), `reader: CODE' for a text the reader refuses (QT3-RAISED-CODE-OR,
   the reader bare: internal record of 2026-11-26 — for a refusal naming no code its type, and
   \"fallback\":true in the object). The text still
   drives execution; this is its expected parse."
  (flet ((refused (reason) (format nil "{\"refused\":~a}" (json-string reason))))
    (handler-case
        (multiple-value-bind (form namespaces) (cl-xml-vocabularies/xquery:parse-xquery text)
          (handler-case (json-string (cl-xml-vocabularies/xqueryx:emit-xqueryx form namespaces))
            (cl-xml-vocabularies/xqueryx:xqueryx-no-standard-spelling (c)
              (format nil "{\"no-standard-spelling\":~a}"
                      (json-string (cl-xml-vocabularies/xqueryx:xqueryx-no-standard-spelling-reason c))))
            (cl-xml-vocabularies/xqueryx:xqueryx-emit-unsupported (c)
              (refused (format nil "emit: ~(~s~)" (cl-xml-vocabularies/xqueryx:xqueryx-emit-unsupported-head c))))
            ;; the emitter's own defect, never the reader's
            (error (c) (refused (format nil "emit-error: ~(~a~)" (type-of c))))))
      ;; the reader bare (internal record of 2026-11-26): its failure raised; a refusal naming
      ;; no code its type, the object marked "fallback":true
      (error (c)
        (multiple-value-bind (code fallback) (qt::qt3-raised-code-or c (type-of c))
          (format nil "{\"refused\":~a~:[~;,\"fallback\":true~]}"
                  (json-string (format nil "reader: ~a" code)) fallback))))))

(defun xquf-export-now ()
  "The current dateTime every query of the update export sees, in place of
   the clock: 2026-01-01T12:34:56Z, the instant the Rust stylesheet ratchet
   and engine-gaps' pin already fix (internal record of 2026-11-30, decision of 2026-11-30). XQuery 3.1
   §2.1.2: `Current dateTime. This information represents an
   implementation-dependent point in time during the processing of a
   query, and includes an explicit timezone' — so one fixed for the whole
   export is a conforming choice, and fn-put-101's `<test
   it='{current-date()}'/>' stores the same date whatever the day (internal record of 2026-11-30
   F2: the file's bytes changed at 00:00 UTC). Its timezone is the implicit
   one the export runs under, UTC (*DEFAULT-IMPLICIT-TIMEZONE-MINUTES*)."
  (cl-xml-vocabularies/datetime::%make-datetime :year 2026 :month 1 :day 1 :hours 12 :minutes 34
                                                :seconds 56 :timezone 0))

(defun export-xquf-cases (&key sets (pins +xquf-pins+) (output "qt4-xquf-cases.json") (verbose t))
  "Write the update cases to OUTPUT (internal record of 2026-11-21, decision of 2026-11-21(a)): EVERY
   test case of SETS (the qt4 catalogue's upd/ sets when NIL) as a row of
   the XQuery form (XQUERY-CASE-JSON's members, the qt4 driver's
   `verdict', a multi-step case's earlier queries as `steps'), and every
   cell of PINS (+XQUF-PINS+: each outermost XQ:EVALUATE-XQUERY call a pin
   makes) as a row {pin, cell, query, error} — and `scraped' true after
   `error' when that is pul-wire's scrape of a condition carrying no code,
   as an `after' then carries it (internal record of 2026-11-26); each row with `updates' and
   `after' (XQUF-LISTS-MEMBERS) taken through the qt4 driver's own mutable
   sources (XQUF-SET-CAPTURES) or the pin's own evaluation (pul-wire's
   CAPTURE-CELLS). A case the XQuery band does not reach (inapplicable,
   skipped before evaluation) is a row with null lists and `refused' `not
   run'. The layout is EXPORT-XQUERY-CASES' — {format, version, subset,
   pul-format, corpus, virtual-root, environment-variables, documents,
   environments, cases, pin-cells}, each member after the first on a line
   of its own — format \"xquf-cases\", version 4, the lists in pul-wire's
   version 2, the `pul-format' xquf-pul version 3. VERSION 4 with XQUF-PUL
   3 (internal record of 2026-11-27, decision of 2026-11-26) declares the `scraped' mark (internal record of 2026-11-26): an
   AFTER's `error', and a pin cell row's, that is pul-wire's scrape of a
   condition carrying no code — a message, never a code — marked
   `\"scraped\":true'; the lists themselves are version 2's, byte for byte,
   and still say so. VERSION 3 (internal record of 2026-11-25, decisions of 2026-11-25 and 2026-11-25) adds to every
   row whose main module declares no revalidation mode `revalidation' skip
   in its `settings' — the default its main module now carries in its own
   static context (XQUF 3.0 §5.6), written with the facility on — and to
   each library module of a row's `modules' its own `settings', the stamps
   its declarations carry (MODULE-JSON-FIELDS); a row's lists and every
   other member as version 2 wrote them. VERSION 2 (internal record of 2026-11-23, decision of 2026-11-23) adds to every case row
   `xqueryx', the canonical XQueryX of its `expr', and beside `steps' a
   `steps-xqueryx' of the same length, each a document's text,
   {\"no-standard-spelling\": REASON} for a form XQUF 3.0 Appendix E.1
   cannot spell (internal record of 2026-11-24: a port compares that text by its text), or
   {\"refused\": REASON} (XQUF-XQUERYX-JSON); version 1 had neither. The
   text still drives execution; the XQueryX is the expected parse. A pin
   cell row has neither. Answers two plists of counts, the cases' and the pin cells':
   :ROWS, :EXPORTED (lists written, empty or not), :EMPTY, :REFUSED, :LISTS,
   :REASONS ((REASON . N) …); and the lists applied outside every pin cell.
   Every query runs at one current dateTime and in one implicit timezone
   (XQUF-EXPORT-NOW, UTC; XQuery 3.1 §2.1.2), so the file is the same bytes
   on any day: until internal record of 2026-11-30 (decision of 2026-11-30) fn-put-101's stored
   current-date() moved it at 00:00 UTC (internal record of 2026-11-30 F2)."
  (unless (find-symbol "CALL-WITH-QT4-CORPUS" "CL-XML-VOCABULARIES/TEST")
    (load (asdf:system-relative-pathname :cl-xml-vocabularies "test/gate-40.lisp")))
  (pul-wire :json-text :null)
  (let ((*documents* (make-hash-table :test #'equal))
        (*format-version* 4)
        ;; ONE INSTANT AND ONE TIMEZONE for every query the export runs, the
        ;; case rows' and the pin cells' (XQuery 3.1 §2.1.2; internal record of 2026-11-30,
        ;; decision of 2026-11-30): whatever a caller or the clock would give
        (cl-xml-vocabularies/fn::*fixed-current-datetime* (xquf-export-now))
        (cl-xml-vocabularies/fn:*default-implicit-timezone-minutes* 0)
        (environments (make-hash-table :test #'equal))
        (case-rows '()) (pin-rows '())
        (case-counts (list :rows 0 :exported 0 :empty 0 :refused 0 :lists 0 :reasons '()))
        (pin-counts (list :rows 0 :exported 0 :empty 0 :refused 0 :lists 0 :reasons '()))
        (corpus nil) (outside 0))
    (flet ((tally (counts entries refused)
             (incf (getf counts :rows))
             (cond (refused (incf (getf counts :refused))
                            (let ((cell (assoc refused (getf counts :reasons) :test #'string=)))
                              (if cell (incf (cdr cell)) (push (cons refused 1) (getf counts :reasons)))))
                   (t (incf (getf counts :exported))
                      (if entries (incf (getf counts :lists) (length entries)) (incf (getf counts :empty))))))
           (rewritten (thunk)
             (progv (list (find-symbol "*PUT-URI-REWRITE*" "PUL-WIRE")) (list #'xquf-virtual-text)
               (funcall thunk))))
      (funcall (find-symbol "CALL-WITH-QT4-CORPUS" "CL-XML-VOCABULARIES/TEST")
               (lambda ()
                 (funcall (find-symbol "QT3-WARM-ONE-TIME-STATE" "CL-XML-VOCABULARIES/TEST"))
                 (setf corpus (car (last (pathname-directory qt::*qt3-base-path*))))
                 (dolist (set-file (or sets
                                       (remove-if-not (lambda (s) (eql 0 (search "upd/" s)))
                                                      (funcall (find-symbol "QT4-CATALOG-SETS" "CL-XML-VOCABULARIES/TEST")))))
                   (let* ((root (cl-xml-vocabularies/dom:document-element (qt::parse-qt3-file set-file)))
                          (set-collations (qt::qt3-set-default-collations root))
                          (set-language (qt::qt3-default-language-dependency root))
                          (captures (rewritten (lambda () (xquf-set-captures set-file root)))))
                     (dolist (tc (qt::qt3-children root "test-case"))
                       (let* ((name (qt::qt3-attr tc "name"))
                              (capture (gethash name captures))
                              ;; bare, as EXPORT-XQUERY-CASES calls it: a failure
                              ;; that leaves it (a reader's) ends the export, never
                              ;; a `row: TYPE' row (internal record of 2026-11-27, decision of 2026-11-26)
                              (row (xquery-case-json tc root set-file environments
                                                     :set-collations set-collations
                                                     :set-language set-language))
                              (tests (qt::qt3-children tc "test"))
                              (texts (loop for test in tests
                                           collect (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                                (or (qt::qt3-test-query test) ""))))
                              (steps (mapcar #'json-string (butlast texts)))
                              ;; internal record of 2026-11-23: each text's canonical XQueryX, read
                              ;; under the case's XML version as its `ir' is
                              (xqueryx (let ((cl-xml-vocabularies/fn::*xml-character-version*
                                               (or (qt::qt3-case-xml-version tc) "1.0")))
                                         (mapcar #'xquf-xqueryx-json texts))))
                         (multiple-value-bind (members refused)
                             (if capture
                                 (xquf-lists-members (getf capture :entries))
                                 (values ",\"updates\":null,\"after\":null,\"refused\":\"not run\"" "not run"))
                           (tally case-counts (getf capture :entries) refused)
                           (push (format nil "~a,\"verdict\":~a,\"xqueryx\":~a~@[,\"steps\":[~{~a~^,~}]~]~@[,\"steps-xqueryx\":[~{~a~^,~}]~]~a}"
                                         (subseq row 0 (1- (length row)))
                                         (if capture (json-string (string-downcase (getf capture :verdict))) "null")
                                         (or (car (last xqueryx)) "null")
                                         steps (butlast xqueryx) members)
                                 case-rows))))))))
      (dolist (name pins)
        (let ((pin (find-symbol name "CL-XML-VOCABULARIES/TEST")))
          (multiple-value-bind (value cells out)
              (rewritten (lambda ()
                           (pul-wire :capture-cells
                                     (lambda ()
                                       (let ((*standard-output* (make-broadcast-stream)))
                                         (handler-case (if (and pin (fboundp pin)) (funcall pin) :missing)
                                           (error (e) e)))))))
            (declare (ignore value))
            (incf outside out)
            (loop for cell in cells
                  for i from 0
                  do (multiple-value-bind (members refused) (rewritten (lambda () (xquf-lists-members (getf cell :lists))))
                       (tally pin-counts (getf cell :lists) refused)
                       ;; `scraped': the cell's error is pul-wire's scrape of
                       ;; a condition carrying no code (internal record of 2026-11-26)
                       (push (format nil "{\"pin\":~a,\"cell\":~d,\"query\":~a,\"error\":~a~:[~;,\"scraped\":true~]~a}"
                                     (json-string (string-downcase name)) i
                                     (json-string (xquf-virtual-text (princ-to-string (getf cell :query))))
                                     (if (getf cell :error)
                                         (json-string (xquf-virtual-text (getf cell :error)))
                                         "null")
                                     (getf cell :scraped)
                                     members)
                             pin-rows)))))))
    (ensure-directories-exist output)
    (with-open-file (out output :direction :output :if-exists :supersede
                                :if-does-not-exist :create :external-format :utf-8)
      ;; THE HEADER LAYOUT RULE, tools/export-manifest.lisp (internal record of 2026-10-31 S3)
      ;; version 2 since internal record of 2026-11-23: a row's `xqueryx' and `steps-xqueryx';
      ;; 3 since internal record of 2026-11-25: a row's and a library's own settings; 4 and
      ;; pul-format 3 since internal record of 2026-11-27 (decision of 2026-11-26): an AFTER's `scraped'
      (format out "{\"format\":\"xquf-cases\",~%\"version\":4,~%\"subset\":\"xquf\",~%")
      (format out "\"pul-format\":{\"format\":\"xquf-pul\",\"version\":3},~%\"corpus\":~a,~%\"virtual-root\":~a,~%"
              (json-string (or corpus "")) (json-string +virtual-root+))
      (write-environment-variables-member out)
      (format out "\"documents\":{~%")
      (let ((first t))
        (dolist (rel (sort (loop for k being the hash-keys of *documents* collect k) #'string<))
          (format out "~:[,~%~;~]~a:{\"base64\":\"~a\"}" first (json-string rel)
                  (base64-file (gethash rel *documents*)))
          (setf first nil)))
      (format out "},~%\"environments\":{~%")
      (let ((first t))
        (dolist (id (sort (loop for k being the hash-keys of environments collect k) #'string<))
          (format out "~:[,~%~;~]~a:~a" first (json-string id) (gethash id environments))
          (setf first nil)))
      (format out "},~%\"cases\":[~%~{~a~^,~%~}~%],~%\"pin-cells\":[~%~{~a~^,~%~}~%]}~%"
              (nreverse case-rows) (nreverse pin-rows)))
    (when verbose
      (loop for (label counts) in (list (list "upd/ rows" case-counts) (list "XQUF pin cells" pin-counts))
            do (format t "~&~a: ~d — ~d exported (~d with an empty list, ~d lists), ~d refused~%"
                       label (getf counts :rows) (getf counts :exported) (getf counts :empty)
                       (getf counts :lists) (getf counts :refused))
               (loop for (reason . n) in (reverse (getf counts :reasons))
                     do (format t "  refused ~d: ~a~%" n reason)))
      (format t "  lists applied outside every pin cell: ~d~%" outside))
    (values case-counts pin-counts outside)))

(defun base64-octets (text)
  "TEXT, BASE64-FILE's base64, as the octets it encodes."
  (let ((alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
        (out (make-array (floor (* 3 (length text)) 4) :element-type '(unsigned-byte 8) :fill-pointer 0)))
    (loop for i from 0 below (length text) by 4
          do (let ((word 0) (pad 0))
               (loop for j from 0 below 4
                     for ch = (char text (+ i j))
                     do (setf word (logior (ash word 6)
                                           (if (char= ch #\=) (progn (incf pad) 0) (position ch alphabet)))))
               (vector-push (ldb (byte 8 16) word) out)
               (when (< pad 2) (vector-push (ldb (byte 8 8) word) out))
               (when (< pad 1) (vector-push (ldb (byte 8 0) word) out))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun xquf-row-schemas (row)
  "The schemas the CL receiver's host holds for ROW, an update case of the
   export (its `set' and `name'), as two values: the <schema> vocabularies
   of the case's environment in the qt4 corpus (CALL-WITH-QT4-CORPUS,
   ENVIRONMENT-OF) and the vocabulary scope they were walked into — the
   QT3 driver's own walk (QT3::QT3-ENVIRONMENT-SPEC,
   QT3::ENVIRONMENT-SCHEMA-BINDINGS), so they are the schemas the engine's
   evaluation had in scope. NIL for a pin cell, a case not found, or an
   environment with none. The export carries no schema (ENVIRONMENT-JSON
   lists <schema> as `unmodelled'): a receiver holds its schemas as it
   parses its sources, itself (internal record of 2026-11-24)."
  (let ((set (pul-wire :jget row "set"))
        (name (pul-wire :jget row "name")))
    (when (and (stringp set) (stringp name))
      (unless (find-symbol "CALL-WITH-QT4-CORPUS" "CL-XML-VOCABULARIES/TEST")
        (load (asdf:system-relative-pathname :cl-xml-vocabularies "test/gate-40.lisp")))
      (funcall (find-symbol "CALL-WITH-QT4-CORPUS" "CL-XML-VOCABULARIES/TEST")
               (lambda ()
                 (let* ((set-file (concatenate 'string set ".xml"))
                        (root (cl-xml-vocabularies/dom:document-element (qt::parse-qt3-file set-file)))
                        (tc (find name (qt::qt3-children root "test-case")
                                  :key (lambda (tc) (qt::qt3-attr tc "name")) :test #'equal)))
                   (multiple-value-bind (def base-dir) (and tc (environment-of tc root set-file))
                     (when (and def (not (eq def :unresolved)) (qt::qt3-children def "schema"))
                       (qt::environment-schema-bindings
                        (getf (qt::qt3-environment-spec def base-dir) :schemas))))))))))

(defun xquf-list-modes (row updates)
  "The modes the export states ROW's lists UPDATES (their forms, in the
   order applied) were applied in, one per list: each list's own
   `revalidation', which CAPTURE-PUL writes from the mode the engine
   applied it in — the mode of the module that made it, a main module's
   for its snapshot (XQUF 3.0 §2.5), a copy modify's own module's
   (XQUF 3.0 §5.6). The row's `settings' revalidation is its MAIN module's, a
   statement for no list: revalidate-valtrans-ins-003's main module
   declares skip and its library module, whose copy modify made the row's
   one list, strict (decision of 2026-11-24, internal record of 2026-11-24; internal record of 2026-11-24 F4). ROW is the
   row the lists are read from."
  (declare (ignore row))
  (mapcar (lambda (u) (pul-wire :jget u "revalidation")) updates))

(defun check-xquf-export (path &key (verbose t) (show 10))
  "The CL round trip over every exported row of PATH (EXPORT-XQUF-CASES'
   file): each row, read from its line (pul-wire's READ-JSON), re-encodes
   its `updates' and `after' byte for byte (each is that line's text); and
   its lists, applied in order by pul-wire's RECEIVE-UPDATES to the
   receiver's own bases — a source parsed fresh from the file's document,
   its state carried from list to list, a carried tree rebuilt, a row with
   a list in strict or lax revalidated against its environment's schemas
   (XQUF-ROW-SCHEMAS; internal record of 2026-11-24), each list handed the mode the export
   states for it (XQUF-LIST-MODES; internal record of 2026-11-24) — give the
   engine's AFTER for every list (its error, its trees, its stored texts).
   Answers a plist: :ROWS read, :EXPORTED (rows with lists), :LISTS,
   :SAME, :DIFFERING (lists), :RE-ENCODE-FAILED (rows), :DIFFERS, the first
   differing ((ROW-NAME . LIST-INDEX) GOT WANT) …, newest last; :EXCLUDED,
   every list whose AFTER is a `fault' ((ROW-NAME . LIST-INDEX) FAULT) —
   neither same nor differing, named (internal record of 2026-11-22, internal record of 2026-11-22 R4)."
  (let* ((text (uiop:read-file-string path :external-format :utf-8))
         (form (pul-wire :read-json text))
         (documents (pul-wire :jget form "documents"))
         (environments (pul-wire :jget form "environments"))
         (counts (list :rows 0 :exported 0 :lists 0 :same 0 :differing 0 :re-encode-failed 0 :differs '()
                       :excluded '())))
    (with-input-from-string (in text)
      (loop for line = (read-line in nil)
            while line
            when (or (eql 0 (search "{\"name\":" line)) (eql 0 (search "{\"pin\":" line)))
              do (let* ((row (pul-wire :read-json (string-right-trim "," line)))
                        (updates (pul-wire :jget row "updates"))
                        (after (pul-wire :jget row "after"))
                        (label (format nil "~a ~a" (or (pul-wire :jget row "set") (pul-wire :jget row "pin"))
                                       (or (pul-wire :jget row "name") (pul-wire :jget row "cell")))))
                   (incf (getf counts :rows))
                   (when (consp updates)
                     (incf (getf counts :exported))
                     (unless (and (search (pul-wire :json-text updates) line)
                                  (search (pul-wire :json-text after) line))
                       (incf (getf counts :re-encode-failed)))
                     (flet ((source-root (i)
                              (let* ((env (pul-wire :jget environments (pul-wire :jget row "env")))
                                     (source (nth i (rest (pul-wire :jget env "sources"))))
                                     (document (pul-wire :jget documents (pul-wire :jget source "file"))))
                                (cl-xml-vocabularies/dom:pd-from-scaffold
                                 (cl-xml-vocabularies/dom:parse-xml
                                  (base64-octets (pul-wire :jget document "base64")))))))
                       (loop for verdict in (handler-case
                                                ;; a row with a list in strict or lax: the schemas
                                                ;; its host holds, under their scope (internal record of 2026-11-24)
                                                (multiple-value-bind (schemas scope)
                                                    (and (notevery (lambda (u) (equal (pul-wire :jget u "revalidation") "skip"))
                                                                   (rest updates))
                                                         (xquf-row-schemas row))
                                                  (let ((cl-xml-vocabularies/xsd:*vocabulary-scope*
                                                          (or scope cl-xml-vocabularies/xsd:*vocabulary-scope*)))
                                                    (pul-wire :receive-updates (rest updates) (rest after) #'source-root
                                                              :schemas schemas
                                                              ;; each list handed the mode the export
                                                              ;; states for it (internal record of 2026-11-24)
                                                              :modes (xquf-list-modes row (rest updates)))))
                                              ;; a receiver that cannot even start (a base it cannot
                                              ;; rebuild, a source it cannot parse): every list differs
                                              (error (e)
                                                (make-list (length (rest updates))
                                                           :initial-element
                                                           (list :differs
                                                                 (substitute #\Space #\Newline
                                                                             (format nil "RAISED ~a" e))
                                                                 ""))))
                             for i from 0
                             do (incf (getf counts :lists))
                                (cond ((eq verdict :same)
                                       (incf (getf counts :same)))
                                      ((eq (first verdict) :excluded)
                                       (push (list (cons label i) (second verdict)) (getf counts :excluded)))
                                      (t (incf (getf counts :differing))
                                         (when (< (length (getf counts :differs)) show)
                                           (push (list (cons label i) (second verdict) (third verdict))
                                                 (getf counts :differs)))))))))))
    (setf (getf counts :differs) (reverse (getf counts :differs))
          (getf counts :excluded) (reverse (getf counts :excluded)))
    (when verbose
      (format t "~&~a: ~d rows, ~d with lists (~d lists): ~d the engine's after, ~d differing, ~d excluded by a fault; ~d rows not re-encoding~%"
              (file-namestring path) (getf counts :rows) (getf counts :exported) (getf counts :lists)
              (getf counts :same) (getf counts :differing) (length (getf counts :excluded))
              (getf counts :re-encode-failed))
      (loop for ((label . i) fault) in (getf counts :excluded)
            do (format t "  EXCLUDED ~a list ~d: ~a~%" label i fault))
      (loop for ((label . i) got want) in (getf counts :differs)
            for at = (or (mismatch got want) 0)
            for from = (max 0 (- at 120))
            do (format t "  DIFFERS ~a list ~d at ~d~%    got  …~a~%    want …~a~%" label i at
                       (subseq got (min from (length got)) (min (+ at 200) (length got)))
                       (subseq want (min from (length want)) (min (+ at 200) (length want))))))
    counts))

(defun revalidate-owed-file (handover output &key (verbose t))
  "The CL half of the Rust receiver's handover (internal record of 2026-11-24, decision of 2026-11-24).
   HANDOVER is a file of one JSON object a line, as the port's ratchet
   writes it ($PUL_OWED_OUT): a row's `set' and `name', a `list' index and
   the list's `owed' form (`xquf-owed'). Each is revalidated by pul-wire's
   REVALIDATE-OWED under the schemas the CL host holds for its row and
   their scope (XQUF-ROW-SCHEMAS), as CHECK-XQUF-EXPORT receives a strict or
   lax list (internal record of 2026-11-24), and written to OUTPUT a line each, its `owed'
   replaced by the `answer' (the ratchet's $PUL_REVALIDATED). Answers a
   plist: :LISTS read, :TREES (answered with trees), :ERRORS ((CODE .
   COUNT) …), :RAISED, each list REVALIDATE-OWED refused (LABEL MESSAGE),
   which has no answer line."
  (let ((counts (list :lists 0 :trees 0 :errors '() :raised '())))
    (with-open-file (out output :direction :output :if-exists :supersede :external-format :utf-8)
      (with-open-file (in handover :external-format :utf-8)
        (loop for line = (read-line in nil)
              while line
              when (plusp (length (string-trim " " line)))
                do (let* ((entry (pul-wire :read-json line))
                          (set (pul-wire :jget entry "set"))
                          (name (pul-wire :jget entry "name"))
                          (list (pul-wire :jget entry "list"))
                          (answer (handler-case
                                      (multiple-value-bind (schemas scope) (xquf-row-schemas entry)
                                        (let ((cl-xml-vocabularies/xsd:*vocabulary-scope*
                                                (or scope cl-xml-vocabularies/xsd:*vocabulary-scope*)))
                                          (pul-wire :revalidate-owed (pul-wire :jget entry "owed") :schemas schemas)))
                                    (error (e)
                                      (push (list (format nil "~a ~a list ~a" set name list)
                                                  (substitute #\Space #\Newline (princ-to-string e)))
                                            (getf counts :raised))
                                      nil))))
                     (incf (getf counts :lists))
                     (when answer
                       (let ((code (pul-wire :jget answer "error")))
                         (if (stringp code)
                             (incf (cdr (or (assoc code (getf counts :errors) :test #'equal)
                                            (first (push (cons code 0) (getf counts :errors))))))
                             (incf (getf counts :trees))))
                       (pul-wire :write-json (list :obj (cons "set" set) (cons "name" name) (cons "list" list)
                                                   (cons "answer" answer))
                                 out)
                       (terpri out))))))
    (setf (getf counts :raised) (reverse (getf counts :raised)))
    (when verbose
      (format t "~&~a: ~d lists, ~d answered with trees, errors ~s, ~d refused~%"
              (file-namestring handover) (getf counts :lists) (getf counts :trees)
              (getf counts :errors) (length (getf counts :raised)))
      (loop for (label message) in (getf counts :raised)
            do (format t "  REFUSED ~a: ~a~%" label message)))
    counts))

;;; ===================================================================
;;; The public conformance catalogue's QT half (internal record of 2026-12-06; decisions
;;; 1383, 1464)
;;; ===================================================================
;;;
;;; data/conformance-catalogue/qt/ (internal record of 2026-12-06) holds the census plans'
;;; text-derived cells in qt4tests' catalogue format. Its answers are the
;;; TEXT's, not the engine's, so this export keeps EVERY case — the universes
;;; above keep only the cases CL passes — and writes no CL verdict: a port
;;; judges each case by the catalogue's own result, with a booking of its own.

(defparameter +catalogue-virtual-root+ "file:///conformance-catalogue/qt/"
  "The catalogue export's virtual root: what +VIRTUAL-ROOT+ is for the QT3
   corpus, for the catalogue's qt/ directory.")

(defparameter +catalogue-40-specs+ '("XQ40" "XQ40+" "XP40" "XP40+")
  "The spec dependency values that make a catalogue case a 4.0 one.")

(defun catalogue-case-version (tc set-root)
  "\"4.0\" when every spec dependency value TC declares — else its set's,
   SET-ROOT — is a 4.0 one (+CATALOGUE-40-SPECS+), else \"3.1\": the pass of
   the label conformance-catalogue that runs it (CONFORMANCE-CATALOGUE-QT-OUTCOMES:
   an XQ31 case runs at 3.1, an XQ40+ case at 4.0). Read from the case's
   declaration, not from the engine's applicability, so a case whose feature
   the engine lacks is still exported, in its version."
  (flet ((specs (element)
           (loop for d in (qt::qt3-children element "dependency")
                 when (equal (qt::qt3-attr d "type") "spec")
                   append (remove "" (uiop:split-string (qt::qt3-attr d "value") :separator " ")
                                  :test #'string=))))
    (let ((values (or (specs tc) (specs set-root))))
      (if (and values (every (lambda (v) (member v +catalogue-40-specs+ :test #'string=)) values))
          "4.0"
          "3.1"))))

(defun catalogue-digest (root)
  "The catalogue directory ROOT's digest: the SHA-256 of its files' `SHA256
   PATH' lines (shasum's), sorted by path, PATH relative to ROOT — the tree
   digest the Swift port's frozen rows use (FrozenExportTests.treeDigest).
   (VALUES hex file-count)."
  (let* ((true (truename root))
         (digest-file (find-symbol "DIGEST-FILE" "IRONCLAD"))
         (digest-sequence (find-symbol "DIGEST-SEQUENCE" "IRONCLAD"))
         (hex (find-symbol "BYTE-ARRAY-TO-HEX-STRING" "IRONCLAD"))
         (rows (sort (loop for p in (directory (merge-pathnames "**/*.*" true))
                           unless (uiop:directory-pathname-p p)
                             collect (cons (enough-namestring p true)
                                           (funcall hex (funcall digest-file :sha256 p))))
                     #'string< :key #'car))
         (text (format nil "~{~a~}" (loop for (path . sha) in rows
                                          collect (format nil "~a  ~a~%" sha path)))))
    (values (funcall hex (funcall digest-sequence :sha256
                                  (sb-ext:string-to-octets text :external-format :utf-8)))
            (length rows))))

(defun export-catalogue-cases (output &key (root "data/conformance-catalogue/qt/") (verbose t)
                                           (parameter-documents t))
  "Write qt-catalogue-cases.json to OUTPUT (internal record of 2026-12-06; decisions of 2026-12-05, 2026-12-06):
   EVERY case of the public conformance catalogue's QT half (ROOT, relative to
   the project, qt4tests' catalogue format; internal record of 2026-12-06), each with the
   catalogue's own expected result, so a port judges it by the TEXT's answer
   with a booking of its own. The rows are qt3-xquery-cases.json's
   (XQUERY-CASE-JSON, version 5: the expression, environment, dependencies,
   \"spec\" and \"features\" — the Update Facility's XQUpdate among them —
   modules, the reader's IR and the expectation by ASSERTION->JSON), each with
   \"language-version\", \"3.1\" or \"4.0\" (CATALOGUE-CASE-VERSION), and read
   with the switches the label conformance-catalogue runs that version with
   (CALL-WITH-CONFORMANCE-CATALOGUE-QT: at 3.1 the XQuery band on and the
   Update Facility on, at 4.0 CALL-WITH-QT4-CORPUS's). No row carries a CL
   verdict, and ccx:spec-anchor is not read. Cases are written in the
   catalogue's order, each exactly once.
   The header: format \"qt-catalogue-cases\" version 1, \"row-version\" 5,
   \"corpus\" conformance-catalogue-qt-DIGEST12 and \"catalogue\" {root, files,
   digest} (CATALOGUE-DIGEST: the bytes the cases were read from, so a pin
   holds the catalogue whatever commit carries it), \"update-facility\" true,
   \"versions\" (the count at each), the run's environment variables, then
   documents, environments and cases, THE HEADER LAYOUT RULE's layout.
   PARITY: every test-case of the catalogue is written once, or this errors.
   PARAMETER-DOCUMENTS (default true since internal record of 2026-12-07, decision of 2026-12-07): the file
   a case's output:parameter-document names is among the documents, keyed by
   its path, as EXPORT-XQUERY-CASES carries them (internal record of 2026-12-07); NIL writes the
   export as it was before, the documents member without them.
   Returns (VALUES written read)."
  (unless (find-symbol "CALL-WITH-CONFORMANCE-CATALOGUE-QT" "CL-XML-VOCABULARIES/TEST")
    (let ((r (asdf:system-source-directory :cl-xml-vocabularies)))
      (load (merge-pathnames "test/gate-40.lisp" r))
      (load (merge-pathnames "test/conformance-catalogue-tests.lisp" r))))
  (let* ((call (find-symbol "CALL-WITH-CONFORMANCE-CATALOGUE-QT" "CL-XML-VOCABULARIES/TEST"))
         (sets-of (find-symbol "QT4-CATALOG-SETS" "CL-XML-VOCABULARIES/TEST"))
         (dir (uiop:ensure-directory-pathname (asdf:system-relative-pathname :cl-xml-vocabularies root)))
         (*documents* (make-hash-table :test #'equal))
         (*format-version* 4)
         (+virtual-root+ +catalogue-virtual-root+)
         (environments (make-hash-table :test #'equal))
         (rows (make-hash-table :test #'equal))
         (order '())
         (versions (list (cons "3.1" 0) (cons "4.0" 0)))
         (unsupported 0))
    (multiple-value-bind (digest files) (catalogue-digest dir)
      ;; each pass reads every case and writes those of its version, in the
      ;; static context that version's run gives it
      (dolist (pass '((31 . "3.1") (40 . "4.0")))
        (funcall call (car pass)
                 (lambda ()
                   (dolist (set-file (funcall sets-of))
                     (let* ((set-root (cl-xml-vocabularies/dom:document-element (qt::parse-qt3-file set-file)))
                            (set-collations (qt::qt3-set-default-collations set-root))
                            (set-language (qt::qt3-default-language-dependency set-root)))
                       (dolist (tc (qt::qt3-children set-root "test-case"))
                         (let ((key (cons set-file (qt::qt3-attr tc "name")))
                               (version (catalogue-case-version tc set-root)))
                           (when (string= (cdr pass) "3.1")
                             (push key order))
                           (when (string= version (cdr pass))
                             (when (gethash key rows)
                               (error "qt3-export: catalogue case ~a/~a twice" (car key) (cdr key)))
                             (let ((json (xquery-case-json tc set-root set-file environments
                                                           :set-collations set-collations
                                                           :set-language set-language
                                                           :parameter-documents parameter-documents)))
                               (when (search "\"unsupported\":" json) (incf unsupported))
                               (incf (cdr (assoc version versions :test #'string=)))
                               (setf (gethash key rows)
                                     (format nil "~a,\"language-version\":~a}"
                                             (subseq json 0 (1- (length json)))
                                             (json-string version))))))))))
                 :root dir))
      (setf order (nreverse order))
      ;; PARITY: every case read is written, once
      (let ((missing (remove-if (lambda (k) (gethash k rows)) order)))
        (when (or missing (/= (length order) (hash-table-count rows)))
          (error "qt3-export parity failure (catalogue): read ~a test-cases, wrote ~a~@[; not written: ~{~a~^, ~}~]"
                 (length order) (hash-table-count rows)
                 (mapcar (lambda (k) (format nil "~a/~a" (car k) (cdr k))) (subseq missing 0 (min 10 (length missing)))))))
      (ensure-directories-exist output)
      (with-open-file (out output :direction :output :if-exists :supersede
                                  :if-does-not-exist :create :external-format :utf-8)
        ;; every member after the first on a line of its own: THE HEADER
        ;; LAYOUT RULE, tools/export-manifest.lisp (internal record of 2026-10-31 S3)
        (format out "{\"format\":\"qt-catalogue-cases\",~%\"version\":1,~%\"row-version\":5,~%\"subset\":\"conformance-catalogue\",~%")
        (format out "\"corpus\":~a,~%" (json-string (format nil "conformance-catalogue-qt-~a" (subseq digest 0 12))))
        (format out "\"catalogue\":{\"root\":~a,\"files\":~d,\"digest\":~a},~%"
                (json-string root) files (json-string digest))
        (format out "\"virtual-root\":~a,~%\"grammars\":[\"xquery-grammar-31.json\",\"xquery-grammar-40.json\"],~%"
                (json-string +virtual-root+))
        (format out "\"update-facility\":true,~%")
        (format out "\"versions\":{~{~a~^,~}},~%"
                (loop for (v . n) in versions collect (format nil "~a:~d" (json-string v) n)))
        (write-environment-variables-member out)
        (format out "\"documents\":{~%")
        (let ((first t))
          (dolist (rel (sort (loop for k being the hash-keys of *documents* collect k) #'string<))
            (format out "~:[,~%~;~]~a:{\"base64\":\"~a\"}" first (json-string rel)
                    (base64-file (gethash rel *documents*)))
            (setf first nil)))
        (format out "},~%\"environments\":{~%")
        (let ((first t))
          (dolist (id (sort (loop for k being the hash-keys of environments collect k) #'string<))
            (format out "~:[,~%~;~]~a:~a" first (json-string id) (gethash id environments))
            (setf first nil)))
        (format out "},~%\"cases\":[~%~{~a~^,~%~}~%]}~%"
                (mapcar (lambda (k) (gethash k rows)) order)))
      (when verbose
        (format t "~&exported ~a catalogue case~:P (~{~a~^, ~}; ~a with a named unsupported part) to ~a~%"
                (length order) (loop for (v . n) in versions collect (format nil "~a at ~a" n v))
                unsupported (file-namestring output))
        (format t "  catalogue ~a: ~a file~:P, digest ~a; ~a environment~:P, ~a document~:P~%"
                root files digest (hash-table-count environments) (hash-table-count *documents*)))
      (values (hash-table-count rows) (length order)))))

(defun export-all (directory &key (verbose t) (version +export-version+) (tables t))
  "The files the ports read, into DIRECTORY (Swift's
   Tests/XPathTests/Resources/): qt3-universe.json, every catalogue set;
   qt3-cases.json, the hand list *SETS*; qt3-regex-cases.json,
   *REGEX-SETS*. A Rust or any other consumer reads the same shape.
   VERSION 4, the default (+EXPORT-VERSION+), writes those three as
   version 3 writes them, and beside them qt3-xquery-cases.json
   (EXPORT-XQUERY-CASES) and the reader's grammar,
   xquery-grammar-31.json and xquery-grammar-40.json
   (tools/emit-xquery-grammar.lisp) — and, since internal record of 2026-10-28 S2, the XPath
   3.1 REC's grammar, xquery-grammar-xpath-31.json, for a port's XPath
   mode; qt3-xquery-cases.json's \"grammars\" still names the two it is
   read by. Since internal record of 2026-10-28 S1, also qt3-xpath-oracle.json: the universe
   read by that XPath mode, with its parity against qt3-universe.json
   (WRITE-ORACLE); the other files are written as before. Since internal record of 2026-10-29
   S6, also qt4-xpath-oracle.json: the qt4tests corpus's XPath-route case
   bodies read by the XPath 4.0 mode and by src/parser under 4.0, with
   their parity (EXPORT-QT4-ORACLE). VERSION 3 or 2 writes the three XPath
   files of that version and nothing else, for a reader that knows no more.

   Since internal record of 2026-10-30 S6, also qt4-universe.json (EXPORT-QT4-UNIVERSE), the
   qt4tests universe the ports measure 4.0 against (Swift plan-0046 Q6).
   Since internal record of 2026-11-18 (decision of 2026-11-18), also qt3-outside-universe.json and
   qt4-outside-universe.json: every applicable case of each corpus that CL
   does NOT pass, each with CL's verdict (EXPORT-CASES :OUTSIDE), so a port
   judges the cases it was never shown; the universes written as before.
   Since internal record of 2026-11-21 (decision of 2026-11-21(a)), also qt4-xquf-cases.json
   (EXPORT-XQUF-CASES): every upd/ row of the qt4 catalogue and every XQUF
   pin cell, each with the pending update lists the engine applied and
   the trees after each (tools/pul-wire.lisp's form, version 2), written
   after the other corpus files and changing none of them.
   Since internal record of 2026-11-23 (decision of 2026-11-23), also xquery-update-grammar.json and
   xquery-update-categories.json beside the grammars (EMIT-XQUF in
   tools/emit-xquery-grammar.lisp): the update facility's grammar delta
   and its category walker as data, kind \"grammar\".
   Since internal record of 2026-12-06 (decisions of 2026-12-05, 2026-12-06), also qt-catalogue-cases.json
   (EXPORT-CATALOGUE-CASES): every case of the public conformance
   catalogue's QT half with the catalogue's own expected result, written
   after the update cases and changing no other file.
   Since internal record of 2026-10-30 S4 (Rust plan-0049 P1, P2), VERSION 4 also writes, FIRST,
   before any case runs, the generated tables under generated/
   (EMIT-GENERATED-TABLES; TABLES NIL leaves them out), and LAST
   export-manifest.json (tools/export-manifest.lisp): every file this call
   wrote — and no other — with its SHA-256, size, kind, engine revision and
   emitter. Since internal record of 2026-10-31 S3 every JSON file it writes, the manifest
   included, follows THE HEADER LAYOUT RULE (tools/export-manifest.lisp:
   every top-level member after the first begins a line of its own), and
   EXPORT-ALL errors on a file that does not. Since internal record of 2026-11-06 S2b, VERSION 4
   also copies specs/functions-and-operators-40.xml, the F&O 4.0 draft the
   engine's 4.0 signatures are derived from, into DIR/specs/ byte for byte,
   kind \"spec\"; the generated tables carry CL's F&O 4.0 signature index
   (FunctionSignaturesFO40.generated.swift, function_signatures_40.rs).
   Answers the manifest's pathname (VERSION 4) or NIL."
  (unless (member version '(2 3 4))
    (error "qt3-export: no version ~s (2, 3 or 4)" version))
  (let* ((dir (uiop:ensure-directory-pathname directory))
         (xpath-version (min version 3))
         (written '()))
    (flet ((wrote (name kind &optional (emitter "tools/emit-qt3-cases.lisp"))
             ;; the format version a file states is its emitter version here
             (push (list (merge-pathnames name dir) kind emitter nil) written)
             (merge-pathnames name dir)))
      (when (and (= version 4) tables)
        (ensure-directories-exist dir)
        (setf written (append (reverse (emit-generated-tables dir)) written)))
      (export-cases :output (wrote "qt3-universe.json" "export") :verbose verbose
                    :version xpath-version
                    :oracle (and (= version 4) (wrote "qt3-xpath-oracle.json" "export")))
      (export-sets :output (wrote "qt3-cases.json" "export") :verbose verbose
                   :version xpath-version)
      (export-cases :sets *regex-sets* :subset "regex"
                    :output (wrote "qt3-regex-cases.json" "export") :verbose verbose
                    :version xpath-version)
      (when (= version 4)
        (export-xquery-cases :output (wrote "qt3-xquery-cases.json" "export") :verbose verbose)
        (export-qt4-oracle (wrote "qt4-xpath-oracle.json" "export") :verbose verbose)
        (export-qt4-universe (wrote "qt4-universe.json" "export") :verbose verbose)
        ;; the other side of each universe's line (internal record of 2026-11-18, decision of 2026-11-18):
        ;; every applicable case CL does not pass, with CL's verdict
        (export-cases :output (wrote "qt3-outside-universe.json" "export") :verbose verbose
                      :subset "outside-universe" :outside t)
        (export-qt4-universe (wrote "qt4-outside-universe.json" "export") :verbose verbose
                             :outside t)
        ;; the update cases with the lists the engine applied (internal record of 2026-11-21,
        ;; decision of 2026-11-21(a)): every upd/ row and XQUF pin cell — after the
        ;; other corpus files, since the pins it runs write their fixtures
        (export-xquf-cases :output (wrote "qt4-xquf-cases.json" "export") :verbose verbose)
        ;; the public conformance catalogue's QT half, every case with the
        ;; catalogue's own answer (internal record of 2026-12-06, decisions of 2026-12-05 and 2026-12-06)
        (export-catalogue-cases (wrote "qt-catalogue-cases.json" "export") :verbose verbose)
        (unless (let ((p (find-package "CL-XML-VOCABULARIES/XQUERY-GRAMMAR-JSON")))
                  (and p (fboundp (find-symbol "EMIT-ALL" p))))
          (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/emit-xquery-grammar.lisp")))
        (dolist (path (funcall (find-symbol "EMIT-ALL" "CL-XML-VOCABULARIES/XQUERY-GRAMMAR-JSON") dir))
          (push (list path "grammar" "tools/emit-xquery-grammar.lisp" nil) written))
        ;; the update facility's grammar delta and category table beside
        ;; them (internal record of 2026-11-23, decision of 2026-11-23): the ports generate their update
        ;; readers and walkers from these as their readers from the above
        (dolist (path (funcall (find-symbol "EMIT-XQUF" "CL-XML-VOCABULARIES/XQUERY-GRAMMAR-JSON") dir))
          (push (list path "grammar" "tools/emit-xquery-grammar.lisp" nil) written))
        ;; the F&O 4.0 draft the engine reads its 4.0 signatures from, byte
        ;; for byte, so a port that writes its own table from the same draft
        ;; (Swift's Sources/XPath/FunctionSignatures40.generated.swift,
        ;; tools/fo40-signatures.py) holds it to the manifest's row by path,
        ;; and a draft adopted here is red in the port at its next re-pin
        ;; (Swift plan-0094 S2, plan-0082 Q2; internal record of 2026-11-06 S2b). Not JSON, so
        ;; its emitter version is stated here.
        (let ((spec (asdf:system-relative-pathname :cl-xml-vocabularies
                                                   "specs/functions-and-operators-40.xml"))
              (copy (merge-pathnames "specs/functions-and-operators-40.xml" dir)))
          (ensure-directories-exist copy)
          (uiop:copy-file spec copy)
          (push (list copy "spec" "tools/emit-qt3-cases.lisp" 1) written))
        (unless (let ((p (find-package "CL-XML-VOCABULARIES/EXPORT-MANIFEST")))
                  (and p (fboundp (find-symbol "WRITE-EXPORT-MANIFEST" p))))
          (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/export-manifest.lisp")))
        ;; THE HEADER LAYOUT RULE (tools/export-manifest.lisp, internal record of 2026-10-31 S3):
        ;; every JSON file written, judged before the manifest vouches for it,
        ;; and the manifest after it is written
        (flet ((judge (path)
                 (let ((problem (funcall (find-symbol "HEADER-LAYOUT-PROBLEM" "CL-XML-VOCABULARIES/EXPORT-MANIFEST")
                                         path)))
                   (when problem
                     (error "qt3-export: ~a breaks the header layout rule (tools/export-manifest.lisp): ~a"
                            path problem)))))
          (dolist (row written)
            (when (string-equal (pathname-type (first row)) "json")
              (judge (first row))))
          (let ((manifest (funcall (find-symbol "WRITE-EXPORT-MANIFEST" "CL-XML-VOCABULARIES/EXPORT-MANIFEST")
                                   dir (reverse written))))
            (judge manifest)
            (when verbose
              (format t "~&export-manifest.json: ~d file~:P~%" (length written)))
            manifest))))))
