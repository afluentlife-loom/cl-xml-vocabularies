;;;; xqueryx-emit.lisp — the IR → XQueryX emitter: XQUERYX:TRANSLATE run
;;;; backwards.
;;;;
;;;; The XQuery self-consistency arc (narrative xquery-self-consistency-
;;;; 2026-10) holds four arrows to one IR. Arrow 1, parse-xquery(text) ≡
;;;; translate(xqx), is the differential. THIS file is arrow 2's missing
;;;; half: EMIT turns the canonical IR into an XQueryX 3.1 document, and
;;;; translate(emit(ir)) ≡ ir is the ratchet (RUN-XQUERYX-DIFFERENTIAL's
;;;; :EMIT counts). Arrow 4 — W3C's own tools/xqueryx.xsl over emit(ir),
;;;; back through the reader — becomes possible once this exists.
;;;;
;;;; THE SHAPE. One emitter per IR head, DEFINE-XQX-EMIT, the mirror of
;;;; DEFINE-XQX's one clause per element; every head the translator reaches
;;;; through a table (+BINARY-OPS+, +AXES+, +KIND-TESTS+) is emitted through
;;;; the SAME table read the other way, so an element name is written once.
;;;; A head with no emitter signals XQUERYX-EMIT-UNSUPPORTED naming it — the
;;;; ratchet's bucket — never a guessed element.
;;;;
;;;; AN EXTENSION'S HEADS are registered into the same table by the
;;;; extension, which this file does not name: the XQuery Update Facility's,
;;;; as XQUF 3.0 Appendix E spells them, by src/xquery-update/xqueryx.lisp
;;;; when cl-xml-vocabularies/xquery-update loads (internal record of 2026-11-23), which also
;;;; registers the translator's clauses for those elements. A prolog SETTER
;;;; an extension carries as an inner stamp is registered the same way
;;;; (REGISTER-SETTER-EMITTER): the facility's revalidation mode, as
;;;; Appendix E.1's revalidationDecl (internal record of 2026-11-24). A form an extension's
;;;; XQueryX cannot spell is XQUERYX-NO-STANDARD-SPELLING, with its reason.
;;;;
;;;; The emitter writes TEXT (EMIT-XQUERYX) and the caller parses it: the
;;;; round trip is then the translator's own door (TRANSLATE-DOCUMENT), and
;;;; what the schema validates is exactly what the translator reads.

(in-package #:cl-xml-vocabularies/xqueryx)

(define-condition xqueryx-emit-unsupported (xqueryx-error)
  ((head :initarg :head :reader xqueryx-emit-unsupported-head))
  (:report (lambda (c s)
             (format s "XQueryX emit: no emitter for the IR head ~s"
                     (xqueryx-emit-unsupported-head c)))))

(define-condition xqueryx-no-standard-spelling (xqueryx-emit-unsupported)
  ((reason :initarg :reason :reader xqueryx-no-standard-spelling-reason))
  (:report (lambda (c s)
             (format s "XQueryX emit: ~s has no standard spelling: ~a"
                     (xqueryx-emit-unsupported-head c) (xqueryx-no-standard-spelling-reason c))))
  (:documentation
   "A form the language has but its XQueryX does not spell — the schema that
    defines its elements admits no document meaning it — refused with
    REASON, which says what the schema holds where the form needs more.
    Nothing is invented for it (internal record of 2026-11-24, decision of 2026-11-23: the update
    export writes it {\"no-standard-spelling\": REASON}, and a port compares
    such a text by its text). A kind of XQUERYX-EMIT-UNSUPPORTED, so every
    handler of that still takes it; signalled by an extension's emitters,
    the update facility's (src/xquery-update/xqueryx.lisp)."))

(defvar *emitters* (make-hash-table :test 'eq)
  "IR head keyword -> (function (form stream)) writing its XQueryX.")

(defmacro define-xqx-emit (head (form stream) &body body)
  "Register the emitter for the IR HEAD: BODY writes FORM's XQueryX to
   STREAM. The inverse of one DEFINE-XQX clause (or table row)."
  `(setf (gethash ,head *emitters*)
         (lambda (,form ,stream)
           (declare (ignorable ,form ,stream))
           ,@body)))

;;; ===================================================================
;;; Writing
;;; ===================================================================

(defun emit-escape (string stream &optional attribute)
  "STRING as XML character data (ATTRIBUTE: as an attribute value)."
  (loop for c across string
        do (case c
             (#\& (write-string "&amp;" stream))
             (#\< (write-string "&lt;" stream))
             (#\> (write-string "&gt;" stream))
             (#\" (if attribute (write-string "&quot;" stream) (write-char c stream)))
             (#\Return (write-string "&#xD;" stream))
             (t (if (and attribute (member c '(#\Tab #\Newline)))
                    (format stream "&#x~x;" (char-code c))
                    (write-char c stream))))))

(defmacro with-xqx ((stream name &rest attributes) &body body)
  "Write <xqx:NAME ATTRIBUTES…>BODY</xqx:NAME> to STREAM. ATTRIBUTES are
   (LOCAL VALUE) pairs, written xqx:LOCAL, a NIL VALUE omitted."
  (let ((s (gensym "S")))
    `(let ((,s ,stream))
       (write-string "<xqx:" ,s) (write-string ,name ,s)
       ,@(loop for (local value) in attributes
               collect `(let ((v ,value))
                          (when v
                            (write-string " xqx:" ,s) (write-string ,local ,s)
                            (write-string "=\"" ,s) (emit-escape v ,s t) (write-string "\"" ,s))))
       (write-string ">" ,s)
       ,@body
       (write-string "</xqx:" ,s) (write-string ,name ,s) (write-string ">" ,s))))

(defun emit-text-element (name text stream &rest attributes)
  "<xqx:NAME ATTRIBUTES…>TEXT</xqx:NAME>; ATTRIBUTES a plist of local
   name strings and values."
  (write-string "<xqx:" stream) (write-string name stream)
  (loop for (local value) on attributes by #'cddr
        when value
          do (write-string " xqx:" stream) (write-string local stream)
             (write-string "=\"" stream) (emit-escape value stream t) (write-string "\"" stream))
  (write-string ">" stream)
  (emit-escape text stream)
  (write-string "</xqx:" stream) (write-string name stream) (write-string ">" stream))

(defun emit-expr (form stream)
  "FORM, an IR expression, as its XQueryX element."
  (let ((emitter (and (consp form) (gethash (first form) *emitters*))))
    (unless emitter
      (error 'xqueryx-emit-unsupported :head (if (consp form) (first form) form)))
    (funcall emitter form stream)))

(defun emit-wrapped (name form stream)
  "<xqx:NAME>FORM</xqx:NAME> — a one-child wrapper, the inverse of XL-ONLY."
  (with-xqx (stream name) (emit-expr form stream)))

;;; ===================================================================
;;; Names
;;; ===================================================================

(defun emit-symbol-name (element symbol stream)
  "A name the reader resolved to SYMBOL (a variable, a parameter) as an
   EQName element: its local name, and its namespace as xqx:URI — the
   form QNAME-STRING reads back to the same expanded name."
  (let ((uri (cl-xml-vocabularies/eqname:name-uri symbol)))
    (emit-text-element element (symbol-name symbol) stream
                       "URI" (and uri (plusp (length uri)) uri))))

(defun emit-variable-name (element name stream)
  "A variable NAME — a symbol (the reader) or a lexical string — as ELEMENT."
  (if (symbolp name)
      (emit-symbol-name element name stream)
      (let ((colon (position #\: name)))
        (if (and colon (not (eql 0 (search "Q{" name))))
            (emit-text-element element (subseq name (1+ colon)) stream "prefix" (subseq name 0 colon))
            (emit-text-element element name stream)))))

(defun emit-function-name (element name stream)
  "A function NAME as FN-NAME-OF reads it: a bare string, (:QFUNC prefix
   local) or (:QFUNC (:URI uri) local)."
  (cond ((stringp name) (emit-text-element element name stream))
        ((and (consp name) (eq (first name) :qfunc) (consp (second name)))
         (emit-text-element element (third name) stream "URI" (second (second name))))
        ((and (consp name) (eq (first name) :qfunc))
         (emit-text-element element (third name) stream "prefix" (second name)))
        (t (error 'xqueryx-emit-unsupported :head (list :function-name name)))))

(defun emit-type-name (element name stream)
  "A type name as TYPE-NAME-OF reads it: (PREFIX LOCAL) for an
   :ATOMIC-TYPE's two strings, or a bare local name."
  (destructuring-bind (prefix local) name
    (cond ((and (consp prefix) (eq (first prefix) :uri))
           (emit-text-element element local stream "URI" (second prefix)))
          (t (emit-text-element element local stream "prefix" (and prefix (plusp (length prefix)) prefix))))))

;;; ===================================================================
;;; Constants, variables, calls
;;; ===================================================================

(define-xqx-emit :literal (f s)
  (with-xqx (s "stringConstantExpr") (emit-text-element "value" (second f) s)))

(defun emit-double-lexical (x)
  "X, a double (or an INF/NaN sentinel), as an xs:double lexical form
   PARSE-DOUBLE reads back to X: always with an exponent."
  (cond ((eq x xnum:+positive-infinity+) "INF")
        ((eq x xnum:+negative-infinity+) "-INF")
        ((eq x xnum:+nan+) "NaN")
        (t (let* ((*read-default-float-format* 'double-float)
                  (text (prin1-to-string x))
                  (e (position-if (lambda (c) (char-equal c #\e)) text)))
             (if e
                 (concatenate 'string (subseq text 0 e) "E" (subseq text (1+ e)))
                 (concatenate 'string text "E0"))))))

(defun emit-decimal-lexical (x)
  "X, an exact decimal (a ratio, or an XPATH-DECIMAL keeping its scale),
   as the xs:decimal lexical form DECIMAL-LITERAL reads back to X."
  (multiple-value-bind (value scale)
      (if (xnum:xpath-decimal-p x)
          (values (xnum:xpath-decimal-value x) (xnum:xpath-decimal-scale x))
          (values x nil))
    (let* ((negative (minusp value))
           (value (abs value))
           (digits (or scale
                       ;; a ratio whose denominator divides a power of ten
                       (loop for d from 1 to 400
                             when (integerp (* value (expt 10 d))) return d
                             finally (return 30))))
           (scaled (round (* value (expt 10 digits))))
           (text (format nil "~d" scaled)))
      (when (< (length text) (1+ digits))
        (setf text (concatenate 'string (make-string (- (1+ digits) (length text)) :initial-element #\0) text)))
      (format nil "~:[~;-~]~a.~a" negative
              (subseq text 0 (- (length text) digits))
              (subseq text (- (length text) digits))))))

(define-xqx-emit :number (f s)
  (let ((x (second f)))
    (cond ((integerp x)
           (with-xqx (s "integerConstantExpr") (emit-text-element "value" (format nil "~d" x) s)))
          ((or (rationalp x) (xnum:xpath-decimal-p x))
           (with-xqx (s "decimalConstantExpr") (emit-text-element "value" (emit-decimal-lexical x) s)))
          ((or (floatp x) (member x (list xnum:+positive-infinity+ xnum:+negative-infinity+ xnum:+nan+)))
           (with-xqx (s "doubleConstantExpr") (emit-text-element "value" (emit-double-lexical x) s)))
          (t (error 'xqueryx-emit-unsupported :head (list :number (type-of x)))))))

(define-xqx-emit :variable (f s)
  (with-xqx (s "varRef") (emit-variable-name "name" (second f) s)))

(define-xqx-emit :context-item (f s)
  (with-xqx (s "contextItemExpr")))

(define-xqx-emit :sequence (f s)
  (with-xqx (s "sequenceExpr")
    (dolist (m (rest f)) (emit-expr m s))
    ;; ONE member: SEQUENCEEXPR collapses a one-child sequenceExpr to its
    ;; child, so the member is written beside an empty sequence, which
    ;; sequence-member flattening drops — `(x, ())', the corpus's own
    ;; spelling of the reader's (:SEQUENCE X) (QT3 K2-CompareFunc-1)
    (when (= 1 (length (rest f))) (with-xqx (s "sequenceExpr")))))

(define-xqx-emit :placeholder (f s)
  (with-xqx (s "argumentPlaceholder")))

(define-xqx-emit :keyword-argument (f s)
  ;; XQueryX 3.1 has no element for a keyword argument (it is XQuery 4.0
  ;; syntax, and specs/ tracks no XQueryX 4.0 schema): refused by name
  ;; rather than written as something the translator would read back
  ;; differently.
  (error 'xqueryx-emit-unsupported :head :keyword-argument))

(define-xqx-emit :pipeline (f s)
  ;; XQueryX 3.1 has no element for the pipeline operator (XQuery 4.0) —
  ;; and so none for a focus function, whose body is one: refused by name.
  (error 'xqueryx-emit-unsupported :head :pipeline))

(define-xqx-emit :but-with (f s)
  ;; XQueryX 3.1 has no element for the but with operator (XQuery 4.0):
  ;; refused by name (internal record of 2026-11-12 S2)
  (error 'xqueryx-emit-unsupported :head :but-with))

(define-xqx-emit :coerce (f s)
  ;; XQueryX 3.1 has no element for the coerce expression (XQuery 4.0):
  ;; refused by name (internal record of 2026-11-16 S2)
  (error 'xqueryx-emit-unsupported :head :coerce))

(defun emit-arguments (args stream)
  (when args
    (with-xqx (stream "arguments") (dolist (a args) (emit-expr a stream)))))

(define-xqx-emit :call (f s)
  (with-xqx (s "functionCallExpr")
    (emit-function-name "functionName" (second f) s)
    (emit-arguments (cddr f) s)))

(define-xqx-emit :named-fn-ref (f s)
  (with-xqx (s "namedFunctionRef")
    (emit-function-name "functionName" (second f) s)
    (with-xqx (s "integerConstantExpr") (emit-text-element "value" (format nil "~d" (third f)) s))))

;;; ===================================================================
;;; Operators — +BINARY-OPS+ read backwards
;;; ===================================================================

(defun install-binary-op-emitters ()
  "One emitter per +BINARY-OPS+ row, its operands in the wrappers the
   schema gives that element (BINARY-OPERANDS reads every spelling back)."
  (loop for (name . head) in +binary-ops+
        do (let ((name name))
             (setf (gethash head *emitters*)
                   (lambda (f s)
                     (with-xqx (s name)
                       (cond ((string= name "rangeSequenceExpr")
                              (emit-wrapped "startExpr" (second f) s)
                              (emit-wrapped "endExpr" (third f) s))
                             ((string= name "simpleMapExpr")
                              (emit-as-path (second f) s)
                              (emit-as-path (third f) s))
                             (t
                              (emit-wrapped "firstOperand" (second f) s)
                              (emit-wrapped "secondOperand" (third f) s)))))))))
(install-binary-op-emitters)

(define-xqx-emit :neg (f s)
  (with-xqx (s "unaryMinusOp") (emit-wrapped "operand" (second f) s)))

(define-xqx-emit :pos (f s)
  (with-xqx (s "unaryPlusOp") (emit-wrapped "operand" (second f) s)))

(define-xqx-emit :if (f s)
  (with-xqx (s "ifThenElseExpr")
    (emit-wrapped "ifClause" (second f) s)
    (emit-wrapped "thenClause" (third f) s)
    (emit-wrapped "elseClause" (fourth f) s)))

;;; ===================================================================
;;; Postfix: a filter's predicates, dynamic calls and lookups
;;; ===================================================================

(defun emit-lookup-key (key stream)
  "A lookup KEY as LOOKUP-KEY-VALUE reads it."
  (cond ((eq key '*) (with-xqx (stream "star")))
        ((integerp key)
         (with-xqx (stream "integerConstantExpr") (emit-text-element "value" (format nil "~d" key) stream)))
        ((stringp key) (emit-text-element "NCName" key stream))
        ;; a parenthesized key: LOOKUP-KEY-VALUE reads any element but an
        ;; integer or NCName as (:PAREN …) of it
        ((and (consp key) (eq (first key) :paren))
         (with-xqx (stream "sequenceExpr") (emit-expr (second key) stream)))
        (t (error 'xqueryx-emit-unsupported :head (list :lookup-key key)))))

(defun emit-postfix (postfix stream)
  "One element of a :FILTER chain after its base, as APPLY-POSTFIX reads it."
  (cond ((and (consp postfix) (eq (first postfix) :dynamic-call))
         (with-xqx (stream "arguments") (dolist (a (rest postfix)) (emit-expr a stream))))
        ((and (consp postfix) (eq (first postfix) :lookup-op))
         (with-xqx (stream "lookup") (emit-lookup-key (second postfix) stream)))
        (t (with-xqx (stream "predicate") (emit-expr postfix stream)))))

(defparameter +primary-heads+
  '(:literal :number :variable :context-item :call :sequence :element :text :document
    :comment :pi :named-fn-ref :inline-fn :map-ctor :square-array :curly-array)
  "The IR heads whose XQueryX element is in the schema's filterExpr group —
   what may stand in a <filterExpr> or a <functionItem>. (A constructor
   :ATTRIBUTE / :NAMESPACE too, and a :FILTER ending in a dynamic call,
   which is a <dynamicFunctionInvocationExpr>: PRIMARY-FORM-P.)")

(defun primary-form-p (form)
  (and (consp form)
       (or (member (first form) +primary-heads+)
           (and (member (first form) '(:attribute :namespace))
                (cl-xml-vocabularies/eval::axis-head-constructor-p form))
           (and (eq (first form) :filter)
                (let ((last (car (last form))))
                  (and (consp last) (eq (first last) :dynamic-call)))))))

(defun emit-primary (form stream)
  "FORM where the schema wants a filterExpr-group element: as itself, or
   parenthesized — a one-member <sequenceExpr>, which SEQUENCEEXPR reads
   back to FORM."
  (if (primary-form-p form)
      (emit-expr form stream)
      (with-xqx (stream "sequenceExpr") (emit-expr form stream))))

(defun emit-as-path (form stream)
  "FORM as a <pathExpr> (a simpleMapExpr operand): itself when it is one,
   else a one-step path whose filter step is FORM, which STEP-FORM reads
   back to FORM."
  (if (and (consp form)
           (or (eq (first form) :path)
               (and (rassoc (first form) +axes+)
                    (not (cl-xml-vocabularies/eval::axis-head-constructor-p form)))
               (and (eq (first form) :filter) (not (primary-form-p form)))))
      (emit-expr form stream)
      (with-xqx (stream "pathExpr")
        (with-xqx (stream "stepExpr") (with-xqx (stream "filterExpr") (emit-primary form stream))))))

(define-xqx-emit :filter (f s) (emit-filter-form f s))

(defun emit-filter-form (f s)
  ;; The postfix chain up to its LAST dynamic call is a
  ;; <dynamicFunctionInvocationExpr> (the schema has no `arguments' in a
  ;; step); what follows it, predicates and lookups, a filter step on that.
  ;; FILTER-EXTEND reads both back into this one flat chain.
  (let* ((postfixes (cddr f))
         (cut (position-if (lambda (p) (and (consp p) (eq (first p) :dynamic-call)))
                           postfixes :from-end t)))
    ;; (no chain is NESTED since S4b: PARSER:POSTFIX-CHAIN splices an arrow's
    ;; parenthesized specifier, `U => (F)(A…)', into F's chain, so the
    ;; arrowExpr this wrote for one, ArrowPostfix-105, is an invocation)
    (if (and cut (= cut (1- (length postfixes))))
        ;; predicates just before the call are the invocation's own
        ;; <predicates>, as the corpus writes `F[1](A)' (fn-contains-token-52);
        ;; folded into the function item, xqueryx.xsl parenthesized it
        (let* ((pre (subseq postfixes 0 cut))
               (k (1+ (or (position-if (lambda (p) (and (consp p) (member (first p) '(:dynamic-call :lookup-op))))
                                       pre :from-end t)
                          -1)))
               (chain (subseq pre 0 k))
               (predicates (subseq pre k)))
          (with-xqx (s "dynamicFunctionInvocationExpr")
            (with-xqx (s "functionItem")
              (emit-primary (if chain (list* :filter (second f) chain) (second f)) s))
            (when predicates
              (with-xqx (s "predicates") (dolist (p predicates) (emit-expr p s))))
            (with-xqx (s "arguments") (dolist (a (rest (nth cut postfixes))) (emit-expr a s)))))
        (with-xqx (s "pathExpr") (emit-filter-step f s)))))

(defun emit-filter-step (form stream)
  "FORM, a path step that is no axis step, as a <stepExpr>: its primary in
   <filterExpr> (EMIT-PRIMARY — a chain up to its last dynamic call is one
   <dynamicFunctionInvocationExpr>) and the predicates and lookups after."
  (let* ((filter-p (and (consp form) (eq (first form) :filter) (not (primary-form-p form))))
         (postfixes (and filter-p (cddr form)))
         (cut (position-if (lambda (p) (and (consp p) (eq (first p) :dynamic-call)))
                           postfixes :from-end t))
         (base (cond ((not filter-p) form)
                     (cut (list* :filter (second form) (subseq postfixes 0 (1+ cut))))
                     (t (second form))))
         (tail (if cut (subseq postfixes (1+ cut)) postfixes)))
    (with-xqx (stream "stepExpr")
      (with-xqx (stream "filterExpr") (emit-primary base stream))
      (dolist (p tail) (emit-postfix p stream)))))

;;; ===================================================================
;;; Maps, arrays, quantifiers, inline functions
;;; ===================================================================

(define-xqx-emit :map-ctor (f s)
  ;; XQueryX 3.1's mapConstructorEntry is a mapKeyExpr and a mapValueExpr:
  ;; it has no spelling for a key-less 4.0 entry (:ENTRIES . EXPR)
  (when (find :entries (rest f) :key #'car)
    (error 'xqueryx-emit-unsupported :head (list :map-ctor :entries)))
  (with-xqx (s "mapConstructor")
    (loop for (key . value) in (rest f)
          do (with-xqx (s "mapConstructorEntry")
               (emit-wrapped "mapKeyExpr" key s)
               (emit-wrapped "mapValueExpr" value s)))))

(define-xqx-emit :square-array (f s)
  (with-xqx (s "arrayConstructor")
    (with-xqx (s "squareArray") (dolist (m (rest f)) (emit-wrapped "arrayElem" m s)))))

(define-xqx-emit :curly-array (f s)
  (with-xqx (s "arrayConstructor")
    (with-xqx (s "curlyArray") (when (second f) (emit-wrapped "arrayElem" (second f) s)))))

(defun emit-binding-clause (binding stream)
  "(:BINDING NAME EXPR [TYPE]) as a quantified expression's in-clause."
  (destructuring-bind (name expr &key type) (rest binding)
    (with-xqx (stream "quantifiedExprInClause")
      (with-xqx (stream "typedVariableBinding")
        (emit-variable-name "varName" name stream)
        (when type (emit-sequence-type "typeDeclaration" type stream)))
      (emit-wrapped "sourceExpr" expr stream))))

(dolist (head '(:some :every))
  (let ((head head))
    (setf (gethash head *emitters*)
          (lambda (f s)
            (with-xqx (s "quantifiedExpr")
              (emit-text-element "quantifier" (if (eq head :some) "some" "every") s)
              (dolist (b (second f)) (emit-binding-clause b s))
              (emit-wrapped "predicateExpr" (third f) s))))))

(define-xqx-emit :inline-fn (f s)
  (destructuring-bind (params return-type body &rest opts) (rest f)
    (with-xqx (s "inlineFunctionExpr")
      ;; its annotations, as a declaration's are emitted (afl-fa FA1)
      (emit-declaration-annotations opts s)
      (with-xqx (s "paramList")
        (dolist (p params)
          (with-xqx (s "param")
            (emit-variable-name "varName" (second p) s)
            (when (third p) (emit-sequence-type "typeDeclaration" (third p) s)))))
      (when return-type (emit-sequence-type "typeDeclaration" return-type s))
      (emit-wrapped "functionBody" body s))))

(defun emit-annotation-arguments (values stream)
  "An annotation's constants VALUES — the VALUE-IRs XQ::ANNOTATION-IR keeps
   after its name — as the <arguments> of its <annotation>, nothing when
   there are none. XQueryX 3.1's `arguments' is a literalList of
   constantExpr, so a constant that is no string or number literal (the
   XQuery 4.0 draft's `-1', `true()', a QName literal) is refused by name.
   The one writing of them for a declaration's annotations
   (EMIT-DECLARATION-ANNOTATIONS) and a function test's assertions
   (EMIT-FUNCTION-LIKE-TEST, internal record of 2026-11-23)."
  (when values
    (with-xqx (stream "arguments")
      (dolist (value values)
        (unless (member (and (consp value) (first value)) '(:literal :number))
          (error 'xqueryx-emit-unsupported :head '(:annotation :constant)))
        (emit-expr value stream)))))

;;; ===================================================================
;;; Types — the inverse of SEQUENCE-TYPE / ITEM-TYPE / SINGLE-TYPE
;;; ===================================================================

(defun emit-function-like-test (item stream)
  "A function, map or array test, the inverse of ITEM-TYPE's arms for them."
  (ecase (first item)
    (:function-test
     ;; (:FUNCTION-TEST :WILDCARD|PARAMS [RETURN] [:ANNOTATIONS (((URI . LOCAL) VALUE-IR …) …)]):
     ;; each assertion with its constants (internal record of 2026-11-23)
     (let ((annotations (getf (if (eq (second item) :wildcard) (cddr item) (cdddr item)) :annotations)))
       (flet ((annotate ()
                (loop for ((uri . local) . values) in annotations
                      do (with-xqx (stream "annotation")
                           (emit-text-element "annotationName" local stream "URI" uri)
                           (emit-annotation-arguments values stream)))))
     (cond ((eq (second item) :wildcard) (with-xqx (stream "anyFunctionTest") (annotate)))
           (t (with-xqx (stream "typedFunctionTest")
                (annotate)
                ;; always, empty for `function() as T', as the corpus writes
                ;; it (xs-error-015): xqueryx.xsl writes the `()' from it
                (with-xqx (stream "paramTypeList")
                  (dolist (p (second item)) (emit-sequence-type "sequenceType" p stream)))
                (emit-sequence-type "sequenceType" (third item) stream)))))))
    (:map-test
     (if (rest item)
         (with-xqx (stream "typedMapTest")
           (emit-item-type (second item) stream)
           (emit-sequence-type "sequenceType" (third item) stream))
         (with-xqx (stream "anyMapTest"))))
    (:array-test
     (if (rest item)
         (with-xqx (stream "typedArrayTest") (emit-sequence-type "sequenceType" (second item) stream))
         (with-xqx (stream "anyArrayTest"))))))

(defun emit-item-type (item stream)
  "The item-type half of a sequence type, the inverse of ITEM-TYPE."
  (cond ((not (consp item)) (error 'xqueryx-emit-unsupported :head (list :item-type item)))
        ((eq (first item) :atomic-type) (emit-type-name "atomicType" (rest item) stream))
        ((equal item '(:kind-test :item)) (with-xqx (stream "anyItemType")))
        ((member (first item) '(:function-test :map-test :array-test)) (emit-function-like-test item stream))
        ((eq (first item) :kind-test) (emit-node-test item stream))
        (t (error 'xqueryx-emit-unsupported :head (list :item-type (first item))))))

(defun emit-sequence-type (element type stream)
  "(:SEQ-TYPE ITEM [OCCURRENCE]) as ELEMENT (typeDeclaration / sequenceType)."
  (destructuring-bind (item &optional occurrence) (rest type)
    (with-xqx (stream element)
      (if (equal item '(:kind-test :empty-sequence))
          (with-xqx (stream "voidSequenceType"))
          (progn
            ;; an occurrence on a typed function test belongs to the test,
            ;; not to its return type: `(function() as T)*' — the corpus's
            ;; <parenthesizedItemType> (hof-912), which ITEM-TYPE unwraps
            (if (and occurrence (eq (first item) :function-test) (not (eq (second item) :wildcard)))
                (with-xqx (stream "parenthesizedItemType") (emit-item-type item stream))
                (emit-item-type item stream))
                 (when occurrence
                   (emit-text-element "occurrenceIndicator" (string-downcase (symbol-name occurrence)) stream)))))))

(defun emit-single-type (type stream)
  "(:SINGLE-TYPE (:ATOMIC-TYPE …) [:OPTIONAL]). A target that is no type
   name is the XQuery 4.0 draft's CastTarget, which XQueryX 3.1's
   singleType cannot spell: refused by name (2026-10-12; until then its
   members were written as if they were a type name's parts)."
  (unless (eq (first (second type)) :atomic-type)
    (error 'xqueryx-emit-unsupported :head (list :cast-target (first (second type)))))
  (with-xqx (stream "singleType")
    (emit-type-name "atomicType" (rest (second type)) stream)
    (when (eq (third type) :optional) (with-xqx (stream "optional")))))

(define-xqx-emit :instance-of (f s)
  (with-xqx (s "instanceOfExpr") (emit-wrapped "argExpr" (second f) s) (emit-sequence-type "sequenceType" (third f) s)))
(define-xqx-emit :treat (f s)
  (with-xqx (s "treatExpr") (emit-wrapped "argExpr" (second f) s) (emit-sequence-type "sequenceType" (third f) s)))
(define-xqx-emit :cast (f s)
  (with-xqx (s "castExpr") (emit-wrapped "argExpr" (second f) s) (emit-single-type (third f) s)))
(define-xqx-emit :castable (f s)
  (with-xqx (s "castableExpr") (emit-wrapped "argExpr" (second f) s) (emit-single-type (third f) s)))

;;; ===================================================================
;;; Paths — the inverse of STEP-FORM / NODE-TEST, +AXES+ and +KIND-TESTS+
;;; ===================================================================

(defun emit-kind-test-name (element name stream)
  "A name inside a kind test as TYPE-TEST-NAME builds it: (\"L\"),
   (:QNAME P L), (:QNAME-URI U L) — or * — inside ELEMENT."
  (with-xqx (stream element)
    (cond ((eq name '*) (with-xqx (stream "star")))
          ((and (consp name) (eq (first name) :qname))
           (emit-text-element "QName" (third name) stream "prefix" (second name)))
          ((and (consp name) (eq (first name) :qname-uri))
           (emit-text-element "QName" (third name) stream "URI" (second name)))
          ((and (consp name) (stringp (first name))) (emit-text-element "QName" (first name) stream))
          (t (error 'xqueryx-emit-unsupported :head (list :kind-test-name name))))))

(defun emit-type-test-name (name stream)
  "A kind test's TypeName as TYPE-TEST-NAME builds it."
  (cond ((and (consp name) (eq (first name) :qname))
         (emit-text-element "typeName" (third name) stream "prefix" (second name)))
        ((and (consp name) (eq (first name) :qname-uri))
         (emit-text-element "typeName" (third name) stream "URI" (second name)))
        ((and (consp name) (stringp (first name))) (emit-text-element "typeName" (first name) stream))
        (t (error 'xqueryx-emit-unsupported :head (list :type-test-name name)))))

(defun emit-named-kind-test (test stream)
  "(:KIND-TEST :ELEMENT|:ATTRIBUTE [NAME [TYPE [:NILLABLE]]]) — the inverse
   of NAMED-KIND-TEST."
  (destructuring-bind (kind &optional name type nillable) (rest test)
    (let ((element (if (eq kind :element) "elementTest" "attributeTest"))
          (name-element (if (eq kind :element) "elementName" "attributeName")))
      (with-xqx (stream element)
        (when name (emit-kind-test-name name-element name stream))
        (when type (emit-type-test-name type stream))
        (when nillable (with-xqx (stream "nillable")))))))

(defun emit-eqname-element (element name stream)
  "NAME as TYPE-TEST-NAME / NAME-TEST build one — (:QNAME P L), (:QNAME-URI
   U L), (\"L\") or \"L\" — as the EQName ELEMENT."
  (cond ((stringp name) (emit-text-element element name stream))
        ((eq (first name) :qname) (emit-text-element element (third name) stream "prefix" (second name)))
        ((eq (first name) :qname-uri) (emit-text-element element (third name) stream "URI" (second name)))
        ((stringp (first name)) (emit-text-element element (first name) stream))
        (t (error 'xqueryx-emit-unsupported :head (list :eqname (first name))))))

(defun emit-wildcard (test stream)
  "A [120] Wildcard as XQ:WILDCARD-NAME-TEST builds it, the inverse of
   WILDCARD-TEST: P:*, Q{U}* or *:L."
  (with-xqx (stream "Wildcard")
    (ecase (first test)
      (:namespace (emit-text-element "NCName" (second test) stream) (with-xqx (stream "star")))
      (:namespace-uri (emit-text-element "uri" (second test) stream) (with-xqx (stream "star")))
      (:wildcard-local (with-xqx (stream "star")) (emit-text-element "NCName" (second test) stream)))))

(defun emit-kind-test (test stream)
  "A (:KIND-TEST KIND …) node test, the inverse of NODE-TEST's kind arms."
  (case (second test)
    ((:element :attribute) (emit-named-kind-test test stream))
    (:processing-instruction
     (with-xqx (stream "piTest") (when (third test) (emit-text-element "piTarget" (third test) stream))))
    (:document-node
     (with-xqx (stream "documentTest") (when (third test) (emit-node-test (third test) stream))))
    ;; an EQName itself (XQueryX 3.1 schema: type="EQName")
    (:schema-element (emit-eqname-element "schemaElementTest" (third test) stream))
    (:schema-attribute (emit-eqname-element "schemaAttributeTest" (third test) stream))
    (t (let ((row (rassoc (second test) +kind-tests+)))
         (unless (and row (null (cddr test)))
           (error 'xqueryx-emit-unsupported :head (list :kind-test (second test))))
         (with-xqx (stream (car row)))))))

(defun emit-node-test (test stream)
  "A step's node test, the inverse of NODE-TEST."
  (cond ((eq test :node) (with-xqx (stream "anyKindTest")))
        ((eq test '*) (with-xqx (stream "Wildcard")))
        ((stringp test) (emit-text-element "nameTest" test stream))
        ((not (consp test)) (error 'xqueryx-emit-unsupported :head (list :node-test test)))
        ;; XQueryX 3.1 has no element for the XQuery 4.0 draft's
        ;; DynamicNodeTest, `{E}' (PARSER:DYNAMIC-NODE-TEST): refused by name
        ;; rather than written as something the translator would read back
        ;; differently (2026-10-15, J3c)
        ((eq (first test) :dynamic-node-test)
         (error 'xqueryx-emit-unsupported :head :dynamic-node-test))
        ((eq (first test) :kind-test) (emit-kind-test test stream))
        ((member (first test) '(:qname :qname-uri)) (emit-eqname-element "nameTest" test stream))
        ((and (member (first test) '(:namespace :namespace-uri :wildcard-local)) (stringp (second test)))
         (emit-wildcard test stream))
        (t (error 'xqueryx-emit-unsupported :head (list :node-test (first test))))))

(defun emit-step (step stream)
  "One step of a path: an axis step (AXIS TEST PREDICATE…), else a filter step."
  (let ((axis (and (consp step)
                   ;; a computed attribute / namespace constructor as a step
                   ;; is a filter step, not an axis step
                   (not (cl-xml-vocabularies/eval::axis-head-constructor-p step))
                   (car (rassoc (first step) +axes+)))))
    (if axis
        (with-xqx (stream "stepExpr")
          (emit-text-element "xpathAxis" axis stream)
          (emit-node-test (second step) stream)
          (when (cddr step)
            (with-xqx (stream "predicates") (dolist (p (cddr step)) (emit-expr p stream)))))
        (emit-filter-step step stream))))

(define-xqx-emit :path (f s)
  (with-xqx (s "pathExpr")
    (let ((steps (rest f)))
      (when (equal (first steps) '(:root :node))
        (with-xqx (s "rootExpr"))
        (pop steps))
      (dolist (step steps) (emit-step step s)))))

(defvar *constructor-emitters* (make-hash-table :test 'eq)
  "The two heads an axis shares with a computed constructor — :ATTRIBUTE
   and :NAMESPACE, (HEAD :NAME …) — to their constructor's emitter.")

(loop for (nil . head) in +axes+
      do (let ((head head))
           (setf (gethash head *emitters*)
                 (lambda (f s)
                   ;; the constructor's plist shape, as the evaluator tells
                   ;; the two apart (EVAL::AXIS-HEAD-CONSTRUCTOR-P)
                   (if (cl-xml-vocabularies/eval::axis-head-constructor-p f)
                       (let ((ctor (gethash head *constructor-emitters*)))
                         (unless ctor (error 'xqueryx-emit-unsupported :head (list head :constructor)))
                         (funcall ctor f s))
                       (with-xqx (s "pathExpr") (emit-step f s)))))))

;;; ===================================================================
;;; Constructors — the inverse of the constructor clauses
;;; ===================================================================

(defun emit-qname-text (element name stream)
  "A constructor's lexical NAME, `P:L' or `L', as ELEMENT with xqx:prefix."
  (let ((colon (position #\: name)))
    (if colon
        (emit-text-element element (subseq name (1+ colon)) stream "prefix" (subseq name 0 colon))
        (emit-text-element element name stream))))

(defun attribute-value-parts (value)
  "The parts XQ:ATTRIBUTE-VALUE-EXPRESSION built VALUE from — strings and
   enclosed expressions in order — reading STRING-CONSTRUCTOR-EXPRESSION's
   shape back: a left-nested :STRING-CONCAT chain of (:LITERAL S) and
   string-join(E, ' ')."
  (cond ((and (consp value) (eq (first value) :string-concat))
         (append (attribute-value-parts (second value)) (attribute-value-parts (third value))))
        ((and (consp value) (eq (first value) :literal) (stringp (second value)))
         (if (plusp (length (second value))) (list (second value)) '()))
        ((and (consp value) (eq (first value) :call)
              (equal (second value) '(:qfunc (:uri "http://www.w3.org/2005/xpath-functions") "string-join"))
              (= (length value) 4) (equal (fourth value) '(:literal " ")))
         (list (third value)))
        (t (error 'xqueryx-emit-unsupported :head (list :attribute-value (if (consp value) (first value) value))))))

(defun emit-direct-attribute (attribute stream)
  "(:ATTRIBUTE :NAME N :VALUE V) of a direct element's attribute list."
  (let ((parts (attribute-value-parts (getf (rest attribute) :value))))
    (with-xqx (stream "attributeConstructor")
      (emit-qname-text "attributeName" (getf (rest attribute) :name) stream)
      (if (every #'stringp parts)
          (emit-text-element "attributeValue" (apply #'concatenate 'string parts) stream)
          (with-xqx (stream "attributeValueExpr")
            (dolist (p parts)
              (if (stringp p)
                  (with-xqx (stream "stringConstantExpr") (emit-text-element "value" p stream))
                  (emit-expr p stream))))))))

(defun emit-computed-name (name namespace stream)
  "A computed constructor's NAME: a lexical string (with NAMESPACE, a
   Q{U}L's URI) as tagName, else an expression as tagNameExpr."
  (cond ((and (stringp name) namespace) (emit-text-element "tagName" name stream "URI" namespace))
        ((stringp name) (emit-qname-text "tagName" name stream))
        (t (emit-wrapped "tagNameExpr" name stream))))

(define-xqx-emit :element (f s)
  (destructuring-bind (&key name namespace namespaces attrs content) (rest f)
    (if (and (stringp name) (null namespace))
        (with-xqx (s "elementConstructor")
          (emit-qname-text "tagName" name s)
          (when (or namespaces attrs)
            (with-xqx (s "attributeList")
              (loop for (prefix . uri) in namespaces
                    do (with-xqx (s "namespaceDeclaration")
                         (when (plusp (length prefix)) (emit-text-element "prefix" prefix s))
                         (emit-text-element "uri" uri s)))
              (dolist (a attrs) (emit-direct-attribute a s))))
          (when content
            ;; an enclosed expression's element constructor (XQ:ENCLOSED-
            ;; CONTENT-ITEM, internal record of 2026-11-29) as XQueryX says one, a sequenceExpr
            ;; holding it — the XQueryX 3.1 stylesheet writes an elementContent
            ;; child that is no elementConstructor between braces, and the
            ;; translator reads it back marked (internal record of 2026-11-30; until then written
            ;; as a nested constructor)
            (with-xqx (s "elementContent")
              (dolist (c content)
                (let ((enclosed (xq::enclosed-element-form c)))
                  (if enclosed
                      (with-xqx (s "sequenceExpr") (emit-expr enclosed s))
                      (emit-expr c s)))))))
        (progn
          (when (or namespaces attrs (rest content))
            (error 'xqueryx-emit-unsupported :head '(:element :computed-with-direct-parts)))
          (with-xqx (s "computedElementConstructor")
            (emit-computed-name name namespace s)
            (when content
              (emit-wrapped "contentExpr"
                            (or (xq::enclosed-element-form (first content)) (first content)) s)))))))

(setf (gethash :attribute *constructor-emitters*)
      (lambda (f s)
        (destructuring-bind (&key name namespace value) (rest f)
          (with-xqx (s "computedAttributeConstructor")
            (emit-computed-name name namespace s)
            (emit-wrapped "valueExpr" value s)))))

(setf (gethash :namespace *constructor-emitters*)
      (lambda (f s)
        (destructuring-bind (&key prefix prefix-expr uri) (rest f)
          (with-xqx (s "computedNamespaceConstructor")
            (cond (prefix (emit-text-element "prefix" prefix s))
                  (prefix-expr (emit-wrapped "prefixExpr" prefix-expr s)))
            (emit-wrapped "URIExpr" uri s)))))

(define-xqx-emit :text (f s)
  (with-xqx (s "computedTextConstructor") (emit-wrapped "argExpr" (second f) s)))
(define-xqx-emit :comment (f s)
  (with-xqx (s "computedCommentConstructor") (emit-wrapped "argExpr" (second f) s)))
(define-xqx-emit :document (f s)
  (let ((content (getf (rest f) :content)))
    (when (rest content) (error 'xqueryx-emit-unsupported :head '(:document :several)))
    (with-xqx (s "computedDocumentConstructor") (emit-wrapped "argExpr" (or (first content) '(:sequence)) s))))
(define-xqx-emit :pi (f s)
  (destructuring-bind (&key target data) (rest f)
    (with-xqx (s "computedPIConstructor")
      (if (stringp target) (emit-text-element "piTarget" target s) (emit-wrapped "piTargetExpr" target s))
      (emit-wrapped "piValueExpr" data s))))

;;; ===================================================================
;;; typeswitch, switch, try/catch, validate, extension expressions
;;; ===================================================================

(define-xqx-emit :typeswitch (f s)
  (with-xqx (s "typeswitchExpr")
    (emit-wrapped "argExpr" (second f) s)
    (dolist (clause (cddr f))
      (let* ((named (eq (second clause) :as))
             (name (and named (third clause)))
             (rest (if named (cdddr clause) (cdr clause))))
        (ecase (first clause)
          (:case (with-xqx (s "typeswitchExprCaseClause")
                   (when name (emit-variable-name "variableBinding" name s))
                   (let ((type (first rest)))
                     ;; XQ:SEQUENCE-TYPE-UNION's (:TYPE-UNION T…) for `case A | B'
                     (if (eq (first type) :type-union)
                         (with-xqx (s "sequenceTypeUnion")
                           (dolist (m (rest type)) (emit-sequence-type "sequenceType" m s)))
                         (emit-sequence-type "sequenceType" type s)))
                   (emit-wrapped "resultExpr" (second rest) s)))
          (:default (with-xqx (s "typeswitchExprDefaultClause")
                      (when name (emit-variable-name "variableBinding" name s))
                      (emit-wrapped "resultExpr" (first rest) s))))))))

(define-xqx-emit :switch (f s)
  (with-xqx (s "switchExpr")
    (emit-wrapped "argExpr" (second f) s)
    (dolist (clause (cddr f))
      (ecase (first clause)
        (:case (with-xqx (s "switchExprCaseClause")
                 (dolist (v (second clause)) (emit-wrapped "switchCaseExpr" v s))
                 (emit-wrapped "resultExpr" (third clause) s)))
        (:default (with-xqx (s "switchExprDefaultClause")
                    (emit-wrapped "resultExpr" (second clause) s)))))))

(defun emit-catch-name-test (test stream)
  "One catch error-name pattern as CATCH-NAME-TEST reads it back."
  (if (eq test :wildcard)
      (with-xqx (stream "Wildcard"))
      (destructuring-bind (prefix local) (rest test)
        (cond ((and (eq local :any) (consp prefix))
               (with-xqx (stream "Wildcard") (emit-text-element "uri" (second prefix) stream) (with-xqx (stream "star"))))
              ((eq local :any)
               (with-xqx (stream "Wildcard") (emit-text-element "NCName" prefix stream) (with-xqx (stream "star"))))
              ((eq prefix :any)
               (with-xqx (stream "Wildcard") (with-xqx (stream "star")) (emit-text-element "NCName" local stream)))
              ((consp prefix) (emit-text-element "nameTest" local stream "URI" (second prefix)))
              (t (emit-text-element "nameTest" local stream "prefix" prefix))))))

(define-xqx-emit :try (f s)
  ;; XQueryX 3.1 has no element for XQuery 4.0's finally clause
  (when (find :finally (cddr f) :key #'first)
    (error 'xqueryx-emit-unsupported :head :finally))
  (with-xqx (s "tryCatchExpr")
    (emit-wrapped "tryClause" (second f) s)
    (dolist (clause (cddr f))
      (with-xqx (s "catchClause")
        (with-xqx (s "catchErrorList") (dolist (test (second clause)) (emit-catch-name-test test s)))
        (emit-wrapped "catchExpr" (third clause) s)))))

(define-xqx-emit :validate (f s)
  (destructuring-bind (operand &key mode type) (rest f)
    (with-xqx (s "validateExpr")
      (cond (type (if (stringp type)
                      (emit-text-element "typeName" type s)
                      (emit-text-element "typeName" (third type) s "prefix" (second type))))
            (mode (emit-text-element "validationMode" (string-downcase (symbol-name mode)) s)))
      (emit-wrapped "argExpr" operand s))))

(define-xqx-emit :extension (f s)
  (with-xqx (s "extensionExpr")
    (dolist (name (second f))
      (with-xqx (s "pragma")
        (cond ((and (stringp name) (eql 0 (search "Q{" name)))
               (let ((close (position #\} name)))
                 (emit-text-element "pragmaName" (subseq name (1+ close)) s "URI" (subseq name 2 close))))
              ((stringp name) (emit-qname-text "pragmaName" name s))
              (t (error 'xqueryx-emit-unsupported :head (list :pragma-name name))))
        ;; the IR keeps no pragma contents; the schema requires the element
        (with-xqx (s "pragmaContents"))))
    (when (third f) (emit-wrapped "argExpr" (third f) s))))

;;; ===================================================================
;;; FLWOR — the inverse of FULL-FLWOR and XQ:CANONICAL-FLWOR
;;; ===================================================================

(defun emit-typed-binding (name type stream)
  (with-xqx (stream "typedVariableBinding")
    (emit-variable-name "varName" name stream)
    (when type (emit-sequence-type "typeDeclaration" type stream))))

(defun emit-for-item (name expr stream &key at type allowing-empty over)
  ;; XQueryX 3.1's forClauseItem binds the items of a sequence; it has no
  ;; element for the XQuery 4.0 for member / for key / for value bindings
  ;; (XQ:FOR-CLAUSE's :OVER), so they are refused by name (2026-10-14, R3)
  (when over
    (error 'xqueryx-emit-unsupported :head (list :for over)))
  (with-xqx (stream "forClauseItem")
    (emit-typed-binding name type stream)
    (when allowing-empty (with-xqx (stream "allowingEmpty")))
    (when at (emit-variable-name "positionalVariableBinding" at stream))
    (emit-wrapped "forExpr" expr stream)))

(defun emit-let-item (name expr stream &key type)
  (with-xqx (stream "letClauseItem")
    (emit-typed-binding name type stream)
    (emit-wrapped "letExpr" expr stream)))

(defun emit-window-clause (clause stream)
  (destructuring-bind (head &key var in type start end &allow-other-keys) clause
    (with-xqx (stream "windowClause")
      (with-xqx (stream (if (eq head :tumbling-window) "tumblingWindowClause" "slidingWindowClause"))
        (emit-typed-binding var type stream)
        (emit-wrapped "bindingSequence" in stream)
        (loop for (condition element when-element) in `((,start "windowStartCondition" "winStartExpr")
                                                          (,end "windowEndCondition" "winEndExpr"))
              when condition
                do (destructuring-bind (&key item at previous next when only-end only) condition
                     (when only (setf only-end t))
                     (with-xqx (stream element ("onlyEnd" (and only-end "true")))
                       (when (or item at previous next)
                         (with-xqx (stream "windowVars")
                           (when item (emit-variable-name "currentItem" item stream))
                           (when at (emit-variable-name "positionalVariableBinding" at stream))
                           (when previous (emit-variable-name "previousItem" previous stream))
                           (when next (emit-variable-name "nextItem" next stream))))
                       (emit-wrapped when-element when stream))))))))

(defun emit-order-spec (spec stream)
  (destructuring-bind (expr direction &key empty collation) spec
    (with-xqx (stream "orderBySpec")
      (emit-wrapped "orderByExpr" expr stream)
      (when (or (eq direction :desc) empty collation)
        (with-xqx (stream "orderModifier")
          (when (eq direction :desc) (emit-text-element "orderingKind" "descending" stream))
          (when empty (emit-text-element "emptyOrderingMode" (format nil "empty ~(~a~)" empty) stream))
          (when collation (emit-text-element "collation" collation stream)))))))

(defun emit-flwor-clause (clause stream)
  (case (first clause)
    (:for (destructuring-bind (name &key in at type allowing-empty over value value-type) (rest clause)
            (declare (ignore value value-type))
            (with-xqx (stream "forClause") (emit-for-item name in stream :at at :type type :allowing-empty allowing-empty :over over))))
    (:let (destructuring-bind (name &key ((:= expr)) type) (rest clause)
            (with-xqx (stream "letClause") (emit-let-item name expr stream :type type))))
    (:where (emit-wrapped "whereClause" (second clause) stream))
    (:count (with-xqx (stream "countClause")
              (with-xqx (stream "varRef") (emit-variable-name "name" (second clause) stream))))
    (:return (emit-wrapped "returnClause" (second clause) stream))
    (:order-by (with-xqx (stream "orderByClause") (dolist (spec (rest clause)) (emit-order-spec spec stream))))
    (:group-by
     (with-xqx (stream "groupByClause")
       (dolist (key (rest clause))
         (with-xqx (stream "groupingSpec")
           (if (consp key)
               (progn (emit-variable-name "varName" (first key) stream)
                      (when (getf (rest key) :type)
                        (error 'xqueryx-emit-unsupported :head '(:group-by :typed-key)))
                      (when (getf (rest key) :collation)
                        (emit-text-element "collation" (getf (rest key) :collation) stream)))
               (emit-variable-name "varName" key stream))))))
    ((:sliding-window :tumbling-window) (emit-window-clause clause stream))
    (t (error 'xqueryx-emit-unsupported :head (list :flwor-clause (first clause))))))

(define-xqx-emit :flwor (f s)
  (with-xqx (s "flworExpr") (dolist (c (rest f)) (emit-flwor-clause c s))))

(dolist (head '(:for :let))
  (let ((head head))
    ;; XQ:CANONICAL-FLWOR's XPath shape, (HEAD BINDINGS BODY), its bindings
    ;; one clause item each
    (setf (gethash head *emitters*)
          (lambda (f s)
            (with-xqx (s "flworExpr")
              (with-xqx (s (if (eq head :for) "forClause" "letClause"))
                (dolist (b (second f))
                  (destructuring-bind (name expr &key type over value value-type) (rest b)
                    (declare (ignore value value-type))
                    (if (eq head :for)
                        (emit-for-item name expr s :type type :over over)
                        (emit-let-item name expr s :type type)))))
              (emit-wrapped "returnClause" (third f) s))))))

;;; ===================================================================
;;; Modules — the prolog's settings read back off the IR's stamps
;;; ===================================================================
;;;
;;; XQ:MODULE-EXPRESSION-STAMP wraps a module in the prolog's settings:
;;; three OUTER stamps around the whole module (serialization parameters,
;;; construction mode, schema imports) and the rest INNER, around the body
;;; and every expression a declaration carries. Emitting peels them back
;;; into the declarations they came from.

(defparameter +outer-stamps+ '(:prolog-namespaces :serialization-parameters :construction-mode :import-schemas))
(defparameter +inner-stamps+ '(:static-base-uri :default-collation :default-order-empty
                               :element-namespace-fixed
                               :default-element-namespace :decimal-formats :copy-namespaces))

(defvar *setter-emitters* '()
  "The prolog setters an EXTENSION carries as inner stamps, ((HEAD .
   FUNCTION) …): HEAD a stamp XQ:MODULE-EXPRESSION-STAMP writes for a
   setter only the extension's reader produces, peeled with the core's
   inner stamps (INNER-STAMP-HEADS); FUNCTION, called with the stamp's
   value and the stream, writes the setter's element in the prolog's part
   one after the core's setters (XQueryX 3.1's prologPartOneItem). This
   file names no extension: the update facility registers :REVALIDATION as
   XQUF 3.0 Appendix E.1's revalidationDecl (REGISTER-SETTER-EMITTER,
   internal record of 2026-11-24). Empty, such a stamp reaches the body and is refused by its
   head.")

(defun register-setter-emitter (head function)
  "Register FUNCTION as the writer of the prolog setter an extension
   carries as the inner stamp HEAD (*SETTER-EMITTERS*), replacing any
   earlier one for HEAD."
  (setf *setter-emitters* (acons head function (remove head *setter-emitters* :key #'car)))
  head)

(defun inner-stamp-heads ()
  "The inner stamps the emitter peels back into prolog setters: the core's
   (+INNER-STAMPS+) and those extensions registered (*SETTER-EMITTERS*)."
  (append +inner-stamps+ (mapcar #'car *setter-emitters*)))

(defun peel-stamps (heads form)
  "FORM without the stamps of HEADS around it, as (values CORE SETTINGS),
   SETTINGS a plist of each stamp's value."
  (let ((settings '()))
    (loop while (and (consp form) (member (first form) heads) (= (length form) 3))
          do (setf (getf settings (first form)) (second form)
                   form (third form)))
    (values form settings)))

(defun strip-inner-stamps (form settings)
  "A declaration's expression FORM without the inner stamps, which must be
   the module's SETTINGS (the body's) — the stamps the translator puts back."
  (multiple-value-bind (core own) (peel-stamps (inner-stamp-heads) form)
    (unless (and (every (lambda (h) (equal (getf own h) (getf settings h))) (inner-stamp-heads)))
      (error 'xqueryx-emit-unsupported :head '(:stamps :declaration-differs)))
    core))

(defun emit-annotations (plist stream)
  (dolist (a '(:private :public))
    (when (getf plist a)
      (with-xqx (stream "annotation")
        (emit-text-element "annotationName" (string-downcase (symbol-name a)) stream "prefix" "%")))))

(defun emit-declaration-annotations (opts stream)
  "The <annotation> children of a <functionDecl> or <varDecl> whose
   property list is OPTS: those its `:annotations' keeps
   (XQ:ANNOTATED-DECLARATION), in order, each an <annotationName> — with no
   attribute for a name in http://www.w3.org/2012/xquery, which is where an
   unprefixed annotationName is (XQ:ANNOTATION-EXPANDED-NAME), else with
   its xqx:URI — and, when it has constants, <arguments>. XQueryX 3.1's
   `arguments' is a literalList of constantExpr, so a constant that is no
   string or number literal (the XQuery 4.0 draft's `-1', `true()', a QName
   literal) is refused by name. A declaration marked `:private t' with
   nothing kept (IR not built by a reader) emits the one %private.
   Until 2026-10-13 (T6) this was EMIT-PRIVATE-ANNOTATION: %private was the
   one annotation the IR kept."
  (let ((annotations (getf opts :annotations)))
    (if annotations
        (loop for ((uri . local) . values) in annotations
              do (with-xqx (stream "annotation")
                   (if (equal uri "http://www.w3.org/2012/xquery")
                       (emit-text-element "annotationName" local stream)
                       (emit-text-element "annotationName" local stream "URI" uri))
                   (emit-annotation-arguments values stream)))
        (when (getf opts :private)
          (with-xqx (stream "annotation") (emit-text-element "annotationName" "private" stream))))))

(defun emit-function-decl (decl body stream)
  "A (:FUNCTION (PREFIX LOCAL) :PARAMS … :RETURN-TYPE … :BODY …) prolog
   entry as <functionDecl>; BODY strips a carried expression's stamps."
  (destructuring-bind (qname &rest opts &key params return-type ((:body form)) &allow-other-keys) (rest decl)
    (when (getf opts :public)
      (error 'xqueryx-emit-unsupported :head '(:function :annotations)))
    (with-xqx (stream "functionDecl")
      (emit-declaration-annotations opts stream)
      (emit-type-name "functionName" qname stream)
      (with-xqx (stream "paramList")
        (dolist (p params)
          (with-xqx (stream "param")
            (emit-variable-name "varName" (if (consp p) (first p) p) stream)
            (when (and (consp p) (getf (rest p) :type))
              (emit-sequence-type "typeDeclaration" (getf (rest p) :type) stream)))))
      (when return-type (emit-sequence-type "typeDeclaration" return-type stream))
      (if form
          (emit-wrapped "functionBody" (funcall body form) stream)
          (with-xqx (stream "externalDefinition"))))))

(defun emit-variable-decl (decl body stream)
  "A (:VARIABLE NAME := E | :EXTERNAL [DEFAULT] [:TYPE T]) entry as <varDecl>."
  (destructuring-bind (name &rest opts) (rest decl)
    (when (getf opts :public)
      (error 'xqueryx-emit-unsupported :head '(:variable :annotations)))
    (with-xqx (stream "varDecl")
      (emit-declaration-annotations opts stream)
      (emit-variable-name "varName" name stream)
      (when (getf opts :type) (emit-sequence-type "typeDeclaration" (getf opts :type) stream))
      (if (member :external opts)
          (with-xqx (stream "external")
            (when (getf opts :external) (emit-wrapped "varValue" (funcall body (getf opts :external)) stream)))
          (emit-wrapped "varValue" (funcall body (getf opts :=)) stream)))))

(defun emit-context-item-decl (decl body stream)
  "A (:CONTEXT-ITEM-DECL [:TYPE T] [:VALUE E] [:EXTERNAL …]) entry. XQueryX
   3.1 has no element for XQuery 4.0's `declare context value'
   (:CONTEXT-VALUE; specs/ tracks no XQueryX 4.0 schema): refused by name."
  (when (getf (rest decl) :context-value)
    (error 'xqueryx-emit-unsupported :head '(:context-item-decl :context-value)))
  (destructuring-bind (&key type value &allow-other-keys) (rest decl)
    (with-xqx (stream "contextItemDecl")
      (when type
        (with-xqx (stream "contextItemType") (emit-item-type (second type) stream)))
      (if (member :external (rest decl))
          (with-xqx (stream "external") (when value (emit-wrapped "varValue" (funcall body value) stream)))
          (emit-wrapped "varValue" (funcall body value) stream)))))

(defun emit-part-two (decl settings stream)
  "One prolog-part-two DECL; its carried expressions lose the module's inner
   stamps SETTINGS, which the translator puts back."
  (let ((body (lambda (form) (strip-inner-stamps form settings))))
    (case (first decl)
      (:function (emit-function-decl decl body stream))
      (:variable (emit-variable-decl decl body stream))
      (:context-item-decl (emit-context-item-decl decl body stream))
      (t (error 'xqueryx-emit-unsupported :head (list :prolog (first decl)))))))

(defparameter +serialization-namespace+ "http://www.w3.org/2010/xslt-xquery-serialization")

(defun prolog-namespace-plan (prolog namespaces outer inner)
  "What the prolog declares of NAMESPACES, as (values DECLARED
   DEN-BY-IMPORT OUTPUT-PREFIX): the bindings no schema or module import
   already makes (written once), whether the default element namespace is
   `import schema default element namespace''s, and the prefix the output
   options are declared under (bound if no binding is)."
  (let* ((schemas (getf outer :import-schemas))
         (den (getf inner :default-element-namespace))
         (den-by-import (and den (find den schemas :key #'first :test #'equal)
                             (not (rassoc den namespaces :test #'equal))))
         (claimed (append (loop for (uri) in schemas
                                for b = (rassoc uri namespaces :test #'equal)
                                when b collect b)
                          (loop for d in prolog
                                when (and (eq (first d) :import-module) (second d))
                                  collect (cons (second d) (third d)))))
         (declared (remove-if (lambda (b) (member b claimed :test #'equal)) namespaces))
         (bound (rassoc +serialization-namespace+ namespaces :test #'equal))
         (output-prefix (if bound (car bound) "output")))
    (when (and (getf outer :serialization-parameters) (not bound))
      (setf declared (append declared (list (cons output-prefix +serialization-namespace+)))))
    (values declared den-by-import output-prefix)))

(defun emit-prolog-setters (outer inner den-by-import stream)
  "The prolog's setters, from the stamps: default element namespace (unless
   a schema import's), base URI, construction, copy-namespaces, empty order,
   default collation, decimal formats; then an extension's, each written by
   the function it registered (*SETTER-EMITTERS*), in registration order."
  ;; XQueryX 3.1 spells no `fixed' (an spec:xquery-40#id-default-element-namespace-declaration “Default Element Namespace Declaration” keyword, 2026-10-15)
  (when (getf inner :element-namespace-fixed)
    (error 'xqueryx-emit-unsupported :head :element-namespace-fixed))
  (let ((den (getf inner :default-element-namespace)))
    (when (and den (not den-by-import))
      (with-xqx (stream "defaultNamespaceDecl")
        (emit-text-element "defaultNamespaceCategory" "element" stream)
        (emit-text-element "uri" den stream))))
  (when (getf inner :static-base-uri)
    (emit-text-element "baseUriDecl" (getf inner :static-base-uri) stream))
  (when (getf outer :construction-mode)
    (emit-text-element "constructionDecl" (string-downcase (symbol-name (getf outer :construction-mode))) stream))
  (when (getf inner :copy-namespaces)
    (destructuring-bind (preserve inherit) (getf inner :copy-namespaces)
      (with-xqx (stream "copyNamespacesDecl")
        (emit-text-element "preserveMode" (string-downcase (symbol-name preserve)) stream)
        (emit-text-element "inheritMode" (string-downcase (symbol-name inherit)) stream))))
  (when (getf inner :default-order-empty)
    (emit-text-element "emptyOrderingDecl" (format nil "empty ~(~a~)" (getf inner :default-order-empty)) stream))
  (when (getf inner :default-collation)
    (emit-text-element "defaultCollationDecl" (getf inner :default-collation) stream))
  (loop for (name . params) in (getf inner :decimal-formats)
        do (with-xqx (stream "decimalFormatDecl")
             ;; NAME the expanded name `Q{U}L' (XQ:DECIMAL-FORMAT-NAME), NIL the default
             (when name
               (let ((close (position #\} name)))
                 (emit-text-element "decimalFormatName" (subseq name (1+ close)) stream
                                    "URI" (and (> close 2) (subseq name 2 close)))))
             (loop for (param . value) in params
                   do (with-xqx (stream "decimalFormatParam")
                        (emit-text-element "decimalFormatParamName" param stream)
                        (emit-text-element "decimalFormatParamValue" value stream)))))
  ;; an extension's setters, after the core's (*SETTER-EMITTERS*, internal record of 2026-11-24)
  (loop for (head . write) in (reverse *setter-emitters*)
        when (getf inner head)
          do (funcall write (getf inner head) stream)))

(defun emit-prolog-imports (prolog namespaces outer inner stream)
  "The schema imports (the :IMPORT-SCHEMAS stamp) and module imports."
  (loop for (uri . locations) in (getf outer :import-schemas)
        do (with-xqx (stream "schemaImport")
             (let ((b (rassoc uri namespaces :test #'equal)))
               (cond (b (emit-text-element "namespacePrefix" (car b) stream))
                     ((equal uri (getf inner :default-element-namespace))
                      (with-xqx (stream "defaultElementNamespace")))))
             (emit-text-element "targetNamespace" uri stream)
             (dolist (l locations) (emit-text-element "targetLocation" l stream))))
  (dolist (d prolog)
    (when (eq (first d) :import-module)
      (destructuring-bind (prefix uri locations) (rest d)
        (with-xqx (stream "moduleImport")
          (when prefix (emit-text-element "namespacePrefix" prefix stream))
          (emit-text-element "targetNamespace" uri stream)
          (dolist (l locations) (emit-text-element "targetLocation" l stream)))))))

(defun emit-prolog (prolog namespaces outer inner stream)
  "The <xqx:prolog> for PROLOG's declarations, NAMESPACES, and the OUTER
   and INNER stamp settings — part one (namespaces, setters, imports), then
   part two (declarations, output options); nothing when there is nothing
   to declare. An extension's setter at the default every module receives
   (XQ::DEFAULTED-SETTING-P) is no declaration, and is not written: the
   text that left it undeclared and the text that declared it read to one
   IR, which the translator stamps again (internal record of 2026-11-25) — so the canonical
   XQueryX of a module declaring nothing holds no revalidationDecl."
  (multiple-value-bind (declared den-by-import output-prefix)
      (prolog-namespace-plan prolog namespaces outer inner)
    (let ((setters (loop for (head value) on inner by #'cddr
                         unless (and (assoc head *setter-emitters*) (xq::defaulted-setting-p head value))
                           append (list head value))))
      (when (or prolog declared outer (some (lambda (h) (getf setters h)) (inner-stamp-heads)))
        (with-xqx (stream "prolog")
          (loop for (prefix . uri) in declared
                do (with-xqx (stream "namespaceDecl")
                     (emit-text-element "prefix" prefix stream)
                     (emit-text-element "uri" uri stream)))
          (emit-prolog-setters outer setters den-by-import stream)
          (emit-prolog-imports prolog namespaces outer inner stream)
          (dolist (d prolog)
            (unless (eq (first d) :import-module) (emit-part-two d inner stream)))
          (loop for (local . value) in (getf outer :serialization-parameters)
                do (with-xqx (stream "optionDecl")
                     (emit-text-element "optionName" local stream "prefix" output-prefix)
                     (emit-text-element "optionContents" value stream))))))))

(defun emit-main-module (ir namespaces stream)
  "The <xqx:mainModule> for IR — its stamps, then a (:MAIN-MODULE :PROLOG
   … :BODY …) or a bare expression — with NAMESPACES, the reader's prolog
   namespace declarations (PARSE-XQUERY's second value)."
  (multiple-value-bind (core outer) (peel-stamps +outer-stamps+ ir)
    (let* ((module-p (and (consp core) (eq (first core) :main-module)))
           (prolog (and module-p (getf (rest core) :prolog))))
      (multiple-value-bind (body inner)
          (peel-stamps (inner-stamp-heads) (if module-p (getf (rest core) :body) core))
        (with-xqx (stream "mainModule")
          (emit-prolog prolog namespaces outer inner stream)
          (emit-wrapped "queryBody" body stream))))))

(defun library-inner-stamps (prolog)
  "A library module's inner stamp settings: it has no body, so they are read
   off its first declaration expression (STRIP-INNER-STAMPS holds the rest
   to them)."
  (dolist (d prolog nil)
    (let ((form (case (first d)
                  (:function (getf (cddr d) :body))
                  (:variable (or (getf (cddr d) :=) (getf (cddr d) :external)))
                  (:context-item-decl (getf (rest d) :value)))))
      (when form (return (nth-value 1 (peel-stamps (inner-stamp-heads) form)))))))

(defun emit-library-module (ir namespaces stream)
  "(:MODULE :PREFIX P :URI U :PROLOG …) as <xqx:libraryModule>."
  (destructuring-bind (&key prefix uri prolog) (rest ir)
    (with-xqx (stream "libraryModule")
      (with-xqx (stream "moduleDecl")
        (emit-text-element "prefix" prefix stream)
        (emit-text-element "uri" uri stream))
      (emit-prolog prolog namespaces '() (library-inner-stamps prolog) stream))))

(defun emit-xqueryx (ir &optional namespaces)
  "IR, a main module's canonical IR (XQ:PARSE-XQUERY's first value), as an
   XQueryX 3.1 document's text; NAMESPACES its second value, the prolog's
   namespace declarations. Signals XQUERYX-EMIT-UNSUPPORTED for an IR head
   no emitter covers yet."
  (with-output-to-string (s)
    (write-string "<xqx:module xmlns:xqx=\"http://www.w3.org/2005/XQueryX\">" s)
    ;; a main module that declares version "4.0"
    ;; (XQ:MAIN-MODULE-LANGUAGE-STAMP), as the <versionDecl> the translator
    ;; reads it back from
    (when (and (consp ir) (eq (first ir) :language-version))
      (with-xqx (s "versionDecl")
        (emit-text-element "version" "4.0" s))
      (setf ir (third ir)))
    (if (and (consp ir) (eq (first ir) :module))
        (emit-library-module ir namespaces s)
        (emit-main-module ir namespaces s))
    (write-string "</xqx:module>" s)))
