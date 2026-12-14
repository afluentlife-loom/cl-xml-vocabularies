;;;; print.lisp — the IR → XQuery printer: the reader run backwards.
;;;;
;;;; The XQuery self-consistency arc's third arrow (narrative xquery-self-
;;;; consistency-2026-10): PRINT-XQUERY turns the canonical IR into XQuery
;;;; text, and parse-xquery(print(ir)) ≡ ir is the ratchet, with
;;;; print∘parse idempotent (RUN-XQUERYX-DIFFERENTIAL's :PRINT counts).
;;;;
;;;; THE SHAPE. One printer per IR head (DEFINE-XQ-PRINT, as the emitter's
;;;; DEFINE-XQX-EMIT); parentheses from ONE declared table, +PRINT-
;;;; PRECEDENCE+, the XQuery 3.1 grammar's operator levels: a form is
;;;; parenthesized exactly when its level is below what its slot requires.
;;;; The module's stamps are peeled back into the prolog by the emitter's
;;;; own owners (XQX::PEEL-STAMPS, XQX::STRIP-INNER-STAMPS), and a direct
;;;; attribute's value is split into its parts by XQX::ATTRIBUTE-VALUE-PARTS
;;;; — one reading of each shape for both arrows. A head with no printer
;;;; signals XQUERY-PRINT-UNSUPPORTED naming it.

(in-package #:cl-xml-vocabularies/xquery)

(define-condition xquery-print-unsupported (xquery-error)
  ((head :initarg :head :reader xquery-print-unsupported-head))
  (:report (lambda (c s)
             (format s "XQuery print: no printer for the IR head ~s"
                     (xquery-print-unsupported-head c)))))

(defvar *printers* (make-hash-table :test 'eq)
  "IR head keyword -> (function (form stream)) writing its XQuery text.")

(defmacro define-xq-print (head (form stream) &body body)
  "Register the printer for the IR HEAD."
  `(setf (gethash ,head *printers*)
         (lambda (,form ,stream)
           (declare (ignorable ,form ,stream))
           ,@body)))

;;; ===================================================================
;;; Precedence — the one table
;;; ===================================================================

(defparameter +print-precedence+
  '((:expr-single 1 :flwor :for :let :some :every :switch :typeswitch :if :try)
    (:or 2 :or)
    (:and 3 :and)
    (:comparison 4 := :/= :< :<= :> :>= :eq :ne :lt :le :gt :ge :is :precedes :follows
     :is-not :precedes-or-is :follows-or-is)
    (:string-concat 5 :string-concat)
    (:range 6 :to)
    (:additive 7 :+ :-)
    (:multiplicative 8 :* :div :idiv :mod)
    (:union 9 :union)
    (:intersect 10 :intersect :except)
    (:instance-of 11 :instance-of)
    ;; XQuery 4.0's CoerceExpr sits between TreatExpr and CastableExpr; at
    ;; treat's level, either as the other's operand is parenthesized
    ;; (internal record of 2026-11-16 S2)
    (:treat 12 :treat :coerce)
    (:castable 13 :castable)
    (:cast 14 :cast)
    (:unary 16 :neg :pos)
    ;; [63] ValueExpr ::= ValidateExpr | ExtensionExpr | SimpleMapExpr
    (:simple-map 17 :simple-map :validate :extension)
    (:path 18 :path)
    (:postfix 19 :filter))
  "XQuery 3.1's operator levels, lowest first, as (NAME LEVEL HEAD…): [40]
   ExprSingle, [83] OrExpr … [97] UnaryExpr, [107] SimpleMapExpr, [108]
   PathExpr, [121] PostfixExpr. A head not listed is primary (level 20);
   an axis step is a path's (18). The comma, [39] Expr, is level 0.")

(defparameter +non-associative+ '(:comparison :range)
  "Levels whose operator is not associative: `a = b = c' and `1 to 2 to 3'
   are not XQuery, so BOTH operands sit one level up.")

(defun print-level (form)
  "FORM's level in +PRINT-PRECEDENCE+."
  (cond ((not (consp form)) 20)
        ((and (member (first form) '(:attribute :namespace))
              (cl-xml-vocabularies/eval::axis-head-constructor-p form))
         20)
        ((rassoc (first form) +axis-ir+) 18)
        (t (or (loop for (nil level . heads) in +print-precedence+
                     when (member (first form) heads) return level)
               20))))

(defun print-level-name (form)
  (loop for (name nil . heads) in +print-precedence+
        when (member (first form) heads) return name))

(defun print-expr (form stream)
  "FORM, an IR expression, as XQuery text."
  (let ((printer (and (consp form) (gethash (first form) *printers*))))
    (unless printer
      (error 'xquery-print-unsupported :head (if (consp form) (first form) form)))
    (funcall printer form stream)))

(defun print-at (form level stream)
  "FORM where the grammar wants at least LEVEL: parenthesized when it binds
   more loosely — the only place the printer writes a parenthesis of its
   own."
  (if (< (print-level form) level)
      (progn (write-char #\( stream) (print-expr form stream) (write-char #\) stream))
      (print-expr form stream)))

(defun print-single (form stream)
  "FORM as an [40] ExprSingle — a call's argument, a binding's expression."
  (print-at form 1 stream))

(defun print-list (forms stream &optional (separator ", "))
  (loop for (f . more) on forms
        do (print-single f stream)
           (when more (write-string separator stream))))

;;; ===================================================================
;;; Names and literals
;;; ===================================================================

(defun print-string-literal (string stream)
  "STRING as a [222] StringLiteral STRING-LITERAL-VALUE reads back: double
   quotes, a quote doubled, `&' as &amp; (XQuery expands references in a
   literal), CR as a character reference (end-of-line handling would make
   it a newline)."
  (write-char #\" stream)
  (loop for c across string
        do (case c
             (#\" (write-string "\"\"" stream))
             (#\& (write-string "&amp;" stream))
             (#\Return (write-string "&#13;" stream))
             (t (write-char c stream))))
  (write-char #\" stream))

(defun print-braced-uri (uri stream)
  "Q{URI}: a [224] BracedURILiteral may hold no brace, and the reader
   expands references in it, so `{' `}' `&' are written as references."
  (write-string "Q{" stream)
  (loop for c across uri
        do (case c
             (#\{ (write-string "&#x7B;" stream))
             (#\} (write-string "&#x7D;" stream))
             (#\& (write-string "&amp;" stream))
             (t (write-char c stream))))
  (write-char #\} stream))

(defun print-eqname (uri local stream)
  "An expanded name as a [223] URIQualifiedName, or LOCAL when URI is empty."
  (if (and uri (plusp (length uri)))
      (progn (print-braced-uri uri stream) (write-string local stream))
      (write-string local stream)))

(defun print-variable-name (name stream)
  "A variable NAME — a symbol (the reader's) or a lexical string — after `$'."
  (write-char #\$ stream)
  (if (symbolp name)
      (print-eqname (cl-xml-vocabularies/eqname:name-uri name) (symbol-name name) stream)
      (write-string name stream)))

(defun print-function-name (name stream)
  "A function NAME as FUNCTION-NAME-IR builds one."
  (cond ((stringp name) (write-string name stream))
        ((and (consp name) (eq (first name) :qfunc) (consp (second name)))
         (print-eqname (second (second name)) (third name) stream))
        ((and (consp name) (eq (first name) :qfunc))
         (format stream "~a:~a" (second name) (third name)))
        (t (error 'xquery-print-unsupported :head (list :function-name name)))))

(defun print-decimal (x stream)
  (write-string (cl-xml-vocabularies/xqueryx::emit-decimal-lexical x) stream))

(define-xq-print :literal (f s) (print-string-literal (second f) s))

(define-xq-print :number (f s)
  (let ((x (second f)))
    (cond ((integerp x) (format s "~d" x))
          ((or (rationalp x) (cl-xml-vocabularies/xnum:xpath-decimal-p x)) (print-decimal x s))
          ;; a [221] DoubleLiteral out of range saturates (PARSE-XNUM): the
          ;; reader's only source of an infinity literal
          ((eq x cl-xml-vocabularies/xnum:+positive-infinity+) (write-string "1.0E999" s))
          ((member x (list cl-xml-vocabularies/xnum:+negative-infinity+ cl-xml-vocabularies/xnum:+nan+))
           (error 'xquery-print-unsupported :head (list :number x)))
          ((floatp x)
           (let ((text (cl-xml-vocabularies/xqueryx::emit-double-lexical x)))
             (write-string text s)))
          (t (error 'xquery-print-unsupported :head (list :number (type-of x)))))))

(define-xq-print :variable (f s) (print-variable-name (second f) s))
(define-xq-print :context-item (f s) (write-char #\. s))
(define-xq-print :placeholder (f s) (write-char #\? s))

(define-xq-print :keyword-argument (f s)
  ;; `name := value', XQuery 4.0's KeywordArgument; an ExprSingle, so a
  ;; comma expression as the value is parenthesized like any argument
  (write-string (second f) s)
  (write-string " := " s)
  (print-expr (third f) s))

(define-xq-print :pipeline (f s)
  ;; `E1 -> E2', XQuery 4.0's PipelineExpr, each operand parenthesized: the
  ;; operator has a precedence level of its own, which the precedence table
  ;; (the 3.1 operators') does not hold
  (write-char #\( s) (print-expr (second f) s)
  (write-string ") -> (" s)
  (print-expr (third f) s) (write-char #\) s))

(define-xq-print :but-with (f s)
  ;; `A but with B', XQuery 4.0's ButWithExpr, each operand parenthesized:
  ;; its precedence level, between IntersectExceptExpr and InstanceofExpr,
  ;; is not in the precedence table (the 3.1 operators')
  (write-char #\( s) (print-expr (second f) s)
  (write-string ") but with (" s)
  (print-expr (third f) s) (write-char #\) s))

(define-xq-print :qname-literal (f s)
  ;; `#name', XQuery 4.0's QNameLiteral (PARSE:QNAME-LITERAL): nothing may
  ;; stand between `#' and the EQName
  (write-char #\# s)
  (destructuring-bind (qualifier local) (rest f)
    (cond ((null qualifier) (write-string local s))
          ((stringp qualifier) (format s "~a:~a" qualifier local))
          ;; 4.0's (:uri U P): `Q{U}P:L'
          ((third qualifier)
           (print-braced-uri (second qualifier) s) (format s "~a:~a" (third qualifier) local))
          (t (print-eqname (second qualifier) local s)))))

(define-xq-print :sequence (f s)
  ;; always parenthesized — a [133] ParenthesizedExpr; one member is
  ;; `(x, ())', the reader's own source of a one-member sequence
  (write-char #\( s)
  (print-list (rest f) s)
  (when (= 1 (length (rest f))) (write-string ", ()" s))
  (write-char #\) s))

(define-xq-print :call (f s)
  (print-function-name (second f) s)
  (write-char #\( s) (print-list (cddr f) s) (write-char #\) s))

(define-xq-print :named-fn-ref (f s)
  (print-function-name (second f) s)
  (format s "#~d" (third f)))

;;; ===================================================================
;;; Operators
;;; ===================================================================

(defparameter +operator-spellings+
  '((:or . "or") (:and . "and")
    (:= . "=") (:/= . "!=") (:< . "<") (:<= . "<=") (:> . ">") (:>= . ">=")
    (:eq . "eq") (:ne . "ne") (:lt . "lt") (:le . "le") (:gt . "gt") (:ge . "ge")
    (:is . "is") (:precedes . "<<") (:follows . ">>")
    (:is-not . "is-not") (:precedes-or-is . "precedes-or-is")
    (:follows-or-is . "follows-or-is")
    (:string-concat . "||") (:to . "to") (:+ . "+") (:- . "-")
    (:* . "*") (:div . "div") (:idiv . "idiv") (:mod . "mod")
    (:union . "union") (:intersect . "intersect") (:except . "except")
    (:simple-map . "!"))
  "Each binary IR head's operator as XQuery writes it.")

(loop for (head . spelling) in +operator-spellings+
      do (let ((head head) (spelling spelling))
           (setf (gethash head *printers*)
                 (lambda (f s)
                   (let* ((level (print-level f))
                          (non-assoc (member (print-level-name f) +non-associative+)))
                     (print-operand (second f) (if non-assoc (1+ level) level) s)
                     (format s " ~a " spelling)
                     (print-at (third f) (1+ level) s))))))

(defun print-operand (form level stream)
  "A binary operator's LEFT operand: as PRINT-AT, but a form ENDING in a
   SequenceType or SingleType is parenthesized whatever its level — `T +'
   would read the operator as T's occurrence indicator (XQuery 3.1 A.1.2,
   occurrence-indicators)."
  (if (and (consp form) (member (first form) '(:instance-of :treat :cast :castable)))
      (progn (write-char #\( stream) (print-expr form stream) (write-char #\) stream))
      (print-at form level stream)))

(define-xq-print :neg (f s) (write-char #\- s) (print-at (second f) 16 s))
(define-xq-print :pos (f s) (write-char #\+ s) (print-at (second f) 16 s))

(define-xq-print :if (f s)
  (write-string "if (" s) (print-expr (second f) s) (write-string ") then " s)
  (print-single (third f) s) (write-string " else " s) (print-single (fourth f) s))

;;; ===================================================================
;;; Postfix
;;; ===================================================================

(defun print-lookup-key (key stream)
  (cond ((eq key '*) (write-char #\* stream))
        ((integerp key) (format stream "~d" key))
        ((stringp key) (write-string key stream))
        ((and (consp key) (eq (first key) :paren))
         (write-char #\( stream) (print-expr (second key) stream) (write-char #\) stream))
        (t (error 'xquery-print-unsupported :head (list :lookup-key key)))))

(defun print-postfix (postfix stream)
  (cond ((and (consp postfix) (eq (first postfix) :dynamic-call))
         (write-char #\( stream) (print-list (rest postfix) stream) (write-char #\) stream))
        ((and (consp postfix) (eq (first postfix) :lookup-op))
         (write-char #\? stream) (print-lookup-key (second postfix) stream))
        (t (write-char #\[ stream) (print-expr postfix stream) (write-char #\] stream))))

(define-xq-print :filter (f s)
  ;; a [121] PostfixExpr's base is a primary: a nested chain (an arrow's
  ;; parenthesized specifier) is postfix, below it, so PRINT-AT wraps it
  (print-at (second f) 20 s)
  (dolist (p (cddr f)) (print-postfix p s)))

;;; ===================================================================
;;; Maps, arrays, quantifiers, for/let, inline functions
;;; ===================================================================

(define-xq-print :map-ctor (f s)
  (write-string "map { " s)
  (loop for ((key . value) . more) on (rest f)
        ;; a key-less 4.0 entry (:ENTRIES . EXPR) prints as its ExprSingle
        do (if (eq key :entries)
               (print-single value s)
               (progn (print-single key s) (write-string " : " s) (print-single value s)))
           (when more (write-string ", " s)))
  (write-string " }" s))

(define-xq-print :square-array (f s)
  (write-char #\[ s) (print-list (rest f) s) (write-char #\] s))

(define-xq-print :curly-array (f s)
  (write-string "array { " s) (when (second f) (print-expr (second f) s)) (write-string " }" s))

(defun print-over-variables (over name type value value-type stream)
  "The variables of a for binding over OVER, as the draft writes them —
   `member $N', `key $N', `value $N', `key $N value $VALUE', each with its
   `as' type (XQ:FOR-CLAUSE, PARSER:FOR-BINDING-40). Added 2026-10-14 (R3)."
  (flet ((one (word var var-type)
           (format stream "~a " word) (print-variable-name var stream)
           (when var-type (write-string " as " stream) (print-sequence-type var-type stream))))
    (ecase over
      (:members (one "member" name type))
      (:keys (one "key" name type))
      (:values (one "value" name type))
      (:entries (one "key" name type) (write-char #\Space stream) (one "value" value value-type)))))

(defun print-binding (binding keyword stream)
  "(:BINDING NAME EXPR [:TYPE T]) of a for, let, some or every — or a for
   member / key / value binding (PARSER:FOR-BINDING-40)."
  (destructuring-bind (name expr &key type over value value-type) (rest binding)
    (if over
        (print-over-variables over name type value value-type stream)
        (progn (print-variable-name name stream)
               (when type (write-string " as " stream) (print-sequence-type type stream))))
    (format stream " ~a " keyword)
    (print-single expr stream)))

(dolist (entry '((:for "for" "in" "return") (:let "let" ":=" "return")
                 (:some "some" "in" "satisfies") (:every "every" "in" "satisfies")))
  (destructuring-bind (head word binder result) entry
    (setf (gethash head *printers*)
          (lambda (f s)
            (write-string word s) (write-char #\Space s)
            (loop for (b . more) on (second f)
                  do (print-binding b binder s) (when more (write-string ", " s)))
            (format s " ~a " result)
            (print-single (third f) s)))))

(define-xq-print :inline-fn (f s)
  (destructuring-bind (params return-type body &rest opts) (rest f)
    ;; its annotations, as a declaration's are written (afl-fa FA1)
    (print-declaration-annotations opts s)
    (write-string "function(" s)
    (loop for (p . more) on params
          do (print-variable-name (second p) s)
             (when (third p) (write-string " as " s) (print-sequence-type (third p) s))
             (when more (write-string ", " s)))
    (write-string ")" s)
    (when return-type (write-string " as " s) (print-sequence-type return-type s))
    (write-string " { " s) (when body (print-expr body s)) (write-string " }" s)))

;;; ===================================================================
;;; Types
;;; ===================================================================

(defun print-type-name (name stream)
  "(PREFIX LOCAL) or ((:URI U) LOCAL), an atomic type's two parts."
  (destructuring-bind (prefix local) name
    (cond ((consp prefix) (print-eqname (second prefix) local stream))
          ((and prefix (plusp (length prefix))) (format stream "~a:~a" prefix local))
          (t (write-string local stream)))))

(defun print-kind-test-name (name stream)
  "A name inside a kind test, as TYPE-TEST-NAME builds it."
  (cond ((eq name '*) (write-char #\* stream))
        ((and (consp name) (eq (first name) :qname)) (format stream "~a:~a" (second name) (third name)))
        ((and (consp name) (eq (first name) :qname-uri)) (print-eqname (second name) (third name) stream))
        ((and (consp name) (stringp (first name))) (write-string (first name) stream))
        ;; the XQuery 4.0 draft's NameTestUnion and its wildcards
        ;; (PARSER:KIND-TEST-NAME), in the step name test's shapes
        ((and (consp name) (eq (first name) :name-union))
         (loop for (member . more) on (rest name)
               do (print-kind-test-name member stream)
                  (when more (write-char #\| stream))))
        ((and (consp name) (eq (first name) :namespace)) (format stream "~a:*" (second name)))
        ((and (consp name) (eq (first name) :namespace-uri))
         (print-braced-uri (second name) stream) (write-char #\* stream))
        ((and (consp name) (eq (first name) :wildcard-local)) (format stream "*:~a" (second name)))
        (t (error 'xquery-print-unsupported :head (list :kind-test-name name)))))

(defparameter +kind-test-spellings+
  '((:node . "node()") (:text . "text()") (:comment . "comment()")
    (:namespace-node . "namespace-node()") (:item . "item()")
    (:empty-sequence . "empty-sequence()")
    ;; the XQuery 4.0 draft's AnyXNodeType (PARSER:XNODE-TYPE, J2b)
    (:xnode . "xnode()"))
  "The argument-less kind tests.")

(defun print-kind-test (test stream)
  (case (second test)
    ((:element :attribute)
     (destructuring-bind (&optional name type nillable) (cddr test)
       (format stream "~(~a~)(" (second test))
       (when name (print-kind-test-name name stream))
       (when type (write-string ", " stream) (print-kind-test-name type stream)
             (when nillable (write-char #\? stream)))
       (write-char #\) stream)))
    (:processing-instruction
     (write-string "processing-instruction(" stream)
     (when (third test) (print-string-literal (third test) stream))
     (write-char #\) stream))
    (:document-node
     (write-string "document-node(" stream)
     (when (third test) (print-node-test (third test) stream))
     (write-char #\) stream))
    ((:schema-element :schema-attribute)
     (format stream "~(~a~)(" (second test))
     (print-kind-test-name (third test) stream)
     (write-char #\) stream))
    (t (let ((spelling (cdr (assoc (second test) +kind-test-spellings+))))
         (unless (and spelling (null (cddr test)))
           (error 'xquery-print-unsupported :head (list :kind-test (second test))))
         (write-string spelling stream)))))

(defun print-node-test (test stream)
  (cond ((eq test :node) (write-string "node()" stream))
        ((eq test '*) (write-char #\* stream))
        ((stringp test) (write-string test stream))
        ((not (consp test)) (error 'xquery-print-unsupported :head (list :node-test test)))
        ((eq (first test) :kind-test) (print-kind-test test stream))
        ((eq (first test) :qname) (format stream "~a:~a" (second test) (third test)))
        ;; Q{}L is its own shape (NAME-TEST's :QNAME-URI with an empty URI)
        ((eq (first test) :qname-uri) (print-braced-uri (second test) stream) (write-string (third test) stream))
        ((eq (first test) :namespace) (format stream "~a:*" (second test)))
        ((eq (first test) :namespace-uri) (print-braced-uri (second test) stream) (write-char #\* stream))
        ((eq (first test) :wildcard-local) (format stream "*:~a" (second test)))
        (t (error 'xquery-print-unsupported :head (list :node-test (first test))))))

(defun print-item-type (item stream)
  (cond ((not (consp item)) (error 'xquery-print-unsupported :head (list :item-type item)))
        ((eq (first item) :atomic-type) (print-type-name (rest item) stream))
        ((eq (first item) :kind-test) (print-kind-test item stream))
        ((eq (first item) :function-test) (print-function-test item stream))
        ((eq (first item) :map-test)
         (if (rest item)
             (progn (write-string "map(" stream) (print-item-type (second item) stream)
                    (write-string ", " stream) (print-sequence-type (third item) stream) (write-char #\) stream))
             (write-string "map(*)" stream)))
        ((eq (first item) :array-test)
         (if (rest item)
             (progn (write-string "array(" stream) (print-sequence-type (second item) stream) (write-char #\) stream))
             (write-string "array(*)" stream)))
        ;; the XQuery 4.0 draft's ChoiceItemType (PARSER:CHOICE-ITEM-TYPE)
        ((eq (first item) :choice-type)
         (write-char #\( stream)
         (loop for (alternative . more) on (rest item)
               do (print-item-type alternative stream)
                  (when more (write-string " | " stream)))
         (write-char #\) stream))
        ;; the draft's EnumerationType (PARSER:ENUMERATION-TYPE)
        ((eq (first item) :enum-type)
         (write-string "enum(" stream)
         (loop for (value . more) on (rest item)
               do (print-string-literal value stream)
                  (when more (write-string ", " stream)))
         (write-char #\) stream))
        ;; the draft's RecordType (PARSER:RECORD-TYPE)
        ((eq (first item) :record-type) (print-record-type item stream))
        ;; the draft's JNodeType (PARSER:JNODE-TYPE)
        ((eq (first item) :jnode-type) (print-jnode-type item stream))
        (t (error 'xquery-print-unsupported :head (list :item-type (first item))))))

(defun print-record-type (item stream)
  "ITEM, a record type's IR (PARSER:RECORD-TYPE), as the draft writes it:
   `record(*)', or `record(\"name\" as T, …)' with every field's name a
   string literal — which reads back to the same IR whatever the name is —
   and its type written out, item()* included. Added 2026-10-14 (R1)."
  (write-string "record(" stream)
  (if (eq (second item) :wildcard)
      (write-char #\* stream)
      (loop for ((name type) . more) on (rest item)
            do (print-string-literal name stream)
               (write-string " as " stream)
               (print-sequence-type type stream)
               (when more (write-string ", " stream))))
  (write-char #\) stream))

(defun print-jnode-type (item stream)
  "ITEM, a JNode type's IR (PARSER:JNODE-TYPE), as the draft writes it:
   `jnode(*', `jnode(()' or `jnode(' and its key as a constant — a string
   literal, a number (a negative one with its `-'), `true()' or `false()' —
   then `, T' when a jvalue type is written, and `)'. Reads back to the same
   IR. Added 2026-10-15 (J2a)."
  (destructuring-bind (key type) (rest item)
    (write-string "jnode(" stream)
    (cond ((eq key :*) (write-char #\* stream))
          ((eq key :root) (write-string "()" stream))
          ((stringp (second key)) (print-string-literal (second key) stream))
          ((eq (second key) cl-xml-vocabularies/types:xpath-true) (write-string "true()" stream))
          ((eq (second key) cl-xml-vocabularies/types:xpath-false) (write-string "false()" stream))
          (t (print-expr (list :number (second key)) stream)))
    (when type
      (write-string ", " stream)
      (print-sequence-type type stream))
    (write-char #\) stream)))

(defun print-annotation-constants (values stream)
  "An annotation's constants VALUES — the VALUE-IRs XQ::ANNOTATION-IR keeps
   after its name — as `(CONSTANT, …)', nothing when there are none: each
   as the expression it is, but for `true()' / `false()'
   (BOOLEAN-CONSTANT-IR), which the grammar's Constant writes so. The one
   writing of them for a declaration's annotations
   (PRINT-DECLARATION-ANNOTATIONS) and a function test's assertions
   (PRINT-FUNCTION-TEST, internal record of 2026-11-23)."
  (when values
    (write-char #\( stream)
    (loop for (value . more) on values
          do (cond ((equal value (boolean-constant-ir t)) (write-string "true()" stream))
                   ((equal value (boolean-constant-ir nil)) (write-string "false()" stream))
                   (t (print-expr value stream)))
             (when more (write-string ", " stream)))
    (write-char #\) stream)))

(defun print-function-test (item stream)
  "ITEM, a (:FUNCTION-TEST :WILDCARD|PARAMS [RETURN] [:ANNOTATIONS …]), as
   FunctionTest text: each function assertion XQ:ANNOTATED-FUNCTION-TEST
   keeps, (NAME VALUE-IR …), as `%Q{URI}LOCAL' and its constants
   (PRINT-ANNOTATION-CONSTANTS), so `%updating(\"required\")' reads back
   to the same test (internal record of 2026-11-23; it printed as `%updating' before)."
  (let ((annotations (getf (if (eq (second item) :wildcard) (cddr item) (cdddr item)) :annotations)))
    (loop for ((uri . local) . values) in annotations
          do (write-char #\% stream) (print-eqname uri local stream)
             (print-annotation-constants values stream)
             (write-char #\Space stream))
    (if (eq (second item) :wildcard)
        (write-string "function(*)" stream)
        (progn (write-string "function(" stream)
               (loop for (p . more) on (second item)
                     do (print-sequence-type p stream) (when more (write-string ", " stream)))
               (write-string ") as " stream)
               (print-sequence-type (third item) stream)))))

(defun print-sequence-type (type stream)
  "(:SEQ-TYPE ITEM [OCCURRENCE]) as a [184] SequenceType. A typed function
   test with an occurrence indicator is parenthesized ([214]): `function()
   as xs:int*' would give the indicator to the return type."
  (destructuring-bind (item &optional occurrence) (rest type)
    (if (equal item '(:kind-test :empty-sequence))
        (write-string "empty-sequence()" stream)
        (let ((paren (and occurrence (consp item) (eq (first item) :function-test)
                          (not (eq (second item) :wildcard)))))
          (when paren (write-char #\( stream))
          (print-item-type item stream)
          (when paren (write-char #\) stream))
          (when occurrence (write-string (string-downcase (symbol-name occurrence)) stream))))))

(defun print-single-type (type stream)
  "(:SINGLE-TYPE TARGET [:OPTIONAL]) as a cast's target: a type name, or —
   the XQuery 4.0 draft's CastTarget (PARSER:CAST-TARGET) — the item type
   TARGET is."
  (if (eq (first (second type)) :atomic-type)
      (print-type-name (rest (second type)) stream)
      (print-item-type (second type) stream))
  (when (eq (third type) :optional) (write-char #\? stream)))

(define-xq-print :instance-of (f s)
  (print-at (second f) 12 s) (write-string " instance of " s) (print-sequence-type (third f) s))
(define-xq-print :treat (f s)
  (print-at (second f) 13 s) (write-string " treat as " s) (print-sequence-type (third f) s))

(define-xq-print :coerce (f s)
  ;; `E coerce as T', XQuery 4.0's CoerceExpr (PARSE:COERCE-EXPRESSION; internal record of 2026-11-16 S2)
  (print-at (second f) 13 s) (write-string " coerce as " s) (print-sequence-type (third f) s))

(define-xq-print :castable (f s)
  (print-at (second f) 14 s) (write-string " castable as " s) (print-single-type (third f) s))
(define-xq-print :cast (f s)
  (print-at (second f) 16 s) (write-string " cast as " s) (print-single-type (third f) s))

;;; ===================================================================
;;; Paths
;;; ===================================================================

(defun print-step (step stream)
  "One step: an axis step (AXIS TEST PREDICATE…) in full syntax, else a
   postfix expression."
  (let ((axis (and (consp step)
                   (not (cl-xml-vocabularies/eval::axis-head-constructor-p step))
                   (car (rassoc (first step) +axis-ir+)))))
    (if axis
        (progn (format stream "~a::" axis)
               (print-node-test (second step) stream)
               (dolist (p (cddr step))
                 (write-char #\[ stream) (print-expr p stream) (write-char #\] stream)))
        (print-at step 19 stream))))

(define-xq-print :path (f s)
  (let ((steps (rest f)))
    (cond ((equal steps '((:root :node)))
           ;; `/' alone, parenthesized: xgc:leading-lone-slash reads `/ *',
           ;; `/ <', `/ return' as a slash and a relative path
           (write-string "(/)" s))
          ((equal (first steps) '(:root :node))
           (write-char #\/ s)
           (pop steps)
           ;; `/' alone, or `/' then a relative path
           (loop for (step . more) on steps
                 do (print-step step s) (when more (write-char #\/ s))))
          (t (loop for (step . more) on steps
                   do (print-step step s) (when more (write-char #\/ s)))))))

(loop for (nil . head) in +axis-ir+
      do (let ((head head))
           (unless (gethash head *printers*)
             (setf (gethash head *printers*)
                   (lambda (f s)
                     (if (cl-xml-vocabularies/eval::axis-head-constructor-p f)
                         (print-constructor f s)
                         (print-step f s)))))))

;;; ===================================================================
;;; Constructors
;;; ===================================================================

(defun print-attribute-text (string stream)
  "STRING inside a direct constructor's quoted attribute value: braces
   doubled, `\"' `&' `<' as references, whitespace characters as
   references (attribute-value normalization would make them spaces)."
  (loop for c across string
        do (case c
             (#\{ (write-string "{{" stream))
             (#\} (write-string "}}" stream))
             (#\" (write-string "&quot;" stream))
             (#\& (write-string "&amp;" stream))
             (#\< (write-string "&lt;" stream))
             (#\Tab (write-string "&#9;" stream))
             (#\Newline (write-string "&#10;" stream))
             (#\Return (write-string "&#13;" stream))
             (t (write-char c stream)))))

(defun print-direct-attribute (attribute stream)
  "(:ATTRIBUTE :NAME N :VALUE V) of a direct element, V read back into its
   parts by the emitter's owner (XQX::ATTRIBUTE-VALUE-PARTS)."
  (format stream " ~a=\"" (getf (rest attribute) :name))
  (dolist (part (cl-xml-vocabularies/xqueryx::attribute-value-parts (getf (rest attribute) :value)))
    (if (stringp part)
        (print-attribute-text part stream)
        (progn (write-char #\{ stream) (print-expr part stream) (write-char #\} stream))))
  (write-char #\" stream))

(defun print-enclosed (form stream)
  "{ FORM } — an [36] EnclosedExpr: NIL is `{ }', an absent expression;
   (:SEQUENCE) prints `()', which the reader keeps apart from it."
  (write-string "{ " stream)
  (when form (print-expr form stream))
  (write-string " }" stream))

(defun print-computed-name (name namespace stream)
  (cond ((and (stringp name) namespace) (print-eqname namespace name stream))
        ((stringp name) (write-string name stream))
        (t (write-string "{ " stream) (print-expr name stream) (write-string " }" stream))))

(define-xq-print :element (f s)
  (destructuring-bind (&key name namespace namespaces attrs content) (rest f)
    (if (and (stringp name) (null namespace))
        ;; a direct constructor; its content enclosed, so no boundary
        ;; whitespace or text escaping question arises
        (progn
          (format s "<~a" name)
          (loop for (prefix . uri) in namespaces
                do (format s " xmlns~:[~;:~:*~a~]=\"" (and (plusp (length prefix)) prefix))
                   (print-attribute-text uri s) (write-char #\" s))
          (dolist (a attrs) (print-direct-attribute a s))
          (if content
              (progn (write-char #\> s)
                     ;; a nested direct constructor as itself, an enclosed
                     ;; expression's element constructor `{<e/>}' (its
                     ;; mark, XQ:ENCLOSED-CONTENT-ITEM, internal record of 2026-11-29): the two
                     ;; read back apart
                     (dolist (c content)
                       (let ((enclosed (enclosed-element-form c)))
                         (if (and (consp c) (eq (first c) :element)
                                  (stringp (getf (rest c) :name)) (null (getf (rest c) :namespace)))
                             (print-expr c s)
                             (progn (write-char #\{ s) (print-expr (or enclosed c) s) (write-char #\} s)))))
                     (format s "</~a>" name))
              (write-string "/>" s)))
        (progn
          (when (or namespaces attrs (rest content))
            (error 'xquery-print-unsupported :head '(:element :computed-with-direct-parts)))
          (write-string "element " s)
          (print-computed-name name namespace s)
          (write-char #\Space s)
          (print-enclosed (or (enclosed-element-form (first content)) (first content)) s)))))

(defun print-constructor (f s)
  "A computed attribute or namespace constructor — the plist shape an
   axis head shares (EVAL::AXIS-HEAD-CONSTRUCTOR-P)."
  (ecase (first f)
    (:attribute
     (destructuring-bind (&key name namespace value) (rest f)
       (write-string "attribute " s) (print-computed-name name namespace s)
       (write-char #\Space s) (print-enclosed value s)))
    (:namespace
     (destructuring-bind (&key prefix prefix-expr uri) (rest f)
       (write-string "namespace " s)
       (cond (prefix (write-string prefix s))
             (prefix-expr (write-string "{ " s) (print-expr prefix-expr s) (write-string " }" s)))
       (write-char #\Space s) (print-enclosed uri s)))))

(define-xq-print :text (f s) (write-string "text " s) (print-enclosed (second f) s))
(define-xq-print :comment (f s) (write-string "comment " s) (print-enclosed (second f) s))
(define-xq-print :document (f s)
  (let ((content (getf (rest f) :content)))
    (when (rest content) (error 'xquery-print-unsupported :head '(:document :several)))
    (write-string "document " s) (print-enclosed (first content) s)))
(define-xq-print :pi (f s)
  (destructuring-bind (&key target data) (rest f)
    (write-string "processing-instruction " s)
    (if (stringp target) (write-string target s)
        (progn (write-string "{ " s) (print-expr target s) (write-string " }" s)))
    (write-char #\Space s) (print-enclosed data s)))

;;; ===================================================================
;;; FLWOR
;;; ===================================================================

(defun print-window-clause (clause stream)
  (destructuring-bind (head &key var in type start end &allow-other-keys) clause
    (format stream "for ~a window " (if (eq head :tumbling-window) "tumbling" "sliding"))
    (print-variable-name var stream)
    (when type (write-string " as " stream) (print-sequence-type type stream))
    (write-string " in " stream) (print-single in stream)
    (loop for (condition word) in `((,start "start") (,end "end"))
          when condition
            do (destructuring-bind (&key item at previous next when only-end only) condition
                 (when (and (string= word "end") (or only only-end)) (write-string " only" stream))
                 (format stream " ~a" word)
                 (when item (write-char #\Space stream) (print-variable-name item stream))
                 (when at (write-string " at " stream) (print-variable-name at stream))
                 (when previous (write-string " previous " stream) (print-variable-name previous stream))
                 (when next (write-string " next " stream) (print-variable-name next stream))
                 (write-string " when " stream) (print-single when stream)))))

(defun print-order-spec (spec stream)
  "One [93] OrderSpec: the expression and its [94] OrderModifier."
  (destructuring-bind (expr direction &key empty collation) spec
    (print-single expr stream)
    (when (eq direction :desc) (write-string " descending" stream))
    (when empty (format stream " empty ~(~a~)" empty))
    (when collation (write-string " collation " stream) (print-string-literal collation stream))))

(defun print-grouping-spec (key stream)
  "One [64] GroupingSpec: the key's variable, with its collation."
  (if (consp key)
      (progn (when (getf (rest key) :type)
               (error 'xquery-print-unsupported :head '(:group-by :typed-key)))
             (print-variable-name (first key) stream)
             (when (getf (rest key) :collation)
               (write-string " collation " stream)
               (print-string-literal (getf (rest key) :collation) stream)))
      (print-variable-name key stream)))

(defun print-for-binding (clause stream)
  (destructuring-bind (name &key in at type allowing-empty over value value-type) (rest clause)
    (write-string "for " stream)
    (if over
        (print-over-variables over name type value value-type stream)
        (progn (print-variable-name name stream)
               (when type (write-string " as " stream) (print-sequence-type type stream))))
    (when allowing-empty (write-string " allowing empty" stream))
    (when at (write-string " at " stream) (print-variable-name at stream))
    (write-string " in " stream) (print-single in stream)))

(defun print-flwor-clause (clause stream)
  (flet ((comma-list (prefix items printer)
           (write-string prefix stream)
           (loop for (item . more) on items
                 do (funcall printer item stream) (when more (write-string ", " stream)))))
    (case (first clause)
      (:for (print-for-binding clause stream))
      (:let (destructuring-bind (name &key ((:= expr)) type) (rest clause)
              (write-string "let " stream) (print-variable-name name stream)
              (when type (write-string " as " stream) (print-sequence-type type stream))
              (write-string " := " stream) (print-single expr stream)))
      (:where (write-string "where " stream) (print-single (second clause) stream))
      ;; XQuery 4.0's while clause (XQ:WHILE-CLAUSE)
      (:while (write-string "while " stream) (print-single (second clause) stream))
      ;; …and its trace clause (XQ:TRACE-CLAUSE)
      (:trace (write-string "trace " stream) (print-single (second clause) stream))
      (:count (write-string "count " stream) (print-variable-name (second clause) stream))
      (:return (write-string "return " stream) (print-single (second clause) stream))
      (:order-by (comma-list "order by " (rest clause) #'print-order-spec))
      (:group-by (comma-list "group by " (rest clause) #'print-grouping-spec))
      ((:sliding-window :tumbling-window) (print-window-clause clause stream))
      (t (error 'xquery-print-unsupported :head (list :flwor-clause (first clause)))))))

(define-xq-print :flwor (f s)
  (loop for (c . more) on (rest f)
        do (print-flwor-clause c s) (when more (write-char #\Space s))))

;;; ===================================================================
;;; typeswitch, switch, try, validate, extension
;;; ===================================================================

(define-xq-print :typeswitch (f s)
  (write-string "typeswitch (" s) (print-expr (second f) s) (write-char #\) s)
  (dolist (clause (cddr f))
    (let* ((named (eq (second clause) :as))
           (name (and named (third clause)))
           (rest (if named (cdddr clause) (cdr clause))))
      (ecase (first clause)
        (:case (write-string " case " s)
         (when name (print-variable-name name s) (write-string " as " s))
         (let ((type (first rest)))
           (if (eq (first type) :type-union)
               (loop for (m . more) on (rest type)
                     do (print-sequence-type m s) (when more (write-string " | " s)))
               (print-sequence-type type s)))
         (write-string " return " s) (print-single (second rest) s))
        (:default (write-string " default " s)
         (when name (print-variable-name name s) (write-char #\Space s))
         (write-string "return " s) (print-single (first rest) s))))))

(define-xq-print :switch (f s)
  (write-string "switch (" s) (print-expr (second f) s) (write-char #\) s)
  (dolist (clause (cddr f))
    (ecase (first clause)
      (:case (dolist (v (second clause)) (write-string " case " s) (print-single v s))
       (write-string " return " s) (print-single (third clause) s))
      (:default (write-string " default return " s) (print-single (second clause) s)))))

(defun print-catch-name-test (test stream)
  (if (eq test :wildcard)
      (write-char #\* stream)
      (destructuring-bind (prefix local) (rest test)
        (cond ((and (eq local :any) (consp prefix)) (print-braced-uri (second prefix) stream) (write-char #\* stream))
              ((eq local :any) (format stream "~a:*" prefix))
              ((eq prefix :any) (format stream "*:~a" local))
              ((consp prefix) (print-eqname (second prefix) local stream))
              (prefix (format stream "~a:~a" prefix local))
              (t (write-string local stream))))))

(define-xq-print :try (f s)
  (write-string "try " s) (print-enclosed (second f) s)
  (dolist (clause (cddr f))
    (if (eq (first clause) :finally)
        (progn (write-string " finally " s) (print-enclosed (second clause) s))
        (progn
          (write-string " catch " s)
          (loop for (test . more) on (second clause)
                do (print-catch-name-test test s) (when more (write-string " | " s)))
          (write-char #\Space s) (print-enclosed (third clause) s)))))

(define-xq-print :validate (f s)
  (destructuring-bind (operand &key mode type) (rest f)
    (write-string "validate " s)
    (cond (type (write-string "type " s)
                (if (stringp type) (write-string type s) (format s "~a:~a" (second type) (third type)))
                (write-char #\Space s))
          (mode (format s "~(~a~) " mode)))
    (print-enclosed operand s)))

(define-xq-print :extension (f s)
  (dolist (name (second f)) (format s "(# ~a #) " name))
  (write-string "{ " s) (when (third f) (print-expr (third f) s)) (write-string " }" s))

(defun refuse-extension-setters (inner)
  "An extension's setter among the INNER stamp settings
   (XQX::*SETTER-EMITTERS*): at the default every module receives it is no
   declaration and is not printed, the reader stamping it again
   (DEFAULTED-SETTING-P, internal record of 2026-11-25); any other has no printer here, and is
   refused by its head (XQUERY-PRINT-UNSUPPORTED), never dropped."
  (loop for (head) in cl-xml-vocabularies/xqueryx::*setter-emitters*
        when (and (getf inner head) (not (defaulted-setting-p head (getf inner head))))
          do (error 'xquery-print-unsupported :head head)))

;;; ===================================================================
;;; Modules
;;; ===================================================================

(defun print-prolog-part-one (prolog namespaces outer inner stream)
  "Namespace declarations, setters and imports, from NAMESPACES and the
   stamps, through the emitter's namespace plan (XQX::PROLOG-NAMESPACE-PLAN):
   one reading of which prefix a declaration, a schema import or a module
   import makes."
  (multiple-value-bind (declared den-by-import)
      (cl-xml-vocabularies/xqueryx::prolog-namespace-plan prolog namespaces outer inner)
    ;; in prefix order: their order means nothing, and the reader's list of
    ;; them need not come back in the order written (QT3 qischema032b) —
    ;; one order is what makes print∘parse idempotent
    (loop for (prefix . uri) in (sort (copy-list declared) #'string< :key #'car)
          do (format stream "declare namespace ~a = " prefix)
             (print-string-literal uri stream) (write-string "; " stream))
    (let ((den (getf inner :default-element-namespace)))
      (when (and den (not den-by-import))
        ;; `fixed', spec:xquery-40#id-default-element-namespace-declaration “Default Element Namespace Declaration” (2026-10-15)
        (write-string (if (getf inner :element-namespace-fixed)
                          "declare fixed default element namespace "
                          "declare default element namespace ")
                      stream)
        (print-string-literal den stream) (write-string "; " stream)))
    (flet ((setter (key format)
             (let ((v (getf inner key)))
               (when v (write-string format stream) (print-string-literal v stream) (write-string "; " stream)))))
      (setter :static-base-uri "declare base-uri ")
      (setter :default-collation "declare default collation "))
    (when (getf outer :construction-mode)
      (format stream "declare construction ~(~a~); " (getf outer :construction-mode)))
    (when (getf inner :default-order-empty)
      (format stream "declare default order empty ~(~a~); " (getf inner :default-order-empty)))
    (when (getf inner :copy-namespaces)
      (destructuring-bind (preserve inherit) (getf inner :copy-namespaces)
        (format stream "declare copy-namespaces ~(~a~), ~(~a~); " preserve inherit)))
    (loop for (name . params) in (getf inner :decimal-formats)
          do (if name
                 (progn (write-string "declare decimal-format " stream)
                        (write-string (if (eql 0 (search "Q{}" name)) (subseq name 3) name) stream))
                 (write-string "declare default decimal-format" stream))
             (loop for (param . value) in params
                   do (format stream " ~a = " param) (print-string-literal value stream))
             (write-string "; " stream))
    (refuse-extension-setters inner)
    (loop for (uri . locations) in (getf outer :import-schemas)
          do (write-string "import schema " stream)
             (let ((b (rassoc uri namespaces :test #'equal)))
               (cond (b (format stream "namespace ~a = " (car b)))
                     ((equal uri (getf inner :default-element-namespace))
                      (write-string "default element namespace " stream))))
             (print-string-literal uri stream)
             (print-locations locations stream)
             (write-string "; " stream))
    (dolist (d prolog)
      (when (eq (first d) :import-module)
        (destructuring-bind (prefix uri locations) (rest d)
          (write-string "import module " stream)
          (when prefix (format stream "namespace ~a = " prefix))
          (print-string-literal uri stream)
          (print-locations locations stream)
          (write-string "; " stream))))))

(defun print-locations (locations stream)
  (when locations
    (write-string " at " stream)
    (loop for (l . more) on locations
          do (print-string-literal l stream) (when more (write-string ", " stream)))))

(defun print-prolog-part-two (prolog namespaces outer inner stream)
  "Declarations, the context item, and output declarations."
  (dolist (d prolog)
    (unless (eq (first d) :import-module) (print-prolog-entry d inner stream)))
  (when (getf outer :serialization-parameters)
    (multiple-value-bind (declared den output-prefix)
        (cl-xml-vocabularies/xqueryx::prolog-namespace-plan prolog namespaces outer inner)
      (declare (ignore declared den))
      (loop for (local . value) in (getf outer :serialization-parameters)
            do (format stream "declare option ~a:~a " output-prefix local)
               (print-string-literal value stream) (write-string "; " stream)))))

(defun print-main-module (ir namespaces stream)
  "IR — stamps, then (:MAIN-MODULE :PROLOG … :BODY …) or a bare
   expression — with the reader's prolog NAMESPACES."
  (multiple-value-bind (core outer) (cl-xml-vocabularies/xqueryx::peel-stamps
                                     cl-xml-vocabularies/xqueryx::+outer-stamps+ ir)
    (let* ((module-p (and (consp core) (eq (first core) :main-module)))
           (prolog (and module-p (getf (rest core) :prolog))))
      (multiple-value-bind (body inner)
          ;; the core's inner stamps and an extension's (XQX::INNER-STAMP-HEADS),
          ;; as the emitter peels them: a main module carries the update
          ;; facility's revalidation default since internal record of 2026-11-25
          (cl-xml-vocabularies/xqueryx::peel-stamps (cl-xml-vocabularies/xqueryx::inner-stamp-heads)
                                                    (if module-p (getf (rest core) :body) core))
        (print-prolog-part-one prolog namespaces outer inner stream)
        (print-prolog-part-two prolog namespaces outer inner stream)
        (print-expr body stream)))))

(defun print-library-module (ir namespaces stream)
  "(:MODULE :PREFIX P :URI U :PROLOG …), its inner stamps read off its
   declarations (XQX::LIBRARY-INNER-STAMPS)."
  (destructuring-bind (&key prefix uri prolog) (rest ir)
    (format stream "module namespace ~a = " prefix)
    (print-string-literal uri stream) (write-string "; " stream)
    (let ((inner (cl-xml-vocabularies/xqueryx::library-inner-stamps prolog)))
      (print-prolog-part-one prolog namespaces '() inner stream)
      (print-prolog-part-two prolog namespaces '() inner stream))))

(defun print-declaration-annotations (opts stream)
  "The annotations of the :function or :variable declaration whose
   property list is OPTS, each followed by a space: those its
   `:annotations' keeps (XQ:ANNOTATED-DECLARATION), in order, as `%NAME' or
   `%NAME(CONSTANT, …)'; or, for a declaration marked `:private t' with
   nothing kept (IR not built by a reader), `%private'. A name in
   http://www.w3.org/2012/xquery is written unprefixed, which is how that
   namespace is named (XQ:ANNOTATION-EXPANDED-NAME); a constant as the
   expression it is, but for `true()' / `false()' (XQ:BOOLEAN-CONSTANT-IR),
   which the grammar's Constant writes so. Added 2026-10-13 (T6): until
   then `%private' was all a declaration could print."
  (let ((annotations (getf opts :annotations)))
    (if annotations
        (loop for ((uri . local) . values) in annotations
              do (write-char #\% stream)
                 (if (equal uri "http://www.w3.org/2012/xquery")
                     (write-string local stream)
                     (print-eqname uri local stream))
                 (print-annotation-constants values stream)
                 (write-char #\Space stream))
        (when (getf opts :private) (write-string "%private " stream)))))

(defun print-function-decl (decl body stream)
  "A [32] FunctionDecl; BODY strips the inner stamps from an expression."
  (destructuring-bind (qname &rest opts &key params return-type ((:body form)) &allow-other-keys) (rest decl)
    (when (getf opts :public)
      (error 'xquery-print-unsupported :head '(:function :annotations)))
    (write-string "declare " stream)
    (print-declaration-annotations opts stream)
    (write-string "function " stream)
    (print-type-name qname stream)
    (write-char #\( stream)
    (loop for (p . more) on params
          do (print-variable-name (if (consp p) (first p) p) stream)
             (when (and (consp p) (getf (rest p) :type))
               (write-string " as " stream) (print-sequence-type (getf (rest p) :type) stream))
             (when more (write-string ", " stream)))
    (write-char #\) stream)
    (when return-type (write-string " as " stream) (print-sequence-type return-type stream))
    (if form
        (progn (write-string " { " stream) (print-expr (funcall body form) stream) (write-string " }; " stream))
        (write-string " external; " stream))))

(defun print-initializer (external-p value body stream)
  "The tail a [28] VarDecl and a [31] ContextItemDecl share: `external' with
   an optional default, or `:=' and the value; then the `;'."
  (if external-p
      (progn (write-string " external" stream)
             (when value (write-string " := " stream) (print-single (funcall body value) stream)))
      (progn (write-string " := " stream) (print-single (funcall body value) stream)))
  (write-string "; " stream))

(defun print-prolog-entry (decl inner stream)
  (flet ((body (form) (cl-xml-vocabularies/xqueryx::strip-inner-stamps form inner)))
    (case (first decl)
      (:function (print-function-decl decl #'body stream))
      (:variable
       (destructuring-bind (name &rest opts) (rest decl)
         (write-string "declare " stream)
         (print-declaration-annotations opts stream)
         (write-string "variable " stream)
         (print-variable-name name stream)
         (when (getf opts :type) (write-string " as " stream) (print-sequence-type (getf opts :type) stream))
         (if (member :external opts)
             (print-initializer t (getf opts :external) #'body stream)
             (print-initializer nil (getf opts :=) #'body stream))))
      (:context-item-decl
       (destructuring-bind (&key type value context-value &allow-other-keys) (rest decl)
         ;; …or XQuery 4.0's `declare context value', whose type is a
         ;; SequenceType (XQ:CONTEXT-ITEM-DECLARATION, 2026-10-20)
         (cond (context-value
                (write-string "declare context value" stream)
                (when type (write-string " as " stream) (print-sequence-type type stream)))
               (t
                (write-string "declare context item" stream)
                (when type (write-string " as " stream) (print-item-type (second type) stream))))
         (print-initializer (member :external (rest decl)) value #'body stream)))
      (t (error 'xquery-print-unsupported :head (list :prolog (first decl)))))))

(defun print-xquery (ir &optional namespaces)
  "IR, a main module's canonical IR (PARSE-XQUERY's first value), as XQuery
   text that PARSE-XQUERY reads back to it; NAMESPACES its second value.
   Signals XQUERY-PRINT-UNSUPPORTED for an IR head no printer covers yet.

   NAMESPACES are taken in prefix order: the reader's list of them need not
   come back in the order written, and where two prefixes bind one URI the
   IR does not say which a schema import made (QT3 qischema032b) — one
   order is what makes print∘parse idempotent."
  (setf namespaces (sort (copy-list namespaces) #'string< :key #'car))
  (with-output-to-string (s)
    ;; a main module that declares version "4.0" (MAIN-MODULE-LANGUAGE-STAMP)
    (when (and (consp ir) (eq (first ir) :language-version))
      (write-string "xquery version \"4.0\"; " s)
      (setf ir (third ir)))
    (if (and (consp ir) (eq (first ir) :module))
        (print-library-module ir namespaces s)
        (print-main-module ir namespaces s))))
