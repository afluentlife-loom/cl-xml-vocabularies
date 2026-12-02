;;;; string.lisp — XPath string functions (fn:concat, fn:substring, etc.)

(in-package #:cl-xml-vocabularies/fn)

(defun function-item-p (x)
  "True for the three XDM values that ARE FUNCTION ITEMS: a map, an
   array, and a function (XPath 3.1 §2.5.5.2 — none of them is an
   atomic value, so none has a typed value or a string value).

   ONE PREDICATE because the same question is asked at three doors
   that answer it differently, and the difference is the point:
   EVAL:CHECK-ITEM-TYPE answers FALSE (a test owes an answer),
   TO-XPATH-STRING raises FOTY0013 (atomization), FN:|STRING| raises
   FOTY0014 (string conversion). Written out three times it read as
   three coincidences; named once, the three call sites read as three
   RULES about one shape.

   An array is a vector and a map is a hash table because that is how
   this engine represents them; a STRING is a vector too, hence the
   exclusion. The binary types (xs:hexBinary, xs:base64Binary) are
   byte-shaped but arrive wrapped as typed values carrying a lexical
   string, so they never reach this predicate — verified, gap143."
  (or (xm:xdm-map-p x)
      (and x (vectorp x) (not (stringp x)))
      (xpath-function-item-p x)))

(defun function-item-kind (x)
  "Which of the three FUNCTION-ITEM-P shapes X is, as the noun phrase
   an error message wants. The code is the same either way; naming the
   shape is what makes the message diagnosable."
  (cond ((xm:xdm-map-p x) "a map")
        ((and x (vectorp x) (not (stringp x))) "an array")
        (t "a function item")))

(defun to-xpath-string (x)
  "Convert any XPath atomic value to its string representation."
  (when (xt:typed-value-p x) (setf x (xt:tv-value x)))
  (cond
    ((stringp x) x)
    ((null x) "")
    ((eq x +absent+) "")               ; absent context item → empty string
    ((eq x t) "true")
    ((eq x :true) "true")
    ((eq x :false) "false")
    ((xn:xpath-decimal-p x) (xn:xpath-decimal-to-string x))
    ((xn:xnum-p x) (xn:xnum-to-string x))
    ((numberp x) (xn:xnum-to-string x))
    ((typep x 'cl-xml-vocabularies/datetime:xpath-duration)
     (cl-xml-vocabularies/datetime:duration-to-string x))
    ((typep x 'cl-xml-vocabularies/datetime:xpath-datetime)
     (cl-xml-vocabularies/datetime:datetime-to-string x))
    ((typep x 'cl-xml-vocabularies/datetime:xpath-date)
     (cl-xml-vocabularies/datetime:date-to-string x))
    ((typep x 'cl-xml-vocabularies/datetime:xpath-time)
     (cl-xml-vocabularies/datetime:time-to-string x))
    ;; Recurring date types
    ((cl-xml-vocabularies/datetime:xpath-gday-p x)
     (cl-xml-vocabularies/datetime:gday-to-string x))
    ((cl-xml-vocabularies/datetime:xpath-gmonth-p x)
     (cl-xml-vocabularies/datetime:gmonth-to-string x))
    ((cl-xml-vocabularies/datetime:xpath-gyear-p x)
     (cl-xml-vocabularies/datetime:gyear-to-string x))
    ((cl-xml-vocabularies/datetime:xpath-gyearmonth-p x)
     (cl-xml-vocabularies/datetime:gyearmonth-to-string x))
    ((cl-xml-vocabularies/datetime:xpath-gmonthday-p x)
     (cl-xml-vocabularies/datetime:gmonthday-to-string x))
    ;; QName values render as their LEXICAL form, prefix included.
    ;; The gap-35 note here recorded that we carried no prefix and
    ;; so could only ever emit the local name; the struct now has
    ;; the slot, so prefix:local round-trips.
    ((xpath-qname-p x)
     (let ((p (xpath-qname-prefix x)))
       (if (plusp (length p))
           (concatenate 'string p ":" (xpath-qname-local-name x))
           (xpath-qname-local-name x))))
    ;; Binary types (gap-31)
    ((xt:hex-binary-p x) (xt:hex-binary-to-string x))
    ((xt:base64-binary-p x) (xt:base64-binary-to-string x))
    ;; DOM nodes — extract string value via navigator protocol. A GNode
    ;; (2026-10-14): a JNode answers too, by the 4.0 fn:string's "If $value
    ;; is a JNode, the function returns the result of
    ;; string(jvalue($value))" — its STRING-VALUE method (src/fn/fn40.lisp,
    ;; which carries the section; this file's bare sections are F&O 3.1's).
    ;; NAV:GNODE-P asks NODE-P first, so an XNode takes the same path.
    ((cl-xml-vocabularies/dom:gnode-p x)
     (cl-xml-vocabularies/dom:string-value x))
    ;; A FUNCTION ITEM — map, array, or function — reaching here is an
    ;; ATOMIZATION failure, err:FOTY0013, NOT the string-conversion
    ;; error FOTY0014. That distinction cost a gate cycle, so it is
    ;; worth writing down.
    ;;
    ;; EVERY CALLER OF THIS FUNCTION EXCEPT FN:|STRING| IS A FUNCTION
    ;; WHOSE PARAMETER IS DECLARED xs:anyAtomicType — fn:concat is
    ;; `("fn" "concat" 2 T "xs:string" … ("xs:anyAtomicType?"
    ;; "xs:anyAtomicType?"))' in FN-SIGNATURES-DERIVED, fn:string-join
    ;; takes `xs:anyAtomicType*'. The function conversion rules ATOMIZE
    ;; an argument for such a parameter, so a map fails at the argument
    ;; door and never becomes a string at all. fn:string is the sole
    ;; exception: its parameter is item()?, nothing is atomized, the
    ;; function item arrives intact, and THAT is the one place F&O 3.1
    ;; §2.3 owes FOTY0014 — so the refusal for it lives in FN:|STRING|.
    ;;
    ;; The suite is what settled it: XQTS fn-concat-18, op-concat-18 and
    ;; array-sort-019 each assert FOTY0013, and a first cut raising
    ;; FOTY0014 here turned three green cases red while fixing nine
    ;; ([[feedback_literal_rule_vs_suite]] — the suite's reading is
    ;; operative). FN:|STRING|'s own comment had drawn the line
    ;; correctly before any of this was written.
    ;;
    ;; ▶ STRICTLY, this arm should be unreachable: the atomization owed
    ;; by those signatures should happen at the argument door, in
    ;; COERCE-FN-ARG-STRICT, and *FN-ARG-CONVENTIONS* is the table that
    ;; says so. It lists only sum/avg/min/max as :ANYATOMIC*, while the
    ;; DERIVED signature table declares the parameter type for concat
    ;; and string-join too — a hand-maintained subset that has drifted
    ;; from its generated source. Closing that is the real fix and a
    ;; wider one ([[design_declared_domain_tables]]); this arm raises
    ;; the code the door would have raised, so the answer is right
    ;; either way.
    ((function-item-p x)
     (error "err:FOTY0013 — ~a cannot be atomized" (function-item-kind x)))
    (t (format nil "~A" x))))

(defun message-eqname (uri local)
  "The expanded name URI + LOCAL as an error message writes it (internal record plan-0079):
   PREFIX:LOCAL when URI is a namespace every XPath static context
   predeclares — the engine's own table of them,
   DOM:+IMPLICIT-NAMESPACE-BINDINGS+ (fn, xs, math, map, array, xml, err;
   XPath 3.1 §2.1.1) — and the EQName Q{URI}LOCAL otherwise, Q{}LOCAL for
   no namespace. A prefix the query or stylesheet declared is not used: the
   message may be read where that declaration is not in scope. The table,
   not the host's *IMPLICIT-NAMESPACE-BINDINGS*, which XSLT rebinds to `xml'
   alone, so a name is spelled the same whichever host raised it.

   Under XQuery, whose static context also predeclares xsi and local
   (DOM:*MESSAGE-NAMESPACE-ROLE* :xquery, bound by the XQuery front end;
   internal record plan-0084 S4), those prefixes too: a function the query declared prints
   local:f, as the query wrote it. Both sets are rows of DOM's one table,
   DOM:STANDARD-NAMESPACES (internal record plan-0084 S6)."
  (let ((prefix (car (rassoc uri (cl-xml-vocabularies/dom:standard-namespaces
                                  cl-xml-vocabularies/dom:*message-namespace-role*)
                             :test #'equal))))
    (if prefix
        (concatenate 'string prefix ":" local)
        (format nil "Q{~a}~a" (or uri "") local))))

(defun message-function-reference (stored)
  "A function's name as an error message writes it, from STORED, a name in
   any shape the engine stores one — a function item's NAME slot, the
   conversion error's FN-NAME (`abs', `fn:root', `Q{uri}f', an
   XPATH-QNAME) — or NIL for no name. Canonical whatever the call site
   wrote (internal record plan-0079 S1 for items; internal record plan-0084 S1, David on internal record plan-0079 Q1, for
   the conversion error's `function ~A' clause): the expanded name the
   engine's one lift gives (STORED-FUNCTION-QNAME, FN:|function-name|'s),
   then MESSAGE-EQNAME — fn:abs, math:sqrt, Q{urn:f}f, local:f under
   XQuery. A prefix the vocabulary registry cannot resolve would become no
   namespace, a wrong Q{}local, so such a name prints as stored."
  (let* ((name (and stored (ignore-errors (stored-function-qname stored))))
         (unresolved (and (stringp stored) name
                          (equal (xpath-qname-namespace name) "")
                          (position #\: stored)
                          (not (eql (search "Q{" stored) 0)))))
    (cond ((null stored) nil)
          ((or (null name) unresolved) (princ-to-string stored))
          (t (message-eqname (xpath-qname-namespace name)
                             (xpath-qname-local-name name))))))

(defun message-function-name (item)
  "The function item ITEM as an error message names it, NAME#ARITY with the
   name canonical whatever the reference wrote (internal record plan-0079; David, 2026-11-04,
   internal record plan-0076 Q2: `I think using the fn: prefix helps clarity'): concat#2,
   abs#1 and fn:concat#2 all print fn:concat#2 / fn:abs#1, map:merge#2,
   math:pi#0 and xs:integer#1 keep their standard prefix, and any other
   namespace — a stylesheet's or a query's own function — prints as an
   EQName, Q{uri}f#1 (MESSAGE-EQNAME). XQuery's local: is local:f#1 in a
   message a query raises, where XQuery predeclares it, and the EQName
   elsewhere (internal record plan-0084 S4). The expanded name is
   FN:|function-name|'s, the engine's one resolution of every shape the
   NAME slot carries (a bare local, prefix:local, Q{uri}local, an
   XPATH-QNAME). A name with no expanded name (a prefix the vocabulary
   registry cannot resolve) prints as stored rather than as a wrong
   Q{}local. An item with no name — an inline function, a partial
   application (XPath 3.1 §3.1.5.1: its name is absent) — prints
   (anonymous-function)#N, Serialization 3.1 §10's spelling, which the
   adaptive serializer writes too. Until internal record plan-0079 a declared function's
   item, whose name is an XPATH-QNAME, printed `#S(XPATH-QNAME …)#1'."
  (format nil "~a#~d"
          (or (message-function-reference (xpath-function-item-name item))
              "(anonymous-function)")
          (xpath-function-item-arity item)))

(defun message-value (value)
  "VALUE as an error message names it: the one door every message that
   formats a runtime XDM value passes (internal record plan-0076). An atomic value is its
   LEXICAL FORM, through TO-XPATH-STRING, with its type: a string as a
   string literal (\"abc\"), an xs:integer bare (50), every other atomic
   value as a constructor call, xs:dayTimeDuration(\"PT1H\"),
   xs:anyURI(\"http://w3.org\"), a user type by its schema label. A node is
   its kind test (element(date), attribute(id), text()), a map or an array
   its size, a function item its canonical name and arity
   (MESSAGE-FUNCTION-NAME: fn:concat#2, Q{urn:f}f#1). A sequence is
   its items, parenthesised, the first four and the count beyond.

   WHY A DOOR AND NOT PRINT-OBJECT. Before it, a site's `~s' printed the
   value's Lisp form: `#<…XPATH-DURATION {801B74DAF3}>' for a duration (a
   DEFCLASS), `#<…XDM-MAP 1 entry {…}>' for a map (PRINT-UNREADABLE-OBJECT
   with :IDENTITY), a function item's closure with its address,
   `#S(XPATH-DATE :YEAR 2002 …)' for a date, `#<xs:DECIMAL 2.1>' for a typed
   value — none the value's lexical form, and the addresses different in
   every image, so no port could compare the message (Rust plan-0070 F1;
   S1 measured 77 cases over XSLT 3.0 and QT3, at 13 sites). A global
   PRINT-OBJECT would change every REPL and debugging print, would still
   leave the date structs' `#S(', and could not add the type. Never
   signals: a value it cannot render is named by its Lisp type."
  (labels ((type-label (x)
             (if (and (xt:typed-value-p x) (xt:tv-schema-type x))
                 (xt::schema-type-print-label (xt:tv-schema-type x))
                 (let* ((kw (xt:xpath-type-of x))
                        (a (cl-xml-vocabularies/atomic-types:keyword->atype kw)))
                   (concatenate 'string "xs:"
                                (if a
                                    (cl-xml-vocabularies/atomic-types:atype-name a)
                                    (xt:xpath-type-name kw))))))
           (string-literal (s)
             (with-output-to-string (o)
               (write-char #\" o)
               (loop for c across s
                     do (when (char= c #\") (write-char #\" o))
                        (write-char c o))
               (write-char #\" o)))
           (node (x)
             (if (cl-xml-vocabularies/dom:node-p x)
                 (case (cl-xml-vocabularies/dom:node-type x)
                   (:element (format nil "element(~a)" (cl-xml-vocabularies/dom:local-name x)))
                   (:attribute (format nil "attribute(~a)" (cl-xml-vocabularies/dom:local-name x)))
                   (:processing-instruction
                    (format nil "processing-instruction(~a)" (cl-xml-vocabularies/dom:local-name x)))
                   (:text "text()")
                   (:comment "comment()")
                   (:document "document-node()")
                   (:namespace "namespace-node()")
                   (t "node()"))
                 "jnode()"))
           (item (x)
             (cond
               ((cl-xml-vocabularies/dom:gnode-p x) (node x))
               ((xm:xdm-map-p x) (format nil "map(~d entr~:@p)" (xm:map-size x)))
               ((and (vectorp x) (not (stringp x)))
                (format nil "array(~d member~:p)" (length x)))
               ((xpath-function-item-p x) (message-function-name x))
               ((functionp x) "function")
               ((stringp x) (string-literal x))
               ((integerp x) (format nil "~d" x))
               (t (let ((lexical (to-xpath-string x)))
                    (format nil "~a(~a)" (type-label x) (string-literal lexical)))))))
    (handler-case
        (cond ((null value) "()")
              ((and (listp value) (null (cdr value))) (item (car value)))
              ((listp value)
               (let ((n (length value)))
                 (format nil "(~{~a~^, ~}~:[~;, … ~d items~])"
                         (mapcar #'item (subseq value 0 (min n 4))) (> n 4) n)))
              (t (item value)))
      (error ()
        (let ((*package* (find-package :keyword)))
          (format nil "a value of Lisp type ~(~s~)" (type-of value)))))))

(defun message-sequence-type (type)
  "TYPE, a sequence type's or an item type's IR, as an error message names
   it: XPath SequenceType syntax (internal record plan-0079; David, 2026-11-04, internal record plan-0076
   Q3) — xs:integer*, function(item()*) as xs:string, map(xs:string,
   item()*), element(a), (xs:int | xs:string), record(\"a\" as xs:int). The
   second message door, beside MESSAGE-VALUE: the one every message that
   names an expected or declared type passes. Until it, the conversion
   error and a declared binding's refusal printed the IR with `~s',
   `(:FUNCTION-TEST ((:SEQ-TYPE (:KIND-TEST :ITEM)) …', over many lines.

   It takes the IR the engine's own parser builds (PARSER grammar.lisp:
   (:SEQ-TYPE ITEM [OCC]), (:SINGLE-TYPE ITEM [:OPTIONAL]), and every item
   form) and the engine's own spellings of it — an atomic type named by
   the XSD namespace's URI, (:URI \"http://www.w3.org/2001/XMLSchema\"),
   prints xs:local (MESSAGE-EQNAME); a labeled record type
   (spec:xpath-40#id-labeled-record-types “Labeled Record Types”),
   (:RECORD-REF NAMED), prints its name, never its definition, which may
   be cyclic. A string is a type already written (an as= attribute) and
   prints as it is. Its spellings are XQUERY::PRINT-SEQUENCE-TYPE's, which
   cannot serve here: it lives in the XQuery system, above eval and XSLT,
   and signals on a form it does not know; the internal record plan-0079 S2 pin holds the
   two to the same text on every form both render. NEVER SIGNALS: a form
   it does not know prints unrenderable-type(:HEAD), naming the form's
   head and never printing the form."
  (handler-case (%message-type type)
    (error () (%message-unrenderable type))))

(defun %message-unrenderable (form)
  "A type form MESSAGE-SEQUENCE-TYPE does not render, named by its head (or
   its Lisp class), never printed whole."
  (let ((*package* (find-package :keyword)))
    (if (and (consp form) (symbolp (first form)))
        (format nil "unrenderable-type(~(~s~))" (first form))
        (format nil "unrenderable-type(~(~a~))" (class-name (class-of form))))))

(defun %message-type (form)
  "FORM, a sequence type, a single type or an item type, as SequenceType text."
  (cond ((stringp form) form)
        ((not (consp form)) (%message-unrenderable form))
        ((eq (first form) :seq-type)
         (destructuring-bind (item &optional occurrence) (rest form)
           (if (equal item '(:kind-test :empty-sequence))
               "empty-sequence()"
               ;; [214]: a typed function test with an indicator is
               ;; parenthesized, or the indicator is the return type's
               (let ((paren (and occurrence (consp item) (eq (first item) :function-test)
                                 (not (eq (second item) :wildcard)))))
                 (format nil "~:[~;(~]~a~:[~;)~]~@[~(~a~)~]"
                         paren (%message-item-type item) paren occurrence)))))
        ((eq (first form) :single-type)
         (format nil "~a~:[~;?~]" (%message-item-type (second form))
                 (eq (third form) :optional)))
        (t (%message-item-type form))))

(defun %message-string-literal (s)
  "S as an XPath string literal, a quote inside doubled."
  (with-output-to-string (o)
    (write-char #\" o)
    (loop for c across s
          do (when (char= c #\") (write-char #\" o))
             (write-char c o))
    (write-char #\" o)))

(defun %message-item-type (item)
  "ITEM, an item type's IR, as ItemType text."
  (case (and (consp item) (first item))
    (:atomic-type (%message-type-name (second item) (third item)))
    (:kind-test (%message-kind-test item))
    (:function-test (%message-function-test item))
    (:map-test (if (rest item)
                   (format nil "map(~a, ~a)" (%message-item-type (second item))
                           (%message-type (third item)))
                   "map(*)"))
    (:array-test (if (rest item)
                     (format nil "array(~a)" (%message-type (second item)))
                     "array(*)"))
    (:choice-type (format nil "(~{~a~^ | ~})" (mapcar #'%message-item-type (rest item))))
    (:enum-type (format nil "enum(~{~a~^, ~})" (mapcar #'%message-string-literal (rest item))))
    (:record-type (%message-record-type item))
    (:record-ref (let ((name (cl-xml-vocabularies/parser:named-record-type-name (second item))))
                   (message-eqname (car name) (cdr name))))
    (:jnode-type (%message-jnode-type item))
    (t (%message-unrenderable item))))

(defun %message-type-name (prefix local)
  "An atomic type's name from its IR parts: PREFIX:LOCAL as written, LOCAL
   alone for no prefix, and for a namespace named by URI, (:URI U), the
   name MESSAGE-EQNAME gives it (xs:integer for the engine's own XSD
   names, Q{}foo for none)."
  (cond ((and (consp prefix) (eq (first prefix) :uri)) (message-eqname (second prefix) local))
        ((and (stringp prefix) (plusp (length prefix))) (concatenate 'string prefix ":" local))
        (t local)))

(defun %message-node-name (name)
  "A name inside a kind test, in the shapes PARSER:KIND-TEST-NAME builds:
   `*', (\"a\"), (:QNAME P L), (:QNAME-URI U L), and the 4.0 draft's
   (:NAME-UNION …), (:NAMESPACE P), (:NAMESPACE-URI U), (:WILDCARD-LOCAL L)."
  (cond ((eq name '*) "*")
        ((stringp name) name)
        ((and (consp name) (stringp (first name))) (first name))
        ((not (consp name)) (%message-unrenderable name))
        (t (case (first name)
             (:qname (format nil "~a:~a" (second name) (third name)))
             (:qname-uri (format nil "Q{~a}~a" (second name) (third name)))
             (:name-union (format nil "~{~a~^|~}" (mapcar #'%message-node-name (rest name))))
             (:namespace (format nil "~a:*" (second name)))
             (:namespace-uri (format nil "Q{~a}*" (second name)))
             (:wildcard-local (format nil "*:~a" (second name)))
             (t (%message-unrenderable name))))))

(defun %message-kind-test (test)
  "(:KIND-TEST KIND …) as its KindTest text."
  (destructuring-bind (kind &optional name type nillable) (rest test)
    (case kind
      ((:item :node :text :comment :namespace-node :empty-sequence :xnode)
       (format nil "~(~a~)()" kind))
      (:processing-instruction
       (format nil "processing-instruction(~@[~a~])" (and name (%message-string-literal name))))
      (:document-node (format nil "document-node(~@[~a~])" (and name (%message-item-type name))))
      ((:element :attribute)
       (format nil "~(~a~)(~@[~a~]~@[, ~a~]~:[~;?~])" kind (and name (%message-node-name name))
               (and type (%message-node-name type)) nillable))
      ((:schema-element :schema-attribute)
       (format nil "~(~a~)(~a)" kind (%message-node-name name)))
      (t (%message-unrenderable test)))))

(defun %message-annotation-constant (value)
  "VALUE, one constant of a function assertion — a VALUE-IR XQ::ANNOTATION-IR
   keeps — as text: a string literal and an integer as the XQuery printer
   writes them (the internal record plan-0079 S2 pin holds the two to one text), any other
   constant as the XPath string of its value, and a form that is neither
   named by its head (%MESSAGE-UNRENDERABLE): a message never signals."
  (cond ((and (consp value) (eq (first value) :literal) (stringp (second value)))
         (%message-string-literal (second value)))
        ((and (consp value) (eq (first value) :number) (integerp (second value)))
         (format nil "~d" (second value)))
        ((and (consp value) (eq (first value) :number))
         (handler-case (to-xpath-string (second value))
           (error () (%message-unrenderable value))))
        (t (%message-unrenderable value))))

(defun %message-function-test (test)
  "(:FUNCTION-TEST :WILDCARD) or (:FUNCTION-TEST PARAMS RETURN), each with
   an optional :ANNOTATIONS plist of function assertions, each ((URI .
   LOCAL) VALUE-IR …) as XQ:ANNOTATED-FUNCTION-TEST keeps it, as
   FunctionTest text: `%Q{URI}LOCAL' and its constants
   (%MESSAGE-ANNOTATION-CONSTANT), as the XQuery printer writes them
   (internal record plan-0462; the constants were dropped before)."
  (let* ((wildcard (eq (second test) :wildcard))
         (annotations (getf (if wildcard (cddr test) (cdddr test)) :annotations)))
    (format nil "~{%~a ~}~:[function(~{~a~^, ~}) as ~a~;function(*)~]"
            (loop for ((uri . local) . values) in annotations
                  collect (format nil "Q{~a}~a~@[(~{~a~^, ~})~]" uri local
                                  (mapcar #'%message-annotation-constant values)))
            wildcard
            (and (not wildcard) (mapcar #'%message-type (second test)))
            (and (not wildcard) (%message-type (third test))))))

(defun %message-record-type (item)
  "(:RECORD-TYPE :WILDCARD) or (:RECORD-TYPE (NAME TYPE) …), as the XQuery
   printer writes it: every field's name a string literal and its type."
  (if (eq (second item) :wildcard)
      "record(*)"
      (format nil "record(~{~a~^, ~})"
              (loop for (name type) in (rest item)
                    collect (format nil "~a as ~a" (%message-string-literal name) (%message-type type))))))

(defun %message-jnode-type (item)
  "(:JNODE-TYPE KEY TYPE): jnode(*), jnode(()), or jnode(KEY) with KEY a
   constant — (:KEY string | number | :TRUE | :FALSE) — then `, TYPE' when
   one is written."
  (destructuring-bind (key type) (rest item)
    (format nil "jnode(~a~@[, ~a~])"
            (cond ((eq key :*) "*")
                  ((eq key :root) "()")
                  ((stringp (second key)) (%message-string-literal (second key)))
                  ((eq (second key) :true) "true()")
                  ((eq (second key) :false) "false()")
                  ((integerp (second key)) (format nil "~d" (second key)))
                  (t (to-xpath-string (second key))))
            (and type (%message-type type)))))

(defun fn:|string| (&optional (x (focus-item-required)))
  "fn:string($arg?) => xs:string
   Converts argument to string using XPath semantics. 0-arg form is
   fn:string(.) — the context default lives in the signature
   (focus-item-required raises err:XPDY0002 when the focus is
   absent, F&O 3.1 §2.3); explicit () still arrives as NIL => \"\".
   (Until 2026-08-07 the 0-arg default was the constant \"\" — so
   @name/string() silently yielded \"\"; found via QT3 tail-005.)"
  ;; The parameter is item()? — ONE item, not a sequence — so a
  ;; singleton list is unwrapped here. It arrives as a list because
  ;; the argument convention is :item* (fn:string must not atomize:
  ;; a map, array or function has no typed value, and asking for one
  ;; is FOTY0013 where fn:string owes FOTY0014).
  (let ((item (cond ((null x) nil)
                    ((and (consp x) (null (cdr x))) (car x))
                    ((consp x)
                     (coded-error "err:XPTY0004 — fn:string takes at most one item"))
                    (t x))))
    ;; err:FOTY0014 — "Raised by fn:string if the item is a function
    ;; item" (F&O 3.1 §2.3). THE ONLY DOOR THAT OWES THIS CODE, because
    ;; it is the only one whose parameter is item()?: everywhere else
    ;; the declared parameter is xs:anyAtomicType and the function
    ;; conversion rules atomize first, which is FOTY0013 (see the arms
    ;; at the foot of TO-XPATH-STRING). The comment above has said so
    ;; since this function was written; until 2026-09-13 nothing
    ;; enforced it and `string(map{1:2})' answered the CL printer's
    ;; `#<GENERAL-HASH-TABLE …>'.
    ;;
    ;; An ARRAY is included. Atomization gives an array its own rule
    ;; (XPath 3.1 §2.4.2, members flattened) — the EDITION has to be
    ;; named: citations in src/fn/ resolve to F&O by directory, which
    ;; has no such section, so a bare section number here is a ghost
    ;; and citation-targets fails it. fn:string does not atomize, so
    ;; `string([1,2])' is NOT "1 2" — it is this error. QT3 fn-string-32
    ;; through fn-string-38 are that family.
    (cond ((null item) "")
          ((function-item-p item)
           (error "err:FOTY0014 — ~a has no string value"
                  (function-item-kind item)))
          (t (to-xpath-string item)))))

(defun fn:|concat| (&rest args)
  "fn:concat($arg1, $arg2, ...) => xs:string
   Concatenates two or more xs:anyAtomicType arguments as strings.

   The 4.0 signature (2026-10-12; cited where it is adopted,
   EVAL::+FN-40-SIGNATURES-ADOPTED+): `fn:concat($values as
   xs:anyAtomicType* ... := ())' — any number of arguments, each a
   SEQUENCE whose items all contribute, in order. A 3.1 host never passes
   a sequence here: its signature (xs:anyAtomicType?, arity two or more)
   refuses one at the call door."
  (apply #'cl:concatenate 'string
         (mapcar (lambda (arg)
                   (if (consp arg)
                       (apply #'cl:concatenate 'string (mapcar #'to-xpath-string arg))
                       (to-xpath-string arg)))
                 args)))

(defun fn:|string-join| (strings &optional (separator ""))
  "fn:string-join($arg1 as xs:anyAtomicType*, $arg2 as xs:string) => xs:string
   Joins strings with a separator."
  (let ((items (mapcar #'to-xpath-string (seq:materialize strings))))
    (with-output-to-string (s)
      (loop for (str . rest) on items
            do (write-string str s)
            when rest do (write-string separator s)))))

;; Added 2026-10-04 (numeric-result-types census).
(defun %rounded-number (x)
  "fn:round of X as a CL NUMBER, for a position computation. FN:ROUND keeps
   an xs:decimal a decimal — boxed when whole, since 2026-10-04 — which is
   right at a door and wrong here: FN:SUBSTRING wants the rounded VALUE,
   and fed the box to CL:ROUND, so `substring(\"hello\", 2.6)' (a decimal
   literal) signalled (QT3 fn-substring-3, K-SubstringFunc-5; the
   function-conversion census's fractional-startingLoc cell)."
  (let ((r (fn:|round| x)))
    (if (xn:xpath-decimal-p r) (xn:xpath-decimal-value r) r)))

(defun fn:|substring| (source start &optional length)
  "fn:substring($sourceString, $start, $length?) => xs:string
   XPath spec: returns characters at positions P where
   round(start) <= P < round(start) + round(length).
   Positions are 1-based. Handles NaN, infinity, negative positions
   per spec by intersecting the computed range with [1, string-length+1)."
  ;; No numeric guard here any more. The :NUMERIC convention now
  ;; REFUSES a non-numeric at the conversion boundary
  ;; (eval::coerce-numeric-arg), so a string or boolean can no longer
  ;; reach this defun through the function-call path — and the guard
  ;; that used to stand here caught only STRINGP, which is why
  ;; `substring('a', 1, true())` still reached cl:round and raised a
  ;; raw CL TYPE-ERROR (fuzz ledger, 2026-08-23). One boundary that
  ;; refuses every non-numeric beats N guards that each refuse one
  ;; shape of it.
  (let ((s (to-xpath-string source)))
    (when (or (null s) (string= s "")) (return-from fn:|substring| ""))
    (let* ((slen (cl:length s))
           ;; F&O 3.1 §5.4.3 rounds with FN:ROUND — half toward positive
           ;; infinity, `substring('12345', 2.5)' is "345" — not CL:ROUND,
           ;; which rounds half to EVEN and answered "2345" (SaxonJ-HE
           ;; 13.0 agrees with the spec; found by the Rust tier's
           ;; arbitration, 2026-09-23). FN:ROUND keeps a double a
           ;; double, and SUBSEQ wants an integer: the value is already
           ;; integral, so CL:ROUND after it only changes the type.
           (rs (if (or (xn:nan-p start) (xn:infinite-p start))
                   start
                   (cl:round (%rounded-number start))))
           (rl (when length
                 (if (or (xn:nan-p length) (xn:infinite-p length))
                     length
                     (cl:round (%rounded-number length))))))
      ;; Handle NaN — results in empty string
      (when (or (xn:nan-p rs) (and rl (xn:nan-p rl)))
        (return-from fn:|substring| ""))
      ;; Compute range [from, to) in 1-based positions
      ;; Use xnum+ for from+length to get NaN for -INF + INF
      (let* ((from rs)
             (to (if rl (tm:+ rs rl) (1+ slen)))
             ;; Handle NaN/Inf in to
             (to (cond ((xn:nan-p to) (return-from fn:|substring| ""))
                        ((eq to xn:+positive-infinity+) (1+ slen))
                        ((eq to xn:+negative-infinity+) 0)
                        (t to)))
             ;; Intersect with [1, slen+1)
             (actual-from (max 1 (if (eq from xn:+negative-infinity+) 1 from)))
             (actual-to (min (1+ slen) to)))
        (if (>= actual-from actual-to)
            ""
            (cl:subseq s (1- actual-from) (1- actual-to)))))))

(defun xpath-string-length (s)
  "String length of S. Pure — no context dependency."
  (cl:length (to-xpath-string s)))

(defun fn:|string-length| (&optional (s (focus-atomizable-default "string-length")))
  "fn:string-length($arg?) => xs:integer
   0-arg form uses string value of context item. The context default
   is in the signature (focus-item-required raises err:XPDY0002 when
   the focus is absent); explicit () still arrives as NIL → 0. Under 4.0
   a map, array or function item as that context value is FOTY0014
   (spec:fn-40#func-string-length “fn:string-length”, the tracked Error
   Conditions; FOCUS-ATOMIZABLE-DEFAULT, internal record plan-0429; XPTY0004 under the
   draft before, internal record plan-0192).
   Under 3.1 it is fn:string's FOTY0014 (spec:fn-31#func-string-length
   “fn:string-length”: `equivalent to calling
   fn:string-length(fn:string(.))'; internal record plan-0202)."
  (xpath-string-length s))

(defun xpath-normalize-space (s)
  "Normalize whitespace in S. Pure — no context dependency."
  (if (null s)
      ""
      (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return)
                                   (to-xpath-string s))))
        (with-output-to-string (out)
          (loop with prev-space = nil
                for c across trimmed
                if (member c '(#\Space #\Tab #\Newline #\Return))
                  do (unless prev-space
                       (write-char #\Space out)
                       (setf prev-space t))
                else
                  do (write-char c out)
                     (setf prev-space nil))))))

(defun fn:|normalize-space| (&optional (s (focus-atomizable-default "normalize-space")))
  "fn:normalize-space($arg?) => xs:string
   0-arg form uses string value of context item. The context default
   is in the signature (focus-item-required raises err:XPDY0002 when
   the focus is absent); explicit () still arrives as NIL → \"\". Under
   4.0 a map, array or function item as that context value is FOTY0014
   (spec:fn-40#func-normalize-space “fn:normalize-space”, the tracked Error
   Conditions; FOCUS-ATOMIZABLE-DEFAULT, internal record plan-0429; XPTY0004 under the
   draft before, internal record plan-0192).
   Under 3.1 it is fn:string's FOTY0014 (spec:fn-31#func-normalize-space
   “fn:normalize-space”: the string value `calculated using fn:string';
   internal record plan-0202)."
  (xpath-normalize-space s))

(defun fn:|upper-case| (s)
  "fn:upper-case($arg as xs:string?) => xs:string.
   Delegates to the text-layer abstraction, which handles Unicode
   case-mapping with variable-length expansion (ß→SS, ﬓ→ՄՆ, Greek
   titlecase with iota subscript, etc.). The previous direct call
   to `string-upcase` could not express expansion at the char layer."
  (if s (text:to-upper-case s) ""))

(defun fn:|lower-case| (s)
  "fn:lower-case($arg as xs:string?) => xs:string. Text-layer impl
   handles Unicode expansion + Σ-final positional rule."
  (if s (text:to-lower-case s) ""))

(defun %codepoint-search (sub s)
  "The first position of SUB in S under the Unicode codepoint collation
   (F&O 3.1 §5.3.2, The Unicode Codepoint Collation: a match is equality of codepoints at every
   position — CHAR=, as SEARCH's EQL on characters), or NIL.

   TYPED on two character strings, the strings every XPath string value is:
   CL:SEARCH over undeclared sequences reads each character through the
   generic array path and compares with EQL, and was two thirds of XT-Speedo
   xmark-q14-4's transform (`contains(description, \"gold\")' over each
   item's text; internal record plan-0685 R1: 0.318x A/B). Any other pair goes to SEARCH."
  (if (and (typep sub '(simple-array character (*)))
           (typep s '(simple-array character (*))))
      (let ((m (length sub)) (n (length s)))
        (declare (fixnum m n) (type (simple-array character (*)) sub s))
        (if (zerop m)
            0
            (let ((first (schar sub 0)))
              (loop for i of-type fixnum from 0 to (- n m)
                    when (and (char= (schar s i) first)
                              (loop for j of-type fixnum from 1 below m
                                    always (char= (schar s (+ i j)) (schar sub j))))
                      return i))))
      (search sub s)))

(defun fn:|contains| (s sub &optional collation)
  "fn:contains($arg1 as xs:string?, $arg2 as xs:string?, $collation?) => xs:boolean"
  (let ((s (to-xpath-string s)) (sub (to-xpath-string sub))
        (strength (cl-xml-vocabularies/collation:effective-collation-strength collation)))
    (xt:xpath-bool
      (if strength
          (cl-xml-vocabularies/collation:collation-contains s sub :strength strength)
          (not (null (%codepoint-search sub s)))))))

(defun fn:|starts-with| (s prefix &optional collation)
  "fn:starts-with($arg1 as xs:string?, $arg2 as xs:string?, $collation?) => xs:boolean"
  (let ((s (to-xpath-string s)) (p (to-xpath-string prefix))
        (strength (cl-xml-vocabularies/collation:effective-collation-strength collation)))
    (xt:xpath-bool
      (if strength
          (cl-xml-vocabularies/collation:collation-starts-with s p :strength strength)
          (and (>= (length s) (length p))
               (string= s p :end1 (length p)))))))

(defun fn:|ends-with| (s suffix &optional collation)
  "fn:ends-with($arg1 as xs:string?, $arg2 as xs:string?, $collation?) => xs:boolean"
  (let ((s (to-xpath-string s)) (x (to-xpath-string suffix))
        (strength (cl-xml-vocabularies/collation:effective-collation-strength collation)))
    (xt:xpath-bool
      (if strength
          (cl-xml-vocabularies/collation:collation-ends-with s x :strength strength)
          (and (>= (length s) (length x))
               (string= s x :start1 (- (length s) (length x))))))))

(defun fn:|substring-before| (s sub &optional collation)
  "fn:substring-before($arg1 as xs:string?, $arg2 as xs:string?, $collation?) => xs:string"
  (let ((s (to-xpath-string s)) (sub (to-xpath-string sub))
        (strength (cl-xml-vocabularies/collation:effective-collation-strength collation)))
    (if strength
        (cl-xml-vocabularies/collation:collation-substring-before s sub :strength strength)
        (let ((pos (%codepoint-search sub s)))
          (if pos (subseq s 0 pos) "")))))

(defun fn:|substring-after| (s sub &optional collation)
  "fn:substring-after($arg1 as xs:string?, $arg2 as xs:string?, $collation?) => xs:string"
  (let ((s (to-xpath-string s)) (sub (to-xpath-string sub))
        (strength (cl-xml-vocabularies/collation:effective-collation-strength collation)))
    (if strength
        (cl-xml-vocabularies/collation:collation-substring-after s sub :strength strength)
        (let ((pos (%codepoint-search sub s)))
          (if pos (subseq s (+ pos (length sub))) "")))))

(defun fn:|translate| (s map-from map-to)
  "fn:translate($arg, $mapString, $transString) => xs:string"
  (with-output-to-string (out)
    (loop for c across (or s "")
          for pos = (position c map-from)
          do (cond
               ((null pos) (write-char c out))
               ((< pos (length map-to)) (write-char (char map-to pos) out))
               ;; else: character deleted (in map-from but no corresponding map-to)
               ))))

(defun fn:|encode-for-uri| (s)
  "fn:encode-for-uri($uri-part as xs:string?) => xs:string
   Percent-encodes a string for use in a URI."
  (if (null s)
      ""
      (with-output-to-string (out)
        (loop for c across s
              if (or (and (alphanumericp c) (< (char-code c) 128))
                     (find c "-._~"))
                do (write-char c out)
              else
                do (loop for byte across
                         (sb-ext:string-to-octets (string c) :external-format :utf-8)
                         do (format out "%~2,'0X" byte))))))

(defun fn:|iri-to-uri| (s)
  "fn:iri-to-uri($iri as xs:string?) => xs:string (F&O 3.1 §6.3).

   Lighter touch than encode-for-uri: pass through any character that's
   legal in a URI (the whole gen-delims / sub-delims / unreserved set
   plus `%` for already-encoded sequences). Percent-encode everything
   else via UTF-8. Designed for 'take an IRI, emit a URI' — the common
   case where non-ASCII host/path parts need encoding but reserved
   URI delimiters should be left alone."
  (if (null s)
      ""
      (with-output-to-string (out)
        (loop for c across s
              if (iri-to-uri-safe-char-p c)
                do (write-char c out)
              else
                do (loop for byte across
                         (sb-ext:string-to-octets (string c)
                                                  :external-format :utf-8)
                         do (format out "%~2,'0X" byte))))))

(defparameter *iri-to-uri-safe-punctuation* "-_.!~*'()#$%&+,/:;=?@[]"
  "The non-alphanumeric ASCII characters fn:iri-to-uri leaves alone.

   Spelled out because the spec spells it out. F&O 3.1 §6.3 gives a closed
   list, and the nine printable ASCII characters it OMITS are the
   whole point of the function: \" < > \\ ^ ` { | } are legal in an
   IRI and illegal in a URI, so they are exactly what must be
   escaped on the way across.

   Reading the rule as `printable ASCII` instead — off by precisely
   those nine — is why K2-IRIToURIfunc-9 passed them through
   unescaped where it expected %22 %3C %3E %5C %5E %60 %7B %7C %7D.")

(defun iri-to-uri-safe-char-p (c)
  "Characters fn:iri-to-uri leaves unencoded, per F&O 3.1 §6.3: ASCII
   alphanumerics plus *IRI-TO-URI-SAFE-PUNCTUATION*. Everything else
   is percent-encoded — including U+007F (DEL), which is printable
   by no useful definition, and everything from U+0080 up."
  (let ((code (char-code c)))
    (and (< code #x80)
         (or (and (alphanumericp c) (< code 128))
             (find c *iri-to-uri-safe-punctuation*))
         t)))

(defun fn:|escape-html-uri| (s)
  "fn:escape-html-uri($uri as xs:string?) => xs:string (F&O 3.1 §6.4).

   The lightest encoding: leave every ASCII printable character in
   place (including space, reserved punctuation, and the `%` sign —
   even unencoded bytes pass through unchanged). Only non-ASCII
   characters (U+0080 and above) and C0 control characters are
   percent-encoded via UTF-8. Intended for URIs embedded in HTML4
   attribute values where any ASCII char is already legal."
  (if (null s)
      ""
      (with-output-to-string (out)
        (loop for c across s
              if (and (>= (char-code c) #x20) (<= (char-code c) #x7E))
                do (write-char c out)
              else
                do (loop for byte across
                         (sb-ext:string-to-octets (string c)
                                                  :external-format :utf-8)
                         do (format out "%~2,'0X" byte))))))

(defun fn:|contains-token| (input token &optional collation)
  "fn:contains-token($input as xs:string*, $token as xs:string,
   $collation?) => xs:boolean — F&O §5.5.1: true iff any input
   string, tokenized on whitespace, contains a token equal to the
   whitespace-trimmed $token under the collation. A trimmed token
   of zero length never matches."
  (let* ((tok (string-trim '(#\Space #\Tab #\Newline #\Return)
                           (to-xpath-string token)))
         (strength (cl-xml-vocabularies/collation:effective-collation-strength
                     collation))
         (inputs (cond ((null input) nil)
                       ((consp input) input)
                       (t (list input)))))
    (if (and (plusp (length tok))
             (some (lambda (s)
                     (member tok (%tokenize-whitespace (to-xpath-string s))
                             :test (lambda (a b)
                                     (if strength
                                         (zerop (cl-xml-vocabularies/collation:collation-compare
                                                  a b :strength strength))
                                         (string= a b)))))
                   inputs))
        :true :false)))
