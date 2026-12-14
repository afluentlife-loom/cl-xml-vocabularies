;;;; fn40-element-map.lisp — spec:fn-40#xml-to-json-mappings “Converting elements to maps” Conversion of XML to maps:
;;;; fn:element-to-map-plan, fn:element-to-map and fn:map-to-element.
;;;;
;;;; WHICH DRAFT. specs/functions-and-operators-40.xml, the QT4 CG Editor's
;;;; Draft of 28 October 2026 (internal record of 2026-11-15: escape-names, the closed plan
;;;; records, and fn:map-to-element's key roles and candidate layouts,
;;;; which the draft of 15 September 2026 did not have). The QT4 corpus
;;;; read beside it is commit 69636709 (2026-11-13); where the two disagree
;;;; the function's docstring says which was followed.
;;;;
;;;; WHY THIS FILE IS IN src/eval AND NOT src/fn. The conversion needs the
;;;; engine's ONE cast pipeline (CAST-VALUE) for the types a plan
;;;; prescribes, and that pipeline is defined here, after the fn module
;;;; loads. The functions are still symbols of the F&O namespace package
;;;; and are found, gated and versioned exactly as the others are.
;;;;
;;;; THE SHAPE. A conversion plan is read ONCE into a table of entries
;;;; (%E2M-PLAN); an element's entry is chosen by spec:fn-40#id-selecting-element-layout “Selecting an element layout”
;;;; (%E2M-ELEMENT-VALUE); an entry inferred from instances by
;;;; spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan” @overview (%E2M-INFERRED-ENTRY) serves both fn:element-to-map-plan and
;;;; the planless element; a schema-validated element's entry is read
;;;; from its type by spec:fn-40#id-schema-based-conversion “Schema-based conversion” @overview (%E2M-SCHEMA-ENTRY). Each of the ten
;;;; layouts of spec:fn-40#id-element-layouts “Element Layouts” @overview is one function. fn:map-to-element is the
;;;; inverse by spec:fn-40#id-converting-maps-to-elements “Converting maps to elements” @overview, written onto a piece builder.

(in-package #:cl-xml-vocabularies/eval)

(defparameter +e2m-option-names+
  '("plan" "attribute-marker" "content-key" "name-format" "escape-names" "liberal")
  "The options spec:fn-40#func-element-to-map “fn:element-to-map” describes for fn:element-to-map, and
   which fn:map-to-element takes too: `The entries that may appear in the
   $options map are the same as for element-to-map'.")

(defparameter +e2m-layouts+
  '("empty" "empty-plus" "simple" "simple-plus" "list" "list-plus"
    "record" "sequence" "mixed" "xml" "error" "deep-skip")
  "The layout enumeration of fn:element-conversion-plan-record
   (spec:fn-40#element-conversion-plan-record “Record fn:element-conversion-plan-record”).")

(defparameter +e2m-content-types+ '("integer" "decimal" "double" "boolean" "string")
  "The type enumeration of fn:element-conversion-plan-record; an
   attribute's record adds `skip' (spec:fn-40#attribute-conversion-plan-record “Record fn:attribute-conversion-plan-record”).")

(defparameter +e2m-name-formats+ '("default" "eqname" "local" "lexical")
  "The values of the name-format option (spec:fn-40#element-and-attribute-names “Element and Attribute Names”).")

(defparameter +e2m-xsi-namespace+ "http://www.w3.org/2001/XMLSchema-instance")
(defparameter +e2m-xml-namespace+ "http://www.w3.org/XML/1998/namespace")

(defstruct (e2m-options (:conc-name e2m-))
  "A call's options, read once: PLAN a table from a plan key to its
   entry — a plist of :LAYOUT, :CHILD and :TYPE."
  (plan (make-hash-table :test #'equal))
  (attribute-marker "@")
  (content-key "#content")
  (name-format "default")
  ;; spec:fn-40#func-element-to-map “fn:element-to-map”: `Determines
  ;; whether escape sequences in the local names of elements and attributes
  ;; are decoded' (%E2M-DECODED-NAME; fn:map-to-element encodes,
  ;; %M2E-ESCAPED-KEY)
  (escape-names nil)
  (liberal nil)
  ;; how many prefixes this fn:map-to-element call has synthesized:
  ;; `Namespace prefixes are always synthesized' (spec:fn-40#id-converting-maps-to-elements “Converting maps to elements”)
  (prefix-count 0))

(define-condition e2m-layout-failure (error) ()
  (:documentation
   "A layout `cannot be used' for an element (spec:fn-40#id-element-layouts “Element Layouts”): raised by a
    layout function, answered by %E2M-ELEMENT-VALUE with the fallback
    layout or err:FOJS0008."))

;;; ------------------------------------------------------------------
;;; Names and plan keys
;;; ------------------------------------------------------------------

(defun %e2m-eqname-parts (text)
  "TEXT read as a plan's name — `local-name' or `Q{uri}local-name'
   (spec:fn-40#id-conversion-plan-structure “Structure of the conversion plan”) — as (values URI LOCAL), or NIL when it is neither."
  (if (and (>= (length text) 2) (string= "Q{" text :end2 2))
      (let ((close (position #\} text)))
        (and close
             (xname:ncname-p (subseq text (1+ close)))
             (values (subseq text 2 close) (subseq text (1+ close)))))
      (and (xname:ncname-p text) (values "" text))))

(defun %e2m-eqname (uri local)
  "`Q{uri}local' for a name in a namespace, the local name alone for one
   in none: the form of a plan key, and of the eqname name-format."
  (if (plusp (length uri)) (format nil "Q{~a}~a" uri local) local))

(defun %e2m-node-uri (node)
  (or (nav:namespace-uri node) ""))

(defun %e2m-node-key (node)
  "NODE's name as a plan writes it."
  (%e2m-eqname (%e2m-node-uri node) (nav:local-name node)))

(defun %e2m-lexical-name (node)
  "NODE's name `in the form produced by the fn:name function'."
  (cl-xml-vocabularies/fn::to-xpath-string (fn-ns:|name| node)))

(defun %e2m-escape-code (text start)
  "(values CODE END) when TEXT has, at START, `_x, four or six hexadecimal
   digits, and _' (spec:fn-40#element-and-attribute-names “Element and
   Attribute Names”), END the index after its closing `_'; NIL otherwise."
  (flet ((digits-then-underscore (n)
           (let ((close (+ start 2 n)))
             (and (< close (length text))
                  (char= (char text close) #\_)
                  (loop for i from (+ start 2) below close
                        always (digit-char-p (char text i) 16))
                  (values (parse-integer text :start (+ start 2) :end close :radix 16)
                          (1+ close))))))
    (and (< (1+ start) (length text))
         (char= (char text start) #\_)
         (char= (char text (1+ start)) #\x)
         (multiple-value-bind (code end) (digits-then-underscore 4)
           (if code
               (values code end)
               (digits-then-underscore 6))))))

(defun %e2m-decoded-local (local)
  "LOCAL, the local part of a name, decoded: `When names are decoded, each
   sequence of _x, four or six hexadecimal digits, and _ is replaced by the
   character with the given codepoint, and the name _x_ is replaced by the
   empty string' (spec:fn-40#element-and-attribute-names “Element and
   Attribute Names”). The character is made by fn:codepoints-to-string, the
   engine's one judgment of a valid XML character: `A dynamic error
   [err:FOCH0001] occurs if the escape-names option is true and a decoded
   escape sequence represents a codepoint that is not a valid XML
   character' (spec:fn-40#func-element-to-map “fn:element-to-map”)."
  (if (string= local "_x_")
      ""
      (with-output-to-string (out)
        (loop with i = 0
              while (< i (length local))
              do (multiple-value-bind (code end) (%e2m-escape-code local i)
                   (cond (code
                          (write-string (fn-ns:|codepoints-to-string| (list code)) out)
                          (setf i end))
                         (t (write-char (char local i) out)
                            (incf i))))))))

(defun %e2m-decoded-name (name options)
  "NAME — a local name, or a lexical QName whose prefix is kept — with its
   local part decoded when the escape-names option is true, and unchanged
   otherwise: `false Names are output unchanged. true Escape sequences in
   local names are decoded.' (spec:fn-40#func-element-to-map
   “fn:element-to-map”). The one place fn:element-to-map decodes a name."
  (if (e2m-escape-names options)
      (let ((colon (position #\: name)))
        (if colon
            (concatenate 'string (subseq name 0 (1+ colon))
                         (%e2m-decoded-local (subseq name (1+ colon))))
            (%e2m-decoded-local name)))
      name))

(defun %e2m-element-name (element parent-uri options)
  "ELEMENT's key in the output (spec:fn-40#element-and-attribute-names “Element and Attribute Names”). PARENT-URI is the
   namespace of the element it is converted under, NIL for the top-level
   element. Under the default format an element in its parent's namespace
   is its local name; any other is `Q{uri}local', and — as
   spec:fn-40#func-element-to-map “fn:element-to-map”'s option table has it — `\"Q{}local\" if in no namespace'; the top-level
   element in no namespace is its local name."
  (let ((uri (%e2m-node-uri element))
        (local (%e2m-decoded-name (nav:local-name element) options))
        (format (e2m-name-format options)))
    (cond ((string= format "local") local)
          ((string= format "lexical") (%e2m-decoded-name (%e2m-lexical-name element) options))
          ((string= format "eqname") (%e2m-eqname uri local))
          ((null parent-uri) (%e2m-eqname uri local))
          ((string= uri parent-uri) local)
          (t (format nil "Q{~a}~a" uri local)))))

(defun %e2m-attribute-name (attribute options)
  "ATTRIBUTE's key in the output, without the marker (spec:fn-40#element-and-attribute-names “Element and Attribute Names”):
   `attributes in the xml namespace … are output using a lexical QName,
   with the prefix xml' whatever the format."
  (let ((uri (%e2m-node-uri attribute))
        (local (%e2m-decoded-name (nav:local-name attribute) options))
        (format (e2m-name-format options)))
    (cond ((string= uri +e2m-xml-namespace+) (concatenate 'string "xml:" local))
          ((string= format "local") local)
          ((string= format "lexical") (%e2m-decoded-name (%e2m-lexical-name attribute) options))
          (t (%e2m-eqname uri local)))))

;;; ------------------------------------------------------------------
;;; The options and the plan
;;; ------------------------------------------------------------------

(defun %e2m-plan-error (function control &rest arguments)
  "`Any error in the conversion plan … is treated as a type error
   [err:XPTY0004]' (spec:fn-40#func-element-to-map “fn:element-to-map”)."
  (coded-error "err:XPTY0004 — ~a: ~?" function control arguments))

(defun %e2m-record-field (record field allowed function key)
  "The string FIELD of the plan record RECORD, NIL when it is absent or
   empty; err:XPTY0004 when it is not a string, or not one of ALLOWED
   when ALLOWED is given."
  (let* ((v (cl-xml-vocabularies/fn::%option-value record field))
         (text (xt:unwrap v)))
    (cond ((null v) nil)
          ((not (stringp text))
           (%e2m-plan-error function "the ~a of plan entry ~s is not a string: ~s" field key v))
          ((and allowed (not (member text allowed :test #'string=)))
           (%e2m-plan-error function "the ~a of plan entry ~s is ~s, not one of ~{~a~^, ~}"
                            field key text allowed))
          (t text))))

(defun %e2m-closed-record (record fields function key)
  "Refuse, err:XPTY0004, a plan record RECORD with an entry outside FIELDS:
   spec:fn-40#id-conversion-plan-structure “Structure of the conversion
   plan”, `If the key starts with @, the corresponding value must be of type
   fn:attribute-conversion-plan-record; otherwise, it must be of type
   fn:element-conversion-plan-record', two records whose fields are named
   and none other (spec:fn-40#element-conversion-plan-record “Record
   fn:element-conversion-plan-record”, spec:fn-40#attribute-conversion-plan-record
   “Record fn:attribute-conversion-plan-record”); `A plan that does not
   conform to these rules is in error [err:XPTY0004]'. QT4
   element-to-map-106, -595, -596, map-to-element-158. Until internal record of 2026-11-15 an
   extra entry was ignored."
  (xm:do-map (k value record)
    (declare (ignore value))
    (let ((field (xt:unwrap k)))
      (unless (and (stringp field) (member field fields :test #'string=))
        (%e2m-plan-error function "plan entry ~s has the entry ~s, which its record ~
                                   does not have (~{~a~^, ~})" key field fields)))))

(defun %e2m-element-entry (record function key)
  "The entry of an fn:element-conversion-plan-record (spec:fn-40#id-conversion-plan-structure “Structure of the conversion plan”):
   `The layout entry is always non-empty'; `The child entry is non-empty if
   and only if the value of layout is list or list-plus. It represents an
   element name'; `The type entry is empty unless the layout is simple or
   simple-plus'; no entry but these three (%E2M-CLOSED-RECORD).

   Until internal record of 2026-11-15 a list entry without a child was accepted (`CORPUS OVER
   DRAFT': QT4 element-to-map-420a and map-to-element-155 then expected the
   layout's own failure); the corpus has since followed the draft and
   expects err:XPTY0004 of both."
  (%e2m-closed-record record '("layout" "child" "type") function key)
  (let ((layout (%e2m-record-field record "layout" +e2m-layouts+ function key))
        (child (%e2m-record-field record "child" nil function key))
        (type (%e2m-record-field record "type" +e2m-content-types+ function key)))
    (unless layout
      (%e2m-plan-error function "plan entry ~s has no layout" key))
    (when child
      (unless (%e2m-eqname-parts child)
        (%e2m-plan-error function "the child ~s of plan entry ~s is not an element name" child key)))
    (unless (eq (and child t) (and (member layout '("list" "list-plus") :test #'string=) t))
      (%e2m-plan-error function "plan entry ~s ~:[gives no child to~;gives a child to~] the layout ~a"
                       key child layout))
    (when (and type (not (member layout '("simple" "simple-plus") :test #'string=)))
      (%e2m-plan-error function "plan entry ~s gives a type to the layout ~a" key layout))
    (list :layout layout :child child :type type)))

(defun %e2m-plan-entry (key record function)
  "(values CANONICAL-KEY ENTRY) for one entry of a plan, or NIL for a key
   that is in none of the five forms of spec:fn-40#id-conversion-plan-structure “Structure of the conversion plan”: `Any entries whose
   keys are not in this format will be ignored.'"
  (flet ((record ()
           (if (xm:xdm-map-p record)
               record
               (%e2m-plan-error function "plan entry ~s is not a map: ~s" key record))))
    (cond ((not (stringp key)) nil)
          ((string= key "*") (values "*" (%e2m-element-entry (record) function key)))
          ((and (plusp (length key)) (char= (char key 0) #\@))
           (multiple-value-bind (uri local) (%e2m-eqname-parts (subseq key 1))
             (and local
                  (progn
                    (%e2m-closed-record (record) '("type") function key)
                    (values (concatenate 'string "@" (%e2m-eqname uri local))
                            (list :type (%e2m-record-field
                                         (record) "type" (cons "skip" +e2m-content-types+)
                                         function key)))))))
          (t (multiple-value-bind (uri local) (%e2m-eqname-parts key)
               (and local
                    (values (%e2m-eqname uri local)
                            (%e2m-element-entry (record) function key))))))))

(defun %e2m-plan (plan function)
  "The table of the plan option's value PLAN."
  (let ((table (make-hash-table :test #'equal)))
    (when plan
      (unless (xm:xdm-map-p plan)
        (%e2m-plan-error function "the plan is not a map: ~s" plan))
      (xm:do-map (key value plan)
        (multiple-value-bind (canonical entry)
            (%e2m-plan-entry (xt:unwrap key)
                             (if (and (consp value) (null (cdr value))) (car value) value)
                             function)
          (when canonical (setf (gethash canonical table) entry)))))
    table))

(defun %e2m-string-option (options name default allowed function)
  "fn:element-to-map's xs:string option NAME (spec:fn-40#func-element-to-map “14.6.14
   fn:element-to-map”: attribute-marker, content-key, name-format, each `Type: xs:string'),
   converted by the converter every option shares (FN::%OPTION-STRING): a node atomized, an
   array its members, () XPTY0004, a map FOTY0013; DEFAULT when the map does not give it. A
   string outside ALLOWED is XPTY0004, as before. Until 2026-12-06 a node or an array was
   XPTY0004 and () the default (internal record of 2026-12-06)."
  (let ((text (or (cl-xml-vocabularies/fn::%option-string options name function) default)))
    (when (and allowed (not (member text allowed :test #'string=)))
      (coded-error "err:XPTY0004 — ~a: the option ~a is ~s, not one of ~{~a~^, ~}"
                   function name text allowed))
    text))

(defun %e2m-boolean-option (options name function)
  "fn:element-to-map's xs:boolean option NAME (escape-names, liberal; spec:fn-40#func-element-to-map
   “14.6.14 fn:element-to-map”, `Default: false'), converted by the converter every option
   shares (FN::%OPTION-BOOLEAN). Until 2026-12-06 only the items true() and false() were
   taken: an xs:untypedAtomic, a node or an array was XPTY0004, () false (internal record of 2026-12-06)."
  (cl-xml-vocabularies/fn::%option-boolean options name function nil))

(defun %e2m-options (options function)
  "FUNCTION's $options argument as an E2M-OPTIONS: `The option parameter
   conventions apply' (spec:fn-40#func-element-to-map “fn:element-to-map”)."
  (let ((given (if (and (consp options) (null (cdr options))) (car options) options)))
    (when (and given (not (xm:xdm-map-p given)))
      (coded-error "err:XPTY0004 — ~a: the options are not a map: ~s" function given)))
  (let ((map (cl-xml-vocabularies/fn::%options-map options +e2m-option-names+ function)))
    (make-e2m-options
     :plan (%e2m-plan (cl-xml-vocabularies/fn::%option-value map "plan") function)
     :attribute-marker (%e2m-string-option map "attribute-marker" "@" nil function)
     :content-key (%e2m-string-option map "content-key" "#content" nil function)
     :name-format (%e2m-string-option map "name-format" "default" +e2m-name-formats+ function)
     :escape-names (%e2m-boolean-option map "escape-names" function)
     :liberal (%e2m-boolean-option map "liberal" function))))

;;; ------------------------------------------------------------------
;;; spec:fn-40#id-inferring-data-type “Inferring a data type”
;;; ------------------------------------------------------------------

(defun %e2m-whitespace-p (text)
  (every (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) text))

(defun %e2m-digits-end (text start)
  "The index after the run of ASCII digits of TEXT at START."
  (or (position-if-not (lambda (c) (char<= #\0 c #\9)) text :start start)
      (length text)))

(defun %e2m-exponent-end (text start)
  "The index after an exponent of TEXT at START, START when there is
   none, NIL when an `e' is followed by no digits."
  (if (and (< start (length text)) (char-equal (char text start) #\e))
      (let* ((signed (if (and (< (1+ start) (length text)) (find (char text (1+ start)) "+-"))
                         (+ start 2)
                         (1+ start)))
             (end (%e2m-digits-end text signed)))
        (and (> end signed) end))
      start))

(defun %e2m-numeric-kind (text)
  "How the string TEXT reads as a finite number, `after trimming leading
   and trailing whitespace' (spec:fn-40#id-inferring-data-type “Inferring a data type”): :INTEGER when it `is in
   the lexical space of xs:integer', :LEADING-ZERO for an integer that
   `starts with a leading zero followed by another digit' (read after a
   sign), :DECIMAL for the lexical space of xs:decimal, :DOUBLE for any
   other string castable as xs:double that is not `positive infinity,
   negative infinity, or NaN'; NIL otherwise."
  (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return) text))
         (start (if (and (plusp (length s)) (find (char s 0) "+-")) 1 0))
         (int-end (%e2m-digits-end s start))
         (point (and (< int-end (length s)) (char= (char s int-end) #\.)))
         (frac-end (if point (%e2m-digits-end s (1+ int-end)) int-end))
         (digits (- (+ (- int-end start) frac-end) (if point (1+ int-end) int-end)))
         (end (and (plusp digits) (%e2m-exponent-end s frac-end))))
    (cond ((or (null end) (< end (length s))) nil)
          ((> end frac-end) :double)
          (point :decimal)
          ((and (> (- int-end start) 1) (char= (char s start) #\0)) :leading-zero)
          (t :integer))))

(defun %e2m-infer-type (strings)
  "The type spec:fn-40#id-inferring-data-type “Inferring a data type” selects for the set STRINGS — integer,
   decimal, double or boolean — or NIL for string, which `is the default,
   and can be omitted'."
  (let ((kinds (mapcar #'%e2m-numeric-kind strings)))
    (cond ((null strings) nil)
          ((notany #'null kinds)
           (cond ((member :double kinds) "double")
                 ((member :decimal kinds) "decimal")
                 ((member :leading-zero kinds) nil)
                 (t "integer")))
          ((every (lambda (s)
                    (member (string-trim '(#\Space #\Tab #\Newline #\Return) s)
                            '("0" "1" "false" "true") :test #'string=))
                  strings)
           "boolean")
          (t nil))))

;;; ------------------------------------------------------------------
;;; spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan” @section
;;; ------------------------------------------------------------------

(defun %e2m-plain-attributes (element)
  "ELEMENT's attributes but those spec:fn-40#id-xsi-attributes “Attributes in the xsi namespace” sets aside: `all
   attributes in the xsi namespace are ignored'."
  (remove-if (lambda (a) (string= (%e2m-node-uri a) +e2m-xsi-namespace+))
             (nav:axis-attribute element)))

(defun %e2m-children-of-type (element type)
  (remove-if-not (lambda (c) (eq (nav:node-type c) type)) (nav:child-nodes element)))

(defun %e2m-text-p (element &key significant)
  "Has ELEMENT a text node child — with SIGNIFICANT, one that is not
   whitespace only?"
  (some (lambda (c) (not (and significant (%e2m-whitespace-p (nav:string-value c)))))
        (%e2m-children-of-type element :text)))

(defun %e2m-inferred-structure (elements plus)
  "The entry of spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan” for ELEMENTS, like-named elements none of
   which has a text child that is not whitespace: a list layout `if all
   child elements have the same name, and at least one element has
   multiple child elements'; record when `the child elements are uniquely
   named among their siblings'; `Otherwise, sequence'."
  (let* ((names (mapcar (lambda (e) (mapcar #'%e2m-node-key (%e2m-children-of-type e :element)))
                        elements))
         (all (apply #'append names)))
    (cond ((and (every (lambda (n) (string= n (first all))) all)
                (some #'cdr names))
           (list :layout (if plus "list-plus" "list") :child (first all) :type nil))
          ((every (lambda (n) (= (length n) (length (remove-duplicates n :test #'string=)))) names)
           (list :layout "record" :child nil :type nil))
          (t (list :layout "sequence" :child nil :type nil)))))

(defun %e2m-inferred-entry (elements)
  "The plan entry spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan” selects for ELEMENTS, the elements of
   one name — one element alone when an element has no other source of a
   layout (spec:fn-40#id-selecting-element-layout “Selecting an element layout”: `Only the element E itself is considered, not
   its descendants'). spec:fn-40#id-xsi-attributes “Attributes in the xsi namespace”: `elements having the attribute
   xsi:nil=\"true\" are ignored. If all elements with a given name have
   this attribute, allocate the layout mixed.'"
  (let* ((elements (remove-if #'nav:node-xsi-nil-p elements))
         (plus (some #'%e2m-plain-attributes elements)))
    (cond ((null elements) (list :layout "mixed" :child nil :type nil))
          ((notany (lambda (e) (or (%e2m-children-of-type e :element) (%e2m-text-p e))) elements)
           (list :layout (if plus "empty-plus" "empty") :child nil :type nil))
          ((notany (lambda (e) (%e2m-children-of-type e :element)) elements)
           (list :layout (if plus "simple-plus" "simple") :child nil
                 :type (%e2m-infer-type (mapcar #'nav:string-value elements))))
          ((some (lambda (e) (%e2m-text-p e :significant t)) elements)
           (list :layout "mixed" :child nil :type nil))
          (t (%e2m-inferred-structure elements plus)))))

(defun %e2m-each-element (node visit)
  "VISIT each element of `descendant-or-self::*' of NODE, in document
   order."
  (when (eq (nav:node-type node) :element) (funcall visit node))
  (dolist (child (nav:child-nodes node))
    (when (eq (nav:node-type child) :element) (%e2m-each-element child visit))))

(defun %e2m-grouped (nodes key)
  "NODES grouped by KEY, as a list of (KEY-VALUE . NODES), groups in order
   of first appearance and each group in the order given."
  (let ((table (make-hash-table :test #'equal)) (order '()))
    (dolist (node nodes)
      (let ((k (funcall key node)))
        (unless (nth-value 1 (gethash k table)) (push k order))
        (push node (gethash k table))))
    (mapcar (lambda (k) (cons k (reverse (gethash k table)))) (nreverse order))))

(defun fn-ns:|element-to-map-plan| (input)
  "fn:element-to-map-plan($input as (document-node() | element())*)
   as map(xs:string, (fn:element-conversion-plan-record |
   fn:attribute-conversion-plan-record))  (spec:fn-40#func-element-to-map-plan “fn:element-to-map-plan”)

   One entry for each element name in the trees of $input, by the rules of
   spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan” (%E2M-INFERRED-ENTRY), as the record the draft's
   examples print — layout, child and type, the absent ones empty — and
   one for each attribute name whose strings infer a type other than
   string: `the entry \"type\": \"string\" is the default and may be
   omitted', and the corpus (QT4 element-to-map-plan-012) omits the whole
   entry. Attributes in the xsi namespace have no entry (
   spec:fn-40#id-xsi-attributes “Attributes in the xsi namespace”)."
  (let ((nodes (if (listp input) input (list input)))
        (elements '()))
    (dolist (node nodes)
      (unless (and (nav:node-p node) (member (nav:node-type node) '(:document :element)))
        (coded-error "err:XPTY0004 — fn:element-to-map-plan: not a document or element node: ~s" node))
      (%e2m-each-element node (lambda (e) (push e elements))))
    (setf elements (nreverse elements))
    (xm:map-from-pairs
     (append
      (loop for (key . group) in (%e2m-grouped elements #'%e2m-node-key)
            for entry = (%e2m-inferred-entry group)
            collect (cons key (xm:map-from-pairs
                               (list (cons "layout" (getf entry :layout))
                                     (cons "child" (getf entry :child))
                                     (cons "type" (getf entry :type))))))
      (loop for (key . group) in (%e2m-grouped (mapcan #'%e2m-plain-attributes
                                                       (copy-list elements))
                                               #'%e2m-node-key)
            for type = (%e2m-infer-type (mapcar #'nav:string-value group))
            when type
              collect (cons (concatenate 'string "@" key)
                            (xm:map-from-pairs (list (cons "type" type)))))))))

;;; ------------------------------------------------------------------
;;; spec:fn-40#element-and-attribute-content “Element and Attribute Content”
;;; ------------------------------------------------------------------

(defun %e2m-null ()
  "`the QName fn:QName(\"http://www.w3.org/2005/xpath-functions\",
   \"null\"), which the JSON serialization method serializes as null'
   (spec:fn-40#id-empty-layout “Layout: Empty Content”)."
  (fn-ns:|QName| "http://www.w3.org/2005/xpath-functions" "fn:null"))

(defun %e2m-null-p (value)
  (and (cl-xml-vocabularies/fn::xpath-qname-p value)
       (values (cl-xml-vocabularies/fn::xpath-special-eq value (%e2m-null)))))

(defun %e2m-nilled-p (element)
  (eq (fn-ns:|nilled| element) (xt:xpath-bool t)))

(defun %e2m-prescribed (value text type options)
  "VALUE, an atomic item whose lexical form is TEXT, as the type a plan
   prescribes (spec:fn-40#element-and-attribute-content “Element and Attribute Content”): `if the content to be converted is empty
   or consists entirely of whitespace, the prescribed type is not
   applied'; a plan `that supplies the type string prescribes no type'; a
   failed cast is err:FOJS0010 unless the liberal option is true, when
   `the value is retained in its original form'."
  (if (or (null type) (string= type "string") (%e2m-whitespace-p text))
      value
      (handler-case (cast-value (if (xt:typed-value-p value) (xt:unwrap value) value) type)
        (error ()
          (if (e2m-liberal options)
              value
              (error "err:FOJS0010 — the content ~s cannot be cast to the type ~a its conversion plan prescribes"
                     text type))))))

(defun %e2m-node-value (node type options)
  "The content of NODE, an attribute or an element of simple content, by
   spec:fn-40@2026-10-28#element-and-attribute-content “Element and Attribute Content”. An untyped node `is output as an instance of
   xs:untypedAtomic, retaining its original lexical form' unless a type
   is prescribed. A schema-validated node's atomized value keeps its
   types; one whose type is a list is `the array represented by the XPath
   expression array{AV}'; one whose type `does not allow atomization' is
   its string value, untyped."
  (let* ((text (nav:string-value node))
         (untyped (xt:make-typed-value :type :untypedatomic :value text))
         (av (if (nav:validated-annotation-p node) (%e2m-atomized node) :untyped)))
    (cond ((eq av :untyped) (%e2m-prescribed untyped text type options))
          ((eq av :none) untyped)
          ((%e2m-schema-list-p node) (coerce av 'simple-vector))
          ((and av (null (cdr av))) (%e2m-prescribed (first av) text type options))
          (t untyped))))

;;; ------------------------------------------------------------------
;;; spec:fn-40#id-element-layouts “Element Layouts” @section
;;; ------------------------------------------------------------------

(defun %e2m-attribute-entries (element options)
  "ELEMENT's attributes as (NAME . VALUE), NAME without the marker: not
   those in the xsi namespace, and not one whose plan entry says
   `\"type\": \"skip\" to indicate that the attribute should be
   discarded' (spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan”)."
  (loop for attribute in (%e2m-plain-attributes element)
        for type = (getf (gethash (concatenate 'string "@" (%e2m-node-key attribute))
                                  (e2m-plan options))
                         :type)
        unless (equal type "skip")
          collect (cons (%e2m-attribute-name attribute options)
                        (%e2m-node-value attribute type options))))

(defun %e2m-check-children (element elements-allowed text-allowed)
  "Signal E2M-LAYOUT-FAILURE when ELEMENT has a child its layout cannot
   take: a child element unless ELEMENTS-ALLOWED, a text node that is not
   whitespace only unless TEXT-ALLOWED. Comments and processing
   instructions never make a layout fail."
  (dolist (child (nav:child-nodes element))
    (case (nav:node-type child)
      (:element (unless elements-allowed (error 'e2m-layout-failure)))
      (:text (unless (or text-allowed (%e2m-whitespace-p (nav:string-value child)))
               (error 'e2m-layout-failure))))))

(defun %e2m-map (attributes children content options)
  "The map of an element's ATTRIBUTES and CHILDREN, lists of (NAME .
   VALUE), and its CONTENT — a value, or :NONE. By spec:fn-40#element-and-attribute-names “Element and Attribute Names”: a
   conflict `between the names of attributes and child elements reverts
   the marker to \"@\", decided separately for each element'; entries
   that would share a key are combined `into an array'; and the content
   key takes `as many # characters as are needed to make the key unique'
   (spec:fn-40#func-element-to-map “fn:element-to-map”)."
  (let* ((requested (e2m-attribute-marker options))
         (marker (if (some (lambda (a)
                             (assoc (concatenate 'string requested (car a)) children
                                    :test #'string=))
                           attributes)
                     "@"
                     requested))
         (entries '()))
    (flet ((add (key value)
             (let ((seen (assoc key entries :test #'string=)))
               (if seen
                   (push value (cdr seen))
                   (push (list key value) entries)))))
      (loop for (name . value) in attributes
            do (add (concatenate 'string marker name) value))
      (loop for (name . value) in children do (add name value))
      (unless (eq content :none)
        (let ((key (e2m-content-key options)))
          (loop while (assoc key entries :test #'string=)
                do (setf key (concatenate 'string "#" key)))
          (add key content))))
    (xm:map-from-pairs
     (loop for (key . values) in (reverse entries)
           collect (cons key (if (cdr values)
                                 (coerce (reverse values) 'simple-vector)
                                 (first values)))))))

(defun %e2m-child-values (element parent-uri options)
  "The child elements of ELEMENT as (NAME . VALUE), without those whose
   layout is deep-skip: `no output is produced for that element'."
  (loop for child in (%e2m-children-of-type element :element)
        for value = (%e2m-element-value child options)
        unless (eq value :deep-skip)
          collect (cons (%e2m-element-name child parent-uri options) value)))

(defun %e2m-layout-empty (element entry options)
  "spec:fn-40#id-empty-layout “Layout: Empty Content” and spec:fn-40#id-empty-plus-layout “Layout: Empty Content with Attributes”. Empty: `the zero-length xs:string
   value \"\"'; with attributes, `a map containing one entry for each
   attribute'. `If any other child nodes are present, this layout fails.'"
  (%e2m-check-children element nil nil)
  (let ((nilled (%e2m-nilled-p element)))
    (cond ((string= (getf entry :layout) "empty-plus")
           (%e2m-map (%e2m-attribute-entries element options) '()
                     (if nilled (%e2m-null) :none) options))
          (nilled (%e2m-null))
          (t ""))))

(defun %e2m-layout-simple (element entry options)
  "spec:fn-40#id-simple-layout “Layout: Simple Content” and spec:fn-40#id-simple-plus-layout “Layout: Simple Content with Attributes”. `The element is atomized'; with
   attributes, `a map containing one entry for each of its attributes,
   plus an entry with key \"#content\"'. `If any child elements are
   present, this layout fails.'"
  (%e2m-check-children element nil t)
  (let ((content (if (%e2m-nilled-p element)
                     (%e2m-null)
                     (%e2m-node-value element (getf entry :type) options))))
    (if (string= (getf entry :layout) "simple-plus")
        (%e2m-map (%e2m-attribute-entries element options) '() content options)
        content)))

(defun %e2m-list-child-name (element entry options)
  "The key of a list-plus layout's content property: the child elements'
   name as ELEMENT's children are named, or — when ELEMENT has none — the
   name the plan ENTRY gives, NIL when it gives none."
  (let ((first (first (%e2m-children-of-type element :element))))
    (cond (first (%e2m-element-name first (%e2m-node-uri element) options))
          ((getf entry :child)
           (multiple-value-bind (uri plan-local) (%e2m-eqname-parts (getf entry :child))
             (let ((local (%e2m-decoded-name plan-local options)))
               (cond ((member (e2m-name-format options) '("local" "lexical") :test #'string=) local)
                     ((string= (e2m-name-format options) "eqname") (%e2m-eqname uri local))
                     ((string= uri (%e2m-node-uri element)) local)
                     (t (format nil "Q{~a}~a" uri local)))))))))

(defun %e2m-layout-list (element entry options)
  "spec:fn-40#id-list-layout “Layout: Simple List” and spec:fn-40#id-list-plus-layout “Layout: List with Attributes”. `an array, whose members correspond
   one-to-one with the children of the element. Each child element is
   converted to a map as if it were a top-level element … The key part is
   discarded'. The layout `fails if any child element is present with a
   name that differs from the expected child element name, or if there
   are non-whitespace text node children'. A list entry always has a child
   (%E2M-ELEMENT-ENTRY refuses one without, since internal record of 2026-11-15); the first
   child's name stands in only for an entry no plan wrote.

   CORPUS OVER DRAFT: spec:fn-40#id-list-layout “Layout: Simple List” says attributes `are discarded for both
   the element itself, and its children', but QT4 element-to-map-274
   keeps the children's (`[{\"@nr\":\"1\",\"p\":\"One\"}, …]'), which is
   also what converting each child `as if it were a top-level element'
   gives. The children's attributes are kept.

   A list-plus element with no children takes its content property from
   the plan's child when there is one (QT4 element-to-map-504,
   `\"i\":[]'); otherwise `the content property is omitted (since the
   child element name is unknown)'."
  (%e2m-check-children element t nil)
  (let* ((children (%e2m-children-of-type element :element))
         (expected (or (getf entry :child)
                       (and children (%e2m-node-key (first children))))))
    (unless (every (lambda (c) (string= (%e2m-node-key c) expected)) children)
      (error 'e2m-layout-failure))
    (let ((members (coerce (remove :deep-skip
                                   (mapcar (lambda (c) (%e2m-element-value c options)) children))
                           'simple-vector))
          (nilled (%e2m-nilled-p element))
          (name (%e2m-list-child-name element entry options)))
      (cond ((string= (getf entry :layout) "list-plus")
             (%e2m-map (%e2m-attribute-entries element options)
                       (if (and name (not nilled)) (list (cons name members)) '())
                       (if nilled (%e2m-null) :none)
                       options))
            (nilled (%e2m-null))
            (t members)))))

(defun %e2m-layout-record (element entry options)
  "spec:fn-40#id-record-layout “Layout: Record”. `a map containing one entry for each attribute in
   the XML element, plus one entry for each child element'; like-named
   children `are combined into a single entry containing all the
   corresponding values as members of an array'. `This layout fails if
   there are non-whitespace text node children.'"
  (declare (ignore entry))
  (%e2m-check-children element t nil)
  (%e2m-map (%e2m-attribute-entries element options)
            (%e2m-child-values element (%e2m-node-uri element) options)
            (if (%e2m-nilled-p element) (%e2m-null) :none)
            options))

(defun %e2m-single (key value)
  (xm:map-from-pairs (list (cons key value))))

(defun %e2m-mixed-member (child parent-uri options)
  "The array members a child node of a sequence or mixed layout
   contributes (spec:fn-40#id-mixed-layout “Layout: Mixed”), as a list."
  (case (nav:node-type child)
    (:text (list (xt:make-typed-value :type :untypedatomic :value (nav:string-value child))))
    (:comment (list (%e2m-single "#comment" (nav:string-value child))))
    (:processing-instruction
     (list (%e2m-single "#processing-instruction"
                        (xm:map-from-pairs
                         (list (cons "#target" (xt:make-typed-value :type :ncname :value (nav:local-name child)))
                               (cons "#data" (nav:string-value child)))))))
    (:element
     (let ((value (%e2m-element-value child options)))
       (unless (eq value :deep-skip)
         (list (%e2m-single (%e2m-element-name child parent-uri options) value)))))))

(defun %e2m-layout-mixed (element entry options)
  "spec:fn-40#id-sequence-layout “Layout: Sequence” and spec:fn-40#id-mixed-layout “Layout: Mixed”. `an XDM array containing one entry for
   each attribute in the XML element, and one entry for each child node,
   in order'; a nilled element adds `{ \"#content\" : #fn:null}' after
   the attributes. Sequence differs only in that `whitespace-only text
   nodes are discarded' and that it `fails if there are non-whitespace
   text node children'."
  (let ((sequence (string= (getf entry :layout) "sequence"))
        (uri (%e2m-node-uri element)))
    (when sequence (%e2m-check-children element t nil))
    (coerce
     (append
      (loop for (name . value) in (%e2m-attribute-entries element options)
            collect (%e2m-single (concatenate 'string (e2m-attribute-marker options) name) value))
      (when (%e2m-nilled-p element)
        (list (%e2m-single (e2m-content-key options) (%e2m-null))))
      (loop for child in (nav:child-nodes element)
            unless (and sequence (eq (nav:node-type child) :text))
              append (%e2m-mixed-member child uri options)))
     'simple-vector)))

(defun %e2m-layout-xml (element)
  "spec:fn-40#id-xml-layout “Layout: Serialized XML”. `The element node is serialized as if by the
   fn:serialize function', method xml, indent false, omit-xml-declaration
   true. `This layout never fails.'"
  (fn-ns:|serialize|
   element
   (xm:map-from-pairs (list (cons "method" "xml")
                            (cons "indent" (xt:xpath-bool nil))
                            (cons "omit-xml-declaration" (xt:xpath-bool t))))))

(defun %e2m-apply (element entry options)
  "ELEMENT's content under the plan ENTRY: the value, :DEEP-SKIP, an
   E2M-LAYOUT-FAILURE when the layout cannot be used, or err:FOJS0008
   `if error action is explicitly requested for an element'."
  (let ((layout (getf entry :layout)))
    (cond ((string= layout "deep-skip") :deep-skip)
          ((string= layout "error")
           (error "err:FOJS0008 — the conversion plan gives the element ~a the layout error"
                  (%e2m-node-key element)))
          ((string= layout "xml") (%e2m-layout-xml element))
          ((member layout '("empty" "empty-plus") :test #'string=)
           (%e2m-layout-empty element entry options))
          ((member layout '("simple" "simple-plus") :test #'string=)
           (%e2m-layout-simple element entry options))
          ((member layout '("list" "list-plus") :test #'string=)
           (%e2m-layout-list element entry options))
          ((string= layout "record") (%e2m-layout-record element entry options))
          (t (%e2m-layout-mixed element entry options)))))

(defun %e2m-apply-or-refuse (element entry options)
  "%E2M-APPLY where a failure has no recovery: `A dynamic error
   [err:FOJS0008] occurs if any element cannot be processed using the
   selected layout for that element, unless fallback processing is
   defined' (spec:fn-40#func-element-to-map “fn:element-to-map”)."
  (handler-case (%e2m-apply element entry options)
    (e2m-layout-failure ()
      (error "err:FOJS0008 — the element ~a cannot be converted with the layout ~a"
             (%e2m-node-key element) (getf entry :layout)))))

(defun %e2m-element-value (element options)
  "The value of ELEMENT's entry in the output, or :DEEP-SKIP — the layout
   selected by spec:fn-40#id-selecting-element-layout “Selecting an element layout”, `applied in order': an explicit layout
   for the element's name, and `If the selected layout fails for the
   element instance, then the fallback layout (identified with the key
   \"*\" in the conversion plan) is used'; otherwise, for a
   schema-validated element, `a schema-determined layout'; otherwise the
   fallback layout; otherwise the plan of spec:fn-40#id-creating-a-conversion-plan “Creating a conversion plan” for `the single
   element E and no others'."
  (let* ((plan (e2m-plan options))
         (explicit (gethash (%e2m-node-key element) plan))
         (fallback (gethash "*" plan)))
    (cond ((and explicit fallback)
           (handler-case (%e2m-apply element explicit options)
             (e2m-layout-failure () (%e2m-apply-or-refuse element fallback options))))
          (explicit (%e2m-apply-or-refuse element explicit options))
          ((nav:validated-annotation-p element)
           (%e2m-apply-or-refuse element (%e2m-schema-entry element) options))
          (fallback (%e2m-apply-or-refuse element fallback options))
          (t (%e2m-apply-or-refuse element (%e2m-inferred-entry (list element)) options)))))

(defun fn-ns:|element-to-map| (element &optional options)
  "fn:element-to-map($element as (document-node(*) | element())?,
   $options as map(*)? := {}) as map(xs:string, item()?)?
   (spec:fn-40#func-element-to-map “fn:element-to-map”)

   `If $element is the empty sequence, the result is the empty sequence.'
   `Supplying a well-formed document node … has the same effect as
   supplying the single element node child of that document node.'
   Otherwise `a single-entry map; the key of this entry will be a string
   representing the element name, and the value of the entry will be a
   representation of the element's attributes and children' — the empty
   sequence when the element's own layout is deep-skip (QT4
   element-to-map-513)."
  (let ((options (%e2m-options options "fn:element-to-map"))
        (item (if (and (consp element) (null (cdr element))) (car element) element)))
    (when item
      (unless (and (nav:node-p item) (member (nav:node-type item) '(:document :element)))
        (coded-error "err:XPTY0004 — fn:element-to-map: not one document or element node: ~s" item))
      (let* ((root (if (eq (nav:node-type item) :document)
                       (or (first (%e2m-children-of-type item :element))
                           (coded-error "err:XPTY0004 — fn:element-to-map: the document node has no element child"))
                       item))
             (value (%e2m-element-value root options)))
        (unless (eq value :deep-skip)
          (%e2m-single (%e2m-element-name root nil options) value))))))

;;; ------------------------------------------------------------------
;;; spec:fn-40#id-converting-maps-to-elements “Converting maps to elements” @section
;;; ------------------------------------------------------------------

(defun %m2e-refuse (control &rest arguments)
  "err:FOJS0009: the map `does not follow those conventions' (
   spec:fn-40#id-converting-maps-to-elements “Converting maps to elements”)."
  (error "err:FOJS0009 — fn:map-to-element: ~?" control arguments))

(defun %m2e-item (value what)
  "VALUE, an entry's value or an array member, as its one item — the
   zero-length string for the empty sequence: `Wherever a value is
   expected, the empty sequence is treated as the zero-length string'
   (spec:fn-40#id-map-to-element-plan “Selecting a layout”; QT4
   map-to-element-224, -236; NIL until internal record of 2026-11-15) — and err:FOJS0009 for a
   longer sequence."
  (cond ((and (consp value) (cdr value))
         (%m2e-refuse "~a is a sequence of ~d items" what (length value)))
        ((consp value) (car value))
        ((null value) "")
        (t value)))

(defun %m2e-array-p (value)
  (and (vectorp value) (not (stringp value))))

(defun %m2e-atomic-p (value)
  (not (or (null value) (consp value) (nav:node-p value) (xm:xdm-map-p value)
           (%m2e-array-p value) (cl-xml-vocabularies/fn:xpath-function-item-p value))))

(defun %m2e-lexical (value what)
  "The lexical representation of the atomic item VALUE; err:FOJS0009
   `if a value that contributes attribute, simple, or text content is not
   a single atomic item' — and #fn:null is not content."
  (if (and (%m2e-atomic-p value) (not (%e2m-null-p value)))
      (cl-xml-vocabularies/fn::to-xpath-string value)
      (%m2e-refuse "~a is not a single atomic item: ~s" what value)))

(defun %m2e-prefixed-name (key attribute-p)
  "(values URI LOCAL PREFIX) for the key KEY, which has a colon: spec:fn-40#id-converting-maps-to-elements
   “Converting maps to elements”, `A key of the form prefix:local is
   resolved against the statically known namespaces of the function call
   (the prefix xml is always bound; the default element namespace is not
   used), and its prefix is retained.' Under every name-format (QT4
   map-to-element-234); until internal record of 2026-11-15, as the draft of 15 September 2026
   had it, under lexical alone."
  (let* ((colon (position #\: key))
         (prefix (subseq key 0 colon))
         (local (subseq key (1+ colon)))
         (uri (cond ((string= prefix "xml") +e2m-xml-namespace+)
                    ((string= prefix "xmlns") nil)
                    (t (cdr (assoc prefix nav:*static-namespace-bindings* :test #'string=))))))
    (unless (and uri (plusp (length uri)) (xname:ncname-p prefix) (xname:ncname-p local))
      (%m2e-refuse "the key ~s does not decode to ~:[an element~;an attribute~] name" key attribute-p))
    (values uri local prefix)))

(defun %m2e-escaped-local (local)
  "LOCAL, the local part of a key, encoded (spec:fn-40#element-and-attribute-names
   “Element and Attribute Names”): `A character that is not permitted at its
   position in an NCName is written as _x, followed by the upper-case
   hexadecimal representation of its codepoint, padded to four digits (six
   digits for codepoints above xFFFF), followed by _. … An underscore that
   is followed by x is written as _x005F_. The empty key is written as _x_.'
   The inverse of %E2M-DECODED-LOCAL."
  (if (zerop (length local))
      "_x_"
      (with-output-to-string (out)
        (loop for i from 0 below (length local)
              for c = (char local i)
              do (cond ((and (char= c #\_) (< (1+ i) (length local))
                             (char= (char local (1+ i)) #\x))
                        (write-string "_x005F_" out))
                       ((if (zerop i) (xname:ncname-start-char-p c) (xname:ncname-char-p c))
                        (write-char c out))
                       (t (format out "_x~v,'0X_" (if (> (char-code c) #xFFFF) 6 4)
                                  (char-code c))))))))

(defun %m2e-escaped-key (key options)
  "KEY — an element key, or an attribute key with its marker removed —
   encoded when the escape-names option is true, and unchanged otherwise:
   `keys are escaped as described in 14.6.8 Element and Attribute Names
   after their role has been determined and the attribute-marker removed,
   and before a prefix is resolved: an escaped colon does not separate a
   prefix' (spec:fn-40#id-converting-maps-to-elements “Converting maps to
   elements”); `The URI of a Q{uri}local key, the prefix xml, and, if the
   name-format is lexical, any other prefix are retained; any other colon is
   escaped' (spec:fn-40#element-and-attribute-names “Element and Attribute
   Names”). The one place fn:map-to-element encodes a key."
  (let ((close (and (>= (length key) 2) (string= "Q{" key :end2 2) (position #\} key)))
        (colon (position #\: key)))
    (cond ((not (e2m-escape-names options)) key)
          (close
           (concatenate 'string (subseq key 0 (1+ close)) (%m2e-escaped-local (subseq key (1+ close)))))
          ((and colon (or (string= (subseq key 0 colon) "xml")
                          (string= (e2m-name-format options) "lexical")))
           (concatenate 'string (subseq key 0 (1+ colon)) (%m2e-escaped-local (subseq key (1+ colon)))))
          (t (%m2e-escaped-local key)))))

(defun %m2e-name (key parent-uri attribute-p options)
  "(values URI LOCAL PREFIX) for KEY, encoded (%M2E-ESCAPED-KEY) and then
   decoded as the inverse of
   spec:fn-40#element-and-attribute-names “Element and Attribute Names”: `A key of the form Q{uri}local always yields a name in the
   namespace uri'; under the default format a local name alone is `in no
   namespace if it is the top-level element' (PARENT-URI NIL) `and
   otherwise … in the namespace of the parent element'; under any other
   format, and for an attribute, in no namespace. A key that is no name, or
   whose name `is in the namespace http://www.w3.org/2000/xmlns/', or an
   attribute `named xmlns', is err:FOJS0009: `if the result would not be a
   well-formed element' (spec:fn-40#id-map-to-element-value “Reconstructing
   an element”; QT4 map-to-element-230)."
  (unless (stringp key)
    (%m2e-refuse "the key ~s is not a string" key))
  (let ((key (%m2e-escaped-key key options)))
    (multiple-value-bind (uri local prefix)
        (cond ((find #\: (subseq key (if (and (>= (length key) 2) (string= "Q{" key :end2 2))
                                          (1+ (or (position #\} key) (1- (length key))))
                                          0)))
               (%m2e-prefixed-name key attribute-p))
              (t (multiple-value-bind (uri local) (%e2m-eqname-parts key)
                   (when (null local)
                     (%m2e-refuse "the key ~s does not decode to ~:[an element~;an attribute~] name"
                                  key attribute-p))
                   (cond ((and (>= (length key) 2) (string= "Q{" key :end2 2))
                          (values uri local
                                  (if (and attribute-p (plusp (length uri)))
                                      (format nil "ns~d" (incf (e2m-prefix-count options)))
                                      "")))
                         ((and (not attribute-p) parent-uri
                               (string= (e2m-name-format options) "default"))
                          (values parent-uri local ""))
                         (t (values "" local ""))))))
      (when (or (string= uri "http://www.w3.org/2000/xmlns/")
                (and attribute-p (string= uri "") (string= local "xmlns")))
        (%m2e-refuse "the key ~s names ~:[an element~;an attribute~] no well-formed element can have"
                     key attribute-p))
      (values uri local prefix))))

(defun %m2e-plan-entry (uri local options)
  "The plan entry that says how the value of the element URI LOCAL is to
   be read: its own, else the fallback's. `Entries with the layout
   deep-skip are ignored; the layout error is not relevant to this
   function.'"
  (let ((plan (e2m-plan options)))
    (or (gethash (%e2m-eqname uri local) plan) (gethash "*" plan))))

(defun %m2e-layout-p (entry &rest layouts)
  (member (getf entry :layout) layouts :test #'equal))

(defun %m2e-note-attribute (seen uri local)
  "Record the attribute URI LOCAL in SEEN, a cell holding an element's
   attribute names so far; err:FOJS0009 when it is there already: `if two
   attributes have the same name' (spec:fn-40#id-map-to-element-value
   “Reconstructing an element”; QT4 map-to-element-231, -232). Until
   internal record of 2026-11-15 only an array's attribute keys were compared, as strings."
  (let ((name (%e2m-eqname uri local)))
    (when (member name (car seen) :test #'string=)
      (%m2e-refuse "the attribute ~a appears twice" name))
    (push name (car seen))))

(defun %m2e-nil (seen)
  "`the element is nilled: the attribute xsi:nil=\"true\" is added,
   together with a declaration of the xsi namespace' (spec:fn-40#id-map-to-element-value “Reconstructing an element”).
   SEEN is the element's attributes so far (%M2E-NOTE-ATTRIBUTE): `an
   xsi:nil attribute supplied together with a nilled marker' is two
   attributes of one name."
  (%m2e-note-attribute seen +e2m-xsi-namespace+ "nil")
  (nav:sink-namespace "xsi" +e2m-xsi-namespace+)
  (nav:sink-attribute +e2m-xsi-namespace+ "nil" "xsi" "true"))

(defun %m2e-attribute (name value options seen)
  "The attribute of an attribute key whose marker is removed, NAME; SEEN
   the element's attributes so far (%M2E-NOTE-ATTRIBUTE)."
  (multiple-value-bind (uri local prefix) (%m2e-name name nil t options)
    (let ((text (%m2e-lexical (%m2e-item value "an attribute's value") "an attribute's value")))
      (%m2e-note-attribute seen uri local)
      (when (plusp (length uri))
        (unless (string= prefix "xml") (nav:sink-namespace prefix uri)))
      (nav:sink-attribute uri local (if (plusp (length prefix)) prefix nil) text))))

(defun %m2e-xml (value)
  "spec:fn-40#id-map-to-element-value “Reconstructing an element”, the xml layout: `A string. The value is the
   serialized element, including its start and end tags. It is parsed as by
   fn:parse-xml with default options, and the element of the resulting
   document is the result; the map key plays no part in it. The function
   fails with a dynamic error [err:FOJS0009] if the value cannot be parsed,
   or if the document contains anything other than a single element.'
   VALUE is a string: %M2E-SELECTED-LAYOUT selects xml only for one
   (%M2E-ATOM-MATCHES-LAYOUT-P), so a value that is not is refused there,
   FOJS0009, as none of its candidate layouts (QT4 map-to-element-215).
   Until internal record of 2026-11-16 this function refused it again, unreachably."
  (let* ((text (xt:unwrap value))
         (document (handler-case
                       (nav:parse-xml (coerce text '(simple-array character (*))))
                     (error () (%m2e-refuse "the value of an element of xml layout is not well-formed: ~s" text))))
         (children (nav:child-nodes document)))
    (unless (and children (null (cdr children)) (eq (nav:node-type (first children)) :element))
      (%m2e-refuse "the value of an element of xml layout is not one element: ~s" text))
    (nav:sink-copy (first children))))

(defun %m2e-element (key value parent-uri options)
  "The element of the map entry KEY: VALUE (spec:fn-40#id-converting-maps-to-elements “Converting maps to elements”)."
  (multiple-value-bind (uri local prefix) (%m2e-name key parent-uri nil options)
    (%m2e-named-element uri local prefix value options)))

(defun %m2e-named-element (uri local prefix value options)
  "The element URI LOCAL of the value VALUE — THE ONE OWNER of an element's
   reconstruction (spec:fn-40#id-converting-maps-to-elements “Converting
   maps to elements”): `its key is decoded into the element name, a layout
   is selected for the value as described in 14.6.12.1 Selecting a layout,
   and the element is reconstructed from the value by the rules of that
   layout … Child elements are reconstructed in the same way.' The layout
   is %M2E-SELECTED-LAYOUT's, the reconstruction %M2E-RECONSTRUCT's; an xml
   layout's string is the element itself, its name not the key's, unless
   the value is a nilled marker. Until internal record of 2026-11-15 the value was read by its
   kind, a plan consulted only for list and xml layout, as the draft of 15
   September 2026 had it."
  (let* ((value (%m2e-one value))
         (selected (%m2e-selected-layout value uri local options)))
    (if (and (equal (car selected) "xml") (not (%e2m-null-p value)))
        (%m2e-xml value)
        (progn
          (nav:sink-start-element uri local (if (plusp (length prefix)) prefix nil))
          (nav:sink-namespace prefix uri)
          (%m2e-reconstruct value (car selected) (cdr selected) uri options)
          (nav:sink-end-element)))))

(defun %m2e-reconstruct (value layout entry uri options)
  "The content of an element in the namespace URI from VALUE, by LAYOUT, the
   one selected for it, and its plan ENTRY (spec:fn-40#id-map-to-element-value
   “Reconstructing an element”): a nilled marker `makes the element nilled'
   and `the element has no other content'; empty, `The element has no
   content'; simple, `Unless the value is the zero-length string, the
   element has a single text node child whose string value is the lexical
   representation of the value'; record, empty-plus and simple-plus the
   map's entries in order (%M2E-MAP-CONTENT), list-plus `As for record,
   except that each member of the array contributes one child'; list `Each
   member of the array contributes one child, named by the child entry of
   the plan'; mixed, and sequence `As for mixed', the array's members in
   order (%M2E-ARRAY-CONTENT)."
  (cond ((%e2m-null-p value) (%m2e-nil (list nil)))
        ((equal layout "empty"))
        ((equal layout "simple")
         (let ((text (%m2e-lexical value "an element's content")))
           (when (plusp (length text)) (nav:sink-text text))))
        ((member layout '("record" "empty-plus" "simple-plus" "list-plus") :test #'equal)
         (%m2e-map-content value uri options :each-member (equal layout "list-plus")))
        ((equal layout "list")
         (multiple-value-bind (child-uri child-local) (%e2m-eqname-parts (getf entry :child))
           (loop for member across value
                 do (%m2e-named-element child-uri child-local "" member options))))
        (t (%m2e-array-content value uri options))))

(defun %m2e-content-entry (entries content-key member)
  "The entry of ENTRIES, a map's (KEY . VALUE) pairs, whose key is the
   content key: `the key equal to the content-key or, in a map that is not a
   member of an array, the longest key consisting of the content-key
   preceded by zero or more # characters'; NIL when there is none."
  (flet ((content-form-p (key)
           (let ((hashes (and (stringp key) (- (length key) (length content-key)))))
             (and hashes (>= hashes 0)
                  (string= content-key key :start2 hashes)
                  (every (lambda (c) (char= c #\#)) (subseq key 0 hashes))))))
    (if member
        (find content-key entries :key #'car :test #'equal)
        (let ((best nil))
          (dolist (entry entries best)
            (when (and (content-form-p (car entry))
                       (or (null best) (> (length (car entry)) (length (car best)))))
              (setf best entry)))))))

(defun %m2e-map-marker (entries content requested)
  "The attribute-marker of a map whose (KEY . VALUE) pairs are ENTRIES and
   whose content entry is CONTENT: REQUESTED, the option's, unless `the
   attribute-marker does not start with @, and a map contains a key other
   than the content key that starts with @, then @ is used as the marker for
   that map instead' (QT4 map-to-element-066, -184, -186)."
  (flet ((at-key-p (entry)
           (and (not (eq entry content)) (stringp (car entry))
                (plusp (length (car entry))) (char= (char (car entry) 0) #\@))))
    (if (and (not (and (plusp (length requested)) (char= (char requested 0) #\@)))
             (some #'at-key-p entries))
        "@"
        requested)))

(defun %m2e-key-role (entry content marker member)
  "ENTRY's (ROLE KEY NAME VALUE), its map's content entry CONTENT and marker
   MARKER known: `The first matching rule applies' (%M2E-KEY-ROLES)."
  (destructuring-bind (key . value) entry
    (cond ((not (stringp key)) (%m2e-refuse "the key ~s is not a string" key))
          ((eq entry content) (list :content key nil value))
          ((and member (string= key "#comment")) (list :comment key nil value))
          ((and member (string= key "#processing-instruction"))
           (list :processing-instruction key nil value))
          ((and (>= (length key) (length marker)) (string= marker key :end2 (length marker)))
           (list :attribute key (subseq key (length marker)) value))
          (t (list :element key key value)))))

(defun %m2e-key-roles (map options &key member)
  "The role of each key of MAP, a map value (MEMBER NIL) or a member of an
   array (MEMBER T), as a list of (ROLE KEY NAME VALUE) in the map's order:
   ROLE :CONTENT, :COMMENT, :PROCESSING-INSTRUCTION, :ATTRIBUTE (NAME the key
   with the marker removed) or :ELEMENT (NAME the key). THE ONE OWNER of a
   key's role, by spec:fn-40#id-converting-maps-to-elements “Converting maps
   to elements”: `The first matching rule applies: The content key is the
   key equal to the content-key or, in a map that is not a member of an
   array, the longest key consisting of the content-key preceded by zero or
   more # characters … Within an array, the keys #comment and
   #processing-instruction denote a comment and a processing instruction. A
   key beginning with the attribute-marker is an attribute key; the marker
   is removed to recover the attribute name. If the attribute-marker does
   not start with @, and a map contains a key other than the content key
   that starts with @, then @ is used as the marker for that map instead …
   All other keys are element keys.' (%M2E-CONTENT-ENTRY, %M2E-MAP-MARKER,
   %M2E-KEY-ROLE.) So an empty marker makes every other key an attribute
   (QT4 map-to-element-065). Until internal record of 2026-11-15 the content key was the
   content-key alone, and an empty marker err:FOJS0009."
  (let* ((entries (let ((all '()))
                    (xm:do-map (k value map) (push (cons (xt:unwrap k) value) all))
                    (nreverse all)))
         (content (%m2e-content-entry entries (e2m-content-key options) member))
         (marker (%m2e-map-marker entries content (e2m-attribute-marker options))))
    (mapcar (lambda (entry) (%m2e-key-role entry content marker member)) entries)))

(defun %m2e-candidate-layouts (uri local options)
  "spec:fn-40#id-map-to-element-plan “Selecting a layout”: `The candidate
   layouts of an element name are the layout of the plan entry for that
   name and the fallback layout (identified with the key \"*\"), in this
   order, as far as the plan contains these entries. If it contains
   neither, the candidate layouts are simple, simple-plus, record, and
   mixed.' Each a (LAYOUT . ENTRY); `Entries with the layouts deep-skip and
   error are ignored' (spec:fn-40#id-converting-maps-to-elements
   “Converting maps to elements”)."
  (let* ((plan (e2m-plan options))
         (entries (remove-if (lambda (entry)
                               (or (null entry) (%m2e-layout-p entry "deep-skip" "error")))
                             (list (gethash (%e2m-eqname uri local) plan)
                                   (gethash "*" plan)))))
    (if entries
        (mapcar (lambda (entry) (cons (getf entry :layout) entry)) entries)
        (mapcar (lambda (layout) (list layout)) '("simple" "simple-plus" "record" "mixed")))))

(defun %m2e-element-keys (map uri options)
  "The element keys of MAP, a map value of an element in the namespace URI,
   each decoded: a list of (URI LOCAL VALUE)."
  (loop for (role key nil value) in (%m2e-key-roles map options)
        when (eq role :element)
          collect (multiple-value-bind (child-uri local) (%m2e-name key uri nil options)
                    (list child-uri local value))))

(defun %m2e-one (value)
  "VALUE, an entry's value or an array member, as its one item for the
   layouts' matching: the empty sequence as the zero-length string, a
   one-item sequence as its item, a longer one as itself (no layout matches
   it)."
  (cond ((null value) "")
        ((and (consp value) (null (cdr value))) (car value))
        (t value)))

(defun %m2e-atom-matches-layout-p (value layout)
  "An atomic VALUE against LAYOUT's matching values: empty, `The
   zero-length string'; simple, `An atomic item'; xml, `A string'."
  (cond ((equal layout "empty") (equal (xt:unwrap value) ""))
        ((equal layout "simple") (%m2e-atomic-p value))
        ((equal layout "xml") (stringp (xt:unwrap value)))
        (t nil)))

(defun %m2e-map-matches-layout-p (map layout entry uri options)
  "MAP against LAYOUT's matching values: record, `A map'; empty-plus, `A
   map without element keys'; simple-plus, `A map with the content key and
   without element keys'; list-plus, `A map with at most one element key,
   which decodes to the child element name of the plan and whose value is
   an array'. And `In maps, the content key may only have the value
   #fn:null, except for the simple-plus layout' (spec:fn-40#id-map-to-element-value
   “Reconstructing an element”; QT4 map-to-element-206): a map whose content
   key has another value matches none but simple-plus."
  (let* ((content (find :content (%m2e-key-roles map options) :key #'first))
         (null-content (or (null content) (%e2m-null-p (%m2e-one (fourth content)))))
         (keys (and (member layout '("empty-plus" "simple-plus" "list-plus") :test #'equal)
                    (%m2e-element-keys map uri options))))
    (cond ((equal layout "record") null-content)
          ((equal layout "empty-plus") (and null-content (null keys)))
          ((equal layout "simple-plus") (and content (null keys)))
          ((equal layout "list-plus")
           (and null-content
                (or (null keys)
                    (and (null (cdr keys)) (getf entry :child)
                         (multiple-value-bind (child-uri child-local) (%e2m-eqname-parts (getf entry :child))
                           (and (equal (first (first keys)) child-uri)
                                (equal (second (first keys)) child-local)))
                         (%m2e-array-p (%m2e-one (third (first keys))))))))
          (t nil))))

(defun %m2e-array-matches-layout-p (array layout entry options)
  "ARRAY against LAYOUT's matching values: list, `An array whose members
   match the child element name'; mixed, `An array whose members are
   strings or single-entry maps' (any atomic member taken as text, as
   %M2E-MEMBER-KIND reconstructs it: element-to-map writes a mixed
   element's text as xs:untypedAtomic, spec:fn-40#id-mixed-layout “Layout:
   Mixed”, and its round trip needs it — QT4 map-to-element-109, -120,
   element-to-map-594; the reading decided by internal record of 2026-11-16 and pinned in
   tools/fn40-check.lisp with an xs:string control); sequence, `An array
   whose members are single-entry maps'."
  (flet ((single-entry-map-p (member)
           (let ((m (%m2e-one member)))
             (and (xm:xdm-map-p m) (= (xm:map-size m) 1)))))
    (let ((members (coerce array 'list)))
      (cond ((equal layout "list")
             (and (getf entry :child)
                  (multiple-value-bind (child-uri child-local) (%e2m-eqname-parts (getf entry :child))
                    (every (lambda (member) (%m2e-matches-name-p member child-uri child-local options))
                           members))))
            ((equal layout "mixed")
             (every (lambda (member)
                      (let ((m (%m2e-one member)))
                        (or (and (not (consp m)) (%m2e-atomic-p m)) (single-entry-map-p m))))
                    members))
            ((equal layout "sequence") (every #'single-entry-map-p members))
            (t nil)))))

(defun %m2e-matches-layout-p (value layout entry uri options)
  "Whether VALUE is among the `Matching values' of LAYOUT
   (spec:fn-40#id-map-to-element-value “Reconstructing an element”), for an
   element in the namespace URI whose plan entry is ENTRY. `If the value of
   an element is #fn:null, it matches every layout'; `Wherever a value is
   expected, the empty sequence is treated as the zero-length string'
   (spec:fn-40#id-map-to-element-plan “Selecting a layout”); a longer
   sequence matches none. Asked by the value's kind: an atom
   (%M2E-ATOM-MATCHES-LAYOUT-P), a map (%M2E-MAP-MATCHES-LAYOUT-P), an
   array (%M2E-ARRAY-MATCHES-LAYOUT-P)."
  (let ((value (%m2e-one value))
        (layout (and layout (string-downcase layout))))
    (cond ((consp value) nil)
          ((%e2m-null-p value) t)
          ((xm:xdm-map-p value) (%m2e-map-matches-layout-p value layout entry uri options))
          ((%m2e-array-p value) (%m2e-array-matches-layout-p value layout entry options))
          (t (%m2e-atom-matches-layout-p value layout)))))

(defun %m2e-matches-name-p (value uri local options)
  "spec:fn-40#id-map-to-element-plan “Selecting a layout”: `A value matches
   an element name if it matches one of its candidate layouts, as defined in
   14.6.12.2 Reconstructing an element.'"
  (some (lambda (candidate)
          (%m2e-matches-layout-p value (car candidate) (cdr candidate) uri options))
        (%m2e-candidate-layouts uri local options)))

(defun %m2e-selected-layout (value uri local options)
  "The layout selected for VALUE, the value of the element URI LOCAL, as
   (LAYOUT . PLAN-ENTRY): spec:fn-40#id-map-to-element-plan “Selecting a
   layout”, `The first candidate layout that the value of an element
   matches is selected. If the value matches none of them, the function
   fails with a dynamic error [err:FOJS0009].' (QT4 map-to-element-156,
   -192, -197, -201, -203, -205, -206, -210 to -212, -214)."
  (let ((candidates (%m2e-candidate-layouts uri local options)))
    (or (find-if (lambda (candidate)
                   (%m2e-matches-layout-p value (car candidate) (cdr candidate) uri options))
                 candidates)
        (%m2e-refuse "the value of the element ~a matches none of its candidate layouts (~{~a~^, ~})"
                     local (mapcar #'car candidates)))))

(defun %m2e-children (key value uri options &key each-member)
  "The child elements an element key KEY: VALUE of a map value contributes,
   spec:fn-40#id-map-to-element-value “Reconstructing an element”, the
   record layout: `An element key contributes child elements named by the
   decoded key: one child per array member if the value is a non-empty
   array whose members all match the decoded name, and a single child
   otherwise' — matching as spec:fn-40#id-map-to-element-plan “Selecting a
   layout” defines it (%M2E-MATCHES-NAME-P). So an empty array is one child
   whose value is the empty array, and an array a member of which matches
   none of the name's candidate layouts is the value of one child. Under
   list-plus (EACH-MEMBER), `As for record, except that each member of the
   array contributes one child'. Until internal record of 2026-11-05 S1 every array gave one
   child per member, and none for an empty array, unless the plan assigned
   the name list layout."
  (multiple-value-bind (child-uri local prefix) (%m2e-name key uri nil options)
    (let ((item (%m2e-item value (format nil "the value of the element ~a" local))))
      (if (and (%m2e-array-p item)
               (or each-member
                   (and (plusp (length item))
                        (every (lambda (member) (%m2e-matches-name-p member child-uri local options))
                               item))))
          (loop for member across item
                do (%m2e-named-element child-uri local prefix member options))
          (%m2e-named-element child-uri local prefix item options)))))

(defun %m2e-map-content (map uri options &key each-member)
  "spec:fn-40#id-map-to-element-value “Reconstructing an element” for a map value, the record layout, which
   empty-plus, simple-plus and list-plus each reconstruct `As for record':
   `The entries of the map contribute to the element in order: An attribute
   key contributes an attribute … The content key contributes a text node,
   as for the simple layout, or a nilled marker. An element key contributes
   child elements named by the decoded key'. Each key's role is
   %M2E-KEY-ROLES'. Written here as attributes, then simple content or a
   nilled marker, then child elements, which is the same element:
   attributes have no order among the children, and `In maps, the content
   key may only have the value #fn:null, except for the simple-plus layout'
   (`A map with the content key and without element keys'), so simple
   content with child elements is err:FOJS0009."
  (let ((roles (%m2e-key-roles map options))
        (seen (list nil)))
    (loop for (role nil name value) in roles
          when (eq role :attribute)
            do (%m2e-attribute name value options seen))
    (let ((content (find :content roles :key #'first)))
      (when content
        (let ((value (%m2e-item (fourth content) "simple content")))
          (cond ((%e2m-null-p value) (%m2e-nil seen))
                ((find :element roles :key #'first)
                 (%m2e-refuse "simple content is combined with child elements"))
                (t (let ((text (%m2e-lexical value "simple content")))
                     (when (plusp (length text)) (nav:sink-text text))))))))
    (loop for (role key nil value) in roles
          when (eq role :element)
            do (%m2e-children key value uri options :each-member each-member))))

(defun %m2e-comment (value)
  (let ((text (xt:unwrap (%m2e-item value "a comment"))))
    (unless (and (stringp text) (not (search "--" text))
                 (not (and (plusp (length text)) (char= (char text (1- (length text))) #\-))))
      (%m2e-refuse "the comment ~s would not be well-formed" value))
    (nav:sink-comment text)))

(defun %m2e-processing-instruction (value)
  "A processing instruction from `a map with keys #target and #data';
   err:FOJS0009 when it `would not be well-formed (for example, an
   invalid processing-instruction target)'."
  (let* ((record (%m2e-item value "a processing instruction"))
         (target (and (xm:xdm-map-p record)
                      (xt:unwrap (%m2e-item (xm:map-lookup record "#target") "a target"))))
         (data (and (xm:xdm-map-p record)
                    (xt:unwrap (%m2e-item (xm:map-lookup record "#data") "the data")))))
    (unless (and (stringp target) (stringp data) (= (xm:map-size record) 2)
                 (xname:ncname-p target) (not (string-equal target "xml"))
                 (not (search "?>" data)))
      (%m2e-refuse "the processing instruction ~s does not have the required form" value))
    (nav:sink-processing-instruction target data)))

(defun %m2e-member-kind (member options)
  "What a member of an array value contributes (spec:fn-40#id-map-to-element-value “Reconstructing an element”, the
   mixed layout, `An array whose members are strings or single-entry
   maps'): :TEXT for a string (and here any atomic item); for a single-entry
   map, :COMMENT, :PROCESSING-INSTRUCTION, :NILLED, :ATTRIBUTE or :CHILD,
   with the entry's name (an attribute's without its marker) and value as
   second and third values — the entry's role %M2E-KEY-ROLES', as a member
   of an array. `A map with the content key contributes a nilled marker':
   the content key with another value is err:FOJS0009."
  (cond ((%m2e-atomic-p member) :text)
        ((not (and (xm:xdm-map-p member) (= (xm:map-size member) 1)))
         (%m2e-refuse "the array member ~s is neither an atomic item nor a single-entry map" member))
        (t (destructuring-bind (role key name value) (first (%m2e-key-roles member options :member t))
             (case role
               (:content
                (unless (%e2m-null-p (%m2e-item value "a nilled marker"))
                  (%m2e-refuse "the content key ~s of an array member has a value other than #fn:null" key))
                (values :nilled key value))
               (:element (values :child key value))
               (t (values role name value)))))))

(defun %m2e-array-content (array uri options)
  "spec:fn-40#id-map-to-element-value “Reconstructing an element”, the mixed layout (and sequence, `As for
   mixed'): `The members of the array contribute to the element in order'
   — a string a text node, an attribute key an attribute, the content key a
   nilled marker, #comment and #processing-instruction their nodes, an
   element key a child element — and `The function fails with a dynamic
   error [err:FOJS0009] if an attribute or the nilled marker follows a
   member that is not an attribute, or if two strings are adjacent'. Two
   adjacent atomic members of any type are refused here (the draft of 15
   September 2026's `two consecutive atomic members'). A member that is the
   empty sequence is the zero-length string (%M2E-ITEM), and a zero-length
   string writes no text node (QT4 map-to-element-224). Until internal record of 2026-11-05 S2
   an attribute or the nilled marker was taken wherever the array had it,
   as that draft's `its members contribute children (and attributes) in
   order' allowed; the draft of 28 October 2026 refuses one after content."
  (let ((members (map 'list (lambda (m) (%m2e-item m "an array member")) array))
        (seen (list nil))
        (content nil))
    ;; attributes and the nilled marker first: only attributes may precede
    ;; them
    (dolist (member members)
      (multiple-value-bind (kind name value) (%m2e-member-kind member options)
        (when (and content (member kind '(:attribute :nilled)))
          (%m2e-refuse "~:[the nilled marker~;the attribute ~:*~s~] follows a member that is not an attribute"
                       (and (eq kind :attribute) name)))
        (case kind
          (:attribute (%m2e-attribute name value options seen))
          (:nilled (%m2e-nil seen)))
        (unless (eq kind :attribute) (setf content t))))
    (loop for member in members
          for previous = nil then kind
          for kind = (multiple-value-bind (kind key value) (%m2e-member-kind member options)
                       (case kind
                         (:text
                          (when (eq previous :text)
                            (%m2e-refuse "the array has two consecutive atomic members"))
                          (let ((text (%m2e-lexical member "text content")))
                            (when (plusp (length text)) (nav:sink-text text))))
                         (:comment (%m2e-comment value))
                         (:processing-instruction (%m2e-processing-instruction value))
                         (:child (%m2e-element key value uri options)))
                       kind))))

(defun fn-ns:|map-to-element| (map &optional options)
  "fn:map-to-element($map as map(*)?, $options as map(*)? := {})
   as element()?  (spec:fn-40#func-map-to-element “fn:map-to-element”)

   `If $map is the empty sequence, the result is the empty sequence.'
   Otherwise the element spec:fn-40#id-converting-maps-to-elements “Converting maps to elements” reconstructs: `If the supplied
   map is not a single-entry map, the function fails with a dynamic error
   [err:FOJS0009]. Otherwise the single entry is processed: its key is
   decoded into the element name, and its value is interpreted as the
   content of that element'. The element is parentless."
  (let ((options (%e2m-options options "fn:map-to-element"))
        (item (if (and (consp map) (null (cdr map))) (car map) map)))
    (when item
      (unless (xm:xdm-map-p item)
        (coded-error "err:XPTY0004 — fn:map-to-element: not a map: ~s" item))
      (unless (= (xm:map-size item) 1)
        (%m2e-refuse "the map has ~d entries, not one" (xm:map-size item)))
      (let ((builder (nav:make-piece-builder)))
        (let ((nav:*sink* builder))
          (xm:do-map (key value item)
            (%m2e-element (xt:unwrap key) value nil options)))
        (setf (nav:pd-detached-top-p (nav:pb-document builder)) t)
        (first (nav:child-nodes (nav:piece-builder-root builder)))))))

;;; ------------------------------------------------------------------
;;; spec:fn-40#id-schema-based-conversion “Schema-based conversion” @section
;;; ------------------------------------------------------------------

(defun %e2m-node-type (node)
  "The schema type NODE's annotation names, or NIL."
  (let ((annotation (nav:type-annotation node)))
    (and (consp annotation)
         (%xsd-type-of-annotation (car annotation) (cdr annotation)))))

(defun %e2m-simple-type-of (type)
  "The simple type in which a node of TYPE carries its value: TYPE when it
   is simple, `T.{content type}.{simple type definition}' for a complex
   type with simple content, NIL otherwise."
  (and type (cl-xml-vocabularies/xsd:xsd-simple-content-type type)))

(defun %e2m-schema-list-p (node)
  "Is NODE `annotated as having either a simple type of {variety} list or
   a complex type with simple content of {variety} list' (
   spec:fn-40#element-and-attribute-content “Element and Attribute Content”)?"
  (let ((simple (%e2m-simple-type-of (%e2m-node-type node))))
    (and (typep simple 'cl-xml-vocabularies/xsd:xsd-simple-type)
         (eq (cl-xml-vocabularies/xsd:xsd-simple-type-variety simple) :list))))

(defun %e2m-atomized (node)
  "The typed value of the schema-validated NODE as a list of atomic
   items; :NONE when its type `does not allow atomization (specifically,
   a complex type with element-only content)'."
  (handler-case
      (let ((value (fn-ns:|data| node)))
        (if (listp value) value (list value)))
    (error () :none)))

(defun %e2m-facet-values (type kind)
  "The values TYPE's own facets give KIND — a list facet's for a list
   type, an atomic type's through its base chain."
  (let ((value (if (typep type 'cl-xml-vocabularies/xsd:xsd-list-type)
                   (cdr (assoc kind (cl-xml-vocabularies/xsd:xsd-list-type-facets type)))
                   (cl-xml-vocabularies/xsd:xsd-facet-effective type kind))))
    (if (listp value) value (list value))))

(defun %e2m-zero-length-p (type)
  "zeroLength(ST) of spec:fn-40#id-schema-based-conversion “Schema-based conversion”: `a length or maxLength facet whose
   value is 0 (zero)' on a list or atomic type; on an atomic type also `an
   enumeration facet constraining the value to be zero-length' or `a
   pattern facet with the value \"\"'."
  (and (typep type 'cl-xml-vocabularies/xsd:xsd-simple-type)
       (member (cl-xml-vocabularies/xsd:xsd-simple-type-variety type) '(:list :atomic))
       (or (member 0 (%e2m-facet-values type :length))
           (member 0 (%e2m-facet-values type :max-length))
           (and (eq (cl-xml-vocabularies/xsd:xsd-simple-type-variety type) :atomic)
                (let ((enumeration (%e2m-facet-values type :enumeration))
                      (pattern (%e2m-facet-values type :pattern)))
                  (or (and enumeration (every (lambda (v) (equal v "")) enumeration))
                      (and pattern (every (lambda (v) (equal v "")) pattern))))))))

(defun %e2m-child-cardinalities (particle scale)
  "(values CARDINALITIES WILDCARD-P) for the content model PARTICLE:
   `the expanded names of the element declaration terms within
   T.{content type}.{particle}, expanded recursively, and for each one,
   the maximum number of occurrences of elements with that name, computed
   using the value of the {maxOccurs} property of the particles at each
   level, taking the value unbounded as positive infinity' (
   spec:fn-40#id-schema-based-conversion “Schema-based conversion”). An alist of (PLAN-KEY . MAXIMUM), MAXIMUM a number or
   :UNBOUNDED; SCALE is the product of the enclosing particles'."
  (let* ((term (and particle (cl-xml-vocabularies/xsd:particle-term particle)))
         (own (and particle (cl-xml-vocabularies/xsd:particle-max-occurs particle)))
         (scale (if (or (eq scale :unbounded) (eq own :unbounded)) :unbounded (* scale (or own 1)))))
    (cond ((null term) (values '() nil))
          ((typep term 'cl-xml-vocabularies/xsd:xsd-wildcard) (values '() t))
          ((typep term 'cl-xml-vocabularies/xsd:xsd-element-decl)
           (let ((q (cl-xml-vocabularies/xsd:element-decl-qname term)))
             (values (list (cons (%e2m-eqname (or (cl-xml-vocabularies/xsd:qname-namespace q) "")
                                              (cl-xml-vocabularies/xsd:qname-local q))
                                 scale))
                     nil)))
          (t (let ((all '()) (wildcard nil))
               (dolist (inner (cl-xml-vocabularies/xsd:model-group-particles term))
                 (multiple-value-bind (cardinalities wild) (%e2m-child-cardinalities inner scale)
                   (setf wildcard (or wildcard wild))
                   (loop for (name . maximum) in cardinalities
                         for seen = (assoc name all :test #'string=)
                         do (cond ((null seen) (setf all (append all (list (cons name maximum)))))
                                  ((or (eq maximum :unbounded) (eq (cdr seen) :unbounded))
                                   (setf (cdr seen) :unbounded))
                                  (t (incf (cdr seen) maximum))))))
               (values all wildcard))))))

(defun %e2m-element-only-entry (type plus)
  "The entry of a complex type with an element-only content model
   (spec:fn-40#id-schema-based-conversion “Schema-based conversion”): a list layout when there are no wildcards and
   `$childCardinalities contains a single entry, and that entry has a
   cardinality greater than one'; record when `every entry in
   $childCardinalities has a cardinality of one'; `Otherwise, the
   selected layout is sequence'. A content model with no element
   declaration and no wildcard has nothing to lay out and is treated as
   the empty variety."
  (multiple-value-bind (cardinalities wildcard)
      (%e2m-child-cardinalities (cl-xml-vocabularies/xsd:xsd-complex-type-content-model type) 1)
    (cond ((and (null cardinalities) (not wildcard))
           (list :layout (if plus "empty-plus" "empty") :child nil :type nil))
          ((and (not wildcard) (null (cdr cardinalities))
                (not (eql (cdr (first cardinalities)) 1)))
           (list :layout (if plus "list-plus" "list") :child (car (first cardinalities)) :type nil))
          ((and (not wildcard) (every (lambda (c) (eql (cdr c) 1)) cardinalities))
           (list :layout "record" :child nil :type nil))
          (t (list :layout "sequence" :child nil :type nil)))))

(defun %e2m-schema-entry (element)
  "The schema-determined layout of the validated ELEMENT, by its type
   annotation T (spec:fn-40#id-schema-based-conversion “Schema-based conversion”). No type is prescribed: the atomized
   value of a validated node keeps its type (spec:fn-40#element-and-attribute-content “Element and Attribute Content”: `In all
   other cases AV is used as is, retaining its type'), which is already
   the boolean, integer, decimal or double spec:fn-40#id-schema-based-conversion “Schema-based conversion” would select
   for it.
   An annotation the in-scope schemas do not resolve leaves the element
   to the rules for an untyped one."
  (let* ((type (%e2m-node-type element))
         (complex (typep type 'cl-xml-vocabularies/xsd:xsd-complex-type))
         (plus (and complex
                    (or (cl-xml-vocabularies/xsd:effective-attribute-uses type)
                        (cl-xml-vocabularies/xsd:effective-attribute-wildcard type))))
         (variety (and complex (cl-xml-vocabularies/xsd:xsd-complex-type-content-type type))))
    (cond ((null type) (%e2m-inferred-entry (list element)))
          ((eq variety :empty)
           (list :layout (if plus "empty-plus" "empty") :child nil :type nil))
          ((eq variety :element-only) (%e2m-element-only-entry type plus))
          ((eq variety :mixed) (list :layout "mixed" :child nil :type nil))
          ((%e2m-zero-length-p (%e2m-simple-type-of type))
           (list :layout (if plus "empty-plus" "empty") :child nil :type nil))
          (t (list :layout (if plus "simple-plus" "simple") :child nil :type nil)))))
