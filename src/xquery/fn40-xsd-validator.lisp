;;;; fn40-xsd-validator.lisp — fn:xsd-validator (spec:fn-40#func-xsd-validator “fn:xsd-validator”).
;;;;
;;;; WHICH DRAFT. specs/functions-and-operators-40.xml, the QT4 CG Editor's
;;;; Draft of 15 September 2026. Here in src/xquery, beside the validate
;;;; expression (EVAL-VALIDATE), because the function is that expression
;;;; with two differences: the schema is assembled when the function is
;;;; called and kept by the function item it answers, and an invalid
;;;; operand is a record, not err:XQDY0027. One assessment for both:
;;;; XSLT::VALIDATE-DOCUMENT-APPLYING-DEFAULTS over XSD:VALIDATE-INSTANCE.
;;;;
;;;; THE RESULT RECORD is an ordinary map of three entries, always present:
;;;;   is-valid       no violation among XSD:VALIDATE-INSTANCE's two lists
;;;;                  (element and document level), and — strict — a
;;;;                  top-level declaration for the root
;;;;                  (XSD:FIND-ELEMENT-DECLARATION)
;;;;   typed-node     the validated copy, annotated through the piece
;;;;                  table's type column (XSLT::SCHEMA-VALIDATION-ANNOTATE-HOOK)
;;;;   error-details  one map per violation: `message', the validator's
;;;;                  text, and `node', the operand

(in-package #:cl-xml-vocabularies/xquery)

(defparameter +xsd-validator-options+
  '("trust-external" "use-imported-schema" "schema" "target-namespace"
    "schema-location" "use-xsi-schema-location" "xsd-version"
    "validation-mode" "type" "return-typed-node" "return-error-details")
  "The options spec:fn-40#func-xsd-validator “fn:xsd-validator” describes.")

(defparameter +xsd-validator-modes+
  '(("strict" . :strict) ("lax" . :lax) ("by-type" . :by-type))
  "The values of `validation-mode' (spec:fn-40#func-xsd-validator “fn:xsd-validator”).")

(defun xsd-validator-located-schema (location)
  "The xs:schema element of the schema document at LOCATION, read as
   fn:doc reads a document — `Any relative URIs are resolved relative to
   the base URI of the function call.'"
  (let ((doc (fn-ns:|doc| (coerce-to-text-string location))))
    (find :element (dom:child-nodes doc) :key #'dom:node-type)))

(defun xsd-validator-supplied-schemas (options)
  "The vocabularies of the `schema' and `schema-location' options, walked
   into a vocabulary scope of their own, as (values VOCABULARIES SCOPE);
   NIL when neither option is given. `Schemas loaded using this function
   … are not added to the static context and have no effect on any other
   validation episodes' — so not into the query's scope, which the new
   one only reads through for what an in-scope schema imports.
   err:FODC0015 `if it is not possible to assemble a valid and consistent
   schema'."
  (assembled-schema-roots
   ;; each option converted to its declared type by the converter every option shares
   ;; (FN::%OPTION-COERCED): schema `element(xs:schema)*' (an array, a string, a document
   ;; or another element XPTY0004), schema-location `xs:anyURI*' (a string cast, an array its
   ;; members, a number XPTY0004). Until 2026-12-06 both were read as they came, and a value
   ;; of the wrong type was FODC0015, FODC0002 or XTDE0000 (internal record of 2026-12-06, decision of 2026-12-06)
   (append (sequence-of (fn::%option-coerced options "schema" "element(xs:schema)*"
                                              "fn:xsd-validator"))
           (mapcar #'xsd-validator-located-schema
                   (sequence-of (fn::%option-coerced options "schema-location" "xs:anyURI*"
                                                     "fn:xsd-validator"))))
   :FODC0015 "fn:xsd-validator"))

(defun assembled-schema-roots (roots code function)
  "The xs:schema elements ROOTS walked into a vocabulary scope of their
   own, as (values VOCABULARIES SCOPE) — NIL for no ROOTS. The new scope
   reads through to the query's (XSD:*VOCABULARY-SCOPE*) for what an
   in-scope schema imports, and adds nothing to it. A schema that cannot be
   assembled is the error CODE, naming FUNCTION. The roots are ONE schema
   walk (XSD:CALL-WITH-ONE-SCHEMA-WALK), judged when the last is in: until
   internal record of 2026-11-24 (decision of 2026-11-24) each root was judged alone, and one naming what
   a later root declares refused the whole assembly."
  (let ((outer cl-xml-vocabularies/xsd:*vocabulary-scope*))
    (when roots
      (let* ((scope (cl-xml-vocabularies/xsd:make-vocabulary-scope))
             (vocabularies
               (let ((cl-xml-vocabularies/xsd:*vocabulary-scope* scope))
                 (handler-case (cl-xml-vocabularies/xsd:call-with-one-schema-walk
                                (lambda () (mapcar #'cl-xml-vocabularies/xsd:walk-xsd-element roots)))
                   (error (c)
                     (eval::eval-error code "~A: the schema cannot be assembled: ~A" function c))))))
        (when outer
          (maphash (lambda (uri vocabulary)
                     (unless (gethash uri scope) (setf (gethash uri scope) vocabulary)))
                   outer))
        (values vocabularies scope)))))

(defun assembled-schema-type (uri local vocabularies)
  "The type definition Q{URI}LOCAL names among VOCABULARIES — an xs: type
   from the built-in registry — or NIL."
  (if (equal uri eval::+xsd-namespace-uri+)
      (cl-xml-vocabularies/xsd:find-type cl-xml-vocabularies/xsd:*builtin-registry*
                                         (cl-xml-vocabularies/xsd:make-qname uri local))
      (loop for vocabulary in vocabularies
            for found = (and (equal uri (cl-xml-vocabularies/xsd:xsd-vocabulary-uri vocabulary))
                             (cl-xml-vocabularies/xsd:find-type
                              (cl-xml-vocabularies/xsd:xsd-vocabulary-registry vocabulary)
                              (cl-xml-vocabularies/xsd:make-qname uri local)))
            when found return found)))

(defun xsd-validator-type (qname vocabularies)
  "The type definition the `type' option names — `The type must be present
   in the assembled schema' — else err:XQST0104, the validate expression's
   code for a type that is not."
  (let ((uri (or (fn::xpath-qname-namespace qname) ""))
        (local (fn::xpath-qname-local-name qname)))
    (or (assembled-schema-type uri local vocabularies)
        (eval::eval-error :XQST0104 "fn:xsd-validator: no type Q{~A}~A in the assembled schema" uri local))))

(defun xsd-validator-mode (options type)
  "The validation mode: the `validation-mode' option, else `strict … is the
   default when the type option is absent' and `by-type … the default when
   the type option is present'."
  ;; `Type: xs:string', converted (FN::%OPTION-STRING): () XPTY0004, ['lax'] lax, a map
  ;; FOTY0013; until 2026-12-06 () was the default (internal record of 2026-12-06)
  (let* ((value (fn::%option-string options "validation-mode" "fn:xsd-validator"))
         (mode (and value (cdr (assoc value +xsd-validator-modes+
                                      :test #'string=)))))
    (cond ((and value (null mode))
           (eval::eval-error :XPTY0004 "fn:xsd-validator: validation-mode is strict, lax or by-type, not ~S" value))
          ((and (eq mode :by-type) (null type))
           (eval::eval-error :XPTY0004 "fn:xsd-validator: validation-mode by-type needs the type option"))
          (mode)
          (type :by-type)
          (t :strict))))

(defun xsd-validator-operand (target)
  "TARGET as the one node V validates, NIL for the empty sequence. `The
   required type of $target is (document-node(*) | element() |
   attribute())?' — err:XPTY0004 otherwise; and document-node(*) is, by
   spec:xpath-40#node-types “Node Types”, a document `whose children comprise (in any order)
   zero or more comment and processing instruction nodes, zero text nodes,
   and exactly one element node'."
  (let* ((items (sequence-of target))
         (node (first items)))
    (cond ((null items) nil)
          ((not (and (null (rest items)) (dom:node-p node)
                     (member (dom:node-type node) '(:document :element :attribute))))
           (eval::eval-error :XPTY0004 "fn:xsd-validator: the validator takes one document, element or attribute node"))
          ((and (eq (dom:node-type node) :document)
                (let ((kinds (mapcar #'dom:node-type (dom:child-nodes node))))
                  (not (and (= 1 (count :element kinds))
                            (every (lambda (kind) (member kind '(:element :comment :processing-instruction)))
                                   kinds)))))
           (eval::eval-error :XPTY0004 "fn:xsd-validator: a document node must hold exactly one element and no text"))
          (t node))))

(defun xsd-validator-attribute-type (attribute vocabularies mode type)
  "The simple type the attribute operand is validated against, as (values
   TYPE VIOLATION): the governing TYPE by-type, else the type of `the
   element or attribute declaration for the operand node' — which strict
   says `must exist' and lax uses `if it exists'. spec:fn-40#xsd-validation “XSD validation” defines
   the validation by a synthesized element declaring `<xs:attribute
   ref=\"A\"/>', A the attribute's name: a top-level declaration, the one
   XSD:FIND-ATTRIBUTE-DECLARATION finds."
  (let ((declaration (and (null type)
                          (cl-xml-vocabularies/xsd:find-attribute-declaration
                           (dom:namespace-uri attribute) (dom:local-name attribute) vocabularies))))
    (cond (type (values type nil))
          (declaration (values (cl-xml-vocabularies/xsd:attribute-decl-type declaration) nil))
          ((eq mode :strict) (values nil "no top-level declaration for the attribute"))
          (t (values nil nil)))))

(defun xsd-validator-attribute-violation (attribute type)
  "Why the attribute operand is not valid against TYPE, or NIL. `a
   parentless attribute is considered to be invalid against' a type
   `derived from xs:QName or xs:NOTATION' (spec:fn-40#xsd-validation “XSD validation”); a complex
   type is no type for an attribute; else the lexical value decides
   (XSD:VALIDATE-VALUE-AGAINST-TYPE)."
  (cond ((typep type 'cl-xml-vocabularies/xsd:xsd-complex-type)
         "an attribute cannot be validated against a complex type")
        ((eval::namespace-sensitive-schema-type-p type)
         "a parentless attribute is invalid against a namespace-sensitive type")
        (t (multiple-value-bind (valid kind)
               (cl-xml-vocabularies/xsd:validate-value-against-type (dom:string-value attribute) type)
             (unless valid
               (format nil "the attribute's value ~S is not valid: ~A"
                       (dom:string-value attribute) kind))))))

(defun xsd-validator-assess-attribute (attribute vocabularies mode type)
  "The attribute operand assessed, as XSD-VALIDATOR-ASSESS answers: the
   copy `retaining its type annotation', through the annotation port every
   validation seam uses."
  (multiple-value-bind (type violation)
      (xsd-validator-attribute-type attribute vocabularies mode type)
    (let* ((violation (or violation (and type (xsd-validator-attribute-violation attribute type))))
           ;; its [schema normalized value], when it is valid: XDM 3.1 §6.3.4
           ;; Construction from a PSVI (internal record of 2026-12-04)
           (value (if (and type (null violation))
                      (cl-xml-vocabularies/xsd:schema-normalized-value (dom:string-value attribute) type)
                      (dom:string-value attribute)))
           ;; a parentless attribute of the same name and that value, built as
           ;; a computed attribute constructor builds one
           ;; (EVAL-ATTRIBUTE-CONSTRUCTOR): XSLT::DEEP-COPY-ITEM answers
           ;; the attribute ITSELF, which annotating would then alter
           (copy (build-detached
                  (lambda ()
                    (dom:sink-attribute (dom:namespace-uri attribute) (dom:local-name attribute)
                                        (let* ((name (dom:qualified-name attribute))
                                               (colon (position #\: name)))
                                          (and colon (subseq name 0 colon)))
                                        value))
                  :attribute t)))
      (when (and type (null violation))
        (let ((name (cl-xml-vocabularies/xsd:xsd-type-qname type)))
          (funcall (xslt::schema-validation-annotate-hook) copy
                   (cl-xml-vocabularies/xsd:qname-namespace name)
                   (cl-xml-vocabularies/xsd:qname-local name))))
      (values copy (and violation (list violation))))))

(defun xsd-validator-assess (node vocabularies mode type)
  "NODE assessed, as (values TYPED-NODE VIOLATIONS): a validated deep copy
   and the list of the validator's messages, empty when it is valid.
   Strict: `the root element information item in the Infoset must either:
   have a name that matches a top-level element declaration in the
   effective schema, or have an xsi:type attribute whose value matches the
   name of a top-level type definition in the effective schema. If there
   is no such element declaration or type definition, the element is
   assessed as invalid' (spec:fn-40#xsd-validation “XSD validation”) — XSD:VALIDATE-INSTANCE's own
   strict rule, a violation in its list (measured 2026-10-14: a clause
   here saying it again was inert).
   The document-level list is the validator's for a document operand
   alone: `If the operand node is an element node, the validation rules
   named \"Validation Root Valid (ID/IDREF)\" are not applied.'
   An element lax descent reaches with no declaration is annotated
   xs:anyType (XSD:*ANNOTATE-NOT-KNOWN-ELEMENTS*, bound here):
   spec:fn-40#xsd-validation “XSD validation”, `any element information
   items whose validity property is notKnown are converted into element
   nodes with type annotation xs:anyType'; its attribute, `xs:untypedAtomic'
   in the same sentence, is what the validator leaves. fn:doc's and
   fn:parse-xml's xsd-validation option assess here too
   (PARSED-DOCUMENT-XSD-VALIDATED), and so annotate the same (internal record of 2026-12-07)."
  (if (eq (dom:node-type node) :attribute)
      (xsd-validator-assess-attribute node vocabularies mode type)
      (multiple-value-bind (result element-violations root-found-p document-violations)
          ;; a notKnown element is xs:anyType, as at the validate expression
          ;; (EVAL-VALIDATE; internal record of 2026-12-07)
          (let ((cl-xml-vocabularies/xsd:*annotate-not-known-elements* t))
            (xslt::validate-document-applying-defaults
             (xslt::deep-copy-item node) vocabularies
             :mode (if (eq mode :lax) :lax :strict)
             :type type))
        (declare (ignore root-found-p))
        (values result (validation-root-violations element-violations document-violations)))))

(defun xsd-validation-result (node typed violations typed-node-p details-p)
  "The record V answers (spec:fn-40#func-xsd-validator “fn:xsd-validator”): `is-valid … is always present';
   `typed-node … is empty unless (a) the option return-typed-node was set
   (explicitly or implicitly) to true, and (b) the value of the is-valid
   field is true'; `error-details … is empty unless (a) the option
   return-error-details was set to true, and (b) the supplied document was
   found to be invalid.'"
  (xm:map-from-pairs
   (list (cons "is-valid" (xt:xpath-bool (null violations)))
         (cons "typed-node" (and typed-node-p (null violations) typed))
         (cons "error-details"
               (and details-p
                    (mapcar (lambda (message)
                              (xm:map-from-pairs (list (cons "message" message) (cons "node" node))))
                            violations))))))

(defun fn-ns:|xsd-validator| (&optional options)
  "fn:xsd-validator($options as map(*)? := {})
   as fn((document-node(*) | element() | attribute())?)
      as fn:validation-result-record?  (spec:fn-40#func-xsd-validator “fn:xsd-validator”)

   `Given an XSD schema, delivers a function item that can be invoked to
   validate a document, element, or attribute node against this schema.'
   The schema is assembled HERE, once — `The function is designed to
   separate the process of assembling a schema from the process of
   performing instance validation' — from `the schema components
   available in the static context of the function call'
   (EVAL:*IN-SCOPE-SCHEMA-VOCABULARIES*, unless use-imported-schema is
   false) and the documents of the schema and schema-location options."
  (let* ((options (let ((map (fn::%options-map options +xsd-validator-options+ "fn:xsd-validator")))
                    ;; target-namespace (`xs:anyURI*') and xsd-version (`xs:decimal') change
                    ;; nothing here, but the value given is converted all the same, so one the
                    ;; conversion refuses is its error, never a silent accept (internal record of 2026-12-06, as
                    ;; internal record of 2026-12-06 did for fn:transform's cache; until 2026-12-06 neither was read)
                    (fn::%option-coerced map "target-namespace" "xs:anyURI*" "fn:xsd-validator")
                    (fn::%option-coerced map "xsd-version" "xs:decimal" "fn:xsd-validator")
                    map))
         (imported (and (fn::%option-boolean options "use-imported-schema" "fn:xsd-validator" t)
                        eval:*in-scope-schema-vocabularies*))
         (typed-node-p (fn::%option-boolean options "return-typed-node" "fn:xsd-validator" t))
         (details-p (fn::%option-boolean options "return-error-details" "fn:xsd-validator" nil)))
    (multiple-value-bind (supplied scope) (xsd-validator-supplied-schemas options)
      (let* ((scope (or scope cl-xml-vocabularies/xsd:*vocabulary-scope*))
             ;; handed over HERE, where the schema is assembled: a keyref
             ;; still pending is judged now, a refusal err:FODC0015 as one
             ;; met walking the schema option's roots is (internal record of 2026-11-14,
             ;; decision of 2026-11-09)
             (vocabularies (let ((cl-xml-vocabularies/xsd:*vocabulary-scope* scope))
                             (handler-case
                                 (cl-xml-vocabularies/xsd:judge-handed-over-keyrefs
                                  (schema-import-closure (append imported supplied)))
                               (dom:skipped-rec-feature-refused (c)
                                 (eval::eval-error :FODC0015 "fn:xsd-validator: the schema cannot be assembled: ~A" c)))))
             ;; `Type: xs:QName?', converted (FN::%OPTION-COERCED): [q] is q, an
             ;; xs:untypedAtomic XPTY0117, a string XPTY0004; until 2026-12-06 any value
             ;; reached XSD-VALIDATOR-TYPE, a Lisp error for all but a QName (internal record of 2026-12-06)
             (type-name (let ((v (fn::%option-coerced options "type" "xs:QName?" "fn:xsd-validator")))
                          (xt:unwrap (if (consp v) (car v) v))))
             (type (and type-name (xsd-validator-type type-name vocabularies)))
             (mode (xsd-validator-mode options type)))
        (fn:make-xpath-function-item
         :arity 1 :param-types nil :return-type nil
         :body (lambda (target)
                 (let ((node (xsd-validator-operand target))
                       (cl-xml-vocabularies/xsd:*vocabulary-scope* scope))
                   (when node
                     (multiple-value-bind (typed violations)
                         (xsd-validator-assess node vocabularies mode type)
                       (xsd-validation-result node typed violations typed-node-p details-p))))))))))

;;; fn:doc's and fn:parse-xml's xsd-validation option (spec:fn-40#func-doc “fn:doc”, F&O
;;; 4.0 spec:fn-40#func-parse-xml “fn:parse-xml”): `The effect of requesting validation is the same as
;;; invoking the doc function without validation, and then applying an
;;; XQuery validate expression to the result, with corresponding options' —
;;; the assessment fn:xsd-validator makes (XSD-VALIDATOR-ASSESS), with the
;;; options' own codes: FODC0008 for a type the static context does not
;;; have, FODC0014 for an invalid document. Installed into
;;; FN::*XSD-VALIDATION-HOOK* below (item 03, 2026-10-20).

(defun xsd-validation-option-type (xsd vocabularies function)
  "The type definition the xsd-validation value XSD, `type EQName', names
   among VOCABULARIES. A prefix resolves in the static namespaces of the
   call (DOM:RESOLVE-LEXICAL-QNAME), an unprefixed name in the default
   element namespace, as a validate expression's does
   (VALIDATE-TYPE-DEFINITION). err:FODC0008 `if it does not identify a type
   that is present in the static context', or the prefix is unbound."
  (let* ((name (string-trim " " (subseq xsd 5)))
         (resolved (if (search "Q{" name :end2 (min 2 (length name)))
                       name
                       (dom:resolve-lexical-qname name)))
         (close (and (search "Q{" resolved :end2 (min 2 (length resolved)))
                     (position #\} resolved)))
         (uri (cond (close (subseq resolved 2 close))
                    ((position #\: resolved) nil)
                    (t (or dom:*default-element-namespace* ""))))
         (local (if close (subseq resolved (1+ close)) resolved)))
    (or (and uri (assembled-schema-type uri local vocabularies))
        (eval::eval-error :FODC0008 "~A: the xsd-validation type ~S is not a type in the static context"
                          function name))))

(defun xsi-schema-locations (doc)
  "The schema documents DOC's xsi:schemaLocation (every second token) and
   xsi:noNamespaceSchemaLocation attributes name, as absolute URIs resolved
   against the base URI of the element carrying each (fn:base-uri)."
  (let ((xsi "http://www.w3.org/2001/XMLSchema-instance")
        (locations '()))
    (fn::walk-all-nodes
     doc
     (lambda (node)
       (when (eq (dom:node-type node) :element)
         (dolist (attribute (dom:attributes node))
           (when (equal (dom:namespace-uri attribute) xsi)
             (let ((tokens (uiop:split-string (dom:string-value attribute)
                                              :separator '(#\Space #\Tab #\Newline #\Return))))
               (setf tokens (remove "" tokens :test #'string=))
               (dolist (location (cond ((equal (dom:local-name attribute) "noNamespaceSchemaLocation")
                                        tokens)
                                       ((equal (dom:local-name attribute) "schemaLocation")
                                        (loop for (nil location) on tokens by #'cddr
                                              when location collect location))))
                 ;; fn:base-uri, the base as a URI: DOM:BASE-URI may be a
                 ;; file path, which fn:resolve-uri refuses (FORG0002); a
                 ;; document fn:parse-xml has not yet stamped has none, and
                 ;; resolves against the static base (QT4 parse-xml-440)
                 (pushnew (coerce-to-text-string
                           (let ((base (coerce-to-text-string (fn-ns:|base-uri| node))))
                             (if (plusp (length base))
                                 (fn-ns:|resolve-uri| location base)
                                 (fn-ns:|resolve-uri| location))))
                          locations :test #'string=))))))))
    (nreverse locations)))

(defvar *xsd-validated-documents* (host:make-hash-table* :test #'eq :weakness :key :synchronized t)
  "A parsed document -> ((KEY . COPY) …), the validated copies
   PARSED-DOCUMENT-XSD-VALIDATED made of it, KEY the option values and the
   in-scope schemas they were made under. fn:doc's stable: `two calls on
   this function within the same execution scope return the same document
   node if … the same values for the other options are supplied to both
   calls' (spec:fn-40#func-doc “fn:doc”). Weak on the document.")

(defun parsed-document-xsd-validated (doc xsd use-xsi function)
  "DOC, a document fn:doc or fn:parse-xml parsed, validated as the
   xsd-validation value XSD asks (\"strict\", \"lax\", `type EQName'), against
   the static context's schemas (EVAL:*IN-SCOPE-SCHEMA-VOCABULARIES*) and —
   USE-XSI — the schemas its xsi: attributes name: the validated copy, made
   once per document and options (*XSD-VALIDATED-DOCUMENTS*). err:FODC0014
   `if XSD validation is carried out during XML parsing, and the supplied
   content is not valid against the relevant XSD schema'; schemas named by
   xsi: that cannot be assembled are that invalidity too (fn:xsd-validator's
   rule: `this is treated as an invalidity, not as a dynamic error')."
  (let* ((key (list xsd use-xsi eval:*in-scope-schema-vocabularies*))
         (hit (assoc key (gethash doc *xsd-validated-documents*) :test #'equal)))
    (if hit
        (cdr hit)
        (multiple-value-bind (supplied scope)
            (and use-xsi
                 (assembled-schema-roots (mapcar #'xsd-validator-located-schema (xsi-schema-locations doc))
                                         :FODC0014 function))
          (let* ((scope (or scope cl-xml-vocabularies/xsd:*vocabulary-scope*))
                 (cl-xml-vocabularies/xsd:*vocabulary-scope* scope)
                 (vocabularies (schema-import-closure
                                (append eval:*in-scope-schema-vocabularies* supplied)))
                 (type (and (> (length xsd) 5) (string= "type " xsd :end2 5)
                            (xsd-validation-option-type xsd vocabularies function)))
                 (mode (cond (type :by-type) ((string= xsd "lax") :lax) (t :strict))))
            (multiple-value-bind (typed violations) (xsd-validator-assess doc vocabularies mode type)
              (when violations
                (eval::eval-error :FODC0014 "~A: the document is not valid against the XSD schema:~{~%  ~A~}"
                                  function violations))
              (push (cons key typed) (gethash doc *xsd-validated-documents*))
              typed))))))

(setf fn::*xsd-validation-hook* 'parsed-document-xsd-validated)
