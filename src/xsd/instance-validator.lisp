;;;; instance-validator.lisp — validate an instance against imported
;;;; schemas, annotating as it goes.
;;;;
;;;; Schema-aware slice 3 (narrative/schema-aware-2026-08). The
;;;; consumer of everything the earlier slices laid down: element
;;;; declarations resolved through the finalised vocabularies,
;;;; simple content through parse-typed-content's facet machinery,
;;;; and — where the caller supplies an annotate hook — type
;;;; annotations written through the slice-1 column ports.
;;;;
;;;; DECLARED v1 SCOPE, chosen over the full XSD validation episode
;;;; and recorded here so the gap is a statement rather than a
;;;; surprise:
;;;;
;;;;   ENFORCED (v2 as of arc 3, 2026-08-20): global element
;;;;   declaration lookup (strict vs lax); attribute presence AND
;;;;   values against their simple types' full facet chains (lists
;;;;   included — items validated per item-type, length facets
;;;;   counting items); simple content likewise; element content
;;;;   matched against the REAL content model — occurrence counts,
;;;;   particle order, sequence/choice/all, wildcards with their
;;;;   namespace constraints and processContents modes — by a
;;;;   deterministic first-set-guided interpreter over the particle
;;;;   tree (UPA is precisely the guarantee that no backtracking is
;;;;   ever needed: at any point at most one particle can accept the
;;;;   next element); substitution groups (a member element satisfies
;;;;   its head's slot and validates against its OWN declaration);
;;;;   xsi:type overrides (resolved against the element's in-scope
;;;;   namespaces; unknown = violation); xsi:nil on nillable
;;;;   declarations (content must be empty); xs:anyType-typed
;;;;   elements accept anything with their subtree validated laxly;
;;;;   :empty admits nothing but whitespace; recursion throughout.
;;;;
;;;;   ALSO ENFORCED (later in arc 3): xs:unique and xs:key over the
;;;;   child-step/@attribute XPath subset (a constraint using more
;;;;   than that is DROPPED whole — XSD makes uniqueness checking a
;;;;   SHOULD, so skipping is conformant where mis-checking is not);
;;;;   xs:keyref since 2026-10-14 — all three in identity-constraints.lisp.
;;;;
;;;;   NOT YET: default/fixed value application; xs:redefine; xsi:type
;;;;   derivation-validity checking (an xsi:type naming ANY known
;;;;   type is accepted — that it derives from the declared type is
;;;;   not verified); xs:anyAttribute. Each becomes a verse when a
;;;;   corpus case demands it — the Saxon-EE trial licence
;;;;   (requested, pending) is the arbitration for exactly these
;;;;   corners.
;;;;
;;;; FAIL-SLOW: the validator collects every violation rather than
;;;; stopping at the first — the guard-set discipline (see
;;;; src/issue-collector) that the XSD side already follows. The
;;;; XSLT seam decides what a non-empty list MEANS (strict = error,
;;;; lax never produces missing-declaration violations at all).

(in-package #:cl-xml-vocabularies/xsd)

(defparameter +xsi-uri+ "http://www.w3.org/2001/XMLSchema-instance")

(defun xsd-builtin-ancestor-local-name (type)
  "The nearest ancestor of TYPE (self included) named in the XS
   namespace with a lexical parser — the dispatch key XS-BUILTIN-
   PARSER wants. NIL when the chain never reaches one — which is
   exactly what happens for list and union types (their base is
   anySimpleType, which has no lexical parser of its own): a real
   refusal rather than a silent pass, since list/union facet
   validation is not yet built (arc 1's declared gap, still open when
   arc 2 needed this same lookup — see narrative/schema-aware-
   2026-08)."
  (loop for current = type then (xsd-type-base current)
        while current
        for q = (xsd-type-qname current)
        when (and q
                  (equal (qname-namespace q)
                         "http://www.w3.org/2001/XMLSchema")
                  (xs-builtin-parser (qname-local q)))
          return (qname-local q)))

(defvar *annotating-vocabularies* '()
  "Every vocabulary VALIDATE-INSTANCE has annotated a document with,
   most recent first, no duplicates. A node's type annotation names a
   type by expanded name; the type OBJECT lives in the vocabulary that
   validated the node, which a stylesheet that imports no schema
   cannot reach through its static context — and the annotation is a
   property of the node, not of the stylesheet reading it (XSLT30TS
   notation-0303/0501: no xsl:import-schema, `distinct-values' over
   NOTATION attributes answered strings). The eval layer's annotation
   resolver consults this list after the in-scope schemas.")

(defun type-derived-from-qname-or-notation-p (type)
  "True iff TYPE's base chain passes through xs:QName or xs:NOTATION.
   The XTTE1545 guard (XSLT 3.0 §25.4.1): those two primitives need
   namespace context to resolve their lexical form, which a freshly
   constructed, still-parentless attribute node does not have — so an
   attribute can never legally be validated against such a type, no
   matter which of type= or validation= asked for it."
  (loop for current = type then (xsd-type-base current)
        while current
        for q = (xsd-type-qname current)
        thereis (and q (equal (qname-namespace q)
                              "http://www.w3.org/2001/XMLSchema")
                     (member (qname-local q) '("QName" "NOTATION")
                             :test #'equal))))

(defun type-derived-from-notation-p (type)
  "True iff TYPE's base chain reaches the builtin xs:NOTATION — by
   IDENTITY against the registry's own object, not by spelling (the
   type-spelling guard's rule: a name is decided where it is
   defined). The eval layer asks this to give a qualified-name value
   its NOTATION kind (XSLT30TS notation set, 2026-09-05)."
  (let ((notation (find-type *builtin-registry* (xs-qname "NOTATION"))))
    (and notation
         (loop for current = type then (xsd-type-base current)
               while current
               thereis (eq current notation)))))

(defun qname-lexical-complaint (s)
  "Why S (already whitespace-trimmed) does not match the QName
   production — `NCName' or `NCName:NCName' — as a string, or NIL when
   it does. The SYNTACTIC half of QNAME-LITERAL-COMPLAINT, split out
   2026-09-06 so a LIST of qualified names can be validated token by
   token where no element is at hand to bind prefixes against
   (VALIDATE-VALUE-AGAINST-TYPE's list arm; import-schema-029/030)."
  (let* ((colon (position #\: s))
         (prefix (if colon (subseq s 0 colon) ""))
         (local (if colon (subseq s (1+ colon)) s)))
    (cond
      ((zerop (length local)) (format nil "~s is not a QName: empty local part" s))
      ((and colon (zerop (length prefix))) (format nil "~s is not a QName: empty prefix" s))
      ((position #\: local) (format nil "~s is not a QName: more than one colon" s))
      ((find-if (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) s)
       (format nil "~s is not a QName: whitespace inside" s))
      ((not (and (cl-xml-vocabularies/xml-names:ncname-p local)
                 (or (not colon)
                     (cl-xml-vocabularies/xml-names:ncname-p prefix))))
       (format nil "~s is not a QName: a part is no NCName" s))
      (t nil))))

(defun qname-literal-complaint (text element &optional type)
  "Why TEXT is not a qualified-name literal with a VALUE in ELEMENT's
   namespace context — or, with TYPE, not a value of TYPE — as a
   string, or NIL when it is one. Three reasons: it does not match the
   QName production (an empty part, a second colon — the collapsed
   literal is `NCName' or `NCName:NCName'); its prefix is bound to
   nothing in scope; or, given TYPE, its Clark name fails TYPE's
   facets — the enumeration a NOTATION-derived type must carry,
   compared in the value space (CLARK-NAME-OF-LITERAL for the members,
   the node's own bindings for the literal), so a literal spelled with
   one prefix equals a member spelled with another when both bind to
   one namespace. A QName literal has a value only through the
   bindings in scope where it occurs, so an unbound prefix is a
   literal outside the lexical mapping — invalid, not merely
   unresolved. Unprefixed names are always mappable (to the default
   namespace, or to none).
   spec:xsd-11-2#QName (implements) “The mapping from lexical space to value space for a particular QName ·literal· depends on the namespace bindings in scope where the literal occurs”
   spec:xsd-11-2#NOTATION (implements) “The lexical mapping rules for NOTATION are as given for QName in QName (§3.3.18)”

   Until 2026-09-04 xs:QName had no lexical parser, so VALIDATE-SIMPLE
   took its `nothing to check against, accept' branch: `zz:test' with
   zz bound nowhere, and `a:b:c', both validated clean under strict,
   and the typed-value lift then declined them silently (gap 98's
   controls). Until 2026-09-05 the same branch skipped the ENUMERATION
   of every NOTATION-derived type (the notation arc)."
  (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return) text))
         (colon (position #\: s))
         (prefix (if colon (subseq s 0 colon) ""))
         (local (if colon (subseq s (1+ colon)) s)))
    (cond
      ((qname-lexical-complaint s))
      ((and colon (null (nav:namespace-uri-for-prefix element prefix)))
       (format nil "the prefix of QName ~s is not bound in scope" s))
      (type
       (let ((uri (if colon (nav:namespace-uri-for-prefix element prefix)
                      (or (nav:namespace-uri-for-prefix element "") ""))))
         (multiple-value-bind (ok kind) (validate-against-type (clark-name uri local) type)
           (unless ok
             (format nil "QName ~s violates ~a of ~a" s kind (qname-local (xsd-type-qname type)))))))
      (t nil))))

(defun white-space-collapsed-p (text)
  "True when whiteSpace=collapse would leave the string TEXT as it is:
   no tab, newline or return, and no space that leads, trails or follows
   another. OCTETS-WHITE-SPACE-NORMAL-P asks the same of octets. Read by its
   own element type, a document's strings being simple: every value a type
   collapses is asked it, and every valid attribute (internal record of 2026-12-04)."
  (macrolet ((scan (type)
               `(let ((end (length (the ,type text))) (space t))
                  (dotimes (i end (or (= end 0) (not space)))
                    (let ((ch (schar (the ,type text) i)))
                      (cond ((char= ch #\Space) (when space (return nil)) (setf space t))
                            ((or (char= ch #\Tab) (char= ch #\Newline) (char= ch #\Return)) (return nil))
                            (t (setf space nil))))))))
    (typecase text
      ((simple-array character (*)) (scan (simple-array character (*))))
      (simple-base-string (scan simple-base-string))
      (string (white-space-collapsed-p (coerce text '(simple-array character (*))))))))

(defun apply-white-space-facet (text type)
  "XSD 1.1 §4.3.6 whiteSpace, applied to TEXT before the lexical
   mapping — `preserve` (identity), `replace` (each tab/NL/CR becomes
   a space), or `collapse` (replace, then trim and squeeze internal
   runs). Types with no effective facet are left alone.

   This is the facet's TRANSFORM half. `compile-single-facet
   (:white-space)` in facet-compiler.lisp is, correctly, a no-op
   VALIDATOR — whiteSpace never rejects anything, it rewrites — and
   that file's note says the transform \"belongs at the SAX boundary,
   before parse-typed-content. Filed for follow-up.\" It is here
   instead, at the one place lexical text meets a type, because all
   four callers of VALIDATE-VALUE-AGAINST-TYPE reach it from
   somewhere other than the SAX boundary (XPath's cast-to-derived-type
   at eval.lisp, xsl:attribute/@type, and the validator's own element
   and attribute paths) and each one had the defect.

   The same note's estimate of the blast radius was measured on
   2026-08-27 and was wrong in both directions:

     - \"the practical effect is mostly on xs:string and friends\" —
       xs:string is whiteSpace=PRESERVE, so it is the one family where
       skipping the transform is right.
     - \"numeric / date / etc. parsers collapse implicitly\" — true of
       xs:integer (CL PARSE-INTEGER skips surrounding whitespace),
       xs:double/float and xs:date, and FALSE of xs:boolean (an exact
       STRING= against four literals) and xs:decimal. Both rejected
       whitespace-padded VALID lexical forms: `<e flag='  true '/>`
       against a declared xs:boolean failed schema validity assessment.

   Two types, not a family — which is why an implicit convention is
   worse than a facet honoured explicitly."
  (let ((ws (xsd-facet-effective type :white-space)))
    (cond
      ((null ws) text)
      ((equal ws "preserve") text)
      ((equal ws "replace")
       (substitute-if #\Space
                      (lambda (c) (member c '(#\Tab #\Newline #\Return)))
                      text))
      ;; Already collapsed, as most values are written: TEXT itself, with
      ;; no tokens split out and joined again to say so.
      ((and (equal ws "collapse") (white-space-collapsed-p text))
       text)
      ((equal ws "collapse")
       (let ((parts (split-whitespace text)))
         (if parts (format nil "~{~A~^ ~}" parts) "")))
      (t text))))

(defun xsi-nil-effective (raw)
  "(values COLLAPSED COMPLAINT) for a raw xsi:nil attribute value.

   xsi:nil is DECLARED type=\"xs:boolean\" by the XMLSchema-instance
   schema, so its own value is subject to cvc-attribute like any
   other. The xsi: namespace's standing exemption from the
   \"must be declared\" check in VALIDATE-INSTANCE is correct — these
   attributes are not among an element's attribute uses — but it was
   silently exempting them from their TYPES as well, so
   `xsi:nil=\"garbage\"` validated (2026-08-27).

   COLLAPSING here is the other half, and it closed a LIVE divergence
   rather than a cosmetic one. The nilled test in VALIDATE-INSTANCE
   read the RAW string, while NAV:NODE-XSI-NIL-P — the structural
   accessor every XPath consumer goes through (fn:nilled, both
   kind-test doors, annotation-typed-value) — trims. So
   `xsi:nil=\"  true  \"` was NILLED to the accessor and NOT NILLED to
   the validator: two doors on one attribute, disagreeing, invisible
   to every corpus because none carries a padded value. Returning the
   collapsed form makes them agree, and whiteSpace=collapse is what
   XSD asks for regardless.

   Returns a COMPLAINT STRING rather than calling out, so the caller's
   local `complain` closure stays the only reporter and this function
   stays testable in isolation."
  ;; No xsi:nil at all, as on nearly every element: nothing to collapse
  ;; or judge, and xs:boolean is not looked up to say so (the lookup was
  ;; 2.9% of validating 20,000 rows, 2026-10-10).
  (if (null raw)
      (values nil nil)
      (let* ((type (find-type *builtin-registry* (xs-qname "boolean")))
             (collapsed (apply-white-space-facet raw type)))
        (values collapsed
                (unless (validate-value-against-type raw type)
                  (format nil "value ~s is not a valid xs:boolean" raw))))))

(defun list-patterns-hold-p (literal type)
  "Does LITERAL, a list's whitespace-collapsed lexical form, match every
   pattern facet declared on TYPE's chain of LIST types? XSD 1.1 Part 2
   §2.4.1.2 List Datatypes: `Any pattern specified when a new datatype is
   derived from a list datatype applies to the members of the list
   datatype's lexical space, not to the members of the lexical space of
   the item type' — the whole literal, ANDed across derivation steps as
   VALIDATE-AGAINST-TYPE ANDs them. That function is handed the parsed
   ITEM list, and a pattern validator passes anything not a string, so
   until 2026-10-08 a list restriction's pattern was never applied: `\"123
   987 567 456 877\" cast as s:myRestrictedList1', pattern `123 (\\d+\\s)*456',
   succeeded (QT3 CastAs-ListType-3, -23, -25, -31)."
  (loop for current = type then (xsd-type-base current)
        while (typep current 'xsd-list-type)
        always (loop for (kind . validator) in (xsd-list-type-validators current)
                     always (or (not (eq kind :pattern))
                                (funcall validator literal)))))

(defun validate-list-lexical (text type)
  "VALIDATE-VALUE-AGAINST-TYPE's LIST arm (arc 3), out of it for the
   complexity ratchet (2026-09-06): TEXT is whitespace-tokenized; each
   token is parsed and validated against the ITEM type's facet chain;
   the parsed-item LIST then runs TYPE's own validators, whose length
   facets count items (the model class's contract).

   A union item type has no single parser: each token is validated
   against the union — XSD's own membership rule, first member that
   accepts it wins. A list of QUALIFIED NAMES (xs:QName / xs:NOTATION
   items, or a restriction of either) has no lexical parser for its
   items — the value needs the bindings in scope, which the lexical
   form alone cannot supply — so each token is checked against the
   QName PRODUCTION here and its value lifted later, by the typed-value
   hook that has the node (import-schema-029/030); until 2026-09-06
   the list refused as NO-LEXICAL-PARSER. Returns (values pass-p kind)."
  (let* ((item-type (xsd-list-type-item-type type))
         (union-item-p (typep item-type 'xsd-union-type))
         (qname-item-p (and (not union-item-p)
                            (type-derived-from-qname-or-notation-p item-type)))
         (builtin (and (not union-item-p) (not qname-item-p)
                       (xsd-builtin-ancestor-local-name item-type)))
         (parser (and builtin (xs-builtin-parser builtin))))
    (unless (or parser union-item-p qname-item-p)
      (return-from validate-list-lexical (values nil :no-lexical-parser)))
    (let ((items '()))
      (dolist (token (split-whitespace text))
        (cond
          (qname-item-p
           (when (qname-lexical-complaint token)
             (return-from validate-list-lexical (values nil :lexical-form)))
           (push token items))
          (union-item-p
           (multiple-value-bind (ok kind)
               (validate-value-against-type token item-type)
             (unless ok
               (return-from validate-list-lexical (values nil kind)))
             (push token items)))
          (t
           (handler-case
               (let ((value (funcall parser token)))
                 (multiple-value-bind (ok kind)
                     (validate-against-type value item-type)
                   (unless ok
                     (return-from validate-list-lexical (values nil kind))))
                 (push value items))
             (error ()
               (return-from validate-list-lexical (values nil :lexical-form)))))))
      (multiple-value-bind (ok kind) (validate-against-type (nreverse items) type)
        (cond ((not ok) (values nil kind))
              ((not (list-patterns-hold-p (format nil "~{~A~^ ~}" (split-whitespace text)) type))
               (values nil :pattern))
              (t (values t nil)))))))

(defvar *assertion-test-fn* nil
  "XSD 1.1 assertions are XPath: a function of (ASSERTIONS NODE VALUE
   &optional TYPES) answering the first of ASSERTIONS (XSD-ASSERTION, in order) whose test
   is not true, or NIL when every one is — NODE the element an xs:assert
   is judged on (the root of its data model instance, XSD 1.1 Part 1
   §3.13.4.1) or NIL for the assertions facet, which has no context item
   (XSD 1.1 Part 2 §4.3.13.3), VALUE $value as ASSERTION-VALUE-ITEMS gives
   it, TYPES NIL or a function of a node of NODE's subtree answering the
   governing type the validation gave it (*ASSERTION-NODE-TYPES*). This system has no XPath, so src/eval installs one, as it installs
   *TYPE-ALTERNATIVE-TEST-FN*. NIL: no assertion is judged (internal record of 2026-11-24).")

(defvar *assertion-node-types* nil
  "NIL, or the governing type of each element and attribute one validation
   has judged so far (an EQ hash table, node to XSD-TYPE), filled where the
   validation annotates (%ANNOTATE-WITH-TYPE, the reference walk's
   ANNOTATE-WITH-TYPE) — bound for a validation whose host writes no
   annotation into the tree (VALIDATE-INSTANCE without :annotate, and the
   reference walk at *SAFETY* 3, whose ANNOTATE only records), and only
   once some type with assertions has been built (*ASSERTION-TYPES-BUILT*).
   XSD 1.1 Part 1 §3.13.4.1 clause 1.2 types an assertion's data model
   instance by the validation, not by its host: the evaluator types its copy
   of the subtree from this table (internal record of 2026-11-24).")

(defun note-assertion-node-type (node type)
  "NODE's governing TYPE kept in *ASSERTION-NODE-TYPES* when it is bound —
   the one recorder the frames (%ANNOTATE-WITH-TYPE) and the reference
   walk call, so neither carries the test (internal record of 2026-11-24)."
  (when (and type *assertion-node-types*)
    (setf (gethash node *assertion-node-types*) type)))

(defun assertion-value-items (text type)
  "$value for the lexical form TEXT under the simple TYPE: XSD 1.1 Part 2
   §4.3.13.3's `XDM representation of V under T', as a list of
   (LEXICAL . BUILTIN), one per atomic value, BUILTIN the local name of the
   xs: type the value is in — or :NONE when V has none. `If T . {variety}
   = atomic, then let T2 be the nearest built-in datatype to T ... X is V
   and the dynamic type of X is T2' (xs:anySimpleType and
   xs:anyAtomicType: `the dynamic type of X is xs:untypedAtomic'); a list,
   `a sequence of atomic values, each atomic value being the XDM
   representation of the corresponding item in the list V under T .
   {item type definition}'; a union, the representation under its active
   basic member, the first member that accepts TEXT, `If there is no active
   basic member, then V has no XDM representation under T'."
  (typecase type
    (xsd-list-type
     (loop with item-type = (xsd-list-type-item-type type)
           for token in (split-whitespace text)
           for items = (assertion-value-items token item-type)
           when (eq items :none) return :none
           append items))
    (xsd-union-type
     (dolist (member (xsd-union-type-member-types type) :none)
       (when (validate-value-against-type text member)
         (return (assertion-value-items text member)))))
    (t
     (let ((builtin (xsd-builtin-ancestor-local-name type)))
       (list (cons (apply-white-space-facet text type)
                   (if (member builtin '(nil "anySimpleType" "anyAtomicType") :test #'equal)
                       "untypedAtomic"
                       builtin)))))))

(defun %validate-value-against-facets (text type)
  "VALIDATE-VALUE-AGAINST-TYPE's judgment of everything but the assertions
   facet (split out by internal record of 2026-11-24), as that function was until then.
   Parse TEXT (a lexical string) via TYPE's nearest xs: builtin
   ancestor, then check the parsed value against TYPE's full facet
   chain. The xsl:*/@type seam's ATTRIBUTE half: an attribute's
   content is always simple (XTSE1530 forbids naming a complex type),
   so this is the whole of what validating one against a named type
   needs — no element/content-model machinery involved.

   LIST types (arc 3) are VALIDATE-LIST-LEXICAL's: TEXT is
   whitespace-tokenized; each token is parsed and validated against
   the ITEM type's facet chain; the parsed-item LIST then runs TYPE's
   own validators, whose length facets count items (the model class's
   contract).

   UNION types (arc 3): TEXT is valid iff it validates against ANY
   member type — tried in declaration order, first success wins,
   which is XSD's own membership rule.

   Returns (values pass-p kind). PASS-P NIL with KIND :no-lexical-
   parser means the type bottoms out with no lexical parser anywhere
   we can reach — refuse rather than guess."
  (typecase type
    (xsd-list-type (validate-list-lexical text type))
    ;; A union DERIVED by restriction from a union (union-restriction,
    ;; 2026-09-06) keeps the base's members and adds its own pattern /
    ;; enumeration facets, which are lexical (XSD 1.1 Part 2 §4.1.5):
    ;; once a member accepts the literal, the union's own validator
    ;; chain runs against that same literal. A plain <xs:union> has
    ;; none, so the second step is a no-op for it.
    (xsd-union-type
     (loop with last-kind = :no-member-matched
           for member in (xsd-union-type-member-types type)
           do (multiple-value-bind (ok kind)
                  (validate-value-against-type text member)
                (when ok
                  (return (multiple-value-bind (ok2 kind2)
                              (validate-against-type text type)
                            (values ok2 (and (not ok2) kind2)))))
                (setf last-kind kind))
           finally (return (values nil last-kind))))
    ;; A QUALIFIED NAME (xs:QName / xs:NOTATION, or a restriction of
    ;; either) has no lexical parser — its value needs the bindings in
    ;; scope — so its literal is checked against the QName PRODUCTION
    ;; here, as VALIDATE-LIST-LEXICAL checks a QName item; the value is
    ;; lifted later by the typed-value hook that has the node. As a UNION
    ;; member it answered :NO-LEXICAL-PARSER until 2026-10-06, so a
    ;; prefixed name never matched the schema for XSLT's xsl:EQName
    ;; (union of xs:NCName, xs:QName, Q{}local) and every
    ;; `name="f:real"' "violated PATTERN" (XSLT30TS catalog-005b/009).
    ((satisfies type-derived-from-qname-or-notation-p)
     (if (qname-lexical-complaint (apply-white-space-facet text type))
         (values nil :lexical-form)
         (values t nil)))
    (t
     (let* ((builtin (xsd-builtin-ancestor-local-name type))
            (parser (and builtin (xs-builtin-parser builtin))))
       (unless parser
         (return-from %validate-value-against-facets
           (values nil :no-lexical-parser)))
       ;; whiteSpace BEFORE the lexical mapping (XSD 1.1 §4.3.6) — see
       ;; APPLY-WHITE-SPACE-FACET. A no-op for xs:string (preserve) and
       ;; for the parsers that were already whitespace-tolerant; it is
       ;; xs:boolean and xs:decimal that needed it.
       (handler-case
           (let ((value (funcall parser (apply-white-space-facet text type))))
             (validate-against-type value type))
         (error () (values nil :lexical-form)))))))

(defun simple-assertion-violated (text type)
  "The first assertion of TYPE's assertions facet (XSD-EFFECTIVE-ASSERTIONS,
   base first) that the lexical form TEXT fails, or NIL — XSD 1.1 Part 2
   §4.3.13.3 Assertions Valid: `A value V is facet-valid with respect to
   an assertions facet belonging to a simple type T if and only if the
   {test} property of each Assertion in its {value} evaluates to true',
   with $value the XDM representation of V under T and no context item;
   `If V has no XDM representation under T ... V is not facet-valid'. A
   list's items are judged by their item type's assertions too, as each
   item is by its other facets. NIL whenever no evaluator is installed
   (*ASSERTION-TEST-FN*)."
  (when *assertion-test-fn*
    (or (and (typep type 'xsd-list-type)
             (loop with item-type = (xsd-list-type-item-type type)
                   for token in (split-whitespace text)
                   thereis (simple-assertion-violated token item-type)))
        (let ((assertions (xsd-effective-assertions type)))
          (when assertions
            (let ((items (assertion-value-items text type)))
              (if (eq items :none)
                  (first assertions)
                  (funcall *assertion-test-fn* assertions nil items))))))))

(defun validate-value-against-type (text type)
  "Is the lexical form TEXT valid against the simple TYPE? Every facet but
   the assertions facet is %VALIDATE-VALUE-AGAINST-FACETS' (the whole of
   this function until internal record of 2026-11-24); then the assertions facet, XSD 1.1
   Part 2 §4.3.13.3 (SIMPLE-ASSERTION-VIOLATED), so a value an assertion
   refuses is refused wherever a simple value is judged: an attribute,
   an element's simple content, a list or union member, a list cast.
   Returns (values pass-p kind), KIND :assertion for the facet."
  (multiple-value-bind (ok kind) (%validate-value-against-facets text type)
    (cond ((not ok) (values nil kind))
          ((simple-assertion-violated text type) (values nil :assertion))
          (t (values t nil)))))

(defun schema-normalized-value (text type)
  "TEXT's normalized value under the simple TYPE it is valid against — XSD
   1.1 Part 1 §3.1.4 White Space Normalization during Validation, the
   [schema normalized value] XSD 1.1 Part 1 §3.2.5.4 Attribute Validated by
   Type gives an attribute. A list's is collapsed; a union has no facet of
   its own: XSD 1.1 Part 2 §4.3.6 whiteSpace, `the normalization behavior of
   ·union· types is controlled by the value of whiteSpace on that one of the
   ·basic members· against which the ·union· is successfully validated', the
   first that accepts TEXT (VALIDATE-VALUE-AGAINST-TYPE's own order); any other
   type's is its whiteSpace facet's (APPLY-WHITE-SPACE-FACET), xs:anySimpleType
   having none. TEXT itself, EQ, when it is collapsed already, as nearly every
   value is written: no facet changes it. internal record of 2026-12-04."
  (cond
    ((white-space-collapsed-p text) text)
    ((typep type 'xsd-list-type) (format nil "~{~A~^ ~}" (split-whitespace text)))
    ((typep type 'xsd-union-type)
     (let ((member (find-if (lambda (m) (validate-value-against-type text m))
                            (xsd-union-type-member-types type))))
       (if member (schema-normalized-value text member) text)))
    (t (apply-white-space-facet text type))))

(defun attribute-use-effective-constraint (use)
  "USE's ·effective value constraint·, (values DEFAULT FIXED), each the text the
   schema document wrote or NIL — XSD 1.1 Part 1 §3.5.4 Attribute Use Validation
   Rules: `U.{value constraint}, if present, otherwise U.{attribute
   declaration}.{value constraint}, if present', so a use by reference has the
   global declaration's when it gives none of its own. internal record of 2026-12-04: until then the
   use's own alone was read, an absent one's default was not given and its fixed
   value held nothing."
  (let ((default (attribute-use-default use)) (fixed (attribute-use-fixed use))
        (decl (attribute-use-decl use)))
    (if (or default fixed)
        (values default fixed)
        (values (attribute-decl-default decl) (attribute-decl-fixed decl)))))

(defun attribute-use-value-constraint (use)
  "The {lexical form} of USE's effective value constraint, default or fixed, or
   NIL: what an attribute the instance leaves out has as its string. XSD 1.1 Part
   1 §3.2.2 XML Representation of Attribute Declaration Schema Components: `the
   ·normalized value· (with respect to the {type definition}) of the [attribute]',
   where the use keeps the text the schema document wrote. internal record of 2026-12-04: until then
   that text was the attribute's. Made once a use and kept on it."
  (let ((known (%attribute-use-value-constraint use)))
    (if (eq known :unasked)
        (setf (%attribute-use-value-constraint use)
              (multiple-value-bind (default fixed) (attribute-use-effective-constraint use)
                (let ((text (or default fixed))
                      (type (attribute-decl-type (attribute-use-decl use))))
                  (if (and text type)
                      (schema-normalized-value text type)
                      text))))
        known)))

(defun schema-actual-value (text type)
  "TEXT's [schema actual value] under the simple TYPE it has been validated
   against, as (values VALUE PRIMITIVE): VALUE the parsed carrier of TYPE's
   nearest builtin parser (whitespace applied first, as
   VALIDATE-VALUE-AGAINST-TYPE does), a list of item values for a list
   type, the first accepting member's for a union; PRIMITIVE the local name
   of the primitive type whose value space VALUE is in — XSD 1.1 Part 2
   §2.2.3 Order: `the value spaces of primitive datatypes are disjoint'. A
   qualified name, whose value needs the bindings in scope, is its
   whitespace-collapsed lexical form (a recorded residue); a type with no
   parser, or a literal its parser refuses, is (values TEXT NIL). The one
   reading VALIDATE-VALUE-AGAINST-TYPE's dispatch beside it, asked by
   identity constraints (XSD:IC-FIELD-KEY, afl-lz L10, 2026-10-15)."
  (typecase type
    (xsd-list-type
     (let ((item-type (xsd-list-type-item-type type)))
       (values (mapcar (lambda (token) (multiple-value-list (schema-actual-value token item-type)))
                       (split-whitespace text))
               :list)))
    (xsd-union-type
     (dolist (member (xsd-union-type-member-types type) (values text nil))
       (when (validate-value-against-type text member)
         (return (schema-actual-value text member)))))
    ((satisfies type-derived-from-qname-or-notation-p)
     (values (apply-white-space-facet text type) "QName"))
    (t
     (let* ((builtin (xsd-builtin-ancestor-local-name type))
            (parser (and builtin (xs-builtin-parser builtin)))
            (primitive (if (typep type 'xsd-atomic-type)
                           (let ((p (xsd-atomic-type-primitive type)))
                             (and p (qname-local (xsd-type-qname p))))
                           builtin)))
       (if parser
           (handler-case (values (funcall parser (apply-white-space-facet text type)) primitive)
             (error () (values text nil)))
           (values text nil))))))

(defun find-attribute-declaration (uri local vocabularies)
  "The top-level xs:attribute declaration named Q{URI}LOCAL among
   VOCABULARIES, or NIL. The xsl:attribute/@validation seam's lookup
   (arc 3) — the attribute twin of VALIDATE-INSTANCE's FIND-DECL."
  (loop for vocab in vocabularies
        when (equal (xsd-vocabulary-uri vocab) (or uri ""))
          do (let ((decl (find-attribute (xsd-vocabulary-registry vocab)
                                         (make-qname (or uri "") local))))
               (when decl (return decl)))))

(defun find-element-declaration (uri local vocabularies)
  "The top-level xs:element declaration named Q{URI}LOCAL among
   VOCABULARIES, or NIL — FIND-ATTRIBUTE-DECLARATION's element twin, for
   a caller that must know whether a declaration EXISTS apart from
   assessing against it: XQuery's `validate strict', which needs one
   whatever xsi:type the element carries (XQ:EVAL-VALIDATE)."
  (loop for vocab in vocabularies
        when (equal (xsd-vocabulary-uri vocab) (or uri ""))
          do (let ((decl (find-element (xsd-vocabulary-registry vocab)
                                       (make-qname (or uri "") local))))
               (when decl (return decl)))))

(defun effective-content-model (type)
  "SEQUENCE(base's effective, own) for a complexContent EXTENSION (XSD
   XSD 1.1 Part 1 §3.4.2); a restriction REPLACES. Composed here per §'s
   semantics because the stored content-model slot holds the LOCAL
   particles only, a pinned codebase contract (see
   populate-vocab-complex-type-slots). Without this, a derived type
   silently dropped every base-mandated particle: schema057's
   extended type (extension of a required choice j|k, adding c?)
   accepted a lone <c/> (import-schema-101, one of four arc-2
   accidental passes, where invisible base particles and the
   pre-anyType no-resolvable-type complaint cancelled into the right
   answer). Was a local function of VALIDATE-INSTANCE until
   2026-09-04; it reads only TYPE."
  (let ((own (xsd-complex-type-content-model type))
        (base (xsd-type-base type)))
    (if (and (eq (xsd-complex-type-derivation-method type)
                 :extension)
             (typep base 'xsd-complex-type))
        (let ((base-model (effective-content-model base)))
          (cond
            ((null base-model) own)
            ((null own) base-model)
            (t (make-instance
                'xsd-particle
                :term (make-instance
                       'xsd-model-group
                       :compositor :sequence
                       :particles (list base-model own))
                :min-occurs 1 :max-occurs 1))))
        own)))

(defun effective-attribute-uses (type)
  "TYPE's {attribute uses} — XSD 1.0 Part 1 §3.4.2 {attribute uses}:
   the type's own uses (clauses 1 and 2, its attribute children and
   spliced attribute groups) together with the base's, clause 3,
   \"unless the <restriction> alternative is chosen, in which case
   some members … may not be included, namely those whose {attribute
   declaration}'s {name} and {target namespace} are the same as\" an
   own use's — explicit (3.1) or use=\"prohibited\" (3.2). The base's
   use is dropped wherever the derived type names it, whatever the
   derivation: an extension may not redeclare a base attribute, so for
   one the drop never fires and the order affects messages only. A
   prohibited use is itself excluded — a removal, not a member — so an
   instance carrying that attribute reads \"not declared\", exactly as
   one the type never mentioned. Every complex type but the ur-type
   has a base ({base type definition}); the canonical anyType is a
   bare XSD-TYPE with no uses, and a simple-type base (a simpleContent
   extension of xs:string, say) contributes none, so the walk stops
   at the first non-complex base with no special case.

   Reads only TYPE — lifted out of VALIDATE-INSTANCE 2026-09-04
   alongside EFFECTIVE-CONTENT-MODEL, and for the same second reason
   that one records: a runtime consumer OTHER than the validator
   needs the identical walk. XSD default-attribute-value PSVI
   materialization (dom/navigator.lisp's *DEFAULT-ATTRIBUTE-
   MATERIALIZER* hook, installed by eval.lisp) asks this outside any
   validation call, given only an element's already-recorded type
   annotation.

   A RESTRICTION kept only its own uses until 2026-09-06 — XSLT30TS
   validation-0701's case: schema-for-xslt20.xsd's
   `transform-element-base-type' restricts the versioned element type
   to version= alone, and a real xsl:stylesheet's exclude-result-
   prefixes read \"not declared\" once the declaration took its
   substitution-group head's type (XSD 1.1 Part 1 §3.3.2). The lead recorded that
   inheriting cost twelve cases on `NAV:ATTRIBUTES: DEFAULT-ATTRIBUTE-
   NODE is not a navigable node'; measured, that walker (NODE-XSI-NIL-P
   asking an attribute node for ITS attributes) failed validation-0401
   on the baseline with no inheritance at all, and is repaired beside
   this in dom/navigator.lisp."
  (let* ((own (xsd-complex-type-attribute-uses type))
         (base (xsd-type-base type))
         (inherited (and (typep base 'xsd-complex-type)
                         (not (eq base type))
                         (effective-attribute-uses base))))
    (flet ((use-name (use)
             (let ((q (attribute-decl-qname (attribute-use-decl use))))
               (cons (or (qname-namespace q) "") (qname-local q)))))
      (let ((own-names (mapcar #'use-name own)))
        (append (remove-if (lambda (use)
                             (member (use-name use) own-names :test #'equal))
                           inherited)
                (remove-if #'attribute-use-prohibited-p own))))))

(defun effective-attribute-wildcard (type)
  "TYPE's {attribute wildcard}, XSD 1.1 Part 1 §3.4.2.5 (Mapping Rule for
   Attribute Wildcard Property): its complete wildcard (the stored slot,
   BUILD-ATTRIBUTE-WILDCARD) when its complex base has none; the base's
   effective wildcard when it has none of its own; under extension, both
   present, their union (clause 2.2.2.3, ATTRIBUTE-WILDCARD-UNION). Under
   restriction with both, its own (clause 2.1); with none of its own, the
   base's — where clause 2.1 says absent: the approximation kept from
   before internal record of 2026-11-25, a recorded limit. Until internal record of 2026-11-25 (decision of 2026-11-25) an
   extension's own wildcard hid its base's (ms wildZ013b, wildZ013c)."
  (when (typep type 'xsd-complex-type)
    (let ((own (xsd-complex-type-attribute-wildcard type))
          (base (xsd-type-base type)))
      (if (or (eq base type) (not (typep base 'xsd-complex-type)))
          own
          (let ((inherited (effective-attribute-wildcard base)))
            (cond ((null own) inherited)
                  ((null inherited) own)
                  ((eq (xsd-complex-type-derivation-method type) :extension)
                   (attribute-wildcard-union own inherited))
                  (t own)))))))

(defun attribute-admitted-by-wildcard-p (type uri local vocabularies admits-p)
  "Does TYPE's attribute wildcard admit the attribute {URI}LOCAL that no
   attribute use names? The wildcard is TYPE's {attribute wildcard}
   (EFFECTIVE-ATTRIBUTE-WILDCARD). ADMITS-P is VALIDATE-INSTANCE's
   namespace-constraint test, judged against the namespace the wildcard
   was DECLARED in; a composed wildcard (an intersection or union, its
   constraint resolved; internal record of 2026-11-25, decision of 2026-11-25) is read by
   NAMESPACE-CONSTRAINT-ADMITS-P instead — the one door an attribute
   wildcard passes, so neither validator's ADMITS-P meets one.
   processContents skip and lax admit; strict also needs a global
   declaration (XSD 1.1 Part 1 §3.10.4)."
  (let ((w (effective-attribute-wildcard type)))
    (and w
         (if (consp (wildcard-namespace w))
             (namespace-constraint-admits-p (wildcard-namespace w) uri)
             (funcall admits-p w uri (or (wildcard-target-namespace w) "")))
         (or (not (eq (wildcard-process-contents w) :strict))
             (find-attribute-declaration uri local vocabularies)))))

(defun %collapse-ws (s)
  "S with XML whitespace collapsed — leading and trailing runs dropped,
   inner runs one space (XSD 1.1 Part 2 §4.3.6 whiteSpace=collapse) —
   the lexical proxy under which a written attribute value is compared
   with a use's FIXED value (cvc-au; VALIDATE-ATTRIBUTES)."
  (let ((tokens (split-whitespace s)))
    (format nil "~{~a~^ ~}" tokens)))

(defun fixed-value-matches-p (value fixed)
  "Does the written VALUE meet a {value constraint} of variety fixed whose
   lexical form is FIXED? Compared after whitespace collapse (%COLLAPSE-WS),
   the lexical proxy for XSD's value-space equality. The one owner of the
   comparison for an attribute (cvc-au, NOTE-ATTRIBUTE-VALUE-CONSTRAINTS)
   and an element (cvc-elt 5.2.2, NOTE-ELEMENT-DECLARATION-COMPLAINTS)."
  (equal (%collapse-ws value) (%collapse-ws fixed)))

(defun xs-id-type-p (type)
  "True iff TYPE's base chain passes through xs:ID — the attribute
   types whose values must be unique within one validated document
   (cvc-id; VALIDATE-INSTANCE's ID table)."
  (loop for current = type then (xsd-type-base current)
        while current
        for q = (xsd-type-qname current)
        thereis (and q (equal (qname-namespace q)
                              "http://www.w3.org/2001/XMLSchema")
                     (equal (qname-local q) "ID"))))

(defun xs-idref-kind (type)
  ":IDREF when TYPE's base chain passes through xs:IDREF, :IDREFS through
   xs:IDREFS (a list of them), else NIL — the attribute types whose
   values must each NAME an xs:ID of the same validated document (XSD's
   Validation Root Valid (ID/IDREF); VALIDATE-INSTANCE's ID table)."
  (loop for current = type then (xsd-type-base current)
        while current
        for q = (xsd-type-qname current)
        when (and q (equal (qname-namespace q) "http://www.w3.org/2001/XMLSchema"))
          do (cond ((equal (qname-local q) "IDREF") (return :idref))
                   ((equal (qname-local q) "IDREFS") (return :idrefs)))))

(defun id-table-values (value type)
  "(values ID-VALUES IDREF-VALUES): the ·ID values· and ·IDREF values· of
   the lexical VALUE as an instance of the simple TYPE, each a string (an
   ID collapsed as NOTE-ID-CONSTRAINTS compares it), in document order —
   the one reading of what a value puts in the validator's ID/IDREF table.
   XSD 1.1 Part 1 §3.17.5.2 (ID/IDREF Table) binds `every distinct string
   which is an ·ID value· or an ·IDREF value· in the ·actual value·', and
   XSD 1.1 Part 1 §3.16.4 (Simple Type Definition Validation Rules) judges
   each by its ·validating type·: a union's value by `the basic member …
   which actually ·validated·' it, each item of a list by the item type, or
   the union member that validated the item. So every item of a list of
   xs:ID is an ID value, a union's value is one only when the member chosen
   is, and any other type answers by its base chain (XS-ID-TYPE-P,
   XS-IDREF-KIND), as the whole table did until internal record of 2026-11-23 (decision of 2026-11-23),
   when an ID reached through a union member or a list item never entered
   it (QT3 id/id2.xml's ids:ID-Union `omicron'). The member is chosen as
   SCHEMA-ACTUAL-VALUE chooses it, the first that validates. XDM's is-id is
   another judgment, true only of a singleton ID
   (EVAL::%TYPED-VALUE-ID-KIND), over a node's typed atoms."
  (let ((ids '()) (idrefs '()))
    (labels ((walk (text type)
               (typecase type
                 (xsd-list-type
                  (dolist (token (split-whitespace text))
                    (walk token (xsd-list-type-item-type type))))
                 (xsd-union-type
                  (let ((member (find-if (lambda (m) (validate-value-against-type text m))
                                         (xsd-union-type-member-types type))))
                    (when member (walk text member))))
                 (t
                  (if (xs-id-type-p type)
                      (push (%collapse-ws text) ids)
                      (case (xs-idref-kind type)
                        (:idref (push (%collapse-ws text) idrefs))
                        (:idrefs (dolist (v (split-whitespace text)) (push v idrefs)))))))))
      (when type (walk value type))
      (values (nreverse ids) (nreverse idrefs)))))

(defun id-table-type-p (type)
  "Can a value of TYPE hold an ·ID value· or an ·IDREF value·
   (ID-TABLE-VALUES)? Its base chain meets xs:ID, xs:IDREF or xs:IDREFS, or
   it is a list whose item type, or a union some member of which, can — the
   question a caller asks of the type before it reads any value
   (NOTE-ATTRIBUTE-VALUE-CONSTRAINTS), or with no value to read (a
   declaration unit's %DU-ID-KIND, internal record of 2026-11-23)."
  (typecase type
    (xsd-list-type (id-table-type-p (xsd-list-type-item-type type)))
    (xsd-union-type (some #'id-table-type-p (xsd-union-type-member-types type)))
    (t (and type (or (xs-id-type-p type) (xs-idref-kind type)) t))))

(defun id-binding-element (node)
  "The element an ID carried by NODE binds: an attribute's element, an
   element's PARENT element — and NIL for an element whose parent is none,
   the validation root (the table is kept only for a document's assessment,
   ASSESSMENT-ID-TABLE, so the root is the document element): XSD 1.1 Part 1
   §3.3.4.5's note, `if the X element is the validation root, then 'abcd'
   will have no element binding … So the first clause is violated', and
   `the content of Z produces no binding' (internal record of 2026-11-24, decision of 2026-11-23; until
   then the root's content bound the document node). XSD 1.1 Part 1 §3.17.5.2
   (ID/IDREF Table), an ID/IDREF binding's [binding]: `every element
   information item for which … it has an attribute information item in its
   [attributes] or an element information item in its [children] whose
   ·actual value· is or contains the [id]'. A duplicate is a binding with
   `more than one member' (XSD 1.1 Part 1 §3.3.4.5, clause 2), so two
   carriers one element binds are one: sibling ID elements, two ID
   attributes of one element, content equal to its parent's ID attribute.
   The W3C XSD suite reads it so under 1.1 (sun idConstrDefs00301m2_n, `In
   XSD 1.1 the instance is valid, because multiple IDs for an element are
   now permitted'; saxon id001.v01, id003.v01, id004.v01). Until internal record of 2026-11-23
   (decision of 2026-11-23) a second carrier NODE was a duplicate. The one judge for
   NOTE-ID-CONSTRAINTS and, through it, REJUDGE's %REJUDGE-DUPLICATES."
  (let ((parent (nav:parent-node node)))
    (and parent
         (or (eq (nav:node-type node) :attribute)
             (eq (nav:node-type parent) :element))
         parent)))

(defun %complain-unbound-id (complain-document path label v)
  "The xs:ID value V, carried at PATH/LABEL by the validation root's own
   content, binds no element: XSD 1.1 Part 1 §3.3.4.5 (Validation Root
   Valid (ID/IDREF)) clause 1, `There is no ID/IDREF binding in
   E.[ID/IDREF table] whose [binding] is the empty set' — the complaint
   NOTE-ID-CONSTRAINTS makes, a document-level one (internal record of 2026-11-24, decision
   817)."
  (funcall complain-document
           "~a/~a: xs:ID value ~s binds no element: it is the validation root's own content (XSD 1.1 Part 1 §3.3.4.5 clause 1)"
           path label v))

(defun id-binding-complaint-p (message)
  "Is MESSAGE a complaint NOTE-ID-CONSTRAINTS makes of an xs:ID's binding —
   a duplicate (clause 2) or none (clause 1, %COMPLAIN-UNBOUND-ID) — rather
   than of an IDREF? The partial validator files the two apart, a binding
   complaint where REJUDGE's %REJUDGE-DUPLICATES remakes it (%XSD-STORE)."
  (and (or (search ": duplicate xs:ID value " message)
           (search " binds no element: it is the validation root's own content" message))
       t))

(defun note-id-constraints (node value type path label ids complain-document &optional only)
  "cvc-id for NODE — an attribute, or an element of simple content —
   whose VALUE has TYPE: an xs:ID seen before in this assessment is a
   duplicate when another element binds it (ID-BINDING-ELEMENT); an xs:ID
   NODE binds to no element — the validation root's own content — and no
   earlier carrier binds is XSD 1.1 Part 1 §3.3.4.5's clause 1, an ID/IDREF
   binding whose [binding] is empty (internal record of 2026-11-24, decision of 2026-11-23; the root's
   attributes are noted before its content, and REJUDGE's
   %REJUDGE-DUPLICATES puts the carriers that bind first); ONLY, when
   given, the one ID value judged (REJUDGE's, a value at a time); each xs:IDREF is recorded and judged once the whole
   document is walked (%COMPLAIN-UNRESOLVED-IDREFS) — an IDREF may
   precede its ID (error-1555b, copy-5021/5022). IDS is the document
   assessment's table, NIL for an element validated on its own. LABEL
   names NODE after PATH (`@a' or `e'). Both kinds are DOCUMENT-level
   constraints, so through COMPLAIN-DOCUMENT. Split from NOTE-ATTRIBUTE-
   VALUE-CONSTRAINTS 2026-10-05 for an ELEMENT's content: `<e7
   xsi:type=\"xs:IDREFS\">ID-001 ID-002 ID-003</e7>' (attribute-1507).
   A partial run's IDS carries :ON-NOTE, told each node noted, so that
   REJUDGE can keep the ID table per unit (partial-rejudge.lisp; afl-fp,
   2026-10-21)."
  (let ((on-note (and ids type (gethash :on-note ids))))
    (when on-note (funcall on-note node value type path label)))
  ;; every ID value and IDREF value of the actual value, each by its
  ;; validating type (ID-TABLE-VALUES; internal record of 2026-11-23): a union member's, a list
  ;; item's, as well as the base chain's
  (when (and ids type)
    (multiple-value-bind (id-values idref-values) (id-table-values value type)
      (dolist (v (if only (remove only id-values :test-not #'equal) id-values))
        (let ((prev (gethash v ids)) (binding (id-binding-element node)))
          (cond
            ((null prev)
             (setf (gethash v ids) node)
             (unless binding (%complain-unbound-id complain-document path label v)))
            ;; one binding element, one binding (ID-BINDING-ELEMENT;
            ;; internal record of 2026-11-23): the same node, siblings, an element and its
            ;; content's ID; and a carrier that binds none adds none
            ;; (internal record of 2026-11-24)
            ((or (null binding) (eq (id-binding-element prev) binding)) nil)
            (t (funcall complain-document "~a/~a: duplicate xs:ID value ~s" path label v)))))
      (dolist (v idref-values)
        (push (list v path label) (gethash :idrefs ids))))))

(defun note-attribute-value-constraints (attribute use a-type path ids complain
                                         &optional (complain-document complain) declaration)
  "The complaints ATTRIBUTE earns beyond its type's facets, each handed
   to COMPLAIN (a function of a format string and arguments) — the two
   attribute-level constraints VALIDATE-INSTANCE's attribute walk adds
   since 2026-09-06, out of that function for the complexity ratchet:
   - cvc-au: USE's FIXED value, compared after whitespace collapse (the
     lexical proxy for XSD's value-space equality; import-schema-102);
   - cvc-id: an xs:ID value seen before in this assessment, IDS being
     the (value → node) table the document-level assessment keeps and
     NIL for an element validated on its own (import-schema-118;
     validation-1601). A repeat that the SAME element binds is not a second id
     (ID-BINDING-ELEMENT).
     Handed to COMPLAIN-DOCUMENT, not COMPLAIN: ID uniqueness is a
     DOCUMENT-level constraint (XSD Validation Root Valid (ID/IDREF)),
     and XSLT 3.0 §25.4.2 codes its failure apart — `[ERR XTTE1555] …
     when validating a document node, document-level constraints (such
     as ID/IDREF constraints) are not satisfied' — so the validator
     keeps the two kinds of violation in two lists."
  ;; no USE for an attribute assessed by its global declaration
  ;; (NOTE-LAX-ATTRIBUTE-CONSTRAINTS, NOTE-WILDCARD-ATTRIBUTE-VERDICT):
  ;; the fixed value is then DECLARATION's own
  (let ((fixed (if use
                   (nth-value 1 (attribute-use-effective-constraint use))
                   (and declaration (attribute-decl-fixed declaration)))))
    ;; The value is read only for a constraint that asks it — a fixed
    ;; value, or a type NOTE-ID-CONSTRAINTS acts on. Most attributes
    ;; have neither, and reading it made a string of octets the verdict
    ;; may never need (OCTETS-SETTLE-TYPE-P) and a label besides.
    (when (or fixed
              (and ids (id-table-type-p a-type)))
      (let ((a-local (nav:local-name attribute))
            (value (nav:string-value attribute)))
        (when (and fixed (not (fixed-value-matches-p value fixed)))
          (funcall complain "~a/@~a: value ~s is not the fixed value ~s" path a-local value fixed))
        ;; cvc-id, both halves — NOTE-ID-CONSTRAINTS
        (note-id-constraints attribute value a-type path (format nil "@~a" a-local)
                             ids complain-document)))))

(defun xml-id-attribute-p (attribute)
  "Is ATTRIBUTE named xml:id? Such an attribute is an ID whether or not
   a schema declares it. XDM 3.1 §6.3.4 Construction from a PSVI: `If the
   attribute is named xml:id and its [attribute type] property does not
   have the value xs:ID or a type derived from xs:ID, then [xml:id]
   processing is performed. This will assure that the value does have
   the type xs:ID' and `The is-id property is always true for attributes
   named xml:id.' XSD 1.1 Part 1 §3.3.4.5 Validation Root Valid
   (ID/IDREF) takes it for an ID in its own examples (`<DOC><Y
   xml:id=\"abcd\"/></DOC>')."
  (and (equal (nav:local-name attribute) "id")
       (equal (nav:namespace-uri attribute) "http://www.w3.org/XML/1998/namespace")))

(defun note-lax-attribute-constraints (element path vocabularies ids complain complain-document)
  "ELEMENT reached by LAX descent — xs:anyType content, or an element no
   declaration governs: each attribute that has a global declaration is
   still assessed against it, as lax assessment does for an attribute
   no attribute use governs, and its ID/IDREF constraints counted
   (NOTE-ATTRIBUTE-VALUE-CONSTRAINTS). Until 2026-10-05 lax descent read no attribute at all,
   so two xml:id=\"ID-001\" under `<doc xsi:type=\"xs:anyType\">', and an
   IDREF naming nothing, validated (XSLT30TS attribute-1506/1507).

   An xml:id with NO declaration in VOCABULARIES — no schema in scope
   imports the XML namespace's — is an ID all the same and goes into the
   table (XML-ID-ATTRIBUTE-P): the cases above import that schema, F&O
   3.1's own fn:idref example does not, and its `<manager
   xsi:type=\"xs:IDREF\">ID21256</manager>' names an `<employee
   xml:id=\"ID21256\">'. Unseen until 2026-10-11, when XQuery's validate
   began to read the document-level violations: the IDREF then named no
   ID (QT3 fo-test-fn-idref-001, -002)."
  (dolist (attribute (nav:attributes element))
    (let ((decl (find-attribute-declaration (or (nav:namespace-uri attribute) "")
                                            (nav:local-name attribute)
                                            vocabularies)))
      (cond (decl
             (note-attribute-value-constraints attribute nil (attribute-decl-type decl)
                                               path ids complain complain-document decl))
            ((and ids (xml-id-attribute-p attribute))
             (note-id-constraints attribute (nav:string-value attribute)
                                  (find-type *builtin-registry* (xs-qname "ID"))
                                  path "@id" ids complain-document))))))

(defun %complain-unresolved-idref (ids record complain-document)
  "One IDREF RECORD, (VALUE PATH LABEL) as NOTE-ID-CONSTRAINTS keeps it,
   judged against IDS: a complaint through COMPLAIN-DOCUMENT when VALUE
   names no xs:ID there. The one owner of the complaint, for the tree's
   walk (%COMPLAIN-UNRESOLVED-IDREFS) and a stream's :DOCUMENT obligation
   (2026-10-20, XT1)."
  (destructuring-bind (v path label) record
    (unless (gethash v ids)
      (funcall complain-document "~a/~a: xs:IDREF ~s names no xs:ID in the document"
               path label v))))

(defun %complain-unresolved-idrefs (ids complain-document)
  "After a document's walk: every xs:IDREF value NOTE-ATTRIBUTE-VALUE-
   CONSTRAINTS recorded in IDS (under :IDREFS) that names no xs:ID the
   walk saw — XSD Validation Root Valid (ID/IDREF), a DOCUMENT-level
   constraint, so XTTE1555 at XSLT's document-node seam."
  (when ids
    (dolist (r (reverse (gethash :idrefs ids)))
      (%complain-unresolved-idref ids r complain-document))))

(defun note-empty-content-complaints (element path complain)
  "An element of an EMPTY content type may hold neither element children
   nor non-whitespace text — one complaint per offending child, through
   COMPLAIN. Out of VALIDATE-INSTANCE for the complexity ratchet
   (2026-10-05), to make room for lax descent's xsi:type arm.

   The whitespace test is written out here: WHITESPACE-P is a LOCAL
   function of VALIDATE-INSTANCE, and the extraction kept the call, so
   until 2026-10-09 any text child of an empty-typed element was an
   undefined-function error. QT3 qischema90101-err (abf) reached it once
   an empty `<xs:sequence/>' made its type empty rather than element-only."
  (dolist (c (nav:child-nodes element))
    (case (nav:node-type c)
      (:element (funcall complain "~a: element content in an empty type" path))
      (:text (unless (every (lambda (ch) (member ch '(#\Space #\Tab #\Newline #\Return)))
                            (nav:string-value c))
               (funcall complain "~a: text content in an empty type" path))))))

(defun note-simple-type-attributes (element path complain)
  "cvc-type 3.1.1: an element whose type is a SIMPLE type may carry no
   attributes but xsi:* and namespace declarations — one complaint per
   offending attribute, through COMPLAIN (import-schema-144, `<z:last
   position=\"3\">' under strict; 2026-09-06). Out of VALIDATE-INSTANCE
   for the complexity ratchet."
  (dolist (attribute (nav:attributes element))
    (let ((a-uri (or (nav:namespace-uri attribute) "")))
      (unless (or (equal a-uri +xsi-uri+)
                  (equal a-uri "http://www.w3.org/2000/xmlns/")
                  (equal (nav:local-name attribute) "xmlns"))
        (funcall complain "~a/@~a: an element of a simple type cannot carry attributes"
                 path (nav:local-name attribute))))))

(defun element-value-constraint-taken (decl kinds)
  "cvc-elt clause 5.1 (ELEMENT-VALUE-CONSTRAINT-TEXT) asked of KINDS, the
   node kinds of the element's children: the {lexical form} of DECL's default
   or fixed value when none is :ELEMENT or :TEXT, else NIL. XSD 1.1 Part 1
   §3.3.2 XML Representation of Element Declaration Schema Components: `the
   ·normalized value· (with respect to the ·effective simple type definition·)
   of the [attribute]', where the declaration keeps the text the schema
   document wrote (internal record of 2026-12-04: until then that text); a mixed type's is
   xs:string's, the text itself. Split 2026-10-20 (XT1) so a
   stream driver asks it of the kinds its events showed."
  (let ((constraint (and decl (or (element-decl-fixed decl) (element-decl-default decl)))))
    (and constraint
         (not (member :element kinds))
         (not (member :text kinds))
         (let* ((type (element-decl-type decl))
                (simple (if (and (typep type 'xsd-complex-type)
                                 (eq (xsd-complex-type-content-type type) :simple))
                            (xsd-simple-content-type (simple-content-validation-type type))
                            (xsd-simple-content-type type))))
           (if simple (schema-normalized-value constraint simple) constraint)))))

(defun element-value-constraint-text (element decl)
  "The default or fixed value ELEMENT takes from its declaration DECL, or
   NIL — XSD 1.1 Part 1 cvc-elt clause 5.1: `If D has a {value
   constraint}, and E has neither element nor character [children], and E
   is not nilled with respect to D' (a nilled element never reaches here:
   xsi:nil returns first). The one owner of the clause, for the hook that
   builds the PSVI's text node and for the value the element is validated
   by (*CVC-ELT-NORMALIZED-VALUE*); its children's kinds are read only when
   DECL has a value constraint (ELEMENT-VALUE-CONSTRAINT-TAKEN)."
  (and decl (or (element-decl-fixed decl) (element-decl-default decl))
       (element-value-constraint-taken decl (mapcar #'nav:node-type (nav:child-nodes element)))))

(defvar *cvc-elt-normalized-value* nil
  "NIL, or (ELEMENT . TEXT) while ELEMENT, which takes its value
   constraint, is validated: cvc-elt 5.1.2, `The element information item
   with D.{value constraint}.{lexical form} used as its normalized value is
   locally valid with respect to the governing type definition' — so an
   empty <num/> of type xs:integer, default 7, is valid (2026-10-09; its
   empty content was validated until then). Read by VALIDATION-ELEMENT-TEXT.")

(defun validation-element-text (element)
  "ELEMENT's text as validation reads it: its value constraint's lexical
   form while it takes one (*CVC-ELT-NORMALIZED-VALUE*), else its text
   children concatenated.

   One text child, as nearly every element of simple content has, is
   that child's own string, and none is the empty string: a string
   stream is made only to join several. The stream for every element
   was 7% of validating 20,000 rows, asked twice an element
   (2026-10-10). The string may be the document's own, so it is read,
   never written."
  (if (and *cvc-elt-normalized-value* (eq (car *cvc-elt-normalized-value*) element))
      (cdr *cvc-elt-normalized-value*)
      (let ((texts (loop for c in (nav:child-nodes element)
                         when (eq (nav:node-type c) :text) collect c)))
        (cond ((null texts) "")
              ((null (rest texts)) (nav:string-value (first texts)))
              (t (with-output-to-string (out)
                   (dolist (c texts)
                     (write-string (nav:string-value c) out))))))))

(defvar *settle-by-octets* t
  "When true, a value's verdict is asked of its octets first
   (OCTETS-SETTLE-TYPE-P). NIL sends every value to the string path, for
   a test to hold the two against each other.")

(defun octets-white-space-normal-p (octets start end white-space)
  "True when the whiteSpace facet WHITE-SPACE (`replace', `collapse', or
   anything else: preserve) would leave the lexical form whose UTF-8
   octets are OCTETS[START, END) as it is — APPLY-WHITE-SPACE-FACET's
   answer, asked of the octets. In UTF-8 the octets 9, 10, 13 and 32 are
   only ever those four characters."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum start end))
  (cond
    ((equal white-space "replace")
     (loop for i of-type fixnum from start below end
           never (member (aref octets i) '(9 10 13))))
    ((equal white-space "collapse")
     (and (loop for i of-type fixnum from start below end
                for octet = (aref octets i)
                never (or (= octet 9) (= octet 10) (= octet 13)
                          ;; a space that leads, or follows another
                          (and (= octet 32)
                               (or (= i start) (= (aref octets (1- i)) 32)))))
          ;; nor one that trails
          (or (= start end) (/= (aref octets (1- end)) 32))))
    (t t)))

(defun octet-judged-type (type)
  "(values judged-p white-space patterns-p): whether a lexical form can
   be judged against TYPE from its octets alone, the whiteSpace facet in
   force, and whether any step has a pattern. One walk of the base
   chain, as VALIDATE-AGAINST-TYPE's. Judged when TYPE is
   - atomic all the way up (a list is tokenized, a union tries members);
   - of the string family: its lexical parser IDENTITY (a qualified name
     has none; a number's value is not its lexical form);
   - not xs:ID or xs:IDREF, whose value NOTE-ID-CONSTRAINTS records;
   - with no validator but pattern and whiteSpace (a length counts
     characters, an enumeration compares values: the string path's)."
  (let ((white-space :unset) (parser nil) (patterns nil))
    (loop for current = type then (xsd-type-base current)
          while current
          do (typecase current
               (xsd-atomic-type
                (dolist (pair (xsd-atomic-type-validators current))
                  (case (car pair)
                    (:pattern (setf patterns t))
                    (:white-space)
                    (t (return-from octet-judged-type nil))))
                ;; the nearest declaration, as XSD-FACET-EFFECTIVE
                (when (eq white-space :unset)
                  (let ((entry (assoc :white-space (xsd-atomic-type-facets current))))
                    (when entry (setf white-space (cdr entry))))))
               ((or xsd-list-type xsd-union-type)
                (return-from octet-judged-type nil)))
             (let ((q (xsd-type-qname current)))
               (when (and q (equal (qname-namespace q)
                                   "http://www.w3.org/2001/XMLSchema"))
                 (let ((local (qname-local q)))
                   (when (member local '("ID" "IDREF") :test #'equal)
                     (return-from octet-judged-type nil))
                   ;; the nearest with one, as XSD-BUILTIN-ANCESTOR-LOCAL-NAME
                   (unless parser (setf parser (xs-builtin-parser local)))))))
    (values (eq parser 'identity)
            (if (eq white-space :unset) nil white-space)
            patterns)))

(defun octets-match-patterns-p (octets start end type)
  "True when the lexical form whose UTF-8 octets are OCTETS[START, END)
   matches the pattern of every step of TYPE's base chain that has one —
   every step's, as VALIDATE-AGAINST-TYPE ANDs them. The form goes to
   each pattern's validator as LEXICAL-OCTETS (facet-compiler.lisp), on
   the stack. An error is the string path's to report: NIL."
  (let ((lexical (make-lexical-octets octets start end)))
    (declare (dynamic-extent lexical))
    (handler-case
        (loop for current = type then (xsd-type-base current)
              while current
              always (or (not (typep current 'xsd-atomic-type))
                         (loop for pair in (xsd-atomic-type-validators current)
                               always (or (not (eq (car pair) :pattern))
                                          (funcall (cdr pair) lexical)))))
      (error () nil))))

(defun octets-settle-type-p (node type)
  "True when NODE's lexical form is valid against TYPE and the octets
   the document keeps it in (NAV:NODE-CONTENT-OCTETS) were enough to say
   so: no string is made. NIL leaves the verdict, and any complaint, to
   VALIDATE-VALUE-AGAINST-TYPE over the string, so this only ever
   answers for a value that one accepts.

   WHY. A pattern facet reads the lexical form once. The scaffold keeps
   that form as UTF-8 octets, and heddle matches octets in place
   (RE:XPATH-REGEX-MATCH-RANGE-P); making the string cost 119 ns a value
   where the match took 17 (2026-10-10).

   WHICH TYPES. One OCTET-JUDGED-TYPE answers for: its string
   VALIDATE-VALUE-AGAINST-TYPE would hand on as it is and judge by
   patterns alone. With no pattern at all nothing can refuse it, and the
   octets are not read. With patterns, the whiteSpace facet must leave
   the form as it is (OCTETS-WHITE-SPACE-NORMAL-P) and every step's
   pattern must match it (OCTETS-MATCH-PATTERNS-P)."
  (and *settle-by-octets*
       ;; an assertions facet reads the value, never the octets (internal record of 2026-11-24)
       (null (xsd-effective-assertions type))
       (multiple-value-bind (judged white-space patterns) (octet-judged-type type)
         (and judged
              (or (not patterns)
                  (multiple-value-bind (octets start end) (nav:node-content-octets node)
                    (and octets
                         (octets-white-space-normal-p octets start end white-space)
                         (octets-match-patterns-p octets start end type))))))))

(defun element-octets-settle-type-p (element type)
  "OCTETS-SETTLE-TYPE-P for ELEMENT's content — but not while a value
   constraint supplies it (*CVC-ELT-NORMALIZED-VALUE*): the text judged
   then is VALIDATION-ELEMENT-TEXT's, not the document's."
  (and (not (and *cvc-elt-normalized-value*
                 (eq (car *cvc-elt-normalized-value*) element)))
       (octets-settle-type-p element type)))

(defvar *element-value-constraint-hook* nil
  "NIL, or a function of an ELEMENT and a string, called for each element
   that takes its declaration's {value constraint} — XSD 1.1 Part 1 cvc-elt
   clause 5.1, an element with neither element nor character [children]
   and not nilled (NOTE-ELEMENT-DECLARATION-COMPLAINTS). The validator
   annotates; whoever BUILDS the validated tree gives such an element the
   text node XDM 3.1 §3.3.1.1 says the value constraint creates (XQuery's
   validate: EVAL-VALIDATE, 2026-10-09).")

(defun note-element-abstract (decl path complain)
  "XSD 1.1 Part 1 cvc-elt clause 2, `D.{abstract} = false.', through
   COMPLAIN. Known at the start tag, by the tree and the stream alike."
  (when (element-decl-abstract decl)
    (funcall complain "~a: its declaration is abstract" path)))

(defun note-element-value-constraint (element decl kinds value-fn path complain)
  "ELEMENT's value constraint from DECL, its children's node kinds being
   KINDS and VALUE-FN giving its string value — XSD 1.1 Part 1 cvc-elt:

   - clause 5.1: `If D has a {value constraint}, and E has neither element
     nor character [children], and E is not nilled with respect to D' — it
     takes the value constraint, reported to whoever builds the PSVI's tree
     (*ELEMENT-VALUE-CONSTRAINT-HOOK*, 2026-10-09);
   - clause 5.2.2: under a fixed value, `E has no element information item
     [children]' and its value is the fixed one (FIXED-VALUE-MATCHES-P, the
     owner the attribute's fixed value is compared by; QT3 qischema072-03,
     -04). Comments and PIs alone leave it clause 5.1's.

   The kinds and value are arguments since 2026-10-20 (XT1): the tree reads
   them at the start tag (NOTE-ELEMENT-DECLARATION-COMPLAINTS), a stream
   driver at the first element child or the close."
  (let ((constraint (element-value-constraint-taken decl kinds)))
    (when (and constraint *element-value-constraint-hook*)
      (funcall *element-value-constraint-hook* element constraint)))
  (let ((fixed (element-decl-fixed decl)))
    (when (and fixed (or (member :element kinds) (member :text kinds)))
      (if (member :element kinds)
          (funcall complain "~a: element content under a fixed value constraint" path)
          (let ((value (funcall value-fn)))
            (unless (fixed-value-matches-p value fixed)
              (funcall complain "~a: value ~s is not the fixed value ~s" path value fixed)))))))

(defun note-element-declaration-complaints (element decl path complain)
  "What ELEMENT's governing declaration DECL itself forbids, through
   COMPLAIN — two clauses of XSD 1.1 Part 1 Validation Rule: Element Locally
   Valid (Element), cvc-elt:

   - clause 2, `D.{abstract} = false.' — an abstract declaration governs no
     element (QT3 qischema072-01, -02: `<res:abs>' validated);
     NOTE-ELEMENT-ABSTRACT;
   - clause 5.2.2, `If D.{value constraint}.{variety} = fixed and E is not
     nilled with respect to D', then `E has no element information item
     [children]' and its value is the fixed one — NOTE-ELEMENT-VALUE-
     CONSTRAINT, with clause 5.1's report to *ELEMENT-VALUE-CONSTRAINT-HOOK*.

   Asked after xsi:nil, which returns from a nilled element first. Out of
   VALIDATE-INSTANCE for the complexity ratchet (2026-10-09); until then
   neither clause was asked, and the declaration's {abstract} was read
   only by schema-element() (SCHEMA-ELEMENT-TEST-ADMITS-P)."
  (when decl
    (note-element-abstract decl path complain)
    ;; The children's kinds are read only under a value constraint: listing
    ;; them for every element was 6% of validating 20,000 rows
    ;; (2026-10-10), and almost no declaration has one.
    (when (or (element-decl-fixed decl) (element-decl-default decl))
      (note-element-value-constraint element decl (mapcar #'nav:node-type (nav:child-nodes element))
                                     (lambda () (nav:string-value element)) path complain))))

(defun note-type-assertions (element type path complain)
  "cvc-complex-type clause 6 (XSD 1.1 Part 1 §3.4.4.2): ELEMENT `is valid
   with respect to each of the assertions in {assertions} as per Assertion
   Satisfied' — XSD 1.1 Part 1 §3.13.4.1, each {test} true `without raising
   any dynamic error or type error'. Asked once its attributes and content
   are judged and it is annotated, so the evaluator (*ASSERTION-TEST-FN*)
   sees what clause 1.2's partial PSVI holds: the subtree typed by the
   host's annotations as the walk made them, and ELEMENT's [attributes]
   with those its type supplies by default (the default-attribute
   materializer reads ELEMENT's annotation: asked before it, xsl:number's
   assertion on its defaulted @level was false). ELEMENT itself is
   annotated with its governing type, where clause 1.2 has its validity
   `notKnown' (recorded). $value (clause 2.3): for simple content that its content
   type accepts, the XDM representation of the value under it, else the
   empty sequence. One COMPLAIN per false assertion, named cvc-assertion.
   Shared by the frames and the reference walk (internal record of 2026-11-24)."
  (let ((assertions (and *assertion-test-fn* (typep type 'xsd-complex-type)
                         (xsd-effective-assertions type))))
    (when assertions
      (let* ((content-type (and (eq (xsd-complex-type-content-type type) :simple)
                                (simple-content-validation-type type)))
             (text (and content-type (validation-element-text element)))
             (items (and text (validate-value-against-type text content-type)
                         (assertion-value-items text content-type)))
             (value (if (eq items :none) nil items)))
        (loop for remaining = assertions then (rest (member failed remaining))
              for failed = (and remaining
                                (funcall *assertion-test-fn* remaining element value
                                         ;; the validation's own types, where
                                         ;; the host wrote none
                                         (let ((table *assertion-node-types*))
                                           (and table (lambda (n) (gethash n table))))))
              while failed
              do (funcall complain "~a: cvc-assertion: the assertion ~s of ~a is not satisfied"
                          path (xsd-assertion-test failed)
                          (let ((q (xsd-type-qname type)))
                            (if q (qname-local q) "an anonymous type"))))))))

(defun xsi-type-validly-substitutable-p (s tdef blocking)
  "True iff the type S is validly substitutable for TDEF subject to the
   blocking keywords BLOCKING — XSD 1.1 Part 1 §3.3.4.2, verbatim: `if and
   only if either S and T are both complex type definitions and S is
   validly derived from T subject to the blocking keywords in the union of
   K and T.{prohibited substitutions}, as defined in Type Derivation OK
   (Complex) [XSD 1.1 Part 1 §3.4.6.5] or S is a complex type definition, T
   is a simple type definition, and S is validly derived from T subject to
   the blocking keywords in K, as defined in Type Derivation OK (Complex)
   [XSD 1.1 Part 1 §3.4.6.5] or S is a simple type definition and S is
   validly derived from T subject to the blocking keywords in K, as defined
   in Type Derivation OK (Simple) [XSD 1.1 Part 1 §3.16.6.3].'

   The complex branches are a walk of S's base chain to TDEF with no step
   by a blocked method (%DERIVATION-METHODS). xs:anyType is a complex type
   definition there (the ur-type; here a plain XSD-TYPE), so it is
   substitutable for nothing simple. The simple branch is
   XSD-SIMPLE-TYPE-DERIVED-OK-P — union membership, restriction chains.
   Until 2026-10-08 only the both-complex branch was asked, so xsi:type=
   \"xs:int\" on an element declared with a complex type validated (QT3
   xml-to-json-047), and a union member was never refused against a
   facet-restricted union."
  (flet ((complex-p (ty)
           (or (typep ty 'xsd-complex-type)
               (and (not (typep ty 'xsd-simple-type)) (null (xsd-type-base ty))))))
    (cond
      ((not (complex-p s))
       (xsd-simple-type-derived-ok-p s tdef blocking))
      (t
       (let ((methods (%derivation-methods s tdef))
             (blocked (append blocking
                              (and (typep tdef 'xsd-complex-type)
                                   (xsd-complex-type-prohibited-substitutions tdef)))))
         (and methods (null (intersection methods blocked))))))))

(defun note-xsi-type-override (s tdef decl path complain)
  "Complain, through COMPLAIN, when the xsi:type definition S does not
   override TDEF, the type the element would otherwise have — XSD 1.1 Part 1
   cvc-elt clause 4, `If E has an instance-specified type definition T,
   then T overrides the selected type definition of E.' XSD 1.1 Part 1
   §3.3.4.2: S overrides only if it is `validly substitutable' for TDEF,
   subject to the blocking keywords of DECL's {disallowed substitutions}.
   The yes/no is XSI-TYPE-VALIDLY-SUBSTITUTABLE-P's; no TDEF (no declaration
   and no stipulated type) is nothing to override."
  (when (and tdef (not (eq s tdef))
             (not (xsi-type-validly-substitutable-p
                   s tdef (and decl (element-decl-block decl)))))
    (funcall complain "~a: xsi:type ~a does not override the declared type ~a"
             path (xsd-type-qname s) (xsd-type-qname tdef))))

(defun assessment-id-table (node)
  "The (xs:ID value → node) table an assessment rooted at NODE keeps
   for cvc-id, or NIL: ID uniqueness is XSD's Validation Root Valid
   (ID/IDREF) constraint, a property of a DOCUMENT, so an element
   validated on its own (XSLT's xsl:validation on a literal result
   element) keeps none — the suite treats its duplicate ids as valid
   (validation-1601..1607 each write Z0..Z4 twice under a strict
   v16:doc and expect a validated result), while a validated document
   refuses them (import-schema-118)."
  (and (eq (nav:node-type node) :document)
       (make-hash-table :test 'equal)))

(defun content-open-ended-p (partial index length)
  "Under a PARTIAL assessment, have the element's children run out —
   so that a particle still wanting occurrences is not (yet) a
   violation? VALIDATE-INSTANCE's :PARTIAL mode, 2026-09-06: the
   XSLT layer asks it of an element whose construction a NESTED
   validation failure interrupted, to learn whether the content built
   BEFORE the failing child already violated the enclosing
   declaration — the error a push validator (Saxon's, the WG's
   oracle) reports first, XSLT30TS import-schema-137. A child present
   where the model admits none stays a violation; only the end of the
   prefix is open."
  (and partial (>= index length)))

(defun choice-may-be-empty-p (term nullable-particle-fn partial index length)
  "A choice group no branch can start is satisfied by an EMPTY
   sub-sequence when some branch is emptiable (XSD 1.1 Part 1
   §3.9.4.3) — or, under a PARTIAL assessment, when the children have
   simply run out (CONTENT-OPEN-ENDED-P). NULLABLE-PARTICLE-FN is
   VALIDATE-INSTANCE's own local predicate, passed in so this stays a
   plain function beside it (the complexity ratchet holds
   VALIDATE-INSTANCE at its ceiling)."
  (or (content-open-ended-p partial index length)
      (some nullable-particle-fn (model-group-particles term))))

(defun note-attribute-value-verdict (attribute a-type element path a-local
                                     complain annotate)
  "The verdict on one declared ATTRIBUTE's value against its use's
   A-TYPE (NIL: declared with no resolvable type, nothing to check),
   out of VALIDATE-INSTANCE's attribute walk for the complexity
   ratchet (2026-09-06). The full facet chain since arc 3 — the v1
   check parsed the lexical form and stopped, so a facet-violating
   value passed silently. The qualified names FIRST, as in the simple-
   content check: production, binding (the parent ELEMENT's) and
   enumeration. A value the type has no lexical parser for is
   annotated, not refused. COMPLAIN and ANNOTATE are the caller's
   own locals (the violation sink; the PSVI annotation port)."
  (cond
    ((null a-type))
    ;; the value's octets where the document keeps them, when they can
    ;; say it is valid — OCTETS-SETTLE-TYPE-P
    ((octets-settle-type-p attribute a-type)
     (funcall annotate attribute a-type))
    (t
     (multiple-value-bind (ok kind)
         (validate-value-against-type (nav:string-value attribute) a-type)
       (cond
         ((and (type-derived-from-qname-or-notation-p a-type)
               (qname-literal-complaint (nav:string-value attribute) element a-type))
          (funcall complain "~a/@~a: ~a" path a-local
                   (qname-literal-complaint (nav:string-value attribute) element a-type)))
         ((and (not ok) (eq kind :no-lexical-parser))
          (funcall annotate attribute a-type))
         ((not ok)
          (funcall complain "~a/@~a: value ~s violates ~a"
                   path a-local (nav:string-value attribute) kind))
         (t (funcall annotate attribute a-type)))))))

(defun note-wildcard-attribute-verdict (attribute type element path vocabularies
                                        complain annotate
                                        &optional ids (complain-document complain))
  "The verdict on an ATTRIBUTE that TYPE's attribute wildcard admitted,
   against its GOVERNING declaration — XSD 1.1 Part 1 §3.10.4: `Its
   ·governing· declaration, if any, is found by matching its expanded
   name … QName resolution is performed only if the item is ·attributed·
   to a strict or lax wildcard; if the wildcard has a {process contents}
   property of skip, then the item has no ·governing· declaration.' So
   under strict or lax the global declaration's type judges the value
   and annotates the node (NOTE-ATTRIBUTE-VALUE-VERDICT, as for a
   declared use); under skip, or lax with nothing declared, the
   attribute stays as it was. Until 2026-10-10 a wildcard only admitted:
   every such attribute kept xs:untypedAtomic, and fn:idref saw none of
   `<W i:IDREF=\"…\"/>' under `<xs:anyAttribute processContents=
   \"strict\"/>' (QT3 fn-idref-30, -31, -34)."
  (let* ((w (effective-attribute-wildcard type))
         (decl (and w (not (eq (wildcard-process-contents w) :skip))
                    (find-attribute-declaration (nav:namespace-uri attribute)
                                                (nav:local-name attribute)
                                                vocabularies))))
    (when decl
      ;; the declaration's fixed value, and ID uniqueness / IDREF
      ;; resolution counted in IDS, as a declared use's are
      ;; (NOTE-ATTRIBUTE-VALUE-CONSTRAINTS; 2026-10-11)
      (note-attribute-value-constraints attribute nil (attribute-decl-type decl)
                                        path ids complain complain-document decl)
      (note-attribute-value-verdict attribute (attribute-decl-type decl) element path
                                    (nav:local-name attribute) complain annotate))))

(defvar *type-alternative-test-fn* nil
  "Hook: function (TEST-STRING ELEMENT) -> generalized boolean — does
   the XPath expression TEST, evaluated with ELEMENT as the context
   item, hold? XSD 1.1 §3.3.4.2 conditional type assignment evaluates
   an xs:alternative's test against the element (its attributes and
   self only, by the REC's restriction). This package has no XPath
   evaluator — the same bridge idiom as dom/navigator.lisp's hooks —
   so src/eval installs one. NIL: no alternative is ever selected and
   the declared type governs, which is what a non-1.1 processor does.")

(defun selected-alternative-type (decl declared-type element)
  "The type ELEMENT is assessed against given DECL — its {type table}'s
   first alternative whose test holds (XSD 1.1 §3.3.4.2 `conditionally
   selected': `the first alternative … whose {test} evaluates to true,
   or the default type definition'), else DECLARED-TYPE. Each entry of
   ELEMENT-DECL-TYPE-ALTERNATIVES is (TEST REF TYPE): TEST the XPath
   string or NIL for the default alternative, REF the type= QName or
   synthesised name (NIL when the alternative carried no type: the
   declared type governs, XSD 1.1 Part 1 §3.3.2.2 `the {type definition} of the
   element declaration'), TYPE its canonical resolution or NIL when
   REF named nothing (xs:error, or a broken schema — the validator's
   `no resolvable type' complaint then stands). Until 2026-09-06
   xs:alternative was walked past unread, so `<element type=\"type2\">'
   with a child2 was assessed against type1 (XSLT30TS
   validation-1301)."
  (let ((alternatives (and decl (element-decl-type-alternatives decl))))
    (if (or (null alternatives) (null *type-alternative-test-fn*))
        declared-type
        (loop for (test ref type) in alternatives
              when (or (null test)
                       (funcall *type-alternative-test-fn* test element))
                return (if ref type declared-type)
              finally (return declared-type)))))

(defun simple-content-validation-type (type)
  "The type an element of the simple-content complex TYPE has its text
   validated against: TYPE's own {content type} simple type when its
   simpleContent restriction carries facets
   (XSD-COMPLEX-TYPE-SIMPLE-CONTENT-TYPE, XSD 1.1 Part 1 §3.4.2.2), else
   its base. Until 2026-10-08 always the base, so a restriction's facets
   were never applied (QT3 qischema90631-err)."
  (or (xsd-complex-type-simple-content-type type)
      (xsd-type-base type)
      type))

(defstruct (deferred-path (:constructor %deferred-path (parent local)) (:copier nil))
  "The path PARENT/LOCAL, not yet written: CHILD-PATH's answer. PARENT is
   a string (the root's path) or another DEFERRED-PATH. It prints as the
   string it stands for — FORMAT's ~a writes it, ~s writes it quoted —
   which is the only way a path is read: into a complaint's text."
  parent local)

(defmethod print-object ((path deferred-path) stream)
  (let ((text (format nil "~a/~a" (deferred-path-parent path) (deferred-path-local path))))
    (if *print-escape*
        (prin1 text stream)
        (write-string text stream))))

(defun child-path (path local)
  "PATH/LOCAL: the path a complaint names the child LOCAL of the element
   at PATH by — (format nil \"~a/~a\" path local), which is what it was.
   Every element validated has one made, and almost none is ever read:
   FORMAT's string stream was 14.7% of validating 20,000 rows
   (2026-10-10), so the two strings were copied into one; and that copy
   was still 5.5 ms and 11 MB of 84 ms (afl-pf PF4, priced by a variant
   that made nothing), so the string is now not made at all until a
   complaint prints it (DEFERRED-PATH)."
  (%deferred-path path local))

(defun instance-qname-namespace (prefix bindings)
  "The namespace name the QName in an instance — an xsi:type value —
   has, PREFIX being its prefix (NIL for none) and BINDINGS the in-scope
   namespaces of the element that carries it; NIL when PREFIX is bound
   to nothing there, which is no QName at all. With no prefix, the
   default namespace or none (\"\").

   XSD 1.1 Part 2 §3.3.18 QName: `When QNames appear in an XML context,
   the bindings to be used in the ·lexical mapping· are those in the
   [in-scope namespaces] property of the relevant element.' Those and no
   others, for either host that hands an element over:
   - XQuery 3.1 §3.9.4 In-scope Namespaces of a Constructed Element
     lists what a constructed element has — its declaration attributes',
     its enclosing constructors', and `For each prefix used in the name
     of the constructed element or in the names of its attributes'. A
     prefix the prolog declares, or one predeclared, is not among them
     for being used in a VALUE (QT3 validateexpr-34, cbcl-validateexpr-17,
     nscons-040: XQDY0027).
   - XSLT 3.0 §5.7.3 Namespace Fixup: `Namespace fixup is not used to
     create namespace declarations for xs:QName or xs:NOTATION values
     appearing in the content of an element or attribute', and of
     validation, `it is the user’s responsibility to ensure that the
     element being validated has the required namespace nodes to enable
     validation to succeed.'

   Until 2026-10-11 VALIDATE-INSTANCE tried four more readings when the
   prefix was unbound: the default namespace; the element's own prefix;
   `xs' and `xsd' as the schema namespace whatever was declared; and,
   with no namespace found, the one in-scope vocabulary that had a type
   of that local name. Each made a QName the instance did not contain
   resolve. No XSLT30TS case depended on any of them (measured: the gate
   and the ceilings identical without them)."
  (if prefix
      (cdr (assoc prefix bindings :test #'equal))
      (or (cdr (assoc "" bindings :test #'equal)) "")))

;;; ==================================================================
;;; The walk as per-element FRAMES (streamed validation step X, SVX2;
;;; Cloud2, 2026-10-19)
;;; ==================================================================
;;;
;;; Until step X this was one LABELS form, VALIDATE-INSTANCE, cyclomatic
;;; complexity 160 at the ratchet's last measure, whose content-model
;;; matcher validated each child INSIDE its parent's match. It is now an
;;; assessment CONTEXT (VCTX: what the whole validation accumulates) and a
;;; FRAME per element (VFRAME: its declaration, governing type, content
;;; kind, content-automaton state, identity-constraint table), moved by
;;; four calls a driver makes in document order:
;;;
;;;   (%vframe-open CTX ELEMENT TYPE DECL PATH IC) at its start tag — the
;;;       declaration's type, xsi:type, xsi:nil, the attributes; FRAME
;;;   (%vframe-text CTX FRAME TEXT-NODE)   each character child
;;;   (%vframe-child CTX FRAME CHILD)      each element child: the parent's
;;;       content automaton steps (CM-STEP) and the child's frame is
;;;       returned — or NIL, the child not to be assessed
;;;   (%vframe-close CTX FRAME) at its end tag — the content complete,
;;;       simple content, the declaration's fixed value, the identity
;;;       constraints
;;;
;;; %DRIVE-TREE is the TREE DRIVER: it walks a built tree firing those
;;; calls. A stream driver fires the same calls from parse events
;;; (docs/backlog/streamed-validation.xhtml section 2, Layers T and V). What the
;;; frames still read from the TREE, a stream driver must supply from its
;;; events: the attributes (all known at the start tag), the element's text
;;; at its close (VALIDATION-ELEMENT-TEXT, the octet settle), and the
;;; children's kinds NOTE-ELEMENT-DECLARATION-COMPLAINTS reads at the start
;;; tag (asked there to keep the old walk's complaint order).
;;;
;;; THE RESULTS ARE THE OLD WALK'S. VALIDATE-INSTANCE-REFERENCE is that walk
;;; kept verbatim (instance-validator-reference.lisp); at *SAFETY* 3 both
;;; run and are compared (%VALIDATION-CROSS-CHECK). One difference is by
;;; design: a complaint is made when its event arrives, so where one
;;; element earns several, they may be listed in another order — text in
;;; element-only content at the text, not before the children. The set of
;;; violations, the verdict and every code the callers derive are the
;;; same.

(defstruct (vctx (:constructor %make-vctx))
  "One validation's accumulators and settings."
  (vocabularies '() :type list)
  (mode :strict)
  (annotate nil)
  ;; NIL, or the host's function of a valid attribute and its [schema
  ;; normalized value], called when that is not the text written
  ;; (%HAND-NORMALIZED-VALUE; internal record of 2026-12-04)
  (normalize nil)
  ;; NIL, or the host's function of a valid element of simple content and its
  ;; [schema normalized value], called when that is not its text
  ;; (%HAND-ELEMENT-NORMALIZED-VALUE; internal record of 2026-12-05)
  (normalize-elements nil)
  (mark nil)
  (partial nil)
  ;; the engine's *SAFETY* (0-3), read once on the caller's thread when the
  ;; context is made: a stream driver moving these frames on a producer
  ;; thread reads it here, never *SAFETY*, which is not the caller's binding
  ;; there (2026-10-19, SX5; the streamed-validation note's Constraints)
  (safety 1 :type (integer 0 3))
  (violations '() :type list)
  (document-violations '() :type list)
  (root-found-p t)
  (xsi-unresolved-p nil)
  (ic-tables (list nil))
  (ids nil)
  ;; frames and content-automaton states a closed frame gave back, for the
  ;; next to reuse: the tree driver keeps O(depth) of each, not O(elements)
  (frame-pool '() :type list)
  (cm-pool '() :type list)
  ;; STREAMED: the frames are moved by a stream driver (XSD-VALIDATING-TAP,
  ;; xsd-stream.lisp), so what they read from the tree comes from events —
  ;; the frame's KINDS, TEXT and FIXED-MARK (2026-10-20, XT1)
  (streamed nil)
  ;; NIL, or a function of a complaint string and DOCUMENT-P, called as
  ;; each is made: a stream driver's Layer V violations (XT1)
  (on-violation nil)
  ;; STREAMED: the one *IC-NODE-TYPES* table a step K validator reads its
  ;; key types from (XSD-IC-VALIDATING-TAP, which empties it as elements
  ;; close), or NIL — then a streamed frame records no types at all, where a
  ;; tree's table per declaring element holds its whole subtree (2026-10-20,
  ;; W2a)
  (stream-ic-types nil)
  ;; A PARTIAL RUN (partial-validation.lisp; afl-fp, 2026-10-21), or NIL.
  ;; The frames' results do not change; they only name, for the run, what
  ;; they know about each complaint. UNIT is the node (an element, or an
  ;; attribute while it is judged) whose obligations a complaint made now
  ;; falls under. PENDING holds the complaints a site knows insertion alone
  ;; discharges, newest first. ON-CONTENT-FAIL is called where a child fails
  ;; its parent's content model, with the state as it stood before the child
  ;; (%CONTENT-STEP).
  (partial-run nil)
  (unit nil)
  (pending '() :type list)
  (on-content-fail nil)
  ;; the closures the shared NOTE-* helpers are handed
  (complain-fn nil)
  (complain-document-fn nil)
  (annotate-fn nil))

(defstruct (vframe (:constructor %make-vframe))
  "One element's assessment in progress."
  element type decl path
  ;; :VALIDATE (a governing type), :LAX (lax descent), :NILLED, :TYPELESS
  ;; (a declaration with no resolvable type), :DEAD (refused at its start
  ;; tag: no content assessed)
  (kind :validate :type keyword)
  ;; ASSESSED: opened against a declaration or type (%VFRAME-OPEN), so its
  ;; close owes the declaration's checks; a pure lax-descent frame is not
  (assessed nil)
  ;; :EMPTY :SIMPLE :ELEMENT-ONLY :MIXED (a complex type's) or :SIMPLE-TYPE
  (content nil)
  (cm nil)
  ;; T once the content automaton has failed: no further child is assessed
  (cm-done nil)
  ;; :NILLED — content seen; :SIMPLE / :SIMPLE-TYPE — element content noted
  (seen nil)
  ;; the identity-constraint node-types table in force (*IC-NODE-TYPES*)
  (ic nil)
  ;; element-only content: TEXTS, the text complaints held to the close;
  ;; TEXT-MARK, the violations as they stood when the start-tag work ended
  ;; — where the old walk made them, ahead of every child's (2026-10-19,
  ;; SX3: made at each text node, they came after a preceding child's)
  (texts 0 :type fixnum)
  (text-mark nil)
  ;; set by a STREAM driver only (VCTX-STREAMED; 2026-10-20, XT1) — what
  ;; the tree driver reads from the tree: KINDS, the child kinds seen of
  ;; :ELEMENT and :TEXT (cvc-elt 5.1, 5.2.2); TEXT, the text children
  ;; joined, kept for simple content or a fixed value; FIXED-MARK, (MARK)
  ;; with MARK the violations as they stood where the tree asks the value
  ;; constraint, T once it is settled, NIL when there is none to ask
  (kinds '() :type list)
  (text nil)
  (fixed-mark nil)
  ;; set by a STREAM driver only: :UNASKED until the element's first text asks
  ;; whether the stream holds its text back, then T or NIL (%FRAME-HOLDS-TEXT-P;
  ;; internal record of 2026-12-05)
  (held :unasked)
  ;; a PARTIAL RUN's record of how the frame was opened, so that REJUDGE
  ;; can open it again without its parent (partial-rejudge.lisp; afl-fp,
  ;; 2026-10-21): (:OPEN TYPE DECL PARENT-IC), the arguments %VFRAME-OPEN
  ;; had before xsi:type and alternatives, or (:LAX PARENT-IC); NIL outside
  ;; a partial run
  (opened nil))

(defun %vframe-acquire (ctx element path ic)
  "A frame for ELEMENT: a pooled one reset, or a new one."
  (let ((f (pop (vctx-frame-pool ctx))))
    (if f
        (progn (setf (vframe-element f) element (vframe-type f) nil (vframe-decl f) nil
                     (vframe-path f) path (vframe-kind f) :validate (vframe-assessed f) nil
                     (vframe-content f) nil (vframe-cm f) nil (vframe-cm-done f) nil
                     (vframe-seen f) nil (vframe-ic f) ic (vframe-texts f) 0 (vframe-text-mark f) nil
                     (vframe-kinds f) '() (vframe-text f) nil (vframe-fixed-mark f) nil
                     (vframe-held f) :unasked)
               f)
        (%make-vframe :element element :path path :ic ic))))

(defun %vframe-release (ctx frame)
  "FRAME is closed and nothing will read it again: back to the pools. (A
   stream driver that pins a frame — streamed-validation.xhtml section 2 Layer T
   — releases it when the pin is dropped instead.)"
  (when (vframe-cm frame) (push (vframe-cm frame) (vctx-cm-pool ctx)))
  (setf (vframe-element frame) nil (vframe-cm frame) nil (vframe-ic frame) nil
        (vframe-decl frame) nil (vframe-type frame) nil (vframe-text frame) nil)
  (push frame (vctx-frame-pool ctx)))

(defun %vctx-note (ctx complaint pending document-p)
  "COMPLAINT made: pushed onto CTX's violations, or its document violations
   when DOCUMENT-P, and handed to ON-VIOLATION. PENDING says insertion alone
   would discharge it. Only a partial run keeps that (VCTX-PENDING), and it
   records the complaint there BEFORE ON-VIOLATION hears of it."
  (when (and pending (vctx-partial-run ctx)) (push complaint (vctx-pending ctx)))
  (if document-p
      (push complaint (vctx-document-violations ctx))
      (push complaint (vctx-violations ctx)))
  (when (vctx-on-violation ctx) (funcall (vctx-on-violation ctx) complaint document-p)))

(defun %vctx-complain (ctx control &rest args)
  (%vctx-note ctx (apply #'format nil control args) nil nil))

(defun %vctx-complain-pending (ctx control &rest args)
  "%VCTX-COMPLAIN for a complaint that insertion alone would discharge: a
   required attribute absent, or an empty value its type refuses (the
   required field left empty). A partial run counts it pending; the frames'
   own result is the same as %VCTX-COMPLAIN's (afl-fp, 2026-10-21)."
  (%vctx-note ctx (apply #'format nil control args) t nil))

(defun %hand-normalized-value (normalize attribute type)
  "NORMALIZE, VALIDATE-INSTANCE's callback, called with the valid ATTRIBUTE and
   its [schema normalized value] under TYPE (SCHEMA-NORMALIZED-VALUE) when that
   is not the text written. Every valid attribute of a tree that holds a value to
   normalize comes here (NAV:UNCOLLAPSED-ATTRIBUTE-P), so the document's own octets
   are asked first (NAV:ATTRIBUTE-WHITE-SPACE-COLLAPSED-P): no string is made of a
   value no facet can change. internal record of 2026-12-04."
  (when (and type (not (nav:attribute-white-space-collapsed-p attribute)))
    (let* ((text (nav:string-value attribute))
           (normal (schema-normalized-value text type)))
      ;; EQ when no facet could change it
      (unless (or (eq text normal) (string= text normal))
        (funcall normalize attribute normal)))))

(defun %hand-element-normalized-value (normalize element type text-fn)
  "NORMALIZE, VALIDATE-INSTANCE's NORMALIZE-ELEMENTS, called with the valid ELEMENT
   of simple content and its [schema normalized value] under the simple TYPE
   (SCHEMA-NORMALIZED-VALUE) when that is not its text, TEXT-FN's (the text it was
   judged by). XDM 3.1 §6.2.4 Construction from a PSVI: `If the element has a simple
   type or a complex type with simple content: its string-value is the [schema
   normalized value] of the node.' The document's own octets are asked first
   (NAV:NODE-CONTENT-OCTETS): a text already collapsed, as nearly every element's
   is, no facet changes, and no string is made of it. An element that takes its
   declaration's value is judged by that value, normalized already
   (ELEMENT-VALUE-CONSTRAINT-TAKEN), so it is never handed here. internal record of 2026-12-05."
  (unless (multiple-value-bind (octets start end) (nav:node-content-octets element)
            (and octets (octets-white-space-normal-p octets start end "collapse")))
    (let* ((text (funcall text-fn))
           (normal (schema-normalized-value text type)))
      ;; EQ when no facet could change it
      (unless (or (eq text normal) (string= text normal))
        (funcall normalize element normal)))))

(defun %make-validation-context (vocabularies mode annotate mark partial ids safety &optional normalize normalize-elements)
  "A validation's context. SAFETY, the engine's *SAFETY*, is an argument:
   the caller reads it (NAV:CURRENT-SAFETY) on its own thread. The ANNOTATE-FN
   is the attributes' verdict's alone (an element is annotated by
   %ANNOTATE-WITH-TYPE), so a valid attribute's normalized value is handed to
   NORMALIZE there; a valid element's of simple content is handed to
   NORMALIZE-ELEMENTS where its content is judged (%FRAME-FINISH-SIMPLE)."
  (let ((ctx (%make-vctx :vocabularies vocabularies :mode mode :annotate annotate
                         :normalize normalize :normalize-elements normalize-elements
                         :mark mark :partial partial :ids ids :safety safety)))
    (setf (vctx-complain-fn ctx)
          (lambda (control &rest args) (apply #'%vctx-complain ctx control args))
          (vctx-complain-document-fn ctx)
          (lambda (control &rest args)
            (%vctx-note ctx (apply #'format nil control args) nil t))
          (vctx-annotate-fn ctx)
          (lambda (node type)
            (%annotate-with-type ctx node type)
            (when (vctx-normalize ctx)
              (%hand-normalized-value (vctx-normalize ctx) node type))))
    ctx))

(defun %annotate-with-type (ctx node type)
  "NODE's governing TYPE, recorded for the identity constraints' key values
   (*IC-NODE-TYPES*) and handed to the host's ANNOTATE."
  (when (and type *ic-node-types*)
    (setf (gethash node *ic-node-types*) type))
  ;; …and for an assertion's data model instance, where the host writes none
  (note-assertion-node-type node type)
  (when (and (vctx-annotate ctx) type)
    (let ((name (xsd-type-qname type)))
      (when name
        (funcall (vctx-annotate ctx) node (qname-namespace name) (qname-local name))))))

(defun %xsi-attr (element local)
  "The value of ELEMENT's xsi:LOCAL attribute, or NIL."
  (loop for a in (nav:attributes element)
        when (and (equal (or (nav:namespace-uri a) "") +xsi-uri+)
                  (equal (nav:local-name a) local))
          return (nav:string-value a)))

(defun %find-type-anywhere (uri local vocabularies)
  "The type Q{URI}LOCAL: a built-in, or one of VOCABULARIES'."
  (if (equal uri "http://www.w3.org/2001/XMLSchema")
      (find-type *builtin-registry* (xs-qname local))
      (loop for vocab in vocabularies
            for found = (and (equal (xsd-vocabulary-uri vocab) uri)
                             (find-type (xsd-vocabulary-registry vocab) (make-qname uri local)))
            when found return found)))

(defun %anytype-p (type)
  (let ((q (and type (xsd-type-qname type))))
    (and q (equal (qname-namespace q) "http://www.w3.org/2001/XMLSchema")
         (equal (qname-local q) "anyType"))))

(defun %whitespace-string-p (s)
  (every (lambda (ch) (member ch '(#\Space #\Tab #\Newline #\Return))) s))

;;; ------------------------------------------------------------------
;;; Values and attributes
;;; ------------------------------------------------------------------

(defun %value-complain (ctx text control &rest args)
  "A complaint about the value TEXT: pending when TEXT is empty (white space
   only), since a value typed into it can still satisfy the type, else an
   ordinary one (afl-fp, 2026-10-21)."
  (apply (if (%whitespace-string-p text) #'%vctx-complain-pending #'%vctx-complain)
         ctx control args))

(defun %validate-simple (ctx element text type path)
  "ELEMENT's TEXT against the simple TYPE: annotated, or a complaint. An
   empty TEXT (white space only) that the type refuses is the required field
   left empty, which a partial run counts pending (%VCTX-COMPLAIN-PENDING).
   True when TEXT is valid (internal record of 2026-12-05: its normalized value is then handed on)."
  (multiple-value-bind (ok kind) (validate-value-against-type text type)
    (cond
      ;; FIRST: the qualified names have no lexical parser (the next clause
      ;; would accept anything), and their value needs the prefix bound in
      ;; scope — QNAME-LITERAL-COMPLAINT
      ((and (type-derived-from-qname-or-notation-p type)
            (qname-literal-complaint text element type))
       (%value-complain ctx text "~a: ~a" path (qname-literal-complaint text element type))
       nil)
      ;; no parser anywhere in the chain: nothing to check against, accept
      ((and (not ok) (eq kind :no-lexical-parser)) (%annotate-with-type ctx element type) t)
      ((not ok)
       (%value-complain ctx text "~a: value ~s violates ~a of ~a"
                        path text kind (qname-local (xsd-type-qname type)))
       nil)
      (t (%annotate-with-type ctx element type) t))))

(defun %attribute-use-for (uses a-uri a-local)
  (find-if (lambda (u)
             (let ((q (attribute-decl-qname (attribute-use-decl u))))
               (and (equal (qname-local q) a-local)
                    (equal (or (qname-namespace q) "") a-uri))))
           uses))

(defun %exempt-attribute-p (a-uri a-local)
  "xsi: attributes and namespace declarations, which no attribute use governs."
  (or (equal a-uri +xsi-uri+)
      (equal a-uri "http://www.w3.org/2000/xmlns/")
      (equal a-local "xmlns")))

(defun %value-complain-fn (ctx attribute)
  "The complain function for ATTRIBUTE's value verdict: under a partial run,
   one that counts an empty value's complaint pending (%VALUE-COMPLAIN);
   otherwise the context's own (afl-fp, 2026-10-21)."
  (if (vctx-partial-run ctx)
      (let ((text (nav:string-value attribute)))
        (lambda (control &rest args) (apply #'%value-complain ctx text control args)))
      (vctx-complain-fn ctx)))

(defun %validate-one-attribute (ctx attribute element type uses path)
  (let* ((a-uri (or (nav:namespace-uri attribute) ""))
         (a-local (nav:local-name attribute))
         (use (%attribute-use-for uses a-uri a-local)))
    (cond
      ((%exempt-attribute-p a-uri a-local))
      ((and (null use)
            (attribute-admitted-by-wildcard-p type a-uri a-local (vctx-vocabularies ctx)
                                              #'cm-wildcard-admits-p))
       (note-wildcard-attribute-verdict attribute type element path (vctx-vocabularies ctx)
                                        (vctx-complain-fn ctx) (vctx-annotate-fn ctx)
                                        (vctx-ids ctx) (vctx-complain-document-fn ctx)))
      ((null use) (%vctx-complain ctx "~a/@~a: attribute is not declared" path a-local))
      (t
       ;; cvc-au (fixed) and cvc-id, then the value's verdict
       (note-attribute-value-constraints attribute use (attribute-decl-type (attribute-use-decl use))
                                         path (vctx-ids ctx) (vctx-complain-fn ctx)
                                         (vctx-complain-document-fn ctx))
       (note-attribute-value-verdict attribute (attribute-decl-type (attribute-use-decl use))
                                     element path a-local (%value-complain-fn ctx attribute)
                                     (vctx-annotate-fn ctx))))))

(defun %validate-attributes (ctx element type path)
  "Every attribute present declared and valid; every required one present —
   not asked of a PARTIAL element, whose attributes a nested failure may
   have interrupted. Under a partial run each attribute is the UNIT while
   it is judged, and a missing required one is pending."
  (let ((uses (and (typep type 'xsd-complex-type) (effective-attribute-uses type)))
        (run (vctx-partial-run ctx)))
    (dolist (attribute (nav:attributes element))
      (when run (setf (vctx-unit ctx) attribute))
      (%validate-one-attribute ctx attribute element type uses path))
    (when run (setf (vctx-unit ctx) element))
    (unless (vctx-partial ctx)
      (dolist (use uses)
        (when (attribute-use-required-p use)
          (let ((q (attribute-decl-qname (attribute-use-decl use))))
            (unless (find-if (lambda (a)
                               (and (equal (nav:local-name a) (qname-local q))
                                    (equal (or (nav:namespace-uri a) "")
                                           (or (qname-namespace q) ""))))
                             (nav:attributes element))
              (%vctx-complain-pending ctx "~a: required attribute @~a is missing" path (qname-local q)))))))))

;;; ------------------------------------------------------------------
;;; Opening a frame: the start tag
;;; ------------------------------------------------------------------

(defun %frame-xsi-type (ctx element type decl path)
  "cvc-elt 4: the type xsi:type names overrides TYPE. (values TYPE OK); OK
   NIL when it names no type — a precondition of assessment, so the
   element is assessed no further."
  (let ((value (%xsi-attr element "type")))
    (if (null value)
        (values type t)
        (multiple-value-bind (prefix local) (split-qname value)
          (let* ((uri (instance-qname-namespace prefix (nav:in-scope-namespace-bindings element)))
                 (named (and uri (%find-type-anywhere uri local (vctx-vocabularies ctx)))))
            (cond (named
                   (note-xsi-type-override named type decl path (vctx-complain-fn ctx))
                   (values named t))
                  (t (setf (vctx-xsi-unresolved-p ctx) t)
                     (%vctx-complain ctx "~a: xsi:type ~a does not name a known type" path value)
                     (values nil nil))))))))

(defun %frame-xsi-nil (ctx frame parent-ic)
  "xsi:nil, read AFTER xsi:type (cvc-elt clause 4 is said of a nilled
   element too). T when it settled the frame: :NILLED — its content and
   attributes judged at the close, in its PARENT's identity-constraint
   table — or :DEAD."
  (multiple-value-bind (nil-value complaint) (xsi-nil-effective (%xsi-attr (vframe-element frame) "nil"))
    (when complaint (%vctx-complain ctx "~a/@xsi:nil: ~a" (vframe-path frame) complaint))
    (when (member nil-value '("true" "1") :test #'equal)
      (if (and (vframe-decl frame) (element-decl-nillable (vframe-decl frame)))
          (setf (vframe-kind frame) :nilled (vframe-ic frame) parent-ic)
          (progn (%vctx-complain ctx "~a: xsi:nil on an element whose declaration is not nillable"
                                 (vframe-path frame))
                 (setf (vframe-kind frame) :dead)))
      t)))

(defun %frame-begin-lax (ctx frame)
  "Lax descent: the attributes with global declarations, then each child
   by its own declaration (%VFRAME-CHILD)."
  (setf (vframe-kind frame) :lax)
  (note-lax-attribute-constraints (vframe-element frame) (vframe-path frame) (vctx-vocabularies ctx)
                                  (vctx-ids ctx) (vctx-complain-fn ctx) (vctx-complain-document-fn ctx)))

(defun %frame-begin-content (ctx frame)
  "The governing type's start-tag work: attributes, and the content kind
   the children will be judged by."
  (let ((type (vframe-type frame)) (element (vframe-element frame)) (path (vframe-path frame)))
    (cond
      ((null type)
       (%vctx-complain ctx "~a: declaration has no resolvable type" path)
       (setf (vframe-kind frame) :typeless))
      ;; xs:anyType: anything, laxly — declared descendants still assessed
      ((%anytype-p type)
       (%annotate-with-type ctx element type)
       (%frame-begin-lax ctx frame))
      ((typep type 'xsd-complex-type)
       (%validate-attributes ctx element type path)
       (setf (vframe-content frame) (xsd-complex-type-content-type type)
             ;; where this element's text complaints go (%FRAME-PLACE-TEXT-COMPLAINTS)
             (vframe-text-mark frame) (vctx-violations ctx))
       (when (member (vframe-content frame) '(:element-only :mixed))
         (setf (vframe-cm frame)
               (cm-start type :vocabularies (vctx-vocabularies ctx) :partial (vctx-partial ctx)
                              :reuse (pop (vctx-cm-pool ctx))))))
      (t
       ;; a simple type: cvc-type 3.1.1, no attributes
       (note-simple-type-attributes element path (vctx-complain-fn ctx))
       (setf (vframe-content frame) :simple-type)))))

(defun %frame-declaration-complaints (ctx frame)
  "cvc-elt clauses 2 and 5 at FRAME's start tag (NOTE-ELEMENT-DECLARATION-
   COMPLAINTS). A STREAMED frame cannot read its children there: it asks
   clause 2 now and marks where clause 5's complaint goes (FIXED-MARK), to
   be settled at its first element child or its close
   (%FRAME-SETTLE-VALUE-CONSTRAINT; 2026-10-20, XT1)."
  (let ((decl (vframe-decl frame)))
    (cond ((not (vctx-streamed ctx))
           (note-element-declaration-complaints (vframe-element frame) decl (vframe-path frame)
                                                (vctx-complain-fn ctx)))
          (decl
           (note-element-abstract decl (vframe-path frame) (vctx-complain-fn ctx))
           (when (or (element-decl-fixed decl) (element-decl-default decl))
             (setf (vframe-fixed-mark frame) (list (vctx-violations ctx))))))))

(defun %vframe-open (ctx element type decl path parent-ic)
  "ELEMENT's start tag, assessed against DECL and TYPE (XSD 1.1
   conditional type assignment first, then xsi:type, then xsi:nil — the
   instance's overrides apply before the declared type does)."
  (let* ((type (selected-alternative-type decl type element))
         (frame (%vframe-acquire ctx element path
                                 (or parent-ic
                                     (and decl (element-decl-identity-constraints decl)
                                          (if (vctx-streamed ctx)
                                              (vctx-stream-ic-types ctx)
                                              (make-hash-table :test 'eq)))))))
    ;; a partial run's complaints from here are this element's
    (setf (vframe-opened frame)
          (and (vctx-partial-run ctx)
               (progn (setf (vctx-unit ctx) element) (list :open type decl parent-ic))))
    (setf (vframe-decl frame) decl (vframe-assessed frame) t)
    (multiple-value-bind (type ok) (%frame-xsi-type ctx element type decl path)
      (setf (vframe-type frame) type)
      (cond ((not ok) (setf (vframe-kind frame) :dead))
            ((%frame-xsi-nil ctx frame parent-ic))
            (t
             ;; cvc-elt 2 and 5.2.2: abstract, fixed — where the old walk
             ;; asked them, so the complaints keep their order. Its fixed
             ;; half reads the children: a stream driver asks it at the
             ;; first child (element content) or the close (the value).
             (%frame-declaration-complaints ctx frame)
             (let ((*ic-node-types* (vframe-ic frame)))
               (%frame-begin-content ctx frame)))))
    frame))

(defvar *annotate-not-known-elements* nil
  "Whether lax descent annotates an element no declaration governs xs:anyType (T)
   or leaves it unannotated, xs:untyped to the host (NIL, the default). Its
   [validity] is notKnown: XDM 3.1 §3.3.1.1 Element and Attribute Node Types, `The
   [validity] property exists and is \" notKnown \", the schema type of an element
   is xs:anyType', and XSLT 3.0 §25.4.1 Validating Constructed Elements and
   Attributes, of lax validation, `Any nodes whose validation outcome is a validity
   property of notKnown are annotated as xs:anyType in the case of an element, and
   xs:untypedAtomic in the case of an attribute' — the attribute is left as it is.
   THE ATTRIBUTE IS THE HOSTS' REFINEMENT, BOOKED (internal record of 2026-12-07, decision of 2026-12-07):
   the XDM sentence's general rule gives it `the type of an attribute is
   xs:anySimpleType', and XQuery 3.1 §3.21, spec:fn-40#xsd-validation and XSLT
   3.0 §25.4.1.1 each give xs:untypedAtomic; the engine reads the host's
   sentence, booked as EVAL's spec rule
   :XQUERY31-3.21-NOT-KNOWN-ATTRIBUTE-UNTYPED-ATOMIC.
   An XSLT transformation binds it T (XSLT::CALL-WITH-TRANSFORM-SCOPE), so every
   validation it asks annotates as the text gives, streamed and tree alike, the
   frames being both drivers' (%LAX-FRAME; the reference walk's
   VALIDATE-LAX-SUBTREE the same); the lax pass CL makes over a document fn:doc
   reads under the imported schemas, which no instruction asked for, binds it NIL
   (XSLT::VALIDATED-SOURCED-DOCUMENT). XQuery's validate expression and
   fn:xsd-validator (fn:doc's and fn:parse-xml's xsd-validation option with
   it) bind it T around their own assessment, XQuery 3.1 §3.21 Validate
   Expressions and spec:fn-40#xsd-validation “XSD validation” giving the same xs:anyType
   (XQ::EVAL-VALIDATE, XQ::XSD-VALIDATOR-ASSESS; internal record of 2026-12-07). Until internal record of 2026-12-06
   no caller could ask: lax validation of an undeclared element left it
   xs:untyped at every instruction door (internal record of 2026-12-06 F3).")

(defun %lax-frame (ctx element path parent-ic)
  "An element no declaration governs, reached by lax descent: annotated xs:anyType
   when *ANNOTATE-NOT-KNOWN-ELEMENTS* (its validity notKnown), else left as it is."
  (let ((frame (%vframe-acquire ctx element path parent-ic)))
    (when *annotate-not-known-elements*
      ;; the frame's type too, the state an element declared xs:anyType is in
      ;; (%FRAME-BEGIN-CONTENT): a stream writes an element's annotation from
      ;; it at the start tag (XSD::%XVT-OPEN-OBLIGATIONS)
      (setf (vframe-type frame) (anytype-canonical))
      (%annotate-with-type ctx element (vframe-type frame)))
    (setf (vframe-opened frame)
          (and (vctx-partial-run ctx)
               (progn (setf (vctx-unit ctx) element) (list :lax parent-ic))))
    (let ((*ic-node-types* parent-ic)) (%frame-begin-lax ctx frame))
    frame))

;;; ------------------------------------------------------------------
;;; Children and text
;;; ------------------------------------------------------------------

(defun %lax-child-frame (ctx frame child)
  "Lax descent's child: its own declaration, or its xsi:type, or lax again."
  (let* ((uri (or (nav:namespace-uri child) "")) (local (nav:local-name child))
         (path (child-path (vframe-path frame) local))
         (decl (cm-find-declaration uri local (vctx-vocabularies ctx))))
    (cond (decl (%vframe-open ctx child (element-decl-type decl) decl path (vframe-ic frame)))
          ;; no declaration but an xsi:type: assessed against that type
          ((%xsi-attr child "type") (%vframe-open ctx child nil nil path (vframe-ic frame)))
          (t (%lax-frame ctx child path (vframe-ic frame))))))

(defun %wildcard-child-frame (ctx frame child wildcard)
  "A child an xs:any matched, by its {process contents}."
  (let* ((uri (or (nav:namespace-uri child) "")) (local (nav:local-name child))
         (path (child-path (vframe-path frame) local))
         (process (wildcard-process-contents wildcard))
         (decl (and (not (eq process :skip)) (cm-find-declaration uri local (vctx-vocabularies ctx)))))
    (cond ((eq process :skip) nil)
          (decl (%vframe-open ctx child (element-decl-type decl) decl path (vframe-ic frame)))
          ((eq process :strict)
           (%vctx-complain ctx "~a: no top-level declaration for ~a matched by a strict wildcard"
                           (vframe-path frame) local)
           nil)
          ;; lax: unvalidated itself, but a declared descendant is still bound
          (t (%lax-frame ctx child path (vframe-ic frame))))))

(defun %complain-content (ctx frame violation &optional pending)
  "VIOLATION, a content automaton's (CONTROL . ARGS), made FRAME's complaint
   at FRAME's path, through %VCTX-COMPLAIN as it always was, or
   %VCTX-COMPLAIN-PENDING when a partial run found that insertion alone
   would discharge it."
  (apply (if pending #'%vctx-complain-pending #'%vctx-complain)
         ctx (concatenate 'string "~a: " (car violation)) (vframe-path frame) (cdr violation)))

(defun %content-step (ctx frame child uri local)
  "FRAME's content automaton takes CHILD, Q{URI}LOCAL (CM-STEP): its values.
   On :FAIL the frames stop, with the complaint and no further child
   assessed. The exception is a partial run listening (VCTX-ON-CONTENT-FAIL):
   it is handed the state as it stood before CHILD, and its values say what
   follows, :CONSUMED and the term when it admits CHILD under a recovery
   (partial-validation.lisp; afl-fp, 2026-10-21)."
  (let* ((hook (vctx-on-content-fail ctx))
         (before (and hook (copy-cm-state (vframe-cm frame)))))
    (multiple-value-bind (outcome term type decl) (cm-step (vframe-cm frame) uri local)
      (cond ((not (eq outcome :fail)) (values outcome term type decl))
            (hook (funcall hook ctx frame child before term))
            (t (setf (vframe-cm-done frame) t)
               (when term (%complain-content ctx frame term))
               :fail)))))

(defun %content-child-frame (ctx frame child)
  "An element child of element-only or mixed content: the parent's content
   automaton takes it (%CONTENT-STEP), and it is assessed by the declaration
   or wildcard it matched. After a content violation no further child is,
   unless a partial run recovered."
  (let ((uri (or (nav:namespace-uri child) "")) (local (nav:local-name child)))
    (cond
      ((vframe-cm-done frame) nil)
      ((null (vframe-cm frame))
       (setf (vframe-cm-done frame) t)
       (%vctx-complain ctx "~a: element ~a is not permitted by the content model" (vframe-path frame) local)
       nil)
      (t
       (multiple-value-bind (outcome term type decl) (%content-step ctx frame child uri local)
         (cond
           ((not (eq outcome :consumed)) nil)
           ((typep term 'xsd-wildcard) (%wildcard-child-frame ctx frame child term))
           (t (%vframe-open ctx child type decl (child-path (vframe-path frame) local)
                            (vframe-ic frame)))))))))

(defun %note-element-content-once (ctx frame control)
  (unless (vframe-seen frame)
    (setf (vframe-seen frame) t)
    (%vctx-complain ctx control (vframe-path frame))))

(defun %vframe-child (ctx frame child)
  "An element CHILD of FRAME's element: its frame, or NIL when it is not
   to be assessed."
  (let ((*ic-node-types* (vframe-ic frame)))
    (case (vframe-kind frame)
      (:lax (%lax-child-frame ctx frame child))
      (:nilled (setf (vframe-seen frame) t) nil)
      (:validate
       (case (vframe-content frame)
         ((:element-only :mixed) (%content-child-frame ctx frame child))
         (:empty (%vctx-complain ctx "~a: element content in an empty type" (vframe-path frame)) nil)
         (:simple (%note-element-content-once ctx frame "~a: element content in a simple-content type") nil)
         (:simple-type (%note-element-content-once ctx frame "~a: element content in a simple type") nil)
         (t nil)))
      (t nil))))

(defun %frame-empties-whitespace-p (frame)
  "Does PSVI construction empty a whitespace-only text child of FRAME's
   element — XDM 3.1 §6.7.4 Construction from a PSVI, `if the resulting
   Text Node consists entirely of whitespace and … that parent is an
   element and its {content type} is not “mixed”, then the content of the
   Text Node is the zero-length string' — as this validator applies it: a
   validated frame with element-only content (empty and simple content are
   not marked; the routes agree on that first). The one test for the tree's
   mark (%VFRAME-TEXT) and the stream's drop (XSD-TAP-ATTACH's decision;
   W3c, 2026-10-21 — until then the streamed route kept the node, and
   position() counted it: XSLT30TS streamable-019)."
  (and (eq (vframe-kind frame) :validate)
       (eq (vframe-content frame) :element-only)))

(defun %frame-simple-content-type (frame)
  "The simple type FRAME's element's text is judged against, or NIL: its type's
   own for a simple type, its simple content's (SIMPLE-CONTENT-VALIDATION-TYPE)
   for a complex type with simple content — %FRAME-FINISH-CONTENT's two."
  (case (vframe-content frame)
    (:simple-type (vframe-type frame))
    (:simple (simple-content-validation-type (vframe-type frame)))))

(defun %frame-holds-text-p (frame)
  "Does a stream present FRAME's element's text at its end tag, as one text node
   of its [schema normalized value], holding back the text its events give? A
   validated element of simple content whose type's white space a facet can
   change: a list's, a union's (by the member that accepts it), replace's or
   collapse's (XSD 1.1 Part 2 §4.3.6 whiteSpace). XDM 3.1 §6.2.4 Construction
   from a PSVI: `If the element has a simple type or a complex type with simple
   content: its string-value is the [schema normalized value] of the node', of
   whose children `the processor may use a sequence of nodes containing the
   Processing Instruction and Comment Nodes corresponding to the processing
   instruction and comment information items found in the [children] property,
   plus an optional single Text Node whose string value is the [schema
   normalized value]'. The stream's half of %HAND-ELEMENT-NORMALIZED-VALUE: the
   tree's copy gives the element the same text, last (XSD-TAP-ATTACH). Asked
   once a frame, at its first text, and kept (VFRAME-HELD). internal record of 2026-12-05."
  (let ((held (vframe-held frame)))
    (if (eq held :unasked)
        (setf (vframe-held frame)
              (and (eq (vframe-kind frame) :validate)
                   (let ((type (%frame-simple-content-type frame)))
                     (and type
                          (or (typep type '(or xsd-list-type xsd-union-type))
                              (member (xsd-facet-effective type :white-space) '("replace" "collapse")
                                      :test #'equal))
                          t))))
        held)))

(defun %frame-held-text (frame)
  "The text a stream presents at the end tag of FRAME's element, whose text it
   held (%FRAME-HOLDS-TEXT-P): the [schema normalized value] of the text its
   events gave. internal record of 2026-12-05."
  (schema-normalized-value (or (vframe-text frame) "") (%frame-simple-content-type frame)))

(defun %vframe-text (ctx frame text)
  "A character child TEXT of FRAME's element."
  (let ((ws (nav:node-whitespace-only-p text)))
    (if (and ws (%frame-empties-whitespace-p frame))
        ;; PSVI construction empties it (XSD 1.0 §3.4.4) — the host's
        ;; DM:STRING-VALUE only; the node stays a child of the tree
        (when (vctx-mark ctx) (funcall (vctx-mark ctx) text))
        (case (vframe-kind frame)
          (:nilled (unless ws (setf (vframe-seen frame) t)))
          (:validate
           (case (vframe-content frame)
             ;; held to the close, to stand ahead of the children's complaints
             (:element-only (incf (vframe-texts frame)))
             (:empty (unless (%whitespace-string-p (nav:string-value text))
                       (%vctx-complain ctx "~a: text content in an empty type" (vframe-path frame))))))))))

;;; ------------------------------------------------------------------
;;; Closing a frame: the end tag
;;; ------------------------------------------------------------------

(defun %frame-settle-value-constraint (ctx frame)
  "A STREAMED frame's cvc-elt clause 5 (NOTE-ELEMENT-VALUE-CONSTRAINT),
   asked of the child kinds and text its events showed — at its first
   element child, or at its close — once, when FIXED-MARK holds one. A
   complaint is placed at FIXED-MARK, where the tree made it at the start
   tag, ahead of the attributes' (%VCTX-INSERT-AT-MARK; 2026-10-20, XT1)."
  (let ((mark (vframe-fixed-mark frame)))
    (when (consp mark)
      (setf (vframe-fixed-mark frame) t)
      (let ((complaints '()))
        (note-element-value-constraint (vframe-element frame) (vframe-decl frame) (vframe-kinds frame)
                                       (lambda () (or (vframe-text frame) "")) (vframe-path frame)
                                       (lambda (control &rest args)
                                         (push (apply #'format nil control args) complaints)))
        (when complaints
          (%vctx-insert-at-mark ctx (nreverse complaints) (car mark)))))))

(defun %frame-element-text (ctx frame)
  "FRAME's element's text as validation reads it: VALIDATION-ELEMENT-TEXT
   over the tree, or — STREAMED — its value constraint's while it takes
   one, else the text its events gave (2026-10-20, XT1)."
  (let ((element (vframe-element frame)))
    (cond ((not (vctx-streamed ctx)) (validation-element-text element))
          ((and *cvc-elt-normalized-value* (eq (car *cvc-elt-normalized-value*) element))
           (cdr *cvc-elt-normalized-value*))
          (t (or (vframe-text frame) "")))))

(defun %frame-finish-simple (ctx frame type)
  "FRAME's simple content against TYPE: settled by its octets where the
   document keeps them, else by its text (%FRAME-ELEMENT-TEXT). A valid
   element's [schema normalized value], when it is not its text, is handed
   to the host's NORMALIZE-ELEMENTS (%HAND-ELEMENT-NORMALIZED-VALUE; internal record of 2026-12-05)."
  (let ((element (vframe-element frame))
        (normalize (vctx-normalize-elements ctx)))
    (if (element-octets-settle-type-p element type)
        (progn (%annotate-with-type ctx element type)
               (when normalize
                 (%hand-element-normalized-value normalize element type
                                                 (lambda () (%frame-element-text ctx frame))))
               t)
        (let ((text (%frame-element-text ctx frame)))
          (when (and (%validate-simple ctx element text type (vframe-path frame)) normalize)
            (%hand-element-normalized-value normalize element type (lambda () text)))
          nil))))

(defun %vctx-insert-at-mark (ctx complaints mark)
  "COMPLAINTS, made now, placed in the violations at MARK — a tail the
   violations had earlier, so they stand ahead of every complaint made
   since (the violations are newest first). Only the cells made since are
   walked. A stream driver's ON-VIOLATION hears of each now (2026-10-20,
   XT1: shared by the held text complaints and a streamed frame's value
   constraint, which settle later than the tree makes them)."
  (if (eq (vctx-violations ctx) mark)
      (setf (vctx-violations ctx) (append complaints mark))
      (let ((cell (vctx-violations ctx)))
        (loop until (eq (cdr cell) mark) do (setf cell (cdr cell)))
        (setf (cdr cell) (append complaints mark))))
  (when (vctx-on-violation ctx)
    (dolist (c complaints) (funcall (vctx-on-violation ctx) c nil))))

(defun %frame-place-text-complaints (ctx frame)
  "FRAME's held text complaints (one per non-whitespace text child of
   element-only content), made now and placed at its TEXT-MARK: after its
   start-tag work, ahead of every complaint its children made — the order
   the old walk gave, which gathered them before matching (2026-10-19,
   SX3). The violations are newest first, so the complaints made since the
   mark are the cells before it: the walk is over those, and only when a
   text complaint is held."
  (let ((n (vframe-texts frame)) (mark (vframe-text-mark frame)))
    (when (plusp n)
      (let ((texts (loop repeat n
                         collect (format nil "~a: text content in an element-only type" (vframe-path frame)))))
        (%vctx-insert-at-mark ctx texts mark)))))

(defun %frame-finish-automaton (ctx frame &optional pending)
  "FRAME's content automaton told that no child follows (CM-FINISH), once:
   a complaint when the model is not satisfied. PENDING comes from a partial
   run, which finishes the automaton itself, before the close, having asked
   whether insertion alone can still satisfy it (afl-fp, 2026-10-21). The
   complaint lands in the same place either way: the text complaints the
   close inserts go at the frame's earlier mark."
  (when (and (vframe-cm frame) (not (vframe-cm-done frame)))
    (setf (vframe-cm-done frame) t)
    (multiple-value-bind (ok violation) (cm-finish (vframe-cm frame))
      (when (and (not ok) violation)
        (%complain-content ctx frame violation pending)))))

(defun %frame-finish-content (ctx frame)
  "The content judged now that it is complete; for a complex type, the
   element annotated and then its assertions asked (NOTE-TYPE-ASSERTIONS,
   internal record of 2026-11-24). A STREAMED frame's element keeps no subtree to evaluate an
   assertion over, so its assertions are not asked (a recorded residue)."
  (let ((element (vframe-element frame)) (type (vframe-type frame)) (path (vframe-path frame)))
    (case (vframe-content frame)
      ((:element-only :mixed)
       (%frame-place-text-complaints ctx frame)
       (%frame-finish-automaton ctx frame))
      (:simple
       (let ((content-type (simple-content-validation-type type)))
         (unless (%frame-finish-simple ctx frame content-type)
           ;; cvc-id for simple content too: XSD 1.1 Part 1 §3.17.5.2,
           ;; `Element information items that have complex types with
           ;; simple content can appear in the ·eligible item set·'
           ;; (internal record of 2026-11-23, decision of 2026-11-23; the W3C suite's saxon id008)
           (note-id-constraints element (%frame-element-text ctx frame) content-type path
                                (nav:local-name element) (vctx-ids ctx) (vctx-complain-document-fn ctx)))))
      (:simple-type
       (unless (%frame-finish-simple ctx frame type)
         ;; cvc-id for an element's content, as for an attribute's
         (note-id-constraints element (%frame-element-text ctx frame) type path
                              (nav:local-name element) (vctx-ids ctx) (vctx-complain-document-fn ctx)))))
    (when (member (vframe-content frame) '(:element-only :mixed :empty :simple))
      (%annotate-with-type ctx element type)
      (unless (vctx-streamed ctx)
        (note-type-assertions element type path (vctx-complain-fn ctx))))))

(defun %frame-close-nilled (ctx frame)
  "A nilled element: no content allowed; its type annotated and, being a
   complex type's, its attributes still judged (cvc-complex-type clause 2)."
  (let ((type (vframe-type frame)) (element (vframe-element frame)))
    (if (vframe-seen frame)
        (%vctx-complain ctx "~a: xsi:nil='true' on an element with content" (vframe-path frame))
        (progn (%annotate-with-type ctx element type)
               (when (typep type 'xsd-complex-type)
                 (%validate-attributes ctx element type (vframe-path frame)))))))

(defun %frame-value-constraint-text (ctx frame)
  "The value constraint FRAME's element takes (cvc-elt clause 5.1): from the
   tree (ELEMENT-VALUE-CONSTRAINT-TEXT), or — STREAMED — from the kinds its
   events showed, its clause 5 settled first (2026-10-20, XT1)."
  (if (vctx-streamed ctx)
      (progn (%frame-settle-value-constraint ctx frame)
             (element-value-constraint-taken (vframe-decl frame) (vframe-kinds frame)))
      (element-value-constraint-text (vframe-element frame) (vframe-decl frame))))

(defun %vframe-close (ctx frame)
  "FRAME's end tag. A STREAMED frame settles its value constraint first
   (%FRAME-SETTLE-VALUE-CONSTRAINT), and leaves its identity constraints to
   the stream driver's :SCOPE obligation (XSD-VALIDATING-TAP's seam for
   step K; 2026-10-20, XT1): CHECK-IDENTITY-CONSTRAINTS reads the subtree."
  (let ((*ic-node-types* (vframe-ic frame))
        (element (vframe-element frame)) (decl (vframe-decl frame)))
    (case (vframe-kind frame)
      (:dead nil)
      (:nilled (%frame-close-nilled ctx frame))
      (t
       (when (vframe-assessed frame)
         ;; validated by its value constraint when it takes one (cvc-elt 5.1.2)
         (let ((*cvc-elt-normalized-value*
                 (let ((text (%frame-value-constraint-text ctx frame)))
                   (and text (cons element text)))))
           (when (eq (vframe-kind frame) :validate) (%frame-finish-content ctx frame))
           ;; XSD 1.1 Part 1 §3.11.4, its subtree assessed first
           (when (and decl (element-decl-identity-constraints decl) (not (vctx-streamed ctx)))
             (check-identity-constraints element decl (vframe-path frame) (vctx-complain-fn ctx)
                                         (vctx-ic-tables ctx)))))))))

;;; ------------------------------------------------------------------
;;; The tree driver, and the roots
;;; ------------------------------------------------------------------

(defun %drive-tree (ctx frame)
  "The TREE DRIVER: FRAME's element's children in document order — text to
   %VFRAME-TEXT, elements to %VFRAME-CHILD and, when it opens one, the
   child's own subtree — then its close. A dead frame takes no events."
  (unless (eq (vframe-kind frame) :dead)
    (dolist (c (nav:child-nodes (vframe-element frame)))
      (case (nav:node-type c)
        (:text (%vframe-text ctx frame c))
        (:element (let ((child (%vframe-child ctx frame c)))
                    (when child (%drive-tree ctx child)))))))
  (%vframe-close ctx frame)
  (%vframe-release ctx frame))

(defun %root-frame (ctx element path top-p)
  "A validation root's frame: its top-level declaration, or its xsi:type
   (XSD 1.1 Part 1 §3.3.4.4), or — none — XTTE1512's case under strict
   (NIL, complained) and lax descent under lax. TOP-P: the outermost root,
   whose missing declaration the construction seam asks about. Out of
   %VALIDATE-ROOT 2026-10-20 (XT1), for the stream driver to open too."
  (let* ((uri (or (nav:namespace-uri element) "")) (local (nav:local-name element))
         (decl (cm-find-declaration uri local (vctx-vocabularies ctx))))
    (cond
      (decl (%vframe-open ctx element (element-decl-type decl) decl path nil))
      ((%xsi-attr element "type") (%vframe-open ctx element nil nil path nil))
      (t
       (when top-p (setf (vctx-root-found-p ctx) nil))
       (if (eq (vctx-mode ctx) :strict)
           (progn (%vctx-complain ctx "~a: no top-level declaration for ~a~@[ in ~a~]"
                                  path local (and (plusp (length uri)) uri))
                  nil)
           (%lax-frame ctx element path nil))))))

(defun %validate-root (ctx element path top-p &optional (drive #'%drive-tree))
  "A validation root (%ROOT-FRAME), driven over the tree by DRIVE, a
   function of (CTX FRAME): %DRIVE-TREE, or a partial run's twin
   (partial-validation.lisp; afl-fp, 2026-10-21), for which the root is the
   unit its complaints fall under."
  (when (vctx-partial-run ctx) (setf (vctx-unit ctx) element))
  (let ((frame (%root-frame ctx element path top-p)))
    (when frame (funcall drive ctx frame))))

(defun %type-validation-roots (node)
  "The elements a direct-type validation of NODE validates against its
   type: NODE itself if it is an element, a DOCUMENT node's element
   children, NIL for any other node (which the caller refuses). The one
   owner of that shape for the frames (%VALIDATE-BY-TYPE) and the reference
   walk (VALIDATE-INSTANCE-REFERENCE) alike. XSLT 3.0 §25.4.2 Validating
   Document Nodes: `The single element node child is validated, using the
   supplied values of the validation and type attributes'. Added
   2026-10-29 (internal record of 2026-10-29 S3)."
  (case (nav:node-type node)
    (:element (list node))
    (:document (remove :element (nav:child-nodes node) :key #'nav:node-type :test-not #'eq))))

(defun %validate-by-type (ctx node type drive)
  "NODE against TYPE, the direct-type seam, each frame driven by DRIVE. An
   element is validated against TYPE; a DOCUMENT node's element child is
   (%TYPE-VALIDATION-ROOTS). XSLT 3.0 §25.4.2 Validating Document Nodes: `The single element node
   child is validated, using the supplied values of the validation and
   type attributes' — the type `refers to the required type of the element
   node that is the only element child of the document node. It does not
   refer to the type of the document node itself'; XQuery 3.1 §3.21
   Validate Expressions alike: `the validated element means either the
   operand node or (if the operand node is a document node) its element
   child'. Until 2026-10-29 a document node was refused here (`cannot
   validate a document node against a named type'), so fn:doc's and
   fn:parse-xml's `type Q{…}T' xsd-validation was FODC0014 (QT4
   fn-doc-40-064, fn-doc-available-40-064, parse-xml-433; internal record of 2026-10-29 S3).
   Whether the document holds exactly one element is each caller's check
   (XTTE1550, XQDY0061, fn:xsd-validator's XPTY0004)."
  (unless (member (nav:node-type node) '(:element :document))
    (%vctx-complain ctx "cannot validate a ~a node against a named type" (nav:node-type node)))
  (dolist (e (%type-validation-roots node))
    (funcall drive ctx (%vframe-open ctx e type nil (format nil "/~a" (nav:local-name e)) nil))))

(defun %validate-node (ctx node type &optional (drive #'%drive-tree))
  "NODE against TYPE (the xsl:*/@type seam, %VALIDATE-BY-TYPE), or by
   declaration lookup; each root's frame driven by DRIVE (%VALIDATE-ROOT)."
  (let ((kind (nav:node-type node)))
    (cond
      (type (%validate-by-type ctx node type drive))
      ((eq kind :document)
       (dolist (c (nav:child-nodes node))
         (when (eq (nav:node-type c) :element)
           (%validate-root ctx c (format nil "/~a" (nav:local-name c)) t drive))))
      ((eq kind :element) (%validate-root ctx node (format nil "/~a" (nav:local-name node)) t drive))
      (t (%vctx-complain ctx "cannot validate a ~a node" kind)))))

;;; ------------------------------------------------------------------
;;; *SAFETY* 3: the frames and the reference walk, compared
;;; ------------------------------------------------------------------

(define-condition validation-cross-check-failure (error)
  ((node :initarg :node :reader validation-cross-check-node)
   (reference :initarg :reference :reader validation-cross-check-reference)
   (frames :initarg :frames :reader validation-cross-check-frames))
  (:report (lambda (c s)
             (format s "internal error: VALIDATE-INSTANCE's frames and the reference walk ~
                        (VALIDATE-INSTANCE-REFERENCE) disagree, first at ~a: reference ~s, frames ~s"
                     (validation-cross-check-node c) (validation-cross-check-reference c)
                     (validation-cross-check-frames c))))
  (:documentation "An engine-defined internal error, raised at *SAFETY* 3: a defect in
   this engine's validator, never a validity verdict on the instance."))

(defun %first-index-difference (label ref new)
  "Where the lists REF and NEW, compared IN ORDER, first part: (WHERE
   REF-ITEM NEW-ITEM), WHERE naming LABEL and the index, an item past its
   list's end :ABSENT — or NIL when they are EQUAL. In order (2026-10-19,
   SX2): step X compared sets, so a repeated complaint, a node annotated
   twice, or any order difference passed."
  (let ((i (mismatch ref new :test #'equal)))
    (when i
      (flet ((at (list) (let ((tail (nthcdr i list))) (if tail (car tail) :absent))))
        (list (format nil "~a ~d" label i) (at ref) (at new))))))

(defun %cross-check-difference (ref new ref-annotations new-annotations)
  "Where the reference result REF and the frames' NEW first differ, or NIL
   when they agree: (values WHERE REFERENCE FRAMES). The root flags first,
   then the violations, the document violations and the annotations (each
   (NODE URI LOCAL), in the order made), each compared IN ORDER and named
   by its first differing index (%FIRST-INDEX-DIFFERENCE)."
  (destructuring-bind (rv rfound rxsi rdoc) ref
    (destructuring-bind (nv nfound nxsi ndoc) new
      (values-list
       (if (not (and (equal rfound nfound) (equal rxsi nxsi)))
           (list "the root (declaration found / xsi:type unresolved)" (list rfound rxsi) (list nfound nxsi))
           (or (%first-index-difference "violation" rv nv)
               (%first-index-difference "document violation" rdoc ndoc)
               (%first-index-difference "annotation" ref-annotations new-annotations)))))))

(defun %validation-reference-run (node vocabularies args)
  "*SAFETY* 3's first half: the reference walk on NODE as the caller handed
   it — (REFERENCE ANNOTATIONS), its four values and what it annotated, in
   the order made. It annotates nothing and builds nothing: its ANNOTATE
   and MARK-INSIGNIFICANT-WHITESPACE only record, and the value-constraint
   hook is off for it. It runs BEFORE the frames (2026-10-19, SX4): run
   after, it read a tree the frames had changed through the caller — the
   host's annotations turn on the default-attribute materializer, and the
   hook gives an empty element its default text."
  (let ((annotations '()))
    (let ((reference
            (let ((*element-value-constraint-hook* nil)
                  (*annotating-vocabularies* *annotating-vocabularies*))
              (multiple-value-list
               (apply #'validate-instance-reference node vocabularies
                      :annotate (lambda (n u l) (push (list n u l) annotations))
                      :mark-insignificant-whitespace (lambda (n) (declare (ignore n)))
                      args)))))
      (list reference (nreverse annotations)))))

(defun %validation-cross-check (reference new new-annotations)
  "*SAFETY* 3's second half: REFERENCE (%VALIDATION-REFERENCE-RUN's) against
   the frames' NEW, their four values, and NEW-ANNOTATIONS, in the order
   made — any difference is the internal error VALIDATION-CROSS-CHECK-FAILURE
   naming where they first part."
  (destructuring-bind (ref ref-annotations) reference
    (multiple-value-bind (where r f) (%cross-check-difference ref new ref-annotations new-annotations)
      (when where
        (error 'validation-cross-check-failure :node where :reference r :frames f)))))

;;; ------------------------------------------------------------------
;;; The entry point
;;; ------------------------------------------------------------------

(defun %vctx-result (ctx)
  "VALIDATE-INSTANCE's four values, as a list, from CTX's accumulators —
   for the tree and the stream driver alike (2026-10-20, XT1)."
  (list (reverse (vctx-violations ctx)) (vctx-root-found-p ctx)
        (vctx-xsi-unresolved-p ctx) (reverse (vctx-document-violations ctx))))

(defun %validate-instance-frames (node vocabularies mode annotate type mark partial safety &optional normalize normalize-elements)
  "The four values of VALIDATE-INSTANCE, by the frames, their context
   constructed with SAFETY."
  (let ((ctx (%make-validation-context vocabularies mode annotate mark partial
                                       (assessment-id-table node) safety normalize normalize-elements)))
    (%validate-node ctx node type)
    (%complain-unresolved-idrefs (vctx-ids ctx) (vctx-complain-document-fn ctx))
    (%vctx-result ctx)))

(defun note-annotating-vocabularies (vocabularies)
  "VOCABULARIES (an import closure) entered in *ANNOTATING-VOCABULARIES*:
   one entry per namespace URI, newest first — the newest validator of a
   namespace is the one whose names an annotation most recently took.
   GLOBAL ON PURPOSE (SV0b, 2026-10-20): a validated node's annotation is
   resolved after its validation returns, and after the execution that
   validated it ends, by whatever later reads the node. Rebinding this per
   validation, per execution, or per execution over the outer list each
   failed tested answers (XSLT30TS notation, strip-type-annotations; the
   xqueryx validate and strip cells). Bounded at one entry per namespace
   URI. Out of VALIDATE-INSTANCE 2026-10-20 (XT1), for the stream driver."
  (dolist (v vocabularies)
    (setf *annotating-vocabularies*
          (cons v (remove (xsd-vocabulary-uri v) *annotating-vocabularies*
                          :key #'xsd-vocabulary-uri :test #'equal)))))

(defvar *schema-compiled-validation* t
  "VALIDATE-INSTANCE first offers a scaffold document or element to the schema-compiled pass
   (schema-compiled.lisp: SCHEMA-COMPILED-DOOR); a document it judges valid is answered from it,
   anything else goes to the frames unchanged. T (the default since internal record of 2026-12-01, decision of 2026-11-30) is every
   adopted part, the content automata and the strict typed values; a list of part keywords (:AUTOMATA
   :TYPED-VALUES) only those, the others done the general way inside the pass — the part cells. NIL:
   the frames alone, the other side of tools/schema-compiled-differential.lisp.")

(defun validate-instance (node vocabularies &key (mode :strict) annotate type
                                                 mark-insignificant-whitespace
                                                 partial normalize)
  "Validate NODE (a navigator element or document node) — TWO seams,
   one engine (XSLT 3.0 §19.1/19.3):

   DECLARATION LOOKUP (TYPE absent, the default): validate against
   VOCABULARIES (a list of finalised xsd-vocabulary) by finding NODE's
   own top-level element declaration. MODE is :strict — the
   declaration must exist and NODE must conform to it — or :lax —
   NODE without a declaration is left untyped and skipped (its
   subtrees still validated laxly, since a declared DESCENDANT is
   still bound by its own declaration). This is the xsl:*/@validation
   seam (result-document, and now the construction instructions).

   DIRECT TYPE (TYPE supplied, a canonical xsd-type instance):
   validate NODE against exactly that type, no declaration lookup at
   all — the xsl:*/@type seam. VOCABULARIES and MODE are ignored in
   this mode; a type= attribute always demands full conformance, the
   strict/lax distinction only exists for the by-name lookup.

   ANNOTATE, when supplied, is (node uri local) called for each
   successfully validated element/attribute with its TYPE name.

   MARK-INSIGNIFICANT-WHITESPACE, when supplied, is (node) called for
   each whitespace-only text child PSVI construction strips from
   DM:STRING-VALUE inside an ELEMENT-ONLY content model (XSD 1.0
   §3.4.4; XDM §5.14). A SEPARATE callback from ANNOTATE, so this
   validator stays backend-agnostic: the node itself is untouched,
   only DM:STRING-VALUE skips it.

   NORMALIZE, when supplied, is (attribute string) called for each valid
   attribute whose [schema normalized value] STRING is not the text written,
   after its annotation: XDM 3.1 §6.3.4 Construction from a PSVI gives the
   attribute that string-value. The attribute is untouched here; whoever hands
   the validated tree out writes it (XSLT::VALIDATE-COLLECTING-VALUES;
   internal record of 2026-12-04). It is called too with each valid ELEMENT of simple content
   whose [schema normalized value] is not its text (XDM 3.1 §6.2.4
   Construction from a PSVI; %HAND-ELEMENT-NORMALIZED-VALUE, internal record of 2026-12-05),
   which the host tells from an attribute by its node kind.

   PARTIAL (2026-09-06): NODE is a PREFIX of an element — the content
   a nested validation failure interrupted (XSLT's WITH-VALIDATED-
   CONSTRUCTION asks it) — so a particle the children ran out before
   satisfying, an emptiable-or-not choice with no child left, and a
   required attribute not present are NOT violations; a child the
   model does not admit still is.

   Returns (values violations root-declaration-found-p
   xsi-type-unresolved-p document-violations). VIOLATIONS is a list of
   strings, NIL meaning valid. ROOT-DECLARATION-FOUND-P (declaration-lookup
   mode on an :element node) tells 'no matching top-level declaration'
   (XTTE1512, strict only) from 'declaration found, node doesn't conform'
   (XTTE1510 strict / XTTE1515 lax). XSI-TYPE-UNRESOLVED-P: an xsi:type
   named no type (XTTE1510 in both modes). DOCUMENT-VIOLATIONS: cvc-id's,
   XTTE1555 at a document node.

   HOW (streamed validation step X, 2026-10-19): per-element frames over
   compiled content automata (CONTENT-AUTOMATON), moved by the tree driver
   %DRIVE-TREE — see the section header above. At *SAFETY* 3 the old walk,
   VALIDATE-INSTANCE-REFERENCE, runs too — FIRST, recording only, so it
   reads the tree the caller handed over — and any difference is the
   internal error VALIDATION-CROSS-CHECK-FAILURE."
  (let* (;; handed over: a keyref still pending is judged now (internal record of 2026-11-14)
         (vocabularies (judge-handed-over-keyrefs (vocabulary-import-closure vocabularies)))
         ;; NAV:CURRENT-SAFETY, the one reader (2026-10-19, SX1: a private
         ;; FIND-SYMBOL here signalled in an image without the eval package),
         ;; read ONCE on the caller's thread: the context is made with it (SX5)
         (safety (nav:current-safety))
         ;; an element's text is asked where its content is judged, its octets
         ;; first (%HAND-ELEMENT-NORMALIZED-VALUE) — and only in a tree that
         ;; holds a text a facet could change in an element with no element
         ;; child, asked of the whole tree first, as the attributes are
         ;; (internal record of 2026-12-05)
         (normalize-elements (and normalize (nav:uncollapsed-leaf-text-p node) normalize))
         ;; asked of the whole tree first: where no attribute holds white space a
         ;; facet could change, as in nearly every document, no attribute is
         ;; asked (internal record of 2026-12-04)
         (normalize (and normalize (nav:uncollapsed-attribute-p node) normalize))
         (cross-check (>= safety 3))
         (annotations '())
         ;; an assertion's instance is typed by the validation (XSD 1.1 Part
         ;; 1 §3.13.4.1 clause 1.2): where the host writes no annotation, or
         ;; the reference walk runs (its ANNOTATE only records), the
         ;; validation's own types are kept for the evaluator (internal record of 2026-11-24)
         (*assertion-node-types* (and (or (null annotate) cross-check)
                                      *assertion-test-fn* (plusp *assertion-types-built*)
                                      (make-hash-table :test 'eq))))
    (note-annotating-vocabularies vocabularies)
    ;; the schema-compiled pass (internal record of 2026-11-30, the default since internal record of 2026-12-01): a
    ;; scaffold judged valid by it is answered from it, its annotations the
    ;; frames' own; anything else goes on to the frames
    (when (and *schema-compiled-validation*
               (schema-compiled-door node vocabularies mode type partial cross-check
                                     annotate mark-insignificant-whitespace normalize normalize-elements))
      (return-from validate-instance (values nil t nil nil)))
    (let* ((reference (and cross-check
                           ;; first, on the tree as handed over (SX4)
                           (%validation-reference-run node vocabularies
                                                      (list :mode mode :type type :partial partial))))
           (result (%validate-instance-frames
                    node vocabularies mode
                    (if cross-check
                        (lambda (n u l)
                          (push (list n u l) annotations)
                          (when annotate (funcall annotate n u l)))
                        annotate)
                    type mark-insignificant-whitespace partial safety normalize normalize-elements)))
      (when reference
        (%validation-cross-check reference result (reverse annotations)))
      (values-list result))))
