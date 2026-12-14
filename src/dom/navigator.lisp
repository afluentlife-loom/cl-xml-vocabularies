;;;; navigator.lisp — XPath node protocol and axis traversal for FXML DOM.
;;;;
;;;; Maps FXML DOM nodes to XPath operations. Each axis function
;;;; returns a list of nodes in the axis-specified order.

(in-package #:cl-xml-vocabularies/dom)

;;; ===================================================================
;;; Node protocol — generic functions on FXML DOM
;;; ===================================================================

(defstruct (namespace-node
             (:constructor make-namespace-node
                 (prefix uri parent
                  &aux (name (and (plusp (length prefix))
                                  (intern prefix *no-namespace-package*)))))
             (:print-object print-namespace-node))
  "A namespace node: the one XDM node kind no backend materialises.

   XPath 1.0's namespace axis is deprecated in 2.0 and optional in
   3.0, but XSLT 3.0 processors are expected to support it and the
   conformance suite uses it as the way to ask what namespaces a
   result element actually carries — the question `in-scope-prefixes`
   answers for a name, this answers for a node.

   It is SYNTHESISED on traversal rather than stored, because none of
   the thirteen backend families that answer the protocol (internal record of 2026-11-18 S1:
   scaffold, piece, stream, s-xml, cxml-stp, FXML's DOM, cxml's DOM, the
   HTML5 parser's tree, JNodes, the code DOM, the archive package, and
   the synthetic NAMESPACE-NODE and DEFAULT-ATTRIBUTE-NODE) keeps
   namespace declarations as nodes. That is
   sound for everything the spec requires of it (name = prefix,
   string-value = URI, parent = the element) provided one element's node
   for a prefix is one OBJECT: XDM 3.1 §6.4.1 requires `unique Namespace
   Nodes for each element', and identity here is EQ. The axis interns
   them per element (%INTERN-NAMESPACE-NODE). Until 2026-10-06 this said
   the spec allowed two traversals to produce distinct objects; XSLT30TS
   axes-058 (generate-id of the same namespace node, reached twice) is
   where that stopped holding.

   NAME is the node's expanded name as NAV:NAME answers it — the prefix
   in no namespace (XDM 3.1 §6.4), NIL for the default binding's —
   interned once when the node is made (%INTERN-NAMESPACE-NODE makes it
   once per element and binding), so asking it is a slot read rather than
   an INTERN per call (decision of 2026-11-19, internal record of 2026-11-19)."
  (prefix "" :type string)
  (uri "" :type string)
  (parent nil)
  (name nil :type symbol)
  ;; A PARENTLESS namespace node's place among trees, taken from
  ;; *DOCUMENT-CREATION-COUNTER* on first ask (its TREE-CREATION-ORDER);
  ;; NIL until then, and never read for one that has a parent, whose
  ;; tree is its element's (%NODE-CREATION-ORDER). internal record of 2026-12-08.
  (tree-order nil))

(defun print-namespace-node (n stream)
  (print-unreadable-object (n stream :type t)
    (format stream "~@[xmlns:~a~]=~s"
            (let ((p (namespace-node-prefix n))) (and (plusp (length p)) p))
            (namespace-node-uri n))))

(defstruct (default-attribute-node
            (:constructor make-default-attribute-node
                (uri local value type-uri type-local parent
                 &optional prefix invented-prefix-p
                 &aux (name (intern local (scaffold-namespace-package uri)))))
            (:print-object print-default-attribute-node))
  "A synthetic attribute node for an XSD attribute {value constraint}
   default (or fixed) value — NAMESPACE-NODE's sibling: the PSVI fact
   that an ABSENT attribute whose use declares one is present in the
   validated element's [attributes] as though written (XSD 1.1 Part 1
   §3.4.4.2 Element Locally Valid (Complex Type), the {value
   constraint} rule cvc-au feeds). Synthesised on the attribute axis
   rather than stored, for the same reason NAMESPACE-NODE is: no
   backend's scaffold or piece-table byte-backed representation has a
   slot for a value that never appeared in the source. TYPE-URI/
   TYPE-LOCAL are the attribute-use's OWN declared type (not the
   owning element's) — a default value is itself validated, so
   `attribute(*, T)` must still see it.

   PREFIX is the node's [prefix] — XSD 1.1 Part 1 §3.4.5.1: a prefix
   the element's [in-scope namespaces] binds to the attribute's
   namespace, else one NAMESPACE FIXUP invents, and INVENTED-PREFIX-P
   says which: an invented binding is also added to the element's
   in-scope namespaces (the namespace axis — see
   DEFAULT-ATTRIBUTE-FIXUP-NAMESPACE-NODES). Chosen by the
   materializer, which has the vocabulary (the schema document's own
   prefix for the ref) and the scope. Until 2026-09-06 the node was
   unprefixed whatever namespace it carried (XSLT30TS
   import-schema-164).

   NAME is its expanded name as NAV:NAME answers it, interned once when
   the materializer makes the node (SCAFFOLD-NAMESPACE-PACKAGE of URI, as
   the default method would per call; decision of 2026-11-19, internal record of 2026-11-19)."
  (uri "" :type string)
  (local "" :type string)
  (value "" :type string)
  (type-uri nil)
  (type-local nil)
  (parent nil)
  (prefix nil)
  (invented-prefix-p nil)
  (name nil :type symbol))

(defun print-default-attribute-node (n stream)
  (print-unreadable-object (n stream :type t)
    (format stream "~a=~s (default)"
            (default-attribute-node-local n) (default-attribute-node-value n))))

(defmethod node-p ((n default-attribute-node)) t)

(defmethod node-type ((n default-attribute-node)) :attribute)

(defmethod local-name ((n default-attribute-node)) (default-attribute-node-local n))

(defmethod namespace-uri ((n default-attribute-node)) (default-attribute-node-uri n))

(defmethod name ((n default-attribute-node)) (default-attribute-node-name n))

;; Unprefixed, whatever URI it carries — a recorded approximation, on
;; the same footing as NAMESPACE-NODE's own QUALIFIED-NAME method:
;; nothing default-attribute-value has touched needs a namespaced
;; default's serialised PREFIX, only its name/value/type. A caller
;; that reaches for one gets the local name alone rather than an
;; unbound-prefix error.

(defmethod qualified-name ((n default-attribute-node))
  "PREFIX:local when the materializer chose a prefix — the binding in
   scope, or namespace fixup's invention (XSD 1.1 Part 1 §3.4.5.1) —
   else the local name alone, which is exact for a default in no
   namespace and was the recorded approximation for every default
   until 2026-09-06."
  (let ((prefix (default-attribute-node-prefix n)))
    (if (and prefix (plusp (length prefix)))
        (concatenate 'string prefix ":" (default-attribute-node-local n))
        (default-attribute-node-local n))))

(defmethod parent-node ((n default-attribute-node)) (default-attribute-node-parent n))

;; An attribute node's attribute axis is empty (XDM: only element
;; nodes have attributes) — the same answer every backend's real
;; attribute node gives, and the one a walker that asks (NODE-XSI-NIL-P
;; before its element guard; `@a/@*') needs rather than the
;; not-a-navigable-node refusal the missing method produced.
(defmethod attributes ((n default-attribute-node)) nil)

(defmethod string-value ((n default-attribute-node)) (default-attribute-node-value n))

(defmethod type-annotation ((n default-attribute-node))
  (let ((local (default-attribute-node-type-local n)))
    (and local (cons (or (default-attribute-node-type-uri n) "") local))))

(defmethod typed-value-of ((n default-attribute-node))
  (or (annotation-typed-value n) (call-next-method)))

(defgeneric node-p (thing)
  (:method ((x t)) nil)
  (:method ((x namespace-node)) t))

(declaim (inline item-node-p))

(defun item-node-p (thing)
  "NODE-P of an XDM item, with the atomic values an evaluation passes most —
   a number, a string, a symbol (NIL, the xs:boolean and xnum keywords) —
   answered NIL without the generic function. No node is one of those:
   every NODE-P method specialises a node class.

   WHY NOT NODE-P ITSELF. The generic function's dispatch on a FIXNUM is
   not a fixed cost: it is where the operand's class falls in the
   discriminating function PCL builds from the classes NODE-P has been
   called with, so it moves with what the image ran before. Measured in
   the gate's own image on the Apple M4 Max machine (internal record of 2026-11-26 S2): 100.07 instructions a call
   at i330, 114.06 at i331 — two calls an arithmetic operator (+28), eight
   a general comparison (+112), xslt-vars 1,370.1M against 1,350.4M and
   over its perf-ratchet ceiling. Asked by the doors every operand of the
   arithmetic and comparison arms passes (EVAL::%ATOMIZE-FOR-ARITHMETIC-1,
   EVAL::%COMPARISON-OPERAND, EVAL::UNTYPED-OPERAND-P) and by GNODE-P; and
   by the string-argument door every argument of a string parameter passes
   (EVAL::UNTYPED-NODE-STRING-ARGUMENT, internal record of 2026-11-27: NODE-P on a character
   string 99 instructions fresh, 113 in the gate's image on the Apple M4 Max machine)."
  (and (not (typep thing '(or number string symbol)))
       (node-p thing)))

(defgeneric node-type (node)
  (:documentation "Return XPath node type keyword.")
  (:method ((n namespace-node)) :namespace)
)

(defgeneric local-name (node)
  ;; A namespace node's NAME is its prefix — which is why a name test
  ;; on the axis (`namespace::rose`) reads as an ordinary local-name
  ;; comparison. The default binding's node is unnamed.
  (:method ((n namespace-node))
    (let ((p (namespace-node-prefix n)))
      (if (plusp (length p)) p nil))))

(defgeneric namespace-uri (node)
  ;; Not the URI it BINDS: a namespace node's name is in no namespace.
  (:method ((n namespace-node)) ""))

;;; *NO-NAMESPACE-PACKAGE* and SCAFFOLD-NAMESPACE-PACKAGE — the two
;;; protocol-level pieces NAME's default method needs — live in
;;; CL-XML-VOCABULARIES/EQNAME (src/vocab/eqname.lisp) since the phase-A
;;; review (2026-08-23) and are imported here, so NAV: keeps naming
;;; them. They moved DOWN one layer because the XPath LEXER has to
;;; intern a variable name (xpath-syntax does not depend on dom), and
;;; the identity layer belongs with the other EQName lexical rules
;;; anyway: one package, one URI->package rule, one interning door.

(defgeneric name (node)
  (:documentation
   "NODE's expanded name as a SYMBOL, interned in the package that
    represents its namespace URI (or *NO-NAMESPACE-PACKAGE* for no
    namespace) — EQ for the same expanded name wherever it is
    resolved, across documents and across backends. NIL for a node
    that carries no name (text, comment, document; the default
    namespace binding on the namespace axis).

    names-as-symbols-2026-08 rung 2: the identity accessor `nav:`
    tries first, with LOCAL-NAME/NAMESPACE-URI staying the string API
    every existing consumer uses — SN-NAME-SYMBOL's own precedent.

    The default method below derives NAME from LOCAL-NAME/
    NAMESPACE-URI via SCAFFOLD-NAMESPACE-PACKAGE — correct for any
    backend that reaches it, at the cost of one INTERN per call (the
    text-scan regime measured in backlog_scan_performance: a few live
    steps repay it, more do not). Backends with a per-document name
    dictionary already built at parse time override with an O(1)
    lookup: SLICE-NODE and PIECE-NODE delegate to SN-NAME-SYMBOL /
    PN-NAME-SYMBOL (documented EQ to each other for the same expanded
    name); SXML-NODE overrides to use its own form's car directly
    when it is already a symbol, skipping the string round-trip.
    The nodes the engine makes itself keep the symbol from the moment
    they are made (decision of 2026-11-19, internal record of 2026-11-19): NAMESPACE-NODE and
    DEFAULT-ATTRIBUTE-NODE in a slot their constructors fill, the stream's
    elements, attributes and processing instructions at its producer,
    the code DOM's nodes at build. Each answers exactly the symbol this
    default would derive from its LOCAL-NAME and NAMESPACE-URI — the
    invariant the names-as-symbols suite checks from both sides.")
  (:method ((n t))
    (let ((local (local-name n)))
      (when local
        (let ((uri (namespace-uri n)))
          (intern local (if (zerop (length uri))
                             *no-namespace-package*
                             (scaffold-namespace-package uri))))))))

(defmethod name ((n namespace-node))
  "The symbol NAMESPACE-NODE's constructor interned: the prefix in no
   namespace, NIL for the default binding — what the default method
   derives, without its INTERN per call (decision of 2026-11-19)."
  (namespace-node-name n))

(defgeneric type-annotation (node)
  (:documentation
   "The node's XDM type annotation as a (uri . local) pair, or NIL
    for kinds that carry none (XDM §6: comments, PIs, namespace and
    document nodes have no annotation; text is xs:untypedAtomic by
    definition).

    Schema-aware slice 1: backends that CAN carry annotations (the
    scaffold and the piece table) consult their type column; every
    other backend — and every unvalidated document — answers the
    unvalidated defaults through DEFAULT-TYPE-ANNOTATION. Nothing in
    the evaluator consumes this yet; the accessor exists so that when
    slice 4 arrives, every backend already answers uniformly.")
  (:method (node) (default-type-annotation node)))

;; defconstant would trap warm reloads (a fresh string is never EQL
;; to the bound one); the +name+ spelling still says "do not set".
(defparameter +xs-uri+ "http://www.w3.org/2001/XMLSchema"
  "The XML Schema namespace — the home of every built-in annotation.")

(defconstant +is-id-type-id+ -2
  "The type-ids column's sentinel for an attribute whose IS-ID property
   is true while it carries NO type annotation — XSLT 3.0 §25.1 on
   validation=\"strip\": `The values of the is-id and is-idrefs
   properties are unchanged.' XDM 3.1 §6.3.2 keeps dm:is-id apart from
   dm:type-name, so an xs:ID attribute stripped by its parent
   construction still answers fn:id (XSLT30TS import-schema-001/005/
   006/077, 2026-09-04). A negative sentinel like the whitespace one
   below: TYPE-ANNOTATION reads every non-positive id as `no
   annotation', which is exactly right — the annotation IS gone; only
   the property remains, and NODE-ID-KIND reads it.")

(defconstant +is-idrefs-type-id+ -3
  "The same for IS-IDREFS (xs:IDREF / xs:IDREFS).")

(defconstant +untyped-element-type-id+ -4
  "The type-ids column's sentinel for an element that answers xs:untyped
   in a tree whose elements default to another type (the piece
   document's ELEMENT-TYPE — xs:anyType under XQuery's construction
   mode preserve). XQuery 3.1 §3.9.1.3: under preserve `the type-name
   … of the copied nodes are preserved', so an untyped element copied
   into a preserve tree must not take the tree's xs:anyType. Negative,
   like the sentinels above: TYPE-ANNOTATION reads it as the unvalidated
   default. 2026-10-08.")

(defvar *annotation-id-kind-hook* nil
  "Function (URI LOCAL &optional NODE LEXICAL) -> :ID, :IDREF, :BY-VALUE
   or NIL — does the type named Q{URI}LOCAL derive from xs:ID or
   xs:IDREF(S)? With NODE, a node still carrying that annotation, or
   LEXICAL, the string of a node not yet built, a LIST or UNION type is
   answered too, by the typed value (XDM 3.1 §6.2.4: is-id and is-idrefs
   are properties of the typed value's atoms); with neither such a type
   answers :BY-VALUE (ANNOTATION-ID-KIND). Set by the EVAL
   layer, which owns the XSD registry (the same reason *ANNOTATION-VALUE-
   PARSER* is a hook). A copy made under strip consults it to keep the
   is-id property of an annotation it is about to drop.")

(defvar *annotation-content-variety-hook* nil
  "Function (URI LOCAL) -> :SIMPLE, :ELEMENT-ONLY, :MIXED, :EMPTY or NIL —
   the content variety of the type named Q{URI}LOCAL: :SIMPLE for a simple
   type or a complex type with simple content, a complex type's {content
   type}.{variety} otherwise, NIL when the name resolves to no type. Set by
   the EVAL layer, which owns the XSD registry (the reason
   *ANNOTATION-VALUE-PARSER* is a hook). ELEMENT-CONTENT-VARIETY asks it;
   fn:deep-equal compares two elements by it. Added 2026-10-09.")

(defgeneric node-id-kind (node)
  (:documentation
   "XDM 3.1 §6.3.2 dm:is-id / dm:is-idrefs as one answer — :ID, :IDREF
    or NIL — read from the PROPERTY a backend records apart from the
    annotation (the sentinels above). NIL is `not marked': callers
    then derive from the annotation as before, so an attribute that
    keeps its annotation needs no mark.")
  (:method (node) (declare (ignore node)) nil))

(defgeneric strip-input-annotations (document-node)
  (:documentation
   "XSLT 3.0 §4.4.1 input-type-annotations=\"strip\": a document like
    DOCUMENT whose element and attribute type annotations are gone —
    `the type annotation of every element node is set to xs:untyped',
    `of every attribute node is set to xs:untypedAtomic', `The typed
    value of a node is set to be equal to its string value' — while
    `The values of the is-id and is-idrefs properties are not changed':
    an annotation that implied one (through ANNOTATION-ID-KIND) becomes
    the sentinel that records it, and the sentinels already recorded
    stay. A document with no annotation column is returned as is.
    The answer is a COPY sharing every other column, never a mutation:
    the caller's document keeps its annotations for the next stylesheet
    (the XSLT30TS driver hands one parsed source to many cases).
    spec:xslt-30#stripping-annotations (confirms) “The values of the is-id and is-idrefs properties are not changed”")
  (:method (document-node) document-node))

(defun %strip-annotation-column (ids names node-at)
  "The stripped copy of the type-ids column IDS over the NAMES table:
   every positive id becomes 0, or the is-id / is-idrefs sentinel its
   type implies; the negative sentinels stay. XSLT 3.0 §4.4.1 Stripping
   Type Annotations from a Source Tree:
   spec:xslt-30#stripping-annotations (confirms) “The values of the is-id and is-idrefs properties are not changed”

   A type NAME is asked once (the memo below). Most answer for every
   node that carries them: an ID or IDREF by derivation, or neither. A
   LIST or UNION type answers :BY-VALUE (ANNOTATION-ID-KIND), and then
   each node of that type is asked by its own typed value: NODE-AT, a
   function of a record index, gives the node of the document being
   stripped, which still carries the annotation. Until 2026-10-12 only
   the name was asked, so a whole-document strip dropped the property of
   every list- or union-typed node (`<r>Q omicron</r>' typed as a list
   of a union with xs:IDREF was no longer found by fn:idref)."
  ;; The same shape as IDS: the scaffold's column is a simple array,
  ;; the piece's grows behind a fill pointer.
  (let ((out (if (array-has-fill-pointer-p ids)
                 (make-array (length ids) :element-type '(signed-byte 32)
                                          :adjustable t :fill-pointer (length ids)
                                          :initial-element 0)
                 (make-array (length ids) :element-type '(signed-byte 32)
                                          :initial-element 0)))
        ;; type-name id → what its name answers; :UNASKED until met
        (by-name (make-array (length names) :initial-element :unasked)))
    (flet ((sentinel (kind)
             (case kind
               (:id +is-id-type-id+)
               (:idref +is-idrefs-type-id+)
               (t 0))))
      (dotimes (i (length ids) out)
        (let ((id (aref ids i)))
          (setf (aref out i)
                (if (plusp id)
                    (let ((named (aref by-name id)))
                      (when (eq named :unasked)
                        (setf named (annotation-id-kind (aref names id))
                              (aref by-name id) named))
                      (sentinel (if (eq named :by-value)
                                    (annotation-id-kind (aref names id) (funcall node-at i))
                                    named)))
                    id)))))))

(defun annotation-id-kind (annotation &optional node lexical)
  "The id kind (:ID / :IDREF / NIL) ANNOTATION implies, through the
   hook; NIL when no evaluator has installed one. A type that is an ID
   or IDREF by derivation answers from the name. A LIST or UNION type
   answers by its typed value: of NODE, when the caller has the node
   that carries ANNOTATION, or of LEXICAL, the string of a node not yet
   built. With neither it answers :BY-VALUE — `the name does not say' —
   which a caller with many nodes of one type uses to learn, once per
   name, that each node must be asked (%STRIP-ANNOTATION-COLUMN)."
  (and (consp annotation) *annotation-id-kind-hook*
       (cond (node (funcall *annotation-id-kind-hook* (car annotation) (cdr annotation) node))
             (lexical (funcall *annotation-id-kind-hook* (car annotation) (cdr annotation) nil lexical))
             (t (funcall *annotation-id-kind-hook* (car annotation) (cdr annotation))))))

(defconstant +insignificant-whitespace-type-id+ -1
  "The type-ids column's sentinel for a whitespace-only text node PSVI
   construction strips from DM:STRING-VALUE (XSD 1.0 §3.4.4's
   ELEMENT-ONLY-content note; XDM §5.14 — schema-aware arc 6d).

   Reuses the SAME column ANNOTATE-*-NODE writes real type-name ids
   into, rather than a new one, because that column's reader
   (TYPE-ANNOTATION) already treats every non-positive value as \"no
   annotation\" (id 0 = never annotated; see its own `(plusp id)`
   check in both backends) — exactly the answer XDM §6.6 gives for a
   text node's annotation regardless (text nodes carry none). A
   negative id therefore free-rides the existing convention instead
   of adding a second array: TYPE-ANNOTATION keeps reading it as
   \"none\" for free, and STRING-VALUE is the ONE reader taught to
   also treat it as \"and skip this record's content\".

   A fixnum literal, safe as an INTERN-TYPE-NAME id NEVER produces:
   that function's ids start at 0 (VECTOR-PUSH-EXTEND's first index)
   and only grow, so -1 can never collide with a real type-name id.")

(defun %untyped-element-annotation ()
  "The one xs:untyped pair every unvalidated element answers (not inlined:
   a LOAD-TIME-VALUE inlined at each caller would be a pair per caller)."
  (load-time-value (cons +xs-uri+ "untyped") t))

(defun %untyped-atomic-annotation ()
  "The one xs:untypedAtomic pair every unvalidated attribute and text node
   answers."
  (load-time-value (cons +xs-uri+ "untypedAtomic") t))

(defun default-type-annotation (node)
  "The XDM annotation of an UNVALIDATED node of NODE's kind.

   ONE PAIR PER KIND, shared, never a fresh cons: every TYPE-ANNOTATION of
   an unvalidated node answers this, and the ATTRIBUTES :AROUND method asks
   it of every element — consing the pair per call was 9.5 ms and 6.7 MB of
   validating 20,000 rows (2026-10-10, afl-pf PF4, priced by a variant).
   An annotation is read, never written into (no consumer RPLACs one).
   The two pairs are %UNTYPED-ELEMENT-ANNOTATION's and
   %UNTYPED-ATOMIC-ANNOTATION's, so DEFAULT-ANNOTATION-SENTINEL-P knows
   them by identity."
  (case (node-type node)
    (:element (%untyped-element-annotation))
    ((:attribute :text) (%untyped-atomic-annotation))
    (t nil)))

(defun untyped-annotation-pair-p (annotation)
  "T iff ANNOTATION, a node's TYPE-ANNOTATION, is the UNVALIDATED default
   DEFAULT-TYPE-ANNOTATION stamps — (xs . \"untyped\") or (xs .
   \"untypedAtomic\") — asked of the pair the caller already holds, the
   local name's length first: it is what every node of an unvalidated
   document answers, so it is asked before any other name is compared.
   Until internal record of 2026-11-30 R2 ANNOTATION-TYPED-VALUE compared an untyped
   attribute's annotation as text against some fifty type names before
   answering `none', about 9,200 instructions an atomization: 63.5% of
   xmark-q8-4's transform."
  (and (consp annotation)
       (let ((local (cdr annotation)))
         (and (stringp local)
              (case (length local)
                (13 (string= local "untypedAtomic"))
                (7 (string= local "untyped"))
                (t nil))
              (equal (car annotation) +xs-uri+)))))

(defun default-annotation-sentinel-p (annotation)
  "T iff ANNOTATION is one of DEFAULT-TYPE-ANNOTATION's two shared pairs —
   the node it was read from was not validated — known by identity, no name
   compared (internal record of 2026-11-30)."
  (or (eq annotation (%untyped-atomic-annotation))
      (eq annotation (%untyped-element-annotation))))

(defun untyped-annotation-p (node)
  "T iff NODE carries the UNVALIDATED default annotation that
   DEFAULT-TYPE-ANNOTATION stamps — xs:untyped on an element,
   xs:untypedAtomic on an attribute or text node — which is to say the
   node has not been validated. The one place the sentinel's spelling
   is read back: a consumer asks whether the node is untyped instead of
   comparing a type name as text (discipline guard 28), and the dom
   layer, which owns the sentinel, answers. Added 2026-09-05 for
   XTTE3100 (xsl:mode typed=)."
  (let ((annotation (type-annotation node)))
    (and (consp annotation)
         (equal (car annotation) +xs-uri+)
         (member (cdr annotation) '("untyped" "untypedAtomic") :test #'equal)
         t)))

(defun validated-annotation-p (node)
  "T iff NODE's annotation says it was VALIDATED — present, and neither
   the unvalidated sentinel UNTYPED-ANNOTATION-P reads nor xs:anyType.
   xs:anyType is what a PRESERVE construction stamps on a node whose
   content it did not assess — xsl:copy of an element, xsl:element and
   a literal result element under validation=\"preserve\", the
   ancestors fn:snapshot invents — and XSLT 3.0 §25.4.1.1 gives such a
   node `The nilled, is-id and is-idrefs properties on the new element
   are set to false', so it must not count as validated where a nilled
   or typed-value question is asked. The one place the two sentinels
   are read back together (discipline guard 28: the dom layer owns the
   spellings). Until 2026-09-06 fn:nilled tested `not untyped' alone,
   and the anyType stamp reaching an xsl:copy under as= (through
   OPEN-PIECE-BUILDER) made a preserved copy of an xsi:nil element
   answer nilled() true (XSLT30TS validation-1204's third answer)."
  (let ((annotation (type-annotation node)))
    (and (consp annotation)
         (not (and (equal (car annotation) +xs-uri+)
                   (member (cdr annotation) '("untyped" "untypedAtomic" "anyType")
                           :test #'equal)))
         t)))

(defun element-content-variety (node)
  "The content variety of element NODE's annotation, as F&O 3.1 §14.2.3
   (fn:deep-equal) distinguishes them: :SIMPLE (`either a simple type or a
   complex type with simple content'), :ELEMENT-ONLY, :MIXED or :EMPTY. An
   element that was not VALIDATED (VALIDATED-ANNOTATION-P) — xs:untyped,
   or the xs:anyType a preserve construction stamps — is :MIXED, the
   variety of xs:anyType, so its text and element children are both its
   content; so is one whose annotation the hook cannot resolve. Added
   2026-10-09: deep-equal compared every element's children, so two
   elements validated as xs:integer and xs:gYear with the same text were
   equal (QT3 K2-SeqDeepEqualFunc-36)."
  (let ((annotation (type-annotation node)))
    (or (and (validated-annotation-p node) *annotation-content-variety-hook*
             (funcall *annotation-content-variety-hook* (car annotation) (cdr annotation)))
        :mixed)))

(defvar *annotation-value-parser* nil
  "When bound, (string uri local &optional node) → the typed value for
   an annotated node, :EMPTY-TYPED-VALUE when that value is the empty
   sequence (a list type's empty string, 2026-10-08), or NIL to decline
   — NIL cannot also mean the empty sequence. NODE is passed for the
   qualified names (xs:QName, xs:NOTATION), whose value needs the
   node's namespace context (2026-09-04); every other type ignores it. Set by the EVAL layer once the xs:
   constructors exist — the dom layer cannot call upward, so the
   typed-value-of methods on the annotated backends consult this
   hook and fall back to the string default when it is absent or
   declines. Schema-aware slice 4.")

(defun annotation-typed-value (node &optional string)
  "The typed value a node's annotation implies, from STRING when given —
   NODE's string value, already read: a streamed node whose subtree a walk
   has consumed, its text captured on the way (XSLT::%SW-FINISH-CAPTURE;
   W3a, 2026-10-21 — until then that capture was untypedAtomic whatever the
   provisional annotation said). :EMPTY-TYPED-VALUE
   when it is the empty sequence — a validated, nilled node (see below),
   or a list type's empty content, which the parser reports with the
   same keyword (XDM 3.1 §5.14: a list's typed value is one item per
   token, and no token is no item; until 2026-10-08 the parser's NIL
   meant `decline' there too, and the empty list became one
   untypedAtomic \"\" — QT3 K2-SeqDeepEqualFunc-42); NIL when the annotation
   is absent, untyped, non-XS, or outside the lifted family; the
   parsed value otherwise. The LIFTED FAMILY is deliberately the
   value kinds whose carriers the evaluator already speaks (numbers,
   booleans, the date/time family) — the string family stays on the
   default path for now, an approximation recorded in the
   schema-aware narrative.

   A NILLED element's typed value is the EMPTY SEQUENCE regardless of
   what it was validated as (XDM §5.14 @dm-typed-value dm:typed-value; F&O §2.4) —
   checked FIRST, ahead of the lifted-family parse, since a nilled
   element's string-value is always empty and would otherwise just
   fail to parse as a date/number/etc. and silently fall through to
   the untyped default rather than reporting emptiness. :EMPTY-
   TYPED-VALUE is a keyword — self-EQ across any reload, unlike a
   fresh cons or string — distinguishable from every other answer
   this function gives (NIL falls back to string; anything else is
   the real parsed value). Consumers (ATOMIZE, COERCE-NUMERIC-ARG,
   FN:DATA) translate it to an actual empty sequence at their own
   return convention; TYPED-VALUE-OF's callers here (piece-node,
   slice-node methods) pass it through unchanged via OR, since it is
   non-NIL and therefore already short-circuits CALL-NEXT-METHOD."
  (let ((annotation (type-annotation node)))
    (cond
      ;; UNVALIDATED — no annotation, or DEFAULT-TYPE-ANNOTATION's shared
      ;; pair: neither clause below can answer (the first wants a validated
      ;; node; the second's family holds neither xs:untyped nor
      ;; xs:untypedAtomic), so the answer is NIL before a name is compared.
      ;; Every node of a source no schema touched comes here at each
      ;; atomization, and paid VALIDATED-ANNOTATION-P's and the family's
      ;; fifty-odd string compares for it (internal record of 2026-11-30: 29% of xmark-q1-1's
      ;; transform). Exact for ANY node carrying the pair, since its names
      ;; are those two whoever stamped it.
      ((or (null annotation) (default-annotation-sentinel-p annotation))
       nil)
      ;; THEN BY NAME (internal record of 2026-11-30 R2), for an untyped pair that is not one of
      ;; the shared sentinels: neither validated
      ;; (so not nilled) nor in the lifted family, so the answer the two
      ;; arms below reach for it, NIL — without comparing its name against
      ;; theirs (UNTYPED-ANNOTATION-PAIR-P).
      ((untyped-annotation-pair-p annotation) nil)
      ;; …then the value a schema-compiled validation made and kept for
      ;; this record (internal record of 2026-11-30 part (c), KEPT-TYPED-VALUE): the parser's
      ;; own answer, made once, at validation; never for a STRING given
      ((and (null string) (kept-typed-value node)))
      ;; VALIDATED, not merely annotated: the xs:anyType a preserve
      ;; construction stamps carries nilled = false (XSLT 3.0
      ;; §25.4.1.1), so such a node's typed value is its string value
      ;; as xs:untypedAtomic through the default path, not the empty
      ;; sequence (validation-1204, 2026-09-06).
      ((and (validated-annotation-p node)
            (node-xsi-nil-p node))
       :empty-typed-value)
      ;; The lifted family grew on 2026-09-04 by the STRING family
      ;; (xs:string and its NCName/ID/… restrictions, xs:anyURI) — a
      ;; validated `id` attribute answered `data(@id) instance of
      ;; xs:ID' false, its typed value still xs:untypedAtomic (XSLT30TS
      ;; import-schema-008) — and by every NON-XS annotation, which the
      ;; parser resolves through the in-scope schemas (XDM 3.1 §6.3.2
      ;; and XDM 3.1 §5.14 @value-of-the-node: dm:typed-value is the value of the
      ;; schema-type; a
      ;; parser that declines answers NIL and the string default
      ;; stands). xs:QName / xs:NOTATION joined on 2026-09-04: their
      ;; value is a TRIPLE the string alone cannot give — the parser
      ;; receives the NODE and resolves the prefix in its namespace
      ;; context (XSLT30TS as-1702; gap 98).
      ;; spec:xdm-31#typed-string-relationships (implements) “the implementation must be able to deliver the typed-value as a triple including a local name, a namespace prefix, and a namespace URI”
      ((and annotation *annotation-value-parser*
            (or (not (equal (car annotation) +xs-uri+))
                (member (cdr annotation)
                        '("date" "dateTime" "time" "duration"
                          "dayTimeDuration" "yearMonthDuration"
                          "boolean" "integer" "decimal" "float" "double"
                          "long" "int" "short" "byte"
                          "nonNegativeInteger" "positiveInteger"
                          "negativeInteger" "nonPositiveInteger"
                          "unsignedLong" "unsignedInt" "unsignedShort"
                          "unsignedByte"
                          "string" "normalizedString" "token" "language"
                          "Name" "NCName" "NMTOKEN" "ID" "IDREF" "ENTITY"
                          ;; the three built-in LIST types: their typed
                          ;; value is a SEQUENCE, one item per token
                          ;; (XDM 3.1 §5.14 @import-schema-020-case; import-schema-020, 2026-09-06)
                          "NMTOKENS" "IDREFS" "ENTITIES"
                          "anyURI" "gYear" "gYearMonth" "gMonth" "gMonthDay"
                          "gDay" "hexBinary" "base64Binary"
                          "QName" "NOTATION")
                        :test #'equal)))
       ;; NODE rides along for the qualified names: their value is not
       ;; a function of the string alone.
       (funcall *annotation-value-parser* (or string (string-value node))
                (car annotation) (cdr annotation) node)))))

(defgeneric in-scope-namespace-bindings (node)
  (:documentation
   "Alist of (prefix . uri) in scope at NODE, nearest declaration
    winning, EXCLUDING the implicit xml binding.

    XPath's in-scope namespaces are INHERITED: a prefix declared on the
    document element is in scope on every descendant, which is where
    documents declare nearly all of them. fn:in-scope-prefixes
    previously looked for `xmlns:*` ATTRIBUTES on the element alone —
    and cxml-stp does not represent namespace declarations as
    attributes at all, so it found none and returned only `xml` for
    every element in every document.

    The single source for all three readers — fn:in-scope-prefixes,
    fn:namespace-uri-for-prefix, and the namespace axis — so they
    cannot report different namespaces for the same element.")
  (:method (node) (declare (ignore node)) nil)
  ;; rune-dom DOES keep declarations as attributes, in the xmlns
  ;; namespace, which ATTRIBUTES filters out of the attribute axis.
  ;; Same walk, different storage.
)

(defgeneric namespace-uri-for-prefix (node prefix)
  (:documentation
   "The namespace URI bound to PREFIX in scope at NODE, or NIL.

    Backend-specific because in-scope namespace bindings are the one
    piece of XML the navigators do not already agree on: they are
    reconstructed from the document tree, and each backend keeps them
    differently. Defaults to NIL — an unresolvable prefix, which
    callers must handle rather than treat as the empty namespace.

    WHAT EVERY BACKEND ANSWERS (decisions of 2026-11-10, 2026-11-10, 2026-11-10; plans 0171,
    0177): the value of the nearest declaration of PREFIX in scope; else
    the RAW-PREFIX-DEFAULT — \"\" for the default prefix (no default in
    scope: the namespace name has no value, spelled \"\" here), the XML
    namespace for xml and the xmlns namespace for xmlns, both bound by
    definition; else NIL. The scaffold, piece, stream and s-xml methods
    answer it through RAW-NAMESPACE-URI-FOR-PREFIX over their scope
    alists, FXML's walk through RAW-PREFIX-DEFAULT, STP through
    cxml-stp's FIND-NAMESPACE, which answers the same (internal record of 2026-11-10's
    cells). Until internal record of 2026-11-10 the three ASSOC backends answered NIL for xml,
    for xmlns, and for \"\" where no default was declared.
    spec:xml-names#ns-decl (implements) “The prefix xml is by definition bound to the namespace name http://www.w3.org/XML/1998/namespace.”
    spec:xml-names#ns-decl (implements) “The prefix xmlns is used only to declare namespace bindings and is by definition bound to the namespace name http://www.w3.org/2000/xmlns/.”
    spec:xml-names#defaulting (implements) “If there is no default namespace declaration in scope, the namespace name has no value.”
    The xmlns binding is a RAW answer only: no namespace node carries it
    (spec:xdm-31#NamespaceNodeOverview “A Namespace Node must not have the name xmlns nor the string-value http://www.w3.org/2000/xmlns/.”),
    so IN-SCOPE-NAMESPACE-BINDINGS does not list it, nor xml.

    RAW semantics, deliberately: an xmlns=\"\" undeclaration answers
    the empty STRING here (the scope alist's (\"\" . \"\") entry),
    which is what element-NAME resolution wants — the inner empty
    binding shadowing an outer default. XDM-facing readers must NOT
    use this; they read XDM-NAMESPACE-BINDINGS below, where the same
    state is the +NO-NAMESPACE+ VALUE and the distinction between
    \"bound to no namespace\" and \"no binding\" is representable.")
  (:method ((node t) (prefix t)) nil))

;;; ===================================================================
;;; The XDM-facing namespace scope (namespace-reflection-2026-08)
;;; ===================================================================
;;;
;;; The raw alist above is the RESOLUTION view: nearest-first, string
;;; keyed, and an xmlns="" undeclaration is a ("" . "") entry so that
;;; assoc-shadowing works. Three XDM readers consumed it raw and all
;;; three agreed on the wrong answers (the generic's old promise —
;;; "the single source, so they cannot disagree" — held perfectly).
;;;
;;; This layer is David's reframe: never model the undeclaration as
;;; REMOVAL and teach readers to interpret a sentinel — model the
;;; default as SET at every element. A prefix is a SYMBOL in the
;;; reserved package XMLNS (the empty prefix is XMLNS:||, the empty
;;; string being a perfectly good symbol name); every derived scope
;;; binds XMLNS:|| — to a namespace, or to +NO-NAMESPACE+, which is a
;;; VALUE, not an absence. Inheritance is the rule, not an accident:
;;; a node's binding is its parent's through the nearest ancestor
;;; that set it, which is exactly what the shared scope chain the
;;; backends already keep computes.
;;;
;;; The binding lattice has a third value for CONSTRUCTION time: a
;;; prefix read but not yet assigned is bound to ITS OWN SYMBOL
;;; (xmlns:foo → xmlns:foo). Self-binding, tested by EQ of key and
;;; value — NOT by the value's home package, because package
;;; membership is forgeable from document input (xmlns:p="xmlns" is a
;;; lexically valid URI under XSD 1.1; probed live 2026-08-22) where
;;; symbol identity is not. Nothing pending may survive past the end
;;; of a node's parse or construction; phase 1's derivation never
;;; produces one (parsed scopes are always resolved), and the value
;;; exists now so the construction machinery has its name ready.
;;;
;;; VALUES ARE URI STRINGS in this phase. The parallel SYMBOL stack
;;; is the prefix side; URI-symbolization is design_typed_uris_and_
;;; atoms' arc and slots in behind the memo below without touching a
;;; reader — STRINGP already discriminates "assigned" from both
;;; markers, and by TYPE no string can collide with either.

(defvar *xmlns-package* (find-package "XMLNS")
  "The reserved prefix package — see its own :documentation.")

(defvar +xml-namespace-uri+ "http://www.w3.org/XML/1998/namespace")

(defvar +raw-prefix-defaults+
  (list (cons "" "")
        (cons "xml" +xml-namespace-uri+)
        (cons "xmlns" "http://www.w3.org/2000/xmlns/"))
  "What NAMESPACE-URI-FOR-PREFIX answers for a prefix NO declaration in
   scope binds (internal record of 2026-11-10): the default prefix \"\" — no default in scope,
   the namespace name has no value, the raw string \"\" — and the two
   prefixes Namespaces in XML binds by definition, xml and xmlns. An
   alist, so a backend reads it as it reads its scope.")

(defun raw-prefix-default (prefix)
  "NAMESPACE-URI-FOR-PREFIX's answer for PREFIX (NIL meaning the default
   prefix) where no declaration in scope binds it: \"\" for the default
   prefix, the XML namespace for xml, the xmlns namespace for xmlns, else
   NIL (+RAW-PREFIX-DEFAULTS+). FXML's ancestor walk ends here."
  (cdr (assoc (or prefix "") +raw-prefix-defaults+ :test #'string=)))

(defun raw-namespace-uri-for-prefix (prefix bindings)
  "NAMESPACE-URI-FOR-PREFIX's raw answer for PREFIX (NIL meaning the
   default prefix) over BINDINGS, a scope alist of (PREFIX . URI)
   nearest first: the nearest entry's URI — \"\" for an xmlns=\"\"
   undeclaration — else RAW-PREFIX-DEFAULT. The meet of the scaffold,
   piece, stream and s-xml methods (internal record of 2026-11-10), which answered NIL for
   xml, xmlns and an undeclared default by the ASSOC alone."
  (let ((entry (assoc (or prefix "") bindings :test #'string=)))
    (if entry (cdr entry) (raw-prefix-default prefix))))

(defun xmlns-prefix-symbol (prefix)
  "PREFIX (a string; NIL means the default) as its symbol in XMLNS.
   The default prefix is XMLNS:|| — a first-class name, not an edge
   case."
  (intern (or prefix "") *xmlns-package*))

(defun xmlns-pending-p (entry)
  "T iff ENTRY — one (prefix-symbol . value) cons of an XDM scope —
   is the construction-time pending state: the prefix bound to its
   own symbol. EQ of key and value is the WHOLE test; see the layer
   comment on why the value's home package is only ever a worklist
   heuristic, never the truth."
  (eq (car entry) (cdr entry)))

(defvar *xdm-scope-cache* (host:make-hash-table* :test 'eq :weakness :key)
  "Shared raw scope object → derived XDM scope. The backends share
   ONE scope list per declaring element (that sharing is load-bearing
   for the serialiser), so keying the memo by that object gives one
   derivation per distinct scope per document — the same external-
   memo shape as SD-LINE-INDEX, and additive for the same reason: no
   defstruct slot, no warm-image hazard.")

(defvar *xdm-empty-scope* nil
  "The derived scope of a node with NO raw bindings, computed once on
   first use: xml bound, and XMLNS:|| bound to +NO-NAMESPACE+ —
   'always bound' holds even where nothing was ever declared.")

(defun %derive-xdm-scope (raw)
  "RAW (nearest-first, possibly shadow-carrying) → the XDM scope:
   prefix-symbol keyed, nearest occurrence winning, xml present,
   XMLNS:|| always present, empty-URI entries becoming the
   +NO-NAMESPACE+ value. Result order is unspecified — the scope is
   a set; readers that print sort for themselves."
  (let ((out (list (cons (xmlns-prefix-symbol "xml") +xml-namespace-uri+)))
        (default-seen nil))
    (dolist (entry raw)
      (let* ((p (or (car entry) ""))
             (u (or (cdr entry) ""))
             (psym (xmlns-prefix-symbol p)))
        (unless (assoc psym out :test #'eq)   ; nearest declaration wins
          (when (string= p "") (setf default-seen t))
          (push (cons psym (if (plusp (length u)) u '+no-namespace+))
                out))))
    (unless default-seen
      (push (cons (xmlns-prefix-symbol "") '+no-namespace+) out))
    out))

(defun xdm-namespace-bindings (node)
  "NODE's in-scope namespaces as XDM sees them: an alist of
   prefix-symbol (package XMLNS) → value, where value is a URI string
   (assigned), the symbol +NO-NAMESPACE+ (assigned to none — the
   xmlns=\"\" state, and every element's default before any
   declaration), or — construction time only, never from this
   function — the prefix's own symbol (pending). XMLNS:|| and
   XMLNS:|xml| are present in EVERY scope this returns: a node never
   lacks an answer for the default prefix, it has its ancestor's.

   Memoised per shared raw scope object; derivation runs once per
   distinct scope per document."
  (let ((raw (in-scope-namespace-bindings node)))
    (if (null raw)
        (or *xdm-empty-scope*
            (setf *xdm-empty-scope* (%derive-xdm-scope '())))
        (or (gethash raw *xdm-scope-cache*)
            (setf (gethash raw *xdm-scope-cache*)
                  (%derive-xdm-scope raw))))))

(defvar *static-namespace-bindings* nil
  "Prefix→URI alist forming the static context's in-scope namespaces.

   Bound by a host that HAS a static context — a stylesheet's
   xmlns declarations, a test environment's <namespace> elements.
   Consulted before the document, because the static context is what
   the spec says a name test resolves against; the document is only
   this engine's fallback for callers that supply nothing.")

(defvar *default-element-namespace* ""
  "The static context's default element/type namespace — the URI an
   unprefixed name resolves against when used as an ELEMENT or TYPE
   node test. Attributes have their own spec rule (never affected by
   any default, declared or not) and never consult this.

   \"\" — NO NAMESPACE — unless a host declares one: an XSLT expression
   stamps its xpath-default-namespace, XQuery its `declare default
   element namespace', a query boundary the vocabulary it reads (the
   HTML5 check, spec-queries). An unprefixed name is therefore a NAME —
   the symbol in eqname:*no-namespace-package*, or in the declared
   namespace's package — decided where the static context is built, and
   matched as a symbol like any other. Matching by local name in any
   namespace is written, not implied: `*:x', local-name().

   Until 2026-09-28 the initial value was NIL, \"unresolved\", and bare
   XPath matched an unprefixed element step by LOCAL NAME in ANY
   namespace — kept \"for ad hoc queries against namespaced documents,
   where a query matching NOTHING is a worse experience than one
   matching too much, and there is no xpath-default-namespace syntax in
   bare XPath for a caller to express intent with\". Superseded
   (narrative/symbol-identity-node-tests-2026-09): every name comparison
   is a symbol comparison, the symbol decided at the boundary. Made
   strict, the gate found 43 dependents — three ENGINE defects the
   leniency hid (xsl:evaluate's target, an as= element(N), the streamed
   walker, each dropping a declared xpath-default-namespace), a QT3
   driver that never applied `<namespace prefix=\"\">', and query
   boundaries that had never declared their vocabulary.")

(defparameter +standard-namespaces+
  '(("xsl"    "http://www.w3.org/1999/XSL/Transform"              :xslt-standard)
    ("xml"    "http://www.w3.org/XML/1998/namespace"              :xpath :xquery :xquery-40 :xslt-standard)
    ("xs"     "http://www.w3.org/2001/XMLSchema"                  :xpath :xquery :xquery-40 :xslt-standard :adaptive)
    ("xsi"    "http://www.w3.org/2001/XMLSchema-instance"         :xquery :xquery-40 :xslt-standard)
    ("fn"     "http://www.w3.org/2005/xpath-functions"            :xpath :xquery :xquery-40 :xslt-standard :adaptive :functions)
    ("math"   "http://www.w3.org/2005/xpath-functions/math"       :xpath :xquery :xquery-40 :xslt-standard :adaptive :functions)
    ("map"    "http://www.w3.org/2005/xpath-functions/map"        :xpath :xquery :xquery-40 :xslt-standard :adaptive :functions)
    ("array"  "http://www.w3.org/2005/xpath-functions/array"      :xpath :xquery :xquery-40 :xslt-standard :adaptive :functions)
    ("err"    "http://www.w3.org/2005/xqt-errors"                 :xpath :xquery :xquery-40 :xslt-standard)
    ("local"  "http://www.w3.org/2005/xquery-local-functions"     :xquery :xquery-40)
    ("output" "http://www.w3.org/2010/xslt-xquery-serialization"  :xquery-40)
    ("xq"     "http://www.w3.org/2012/xquery"                     :xquery-40))
  "THE ONE TABLE of the standard namespaces and their conventional
   prefixes (internal record of 2026-11-05 S6; internal record of 2026-11-04 R4), each row (PREFIX URI ROLE …), a
   ROLE naming a list the engine reads, which STANDARD-NAMESPACES derives:

     :xpath          the namespaces every XPath static context predeclares,
                     XPath 3.1 §2.1.1 (+IMPLICIT-NAMESPACE-BINDINGS+);
     :xquery         XQuery 3.1's, XPath's and xsi, local (XQueryX's
                     +XQX-PREDECLARED-NAMESPACES+; XQUERY's
                     +XQUERY-PREDECLARED-NAMESPACES+ beyond :xpath);
     :xquery-40      spec:xquery-40#id-namespaces-and-qnames “Namespaces and
                     QNames”, `xml, xs, xsi, fn, array, map, math, err, local',
                     output and xq (+XQUERY-40-PREDECLARED-NAMESPACES+, beyond
                     :xquery);
     :xslt-standard  spec:xslt-40#fixed-namespaces “The fixed-namespaces
                     Attribute”, `The string #standard, which is equivalent to
                     specifying xsl xml xs xsi fn math map array err', in that
                     order (XSLT's +FIXED-NAMESPACES-CONVENTIONAL-PREFIXES+);
     :functions      the namespaces whose functions are callable by name under
                     a signature table (EVAL's +FN-SIGNATURE-NAMESPACES+);
     :adaptive       Serialization 3.1 §10's `conventional prefix fn, math,
                     map, array, or xs' (XSLT's +ADAPTIVE-PREFIXED-NAMESPACES+).

   The table's row order is the order every derived list keeps. Until
   internal record of 2026-11-05 each of these lists was written out by hand in its own
   system; S6 showed each against the table first. The two it held for
   their order, +ADAPTIVE-PREFIXED-NAMESPACES+ and EVAL's
   %CONVENTIONAL-FUNCTION-PREFIX, are derived too since internal record of 2026-11-05 S4: every
   reader of either looks a URI up, and the table holds each URI and each
   prefix once (TEST-PLAN-0084-S6-ONE-TABLE asks), so no order was read.")

(defun standard-namespaces (role &key beyond)
  "The ((PREFIX . URI) …) of +STANDARD-NAMESPACES+ whose rows carry ROLE,
   in the table's order; with BEYOND, only those whose rows do not also
   carry that role (XQuery's prefixes beyond XPath's: :xquery :beyond
   :xpath). A fresh list each call."
  (loop for (prefix uri . roles) in +standard-namespaces+
        when (and (member role roles) (not (and beyond (member beyond roles))))
          collect (cons prefix uri)))

(defvar *message-namespace-role* :xpath
  "The role of +STANDARD-NAMESPACES+ whose prefixes an error message writes
   (FN:MESSAGE-EQNAME, internal record of 2026-11-05 S4; David, 2026-11-05, internal record of 2026-11-04 Q4): the
   namespaces the HOST LANGUAGE predeclares. :xpath by default — XPath and
   XSLT, where `local' is no predeclared prefix, so a function in that
   namespace keeps its EQName, Q{http://www.w3.org/2005/xquery-local-functions}f#1.
   The XQuery front end binds :xquery around a query (EVAL-S-XQUERY-1),
   whose predeclared `local' then prints local:f#1. Here, below fn, so the
   message door reads XQuery's predeclared namespaces from the one table
   without depending on the XQuery system above it.")

(defparameter +implicit-namespace-bindings+
  (standard-namespaces :xpath)
  "The statically known namespaces of every XPath static context: the
   :xpath rows of +STANDARD-NAMESPACES+ (internal record of 2026-11-05 S6), xml, xs, fn, math,
   map, array, err.

   XPath 3.1 §2.1.1 predeclares all seven; no document declares them,
   so a resolver that only consults the document cannot find any of
   them. `xml` is the one that shows up first — @xml:lang and @xml:*
   silently matched nothing — but `fn` is just as load-bearing:
   fn:analyze-string builds its result in the fn: namespace, and a
   stylesheet reads it back with an fn: name test it never declared.")

(defvar *implicit-namespace-bindings* +implicit-namespace-bindings+
  "The prefixes RESOLVE-NAME-TEST-PREFIX finds when neither the static
   context nor the node binds them: XPath's seven by default
   (+IMPLICIT-NAMESPACE-BINDINGS+), which plain XPath and XQuery
   predeclare. A host whose language predeclares fewer rebinds it. XSLT
   predeclares `xml' alone (XSLT 3.0 §5.3.1, `The statically known
   namespaces are the namespace declarations that are in scope for the
   containing element'), so the stylesheet's static expressions are
   evaluated with only that (WITH-STATIC-NAMESPACES, internal record of 2026-10-31 S2), as its
   compiled expressions are judged (%PREDECLARED-PREFIX-URI).")

(defun resolve-name-test-prefix (prefix node)
  "Resolve PREFIX for a name test evaluated against NODE, or NIL.

   Static context first, then the implicit bindings (the host's,
   *IMPLICIT-NAMESPACE-BINDINGS*), then the bindings in scope at the
   node itself."
  (when prefix
    (or (cdr (assoc prefix *static-namespace-bindings* :test #'string=))
        (cdr (assoc prefix *implicit-namespace-bindings* :test #'string=))
        ;; NODE may be NIL when resolution is attempted at COMPILE
        ;; time, where there is no instance node to fall back to —
        ;; the caller treats an unresolved prefix as "resolve later".
        (and node (namespace-uri-for-prefix node prefix)))))

(defvar *stylesheet-namespace-scope* nil
  "The transform-wide value of *STATIC-NAMESPACE-BINDINGS* — the very list
   object, compared by EQ — or NIL outside a transformation.

   XSLT:CALL-WITH-TRANSFORM-SCOPE binds *STATIC-NAMESPACE-BINDINGS* to
   every declaration in the stylesheet (COLLECT-STATIC-NAMESPACES, the
   first one per prefix), the fallback a match pattern's name test still
   needs, and binds this to that same list. Each expression's
   :IN-SCOPE-NAMESPACES stamp is then PREPENDED to it (APPEND shares its
   last argument), so the bindings IN FRONT of this list are the stamps of
   the expression being evaluated, and the list itself is the union no
   expression's static context contains. RESOLVE-LEXICAL-QNAME-PREFIX
   stops there (internal record of 2026-12-13).")

(defun resolve-lexical-qname-prefix (prefix &key registry)
  "(values URI SCOPED-P): PREFIX of a lexical QName produced at RUN TIME —
   an xs:QName or a cast's operand, fn:key's name, format-number's
   decimal-format name, the -available functions' and system-property's
   argument, a run-time accumulator name — resolved in the statically
   known namespaces of the expression that produced it, or NIL.

   Inside a transformation, with a stamp in front of the transform-wide
   list (*STYLESHEET-NAMESPACE-SCOPE*), those namespaces are the stamps'
   bindings and nothing else: the union behind them, and the host's
   implicit bindings, are not the expression's static context, and a
   prefix they alone bind is unbound. SCOPED-P is then T, so a caller
   with a fallback of its own (FN::%RESOLVE-STATIC-PREFIX's xsl / fn /
   xs) knows not to apply it. spec:xslt-30#static-context “Initializing
   the Static Context” (implements) “The statically known namespaces are
   the namespace declarations that are in scope for the containing
   element.” — and spec:xslt-30#qname “Qualified Names” (implements)
   “it is a dynamic error if the value has a prefix and the defining
   element has no namespace node whose name matches that prefix”.
   `xml' is always bound.

   Elsewhere — no transformation, or no stamp in front of its list (an
   expression the compiler did not stamp) — the answer is
   RESOLVE-NAME-TEST-PREFIX's, as before, SCOPED-P NIL — and, with
   REGISTRY, the prefix's registered vocabulary namespace after it
   (CL-XML-XMLNS:FIND-PREFIX-PACKAGE), the xs:QName constructor's own
   last resort outside a stylesheet, kept here so the policy for an
   unscoped prefix has one owner. Until internal record of 2026-12-13 a
   run-time lexical QName always took that answer inside a stylesheet,
   so a prefix declared only on a sibling element or another template
   resolved, to the FIRST declaration of it in the document."
  (let ((scope *stylesheet-namespace-scope*)
        (bindings *static-namespace-bindings*))
    (cond ((null prefix) (values nil nil))
          ((and scope (not (eq bindings scope)))
           (values (or (loop for tail on bindings
                             until (eq tail scope)
                             do (let ((binding (car tail)))
                                  (when (and (consp binding)
                                             (equal (car binding) prefix))
                                    ;; the nearest binding decides; an
                                    ;; XML 1.1 undeclaration (p="") unbinds
                                    (return (let ((uri (cdr binding)))
                                              (and (plusp (length uri)) uri))))))
                       (and (equal prefix "xml")
                            "http://www.w3.org/XML/1998/namespace"))
                   t))
          (t (values (or (resolve-name-test-prefix prefix nil)
                         (and registry
                              (let ((pkg (cl-xml-xmlns:find-prefix-package prefix)))
                                (and pkg (cl-xml-xmlns:find-namespace-uri pkg)))))
                     nil)))))

;;; ------------------------------------------------------------------
;;; The XML EVENT protocol — parse/traversal events, as opposed to the
;;; SINK protocol (sink.lisp), which is what a tree BUILDER receives.
;;;
;;; NAMESPACES is a list of (prefix . uri) DECLARED at this element.
;;; ATTRIBUTES is a list of (prefix local uri value). A producer
;;; reports what it has; scope tracking, ordering and suppression are
;;; the consumer's business, because they are what differs between an
;;; ordinary serialiser and a canonical one.
;;;
;;; Declared HERE, not beside its first consumer. It arrived in
;;; canonical.lisp with the c14n handler, which was fine while its only
;;; producers were tree walkers defined later; SCAFFOLD.LISP loads
;;; BEFORE canonical.lisp and is now a producer too (SCAFFOLD-EMIT-
;;; EVENTS, 2026-08-19), so the protocol has to precede both. Same
;;; shape as sink.lisp: protocol apart from implementations.

(defgeneric xml-start-document (handler))
(defgeneric xml-end-document (handler))

(defgeneric xml-start-element (handler prefix local uri namespaces attributes
                               &optional symbol))
(defgeneric xml-end-element (handler prefix local uri &optional symbol))
(defgeneric xml-text (handler string))

;;; ------------------------------------------------------------------
;;; TEXT RUNS — character data as a BORROWED range, with three views.
;;;
;;; THE CONTRACT. A RUN's buffer belongs to the PRODUCER and its
;;; contents are valid only for the dynamic extent of the call that
;;; passed it. A handler may read it freely; it must not retain the
;;; run, the buffer, or the indices. If the value is needed afterwards,
;;; take RUN-STRING, which is a copy the handler then owns.
;;;
;;; This is not a hypothetical rule. The producer's decode buffer
;;; REWINDS its fill pointer when the scanner discards stripped
;;; whitespace, and a future windowed reader will discard consumed
;;; bytes outright — so a retained run does not go stale eventually, it
;;; goes stale almost immediately.
;;;
;;; WHY A RUN AND NOT A STRING. Measured over 1.2M text nodes: handing
;;; over the bytes costs 4.5 ms and allocates nothing; decoding a
;;; string costs 204 ms and 653 MB. The dominant consumers — a
;;; canonicaliser escaping bytes out, a transform writing to a socket —
;;; never want characters at all, and would immediately re-encode what
;;; a string interface forced them to decode.
;;;
;;; WHY A RUN AND NOT A STREAM. A stream is the more legible signal of
;;; ephemerality and was the first proposal, but measured it costs
;;; 331 ms even reused and read in bulk, because the expense is the
;;; DECODING rather than the stream: any character-level interface pays
;;; it. So the stream survives as a VIEW you ask for (RUN-STREAM) when
;;; characters are genuinely wanted — parsing a date out of an
;;; attribute value, say — rather than as the thing every consumer is
;;; handed. Reused, it allocates nothing, which is what makes offering
;;; it affordable.

(defstruct (text-run (:conc-name run-))
  "A borrowed range of character data. See the contract above."
  (buffer nil)
  (start 0 :type fixnum)
  (end 0 :type fixnum)
  ;; Created once and reset per run — never per text node.
  (cached-stream nil))

(defun run-bytes (run)
  "(values buffer start end) — the range itself. No decode, no copy."
  (values (run-buffer run) (run-start run) (run-end run)))

(defun run-length (run)
  (- (run-end run) (run-start run)))

(defun run-string (run)
  "The run decoded to a fresh string, which the caller then OWNS —
   the one view that outlives the call."
  (if (zerop (run-length run))
      ""
      (cl-xml-vocabularies/text:decode-octets
       (run-buffer run) :start (run-start run) :end (run-end run) :errorp t)))

(defclass text-run-stream (host:fundamental-character-input-stream)
  ((run :initarg :run :accessor trs-run)
   (pos :initarg :pos :accessor trs-pos)))

(defun %utf8-char (buffer i end)
  "(values character next-index), or (values nil i) at END."
  (if (>= i end)
      (values nil i)
      (let ((b (aref buffer i)))
        (cond
          ((< b #x80) (values (code-char b) (1+ i)))
          ((< b #xE0)
           (values (code-char (logior (ash (logand b #x1F) 6)
                                      (logand (aref buffer (+ i 1)) #x3F)))
                   (+ i 2)))
          ((< b #xF0)
           (values (code-char (logior (ash (logand b #x0F) 12)
                                      (ash (logand (aref buffer (+ i 1)) #x3F) 6)
                                      (logand (aref buffer (+ i 2)) #x3F)))
                   (+ i 3)))
          (t
           (values (code-char (logior (ash (logand b #x07) 18)
                                      (ash (logand (aref buffer (+ i 1)) #x3F) 12)
                                      (ash (logand (aref buffer (+ i 2)) #x3F) 6)
                                      (logand (aref buffer (+ i 3)) #x3F)))
                   (+ i 4)))))))

(defmethod host:stream-read-char ((s text-run-stream))
  (let ((run (trs-run s)))
    (multiple-value-bind (char next)
        (%utf8-char (run-buffer run) (trs-pos s) (run-end run))
      (cond (char (setf (trs-pos s) next) char)
            (t :eof)))))

(defun run-stream (run)
  "A character stream over RUN — reused, so asking for it allocates
   nothing after the first time. Valid for the same extent as the run."
  (let ((s (or (run-cached-stream run)
               (setf (run-cached-stream run)
                     (make-instance 'text-run-stream :run run :pos 0)))))
    (setf (trs-run s) run
          (trs-pos s) (run-start run))
    s))

(defgeneric xml-text-run (handler run)
  (:documentation
   "Character data as a borrowed RUN. The DEFAULT decodes and calls
    XML-TEXT, so every consumer written against strings keeps working
    unchanged and no capability negotiation is needed: a consumer that
    wants the bytes overrides this and allocates nothing, one that does
    not pays exactly what it paid before."))

(defmethod xml-text-run ((h t) run)
  (xml-text h (run-string run)))
(defgeneric xml-comment (handler string))
(defgeneric xml-processing-instruction (handler target data))

;;; SYMBOL is the (URI, local) pair as an interned symbol — the same
;;; object SN-NAME-SYMBOL and PN-NAME-SYMBOL return, so a consumer can
;;; test names with EQ instead of comparing strings. OPTIONAL because
;;; it is an identity a producer may not have: it is what a streaming
;;; matcher wants and what the c14n consumer ignores entirely.
;;;
;;; Permissive defaults: a handler implements only the events it cares
;;; about. Deliberately NOT defined for start/end-element or text — a
;;; consumer that silently ignored those would be a bug wearing a
;;; default.
(defmethod xml-start-document ((h t)) nil)
(defmethod xml-end-document ((h t)) nil)
(defmethod xml-comment ((h t) string) (declare (ignore string)) nil)
;; XML-PROCESSING-INSTRUCTION had no (T) default — the only leaf event
;; without one, apparently by oversight rather than by the "silently
;; ignoring would be a bug" exclusion that start/end-element and text
;; earn deliberately (see above). Nothing exercised the gap until the
;; xpath-stream scanner source became the first permissive handler to
;; receive a real PI event (2026-08-20): any document containing one
;; failed with NO-APPLICABLE-METHOD-ERROR. Fixed at the protocol level
;; rather than in that one caller, since every other permissive
;; handler had the identical exposure and none of them knew it.
(defmethod xml-processing-instruction ((h t) target data)
  (declare (ignore target data)) nil)

(defun resolve-lexical-qname (name)
  "A SYMBOL is returned unchanged — it is already an identity (the
   lexer interns context-free variable names; see EQNAME:NAME-SYMBOL).
   Otherwise: lexical QName NAME (`prefix:local` or bare `local`) expanded to
   `Q{uri}local`, prefix resolved via RESOLVE-NAME-TEST-PREFIX against
   whatever static namespace bindings are in dynamic scope at the
   call — the runtime counterpart of resolving a declaration's name
   against its OWN element at compile time. Depends on the caller
   already being inside a `:in-scope-namespaces`-stamped expression
   (COMPILE-XPATH stamps every expression it compiles; EVAL-XPATH-IR's
   own handler for that stamp rebinds *STATIC-NAMESPACE-BINDINGS* for
   its whole subtree), which is already true of every XPath expression
   this engine evaluates inside a stylesheet.

   A prefix that fails to resolve leaves NAME UNCHANGED rather than
   signalling — the caller's own \"no such prefix\" error (XPST0081,
   XTDE3340, ...) is a different, more specific answer than this
   generic helper could give, and it already fires from its usual
   downstream check once the lookup this feeds simply comes up empty.

   Generalizes the accumulator-specific pair (RESOLVE-ACCUMULATOR-NAME
   / RESOLVE-RUNTIME-ACCUMULATOR-NAME in src/xslt/accumulators.lisp,
   the one component kind whose identity was already resolved rather
   than lexical) to every runtime STRING reference a component name
   can arrive as — fn:key's argument, a named function reference's
   prefix, a variable reference's prefix — which have no element to
   resolve against directly, only the static context in scope at the
   point they were written.

   Idempotent, like its compile-time sibling RESOLVE-COMPONENT-NAME —
   an already-resolved `Q{uri}local` NAME passes through unchanged
   rather than being re-split on the colon inside the URI.

   AN UNPREFIXED NAME PASSES THROUGH UNCHANGED rather than
   canonicalising to `Q{}local`, and the asymmetry with every other
   lexical form is deliberate — it is the one remaining half of the
   naming truth table's mechanism D, left in place because MEASUREMENT
   SAYS A STRING CANNOT CLOSE IT. Twice:

     - canonicalising RESOLVE-COMPONENT-NAME alone broke 42 truth-table
       cells (XPST0008): declarations moved, references did not;
     - canonicalising BOTH — this function and that one, in one step —
       broke 1,743 gate checks. The naming table went 208/208, and
       XQuery, SPARQL and QT3 collapsed. This function serves the
       LOOKUP side for four subsystems, but the BINDING side is
       ~15 separate `env-bind-variable` call sites (XQuery's for/let/
       count/group/window/typeswitch/module, SPARQL's env builder,
       XPath's own for/let/quantified), and those bind names straight
       from their parsers. Only XSLT's binding sites route through
       RESOLVE-COMPONENT-NAME, so only XSLT moved.

   The two ways out are to canonicalise at all fifteen binding sites,
   or inside ENV-BIND-VARIABLE / ENV-LOOKUP-VARIABLE — and the second
   puts a fresh consing FORMAT on the path whose own docstring calls
   it \"the hot one — a `for` loop calls it once per iteration\".
   Interning the name ONCE into a symbol makes both problems vanish:
   one object, EQ comparison, no per-lookup work. That is rung 3
   phase 3, and this measurement is the argument for it.

   Phase A (2026-08-23) did exactly that at the environment boundary,
   and its review moved the intern into the LEXER for `$x` and
   `$Q{u}x` — so this function now mostly sees symbols for variables
   and returns them in one SYMBOLP test.

   AN UNRESOLVABLE PREFIX likewise returns NAME unchanged: the lookup
   this feeds comes up empty and the caller's own specific error
   fires, which is a better answer than a canonical name for a
   namespace nothing declared."
  (when (symbolp name) (return-from resolve-lexical-qname name))
  (when (and (> (length name) 1) (string= "Q{" name :end2 2))
    ;; Already URI-qualified: pass through — with its braced URI
    ;; NORMALISED, so a runtime string such as key('Q{ u }x') meets
    ;; the declaration it names. The lexer normalises what it reads;
    ;; this is the boundary for names that never pass through it.
    (return-from resolve-lexical-qname
      (cl-xml-vocabularies/eqname:canonical-eqname name)))
  (let ((colon (position #\: name)))
    (if colon
        (let* ((prefix (subseq name 0 colon))
               (local (subseq name (1+ colon)))
               ;; in a stylesheet, the calling expression's in-scope
               ;; namespaces only (RESOLVE-LEXICAL-QNAME-PREFIX; internal record of 2026-12-13)
               (uri (values (resolve-lexical-qname-prefix prefix))))
          (if uri (format nil "Q{~a}~a" uri local) name))
        name)))

(define-condition unresolvable-namespace-prefix (error)
  ((prefix :initarg :prefix :reader unresolvable-prefix))
  (:report (lambda (c s)
             (format s "namespace prefix `~A' is not bound in the static context"
                     (unresolvable-prefix c))))
  (:documentation
   "A name test names a prefix nothing binds.

    Signalled here rather than raised as XPST0081 because this layer
    loads before the one that owns spec error codes. Callers translate
    it; the code belongs to XPath, the detection belongs to whoever
    does the lookup."))

(defun resolve-node-test (test anchor)
  "Rewrite TEST's prefixes to URIs, resolved in scope at ANCHOR.

   Returns (values RESOLVED-TEST UNRESOLVED-PREFIX). A resolved test
   carries the URI instead of the prefix, so matching is a comparison
   rather than a lookup — the same test then answers identically for
   every candidate node, which is what makes an unbound prefix a
   property of the EXPRESSION rather than of whichever node the walk
   reached first.

   ANCHOR is the step's context node, not the candidate: a prefix
   binding belongs to the static context, and a static context does
   not vary across the nodes an axis happens to produce."
  (flet ((rewrite (prefix build)
           (let ((uri (resolve-name-test-prefix prefix anchor)))
             (if uri (values (funcall build uri) nil) (values test prefix)))))
    (cond
      ((not (consp test)) (values test nil))
      ((eq (car test) :qname)
       (rewrite (second test)
                (lambda (uri) (list :qname-uri uri (third test)))))
      ((eq (car test) :namespace)
       (rewrite (second test) (lambda (uri) (list :namespace-uri uri))))
      ;; A KIND TEST carries its Name NESTED -- (:kind-test :element
      ;; (:qname p local) [type]) -- so the arms above never saw it and
      ;; the whole test fell through to the no-op below. That is the
      ;; defect fixed 2026-08-27: the prefix of element(j:e) in a path
      ;; STEP was never resolved, so the matcher compared local names
      ;; and `element(j:e)` MATCHED a no-namespace <e/>.
      ;;
      ;; ANCHOR IS DELIBERATELY NOT PASSED DOWN. A kind test's Name is
      ;; an EQName (XPath 3.1 §2.5.5.3 Element Test): its prefix resolves in the
      ;; STATIC context only. RESOLVE-NAME-TEST-PREFIX falls back to the
      ;; bindings in scope AT THE ANCHOR when given one, which is
      ;; exactly how the sibling door let a static error depend on the
      ;; instance. The ordinary name test above keeps its anchor because
      ;; its own rule is different; the asymmetry inside this one
      ;; function is the spec's, not an oversight.
      ((eq (car test) :kind-test)
       ;; Both the Name (slot 3) AND the Type (slot 4) are EQNames, and
       ;; both resolve here -- once per step, so an unbound prefix is a
       ;; property of the EXPRESSION. The Type was added 2026-08-27
       ;; after the review probed one slot over from the Name fix:
       ;; `child::attribute(a, j:T)` reached no :attribute candidate on
       ;; the child axis, the type hook never ran, and the static error
       ;; depended on the instance -- the exact defect shape, surviving
       ;; in the slot beside its own repair.
       (labels ((resolve-slot (form)
                  ;; (values RESOLVED-FORM UNRESOLVED-PREFIX)
                  (cond
                    ((and (consp form) (eq (car form) :kind-test))
                     ;; document-node(element(j:e)) nests -- recurse.
                     (resolve-node-test form nil))
                    ((and (consp form) (eq (car form) :qname) (second form))
                     (let ((uri (resolve-name-test-prefix (second form) nil)))
                       (if uri
                           (values (list :qname-uri uri (third form)) nil)
                           (values form (second form)))))
                    (t (values form nil)))))
         (multiple-value-bind (rname un-name) (resolve-slot (third test))
           (if un-name
               (values test un-name)
               (multiple-value-bind (rtype un-type) (resolve-slot (fourth test))
                 (if un-type
                     (values test un-type)
                     (values (list* (first test) (second test) rname
                                    (if (cdddr test)
                                        (cons rtype (cddddr test))
                                        '()))
                             nil)))))))
      (t (values test nil)))))







(defgeneric qualified-name (node)
  (:method ((n namespace-node)) (namespace-node-prefix n)))

(defgeneric parent-node (node)
  (:method ((n namespace-node)) (namespace-node-parent n)))

(defgeneric document-element (doc)
)

;;; -------------------------------------------------------------------
;;; DERIVED model operation — provenance / root.
;;;
;;; ROOT is the first of the *derived* model operations: it is defined
;;; ONCE here, in terms of the per-backend PARENT-NODE primitive, and
;;; MUST NOT be reimplemented by any backend. This is deliberate. The
;;; "root / owning-document of a node" is an intrinsic property of the
;;; XDM (XPath/XQuery Data Model §5.10; fn:root) — it is a fact about
;;; the model, not about any host serialisation. Letting each call site
;;; reconstruct it by hand-walking host parent pointers is exactly the
;;; host-representation leak that produced four divergent root-walkers
;;; (two with a LOOP double-call-on-NIL bug; one broke fn:key on
;;; parameter documents, one broke 42 number-set tests) — see
;;; narrative node-provenance-protocol-2026-06.
;;;
;;; CONTRACT for new navigators: implement PARENT-NODE so it returns
;;; the parent node, or NIL at the top of the tree, and routes an
;;; attribute to its owner element. Given that, ROOT is free — you do
;;; NOT implement it. (If a backend can reach its root in O(1), promote
;;; ROOT to a generic with this body as the default method and add the
;;; fast path; do not fork the concept.)
;;; -------------------------------------------------------------------

(defun root (node)
  "The root of NODE in the data model: the node reached by following
   the parent axis until it ends (XDM fn:root). Returns NODE itself
   when it has no parent; NIL when NODE is not a node. Defined once in
   terms of PARENT-NODE — never reimplemented per backend."
  (when (node-p node)
    (let ((n node))
      (loop for p = (parent-node n)
            while p do (setf n p))
      n)))

;;; ===================================================================
;;; Child nodes — as a list (not DOM NodeList)
;;; ===================================================================

;;; ===================================================================
;;; Base URI — a protocol question, answered per backend
;;; ===================================================================
;;;
;;; A document's base URI is where it came from, and XPath (fn:base-uri,
;;; fn:document-uri, fn:doc's relative resolution, xsl:include) needs it
;;; whichever backend parsed the document. Until 2026-08-19 only STP
;;; carried one — `stp:base-uri` — and fn:base-uri answered empty for
;;; every other backend, which is one reason fn/base-uri sits at 35 QT3
;;; failures. Now the question is asked through the protocol.
;;;
;;; The scaffold and piece documents have no slot for it; they get a
;;; side table, keyed on the DOCUMENT node, weak on key so a document
;;; that is garbage does not pin its URI. Set by PARSE-FILE-WITH-BASE-URI
;;; and by anyone else who knows where a document came from.

(defvar *document-base-uris* (host:make-hash-table* :test 'eq :weakness :key)
  "Document node → base-URI string, for backends that do not carry one.")

(defgeneric base-uri (node)
  (:documentation "NODE's base URI as a string, or NIL. Backends that
   store one answer from it; the rest answer from *DOCUMENT-BASE-URIS*
   for the node's document.")
  (:method ((node t))
    (let ((doc (root node)))
      (and doc (gethash doc *document-base-uris*)))))

(defun (setf base-uri) (uri node)
  "Record URI as the base URI of NODE's DOCUMENT."
  (let ((doc (root node)))
    (when doc
      (if uri
          (setf (gethash doc *document-base-uris*) uri)
          (remhash doc *document-base-uris*))))
  uri)

(defvar *document-unparsed-entities* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "Document node → its unparsed entities, the data of XDM's
   dm:unparsed-entity-system-id / -public-id accessors: a list of
   (NAME SYSTEM-ID PUBLIC-ID), SYSTEM-ID already ABSOLUTE (resolved
   against the document's own location when the DTD was read), PUBLIC-ID
   a string or NIL. One entry per name — XML 1.0 §4.2: the first
   declaration binds.

   A side table, keyed on the DOCUMENT node like *DOCUMENT-BASE-URIS*,
   for the same reason: no backend has a slot for it. Set by the
   scaffold scanner from the DTD; CARRIED to a new document when a
   document node is copied (xsl:copy, xsl:copy-of, fn:copy-of,
   fn:snapshot — SaxonJ-HE 13.0 keeps them, XSLT30TS unparsed-entity-05
   to -08).")

(defun unparsed-entities (node)
  "The unparsed entities of NODE's document — see
   *DOCUMENT-UNPARSED-ENTITIES*. NIL when it has none, or NODE is in no
   document."
  (let ((doc (root node)))
    (and doc (gethash doc *document-unparsed-entities*))))

(defun (setf unparsed-entities) (entities node)
  "Record ENTITIES as the unparsed entities of NODE's document."
  (let ((doc (root node)))
    (when doc
      (if entities
          (setf (gethash doc *document-unparsed-entities*) entities)
          (remhash doc *document-unparsed-entities*))))
  entities)

(defun carry-unparsed-entities (from to)
  "Give TO's document the unparsed entities of FROM's, keeping any TO
   already has of the same name (the first declaration binds): what
   copying a document node does to the data model."
  (let ((carried (unparsed-entities from)))
    (when carried
      (let ((have (unparsed-entities to)))
        (setf (unparsed-entities to)
              (append have
                      (remove-if (lambda (e) (find (first e) have :key #'first :test #'string=))
                                 carried))))))
  to)

(defgeneric entity-base-uri (node)
  (:documentation "The base URI NODE takes from the EXTERNAL ENTITY it
   began in — XDM 3.1 §5.2: an element or processing instruction's base
   URI is \"the absolute URI of the external entity\" containing it when
   that differs from the document's — or NIL. Only a node whose parent
   lies OUTSIDE that entity answers: its descendants inherit, as they
   inherit an xml:base, and FN:BASE-URI's walk treats the answer as an
   absolute xml:base on the node.")
  (:method ((node t))
    (declare (ignore node))
    nil))

(defvar *constructed-document-p* (host:make-hash-table* :test 'eq :weakness :key)
  "Document node → T for a temporary tree built by an XSLT instruction
   (xsl:variable/param RTF, xsl:message, ...) rather than parsed from a
   resource. Per XDM, such a document's document-uri property is always
   ABSENT even when it has a perfectly good effective base URI (XDM §5.2 vs
   XDM §5.4 are independent properties that happen to coincide for a
   genuinely parsed document, not the same question) — fn:document-uri
   needs this to know when NOT to fall back to fn:base-uri's answer.
   Set by EVALUATE-RTF at construction time; never set for anything
   PARSE-FILE-WITH-BASE-URI produces.")

(defun constructed-document-p (node)
  (let ((doc (root node)))
    (and doc (gethash doc *constructed-document-p*))))

(defun (setf constructed-document-p) (value node)
  (let ((doc (root node)))
    (when doc
      (setf (gethash doc *constructed-document-p*) value)))
  value)

(defun carry-stripped-document-properties (from to)
  "Give TO, the document node of a STRIP-INPUT-ANNOTATIONS copy, what the
   side tables above keep for FROM, the document node it was copied from:
   its base URI (*DOCUMENT-BASE-URIS*), its unparsed entities
   (*DOCUMENT-UNPARSED-ENTITIES*) and its constructed-document mark
   (*CONSTRUCTED-DOCUMENT-P*). Returns TO. Both methods of the generic call
   it (internal record of 2026-12-07, internal record of 2026-12-07 F3).

   XSLT 3.0 §4.4.1 changes type annotations and typed values only:
   spec:xslt-30#stripping-annotations (confirms) “The values of the is-id and is-idrefs properties are not changed”
   and the base URI, the document URI and the unparsed entities are no
   type annotation. But the copy has a NEW document node, and every one
   of these tables is keyed on the document node (internal record of 2026-12-07 R2's census),
   so until internal record of 2026-12-07 a source with a type column — schema-validated, or
   with a DTD ID or IDREF declaration alone — answered base-uri(/),
   document-uri(/) and unparsed-entity-uri() empty under
   input-type-annotations=\"strip\". fn's *DOCUMENT-URIS*, a layer above,
   is carried by its own caller (XSLT::STRIP-INPUT-ANNOTATIONS-PER-
   STYLESHEET). Identity is NOT carried: (/) is doc(base-uri(/)) stays
   false under strip (the copy is not the pool's node), a question left
   open (internal record of 2026-12-07's question 3)."
  (let ((base (base-uri from)))
    (when base
      (setf (base-uri to) base)))
  (carry-unparsed-entities from to)
  (when (constructed-document-p from)
    (setf (constructed-document-p to) t))
  to)

(defun parse-file-with-base-uri (path)
  "Parse PATH with the scaffold reader into a document that REMEMBERS
   where it came from.

   `cxml:parse-file` returned a document whose base URI was the empty
   string, so anything that later resolved a relative reference against
   the document — xsl:include/xsl:import, fn:doc, fn:document — silently
   resolved it against the WORKING DIRECTORY instead. That defect and
   its fix predate this function's move off STP (2026-08-19); the
   contract is unchanged, the parser is ours, and the URI now travels
   through BASE-URI rather than an STP slot."
  (let ((doc (parse-xml (pathname path))))
    (setf (base-uri doc) (namestring (merge-pathnames path)))
    doc))

(defgeneric child-nodes (node)
  ;; All top-level nodes, not just the element — see the STP
  ;; navigator's method for why. Both backends had the same
  ;; too-narrow answer, and fixing one does not fix the other: the
  ;; QT3 driver reads through this one, the XSLT engine through STP.
  ;;
  ;; A namespace node has no children (XDM 3.1 §6.5): `$ns/child::node()'
  ;; signalled NO-APPLICABLE-METHOD until 2026-10-05 (sf-snapshot-0101f).
  (:method ((n namespace-node)) nil))

;;; ===================================================================
;;; Attributes — return list of attribute nodes
;;; ===================================================================

(defgeneric attributes (node)
)

(defmethod attributes ((n namespace-node))
  "None: XDM 3.1 §6.5, a namespace node has no attributes — the twin of
   CHILD-NODES' namespace-node method (ea9a1b45). Reached once a
   free-standing namespace node stopped hanging off a holder element:
   `$ns/@*' signalled NAVIGATOR-BACKEND-MISSING (XSLT30TS snapshot-0103,
   2026-10-06)."
  (declare (ignore n))
  nil)

(defvar *default-attribute-materializer* nil
  "Hook: function (ELEMENT REAL-ATTRIBUTES) -> list of extra
   DEFAULT-ATTRIBUTE-NODEs to append — the schema-aware layer's XSD
   default/fixed {value constraint} materialization, consulted by the
   :AROUND method below. Same bridge idiom as *SUBSTITUTION-GROUP-
   HEADS-FN* just above and for the same reason: this file (src/dom)
   loads before src/xsd and src/eval, which own the vocabulary
   registry and the in-scope-vocabularies dynamic variable
   respectively, so neither can be referenced here at read time.
   Installed by EVAL.LISP. NIL when no schema-aware evaluator has
   loaded yet — ATTRIBUTES then answers exactly what the backend
   stored, the pre-arc behaviour.")

(defmethod attributes :around (node)
  "Append any XSD default/fixed-valued attributes an ELEMENT's
   validated type declares but the source left absent — XSD 1.1 Part
   1 §3.4.4.2 Element Locally Valid (Complex Type), the {value
   constraint} rule cvc-au feeds: an absent attribute whose use has a
   {value constraint} is present in the PSVI [attributes] with that
   value, as though written. A SINGLE :AROUND here reaches every
   backend's own primary ATTRIBUTES method without duplicating the
   hook call in each of them — the same reason NAMESPACE-NODE is
   synthesised on the axis rather than stored: no backend's byte-
   backed tree has a slot for a value that never appeared in the
   source."
  (let ((real (call-next-method)))
    (if (and *default-attribute-materializer*
             (eq (node-type node) :element))
        (append real (funcall *default-attribute-materializer* node real))
        real)))

;;; ===================================================================
;;; String value — XPath string-value of a node
;;; ===================================================================

(defgeneric string-value (node)
  (:documentation "XPath string-value: text content of the node.")
  ;; The URI it binds — so `namespace::p = "urn:x"` is a plain
  ;; comparison and `string(namespace::p)` reads the binding.
  (:method ((n namespace-node)) (namespace-node-uri n)))

;;; ===================================================================
;;; Typed value — XPath dm:typed-value() accessor
;;; ===================================================================
;;;
;;; Per F&O §2.4: the typed value of a node is a sequence of zero or
;;; more atomic values determined by the schema type associated with
;;; the node. For an unschematic node it's the string-value tagged as
;;; xs:untypedAtomic; for a schema-validated node it's the parsed
;;; typed value.
;;;
;;; This generic is the architectural slot for the schema-driven
;;; fast path: when a backend can produce the typed value directly
;;; (memoised parse, schema-decorated tree, schema-aware reader
;;; producing typed CLOS instances), it specialises here. The
;;; default method delegates to string-value, which is the
;;; spec-correct slow-path return for unschematic input — a CL
;;; string carries the same information as an xs:untypedAtomic
;;; value and our atomization layer handles it as such.
;;;
;;; Callers in eval (atomize, coerce-numeric-arg) consult this
;;; generic; backends or memoisation layers specialise to lift
;;; typing earlier without changing call sites.

(defgeneric typed-value-of (node)
  (:documentation
   "Return the typed value of NODE per XDM dm:typed-value (§2.4).
    Default method returns the string-value (spec-correct for
    unschematic nodes — equivalent to xs:untypedAtomic-tagged).
    Backends with schema-derived type information specialise to
    return the typed CL value directly, avoiding the parse-on-demand
    work the atomization layer otherwise pays at every numeric /
    date / decimal call.")
  (:method ((n t)) (string-value n)))

;;; ===================================================================
;;; Axis traversal — each returns a list of nodes
;;; ===================================================================

(defun axis-child (node)
  "Child axis: all children of node."
  (child-nodes node))

(defun axis-descendant (node)
  "Descendant axis: all descendants in document order.

   A scaffold origin reads its subtree's record range (SLICE-AXIS-NODES,
   internal record of 2026-12-07 R6), one wrapper a descendant and no list of children a node.
   Every other origin walks CHILD-NODES with its pending siblings on a heap
   stack, as AXIS-ELEMENT-DESCENDANTS does: since internal record of 2026-12-07 R6 `//node()' is
   this axis (EVAL-PATH's descendant fold), where it was the element walk and
   a child step, and the recursion that walk dropped at internal record of 2026-11-28 must not
   come back through it."
  (if (slice-node-p node)
      (slice-axis-nodes node :descendant)
      (let ((result '())
            (pending (list (child-nodes node))))
        (loop while pending
              do (let ((children (pop pending)))
                   (when children
                     (let ((child (car children)))
                       (push (cdr children) pending)
                       (push child result)
                       (push (child-nodes child) pending)))))
        (nreverse result))))

(defun axis-descendant-or-self (node)
  "Descendant-or-self axis."
  (cons node (axis-descendant node)))

(defgeneric element-children (node)
  (:documentation "NODE's ELEMENT children, in order — what a step whose node test
   can match only elements needs (ELEMENT-ONLY-TEST-P). The default asks
   CHILD-NODES and keeps the elements; a backend whose text and comment
   children are costly to make (a code DOM projected over its file builds
   them on first CHILD-NODES) answers without making them. Added
   2026-10-06: `//defun' over src/ made all 872k gap nodes of the
   projection, each to be discarded by the element test.")
  (:method (node)
    (remove-if-not (lambda (c) (eq (node-type c) :element)) (child-nodes node))))

(defun axis-element-descendants (node)
  "The ELEMENT descendants of NODE in document order, walked through
   ELEMENT-CHILDREN — a text node has no descendants, so skipping text
   and comment children loses no element. The walk's pending siblings are
   a stack on the heap (each entry a list of children still to visit), so
   depth costs heap: until internal record of 2026-11-28 (decision of 2026-11-27) it recursed a frame a
   level and json-to-xml's tree of 31,708 nested arrays ended the image.
   A scaffold origin reads the elements of its subtree's record range
   (SLICE-AXIS-NODES, internal record of 2026-12-07 R6): no wrapper of a text record is made."
  (if (slice-node-p node)
      (slice-axis-nodes node :element-descendants)
      (let ((result '())
            (pending (list (element-children node))))
        (loop while pending
              do (let ((children (pop pending)))
                   (when children
                     (let ((child (car children)))
                       (push (cdr children) pending)
                       (push child result)
                       (push (element-children child) pending)))))
        (nreverse result))))

(defvar *element-only-paths* t
  "When true, steps that can only reach elements walk ELEMENT-CHILDREN
   (ELEMENT-ONLY-TEST-P, and the evaluator's context rewrite for
   descendant-or-self::node() before a child or attribute step). NIL is
   the reference engine: every axis walked through CHILD-NODES — what the
   code DOM's laziness oracle compares against (2026-10-06).")

(defun element-only-test-p (test axis)
  "True when node test TEST on AXIS can match only ELEMENT nodes, so the
   axis may be walked through ELEMENT-CHILDREN: AXIS is child, descendant
   or descendant-or-self (principal node kind element) and TEST is a name
   test or wildcard — which matches only the principal kind. Kind tests
   and the code DOM's :CL-QUALIFIED are left to the general walk: a
   wrong NO here costs laziness, a wrong YES would cost answers."
  (and *element-only-paths*
       (member axis '(:child :descendant :descendant-or-self))
       (or (eq test '*)
           (stringp test)
           (and (consp test)
                (member (car test) '(:qname-uri :namespace-uri :qname :namespace :wildcard-local))))))

(defgeneric node-order-key (node)
  (:documentation "(values ROOT KEY): NODE's position in document order as an
   integer KEY, comparable with every other node of the same ROOT (any
   object naming one tree) — or NIL when the backend cannot say without
   walking. SORT-INTO-DOCUMENT-ORDER sorts on KEY when every node has
   one under one ROOT, instead of numbering the whole document through
   CHILD-NODES. The scaffold's record index is this idea built in; the
   generic lets a code DOM projected over its file answer from its spans
   (2026-10-06).")
  (:method (node) (declare (ignore node)) nil))

(defun axis-parent (node)
  "Parent axis: 0 or 1 node."
  (let ((p (parent-node node)))
    (when p (list p))))

(defun axis-ancestor (node)
  "Ancestor axis: parent, grandparent, ... (reverse document order)."
  (let ((result '()))
    (loop for n = (parent-node node) then (parent-node n)
          while n do (push n result))
    ;; Ancestor axis is reverse document order (nearest first)
    (nreverse result)))

(defun axis-ancestor-or-self (node)
  "Ancestor-or-self axis."
  (cons node (axis-ancestor node)))

(defun ancestor-or-self-p (node ancestor)
  "Is ANCESTOR on NODE's ancestor-or-self axis — NODE itself, or a node
   the parent axis reaches from it? The test AXIS-ANCESTOR-OR-SELF
   answers by building the axis; this one walks it and conses nothing.
   One owner for the walk: XSLT 3.0 §20.2.2's selected subtree (fn:key
   with $top: \"the selected subtree is the set of nodes that have $top
   as an ancestor-or-self node\") and
   spec:xslt-40#func-map-for-key “fn:map-for-key”'s fn:map-for-key both ask it (2026-10-18; until
   then each walked the parent axis itself, which the M1
   derivation-clone audit counts as a second ROOT)."
  (loop for n = node then (parent-node n)
        while n
        do (when (eq n ancestor) (return t))))

(defun parent-if-child (node)
  "The parent NODE is actually a CHILD of — NIL when it has none: an
   attribute or a namespace node (XPath 3.1 §3.3.2.1: its parent's
   children are not its siblings), a parentless node, and any node its
   parent's CHILD-NODES do not hold, the item axis's J (\"G is the parent
   of J, but J is not a child of G\", XPath 4.0 spec:xpath-40#axes
   “Axes”). F&O 4.0 spec:fn-40#func-siblings “fn:siblings” asks exactly
   this: `If $node is a child of some parent GNode P' — formally
   `$node intersect $node/parent::node()/child::node()'.

   Returns (VALUES PARENT CHILDREN TAIL): the parent, its CHILD-NODES, and
   the tail of them that begins at NODE, so a sibling walk need not walk
   again. THE ONE ASKER (internal record of 2026-11-15, decision of 2026-11-14): the sibling walks,
   FN:|siblings| and fn:update's position kind (FN::%UPDATE-PARENT-KIND)
   each asked it their own way until then (internal record of 2026-11-15 R2)."
  (let ((parent (and (not (member (node-type node) '(:attribute :namespace)))
                     (parent-node node))))
    (when parent
      (let* ((children (child-nodes parent))
             (tail (member node children :test #'eq)))
        (when tail
          (values parent children tail))))))

(defgeneric map-preceding-siblings (function node)
  (:documentation
   "Call FUNCTION on each of NODE's preceding siblings, NEAREST FIRST — the
    preceding-sibling axis in its own (reverse document) order. FUNCTION may
    leave by a non-local exit, which is how a caller that wants the K-th, or
    a count up to a match, stops the walk. A node that is no child of its
    parent has none: an attribute, a namespace node (XPath 3.1 §3.3.2.1), the
    item axis's J (PARENT-IF-CHILD).

    THE ONE BACKWARD SIBLING WALK (internal record of 2026-12-08, decision of 2026-12-08). The default
    reads PARENT-IF-CHILD's children before the tail, as every backward
    sibling step did until then; the scaffold's method (scaffold.lisp) climbs
    from record i-1 and never builds the parent's child list, so a step from
    the first of 10,000 children no longer pays for all of them.")
  (:method (function node)
    (multiple-value-bind (parent children tail) (parent-if-child node)
      (declare (ignore parent))
      (when tail
        (dolist (s (reverse (ldiff children tail)))
          (funcall function s))))))

(defgeneric map-preceding (function node &optional ancestors)
  (:documentation
   "Call FUNCTION on every node before NODE in document order that is no
    attribute or namespace node, in REVERSE document order (nearest first):
    the preceding axis — and, when ANCESTORS is true, NODE's ancestors too,
    each where it falls in that order (after its last preceding descendant,
    before its own preceding siblings), the document node last. That is
    xsl:number level=any's walk, `(preceding | ancestor-or-self)' less NODE
    (XSLT 3.0 §12.3). FUNCTION may leave by a non-local exit.

    Of an attribute or a namespace node, the nodes before its element, its
    element being an ancestor: XPath 3.1 §3.3.2.1 puts them after it in
    document order and excludes them from preceding::.

    THE ONE BACKWARD DOCUMENT WALK (internal record of 2026-12-08, decision of 2026-12-08). The default
    is the recursive one AXIS-PRECEDING made until then — each preceding
    sibling's subtree last descendant first, then the parent's — but through
    MAP-PRECEDING-SIBLINGS, and up through this generic again, so a scaffold
    parent takes its own method. The scaffold's method (scaffold.lisp) scans
    the records backwards: they are in document order, and the scan skips
    attribute records and steps over the ancestors as it meets them.")
  (:method (function node &optional ancestors)
    (labels ((subtree-reverse (n)
               (dolist (c (reverse (child-nodes n)))
                 (subtree-reverse c))
               (funcall function n)))
      (map-preceding-siblings #'subtree-reverse node)
      (let ((p (parent-node node)))
        (when p
          (when ancestors (funcall function p))
          ;; By NODE-TYPE, as AXIS-PRECEDING stopped (2026-08-19): a document
          ;; node has nothing before it, whatever its backend says its parent is
          (unless (eq (node-type p) :document)
            (map-preceding function p ancestors)))))))

(defun axis-following-sibling (node)
  "Following-sibling axis. An attribute or namespace node has no
   siblings (XPath 3.1 §3.3.2.1) — said here rather than left to the
   walk never finding it among its parent's children, which is how
   AXIS-PRECEDING-SIBLING answered them all. Asked of PARENT-IF-CHILD
   (internal record of 2026-11-15): the children after NODE, a fresh list."
  (multiple-value-bind (parent children tail) (parent-if-child node)
    (declare (ignore parent children))
    (copy-list (rest tail))))

(defun axis-preceding-sibling (node)
  "Preceding-sibling axis, in reverse document order (the pushes build
   it so). An attribute or namespace node has no siblings (XPath 3.1
   §3.3.2.1): its parent's CHILDREN are not its siblings. Until
   2026-09-25 the walk looked for the attribute among them, never found
   it, and answered all of them (`count(@x/preceding-sibling::node())'
   was 1 where SaxonJ-HE 13.0 says 0 — found by the Rust tier's step 38).
   The same holds for any node its parent's children do not hold, which
   the walk shows by never meeting it: the item axis's J (\"G is the parent
   of J, but J is not a child of G\", spec:xpath-40#axes “Axes”), whose
   preceding siblings are spec:fn-40#func-siblings “fn:siblings”'s
   `Otherwise … the function returns $node' filtered `[. << $node]' — none.
   Until internal record of 2026-11-15 J was answered every child of G (JAxes-412). Asked of
   PARENT-IF-CHILD (internal record of 2026-11-15): the children before NODE's TAIL, reversed.
   Since internal record of 2026-12-08 (decision of 2026-12-08) collected from MAP-PRECEDING-SIBLINGS,
   which keeps that default for other trees and climbs on the scaffold: the
   step no longer builds the parent's whole child list (31 µs from the FIRST
   of 10,000 children until then, internal record of 2026-12-08/s1-cells.txt)."
  (let ((acc '()))
    (map-preceding-siblings (lambda (s) (push s acc)) node)
    (nreverse acc)))

; already in reverse doc order

(defun axis-following (node)
  "Following axis: all nodes after this one in document order,
   excluding descendants."
  (let ((result '()))
    (labels ((collect-subtree (n)
               (push n result)
               (dolist (c (child-nodes n)) (collect-subtree c)))
             (collect-following (n)
               (dolist (sib (axis-following-sibling n))
                 (collect-subtree sib))
               (let ((p (parent-node n)))
                 ;; By NODE-TYPE, not by an fxml class: this used to test
                 ;; `(typep p 'dom:document)`, which is FALSE for every
                 ;; non-fxml backend's document node, so the walk relied
                 ;; on those backends answering NIL for the document's
                 ;; parent. Found by the ASDF split (2026-08-19), which
                 ;; made the fxml class unnameable here.
                 (when (and p (not (eq (node-type p) :document)))
                   (collect-following p)))))
      ;; An attribute or namespace node is followed first by its
      ;; element's CONTENT: those nodes come after it in document order
      ;; and are not its descendants (XPath 3.1 §3.3.2.1). Starting the
      ;; walk at its (absent) siblings skipped them — `@x/following::node()
      ;; [1]' was the element's next sibling, not its first text (step 38).
      (cond ((member (node-type node) '(:attribute :namespace))
             (let ((owner (parent-node node)))
               (when owner
                 (dolist (c (child-nodes owner)) (collect-subtree c))
                 (when (not (eq (node-type owner) :document))
                   (collect-following owner)))))
            (t (collect-following node))))
    (nreverse result)))

(defun axis-preceding (node)
  "Preceding axis: all nodes before this one in reverse document order,
   excluding ancestors — MAP-PRECEDING's walk, collected.

   Until internal record of 2026-12-08 (decision of 2026-12-08) the walk was made here: each ancestor's
   AXIS-PRECEDING-SIBLING (the parent's whole child list) and each preceding
   subtree's CHILD-NODES reversed; it is MAP-PRECEDING's default now, and a
   scaffold tree scans its records backwards instead (31 µs from the FIRST
   of 10,000 children until then, internal record of 2026-12-08/s1-cells.txt).

   The order: the walk runs nearest first — a sibling's last descendant
   before the sibling, the nearest sibling before a farther one — which is
   the axis's reverse document order. Until 2026-09-25 the list was returned
   in document order, under a comment claiming it was reversed: every
   positional predicate on preceding:: counted from the FAR end
   (`preceding::e[1]' was the first e in the document, not the nearest;
   SaxonJ-HE 13.0 disagreed; found by the Rust tier's step 38)."
  (let ((acc '()))
    (map-preceding (lambda (n) (push n acc)) node nil)
    (nreverse acc)))

; already in reverse doc order

(defun axis-self (node)
  "Self axis."
  (list node))

(defun axis-attribute (node)
  "Attribute axis."
  (attributes node))

(defvar *namespace-nodes*
  (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "Element -> the namespace nodes the axis has made for it, so that one
   element's namespace node for a prefix is one OBJECT however often it
   is asked for (%INTERN-NAMESPACE-NODE). Node identity here is EQ —
   `is', generate-id and path deduplication all compare objects — and
   an element is already one object per node (every backend interns
   them), so the element is the key. Weak on it: an entry must not keep
   a discarded tree alive.")

(defun %intern-namespace-node (parent prefix uri)
  "PARENT's namespace node for PREFIX bound to URI — the same object on
   every call. XDM 3.1 §6.4.1: `Implementations that expose the namespace
   axis must provide unique Namespace Nodes for each element.' Until
   2026-10-06 each traversal SYNTHESISED new ones, so
   generate-id(namespace::xml) differed between two evaluations of the
   same step (XSLT30TS axes-058), and NAMESPACE-NODE's docstring claimed
   the spec allowed it. The URI is part of the key: a prefix rebound by
   a mutation is another namespace node."
  (let ((known (gethash parent *namespace-nodes*)))
    (or (find-if (lambda (n) (and (string= (namespace-node-prefix n) prefix)
                                  (string= (namespace-node-uri n) uri)))
                 known)
        (let ((n (make-namespace-node prefix uri parent)))
          (push n (gethash parent *namespace-nodes*))
          n))))

(defun default-attribute-fixup-namespace-nodes (node)
  "Namespace nodes for the bindings namespace fixup ADDED to NODE's
   in-scope namespaces on behalf of its DEFAULTED attributes —
   spec:xsd-11-1#sec-sic-attrDefault (implements) “is performed on the element information item for the”
   — the section's `in addition, if necessary namespace fixup' clause,
   for the attribute declaration's target namespace
   — one per INVENTED prefix (a default whose namespace the scope
   already binds needs none), deduplicated, since two defaults in the
   same unbound namespace are given the same prefix. Reads the
   attribute axis, whose :AROUND materializes the defaults; nothing
   the materializer reads comes back through this axis, so there is
   no cycle. Empty wherever no schema-aware layer is loaded
   (XSLT30TS import-schema-164, 2026-09-06)."
  (let ((seen '()))
    (loop for a in (attributes node)
          when (and (default-attribute-node-p a)
                    (default-attribute-node-invented-prefix-p a)
                    (not (member (default-attribute-node-prefix a) seen :test #'equal)))
            collect (progn
                      (push (default-attribute-node-prefix a) seen)
                      (%intern-namespace-node node
                                              (default-attribute-node-prefix a)
                                              (default-attribute-node-uri a))))))

(defun axis-namespace (node)
  "Namespace axis: one node per namespace BINDING in scope on an
   element — XDM §6.4 @no-node-for-undeclared-default: an undeclared default has NO namespace node,
   so a +NO-NAMESPACE+ value contributes nothing here. Includes the
   implicit `xml` binding (in scope on every element, which is why
   every test that uses this axis filters it out by name).
   Non-elements have no namespace nodes.

   Reads XDM-NAMESPACE-BINDINGS — the same derived scope
   fn:in-scope-prefixes and fn:namespace-uri-for-prefix read, so the
   axis and the two functions cannot disagree; before the derived
   layer existed all three read the RAW alist and agreed on the
   wrong answer (a namespace node for xmlns=\"\": count 4 where XDM §6.4 @measured-count-four
   says 3 — namespace-reflection-2026-08)."
  (when (and (node-p node) (eq (node-type node) :element))
    (append
     (loop for (psym . value) in (xdm-namespace-bindings node)
           when (stringp value)
           collect (%intern-namespace-node node (symbol-name psym) value))
     ;; ... plus the bindings namespace fixup added for the element's
     ;; DEFAULTED attributes (XSD 1.1 Part 1 §3.4.5.1), 2026-09-06.
     (default-attribute-fixup-namespace-nodes node))))

;;; ===================================================================
;;; Document-order comparison
;;; ===================================================================
;;;
;;; XPath 2.0 §3.2.1.2: a path expression's result is in document order
;;; (with duplicates removed) regardless of the axis directions
;;; traversed to produce it. Individual axes may produce results in
;;; reverse order (preceding-sibling, preceding, ancestor, ancestor-
;;; or-self), and predicates inside a step see that axis-native order
;;; for position() / last() semantics — but once all predicates on a
;;; step have applied, the result for the enclosing path expression
;;; must be document-ordered.
;;;
;;; We compute document order by building a "sibling path" from each
;;; node up to the root — a list of sibling indices — and comparing
;;; the paths lexicographically. O(depth) per path, O(N log N × depth)
;;; per sort. Adequate for typical XML depths.
;;;
;;; Attributes and namespace nodes aren't fully handled yet — their
;;; ordering relative to element children requires special care per
;;; XPath spec (attributes come after their owner but before its
;;; children). For the current use case (reverse-sibling fix in
;;; apply-step), elements and text nodes are all that appear; extend
;;; when attribute/namespace cases surface.

(defun %node-sibling-index (node parent)
  "Return NODE's 0-based position among PARENT's children; NIL if
   not a child. Internal; used by NODE-DOCUMENT-PATH."
  (let ((i 0)
        (found nil))
    (dolist (c (child-nodes parent))
      (when (eq c node)
        (setf found i)
        (return))
      (incf i))
    found))

(defun node-document-path (node)
  "Return a list of sibling-indices from the document root to NODE.
   The root's path is NIL; its first child's path is (0); that
   child's third child's path is (0 2); and so on. Two nodes'
   paths can be compared lexicographically to determine document
   order.

   Exported because indexed-navigator work may eventually provide
   a faster cached path; the generic-function seam is worth
   preserving."
  (let ((path (cond
                ;; A namespace node is not among its element's
                ;; children, so %NODE-SIBLING-INDEX cannot place it and
                ;; it would inherit the element's own path — comparing
                ;; EQUAL to the element and ordering unpredictably
                ;; against it in a union. XDM 3.1 §2.4 puts an element's
                ;; namespace nodes immediately after it, then its
                ;; attributes, then its children; (-2 j) and (-1 k)
                ;; say exactly that lexicographically (the element's path
                ;; is a strict prefix; every child index is >= 0), and J/K
                ;; order each group by its axis. Attributes were left
                ;; unplaced until 2026-10-06 (XSLT30TS position-4901) —
                ;; the same ranks %ORDER-NUMBER gives the indexed sort.
                ((namespace-node-p node)
                 (let ((p (namespace-node-parent node)))
                   (list -2 (or (and p (position node (axis-namespace p) :test #'eq)) 0))))
                ((eq (node-type node) :attribute)
                 (let ((p (parent-node node)))
                   (list -1 (or (and p (position node (attributes p) :test #'eq)) 0)))))))
    (loop for n = node then p
          for p = (parent-node n)
          while p
          do (let ((idx (%node-sibling-index n p)))
               (cond (idx (push idx path))
                     ;; A MOUNTED part's path (internal record of 2026-11-26) ends at its own
                     ;; document node: its top-level nodes are no children of
                     ;; the mount's parent, and the walk compares two nodes of
                     ;; one tree. Asked only where the sibling index fails,
                     ;; which off a mount is an attribute's or a namespace
                     ;; node's first step alone — the one whose PATH is not
                     ;; empty (internal record of 2026-11-26).
                     ((and (or (null path) (not (eq n node))) (%mount-of n))
                      (let ((own (%node-sibling-index n (piece-node-at (pn-document n) 0))))
                        (when own (push own path))
                        (return))))))
    path))

(defgeneric tree-creation-order (node)
  (:documentation
   "The creation order of NODE's tree, for a BACKEND whose trees do not
    record one at construction — a value from *DOCUMENT-CREATION-COUNTER*
    the backend assigns its tree on first ask and keeps, or NIL. XDM 3.1
    §2.4: the order between nodes of different trees is
    implementation-dependent but must be stable — and it must be one
    order, so the backend takes its value from the counter the engine's
    own trees take theirs from. Asked by %NODE-CREATION-ORDER after the
    engine's own tree kinds. Added 2026-10-08: an FXML source tree had no
    order at all, so two FXML documents' nodes compared by their in-tree
    paths alone — `$works/…/empnum[1] << $staff/…/empnum[1]' was false and
    `>>' false too (QT3 nodeexpression31, -47).")
  (:method ((node t)) nil))

(defun %namespace-node-tree-order (node)
  "A PARENTLESS namespace node — xsl:namespace's, XQuery's computed
   constructor's (spec:xquery-31#id-computed-namespaces (implements) “The
   parent of the newly created namespace node is empty.”), a copy's — is
   a tree of its own, so it takes a creation order of its own: from
   *DOCUMENT-CREATION-COUNTER* on first ask, kept in its TREE-ORDER slot,
   as an FXML tree's is (spec:xdm-31#document-order (implements) “The
   relative order of nodes in distinct trees is stable but
   implementation-dependent”). Until internal record of 2026-12-08 two of them were neither
   `<<' nor `>>' each other (q-ctor-two). One with a parent answers its
   element's tree's (%NODE-CREATION-ORDER), so NIL here. A function, not a
   TREE-CREATION-ORDER method: that generic is the reading surface of the
   other BACKENDS, whose method counts xqueryx-tests' J1a pins, and a
   namespace node is no backend; %NODE-CREATION-ORDER is its one caller.
   The counter is defined in scaffold.lisp, which this file precedes in
   the build: hence the local SPECIAL declaration."
  (unless (namespace-node-parent node)
    (or (namespace-node-tree-order node)
        (setf (namespace-node-tree-order node)
              (locally (declare (special *document-creation-counter*))
                (incf *document-creation-counter*))))))

(defun %node-creation-order (node)
  "The creation order of NODE's tree (*DOCUMENT-CREATION-COUNTER*), for
   the two tree kinds that carry one — a scaffold document and a piece
   document; for any other backend, its TREE-CREATION-ORDER, and NIL when
   it has none, which then falls back to the path comparison as before.
   Predicates rather than a TYPECASE: the two structs are defined in
   files this one precedes. For a piece node, a SECOND value: the node
   its document is MOUNTED at, or NIL (%PIECE-CREATION-ORDER) — the one
   read the order functions consult a mount by (internal record of 2026-11-26)."
  (cond ((slice-node-p node) (sd-creation-order (sn-document node)))
        ((piece-node-p node) (%piece-creation-order node))
        ;; A streamed document (stream-source.lisp): one source, one
        ;; creation order, shared by its attributes.
        ((stream-node-p node) (ss-creation-order (stn-source node)))
        ((stream-attribute-p node) (ss-creation-order (stn-source (sta-parent node))))
        ;; A NAMESPACE NODE is in its element's tree, so it takes that
        ;; tree's order (and mount): spec:xdm-31#document-order (implements)
        ;; “If any node in a given tree, T1, occurs before any node in a
        ;; different tree, T2, then all nodes in T1 are before all nodes in
        ;; T2.” Until internal record of 2026-12-08 it had none, and DOCUMENT-ORDER-LESSP
        ;; compared its PATH with another tree's node's (x-cross-a/b/c). A
        ;; parentless one is a tree of its own (%NAMESPACE-NODE-TREE-ORDER).
        ((namespace-node-p node)
         (let ((parent (namespace-node-parent node)))
           (if parent
               (%node-creation-order parent)
               (%namespace-node-tree-order node))))
        (t (tree-creation-order node))))

(defvar *mounted-documents* 0
  "How many piece documents are MOUNTED (MOUNT-PIECE-DOCUMENT), counting
   the mounts made and not unmounted (internal record of 2026-11-26). Zero in every image that
   has built no lazy assembly part, and then DOCUMENT-ORDER-INDEX maps its
   nodes to their roots as before the mount, never asking %MOUNT-OF of
   each: one read a call, where internal record of 2026-11-26's was a mount read a node.")

(declaim (type fixnum *mounted-documents*))

(defun %tree-member (node)
  "The node that answers for NODE's TREE — its creation order, its mount,
   its document: an attached namespace node's element, since the namespace
   node is in that tree but no backend's node (NAMESPACE-NODE); NODE
   itself otherwise, a parentless namespace node included. internal record of 2026-12-08."
  (or (and (namespace-node-p node) (namespace-node-parent node))
      node))

(defun %mount-of (node)
  "The node NODE's tree is mounted at (MOUNT-PIECE-DOCUMENT), or NIL. A
   predicate rather than a type: the piece document is defined in a file
   this one precedes. A namespace node is asked through its element
   (%TREE-MEMBER; internal record of 2026-12-08)."
  (let ((node (%tree-member node)))
    (and (piece-node-p node) (pd-mount (pn-document node)))))

(defun %mounted-order (a b)
  "A against B, nodes of two trees, when either tree is MOUNTED (internal record of 2026-11-26,
   decision of 2026-11-25): :LESS or :GREATER, or NIL when neither is. A mounted
   tree's nodes stand where its mount stands, as a lazy assembly's part
   stands where its xi:include does in the merged document: after the
   mount itself (which the merged document does not have) and before what
   follows it. So the two are compared through their mounts; two trees
   mounted at one node by their creation order."
  (let ((ma (%mount-of a))
        (mb (%mount-of b)))
    (when (or ma mb)
      (let ((pa (or ma a))
            (pb (or mb b)))
        (cond ((not (eq pa pb))
               (if (document-order-lessp pa pb) :less :greater))
              ((null ma) :less)
              ((null mb) :greater)
              ((< (%node-creation-order a) (%node-creation-order b)) :less)
              (t :greater))))))

(defun document-order-lessp (a b)
  "T iff node A precedes node B in document order.
   Lexicographic comparison of NODE-DOCUMENT-PATH. Shorter paths
   (ancestors) come before longer paths (descendants) when a prefix
   of one is the other.

   Returns NIL for equal nodes (so that SORT is a strict ordering).
   Not defined for attribute / namespace nodes yet — those need
   XPath's special attribute-after-element, attribute-before-children
   handling to be spec-correct; extend when they surface as a real
   use case."
  ;; TWO TREES: XDM 3.1 §2.4 leaves the order between documents
  ;; implementation-dependent but STABLE; this engine orders them by
  ;; creation (*DOCUMENT-CREATION-COUNTER*), so `$b | $a' with $a built
  ;; first answers $a's nodes first (XSLT30TS evaluate-002, 2026-09-07).
  ;; Paths alone compared EQUAL for same-shaped nodes of two trees and
  ;; the sort placed them arbitrarily.
  (multiple-value-bind (ca ma) (%node-creation-order a)
    (multiple-value-bind (cb mb) (%node-creation-order b)
      (when (and ca cb (/= ca cb))
        ;; A MOUNTED tree (internal record of 2026-11-26) sorts at its mount, not by creation:
        ;; its mount comes with its creation order (internal record of 2026-11-26).
        (return-from document-order-lessp
          (if (or ma mb) (eq (%mounted-order a b) :less) (< ca cb))))))
  ;; STREAMED nodes of one source: document order IS arrival order, and
  ;; the ordinal records it — a path comparison would have to walk the
  ;; parent's children, which a stream cannot (stream-source.lisp).
  ;; KEYED nodes of one tree (NODE-ORDER-KEY) compare by key, without
  ;; walking either's sibling path.
  (multiple-value-bind (ra ka) (node-order-key a)
    (multiple-value-bind (rb kb) (node-order-key b)
      (when (and ra (eq ra rb))
        (return-from document-order-lessp (< ka kb)))))
  (let ((ka (stream-node-order-key a))
        (kb (stream-node-order-key b)))
    (when (and ka kb (eq (car ka) (car kb)))
      (return-from document-order-lessp (< (cdr ka) (cdr kb)))))
  (let ((p1 (node-document-path a))
        (p2 (node-document-path b)))
    (loop
      (cond
        ((null p1) (return (not (null p2))))
        ((null p2) (return nil))
        ((< (first p1) (first p2)) (return t))
        ((> (first p1) (first p2)) (return nil))
        (t (setf p1 (rest p1) p2 (rest p2)))))))

(defun %same-scaffold-nodes-p (nodes)
  "T iff every node is a SLICE-NODE of the first node's document."
  (and (consp nodes)
       (slice-node-p (first nodes))
       (let ((doc (sn-document (first nodes))))
         (every (lambda (n) (and (slice-node-p n) (eq (sn-document n) doc)))
                (rest nodes)))))

(defun %sort-slice-nodes (nodes)
  "NODES — all slice-nodes of one document — in document order without
   duplicates. Already-ascending input is copied in one pass."
  (if (loop for (a b) on nodes
            always (or (null b) (< (sn-index a) (sn-index b))))
      (copy-list nodes)
      (let ((sorted (sort (copy-list nodes) #'< :key #'sn-index))
            (out '()))
        (dolist (n sorted (nreverse out))
          (unless (and out (= (sn-index (car out)) (sn-index n)))
            (push n out))))))

(defun merge-slice-node-sequences (a b)
  "A and B — each slice-nodes of one document, each in document order
   — merged into one document-order sequence without duplicates.
   Linear, no hash table. Returns NIL (a second value) when the inputs
   are not both such sequences, so the caller can fall back."
  (flet ((ascending-p (l)
           (loop for (x y) on l always (or (null y) (< (sn-index x) (sn-index y))))))
    ;; VERIFIED ascending, not assumed: a path result is in document
    ;; order, but a variable may hold `reverse(//x)`.
    (if (and (or (null a) (and (%same-scaffold-nodes-p a) (ascending-p a)))
             (or (null b) (and (%same-scaffold-nodes-p b) (ascending-p b)))
             (or (null a) (null b)
                 (eq (sn-document (first a)) (sn-document (first b)))))
      (let ((out '()))
        (loop while (and a b)
              do (let ((ia (sn-index (first a))) (ib (sn-index (first b))))
                   (cond ((< ia ib) (push (pop a) out))
                         ((> ia ib) (push (pop b) out))
                         (t (push (pop a) out) (pop b)))))
        (values (nreconc out (or a b)) t))
      (values nil nil))))

(defun %order-keyed-sort (nodes)
  "NODES sorted on NODE-ORDER-KEY with duplicates removed — or NIL when a
   node has no key or the nodes span more than one root, so the caller
   falls back to the walk."
  (let ((root nil) (pairs '()))
    (dolist (n nodes)
      (multiple-value-bind (r k) (node-order-key n)
        (unless (and r (or (null root) (eq r root)))
          (return-from %order-keyed-sort nil))
        (setf root r)
        (push (cons k n) pairs)))
    (let ((out '()))
      (dolist (p (sort pairs #'< :key #'car) (nreverse out))
        (unless (and out (eq (car out) (cdr p)))
          (push (cdr p) out))))))

(defun sort-into-document-order (nodes)
  "Return NODES sorted into document order, with duplicates removed.
   Non-destructive copy — the original list is not mutated.

   Duplicates: two references to the same node (via EQ) are collapsed
   to one. No normalisation across DOM vs STP representations — that
   would require a navigator-level identity concept we don't currently
   have across trees."
  (when (null (cdr nodes))
    ;; Zero or one node: already unique, already ordered. The hash
    ;; table and index lookup below cost more than the whole answer.
    (return-from sort-into-document-order (copy-list nodes)))
  ;; SCAFFOLD nodes of one document: document order IS the record
  ;; index (elements, attributes and text all number one array, in
  ;; order), so there is no numbering to build and no hash table to
  ;; dedup with — sort on the index and drop adjacent repeats; and the
  ;; commonest input, already ascending, costs one pass. Both the
  ;; index walk and the seen-table below were built for trees that
  ;; have no such index; measured 2026-08-18 on XT-Speedo musicxml
  ;; (`*|@*|comment()|processing-instruction()|text()` per element):
  ;; the union and the sort were 32% of the profile, most of it hash
  ;; tables.
  (let ((one-scaffold-p (%same-scaffold-nodes-p nodes)))
    (when one-scaffold-p
      (return-from sort-into-document-order (%sort-slice-nodes nodes))))
  ;; STREAMED nodes: the ordinal is the order (stream-source.lisp). The
  ;; index walk below would ask the root for its children, which a
  ;; stream refuses; these lists are short (an ancestor axis, a few
  ;; attributes), so a plain sort and dedup is the whole answer.
  (when (every #'stream-node-order-key nodes)
    (return-from sort-into-document-order
      (sort (remove-duplicates nodes :test #'eq) #'document-order-lessp)))
  ;; KEYED nodes of one tree (NODE-ORDER-KEY): the key IS the order — a
  ;; code DOM projected over its file answers from its spans, and the
  ;; index walk below would build every text and comment node of the file
  ;; to number them (2026-10-06).
  (let ((keyed (%order-keyed-sort nodes)))
    (when keyed
      (return-from sort-into-document-order keyed)))
  (let ((seen (make-hash-table :test 'eq))
        (unique '()))
    (dolist (n nodes)
      (unless (gethash n seen)
        (setf (gethash n seen) t)
        (push n unique)))
    (setf unique (nreverse unique))
    ;; INDEX THE DOCUMENT ONCE, then sort on integers.
    ;;
    ;; DOCUMENT-ORDER-LESSP calls NODE-DOCUMENT-PATH on BOTH operands,
    ;; and that walks to the root asking %NODE-SIBLING-INDEX at each
    ;; level — an O(siblings) scan. Sorting n nodes therefore cost
    ;; O(n^2 log n), and this is the step every `//x` runs: `//b`
    ;; desugars to descendant-or-self::node()/child::b, which is
    ;; multiple context nodes, which is what triggers the sort.
    ;; Measured, count(//b) on a flat document:
    ;;
    ;;   1,000  0.02 s      4,000  0.25 s
    ;;   2,000  0.06 s      8,000  0.99 s     4x per doubling
    ;;
    ;; while count(descendant::b) — ONE context node, no sort — stayed
    ;; at 0.00 s throughout. SaxonC-HE does the 20,000-element version
    ;; in 0.018 s against our 11 s, which is what prompted the look.
    ;;
    ;; One document-order walk assigns a sequential number to every
    ;; node; the comparator then compares two fixnums. Nodes with no
    ;; number — detached, or from a document we did not walk — fall
    ;; back to the path comparison, so nothing loses correctness.
    ;;
    ;; THAT WALK IS ITSELF O(document), AND THIS FUNCTION RUNS PER
    ;; STEP. Which made the fix above a quadratic of its own, one
    ;; level out. The identity template — `match="@*|node()"` with
    ;; xsl:copy, the most common shape in real XSLT — evaluates a step
    ;; per node, so an n-node document walked the whole document n
    ;; times. Measured with tools/benchmark-transform.lisp:
    ;;
    ;;    125 books    16.3 ms      1000 books   849.0 ms
    ;;    250 books    58.9 ms      2000 books  3399.8 ms
    ;;    500 books   227.6 ms      4x per doubling
    ;;
    ;; against a Swift port at 43.7 ms and SaxonC-HE under 10 ms for
    ;; the 2000-book case, both linear. A profile put
    ;; SORT-INTO-DOCUMENT-ORDER's WALK at 106% cumulative with the
    ;; hash-table growth beneath it — the index, not the comparison.
    ;;
    ;; So the index is CACHED, per root, for the dynamic extent of one
    ;; transform or one XPath evaluation (see *DOCUMENT-ORDER-INDEX*).
    ;; That extent is the safe one: neither mutates the tree it reads,
    ;; while between them a host is free to build and rearrange. A
    ;; cache with no extent would have to answer for that.
    (let ((order (document-order-index unique)))
      (sort unique
            (lambda (a b)
              ;; Two TREES first — the index numbers each root's walk on
              ;; its own, so two trees' numbers interleave by accident;
              ;; creation order is the stable answer (see
              ;; DOCUMENT-ORDER-LESSP; evaluate-002's `$b | $a').
              ;; A MOUNTED tree's mount comes with its creation order
              ;; (internal record of 2026-11-26, internal record of 2026-11-26).
              (multiple-value-bind (ca ma) (%node-creation-order a)
                (multiple-value-bind (cb mb) (%node-creation-order b)
                  (if (and ca cb (/= ca cb))
                      (if (or ma mb) (eq (%mounted-order a b) :less) (< ca cb))
                      (let ((ia (%order-number a order)) (ib (%order-number b order)))
                        (if (and ia ib)
                            (< ia ib)
                            (document-order-lessp a b)))))))))))

(defvar *document-order-index* nil
  "Cached document-order numbering, or NIL for no caching.

   Bound to a fresh EQ table by the callers that know their extent is
   read-only — XSLT's transform driver and the XPath evaluator's entry
   point. Unbound elsewhere, where the tree may be under construction
   and a remembered numbering would describe a document that no longer
   exists.

   Maps root node -> (hash node -> integer).")

(defvar *document-order-index-builds* 0
  "How many times an index has been BUILT rather than reused.

   A counter rather than a timer, because the property that matters is
   countable: the walk is O(document) and the fix is that it happens
   once per transform instead of once per step. A drift guard asserts
   on this; a timing test would assert on the machine.")

(defun %order-number (node order)
  "NODE's number in the document-order index ORDER — or, for a namespace
   node, its element's number plus a fraction below one: XDM 3.1 §2.4
   (document order) puts an element's namespace nodes immediately after
   it and before its attributes and children, and the index numbers each
   of those from the element's number + 1. The fraction orders the
   element's namespace nodes among themselves by their place in its
   (interned) axis. NIL when the node, or its element, is not indexed.
   Until 2026-10-06 a namespace node had no number and a union with
   attributes sorted them first (XSLT30TS position-4901)."
  (if (namespace-node-p node)
      (let* ((parent (namespace-node-parent node))
             (ip (and parent (gethash parent order))))
        (when ip
          (let* ((siblings (axis-namespace parent))
                 (j (position node siblings :test #'eq)))
            (and j (+ ip (/ (1+ j) (+ 1 (length siblings))))))))
      (gethash node order)))

(defun %walk-document-order (root order start)
  "Number ROOT's tree into ORDER in document order, from START + 1: each
   node, then its attributes, then its children. Returns the last number
   used, so a walk of several roots can continue where one ended."
  (let ((i start))
    (labels ((walk (n)
               (setf (gethash n order) (incf i))
               (dolist (a (ignore-errors (attributes n)))
                 (setf (gethash a order) (incf i)))
               (dolist (c (ignore-errors (child-nodes n)))
                 (walk c))))
      (ignore-errors (walk root)))
    i))

(defun %root-document-order (root nodes cache)
  "ROOT's own numbering: reused from CACHE when it covers NODES (the nodes
   of ROOT being sorted — REUSE IS VERIFIED, as DOCUMENT-ORDER-INDEX
   explains), else walked, and remembered when CACHE is bound."
  (let ((cached (and cache (gethash root cache))))
    (if (and cached (every (lambda (n) (%order-number n cached)) nodes))
        cached
        (let ((order (make-hash-table :test 'eq)))
          (incf *document-order-index-builds*)
          (%walk-document-order root order 0)
          (when cache (setf (gethash root cache) order))
          order))))

(defun %several-roots-order (roots root-of nodes cache)
  "The numbers of NODES, which lie in several ROOTS, under a CACHE: each
   root's own numbering (%ROOT-DOCUMENT-ORDER, cached), offset by the sizes
   of the roots before it in ROOTS — the very numbers one sequential walk
   of ROOTS gives, for the nodes being sorted only. ROOT-OF maps each node
   to its root. A namespace node is ranked from its element
   (%ORDER-NUMBER), so the element's number is what is entered for it.

   Until 2026-10-08 a sort over several documents rebuilt the numbering of
   EVERY one of them, cache or no cache: QT3 app/CatalogCheck Catalog001
   compares each `@ref' of every test set with `$environments/@name', a
   path over hundreds of documents, and each comparison walked all of them
   — 61 GB consed in 40 s, 95% of it this walk (gap report lead L12)."
  (let ((order (make-hash-table :test 'eq))
        (by-root (make-hash-table :test 'eq))
        (offset 0))
    (loop for n in nodes for r in root-of
          do (push n (gethash r by-root)))
    (dolist (r roots order)
      (let* ((mine (gethash r by-root))
             (numbering (%root-document-order r mine cache)))
        (dolist (n mine)
          (let ((key (if (namespace-node-p n) (namespace-node-parent n) n)))
            (when key
              (let ((k (gethash key numbering)))
                (when k (setf (gethash key order) (+ offset k)))))))
        (incf offset (hash-table-count numbering))))))

(defun document-order-index (nodes)
  "A numbering that covers NODES, built or reused.

   REUSE IS VERIFIED, not assumed: a cached index is accepted only if
   every node being sorted is already in it. A tree that has GROWN
   since the index was built therefore rebuilds rather than sorting
   the new nodes by a fallback path comparison that would disagree
   with the numbers around them. The check costs one lookup per node
   sorted, which this function is already doing.

   What it does not catch is a node MOVED within a tree that has not
   grown. That is why the cache has a dynamic extent rather than a
   lifetime: inside a transform or an evaluation nothing moves.

   The cache holds ONE numbering PER ROOT. Nodes of one root are numbered
   by that root's (%ROOT-DOCUMENT-ORDER); nodes of several are numbered
   from each root's cached numbering at once (%SEVERAL-ROOTS-ORDER), so a
   document is walked once per extent however many documents a sort
   spans. Without a cache, several roots are walked in one fresh pass."
  ;; A MOUNTED part (internal record of 2026-11-26) is numbered from its own document node: its
  ;; ROOT is the skeleton's, whose walk never enters it, and its order
  ;; against the skeleton is %MOUNTED-ORDER's. Asked only while some
  ;; document is mounted (internal record of 2026-11-26).
  (let* ((root-of (if (plusp *mounted-documents*)
                      (mapcar (lambda (node)
                                (if (%mount-of node)
                                    (piece-node-at (pn-document (%tree-member node)) 0)
                                    (root node)))
                              nodes)
                      (mapcar #'root nodes)))
         (roots (remove-duplicates root-of :test #'eq))
         (cache *document-order-index*))
    (cond ((null (cdr roots))
           (%root-document-order (first roots) nodes cache))
          (cache (%several-roots-order roots root-of nodes cache))
          (t (incf *document-order-index-builds*)
             (let ((order (make-hash-table :test 'eq))
                   (i 0))
               (dolist (r roots order)
                 (setf i (%walk-document-order r order i))))))))

;;; ===================================================================
;;; Node test matching
;;; ===================================================================

(defvar *kind-test-annotation-derives-from-p* nil
  "Function (node resolved-type) -> boolean, or NIL.

   RESOLVED-TYPE is a (:qname-uri uri local) pair — the TYPE half of
   element(Name,Type) / attribute(Name,Type), pre-resolved at pattern-
   compile time (see COMPILE-NODE-TEST). Answers whether NODE's schema
   type-annotation equals or validly derives from it.

   The derivation walk (the XS built-in keyword hierarchy via
   XT:XPATH-SUBTYPE-P, and eventually a user-schema base-chain walk)
   lives in the eval layer, above this one — this hook is how it
   reaches pattern matching, installed by eval.lisp at load time,
   mirroring *ANNOTATION-VALUE-PARSER*'s bridge for the same reason.

   NIL means no schema-aware evaluator has loaded yet: a typed kind
   test then falls back to matching by name/kind alone, exactly as it
   did before typed kind tests were wired into pattern matching (arc
   4 of the schema-aware conformance work) — permissive, not a
   regression for callers that never see a TYPE argument.")

(defvar *substitution-group-heads-fn* nil
  "Function (uri local) -> list of \"uri|local\" TRANSITIVE
   substitution-group head keys for the element Q{URI}LOCAL, given the
   CURRENTLY IN-SCOPE schema vocabularies — or NIL if no schema-aware
   evaluator has loaded yet (schema-element(N)/schema-attribute(N)
   patterns then match only nodes literally named N, the pre-arc-8
   behaviour). Same bridge idiom as *KIND-TEST-ANNOTATION-DERIVES-
   FROM-P* just above, for the same reason: this file (src/dom) loads
   before src/xsd and src/eval, which own the vocabulary registry and
   the in-scope-vocabularies dynamic variable respectively, so neither
   symbol can be referenced here at read time. Installed by EVAL.LISP.

   \"URI|LOCAL\" STRING KEYS, not (uri . local) conses — matching
   SUBST-GROUP-HEADS-OF's own return shape (src/xsd/substitution-
   groups.lisp) exactly, so this hook's caller never has to know or
   convert between the two representations a member/head pair could
   otherwise be spelled in.")

(defvar *schema-declaration-type-fn* nil
  "Function (KIND uri local) -> (type-uri . type-local), or NIL.

   The schema type DECLARED for the global element (KIND :ELEMENT) or
   attribute (KIND :ATTRIBUTE) declaration Q{uri}local among the
   in-scope schema components — the ET of the second condition of
   XPath 3.1 §2.5.5.4 Schema Element Test, `derives-from( AT, ET ) is
   true, where AT is the type annotation of the candidate node and ET is
   the schema type declared in the schema element declaration named N',
   and of XPath 3.1 §2.5.5.6 Schema Attribute Test, `… ET is the schema
   type declared for attribute AttributeName in the in-scope attribute
   declarations'. NIL when no such declaration is in scope.

   Installed by eval.lisp, which owns *IN-SCOPE-SCHEMA-VOCABULARIES*
   and the XSD registry this layer cannot see — the same bridge shape
   as *SUBSTITUTION-GROUP-HEADS-FN* beside it, read on every call so
   each evaluation scope answers from its own schemas. NIL (no
   schema-aware evaluator loaded) leaves schema-element(N) /
   schema-attribute(N) matching by name and validated-ness alone, as
   they did before 2026-09-06.")

(defun %schema-kind-test-name-matches-p (node name &optional kind default-ns)
  "schema-element(NAME) / schema-attribute(NAME) pattern matching —
   NAME (the same possibly-prefixed name-form %KIND-TEST-NAME-MATCHES-P
   already resolves) either names NODE directly, or names a
   TRANSITIVE substitution-group HEAD of NODE (schema-aware arc 8;
   until this function every such pattern matched only a literal name,
   which SCHEMA-KIND-TEST-MATCHES-P's own docstring at the eval-layer
   sibling door names as a recorded v2 approximation — this closes it
   at BOTH doors, from the ONE index in src/xsd, not independently).

   Direct match short-circuits before the hook is even consulted, so a
   pattern still matches by name when no schema-aware evaluator (and
   therefore no hook) is loaded — NAME's own resolution, prefix
   binding included, is unconditional and unchanged. KIND and
   DEFAULT-NS decide the namespace of an UNPREFIXED name, for the
   direct match and the head lookup alike."
  (or (%kind-test-name-matches-p node name kind default-ns)
      (and *substitution-group-heads-fn*
           (let ((target (%kind-test-target-name name kind default-ns)))
             (and target
                  (member (format nil "~a|~a" (or (car target) "") (cdr target))
                          (funcall *substitution-group-heads-fn*
                                   (or (namespace-uri node) "")
                                   (local-name node))
                          :test #'string=))))))

(defun %anonymous-same-declaration-p (at et)
  "Are annotation AT and declared type ET, both (uri . local), the SAME
   anonymous type — one that XSD gives no name and this engine names
   `__anon-<element>' (`__anon-<element>-<n>' on a collision)? An
   anonymous type's identity is its declaration, and an in-memory
   schema walked twice into one namespace (a test that validates a
   source against an inline schema and then imports the same text
   from the stylesheet) mints the `-<n>' form the second time: the
   annotation says `__anon-root', the declaration `__anon-root-2', and
   they are one <xs:element name=\"root\"><xs:complexType>. Equal
   namespace and equal stem (the name less a trailing `-<digits>') is
   read as identity; a NAMED type never enters here (gap 95's
   `schema-element(s:root)', 2026-09-06). Files walked from disk carry
   a base URI and do not reach this case (see canonicalisation's
   %EXISTING-ANONYMOUS-TYPE-NAME)."
  (flet ((stem (local)
           (let ((dash (position #\- local :from-end t)))
             (if (and dash (< (1+ dash) (length local))
                      (every #'digit-char-p (subseq local (1+ dash))))
                 (subseq local 0 dash)
                 local)))
         (anonymous-p (local)
           (and (stringp local) (>= (length local) 7)
                (string= "__anon-" local :end2 7))))
    (and (consp at) (consp et)
         (anonymous-p (cdr at)) (anonymous-p (cdr et))
         (equal (or (car at) "") (or (car et) ""))
         (string= (stem (cdr at)) (stem (cdr et))))))

(defun schema-declared-type-ok-p (node kind name &optional default-ns)
  "XPath 3.1 §2.5.5.4 Schema Element Test and XPath 3.1 §2.5.5.6 Schema
   Attribute Test, the condition beyond the name: `derives-from( AT, ET )
   is true, where AT is the type annotation of the candidate node and ET is
   the schema type declared in the schema element declaration named N'
   (the attribute sentence reads `declared for attribute AttributeName in
   the in-scope attribute declarations'). ET comes from
   *SCHEMA-DECLARATION-TYPE-FN* for the TEST's name — the
   declaration named, not the node's own — and the derivation walk is
   *KIND-TEST-ANNOTATION-DERIVES-FROM-P*'s, the one element(*, T)
   already uses. Either hook absent, no fixed target name, or no
   declaration found: T, so the name-and-validated match the two doors
   made before 2026-09-06 stands wherever the schema cannot answer.

   Measured on XSLT30TS match-210/211/212: `schema-attribute(my:toks)'
   — a global xs:string declaration — matched a LOCALLY declared
   my:toks of type xs:NMTOKENS, and `schema-attribute(my:nationality)'
   (xs:string) an xs:double one; neither derives from the declared
   type, and the catalogue routes both to the attribute(*) fallback.
   Shared by the pattern door here and eval.lisp's
   SCHEMA-KIND-TEST-MATCHES-P, so the two cannot drift."
  (let ((target (%kind-test-target-name name kind default-ns)))
    (or (null target)
        (null *schema-declaration-type-fn*)
        (null *kind-test-annotation-derives-from-p*)
        (let ((et (funcall *schema-declaration-type-fn* kind
                           (or (car target) "") (cdr target))))
          (or (null et)
              (and (funcall *kind-test-annotation-derives-from-p* node
                            (list :qname-uri (or (car et) "") (cdr et)))
                   t)
              (%anonymous-same-declaration-p (type-annotation node) et))))))

(defun %schema-kind-test-matches-p (node kind unvalidated-local name
                                    &optional default-ns)
  "schema-element(NAME) / schema-attribute(NAME) in a PATTERN: NODE is
   of KIND, was validated (its annotation is not the XDM default
   UNVALIDATED-LOCAL), and NAME names it or a substitution-group head
   of it. One body for both arms, and out of NODE-TEST-MATCHES-P, whose
   complexity is ratcheted. DEFAULT-NS is the pattern's resolved
   default element/type namespace, the namespace an unprefixed NAME is
   in for an element (XPath 3.1 §2.5.5.4 Schema Element Test: `The
   ElementName of a SchemaElementTest has its prefixes expanded to a
   namespace URI by means of the statically known namespaces, or if
   unprefixed, the default element/type namespace')."
  (and (eq (node-type node) kind)
       (%validated-annotation-p node unvalidated-local)
       (%schema-kind-test-name-matches-p node name kind default-ns)
       (schema-declared-type-ok-p node kind name default-ns)))

(defun %document-node-test-matches-p (node inner &optional default-ns)
  "document-node() / document-node(INNER) in a PATTERN —
   XPath 3.1 §2.5.5.2 Matching an ItemType and an Item: with INNER, the
   document's children are exactly one
   element node satisfying INNER, `optionally accompanied by one or
   more comment and processing instruction nodes' — not text.
   DEFAULT-NS is the pattern's resolved default element/type namespace,
   handed on to INNER's own name resolution."
  (and (eq (node-type node) :document)
       (or (null inner)
           (let* ((children (child-nodes node))
                  (elements (remove-if-not
                             (lambda (c) (eq (node-type c) :element))
                             children)))
             (and (= 1 (length elements))
                  (notany (lambda (c) (eq (node-type c) :text)) children)
                  (node-test-matches-p (first elements) inner :child default-ns))))))

(defun %validated-annotation-p (node unvalidated-local)
  "Was NODE validated — does it carry a type annotation other than the
   XDM default UNVALIDATED-LOCAL (`untyped' for an element,
   `untypedAtomic' for an attribute)? The shared premise of the two
   schema-* pattern arms."
  (let ((ann (type-annotation node)))
    (and (consp ann)
         (not (and (equal (car ann) +xs-uri+)
                   (equal (cdr ann) unvalidated-local))))))

(defun %kind-test-element-namespace (default-ns)
  "The namespace an UNPREFIXED element name in a kind test is in, given the
   default element namespace DEFAULT-NS: DEFAULT-NS, except under XPath
   4.0's \"##any\", where it is NIL, any namespace:
   spec:xpath-40#id-element-test “Element Types”, `when the default namespace
   for elements and types has the special value ##any, an unprefixed name N
   is interpreted as a wildcard *:N' — the element name matching rule of
   spec:xpath-40#id-expanding-unprefixed-qnames “Expanding Lexical QNames”
   (internal record of 2026-12-04; X51b, 2026-10-19, read the declaration's `any other context
   ... no namespace' here)."
  (if (equal default-ns "##any") nil default-ns))

(defun kind-test-static-prefix-uri (prefix)
  "PREFIX, from a kind test's Name, resolved in the STATIC context only (no
   instance node to fall back to) — this door's refusal of an unbound one,
   UNRESOLVABLE-NAMESPACE-PREFIX. The kind-test name rule takes the
   resolver as an argument (internal record of 2026-11-19): steps and patterns pass this one,
   eval's `instance of' door its own, EVAL::KIND-TEST-NAME-PREFIX-URI
   (XPST0081)."
  (or (resolve-name-test-prefix prefix nil)
      (error 'unresolvable-namespace-prefix :prefix prefix)))

(defun %kind-test-target-name (name &optional kind default-ns
                                         (resolve #'kind-test-static-prefix-uri))
  "The (uri . local) a kind-test Name form NAMES, or NIL for `*`/
   absent or a form that names no one name (no fixed target to
   substitution-match against). Shares %KIND-TEST-NAME-MATCHES-P's own
   prefix resolution exactly — the same RESOLVE, the door's own refusal
   of an unbound prefix — so a name this function cannot resolve is one
   the direct-match arm could not have resolved either; nothing here
   relaxes that. An UNPREFIXED name takes the namespace KIND decides, as
   there: none for an attribute, DEFAULT-NS for an element, NIL (unknown)
   when neither is given. eval's door (EVAL::%KIND-TEST-NAME-FORM-TARGET)
   asks it with KIND absent and its own RESOLVE (internal record of 2026-11-19)."
  (flet ((unprefixed (local)
           (cons (case kind
                   (:attribute "")
                   (:element (%kind-test-element-namespace default-ns))
                   (t nil))
                 local)))
    (cond
      ((or (null name) (eq name '*)) nil)
      ((stringp name) (unprefixed name))
      ((and (consp name) (eq (car name) :qname) (second name))
       (cons (funcall resolve (second name)) (third name)))
      ((and (consp name) (eq (car name) :qname))
       (unprefixed (third name)))
      ((and (consp name) (eq (car name) :qname-uri))
       (cons (second name) (third name)))
      ((and (consp name) (stringp (first name))) (unprefixed (first name)))
      (t nil))))

(defun node-xsi-nil-p (node)
  "Does NODE carry an xsi:nil=\"true\"/\"1\" attribute?

   THE structural nilled test, defined once here and used by every
   caller that needs it — element(Name,Type) match patterns (which
   without the `?` suffix never match a nilled element however right
   its annotation, XDM 2.5.4.3), the same restriction on `instance
   of`, and fn:nilled. It answers only the STRUCTURAL half; whether
   the element was VALIDATED is a separate question its callers add
   when they need it (fn:nilled does, a kind test does not — an
   unvalidated element fails a typed kind test on the type argument
   already).

   Defined in the dom layer rather than beside any one caller because
   the alternative is what this file's ROOT comment describes: several
   hand-rolled walkers of the same intrinsic property, drifting.

   The VALUE test is the xs:boolean lexical space, because that is the
   attribute's declared type. It is whiteSpace=collapse, so
   `xsi:nil=\"  true \"` is a valid true and answered NIL until
   2026-08-27 (boolean-lexical census, docs/ebv-door-census.md). TRIM
   is exactly equivalent to collapse here: no valid xs:boolean lexical
   form contains internal whitespace, so collapsing an interior run
   and leaving it alone both land outside the space.

   The engine has ONE function for this space — XT:XSD-BOOLEAN-LEXICAL
   — and this site cannot call it: /dom does not depend on /types, and
   inverting that to share four string comparisons would be the wrong
   trade. *A canonical door serves only the layers at or above the one
   it lives in.* Recorded rather than papered over; if a third
   below-/types consumer appears, move the function down instead of
   copying it again."
  ;; Only an ELEMENT carries attributes, so the structural question
  ;; has a structural answer for every other kind: NIL, not a walk of
  ;; an attribute axis the node does not have. ANNOTATION-TYPED-VALUE
  ;; asks this on the way to ANY typed node's value, attributes
  ;; included; every backend's real attribute node happened to answer
  ;; ATTRIBUTES with NIL, and the synthesised DEFAULT-ATTRIBUTE-NODE
  ;; had no method at all — `[@name=$in/@use-attribute-sets]' over a
  ;; schema default="" atomized one and died in NAV:ATTRIBUTES
  ;; (XSLT30TS validation-0401, 2026-09-06).
  (and (eq (node-type node) :element)
       (some (lambda (a)
               (and (string= (local-name a) "nil")
                    (string= (or (namespace-uri a) "")
                             "http://www.w3.org/2001/XMLSchema-instance")
                    (member (string-trim '(#\Space #\Tab #\Newline #\Return)
                                         (string-value a))
                            '("true" "1") :test #'string=)))
             (attributes node))))

(defun %kind-test-type-ok-p (node type nillable-marker &optional (check-nilled-p t))
  "Does NODE satisfy the TYPE half of element(Name,Type[,?]) /
   attribute(Name,Type)? TYPE absent (element()/element(Name), no
   comma-Type at all) matches unconditionally — the pre-existing
   behaviour, untouched. TYPE present requires: not nilled unless
   NILLABLE-MARKER is :NILLABLE (CHECK-NILLED-P lets ATTRIBUTE kind
   tests, which have no `?` production and no XSD nillable concept,
   skip this half entirely), and the derivation hook above, when one
   is installed, agreeing NODE's annotation derives from TYPE."
  (or (null type)
      (and (or (not check-nilled-p)
               (eq nillable-marker :nillable)
               (not (node-xsi-nil-p node)))
           (or (null *kind-test-annotation-derives-from-p*)
               (funcall *kind-test-annotation-derives-from-p* node type)))))

(defun %kind-test-unprefixed-name-matches-p (node local kind default-ns)
  "The unprefixed arm of %KIND-TEST-NAME-MATCHES-P: NODE is named LOCAL in
   the namespace KIND decides — none for an attribute, DEFAULT-NS for an
   element: EQ on NODE's stored NAME (NAMED-NODE-P's comparison,
   internal record of 2026-11-19). Neither known, any namespace: the local part of NAME alone
   (see the caller's docstring for the two sentences)."
  (let ((target (case kind
                  (:attribute "")
                  (:element (%kind-test-element-namespace default-ns))
                  (t nil)))
        (name (node-name-symbol node)))
    (if target
        (eq name (slice-name-test-symbol target local))
        (and name (string= (symbol-name name) local)))))

(defun %kind-test-prefixed-name-matches-p (node prefix local
                                           &optional (resolve #'kind-test-static-prefix-uri))
  "The prefixed arm of %KIND-TEST-NAME-MATCHES-P: PREFIX resolves in
   the STATIC context only (NODE deliberately not the anchor) through
   RESOLVE, the door's own refusal of an unbound prefix, then the expanded
   name must match — EQ on NODE's stored NAME (internal record of 2026-11-19). See the
   caller's docstring for why resolution comes first."
  (let ((uri (funcall resolve prefix)))
    (eq (node-name-symbol node) (slice-name-test-symbol uri local))))

(defun kind-test-name-40-matches-p (node name matches-p)
  "Does NODE's name satisfy NAME, one of the Name forms XPath 4.0 adds to
   an element() or attribute() test — a wildcard, or a union of NameTests?
   NIL for any other NAME. THE ONE OWNER of these forms (2026-10-12, T3):
   the two doors that match a kind test's name — %KIND-TEST-NAME-MATCHES-P
   here (steps, patterns) and EVAL::KIND-TEST-NAME-MATCHES-P (`instance
   of') — each hand it what they do not read themselves, with MATCHES-P,
   the door's own judgment of one name, for a union's members.

   spec:xpath-40#id-element-test “Element Types”: `If ET includes a NameTestUnion, then
   the name of the element node E matches one or more of the NameTests in
   the NameTestUnion. A name N matches a NameTest NT if one of the
   following conditions is true: NT is * · NT is *:local and the local
   part of N is local. · NT is prefix:* and the namespace URI of N matches
   the namespace URI bound to prefix in the static context. · NT is
   BracedURILiteral* and the namespace URI of N matches the namespace URI
   found in the BracedURILiteral. · NT is an EQName equal to N.' (XPath
   4.0 spec:xpath-40#id-attribute-test “Attribute Types” gives an attribute's name the same five.)
   The first and the last are the doors' own. A prefix is resolved in the
   STATIC context only and before anything is compared, as
   %KIND-TEST-PREFIXED-NAME-MATCHES-P resolves one, so that an unbound
   prefix is an error whatever node is asked."
  (when (consp name)
    (case (first name)
      (:name-union
       ;; every member is asked, so that a member's unbound prefix is
       ;; raised whichever member matches
       (let ((matched nil))
         (dolist (member (rest name) matched)
           (when (funcall matches-p node member) (setf matched t)))))
      (:namespace
       (let ((uri (resolve-name-test-prefix (second name) nil)))
         (unless uri
           (error 'unresolvable-namespace-prefix :prefix (second name)))
         (equal (or (namespace-uri node) "") uri)))
      (:namespace-uri (equal (or (namespace-uri node) "") (second name)))
      (:wildcard-local (string= (local-name node) (second name)))
      (t nil))))

(defun %kind-test-name-matches-p (node name &optional kind default-ns
                                             (resolve #'kind-test-static-prefix-uri))
  "Does NODE's name satisfy the Name argument of an element(Name[,Type])
   / attribute(Name[,Type]) / schema-element(Name) / schema-attribute
   (Name) kind test? NAME is the parser's raw, un-namespace-resolved
   name form: `*` (no name constraint at all — element(*,T) etc.),
   (:qname prefix local) / (:qname-uri uri local) for a prefixed name,
   or — the shape a bare NCName actually takes here, cl-yacc's default
   action for a single-terminal production with no explicit lambda
   (grammar.lisp's `element-name`/`attrib-name` `(:ncname)`
   alternative) — a ONE-ELEMENT LIST wrapping the plain string, e.g.
   `(\"one\")` for `element(one, ...)`. Handling only the :qname forms
   and treating anything else as already-a-string (an earlier version
   of this function) matched `(string= \"one\" NIL)` — `(third
   '(\"one\"))` is out of bounds, and CL's STRING= happily
   string-designator-coerces NIL to \"NIL\" — silently false for every
   unprefixed element(Name) test. Found via next-match-021/023/025/026:
   with the name check finally wired up (the earlier bug this function
   itself replaced), THIS bug meant it still never actually matched
   anything, so `element(one, xs:untyped)` dropped out of the dispatch
   table entirely instead of competing correctly against the union's
   other alternative.

   A PREFIXED or URI-QUALIFIED Name compares the EXPANDED QName --
   namespace INCLUDED (XPath 3.1 §2.5.5.3 Element Test,
   XPath 3.1 §2.5.5.5 Attribute Test). Until 2026-08-27 this
   compared LOCAL NAME ONLY and said so, on the grounds that \"nothing
   currently exercises it\". Measured, three things did:

     element(j:e)       vs <e/>    MATCHED  (want XPST0081)
     element(j:e)       vs <zzz/>  NIL      (want XPST0081 -- a static
                                             error must not depend on
                                             which node the walk met)
     element(Q{urn:x}e) vs <e/>    MATCHED  (want no match; NO PREFIX
                                             is involved, so this was
                                             never an unbound-prefix
                                             bug -- the namespace was
                                             ignored outright)

   Resolution is STATIC-ONLY and happens BEFORE the local-name
   comparison, for the two reasons KIND-TEST-NAME-PREFIX-URI gives at
   the sibling door in eval.lisp: RESOLVE-NAME-TEST-PREFIX falls back to
   the bindings in scope AT THE INSTANCE NODE when handed one, so NODE
   is deliberately NIL here; and an unbound prefix is an ERROR rather
   than the empty URI, because failing toward a match is the answer that
   cannot be told apart from a correct one.

   An UNPREFIXED Name is in a namespace the KIND decides.
   XPath 3.1 §2.5.5.5 Attribute Test: \"If unprefixed, the AttributeName
   is in no namespace, but an unprefixed TypeName is in the default
   element/type namespace\"; XPath 3.1 §2.5.5.3 Element Test puts an
   unprefixed ElementName in \"the default element/type namespace\" too.
   So KIND :ATTRIBUTE compares against NO namespace,
   KIND :ELEMENT against DEFAULT-NS — the value a pattern baked in at
   compile time (COMPILE-NODE-TEST's xpath-default-namespace, \"\" when
   none is declared) — and KIND absent, or an element test with no
   resolved default (bare XPath outside any stylesheet), keeps the
   local-name-only leniency NODE-TEST-MATCHES-P's own string arm keeps
   for the same case. Until 2026-09-06 every unprefixed Name was
   matched on local name alone, a KNOWN DEVIATION carried so that this
   door and eval.lisp's KIND-TEST-NAME-MATCHES-P gave the same answer;
   measured on XSLT30TS match-205/206/207, `attribute(specialPart,
   my:partNumberType)' matched the my:specialPart attribute beside the
   no-namespace one. Both doors now carry the one rule."
  (flet ((unprefixed-p (local)
           (%kind-test-unprefixed-name-matches-p node local kind default-ns)))
    (cond
      ((null name) t)
      ((eq name '*) t)
      ((stringp name) (unprefixed-p name))
      ((and (consp name) (eq (car name) :qname) (second name))
       ;; Resolve FIRST: `<zzz/>` must raise too, or the static error
       ;; would depend on which node the walk happened to reach.
       (%kind-test-prefixed-name-matches-p node (second name) (third name) resolve))
      ((and (consp name) (eq (car name) :qname))
       ;; (:qname NIL local) -- no prefix; the unprefixed rule above.
       (unprefixed-p (third name)))
      ((and (consp name) (eq (car name) :qname-uri))
       (eq (node-name-symbol node) (slice-name-test-symbol (second name) (third name))))
      ;; XPath 4.0's wildcards and unions of names: their one owner
      ((and (consp name)
            (member (first name) '(:name-union :namespace :namespace-uri :wildcard-local)))
       (kind-test-name-40-matches-p
        node name (lambda (n member) (%kind-test-name-matches-p n member kind default-ns resolve))))
      ((and (consp name) (stringp (first name))) (unprefixed-p (first name)))
      (t nil))))

(defgeneric cl-qualified-name-matches-p (node package-name symbol-name)
  (:documentation
   "Whether the element NODE is the symbol PACKAGE-NAME::SYMBOL-NAME (two
    NCNames, as written in the query) — the CL-qualified name test, read
    only in the code DOM's code-query door (PARSER:*CL-QUALIFIED-NAMES*).
    The node's model answers: the code DOM's method resolves both packages
    as the node's file reads them (src/code-dom/edit.lisp). Any other node
    is no symbol, so no match (internal record of 2026-11-18, decision of 2026-11-18; until then this was
    NODE-TEST-MATCHES-P's own STRING-EQUAL of @name and a substring of
    @package, in every door).")
  (:method (node package-name symbol-name)
    (declare (ignore node package-name symbol-name))
    nil))

(defun node-test-matches-p (node test axis
                            &optional (default-element-namespace
                                       *default-element-namespace*))
  "Test whether NODE matches the node-test TEST on the given AXIS.
   TEST is from the parser IR: a string (local name), '* (wildcard),
   :node (bare keyword from abbreviated steps), (:qname prefix local),
   (:namespace prefix), or (:kind-test ...).

   DEFAULT-ELEMENT-NAMESPACE defaults to the dynamic variable — the
   shape every OTHER caller wants, since it is bound by whatever
   compiled-expression scope is currently evaluating. Patterns are the
   one caller that resolves everything at COMPILE time and bakes it
   into a closure invoked later, outside any expression's dynamic
   extent — they pass an explicit value instead of relying on the
   var. Two mechanisms for the same fact, on purpose: see the
   dynamic variable's own docstring for which callers need which."
  (let ((principal-type (axis-principal-node-type axis)))
    (cond
      ;; Bare :node keyword (from abbreviated steps like //node()).
      ;;
      ;; `node()` on :child excludes attribute/namespace/document nodes
      ;; — the child axis never reaches them: attribute/namespace live
      ;; on their own axes, and a DOCUMENT node can never be anyone's
      ;; child at all (it is always the root, so nothing ever reaches
      ;; it via child::, including the pattern-matching question "is
      ;; this candidate reachable as a child of its parent" — the
      ;; document node has no parent to be a child OF). On
      ;; :attribute/:namespace it matches only that principal type.
      ;; Every OTHER axis (self, ancestor-or-self, descendant-or-self,
      ;; parent, ancestor...) keeps the original unconditional match:
      ;; those legitimately CAN carry an attribute/namespace/document
      ;; node (`@x/self::node()` must match `@x` itself; `self::node()`
      ;; at the very start of a transform must match the document
      ;; node), and — the reason :child is singled out rather than
      ;; deriving this generically — an XSLT match PATTERN's grammar
      ;; restricts a bare step to ONLY child:: or attribute:: axis, so
      ;; :child is the one axis where a node() pattern step can ever be
      ;; asked to judge one of these candidates without actually
      ;; walking child:: (which would never hand it one). Found via
      ;; node-1102 (attribute; :child excluding attribute/namespace)
      ;; and next-match-002 (document: an unprefixed, higher-priority
      ;; node() template was ALSO claiming the initial document-node
      ;; dispatch, which no XSLT stylesheet's plain node() pattern can
      ;; ever legitimately reach, producing a spurious extra wrapper
      ;; around the whole transform's output).
      ((eq test :node)
       (case axis
         ((:attribute :namespace) (eq (node-type node) principal-type))
         (:child (not (member (node-type node) '(:attribute :namespace :document))))
         (t t)))

      ;; Wildcard: matches any node of the principal type
      ((eq test '*)
       (eq (node-type node) principal-type))

      ;; String: an UNPREFIXED name — a NAME, never a namespace
      ;; wildcard. XPath/XQuery data model 5.1 / XPath 3.1 §3.3.1.1: in
      ;; an attribute node test it is NEVER affected by any default
      ;; namespace — the attribute in NO namespace, full stop; on every
      ;; other axis it is the element in the default element namespace.
      ;; (Until 2026-09-28 the element case matched local name in ANY
      ;; namespace when no default was stamped — superseded.)
      ;;
      ;; Without the second check, `@attr` matched `my:attr` in
      ;; `xmlns:my="…"` merely because both happen to share a local
      ;; name — found via the Swift/Saxon/CL three-way differential,
      ;; 2026-08-18 (xpath-default-namespace-06*: three same-named
      ;; attributes, two namespace-qualified, `@attr` matched all
      ;; three instead of only the unqualified one).
      ((stringp test)
       (if (not (eq principal-type :element))
           ;; Attributes AND namespace nodes: never affected by any
           ;; default, declared or not. XPath 3.1 §3.3.2.2: `An unprefixed
           ;; QName, when used as a name test on an axis whose principal
           ;; node kind is element, has the namespace URI of the default
           ;; element/type namespace in the expression context; otherwise,
           ;; it has no namespace URI.' The namespace axis took the element
           ;; arm until 2026-10-06, so under xpath-default-namespace
           ;; `namespace::xml' selected nothing (XSLT30TS axes-132).
           (named-node-p node (slice-name-test-symbol "" test) principal-type)
           ;; An element: the NAME in the default element namespace, ""
           ;; (no namespace) when none is declared — NIL included — so the
           ;; NAME arm below decides. Until 2026-09-28 NIL kept bare
           ;; XPath's leniency here (`(t t)': local name in ANY namespace);
           ;; an unprefixed name is a name, not a namespace wildcard
           ;; (symbol-identity-node-tests). The evaluator, the pattern
           ;; compiler and the streamed walker resolve before they get
           ;; here; this is the door for any other caller.
           (node-test-matches-p node (list :qname-uri (or default-element-namespace "") test)
                                axis default-element-namespace)))

      ;; QName: the expanded name. Resolved name tests — the prefix is
      ;; already a URI, so this is a comparison: EQ of the node's stored
      ;; NAME on the name's symbol, NAMED-NODE-P, the one name matcher
      ;; (internal record of 2026-11-19; it compared LOCAL-NAME and NAMESPACE-URI strings
      ;; until then). The evaluator's axis step and the XSLT pattern
      ;; compiler resolve the symbol once a step and ask NAMED-NODE-P
      ;; themselves; this is the door for every other caller.
      ((and (consp test) (eq (car test) :qname-uri))
       (named-node-p node (slice-name-test-symbol (second test) (third test))
                     principal-type))

      ;; ns:* — every node of the principal type in one namespace.
      ((and (consp test) (eq (car test) :namespace-uri))
       (and (eq (node-type node) principal-type)
            (string= (namespace-uri node) (second test))))

      ;; Unresolved forms: resolve against this node and retry.
      ;;
      ;; The prefix used to be dropped on the floor with a TODO, which
      ;; made `xlink:href` match an `href` in ANY namespace — or none.
      ;; That is not a near miss: it is the difference between two
      ;; distinct names, and it failed silently toward matching too
      ;; much. An unbound prefix is XPST0081, not a licence to compare
      ;; local names.
      ;;
      ;; Resolution comes BEFORE the principal-type check on purpose.
      ;; Checking the kind first would mean `//foo:bar` over a document
      ;; containing no elements at all reported nothing rather than the
      ;; unbound prefix — the error would depend on the instance, which
      ;; is exactly what a static error must not do.
      ((and (consp test) (member (car test) '(:qname :namespace)))
       (multiple-value-bind (resolved unresolved) (resolve-node-test test node)
         (when unresolved
           (error 'unresolvable-namespace-prefix :prefix unresolved))
         (node-test-matches-p node resolved axis default-element-namespace)))

      ;; Wildcard-namespace local match: *:local — any namespace,
      ;; specific local name. Dual of :namespace above; added for
      ;; patterns like `@*:a` and `f//@*:a` that don't care about
      ;; which namespace the attribute lives in.
      ((and (consp test) (eq (car test) :wildcard-local))
       (and (eq (node-type node) principal-type)
            (string= (local-name node) (second test))))

      ;; CL package::symbol — the code DOM's CL-qualified name test, read
      ;; in code-query's door alone (PARSER:*CL-QUALIFIED-NAMES*); the
      ;; node's model resolves it (CL-QUALIFIED-NAME-MATCHES-P, internal record of 2026-11-18)
      ((and (consp test) (eq (car test) :cl-qualified))
       (and (eq (node-type node) principal-type)
            (cl-qualified-name-matches-p node (second test) (third test))))

      ;; Kind tests
      ((and (consp test) (eq (car test) :kind-test))
       (let ((kind (second test)))
         (ecase kind
           ;; Same axis restriction as the bare :NODE keyword above —
           ;; :child excludes attribute/namespace/document, every
           ;; other axis keeps the unconditional match. This is the
           ;; form the XPath/pattern parser actually produces for
           ;; `node()`; the bare :NODE keyword above is the
           ;; abbreviated-step spelling.
           ;; …and XPath 4.0's `xnode()' (PARSER:XNODE-TYPE), as a step's
           ;; node test: spec:xpath-40#node-tests “Node Tests”, `xnode()
           ;; matches any XNode', and every node navigated here is one, so
           ;; it selects what node() selects (internal record of 2026-11-12 S2)
           ((:node :xnode)
            (case axis
              ((:attribute :namespace) (eq (node-type node) principal-type))
              (:child (not (member (node-type node) '(:attribute :namespace :document))))
              (t t)))
           (:text (eq (node-type node) :text))
           (:comment (eq (node-type node) :comment))
           (:processing-instruction
            (and (eq (node-type node) :processing-instruction)
                 (or (null (third test))
                     (string= (local-name node) (third test)))))
           ;; element(Name[,Type]) / attribute(Name[,Type]) — Name was
           ;; never checked at all: `element(one, xs:untyped)` matched
           ;; ANY element, indistinguishable from bare `element()`.
           ;; Found via next-match-021/023-026: once EXPAND-UNION-
           ;; TEMPLATE and KIND-TEST-PRIORITY (patterns.lisp) gave
           ;; element(Name,Type) its correct, HIGHER-than-bare-QName
           ;; priority, this bug meant it started outranking and
           ;; wrongly winning against sibling elements with a
           ;; DIFFERENT name entirely — a latent defect the old flat
           ;; -0.5-for-everything priority had accidentally been
           ;; masking. TYPE (slot 4, pre-resolved at compile time —
           ;; see COMPILE-NODE-TEST) is now checked too, via the
           ;; %KIND-TEST-TYPE-OK-P / *KIND-TEST-ANNOTATION-DERIVES-
           ;; FROM-P* hook (schema-aware arc 4; validation-2001/2002
           ;; and the attr/match typed-pattern mass).
           ;; The Name's KIND and the resolved default namespace go
           ;; down with it: an unprefixed AttributeName is in NO
           ;; namespace, an unprefixed ElementName in the default
           ;; element/type namespace (XPath 3.1 §2.5.5.3 Element Test,
           ;; XPath 3.1 §2.5.5.5 @element-type-namespace Attribute Test; see
           ;; %KIND-TEST-NAME-MATCHES-P, 2026-09-06).
           (:element (and (eq (node-type node) :element)
                          (or (null (third test))
                              (%kind-test-name-matches-p node (third test)
                                                         :element default-element-namespace))
                          (%kind-test-type-ok-p node (fourth test) (fifth test))))
           (:attribute (and (eq (node-type node) :attribute)
                            (or (null (third test))
                                (%kind-test-name-matches-p node (third test)
                                                           :attribute default-element-namespace))
                            (%kind-test-type-ok-p node (fourth test) (fifth test) nil)))
           ;; schema-element(Name) / schema-attribute(Name) were
           ;; entirely missing from this ECASE — any pattern using one
           ;; signalled an ECASE error rather than being refused or
           ;; matched. Name is mandatory in the grammar for both (no
           ;; `*` form), so no null-name guard is needed here.
           ;;
           ;; ONE refinement past the original wiring (schema-aware arc
           ;; 8): substitution-group members now match their head's
           ;; test (%SCHEMA-KIND-TEST-NAME-MATCHES-P, above) — the
           ;; drift %SCHEMA-KIND-TEST-MATCHES-P's OWN docstring
           ;; (eval.lisp) names as a v2 approximation, now closed at
           ;; both doors from the one index in src/xsd.
           ;;
           ;; A SECOND refinement — an unvalidated node should not
           ;; match, matching that eval.lisp sibling door's stricter
           ;; check — was TRIED and REVERTED, falsified against the
           ;; corpus rather than assumed correct: it cost 20 passing
           ;; match/import-schema cases (match-154/155/156/158/170/
           ;; 181/191/193/204/223/225/227/228/229/230/285, import-
           ;; schema-069/148/149/150 — measured 2026-09), every one an
           ;; explicitly-constructed, per-its-own-description "typed"
           ;; node (validated RTFs, several via a local rather than
           ;; global variable, one citing Saxon bug 5732) whose
           ;; TYPE-ANNOTATION this check read as unvalidated though the
           ;; corpus's own assertion says otherwise — a construction-
           ;; path representation gap, not a pattern-matching one, and
           ;; a DIFFERENT question from substitution groups. Left an
           ;; open, NAMED residue rather than silently dropped: pattern
           ;; matching and instance-of can still disagree on whether an
           ;; UNVALIDATED node satisfies schema-element(N) — this file
           ;; matches by name+kind alone, exactly as before arc 8.
           ;; schema-element(N) / schema-attribute(N): the node must
           ;; have been VALIDATED — an unvalidated node has no
           ;; declaration to be tested against, whatever its name
           ;; (XPath 3.1 §2.5.5.4 Schema Element Test, XPath 3.1 §2.5.5.6
           ;; Schema Attribute Test). The expression side (eval.lisp's
           ;; SCHEMA-KIND-TEST-MATCHES-P) has always required it; the
           ;; pattern side matched a stripped copy by name alone
           ;; (2026-09-04).
           (:schema-element
            (%schema-kind-test-matches-p node :element "untyped" (third test)
                                         default-element-namespace))
           (:schema-attribute
            (%schema-kind-test-matches-p node :attribute "untypedAtomic" (third test)
                                         default-element-namespace))
           (:namespace-node (eq (node-type node) :namespace))
           ;; document-node(T) — XPath 3.1 §2.5.5.2 @document-node-test (Matching
           ;; an ItemType and an Item): matches a document
           ;; node whose children are EXACTLY ONE element node (plus
           ;; comments and PIs) that satisfies T. The expression side
           ;; (CHECK-ITEM-TYPE) has said so since its review probe; this
           ;; PATTERN arm compared the node kind alone, so a two-root
           ;; temporary tree matched document-node(schema-element(x))
           ;; (XSLT30TS import-schema-055, 2026-09-04).
           (:document-node
            (%document-node-test-matches-p node (third test)
                                           default-element-namespace))
           (:item t))))

      (t nil))))

(defun axis-principal-node-type (axis)
  "Return the principal node type for an axis."
  (case axis
    (:attribute :attribute)
    (:namespace :namespace)
    (t :element)))

;;; ===================================================================
;;; Parsing XML to DOM
;;; ===================================================================

(defun parse-xml (source &key location)
   "Parse XML string, octet vector, or pathname to a scaffold document.

   Uses the zero-copy slice scaffold: one-pass scan over the source
   octets, with entity/entity-reference decoding into a side buffer.
   Namespaces are resolved at scan; the DTD's internal subset is read.

   LOCATION, for a string or octet SOURCE, names the file the content
   stands for — ONLY so the DTD's external identifiers (an external
   entity's SYSTEM literal) have something to resolve against. It does
   not give the document a base URI.

   Line-end normalisation is handled by the scanner itself (XML 1.0 §2.11).
   UTF-16 input is refused explicitly; UTF-8 BOM is skipped.

   The HOST's door: an external identifier the trust refuses
   (*TRUST-EXTERNAL*, NIL unless the caller grants it) reaches a caller
   no engine door stands in front of as err:FODC0016, an ERROR
   (CALL-WITH-REFUSAL-AS-ERROR; internal record of 2026-11-22, decision of 2026-11-21)."
   (call-with-refusal-as-error "dom:parse-xml"
                               (lambda () (scaffold-parse source :location location))))

(defun normalize-line-ends (string)
  "XML 1.0 §2.11 over raw input text: CRLF → LF, lone CR → LF. Returns
   STRING itself when it carries no CR, so the common case costs one
   scan and no allocation."
  (let ((cr (position #\Return string)))
    (if (null cr)
        string
        (let ((out (make-array (length string) :element-type 'character
                                               :fill-pointer 0)))
          (loop with n = (length string)
                for i from 0 below n
                for c = (char string i)
                do (cond ((char= c #\Return)
                          (vector-push #\Newline out)
                          (when (and (< (1+ i) n)
                                     (char= (char string (1+ i)) #\Newline))
                            (incf i)))
                         (t (vector-push c out))))
          (coerce out 'simple-string)))))

;;; ===================================================================
;;; The optional backends, when they are NOT loaded
;;; ===================================================================
;;;
;;; The three host-tree backends — dom-stp, dom-fxml, dom-cxml — are
;;; OPTIONAL by design: this system depends on none of them and
;;; tools/dependency-guard.lisp asserts that it never will. A consumer
;;; that reads trees from one library loads that one backend itself.
;;;
;;; WHAT THIS SECTION IS FOR. Optionality has a failure mode, and it is
;;; quiet. A caller's image can hold the cxml-stp LIBRARY without its
;;; backend (until 2026-10-02 /impl reached it through /xquery; today
;;; anything that loads cxml-stp itself), so `cxml-stp:make-builder`
;;; reads and parses perfectly well in an image with no STP backend;
;;; nothing complains until the first navigator
;;; generic reaches an stp: node, and what it says then is
;;; NO-APPLICABLE-METHOD on a printed tree — an error about CLOS
;;; dispatch, naming neither the cause nor the fix. Measured
;;; 2026-08-23: tools/benchmark-transform.lisp had been dead for an
;;; unknown stretch on exactly this, dying inside COMPILE-STYLESHEET
;;; before a single timing printed, and tools/navigator-conformance.lisp
;;; was worse — it caught the condition per case and reported 0 pass /
;;; 28 fail, which reads like an engine regression rather than a
;;; missing system.
;;;
;;; So the nine navigator generics with no T method answer the question
;;; themselves. This can only ever change an ERROR MESSAGE: a T method
;;; is reached only when no other method applies, which today is
;;; precisely the case that signals. Generics that already carry a
;;; deliberate T default (node-p, name, type-annotation, base-uri,
;;; typed-value-of, in-scope-namespace-bindings,
;;; namespace-uri-for-prefix) are left alone.
;;;
;;; The condition is a TYPE-ERROR subtype on purpose. src/eval/eval.lisp
;;; converts `(or type-error sb-pcl::no-applicable-method-error)` into
;;; XPTY0004 at two sites (with-xpath-arith-error, xpath-value-compare);
;;; inheriting from type-error keeps both behaving exactly as before.
;;;
;;; Detection is by PACKAGE NAME, never by class — naming cxml-stp:node
;;; here would create the very dependency the backends exist to avoid.

(defparameter +optional-navigator-backends+
  '(("CXML-STP" . "cl-xml-vocabularies/dom-stp")
    ("FXML.DOM" . "cl-xml-vocabularies/dom-fxml")
    ("RUNE-DOM" . "cl-xml-vocabularies/dom-fxml")
    ("DOM"      . "cl-xml-vocabularies/dom-cxml")
    ;; the fourth, cl-html5-parser's tree (dom-html5): a foreign node to
    ;; FOREIGN-NODE-P as the three are (internal record of 2026-11-19)
    ("HTML5-PARSER" . "cl-xml-vocabularies/dom-html5"))
  "(PACKAGE-NAME-PREFIX . SYSTEM) for the host-tree libraries whose
   navigator backend is optional.

   Matched as a PREFIX so that cxml-stp's internal classes (whose home
   package is CXML-STP-IMPL for some superclasses) resolve alongside
   the exported ones. Note the last entry is cxml's own `DOM` package,
   which is a different package from this one (CL-XML-VOCABULARIES/DOM)
   — the two-faced `DOM` nickname the project convention warns about.")

(defun missing-navigator-backend-for (object)
  "The ASDF system whose absence explains why OBJECT is not navigable,
   or NIL if OBJECT is not a host-tree node at all.

   Walks the class precedence list rather than just the class, because
   a backend library's leaf class can be homed in an internal package
   while its ancestors carry the public one."
  (loop for class in (ignore-errors
                      (host:class-precedence-list (class-of object)))
        for pkg = (let ((n (class-name class)))
                    (and n (symbol-package n) (package-name (symbol-package n))))
        thereis (and pkg
                     (cdr (find-if (lambda (entry)
                                     (let ((prefix (car entry)))
                                       (and (>= (length pkg) (length prefix))
                                            (string= prefix pkg :end2 (length prefix)))))
                                   +optional-navigator-backends+)))))

(define-condition navigator-backend-missing (type-error)
  ((operation :initarg :operation :reader navigator-backend-missing-operation)
   (system    :initarg :system    :reader navigator-backend-missing-system))
  (:documentation
   "A navigator generic was called on something it cannot navigate.

    When SYSTEM is non-NIL the datum IS a host-tree node and the only
    thing missing is its optional backend; when SYSTEM is NIL the datum
    is simply not a node.")
  (:report
   (lambda (c stream)
     (let ((system (navigator-backend-missing-system c))
           (class  (class-name (class-of (type-error-datum c)))))
       (if system
           (format stream
                   "~S: ~S is a host-tree node whose navigator backend is not ~
                    loaded.~2%  (asdf:load-system ~S)~2%~
                    The dom-stp / dom-fxml / dom-cxml backends are optional by ~
                    design — the engine core depends on none of them, and ~
                    loading the cxml-stp/fxml/cxml LIBRARY does not bring one. ~
                    A consumer that reads trees from that library loads its ~
                    backend itself, the way cl-xml-vocabularies/test declares ~
                    dom-stp."
                   (navigator-backend-missing-operation c) class system)
           (format stream
                   "~S: ~S is not a navigable node."
                   (navigator-backend-missing-operation c) class))))))

(defun signal-navigator-backend-missing (operation object)
  (error 'navigator-backend-missing
         :operation operation
         :datum object
         :expected-type 'node
         :system (missing-navigator-backend-for object)))

(macrolet
    ((define-backend-refusals (&rest names)
       `(progn
          ,@(mapcar (lambda (n)
                      `(defmethod ,n ((node t))
                         (signal-navigator-backend-missing ',n node)))
                    names))))
  (define-backend-refusals node-type local-name namespace-uri qualified-name
                           parent-node document-element child-nodes attributes
                           string-value))
