;;;; The HOST protocol — the whole of the kernel's dependence on XML.
;;;;
;;;; MEASURED 2026-09-08, before a line was extracted: the XSLT-side
;;;; COERCE-ITEM-BY-PLAN reached outside its own package for exactly
;;;; nine distinct operations —
;;;;
;;;;   xeval::  ATOMIZE, %UNTYPED-ATOMIC-P, CAST-VALUE,
;;;;            CAST-TO-SCHEMA-TYPE, WITH-CAST-LEXICAL-ERRORS,
;;;;            SCHEMA-TYPE-P, SCHEMA-TYPE-INSTANCE-OF-P
;;;;   nav:     NODE-P
;;;;   fn:      XPATH-FUNCTION-ITEM-P
;;;;
;;;; — against five from xt: (TYPED-VALUE-P, TV-VALUE, UNWRAP,
;;;; XPATH-TYPE-OF, XPATH-SUBTYPE-P), which are already XML-free:
;;;; CL-XML-VOCABULARIES/TYPES depends on atomic-types, typing-kernel,
;;;; datetime, xnum and reader, and on no DOM at all. So the kernel
;;;; USES xt: directly and takes the nine as a host, which is why this
;;;; struct is the size it is: it is a measurement, not a guess.
;;;;
;;;; Of the nine, only NODE-P and ATOMIZE are irreducibly about XML
;;;; DOCUMENTS. The other seven are about XSD types and lexical spaces
;;;; — a second host could supply them from anywhere that has a type
;;;; hierarchy and a lexical mapping, which is the claim this kernel
;;;; exists to make testable.
(in-package #:cl-xml-vocabularies/coercion-kernel)

(defstruct (coercion-host (:conc-name host-) (:copier nil))
  "The operations CONVERT-ITEM cannot perform for itself.

   Every slot holds a FUNCTION, and every one of them takes the
   caller's own TYPE designator as its last argument — an opaque token
   the kernel passes back untouched and never inspects. That is what
   lets ONE host be built at load time and shared by every conversion:
   the alternative, closing each host over the type string, would
   allocate a struct per item, and the 1M-item as= ratchet measures
   exactly that path.

   A host that answers NIL from NODE-P and identity from ATOMIZE, and
   that has no schema types, is a complete host for a world of bare
   atomic values — see tools/coercion-kernel-check.lisp, which builds
   exactly that and runs cold with no XML loaded."
  ;; The two genuinely XML-shaped operations.
  (node-p (lambda (v) (declare (ignore v)) nil) :type function)
  (atomize #'identity :type function)
  ;; Atomic-value predicates and casts — XSD, not XML.
  (untyped-atomic-p (lambda (v) (declare (ignore v)) nil) :type function)
  ;; CAST (lexical-string local-name type) is the CASTING one, and must
  ;; already carry the caller's lexical-error perception: a parser's raw
  ;; condition becomes FORG0001, a coded error passes through as itself.
  ;; The kernel does not wrap it, because what a lexical failure is
  ;; CALLED is the host's business, exactly as the refusal code is.
  (cast (lambda (s n ty) (declare (ignore n ty)) s) :type function)
  (cast-to-schema-type (lambda (s st ty) (declare (ignore st ty)) s) :type function)
  ;; PROMOTE (atomic-value local-name type) is F&O B.1 promotion, and is
  ;; DELIBERATELY a separate slot from CAST: promotion applies to a
  ;; value already known numeric (or xs:anyURI), so it cannot fail
  ;; lexically, and the XSLT door calls it without the lexical-error
  ;; wrapper. Folding the two would have changed what a condition
  ;; raised under promotion is called — invisible in the happy path.
  (promote (lambda (v n ty) (declare (ignore n ty)) v) :type function)
  (schema-type-p (lambda (x) (declare (ignore x)) nil) :type function)
  (schema-type-instance-of-p (lambda (v st) (declare (ignore v st)) nil) :type function)
  (function-item-p (lambda (v) (declare (ignore v)) nil) :type function)
  ;; RELABEL (atom identity local-name type) is spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”'s
  ;; relabeling: ATOM relabeled as an instance of the derived IDENTITY when
  ;; it is an instance of IDENTITY's primitive and its datum lies in
  ;; IDENTITY's value space, else NIL. The value space is the XSD layer's
  ;; facets, so the host answers it (2026-10-08, internal record of 2026-10-26 S6: until then
  ;; only the XQuery door relabeled, and an XSLT 4.0 as="xs:integer"
  ;; refused the xs:decimal 10.).
  (relabel (lambda (v id n ty) (declare (ignore v id n ty)) nil) :type function)
  ;; REFUSE (reason type) takes a keyword from *CONVERSION-REASONS* and
  ;; must not return. The kernel names the REASON; the door names the
  ;; CODE. This is the seam the 2026-08-30 Saxon census already found
  ;; at the XSLT level (*AS-CONVERSION-CODE*: one judgment, six codes)
  ;; pushed one level further down, so that the judgment does not know
  ;; it is being asked by XSLT at all.
  (refuse (lambda (reason ty) (error "coercion refused: ~a (~a)" reason ty))
   :type function))

(defparameter *conversion-reasons*
  '(:not-an-instance          ; the value is not an instance and cannot be converted
    :untyped-to-qname         ; XPath 3.1 §3.1.5.2: xs:untypedAtomic to xs:QName/xs:NOTATION
    :not-a-type)              ; the required item type names nothing at all
  "Every REASON the kernel passes to HOST-REFUSE. TOTAL: a refusal
   outside this set is a kernel bug, and the check suite asserts the
   set is exactly what CONVERT-ITEM can produce.")
