;;;; boolean.lisp — XPath boolean functions.

(in-package #:cl-xml-vocabularies/fn)

(defun effective-boolean-value (x)
  "Compute the XPath effective boolean value of X.

   Delegates to xt:xpath-effective-boolean-value for the bulk of the
   value-shape dispatch; that function consults `*ebv-extension*` for
   downstream-registered shapes (e.g. SPARQL rdf:literal).

   THE TYPED-VALUE UNWRAP MOVED INTO THE CORE on 2026-08-27
   (docs/ebv-door-census.md): while it lived only here, every caller
   of the core got a silently-true answer for a boxed
   xs:nonPositiveInteger(0). This function is no longer the only
   complete door — it is the ARRAY-AWARE one.

   The unwrap below is therefore redundant for the delegation and NOT
   redundant for the `(vectorp x)` arm, which must see the unwrapped
   value or a typed value wrapping an array would stop taking the
   length rule. Kept deliberately, not left behind."
  (setf x (xt:unwrap-boxed-atomic x))
  (cond
    ;; strings take the base path (same answer, explicit route —
    ;; string-safe, boundary lint 2026-08-07)
    ((stringp x) (xt:xpath-effective-boolean-value x))
    ;; ARRAYS ARE err:FORG0006, and the ruling is no longer queued.
    ;;
    ;; This arm used to answer `(> (length x) 0)` — a length rule — with
    ;; a comment saying the spec answer is FORG0006 but that "no QT3 test
    ;; currently distinguishes". BOTH HALVES WERE WRONG, and the second
    ;; is why the first survived: fn/boolean.xml boolean-010, -010b, -013
    ;; distinguish them exactly, and all three sat in
    ;; *qt3-known-expected-error-skips* — a declared skip, not an absent
    ;; test. `boolean-010b` is `fn:boolean([])`, whose whole point is
    ;; that an EMPTY ARRAY is ONE ITEM and so rule 6, not the empty
    ;; sequence: the length rule answered `false` and looked plausible.
    ;;
    ;; It is also what made this the only input in the 2026-08-30 census
    ;; where the doors DISAGREED WITH EACH OTHER — `array{}` answered
    ;; false here and true through `and`/`or`, which reach the /types
    ;; core and never saw this arm at all.
    ;;
    ;; Ordering is load-bearing: a CL string is a vector, so this must
    ;; stay after the (stringp x) arm above.
    ((vectorp x) (xt:ebv-type-error x))
    (t (xt:xpath-effective-boolean-value x))))

;;; --------------------------------------------------------------------
;;; Installing the /types EBV hooks.
;;;
;;; XPath 3.1 §2.4.3 rule 2 needs the NODE concept and the sequence rules
;;; need the range/lazy-seq CARRIERS; /types is a sibling of both /dom and
;;; /sequences and can see neither. This module depends on all three, so
;;; it is where the two hooks get installed — the same arrangement, for
;;; the same reason, as src/sparql/dispatch/ebv.lisp installing
;;; xt:*ebv-extension*.
;;; --------------------------------------------------------------------

(setf xt:*ebv-node-predicate*
      ;; A GNODE (2026-10-14): spec:xpath-40#id-ebv “Effective Boolean Value”,
      ;; "If its operand is a sequence whose first item is a GNode,
      ;; fn:boolean returns true" — an XNode or a JNode. NAV:GNODE-P asks
      ;; NODE-P first; a 3.1 run holds no JNode (src/dom/jnode.lisp).
      #'cl-xml-vocabularies/dom:gnode-p)

(defun ebv-sequence-view (x)
  "(values SEQUENCE-P FIRST MULTI-P) for the sequence carriers that are
   not CL lists. See xt:*ebv-sequence-view*.

   MULTI-P is deliberately \"is there a SECOND item\", never a count:
   EBV needs to distinguish one item from more than one, and counting a
   lazy sequence to answer that would force the whole thing."
  (cond
    ((seq:xpath-range-p x)
     (let ((start (seq:range-start x))
           (end   (seq:range-end x)))
       (if (> start end)
           (values t nil nil)                     ; empty range = empty sequence
           (values t start (> end start)))))
    ((seq:xpath-lazy-seq-p x)
     (if (seq:empty x)
         (values t nil nil)
         (values t (seq:head x) (not (seq:empty (seq:tail x))))))
    (t (values nil nil nil))))

(setf xt:*ebv-sequence-view* #'ebv-sequence-view)

(defun fn:|true| ()
  "fn:true() => xs:boolean"
  xt:xpath-true)

(defun fn:|false| ()
  "fn:false() => xs:boolean"
  xt:xpath-false)

(defun fn:|not| (x)
  "fn:not($arg as item()*) => xs:boolean
   Returns true if the effective boolean value of $arg is false."
  (xt:xpath-bool (not (effective-boolean-value x))))

(defun fn:|boolean| (x)
  "fn:boolean($arg as item()*) => xs:boolean
   Returns the effective boolean value of $arg."
  (xt:xpath-bool (effective-boolean-value x)))
