;;;; sibling-match.lisp — HORIZONTAL patterns: regular expressions over
;;;; a sibling sequence, run down the scaffold's next-siblings column.
;;;;
;;;; The design (memory: design_tree_pattern_algebra) is that a BNF
;;;; production is a horizontal regular expression over children while
;;;; an XPath path is a vertical one over ancestors — one algebra, two
;;;; orders. This file materialises the horizontal half.
;;;;
;;;; WHY IT IS NOT JUST SUGAR OVER XPATH. Bounded sibling patterns are
;;;; expressible in XPath, verbosely — `following-sibling::*[1][self::b]`
;;;; and worse as they nest. UNBOUNDED ones are not expressible as
;;;; PATTERNS at all: "one or more w:r then a w:br" can be computed
;;;; with recursion but cannot be written as an XSLT match pattern.
;;;; That gap is the reason this exists, and on WordprocessingML —
;;;; runs, breaks, numbering sequences — it is hit constantly.
;;;;
;;;; TWO PROPERTIES OF THE SUBSTRATE MAKE IT CHEAP, and both are why
;;;; this lives against the scaffold rather than the navigator:
;;;;
;;;;   * A sibling sequence is a walk down ONE i32 column
;;;;     (`next-siblings`), so the automaton runs over integers.
;;;;   * A name test is EQ on the interned symbol, compiled once from
;;;;     the pattern's (URI, local). That is the first consumer of the
;;;;     symbol column, and the reason it had to be GLOBAL identity
;;;;     rather than per-document ids: the pattern's `w:p` is authored
;;;;     somewhere other than the document it runs against.
;;;;
;;;; Wrappers are created only for records that end up in a match —
;;;; the discipline SLICE-MATCHING-CHILDREN already follows.

(in-package #:cl-xml-vocabularies/dom)

;;; ------------------------------------------------------------------
;;; Pattern syntax
;;;
;;;   (:name uri local)  an expanded name; uri "" means no namespace
;;;   (:local local)     any namespace, this local name
;;;   (:any)             any element
;;;   (:kind k)          :element :text :comment :processing-instruction
;;;   (:seq p ...)       concatenation
;;;   (:alt p ...)       choice
;;;   (:star p)          zero or more
;;;   (:plus p)          one or more
;;;   (:opt p)           zero or one
;;;
;;; `interleave` is deliberately absent. It is the one member of the
;;; horizontal algebra with no vertical analogue and the one that blows
;;; up automaton size; adding it is a decision, not an omission.

(defun %kind-code (k)
  (ecase k
    (:document 0) (:element 1) (:attribute 2)
    (:text 3) (:comment 4) (:processing-instruction 5)))

;;; ------------------------------------------------------------------
;;; The automaton

(defstruct (sibling-state (:conc-name ss-))
  (kind :accept)                        ; :split | :consume | :accept
  (matcher nil)
  (a -1 :type fixnum)
  (b -1 :type fixnum))

(defstruct (sibling-nfa (:conc-name nfa-))
  (states #() :type simple-vector)
  (start 0 :type fixnum)
  (accept 0 :type fixnum))

(defun %element-matcher (pattern)
  "A closure (doc index) -> boolean for a single-node pattern.

   For :NAME the symbol is interned ONCE here, through the same door
   the scanner uses, so the comparison in the inner loop is a pointer
   test. Note the side effect: naming a namespace never seen before
   creates and registers its package, exactly as parsing a document
   carrying it would."
  (ecase (car pattern)
    (:name (let ((symbol (intern (third pattern)
                                 (scaffold-namespace-package (second pattern)))))
             (lambda (doc index)
               (and (= +kind-element+ (aref (sd-kinds doc) index))
                    (eq symbol (svref (sd-name-symbols doc)
                                      (aref (sd-symbol-ids doc) index)))))))
    (:local (let ((local (second pattern)))
              (lambda (doc index)
                (and (= +kind-element+ (aref (sd-kinds doc) index))
                     (string= local
                              (svref (sd-name-strings doc)
                                     (aref (sd-local-ids doc) index)))))))
    (:any (lambda (doc index)
            (= +kind-element+ (aref (sd-kinds doc) index))))
    (:kind (let ((code (%kind-code (second pattern))))
             (lambda (doc index) (= code (aref (sd-kinds doc) index)))))))

(defun compile-sibling-pattern (pattern)
  "Compile PATTERN to a SIBLING-NFA by Thompson construction.

   Continuation style: each case is compiled with the state to go to on
   success, so the automaton is built BACKWARDS and needs no patch
   lists. The two loops are the only subtlety — :STAR must create its
   split before compiling the body, so the body can point back at it;
   :PLUS compiles the body first and loops the split back to it, so the
   body runs at least once."
  (let ((states (make-array 16 :adjustable t :fill-pointer 0)))
    (labels ((emit (state) (vector-push-extend state states)
               (1- (fill-pointer states)))
             (split (a b) (emit (make-sibling-state :kind :split :a a :b b)))
             (cp (pattern next)
               (ecase (car pattern)
                 (:seq (let ((n next))
                         (dolist (p (reverse (cdr pattern)) n)
                           (setf n (cp p n)))))
                 (:alt (let ((branches (mapcar (lambda (p) (cp p next))
                                               (cdr pattern))))
                         (cond ((null branches) next)
                               ((null (cdr branches)) (car branches))
                               (t (reduce #'split branches
                                          :from-end t)))))
                 (:opt (split (cp (second pattern) next) next))
                 (:star
                  ;; split first — the body's success edge returns here
                  (let ((s (split -1 next)))
                    (setf (ss-a (aref states s)) (cp (second pattern) s))
                    s))
                 (:plus
                  (let* ((s (split -1 next))
                         (body (cp (second pattern) s)))
                    (setf (ss-a (aref states s)) body)
                    body))
                 ((:name :local :any :kind)
                  (emit (make-sibling-state :kind :consume
                                            :matcher (%element-matcher pattern)
                                            :a next))))))
      (let* ((accept (emit (make-sibling-state :kind :accept)))
             (start (cp pattern accept)))
        (make-sibling-nfa :states (coerce states 'simple-vector)
                          :start start :accept accept)))))

;;; ------------------------------------------------------------------
;;; Simulation

(defun %closure (states index set marks generation)
  "Epsilon-closure: follow :SPLIT edges, collect everything else.
   MARKS carries a generation stamp so the set needs no clearing."
  (declare (type simple-vector states) (type fixnum index generation))
  (when (/= (aref marks index) generation)
    (setf (aref marks index) generation)
    (let ((state (svref states index)))
      (if (eq (ss-kind state) :split)
          (progn (%closure states (ss-a state) set marks generation)
                 (%closure states (ss-b state) set marks generation))
          (vector-push-extend index set)))))

(defun %longest-match (nfa doc sequence from)
  "The end index (exclusive) of the LONGEST match starting at FROM, or
   NIL. Longest rather than first: an editor asking for the run wants
   all of it."
  (let* ((states (nfa-states nfa))
         (count (length states))
         (marks (make-array count :element-type 'fixnum :initial-element -1))
         (current (make-array count :adjustable t :fill-pointer 0))
         (pending (make-array count :adjustable t :fill-pointer 0))
         (generation 0)
         (last-accept nil))
    (declare (type fixnum generation))
    (incf generation)
    (%closure states (nfa-start nfa) current marks generation)
    (when (= (aref marks (nfa-accept nfa)) generation)
      (setf last-accept from))
    (loop for i of-type fixnum from from below (length sequence)
          do (setf (fill-pointer pending) 0)
             (incf generation)
             (loop for si of-type fixnum across current
                   for state = (svref states si)
                   when (eq (ss-kind state) :consume)
                     do (when (funcall (ss-matcher state) doc (aref sequence i))
                          (%closure states (ss-a state) pending marks generation)))
             (rotatef current pending)
             (when (= (aref marks (nfa-accept nfa)) generation)
               (setf last-accept (1+ i)))
             (when (zerop (fill-pointer current)) (return)))
    last-accept))

(defun %sibling-indices (doc parent elements-only into)
  "PARENT's child records, down a sibling column.

   With ELEMENTS-ONLY the walk is down the PRECOMPUTED element chain
   and there is no per-record kind test at all — the records that would
   have failed it were never in that chain. They still exist, still
   carry their slices, and are still reachable by index; they are just
   not on this road. That is the whole shape being proved here."
  (setf (fill-pointer into) 0)
  (if elements-only
      (loop initially (ensure-element-chain doc)
            for c = (aref (sd-first-element-children doc) parent)
              then (aref (sd-next-element-siblings doc) c)
            while (/= c -1)
            do (vector-push-extend c into))
      (loop for c = (aref (sd-first-children doc) parent)
              then (aref (sd-next-siblings doc) c)
            while (/= c -1)
            do (vector-push-extend c into)))
  into)

;;; ------------------------------------------------------------------
;;; The door

(defun match-sibling-runs (node pattern &key (elements-only t))
  "Every non-overlapping match of PATTERN among NODE's children, as a
   list of lists of slice-nodes in document order.

   Leftmost-longest and non-overlapping, which is what \"find the runs\"
   means; a match consuming nothing advances by one rather than
   looping. PATTERN may be a pattern s-expression or an already
   compiled SIBLING-NFA — compile once when matching many parents.

   ELEMENTS-ONLY (default T) skips text and comment records, because
   content models are over elements and real WordprocessingML has
   whitespace between every pair of them. Pass NIL to match the literal
   child sequence."
  (let* ((doc (sn-document node))
         (nfa (if (sibling-nfa-p pattern) pattern
                  (compile-sibling-pattern pattern)))
         (sequence (%sibling-indices doc (sn-index node) elements-only
                                     (make-array 32 :adjustable t
                                                    :fill-pointer 0)))
         (limit (length sequence))
         (out '())
         (i 0))
    (loop while (< i limit)
          do (let ((end (%longest-match nfa doc sequence i)))
               (if (and end (> end i))
                   (progn
                     (push (loop for k from i below end
                                 collect (scaffold-node doc (aref sequence k)))
                           out)
                     (setf i end))
                   (incf i))))
    (nreverse out)))

(defun match-sibling-runs-deep (root pattern &key (elements-only t))
  "MATCH-SIBLING-RUNS over every element in ROOT's subtree.

   The descendants of a record are a CONTIGUOUS index range, so this is
   a scan of that range rather than a traversal — the flat layout's
   gift, the same one SN-SUBTREE-END is built on."
  (let* ((doc (sn-document root))
         (nfa (if (sibling-nfa-p pattern) pattern
                  (compile-sibling-pattern pattern)))
         (end (sn-subtree-end root))
         (out '()))
    (loop for i from (sn-index root) below end
          do (when (= +kind-element+ (aref (sd-kinds doc) i))
               (let ((runs (match-sibling-runs (scaffold-node doc i) nfa
                                               :elements-only elements-only)))
                 (when runs (push (cons (scaffold-node doc i) runs) out)))))
    (nreverse out)))
