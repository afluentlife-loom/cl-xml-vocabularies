;;;; sequences.lisp — XPath sequence protocol.
;;;;
;;;; A small set of CLOS generic functions that abstract over the
;;;; backing data structure of XPath sequences (lists, vectors, pipes,
;;;; streams, or future types). XPath functions delegate to these
;;;; generics; new backing types add methods.
;;;;
;;;; Core protocol: empty, head, tail, cons*, materialize
;;;; Derived operations: count, for-each, filter, fold-left, fold-right,
;;;;   reverse, subsequence*, distinct-values, sort*, index-of*,
;;;;   insert-before*, remove*, append*

(in-package #:cl-xml-vocabularies/sequences)

;;; ===================================================================
;;; CORE PROTOCOL — 5 generics, must be specialized per backing type
;;; ===================================================================

(defgeneric empty (seq)
  (:documentation "True if SEQ contains no items.")
  (:method ((seq null)) t)
  (:method ((seq cons)) nil)
  (:method ((seq vector)) (zerop (cl:length seq))))

(defgeneric head (seq)
  (:documentation "Return the first item of SEQ. Error if empty.")
  (:method ((seq cons)) (car seq))
  (:method ((seq vector))
    (if (zerop (cl:length seq))
        (error "head of empty sequence")
        (aref seq 0))))

(defgeneric tail (seq)
  (:documentation "Return a sequence of all items after the first.")
  (:method ((seq cons)) (cdr seq))
  (:method ((seq vector))
    (if (<= (cl:length seq) 1)
        nil
        (cl:subseq seq 1))))

(defgeneric cons* (item seq)
  (:documentation "Prepend ITEM to SEQ. Returns a sequence of the same kind where practical.")
  (:method (item (seq null)) (cl:list item))
  (:method (item (seq cons)) (cl:cons item seq))
  (:method (item (seq vector))
    (cl:concatenate 'vector (cl:vector item) seq)))

(defgeneric materialize (seq)
  (:documentation "Force SEQ into an eager CL list. XDM contract:
   sequence CARRIERS (nil, cons, range, lazy-seq) flatten to their
   items; anything else is an ITEM and materializes to a singleton.
   Strings must specialize past the VECTOR method — a CL string is a
   vector, but an XDM string is an item, never a carrier (2026-08-06:
   string-join('ok','-') => \"o-k\" char-explosion). The VECTOR method
   stays: XPath arrays are CL vectors and at least fn:string-join's
   atomization path relies on member-splat; the item-vs-carrier
   tension for arrays is logged, not resolved here.")
  (:method ((seq null)) nil)
  (:method ((seq cons)) seq)
  (:method ((seq string)) (cl:list seq))
  (:method ((seq vector)) (cl:coerce seq 'list))
  (:method (seq) (cl:list seq)))

;;; ===================================================================
;;; DERIVED OPERATIONS — generic with default head/tail/empty impl.
;;; Specializations can provide efficient versions.
;;; ===================================================================

(defgeneric count (seq)
  (:documentation "Return the number of items in SEQ.")
  (:method ((seq null)) 0)
  (:method ((seq cons)) (cl:length seq))
  (:method ((seq vector)) (cl:length seq))
  ;; Generic fallback via iteration
  (:method (seq)
    (loop for s = seq then (tail s)
          until (empty s)
          count t)))

(defgeneric for-each (fn seq)
  (:documentation "Apply FN to each item in SEQ. Return list of results.")
  (:method (fn (seq null)) nil)
  (:method (fn (seq cons)) (cl:mapcar fn seq))
  (:method (fn (seq vector)) (cl:map 'vector fn seq))
  (:method (fn seq)
    (loop for s = seq then (tail s)
          until (empty s)
          collect (funcall fn (head s)))))

(defgeneric filter (pred seq)
  (:documentation "Return a sequence of items from SEQ for which PRED is true.")
  (:method (pred (seq null)) nil)
  (:method (pred (seq cons)) (cl:remove-if-not pred seq))
  (:method (pred (seq vector))
    (cl:coerce (cl:remove-if-not pred (cl:coerce seq 'list)) 'vector))
  (:method (pred seq)
    (loop for s = seq then (tail s)
          until (empty s)
          when (funcall pred (head s))
            collect (head s))))

(defgeneric fold-left (fn seq initial-value)
  (:documentation "Left fold over SEQ with FN and INITIAL-VALUE.")
  (:method (fn (seq null) initial-value) initial-value)
  (:method (fn (seq cons) initial-value)
    (cl:reduce fn seq :initial-value initial-value))
  (:method (fn (seq vector) initial-value)
    (cl:reduce fn seq :initial-value initial-value))
  (:method (fn seq initial-value)
    (loop for s = seq then (tail s)
          for acc = initial-value then (funcall fn acc (head s))
          until (empty s)
          finally (return acc))))

(defgeneric fold-right (fn seq initial-value)
  (:documentation "Right fold over SEQ with FN and INITIAL-VALUE.")
  (:method (fn (seq null) initial-value) initial-value)
  (:method (fn (seq cons) initial-value)
    (cl:reduce fn seq :initial-value initial-value :from-end t))
  (:method (fn (seq vector) initial-value)
    (cl:reduce fn seq :initial-value initial-value :from-end t))
  (:method (fn seq initial-value)
    ;; Must materialize for right fold
    (cl:reduce fn (materialize seq) :initial-value initial-value :from-end t)))

(defgeneric reverse (seq)
  (:documentation "Return SEQ in reverse order.")
  (:method ((seq null)) nil)
  (:method ((seq cons)) (cl:reverse seq))
  (:method ((seq vector)) (cl:reverse seq))
  (:method (seq) (cl:reverse (materialize seq))))

(defun xpath-fn-round (x)
  "fn:round semantics for subsequence bounds: round half toward
   positive infinity. CL:ROUND is round-half-to-even — round(2.5)
   must be 3, not 2."
  (cl:floor (+ x 1/2)))

(defun subsequence-operand (x)
  "Normalize a subsequence start/length operand: unwrap
   xpath-decimal to its rational (e.g. `count($x) div 2` yields a
   decimal struct, which is not CL NUMBERP — previously the length
   was silently dropped). Keywords (:nan/:±inf) and NIL pass through."
  (if (xn:xpath-decimal-p x) (xn:xpath-decimal-value x) x))

(defun subsequence-empty-p (start length)
  "True when round(START) <= P < round(START)+round(LENGTH) admits no
   position P because a bound is NaN or infinite the wrong way: a NaN
   operand; a +INF start; a -INF length; and a -INF start with ANY
   length — -INF + a finite length is -INF, and -INF + INF is NaN
   (subsequence(1 to 20, -INF, 5) is empty: sequence-0126 a5, found by
   the Rust tier's step 39). Only with NO length does -INF start from
   the beginning."
  (or (xn:nan-p start)
      (and length (xn:nan-p length))
      (eq start :+inf)
      (eq length :-inf)
      (and (eq start :-inf) length t)))

(defun %promoted-to-float (n prototype)
  "N, an integer, as numeric promotion converts it to PROTOTYPE's float
   type: the nearest float, or :+INF / :-INF past that type's range."
  (let ((most (rational (if (typep prototype 'double-float)
                            most-positive-double-float
                            most-positive-single-float))))
    (cond ((> n most) :+inf)
          ((< n (- most)) :-inf)
          (t (float n prototype)))))

(defun subsequence-end (rs rl start length)
  "round($start) + round($length), RS and RL the two bounds rounded to
   integers and START and LENGTH the operands they were rounded from: an
   integer, or :+INF, :-INF or :NAN. spec:fn-40#func-subsequence
   “fn:subsequence” (4.0, `$start as xs:numeric', `$length as xs:numeric?')
   selects `position() lt round($start) + round($length)': fn:round keeps
   its operand's type, so the `+' is numeric arithmetic on the two types,
   and numeric promotion makes the sum an xs:double when either is one,
   else an xs:float when either is one — each bound converted to that type
   first, the sum rounded to it — and exact for two xs:integer or
   xs:decimal bounds. So an xs:integer start of -9223372036854775805 with
   an xs:double length of 9.223372036854775807e18 is -2^63 + 2^63, nothing
   selected (internal record plan-0333's C51, decision 539), where the exact sum 3 selected
   two items; two integers stay exact (qt4 subsequence-40-011, -014).
   Under 3.1 both operands arrive as xs:double (its signature) and add in
   doubles here."
  (let ((prototype (cond ((or (typep start 'double-float) (typep length 'double-float)) 1d0)
                         ((or (typep start 'single-float) (typep length 'single-float)) 1f0))))
    (if (null prototype)
        (+ rs rl)
        (let ((a (%promoted-to-float rs prototype))
              (b (%promoted-to-float rl prototype)))
          (cond ((and (keywordp a) (keywordp b)) (if (eq a b) a :nan))
                ((keywordp a) a)
                ((keywordp b) b)
                (t (let ((sum (%promoted-to-float (+ (rational a) (rational b)) prototype)))
                     (if (keywordp sum) sum (rational sum)))))))))

(defun xpath-subsequence-bounds (seq-len start length)
  "Compute 0-based FROM and TO for XPath subsequence.
   XPath spec: positions P where round(start) <= P < round(start)+round(length)."
  (setf start (subsequence-operand start)
        length (subsequence-operand length))
  (when (subsequence-empty-p start length)
    (return-from xpath-subsequence-bounds (values 0 0)))
  ;; What is left: a finite start, or -INF with NO length (from the
  ;; beginning); a finite length, +INF, or none (to the end). The end is
  ;; summed in the operands' promoted type (SUBSEQUENCE-END): past the
  ;; float range it is +INF (to the end) or -INF / NaN (nothing).
  (let* ((rs (if (numberp start) (xpath-fn-round start) 1))
         (end (if (and (numberp start) (numberp length))
                  (let ((e (subsequence-end rs (xpath-fn-round length) start length)))
                    (case e
                      (:+inf (1+ seq-len))
                      ((:-inf :nan) 1)
                      (t e)))
                  (1+ seq-len))))
    (values (max 0 (1- (max 1 rs)))
            (max 0 (min seq-len (1- end))))))

(defgeneric subsequence* (seq start &optional length)
  (:documentation "Return a sub-sequence starting at START (1-based, per XPath).
   XPath spec: positions P where round(start) <= P < round(start+length).")
  (:method ((seq null) start &optional length)
    (declare (ignore start length))
    nil)
  (:method ((seq cons) start &optional length)
    (multiple-value-bind (from to)
        (xpath-subsequence-bounds (cl:length seq) start length)
      (if (>= from to) nil (cl:subseq seq from to))))
  (:method ((seq vector) start &optional length)
    (multiple-value-bind (from to)
        (xpath-subsequence-bounds (cl:length seq) start length)
      (if (>= from to) #() (cl:subseq seq from to))))
  (:method (seq start &optional length)
    (subsequence* (materialize seq) start length)))

(defgeneric distinct-values (seq &key test)
  (:documentation "Return SEQ with duplicate values removed, preserving first occurrence.")
  (:method ((seq null) &key test)
    (declare (ignore test))
    nil)
  (:method ((seq cons) &key (test #'equal))
    (cl:remove-duplicates seq :test test :from-end t))
  (:method ((seq vector) &key (test #'equal))
    (cl:remove-duplicates seq :test test :from-end t))
  (:method (seq &key (test #'equal))
    (distinct-values (materialize seq) :test test)))

(defgeneric sort* (seq predicate &key key)
  (:documentation "Return a sorted copy of SEQ.")
  (:method ((seq null) predicate &key key)
    (declare (ignore predicate key))
    nil)
  (:method ((seq cons) predicate &key key)
    (cl:sort (cl:copy-list seq) predicate :key key))
  (:method ((seq vector) predicate &key key)
    (cl:sort (cl:copy-seq seq) predicate :key key))
  (:method (seq predicate &key key)
    (sort* (materialize seq) predicate :key key)))

(defgeneric index-of* (seq search &key test)
  (:documentation "Return 1-based positions where SEARCH appears in SEQ.")
  (:method ((seq null) search &key test)
    (declare (ignore search test))
    nil)
  (:method (seq search &key (test #'equal))
    (loop for s = seq then (tail s)
          for i from 1
          until (empty s)
          when (funcall test (head s) search)
            collect i)))

(defgeneric insert-before* (seq position item)
  (:documentation "Insert ITEM before POSITION (1-based) in SEQ.")
  (:method ((seq null) position item)
    (declare (ignore position))
    (cl:list item))
  (:method ((seq cons) position item)
    (let ((idx (max 1 (min position (1+ (cl:length seq))))))
      (cl:append (cl:subseq seq 0 (1- idx))
                 (if (cl:consp item) item (cl:list item))
                 (cl:subseq seq (1- idx)))))
  (:method ((seq vector) position item)
    (let ((idx (1- (max 1 (min position (1+ (cl:length seq)))))))
      (cl:concatenate 'vector
                      (cl:subseq seq 0 idx)
                      (cl:vector item)
                      (cl:subseq seq idx)))))

(defgeneric remove* (seq position)
  (:documentation "Remove the item at POSITION (1-based) from SEQ.")
  (:method ((seq null) position)
    (declare (ignore position))
    nil)
  (:method ((seq cons) position)
    (if (or (< position 1) (> position (cl:length seq)))
        seq
        (cl:append (cl:subseq seq 0 (1- position))
                   (cl:subseq seq position))))
  (:method ((seq vector) position)
    (if (or (< position 1) (> position (cl:length seq)))
        seq
        (cl:concatenate 'vector
                        (cl:subseq seq 0 (1- position))
                        (cl:subseq seq position)))))

(defgeneric append* (seq1 seq2)
  (:documentation "Concatenate two sequences.")
  (:method ((seq1 null) seq2) seq2)
  (:method (seq1 (seq2 null)) seq1)
  (:method ((seq1 cons) (seq2 cons)) (cl:append seq1 seq2))
  (:method ((seq1 vector) (seq2 vector)) (cl:concatenate 'vector seq1 seq2))
  (:method (seq1 seq2)
    (cl:append (materialize seq1) (materialize seq2))))

;;; ===================================================================
;;; XPATH-RANGE — lazy integer range (1 to N)
;;; ===================================================================
;;; Represented as a struct with start and end (inclusive).
;;; Implements the full sequence protocol with O(1) operations.
;;; Only materializes to a list when forced (predicates, for-each, etc.).

(defstruct (xpath-range (:conc-name range-)
                        (:print-function print-xpath-range))
  (start 1 :type integer)
  (end 1 :type integer))

(defun print-xpath-range (r stream depth)
  (declare (ignore depth))
  (format stream "(~D to ~D)" (range-start r) (range-end r)))

;;; Core protocol

(defmethod empty ((r xpath-range))
  (> (range-start r) (range-end r)))

(defmethod head ((r xpath-range))
  (if (> (range-start r) (range-end r))
      (error "head of empty range")
      (range-start r)))

(defmethod tail ((r xpath-range))
  (let ((next (1+ (range-start r))))
    (if (> next (range-end r))
        nil
        (make-xpath-range :start next :end (range-end r)))))

(defmethod cons* (item (r xpath-range))
  (cl:cons item (materialize r)))

(defvar *materialize-limit* 10000000
  "Upper bound on the number of items a range will materialize into a
   list. XPDY0130 (resource limit) guard: QT3's overflow tests build
   ranges like `65 to 65536*65536` — 4 billion integers — whose
   materialization is heap death, not computation (found 2026-08-06
   when gap 17's let-expr support made those tests PARSE for the
   first time; the spec blesses XPDY0130 for exactly this). NIL
   disables the guard.")

(defmethod materialize ((r xpath-range))
  (let ((n (1+ (- (range-end r) (range-start r)))))
    (when (and *materialize-limit* (> n *materialize-limit*))
      (coded-error "XPDY0130: range of ~:D items exceeds the materialization ~
              resource limit (~:D)" n *materialize-limit*)))
  (loop for i from (range-start r) to (range-end r) collect i))

;;; Derived operations — O(1) where possible

(defmethod count ((r xpath-range))
  (max 0 (1+ (- (range-end r) (range-start r)))))

(defmethod for-each (fn (r xpath-range))
  (loop for i from (range-start r) to (range-end r)
        collect (funcall fn i)))

(defmethod filter (fn (r xpath-range))
  (loop for i from (range-start r) to (range-end r)
        when (funcall fn i) collect i))

(defmethod fold-left (fn (r xpath-range) initial-value)
  (loop for i from (range-start r) to (range-end r)
        for acc = (funcall fn initial-value i) then (funcall fn acc i)
        finally (return acc)))

(defmethod fold-right (fn (r xpath-range) initial-value)
  (loop for i from (range-end r) downto (range-start r)
        for acc = (funcall fn i initial-value) then (funcall fn i acc)
        finally (return acc)))

(defmethod reverse ((r xpath-range))
  ;; Reversed range materializes to a list — unless it is too large to,
  ;; when it stays lazy as an XPATH-DESCENDING-RANGE (below)
  (if (and *materialize-limit* (> (count r) *materialize-limit*))
      (make-xpath-descending-range r)
      (loop for i from (range-end r) downto (range-start r) collect i)))

(defmethod subsequence* ((r xpath-range) start &optional length)
  (multiple-value-bind (from to)
      (xpath-subsequence-bounds (count r) start length)
    (let ((new-start (+ (range-start r) from))
          (new-end (+ (range-start r) to -1)))
      (if (> new-start new-end)
          nil
          (make-xpath-range :start new-start :end (min new-end (range-end r)))))))

(defmethod index-of* ((r xpath-range) search &key (test #'eql))
  (when (integerp search)
    (let ((pos (1+ (- search (range-start r)))))
      (if (and (>= pos 1) (<= pos (count r))
               (funcall test (+ (range-start r) pos -1) search))
          (list pos)
          nil))))

(defmethod distinct-values ((r xpath-range) &key test)
  (declare (ignore test))
  r)  ; integers in a range are already distinct

(defmethod sort* ((r xpath-range) predicate &key key)
  (declare (ignore key))
  (if (or (eq predicate #'<) (eq predicate #'<=))
      r  ; already sorted ascending
      (reverse r)))

;;; ===================================================================
;;; Lazy sequence — generator-backed, caching (2026-06-12, audit
;;; residue #11 from engine-gaps-2026-06)
;;; ===================================================================
;;;
;;; A sequence whose items come from a GENERATOR thunk, pulled on
;;; demand and cached. The generator protocol: each call returns
;;; (values item t) for the next item, or (values nil nil) when
;;; exhausted. Pulled items are cached, so re-reads and eventual
;;; materialization never re-run the generator.
;;;
;;; First producer: the XPath evaluator's for-expression streaming
;;; (eval's make-for-lazy-seq) behind prefix/emptiness consumers —
;;; (for ...)[N], fn:head, fn:exists, fn:empty, fn:subsequence with
;;; literal bounds. Those consumers pull only the prefix they need;
;;; a 20M-item for-expression under head() runs its body once.
;;;
;;; ESCAPE DISCIPLINE (current scope): lazy-seqs are consumed at
;;; their production site and do not flow into general engine
;;; values — the ~30 materialization seams that dispatch on
;;; xpath-range-p do NOT yet handle xpath-lazy-seq. Before letting
;;; one escape (e.g. binding a variable to a lazy-seq), extend those
;;; seams the way they already handle ranges.

(defstruct (xpath-lazy-seq (:conc-name lazy-seq-)
                           (:print-function print-xpath-lazy-seq))
  (gen nil)  ; generator thunk, or NIL once exhausted
  (cache (make-array 8 :adjustable t :fill-pointer 0)))

(defun print-xpath-lazy-seq (s stream depth)
  (declare (ignore depth))
  (format stream "#<lazy-seq ~D cached~:[~; exhausted~]>"
          (fill-pointer (lazy-seq-cache s))
          (null (lazy-seq-gen s))))

(defun lazy-pull (s n)
  "Ensure at least N items are cached (or the generator is
   exhausted). Returns the number of items now cached."
  (loop while (and (lazy-seq-gen s)
                   (< (fill-pointer (lazy-seq-cache s)) n))
        do (multiple-value-bind (item ok) (funcall (lazy-seq-gen s))
             (if ok
                 (vector-push-extend item (lazy-seq-cache s))
                 (setf (lazy-seq-gen s) nil))))
  (fill-pointer (lazy-seq-cache s)))

(defun lazy-take (s n)
  "List of the first (min N length) items, pulling only as needed."
  (let ((have (lazy-pull s n)))
    (coerce (subseq (lazy-seq-cache s) 0 (min n have)) 'list)))

(defmethod empty ((s xpath-lazy-seq))
  (zerop (lazy-pull s 1)))

(defmethod head ((s xpath-lazy-seq))
  (if (zerop (lazy-pull s 1))
      (error "head of empty lazy sequence")
      (aref (lazy-seq-cache s) 0)))

(defmethod tail ((s xpath-lazy-seq))
  ;; Simple: materialize. A structurally-shared lazy tail can come
  ;; later if a consumer needs it.
  (cdr (materialize s)))

(defmethod materialize ((s xpath-lazy-seq))
  (loop while (lazy-seq-gen s)
        do (multiple-value-bind (item ok) (funcall (lazy-seq-gen s))
             (if ok
                 (vector-push-extend item (lazy-seq-cache s))
                 (setf (lazy-seq-gen s) nil))))
  (coerce (lazy-seq-cache s) 'list))

(defmethod count ((s xpath-lazy-seq))
  (cl:length (materialize s)))

(defmethod for-each (fn (s xpath-lazy-seq))
  (mapcar fn (materialize s)))

(defmethod filter (pred (s xpath-lazy-seq))
  (cl:remove-if-not pred (materialize s)))

(defmethod cons* (item (s xpath-lazy-seq))
  (cl:cons item (materialize s)))

;;; ===================================================================
;;; XPATH-DESCENDING-RANGE — a range read backwards, kept lazy
;;; ===================================================================
;;;
;;; REVERSE of an XPATH-RANGE too large to materialise (more than
;;; *MATERIALIZE-LIMIT* items); under the limit a reversed range is still
;;; the list it always was. It INCLUDES XPATH-LAZY-SEQ, its generator
;;; counting down from HI to LO, so every seam that reads a lazy sequence
;;; reads this one correctly, item by item; the consumers whose answer the
;;; bounds decide — COUNT, REVERSE, the general comparison against one
;;; integer, a positional predicate — read LO and HI instead. Before
;;; 2026-10-20 the reversal looped over every member: `count(reverse(1 to
;;; 100000000000))' (QT4 op/to RangeExpr-408g) could not finish.

(defstruct (xpath-descending-range
            (:include xpath-lazy-seq)
            (:conc-name descending-range-)
            (:constructor %make-xpath-descending-range (lo hi gen))
            (:print-function print-xpath-descending-range))
  (lo 1 :type integer)
  (hi 0 :type integer))

(defun print-xpath-descending-range (r stream depth)
  (declare (ignore depth))
  (format stream "reverse(~D to ~D)" (descending-range-lo r) (descending-range-hi r)))

(defun make-xpath-descending-range (range)
  "RANGE, an XPATH-RANGE, read from its end to its start."
  (let* ((lo (range-start range))
         (next (range-end range)))
    (%make-xpath-descending-range
     lo (range-end range)
     (lambda ()
       (if (< next lo)
           (values nil nil)
           (multiple-value-prog1 (values next t) (decf next)))))))

(defmethod count ((r xpath-descending-range))
  (max 0 (1+ (- (descending-range-hi r) (descending-range-lo r)))))

(defmethod materialize ((r xpath-descending-range))
  (let ((n (count r)))
    (when (and *materialize-limit* (> n *materialize-limit*))
      (coded-error "XPDY0130: range of ~:D items exceeds the materialization ~
              resource limit (~:D)" n *materialize-limit*)))
  (loop for i from (descending-range-hi r) downto (descending-range-lo r) collect i))

(defmethod reverse ((r xpath-descending-range))
  (make-xpath-range :start (descending-range-lo r) :end (descending-range-hi r)))

;; inline: every general comparison asks it of both operands
;; (EVAL::%RANGE-GENERAL-COMPARE), almost always of a non-range. Behind a
;; full call it cost xslt-vars and xslt-params ~50 instructions an item,
;; +0.4% (da2bcecf, internal record plan-0166 S1)
(declaim (inline range-carrier-p))

(defun range-carrier-p (x)
  "True when X is an integer range held by its bounds, ascending (an
   XPATH-RANGE) or descending (an XPATH-DESCENDING-RANGE)."
  (or (xpath-range-p x) (xpath-descending-range-p x)))

(defun range-carrier-bounds (x)
  "(values LO HI) of the range carrier X (RANGE-CARRIER-P): its least and
   greatest members, whatever its order."
  (if (xpath-range-p x)
      (values (range-start x) (range-end x))
      (values (descending-range-lo x) (descending-range-hi x))))

(defun range-carrier-item-at (x index)
  "The 0-based INDEX-th member of the range carrier X, or NIL past its end."
  (multiple-value-bind (lo hi) (range-carrier-bounds x)
    (when (and (<= 0 index) (<= index (- hi lo)))
      (if (xpath-range-p x) (+ lo index) (- hi index)))))

(defun sequence-carrier-p (x)
  "True when X is an XDM SEQUENCE carrier rather than one item: a list
   (NIL, the empty sequence, included), a range or a lazy sequence — the
   carriers MATERIALIZE flattens. A vector is NOT one: it is an XDM array,
   one item (XDM 3.1 §2.8.3 Array Items: `An array item is a value that
   represents an array.').

   The one enumeration of the carriers, so a door that must treat a value
   as its items asks here rather than testing LISTP. Until 2026-10-08 the
   XQuery constructors tested LISTP, so a range reached content as an
   ATOMIC value and was written as its printed form: `string(document { 1
   to 5 })' was \"(1 to 5)\" (gap report lead L3), where XQuery 3.1
   §3.9.1.3 Content says `For each adjacent sequence of one or more atomic
   values returned by an enclosed expression, a new text node is
   constructed, containing the result of casting each atomic value to a
   string, with a single space character inserted between adjacent
   values.'"
  (or (listp x) (xpath-range-p x) (xpath-lazy-seq-p x)))
