;;;; functions.lisp — XPath 3.1 array function implementations.
;;;;
;;;; XPath arrays are represented as CL vectors.
;;;; XPath array indices are 1-based.

(in-package #:cl-xml-vocabularies/array)

;;; The array HOFs below (get/put/head/tail/insert-before/subarray)
;;; used to call CL's own bounds-checked primitives (AREF, SUBSEQ)
;;; directly on a $position or $length the corpus never guaranteed
;;; was in range — so an out-of-bounds QT3 case (F&O's own
;;; err:FOAY0001 / err:FOAY0002) surfaced as a raw, UNCAUGHT CL
;;; TYPE-ERROR or BOUNDING-INDICES-BAD-ERROR escaping the engine
;;; instead. 21 gate cases were passing on that escape — the QT3 case
;;; expected *some* error and got one, just the wrong one, invisible
;;; until task_b55fa495's code-mismatch census compared codes
;;; (task_8c75f7f5, 2026-08-25). These three guards are the shared
;;; chokepoint, mirroring how COERCE-TO-XPATH-FUNCTION is already the
;;; one place the HOFs below validate their function argument.

(defun %require-array (arr who)
  "F&O's array(*) HOFs are typed over an array, not item()* generally
   — a caller passing an empty sequence (NIL here) or anything else
   that isn't one of this engine's array vectors is a type error, not
   a bounds error. (Distinguishing NIL-as-empty-sequence from #() as
   a valid zero-member array is `array:flatten`'s own established
   convention in this file.)"
  (unless (and (vectorp arr) (not (stringp arr)))
    (coded-error "err:XPTY0004 — ~A: expected array(*), got ~S" who arr))
  arr)

(defun %require-single-integer (n who)
  "F&O's array position/length parameters are declared xs:integer —
   a single item, not a sequence of zero or two, and an xs:integer
   (or a SUBTYPE of one) rather than any other numeric. Returns the
   CL integer.

   The three representations this has to tell apart, because this
   engine spells them differently (measured, not assumed):

     xs:integer(2), 2      raw CL integer            => ACCEPT
     xs:short(2)           XT:TYPED-VALUE wrapping 2 => ACCEPT: xs:short
                           is DERIVED FROM xs:integer, so it IS one by
                           subtype substitution, and every sibling
                           (int/long/byte/unsignedInt/…) is the same.
     xs:decimal(2)         XN:XPATH-DECIMAL struct   => REFUSE, even
                           though it unwraps to the integer 2 — function
                           conversion promotes decimal->float->double,
                           UP the hierarchy, never down to xs:integer.
     xs:double(2), 2.0e0   raw CL double             => REFUSE, same rule.
     1.2                   raw CL RATIO              => REFUSE.

   The first draft tested `(and (realp n) (= n (round n)))`, which got
   two of these wrong in opposite directions: it REFUSED xs:short
   (a TYPED-VALUE is not `realp`) and ACCEPTED xs:double(2) (a double
   is `realp` and equals its own round). Both found by probing the
   guard's own edges rather than by any corpus case — no QT3 test in
   the ledger covers either cell."
  (when (or (null n) (consp n))
    (coded-error "err:XPTY0004 — ~A: expected a single xs:integer, got ~S" who n))
  (when (cl-xml-vocabularies/xnum:xpath-decimal-p n)
    (coded-error "err:XPTY0004 — ~A: expected xs:integer, got xs:decimal ~S" who n))
  (let ((v (cl-xml-vocabularies/types:unwrap n)))
    (unless (integerp v)
      (coded-error "err:XPTY0004 — ~A: expected xs:integer, got ~S" who n))
    v))

(defun %require-array-bounds (idx0 size who)
  "IDX0 is the already-converted 0-based index; range [0, size)."
  (unless (and (>= idx0 0) (< idx0 size))
    (error "err:FOAY0001 — ~A: position out of bounds (array has ~D member~:P)"
           who size)))

(defun xarray:|size| (arr)
  "array:size($array as array(*)) => xs:integer"
  (%require-array arr "array:size")
  (length arr))

(defun xarray:|get| (arr pos &optional (default nil default-p))
  "array:get($array as array(*), $position as xs:integer) => item()*
   1-based index.

   spec:fn-40#func-array-get “array:get” (2026-10-12): a third argument, $default, returned
   when $position is outside 1 to array:size($array) — \"When there are
   three arguments, the value of $default is returned\" — where the
   two-argument form raises FOAY0001. array:get#3 reaches here only under
   a 4.0 host (EVAL::+FN-40-SIGNATURES-ADOPTED+)."
  (%require-array arr "array:get")
  (let* ((p (%require-single-integer pos "array:get"))
         (idx (1- p)))
    (if (and default-p (not (< -1 idx (length arr))))
        default
        (progn (%require-array-bounds idx (length arr) "array:get")
               (aref arr idx)))))

(defun xarray:|put| (arr pos val)
  "array:put($array, $position as xs:integer, $member) => array(*)
   Returns a new array with the value replaced at $position (1-based)."
  (%require-array arr "array:put")
  (let* ((p (%require-single-integer pos "array:put"))
         (idx (1- p)))
    (%require-array-bounds idx (length arr) "array:put")
    (let ((new (copy-seq arr)))
      (setf (aref new idx) val)
      new)))

(defun xarray:|append| (arr member)
  "array:append($array as array(*), $appendage as item()*) => array(*)"
  (%require-array arr "array:append")
  (concatenate 'vector arr (vector member)))

(defun xarray:|subarray| (arr start &optional length)
  "array:subarray($array, $start as xs:integer, $length?) => array(*)
   1-based $start. F&O §17.3.13: $start ranges 1..size+1 inclusive
   (size+1 denotes the empty subarray past the end); $length, when
   given, must be non-negative (else err:FOAY0002) and
   $start+$length-1 must not exceed $array's size (else
   err:FOAY0001)."
  (%require-array arr "array:subarray")
  (let* ((size (length arr))
         (s (%require-single-integer start "array:subarray"))
         (from (1- s)))
    (unless (and (>= from 0) (<= from size))
      (error "err:FOAY0001 — array:subarray: $start ~D out of range 1..~D" s (1+ size)))
    (if length
        (let ((len (%require-single-integer length "array:subarray")))
          (when (< len 0)
            (error "err:FOAY0002 — array:subarray: $length must not be negative, got ~D" len))
          (unless (<= (+ from len) size)
            (error "err:FOAY0001 — array:subarray: $start ~D + $length ~D exceeds array size ~D"
                   s len size))
          (subseq arr from (+ from len)))
        (subseq arr from))))

(defun xarray:|remove| (arr positions)
  "array:remove($array as array(*), $positions as xs:integer*) =>
   array(*) — 1-based; $positions is a SEQUENCE (F&O §17.3.8; the
   previous signature took one position). Out-of-range =>
   err:FOAY0001."
  (let ((idxs (mapcar (lambda (p)
                        (let ((i (1- (round p))))
                          (unless (and (>= i 0) (< i (length arr)))
                            (error "err:FOAY0001 — array:remove: position ~a out of range 1..~a"
                                   p (length arr)))
                          i))
                      (cond ((null positions) nil)
                            ((consp positions) positions)
                            (t (list positions))))))
    (coerce (loop for i from 0 below (length arr)
                  unless (member i idxs)
                    collect (aref arr i))
            'vector)))

(defun xarray:|insert-before| (arr pos member)
  "array:insert-before($array, $position as xs:integer, $member) => array(*)
   1-based. Inserts before $position; $position ranges 1..size+1
   inclusive (size+1 appends, same range as array:subarray's $start)."
  (%require-array arr "array:insert-before")
  (let* ((size (length arr))
         (p (%require-single-integer pos "array:insert-before"))
         (idx (1- p)))
    (unless (and (>= idx 0) (<= idx size))
      (error "err:FOAY0001 — array:insert-before: $position ~D out of range 1..~D"
             p (1+ size)))
    (concatenate 'vector
                 (subseq arr 0 idx)
                 (vector member)
                 (subseq arr idx))))

(defun xarray:|head| (arr)
  "array:head($array as array(*)) => item()*"
  (%require-array arr "array:head")
  (%require-array-bounds 0 (length arr) "array:head")
  (aref arr 0))

(defun xarray:|tail| (arr)
  "array:tail($array as array(*)) => array(*)"
  (%require-array arr "array:tail")
  (%require-array-bounds 0 (length arr) "array:tail")
  (subseq arr 1))

(defun xarray:|reverse| (arr)
  "array:reverse($array as array(*)) => array(*)"
  (cl:reverse arr))

(defun xarray:|join| (arrays)
  "array:join($arrays as array(*)*) => array(*)
   Concatenate a sequence of arrays. A single array (or empty
   sequence) is a valid item()*-shaped input, not a spreadable
   list — normalize before folding (gap-29: apply on a bare vector
   spread its MEMBERS as arguments)."
  (let ((arrs (cond ((null arrays) nil)
                    ((consp arrays) arrays)
                    (t (list arrays)))))
    (reduce (lambda (a b) (concatenate 'vector a b))
            arrs :initial-value #())))

;;; The HOFs below all take function ITEMS — coerce through the
;;; same chokepoint as fn:sort/fn:for-each. Raw funcall of the
;;; xpath-function-item struct was the entire QT3 array fold-left/
;;; fold-right failure mode (gap 28, absent-function track).

(defun xarray:|for-each| (arr fn)
  "array:for-each($array, $action as function(item()*) as item()*) => array(*)"
  ;; Under 4.0 `fn($member, $pos)' (spec:fn-40#func-array-for-each “array:for-each”), 2026-10-12
  (multiple-value-bind (f pos-p) (cl-xml-vocabularies/fn:coerce-to-versioned-callback fn 1 2)
    (let ((i 0))
      (map 'vector (lambda (m) (if pos-p (funcall f m (incf i)) (funcall f m))) arr))))

(defun xarray:|filter| (arr fn)
  "array:filter($array, $function as function(item()*) as xs:boolean) => array(*)

   The declared `as xs:boolean` is enforced by the function conversion
   rules, not read as an effective boolean value — the same ruling as
   fn:filter (F&O 3.0 §16.2.2: \"there is no conversion to an
   effective boolean value\"), and QT3 says so here in its own words:
   array/filter.xml's array-filter-007 is described as \"Apply filter
   function, error, non-boolean result\" and expects XPTY0004 for
   `array:filter(['apple',...], substring-after(?, \"e\"))`, whose
   predicate returns a string.

   Enumerated 2026-08-27: this and fn:filter are the ONLY two
   functions in the engine whose function parameter declares an
   xs:boolean return."
  ;; Under 4.0 `fn($member, $pos) as xs:boolean?' (spec:fn-40#func-array-filter “array:filter”), 2026-10-12
  (multiple-value-bind (f pos-p)
      (cl-xml-vocabularies/fn:coerce-to-versioned-callback fn 1 2 :boolean :boolean?)
    (let ((i 0))
      (coerce (remove-if-not (lambda (m) (if pos-p (funcall f m (incf i)) (funcall f m)))
                             (coerce arr 'list))
              'vector))))

(defun xarray:|fold-left| (arr zero fn)
  "array:fold-left($array, $zero, $f as function(item()*, item()*)) => item()*
   $f is called f($accumulated, $member)."
  (let ((f (cl-xml-vocabularies/fn:coerce-to-versioned-callback fn 2 2)))
    (reduce (lambda (acc member) (funcall f acc member))
            arr :initial-value zero)))

(defun xarray:|fold-right| (arr zero fn)
  "array:fold-right($array, $zero, $f as function(item()*, item()*)) => item()*
   $f is called f($member, $accumulated) — member FIRST (F&O
   §17.3.16; the previous version passed the accumulator first)."
  (let ((f (cl-xml-vocabularies/fn:coerce-to-versioned-callback fn 2 2)))
    (reduce (lambda (member acc) (funcall f member acc))
            arr :initial-value zero :from-end t)))

(defun xarray:|for-each-pair| (arr1 arr2 fn)
  "array:for-each-pair($array1, $array2, $function) => array(*)
   Length of the result is the shorter input's."
  ;; Under 4.0 `fn($member1, $member2, $pos)' (spec:fn-40#func-array-for-each-pair “array:for-each-pair”), 2026-10-12
  (multiple-value-bind (f pos-p) (cl-xml-vocabularies/fn:coerce-to-versioned-callback fn 2 3)
    (let ((i 0))
      (map 'vector (lambda (a b) (if pos-p (funcall f a b (incf i)) (funcall f a b)))
           arr1 arr2))))

(defun xarray:|sort| (arr &optional collation key-fn)
  "array:sort($array, $collation as xs:string?, $key?) => array(*)
   F&O §17.3.14 — same comparison rules as fn:sort, applied to the
   MEMBERS. (The previous signature took a comparator function in
   position 2, which is not this function.)"
  (let* ((strength (cl-xml-vocabularies/collation:effective-collation-strength
                     collation))
         ;; $key is function(item()*) — arity 1; same wrong-arity
         ;; escape as fn:sort's key (see fn:|sort|), same fix.
         (kfn (if key-fn
                  (cl-xml-vocabularies/fn:coerce-to-xpath-function key-fn 1)
                  #'identity)))
    ;; one ascending key through the one owner (F&O 4.0: array:sort is
    ;; array:sort-by with one sort key record); a member is its own key
    ;; when no $key is given, ENSURE-KEY-SEQUENCE atomizing it
    (coerce (cl-xml-vocabularies/fn:sort-by-key-specs
             (coerce arr 'list)
             ;; a key the call door's wrapper converted is only shaped
             ;; (internal record of 2026-11-09 S2, CONVERTED-KEY-P)
             (list (list kfn strength nil
                         (and key-fn (cl-xml-vocabularies/fn:converted-key-p key-fn)))))
            'vector)))

(defun xarray:|flatten| (arr)
  "array:flatten($array as array(*)) => item()*
   Recursively flatten nested arrays into a sequence. A STRING
   member is an item, not a vector to descend into (the gap-23
   item/carrier class — vectorp catches strings).
   The pending items are a stack on the heap, an array's members pushed
   last first so the leaves come out in order: until internal record of 2026-11-28 (decision
   1022) a recursive walk took a frame a level and 28,262 nested arrays
   ended the image."
  (let ((result '())
        ;; $input is item()* — a sequence whose items may be arrays
        ;; (gap-29: the previous version assumed a bare array and
        ;; LOOPed ACROSS a list).
        (pending (list arr)))
    (loop while pending
          do (let ((item (pop pending)))
               (cond ;; NIL is the empty SEQUENCE, never an item — so
                     ;; it contributes nothing. Falling through to the
                     ;; default arm pushed it as though it were one,
                     ;; and array:flatten(()) returned a one-item
                     ;; sequence containing nothing.
                     ((null item) nil)
                     ((and (vectorp item) (not (stringp item)))
                      (loop for i from (1- (length item)) downto 0
                            do (push (aref item i) pending)))
                     ;; A member that is a sequence, in ANY carrier
                     ;; (SEQ:SEQUENCE-CARRIER-P): `[1 to 3]' holds a
                     ;; range, which was pushed as one item until
                     ;; 2026-10-08 and written as "(1 to 3)".
                     ((seq:sequence-carrier-p item)
                      (setf pending (append (seq:materialize item) pending)))
                     (t (push item result)))))
    (nreverse result)))
