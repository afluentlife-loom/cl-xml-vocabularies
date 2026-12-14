;;;; functions-40.lisp — the F&O 4.0 map: functions, first slice.
;;;;
;;;; Maps are hash tables here, as in functions.lisp.
;;;;
;;;; ENTRY ORDER IS DELIVERED, and this header said otherwise until
;;;; 2026-09-21. It claimed a hash table has no such order and that
;;;; these functions merely agree with MAP:|keys| — true of the
;;;; representation, and wrong about the behaviour, which nobody had
;;;; measured.
;;;;
;;;; MEASURED: through the public API this engine is in entry order in
;;;; every case asked of it — construction, map:merge, map:remove,
;;;; remove-then-put, put of an EXISTING key (which leaves the entry
;;;; where it was), and a 2000-entry map across several rehashes.
;;;;
;;;; WHY IT HOLDS, stated as narrowly as the measurements support.
;;;; Deleting from a table in place frees slots onto a LIFO free list
;;;; that the next insertions REUSE — a,b,c,d,e stripped of b,c and
;;;; then given f,g iterates (a g f d e). So order survives only while
;;;; no table both loses and gains an entry.
;;;;
;;;; THE FIRST VERSION OF THIS HEADER SAID "because maps are
;;;; IMMUTABLE", and falsification showed that is more than is true.
;;;; Measured, perturbing the two functions that could reuse a slot:
;;;;
;;;;   map:remove mutates in place           — order HOLDS
;;;;   map:put mutates in place              — order HOLDS
;;;;   BOTH mutate in place                  — order BREAKS, (1 7 6 4 5)
;;;;
;;;; Either one copying is enough, because a fresh table inherits no
;;;; free list. The property is therefore "at least one of the pair
;;;; copies", not immutability in general — and an in-place map:put
;;;; would be a correctness bug for a quite different reason (the
;;;; caller's map would change under them), which this order suite
;;;; does not and should not catch.
;;;;
;;;; AND THE FREE LIST WORKS FOR US ELSEWHERE: MAP:|put| copies, then
;;;; REMHASHes the key and re-inserts it into the SAME fresh table, so
;;;; a put over an EXISTING key reuses that key's slot and the entry
;;;; stays where it was — which is exactly what XDM requires of it.
;;;;
;;;; tools/map-order-check.lisp pins the property through the API and
;;;; pins the hazard at the CL level, so a later in-place optimisation
;;;; meets the reason rather than a silently reordered map.

(in-package #:cl-xml-vocabularies/map)

(defun xmap:|empty| (m)
  "map:empty($map as map(*)) => xs:boolean  (spec:fn-40#func-map-empty “map:empty”)

   True iff $map has no entries — `map:size($map) eq 0`."
  (cl-xml-vocabularies/types:xpath-bool (zerop (xm:map-size m))))

(defun xmap:|items| (m)
  "map:items($map as map(*)) => item()*  (spec:fn-40#func-map-items “map:items”)

   The VALUES present in the map, as one concatenated sequence — the
   same result as `$map?*`.

   Concatenated, not collected: a value that is itself a sequence
   contributes all of its items and a value that is the empty sequence
   contributes none, so `map:items({1: (\"red\",\"green\"), 2: (),
   3: \"blue\"})` has three items and not three positions. That is why
   the count of map:items is not in general map:size.

   See this file's header for what \"in entry order\" means here."
  (let ((out '()))
    (xm:do-map (k v m)
      (dolist (item (cl-xml-vocabularies/fn::%items-of v))
        (push item out)))
    (nreverse out)))

(defun xmap:|entries| (m)
  "map:entries($map as map(*)) => map(*)*  (spec:fn-40#func-map-entries “map:entries”)

   One SINGLE-ENTRY MAP per key-value pair — `map:for-each($map,
   map:entry#2)`. A sequence of maps, so always a list even at length
   one, for the reason the array file records about `array(*)*`.

   See this file's header for what \"in entry order\" means here."
  (let ((out '()))
    (xm:do-map (k v m) (push (xmap:|entry| k v) out))
    (nreverse out)))

(defun xmap:|build| (input &optional key value options)
  "map:build($input as item()*,
             $key as (fn($item as item(), $pos as xs:integer) as xs:anyAtomicType*)? := fn:identity#1,
             $value as (fn($item as item(), $pos as xs:integer) as item()*)? := fn:identity#1,
             $options as map(*)? := {})
   => map(*)  (spec:fn-40#func-map-build “map:build”)

   One entry per key value per item: $key($item, $pos) gives the item's
   keys (any number, each an atomic item), $value($item, $pos) the value
   each of them gets. The draft's formal equivalent is map:merge over those
   entries with `duplicates' defaulting to `combine', so the policy is
   map:merge's own — %DUPLICATES-POLICY / %PUT-UNDER-POLICY — including 4.0's
   function-valued `duplicates'. Entry order is first appearance."
  (let ((key-fn (if key (xfn:coerce-to-xpath-callback key 2)
                    (lambda (item pos) (declare (ignore pos)) item)))
        (value-fn (if value (xfn:coerce-to-xpath-callback value 2)
                      (lambda (item pos) (declare (ignore pos)) item)))
        (policy (%duplicates-policy options "combine" "map:build"))
        (builder (xm:make-map-builder))
        ;; a $key the call door's wrapper converted delivers atomic keys
        ;; already (internal record of 2026-11-09 S2, XFN:CONVERTED-KEY-P)
        (key-converted (and key (xfn:converted-key-p key))))
    (loop for item in (xfn::as-xpath-sequence input)
          for pos from 1
          do (let ((v (funcall value-fn item pos)))
               ;; the keys are the result ATOMIZED (`as xs:anyAtomicType*'):
               ;; fn:data, so a key function returning @id gives its value
               (dolist (k (if key-converted
                              (xfn:converted-key-list (funcall key-fn item pos))
                              (let ((d (fn-ns:|data| (funcall key-fn item pos))))
                                (if (listp d) d (list d)))))
                 (%put-under-policy builder k v policy "map:build"))))
    (xm:map-builder-finish builder)))

(defun xmap:|filter| (m predicate)
  "map:filter($map as map(*),
              $predicate as fn($key as xs:anyAtomicType, $value as item()*, $pos as xs:integer)
                as xs:boolean?)
   => map(*)  (spec:fn-40#func-map-filter “map:filter”)

   The entries for which $predicate($key, $value, $pos) is true, in their
   entry order; () is false. The callback through XFN:COERCE-TO-XPATH-
   CALLBACK, so `fn($k, $v) { … }' (no position) is accepted."
  (%require-map m "map:filter")
  (let ((p (xfn:coerce-to-xpath-callback predicate 3 :boolean?))
        (builder (xm:make-map-builder))
        (pos 0))
    (xm:do-map (k v m)
      (when (funcall p k v (incf pos))
        (xm:map-builder-put builder k v)))
    (xm:map-builder-finish builder)))

(defun fn-ns:|atomic-equal| (value1 value2)
  "fn:atomic-equal($value1 as xs:anyAtomicType, $value2 as xs:anyAtomicType)
   => xs:boolean  (spec:fn-40#func-atomic-equal “fn:atomic-equal”)

   `Determines whether two atomic items are equal, under the rules used for
   comparing keys in a map' — the draft's note: `The internal function
   op:same-key was introduced in an earlier version … the functionality is
   unchanged, but the function is exposed'. So it is SAME-KEY-P, the map's
   own key test, defined here beside it rather than in src/fn: a second
   reading of those rules would be the drift the map key test already had
   once (CANONICAL-KEY's history). Context-free and error-free: any two
   atomic items compare.

   Each argument is exactly one atomic item; the :anyatomic* convention
   keeps an xs:untypedAtomic's tag and hands a sequence as a list, so a
   list or () here is the declared type refused, XPTY0004."
  (flet ((one (v)
           (if (or (null v) (consp v))
               (coded-error "err:XPTY0004 — fn:atomic-equal: an argument is xs:anyAtomicType, got ~S" v)
               v)))
    (cl-xml-vocabularies/types:xpath-bool (same-key-p (one value1) (one value2)))))
