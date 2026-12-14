;;;; functions-40.lisp — the F&O 4.0 array: functions, first slice.
;;;;
;;;; Arrays are CL vectors here, as in functions.lisp; a MEMBER is a
;;;; whole XDM value, so a member that is a sequence is a list and a
;;;; member that is an array is another vector.
;;;;
;;;; A RESULT OF TYPE `array(*)*` IS ALWAYS A LIST, even of one array.
;;;; That is not stylistic: a bare vector returned where a SEQUENCE of
;;;; arrays is declared would be read by every downstream sequence
;;;; door as the array's MEMBERS — array:split([1]) would answer the
;;;; single item 1 rather than the single array [1].

(in-package #:cl-xml-vocabularies/array)

(defun xarray:|empty| (arr)
  "array:empty($array as array(*)) => xs:boolean  (spec:fn-40#func-array-empty “array:empty”)

   True iff $array has no members — `array:size($array) eq 0`.

   The REC's note is worth keeping beside the code: this is NOT the
   emptiness xsl:on-empty tests. `array:empty([ [] ])` is FALSE and
   `array:empty([ () ])` is FALSE, because each has one member; only
   `array:empty([])` is true."
  (%require-array arr "array:empty")
  (cl-xml-vocabularies/types:xpath-bool (zerop (length arr))))

(defun xarray:|foot| (arr)
  "array:foot($array as array(*)) => item()*  (spec:fn-40#func-array-foot “array:foot”)

   The last MEMBER — `array:get($array, array:size($array))` — so for
   a member that is itself a sequence the whole sequence comes back.

   FOAY0001 on an empty array, which is the array family's discipline
   and the opposite of fn:foot's: a sequence has no last item and that
   is the empty sequence, but an array index out of bounds is an
   error. The two functions share a name and not a rule."
  (%require-array arr "array:foot")
  (%require-array-bounds (1- (length arr)) (length arr) "array:foot")
  (aref arr (1- (length arr))))

(defun xarray:|trunk| (arr)
  "array:trunk($array as array(*)) => array(*)  (spec:fn-40#func-array-trunk “array:trunk”)

   All members but the last — `array:remove($array, array:size($array))`.
   FOAY0001 on an empty array; the EMPTY ARRAY for a one-member array,
   which the REC states explicitly."
  (%require-array arr "array:trunk")
  (%require-array-bounds (1- (length arr)) (length arr) "array:trunk")
  (subseq arr 0 (1- (length arr))))

(defun xarray:|items| (arr)
  "array:items($array as array(*)) => item()*  (spec:fn-40#func-array-items “array:items”)

   The sequence CONCATENATION of the members, in order: the same
   result as `$A?*`.

   ONE LEVEL ONLY, and that is the difference from array:flatten,
   which recurses. `array:items([\"one\", [\"two\", \"three\"]])` is
   `\"one\", [\"two\", \"three\"]` — the nested array survives as an
   item. A member that is the empty sequence contributes nothing, and
   a member that is a sequence contributes all of it."
  (%require-array arr "array:items")
  (loop for member across arr
        nconc (cl-xml-vocabularies/fn::%items-of member)))

(defun xarray:|split| (arr)
  "array:split($array as array(*)) => array(*)*  (spec:fn-40#func-array-split “array:split”)

   One single-member array per member, in order — the same result as
   `for member $m in $array return [ $m ]`.

   Each returned array ENCAPSULATES one member, which is what makes
   the REC's round-trip identity hold: `$A => array:split() =>
   array:join()` is $A for any $A. So `array:split([ () ])` is one
   array whose single member is the empty sequence, NOT the empty
   sequence of arrays — and `array:split([])` is the empty sequence."
  (%require-array arr "array:split")
  (loop for member across arr collect (vector member)))

(defun xarray:|slice| (arr &optional start end step)
  "array:slice($array as array(*), $start as xs:integer? := 0,
               $end as xs:integer? := 0, $step as xs:integer? := 0)
   => array(*)  (spec:fn-40#func-array-slice “array:slice”)

   THE SEQUENCE FUNCTION WITH A CONVERSION ON EACH END, which is how
   the REC defines it: `$array => array:members() => slice($start,
   $end, $step) => array:of-members()`. The members go through
   FN::XPATH-SLICE and come back as members, so there is exactly one
   implementation of the positional algebra and this function cannot
   drift from fn:slice.

   NO OUT-OF-BOUNDS ERRORS, unlike every other positional array
   function — the REC says so in a note, and it follows from the
   definition: the slicing happens in the sequence world, where an
   out-of-range position selects nothing."
  (%require-array arr "array:slice")
  (coerce (cl-xml-vocabularies/fn::xpath-slice
            (coerce arr 'list)
            (cl-xml-vocabularies/fn::%slice-integer start)
            (cl-xml-vocabularies/fn::%slice-integer end)
            (cl-xml-vocabularies/fn::%slice-integer step))
          'vector))

(defun xarray:|index-where| (arr predicate)
  "array:index-where($array as array(*),
                     $predicate as fn($member as item()*, $pos as xs:integer) as xs:boolean?)
   => xs:integer*  (spec:fn-40#func-array-index-where “array:index-where”)

   The 1-based positions of the MEMBERS for which $predicate is true; ()
   is false. fn:index-where's rule over members instead of items, with the
   callback through the same owner, COERCE-TO-XPATH-CALLBACK."
  (%require-array arr "array:index-where")
  (let ((p (cl-xml-vocabularies/fn:coerce-to-xpath-callback predicate 2 :boolean?)))
    (loop for member across arr
          for pos from 1
          when (funcall p member pos) collect pos)))

(defun xarray:|sort-by| (arr &optional keys)
  "array:sort-by($array as array(*), $keys as fn:array-sort-key-record*)
   => array(*)  (spec:fn-40#func-array-sort-by “array:sort-by”)

   The MEMBERS stably sorted by the sort key records — fn:sort-by's owner,
   SORT-BY-KEY-SPECS, with each key function applied to a member (which may
   be a sequence). A member with no key function is its own key, atomized,
   which is the draft's `fn:data#1' applied to the member's value."
  (%require-array arr "array:sort-by")
  (coerce (cl-xml-vocabularies/fn:sort-by-key-specs
           (coerce arr 'list)
           (cl-xml-vocabularies/fn:sort-key-record-specs keys #'identity))
          'vector))

(defun xarray:|sort-with| (arr comparators)
  "array:sort-with($array as array(*),
                   $comparators as (fn($member1 as item()*, $member2 as item()*) as xs:integer)+)
   => array(*)  (spec:fn-40#func-array-sort-with “array:sort-with”)

   The MEMBERS stably sorted by the comparators — fn:sort-with's
   SORT-WITH-COMPARATORS over members."
  (%require-array arr "array:sort-with")
  (coerce (cl-xml-vocabularies/fn:sort-with-comparators (coerce arr 'list) comparators)
          'vector))

(defun xarray:|build| (input &optional action)
  "array:build($input as item()*,
               $action as (fn($item as item(), $pos as xs:integer) as item()*)? := fn:identity#1)
   => array(*)  (spec:fn-40#func-array-build “array:build”)

   One MEMBER per input item: $action($item, $pos), whatever sequence it
   is. `array:build($input)' is `array { $input }' — each item its own
   member."
  (let ((act (if action
                 (cl-xml-vocabularies/fn:coerce-to-xpath-callback action 2)
                 (lambda (item pos) (declare (ignore pos)) item))))
    (coerce (loop for item in (cl-xml-vocabularies/fn::as-xpath-sequence input)
                  for pos from 1
                  collect (funcall act item pos))
            'simple-vector)))

(defun xarray:|index-of| (arr target &optional collation)
  "array:index-of($array as array(*), $target as item()*,
                  $collation as xs:string? := fn:default-collation())
   => xs:integer*  (spec:fn-40#func-array-index-of “array:index-of”)

   The positions of the members deep-equal to $target under the collation:
   the draft's formal equivalent is `array:index-where($array,
   deep-equal(?, $target, $collation))', so the comparison is fn:deep-equal
   itself — a member and the target are each a SEQUENCE."
  (%require-array arr "array:index-of")
  (loop for member across arr
        for pos from 1
        when (eq (fn-ns:|deep-equal| member target collation)
                 cl-xml-vocabularies/types:xpath-true)
          collect pos))

(defun xarray:|members| (arr)
  "array:members($array as array(*)) => jnode()*  (spec:fn-40#func-array-members “array:members”)

   `The members of the array are delivered as a sequence of JNodes. The
   effect of the function is equivalent to the expression
   jtree($array)/child::*' — so it IS that: fn:jtree's fresh root, and its
   j-children (NAV:CHILD-NODES), with `jvalue: The content of the array
   member', `jparent: The root JNode that encapsulates the array as a
   whole', `jkey: The one-based index of the member within the array'
   (the 15 September draft's `jposition: The integer value 1' is gone
   with the property; internal record of 2026-11-11). fn:jtree stays the only caller of the root
   constructor, so a 3.1 run still holds no JNode (array:members is a 4.0
   name). A list, even of one JNode, as this file's header asks of a
   sequence result. Added 2026-10-15 (J6)."
  (%require-array arr "array:members")
  (cl-xml-vocabularies/dom:child-nodes (fn-ns:|jtree| arr)))

(defun xarray:|of-members| (input)
  "array:of-members($input as jnode()*) => array(*)  (spec:fn-40#func-array-of-members “array:of-members”)

   `Each JNode in the input produces one member in the constructed array;
   the value of the member is the jvalue property of the JNode. The other
   properties of the input JNodes are ignored. Order is retained.' — the
   draft's formal equivalent, `fold-left($input, [], fn($array, $jnode) {
   array:append($array, jvalue($jnode)) })', built in one pass. A jvalue is
   held as the engine holds a sequence (NIL, one item, or a list), which is
   what an array member is here, so it is the member as it stands. The
   jnode()* type is the call door's (`The input items must be JNodes, as
   defined in the type signature'). Added 2026-10-15 (J6)."
  (let ((items (cond ((null input) '())
                     ((listp input) input)
                     (t (list input)))))
    (map 'vector #'cl-xml-vocabularies/dom:jnode-value items)))
