;;;; fn40-extremes.lisp — F&O 4.0's fn:highest (spec:fn-40#func-highest)
;;;; and fn:lowest (spec:fn-40#func-lowest).
;;;;
;;;; WHICH DRAFT. specs/functions-and-operators-40.xml, the QT4 CG Editor's
;;;; Draft of 15 September 2026. Both functions are defined BY fn:sort —
;;;; `The input sequence is sorted, by applying the function
;;;; fn:sort($input, $collation, $modified-key)' — and sit on its one owner,
;;;; SORT-BY-KEY-SPECS.

(in-package #:cl-xml-vocabularies/fn)

(defun %extreme-items (input collation key highest-p)
  "The items of INPUT whose key is the last (HIGHEST-P) or the first of
   INPUT sorted by the modified key:
   spec:fn-40#func-highest (implements) “the supplied function for computing key values is wrapped in a function that converts any xs:untypedAtomic values in its result to xs:double”,
   which %CAST-UNTYPED-FOR-AGGREGATE does for fn:min and fn:max — a value `not
   castable to xs:double' is err:FORG0001. `The function returns those
   items $A from the input sequence that are contextually equal to $B,
   retaining their order': the items neither of whose keys sorts before
   the other's, so NaN is with NaN. Keys the sort cannot compare are its
   own err:XPTY0004."
  (let* ((items (as-xpath-sequence input))
         (strength (cl-xml-vocabularies/collation:effective-collation-strength collation))
         (kfn (if key (coerce-to-xpath-function key 1) #'atomize-to-sequence))
         ;; a key the call door's wrapper converted is only shaped, not
         ;; atomized again (internal record of 2026-11-09 S2); the untypedAtomic cast below is the
         ;; spec's own wrapper and stays
         (shape (if (and key (converted-key-p key)) #'converted-key-list #'ensure-key-sequence))
         (modified (lambda (item)
                     (mapcar #'%cast-untyped-for-aggregate
                             (funcall shape (funcall kfn item))))))
    (when items
      (let* ((sorted (sort-by-key-specs items (list (list modified strength nil))))
             (extreme (funcall modified (if highest-p (car (last sorted)) (first sorted)))))
        (remove-if (lambda (item)
                     (let ((k (funcall modified item)))
                       (or (sort-key-less-p k extreme strength)
                           (sort-key-less-p extreme k strength))))
                   items)))))

(defun fn:|highest| (input &optional collation key)
  "fn:highest($input as item()*, $collation as xs:string? :=
   fn:default-collation(), $key as (fn($item as item()) as
   xs:anyAtomicType*)? := fn:data#1) as item()*

   spec:fn-40#func-highest (implements) “Returns a value that is greater than or equal to every other value appearing in the input sequence”:
   every item whose key equals that of
   `the last item in the sorted sequence', in the input's order. `If the
   input is an empty sequence, the result is an empty sequence.'"
  (%extreme-items input collation key t))

(defun fn:|lowest| (input &optional collation key)
  "fn:lowest($input as item()*, $collation as xs:string? :=
   fn:default-collation(), $key as (fn($item as item()) as
   xs:anyAtomicType*)? := fn:data#1) as item()*  spec:fn-40#func-lowest (implements)

   As fn:highest, of `the first item in the sorted sequence'."
  (%extreme-items input collation key nil))
