;;;; signatures.lisp — declared sequence types for the fn: library, by the
;;;; chapters of F&O 3.1 §1 (an undeclared § here is F&O 3.1's).
;;;;
;;;; WHY THIS EXISTS SEPARATELY FROM THE CONVENTIONS MANIFEST.
;;;;
;;;; The engine already records something signature-shaped: the
;;;; per-position ARGUMENT CONVENTIONS (:item*, :atomic, :node …),
;;;; which say how to coerce an argument on the way in. That is a
;;;; coercion table, not a type — it cannot answer what a function
;;;; RETURNS, and it cannot answer whether one function type is a
;;;; subtype of another. So `name#1 instance of function(element(A))
;;;; as xs:NCName` had nothing to consult and every typed function
;;;; test matched permissively.
;;;;
;;;; Signatures are declared as SPEC TEXT and parsed with the engine's
;;;; own XPath parser, exactly as the QT3 exporter reads assert-type.
;;;; Two reasons: the declaration reads like the specification it
;;;; comes from, so it can be checked by eye against F&O; and there is
;;;; no second type reader to disagree with the first.
;;;;
;;;; ONE TABLE SINCE internal record of 2026-11-05 S3. The F&O rows are no longer written
;;;; here: *FN-SIGNATURES* is derived, when the evaluator loads, from
;;;; the table F&O 3.1's own markup gives (EVAL::*DERIVED-FN-SIGNATURES*,
;;;; the one the call door reads), and only XSLT 3.0's fn-namespace
;;;; functions, which no F&O table declares, are declared by hand
;;;; (*XSLT-FN-SIGNATURES*). Typed function tests read the derived
;;;; tables directly (EVAL::%BUILTIN-ITEM-SIGNATURE, internal record of 2026-11-05 S3);
;;;; what still reads this file's rows is that function's fallback for
;;;; an fn name neither F&O table declares, the Swift and Rust exports,
;;;; and the fuzzer's pool.

(in-package #:cl-xml-vocabularies/fn)

(defparameter *xslt-fn-signatures*
  '(;; XSLT 3.0 §18.4 fn:snapshot. Declared with a NODE parameter type, which is what
    ;; stops the argument being atomized on the way in — an unregistered
    ;; function defaults to :atomic conventions, so snapshot(@k) was
    ;; handed the string "v" and the navigator had no node to work with.
    ("snapshot"       0 ()                             "node()*")
    ("snapshot"       1 ("node()*")                    "node()*")
    ;; XSLT 3.0 §18.3 — item()*, and the items must reach the
    ;; function as themselves (nodes are deep-copied, not atomized).
    ("copy-of"        0 ()                             "item()")
    ("copy-of"        1 ("item()*")                    "item()*"))
  "The signatures of the fn-namespace functions XSLT 3.0 declares and no F&O
   table does: (local-name arity (parameter-types…) return-type), as SPEC
   TEXT. The only rows of *FN-SIGNATURES* written by hand since internal record of 2026-11-05 S3
   — no derived table reads XSLT's function signatures, and these two names
   are the ones the hand table carried.")

(defvar *fn-signatures* *xslt-fn-signatures*
  "Declared signatures: (local-name arity (parameter-types…) return-type),
   types as SPEC TEXT parsed with the engine's own parser.

   DERIVED, NOT DECLARED HERE (internal record of 2026-11-05 S3, David's decision on internal record of 2026-11-05
   Q5: one signature table). Until then this was a hand-written table of
   about 95 F&O 3.1 rows, a second source beside the derived table the
   call door reads. Now the evaluator sets it when it loads
   (EVAL::INSTALL-DERIVED-FN-SIGNATURES): every fn row of F&O 3.1 as
   *DERIVED-FN-SIGNATURES* reads it out of the document's markup, the
   notation section left out, then *XSLT-FN-SIGNATURES*. Until the
   evaluator is loaded it holds only the XSLT rows. The row format is the
   one the Swift and Rust exports (tools/emit-swift.lisp,
   tools/emit-rust.lisp) and the fuzzer's pool read, unchanged.")

(defvar *fn-variadic-signatures*
  '()
  "Variadic functions: (local-name minimum-arity parameter-type return-type).
   DERIVED with *FN-SIGNATURES* (internal record of 2026-11-05 S3): each fn row F&O 3.1 marks
   variadic, its last parameter's type the one every further argument
   takes — fn:concat, the only one.

   fn:concat is the ONLY function in F&O 3.1 with variable arity, and
   it is not variadic as a VALUE. XPath 3.1 §3.1.6: a named function reference
   produces a function item of the arity written in the reference, so
   `concat#3` is a fixed-arity item of type

       function(xs:anyAtomicType?, xs:anyAtomicType?,
                xs:anyAtomicType?) as xs:string

   The type therefore depends on the arity CHOSEN AT THE REFERENCE,
   never on how many arguments some later call supplies — there is no
   variadic function type in XPath to depend on anything. Each arity
   is a distinct, completely known type, which is why this can be a
   RULE rather than an unbounded list of table entries.")

(defvar *fn-signature-cache* nil
  "name/arity -> (parameter-seq-types . return-seq-type), parsed once.")

(defun parse-declared-type (text)
  "TEXT as a (:SEQ-TYPE …) IR form.

   `none` is F&O's spelling for a function that never returns a value
   (fn:error). It is not a sequence type, so it is kept as a marker
   rather than forced into one."
  (if (string= text "none")
      :none
      (third (cl-xml-vocabularies/parser:parse-xpath
              (format nil "() instance of ~a" text)))))

(defun ensure-fn-signature-cache ()
  (or *fn-signature-cache*
      (setf *fn-signature-cache*
            (let ((table (make-hash-table :test #'equal)))
              (dolist (entry *fn-signatures* table)
                (destructuring-bind (name arity params return) entry
                  (setf (gethash (cons name arity) table)
                        (cons (mapcar #'parse-declared-type params)
                              (parse-declared-type return)))))))))

(defun fn-signature (local-name arity)
  "(values parameter-seq-types return-seq-type found-p)."
  (let ((hit (gethash (cons local-name arity) (ensure-fn-signature-cache))))
    (cond
      (hit (values (car hit) (cdr hit) t))
      ;; A variadic function has a signature at EVERY arity it admits;
      ;; it is synthesised rather than tabulated because the list is
      ;; unbounded, not because the type is unknown.
      ((let ((entry (assoc local-name *fn-variadic-signatures* :test #'equal)))
         (and entry (>= arity (second entry)) entry))
       (let ((entry (assoc local-name *fn-variadic-signatures* :test #'equal)))
         (values (loop repeat arity
                       collect (parse-declared-type (third entry)))
                 (parse-declared-type (fourth entry))
                 t)))
      (t (values nil nil nil)))))
