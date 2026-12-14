;;;; syntax.lisp — reader-macro integration: boundary doors with
;;;; literal syntax (gap-37 investigation; XMLisp as prior art for
;;;; the species, named-readtables opt-in per the :xpath-values
;;;; precedent in types/reader.lisp — never global).
;;;;
;;;; Three tiers, each a DECLARED door of the xdm/host boundary:
;;;;   value tier      #$  typed atoms        (exists: types/reader)
;;;;   expression tier #?  XPath expressions  (this file)
;;;;   document tier   #X  XML documents      (this file)
;;;;
;;;; The leverage David named: crossings move to READ TIME. An
;;;; expression literal parses while the FILE compiles — malformed
;;;; XPath is a compile error, not a runtime one; the parsed IR is
;;;; DUMPABLE (plain s-expr) so it embeds in the FASL with zero
;;;; runtime parse cost; and the produced value is a function ITEM
;;;; (gap-35 machinery: conventions + context capture), so it
;;;; composes with CL functions through the same doors as
;;;; everything else. Document literals validate at read time and
;;;; construct at load time (a parsed document is not dumpable —
;;;; load-time-value carries the string across the FASL boundary; the
;;;; parse was cxml into STP until 2026-08-19, the scaffold since).

(in-package #:cl-xml-vocabularies/eval)

(defun xpath-expression-item (ir source)
  "Build the function item for an expression literal: arity 0/1
   (optional context item), evaluating the pre-parsed IR."
  (cl-xml-vocabularies/fn:make-xpath-function-item
    :name (format nil "#?~s" source)
    :arity 1
    :body (lambda (&optional context-item)
            (eval-xpath-ir ir (make-environment
                                :context-item context-item)))))

(defun read-xpath-expression (stream sub-char arg)
  "#?\"...\" — parse the XPath AT READ TIME (compile-time parse
   errors); expand to a form building the function item from the
   embedded, dumpable IR."
  (declare (ignore sub-char arg))
  (let ((source (read stream t nil t)))
    (check-type source string)
    (let ((ir (parse:parse-xpath source)))   ; read-time: errors here
      `(xpath-expression-item ',ir ,source))))

(defun xml-document-literal (source)
  "Parse SOURCE as an XML document through the boundary's document
   parse door — the same route as fn:parse-xml, which is the scaffold
   reader since 2026-08-19. The docstring said `same route` before
   that too, and it was true: both went through cxml into STP. Keeping
   them the same route is the point; the route moved."
  (cl-xml-vocabularies/dom:parse-xml (coerce source '(simple-array character (*)))))

(defun read-xml-literal (stream sub-char arg)
  "#X\"<a/>\" — VALIDATE at read time (compile-time well-formedness
   errors), construct at load time (nodes are not FASL-dumpable)."
  (declare (ignore sub-char arg))
  (let ((source (read stream t nil t)))
    (check-type source string)
    (xml-document-literal source)             ; read-time validation
    `(load-time-value (xml-document-literal ,source))))

(defun read-json-literal (stream sub-char arg)
  "#J\"{...}\" — VALIDATE the JSON at read time (compile-time
   FOJS0001 on malformed input), construct the XDM map/array at
   load time (hash tables are not FASL-dumpable)."
  (declare (ignore sub-char arg))
  (let ((source (read stream t nil t)))
    (check-type source string)
    (fn-ns:|parse-json| source)   ; read-time validation
    `(load-time-value (fn-ns:|parse-json| ,source))))

(named-readtables:defreadtable :xdm-syntax
  (:merge :xpath-values)                      ; value tier: #$
  (:dispatch-macro-char #\# #\? #'read-xpath-expression)
  (:dispatch-macro-char #\# #\X #'read-xml-literal)
  (:dispatch-macro-char #\# #\J #'read-json-literal))

;; DO NOT install globally — (named-readtables:in-readtable :xdm-syntax)
;; per file, exactly like :xpath-values.

;;; ------------------------------------------------------------------
;;; Composition control across the boundary
;;; ------------------------------------------------------------------

(defun xdm-compose (&rest fns)
  "Compose callables RIGHT TO LEFT across the boundary: each stage
   may be a CL function, an XPath function item, a map, or an
   array — everything routes through coerce-to-xpath-function (the
   hof-callback door), so the boundary conversions happen at the
   junctions and the composition obeys the same law table as
   everything else. (xdm-compose f #?\"expr\" g) is a Kleisli-ish
   pipeline with the crossings inserted, not hand-written."
  (let ((chain (mapcar #'cl-xml-vocabularies/fn:coerce-to-xpath-function
                       fns)))
    (lambda (&rest args)
      (let ((value (apply (car (last chain)) args)))
        (dolist (f (rest (reverse chain)) value)
          (setf value (funcall f value)))))))
