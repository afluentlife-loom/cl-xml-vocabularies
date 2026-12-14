;;;; tools/emit-rust-bench-ir.lisp — the fixed expressions of internal record of 2026-10-26's
;;;; benchmark (S4), parsed by the engine and written as the wire form.
;;;;
;;;; The Rust evaluator has no parser: the CL engine is its front end, and
;;;; the wire form is tools/emit-qt3-cases.lisp's IR->JSON, called here, not
;;;; copied — and that file is not edited (another queue is widening it).
;;;; Each expression reads one document (the catalog the benchmark builds),
;;;; so constant folding cannot remove it: paths, predicates, comparisons,
;;;; arithmetic and function calls that depend on the context.
;;;;
;;;; Usage (from the checkout root):
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --load tools/emit-rust-bench-ir.lisp \
;;;;        --eval '(cl-xml-vocabularies/rust-bench-ir:emit #p"OUT.json")'

(load (merge-pathnames "emit-qt3-cases.lisp" (directory-namestring *load-truename*)))

(defpackage #:cl-xml-vocabularies/rust-bench-ir
  (:use #:cl)
  (:export #:emit #:*expressions*))

(in-package #:cl-xml-vocabularies/rust-bench-ir)

(defparameter *expressions*
  '(("count-books" "count(//item[category = 'books'])")
    ("sum-prices" "sum(//item/@price)")
    ("expensive-ids" "//item[@price > 900]/@id")
    ("even-titles" "//item[position() mod 2 = 0]/title")
    ("last-per-section" "//section/item[last()]/title")
    ("discounted" "(//item/@price ! (. * 0.9))[. gt 850]")
    ("first-title-upper" "upper-case(string(/catalog/section[1]/item[1]/title))")
    ("titles-with-7" "count(//item[contains(title, '7')])")
    ("sibling-of-i500" "/catalog/section/item[@id = 'i500']/following-sibling::item[1]/title")
    ("ancestors" "count(//title[. = 'Title 250']/ancestor::node())"))
  "Name and XPath text of each benchmark expression.")

(defun emit (output)
  "Write *EXPRESSIONS* as a JSON array of {name, expr, ir} to OUTPUT."
  (with-open-file (out output :direction :output :if-exists :supersede
                              :if-does-not-exist :create :external-format :utf-8)
    (format out "[~%~{~a~^,~%~}~%]~%"
            (mapcar (lambda (e)
                      (destructuring-bind (name expr) e
                        (format nil "{\"name\":~a,\"expr\":~a,\"ir\":~a}"
                                (cl-xml-vocabularies/qt3-export::json-string name)
                                (cl-xml-vocabularies/qt3-export::json-string expr)
                                (cl-xml-vocabularies/qt3-export::ir->json
                                 (cl-xml-vocabularies/parser:parse-xpath expr)))))
                    *expressions*)))
  (format t "~&wrote ~a expressions to ~a~%" (length *expressions*) output))
