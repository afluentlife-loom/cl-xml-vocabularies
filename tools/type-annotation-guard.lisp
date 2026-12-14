;;;; type-annotation-guard.lisp — the type column's representation laws.
;;;;
;;;; Schema-aware slice 1 (narrative/schema-aware-2026-08): the
;;;; scaffold and the piece table carry a lazily-allocated
;;;; type-annotation column beside their name tables. Nothing in the
;;;; evaluator consumes it yet, so no conformance suite can see it;
;;;; these checks pin the REPRESENTATION so the consumers (slices
;;;; 3-4) land on the semantics this slice declared:
;;;;
;;;;   - unvalidated defaults: xs:untyped elements, xs:untypedAtomic
;;;;     attributes and text, nil for kinds with no annotation —
;;;;     answered by EVERY backend through the one generic;
;;;;   - an annotation sticks to its record and to nothing else;
;;;;   - the type table interns once per distinct type;
;;;;   - the piece column survives records appended after it exists.

(unless (find-package "CL-XML-VOCABULARIES/DOM")
  (asdf:load-system "cl-xml-vocabularies/dom"))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;; The oracle side parses with cxml-stp and reads it through the STP
;; navigator backend: declared here since 2026-10-02, when /impl stopped
;; bringing cxml-stp (narrative/stp-out-of-core-2026-10).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/dom-stp"))

(defpackage #:type-annotation-guard
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom))
  (:export #:check))

(in-package #:type-annotation-guard)

(defun check (&key verbose)
  (declare (ignore verbose))
  (let ((pass 0) (fail 0))
    (flet ((is (label got want)
             (if (equal got want)
                 (incf pass)
                 (progn (incf fail)
                        (format t "~&  TYPE-ANNOTATION ~A: got ~S, want ~S~%"
                                label got want)))))
      (let* ((xs nav:+xs-uri+)
             (untyped (cons xs "untyped"))
             (untyped-atomic (cons xs "untypedAtomic")))
        ;; Scaffold: defaults, stick, isolation, interning.
        (let* ((doc (nav:scaffold-parse "<d a='1'><i>5</i><i>6</i></d>"))
               (root (nav:document-element doc))
               (kids (nav:child-nodes root)))
          (is "scaffold element default" (nav:type-annotation root) untyped)
          (is "scaffold attribute default"
              (nav:type-annotation (first (nav:attributes root))) untyped-atomic)
          (is "scaffold text default"
              (nav:type-annotation (first (nav:child-nodes (first kids))))
              untyped-atomic)
          (is "document node has none" (nav:type-annotation doc) nil)
          (nav:annotate-slice-node (first kids) xs "integer")
          (is "annotation sticks" (nav:type-annotation (first kids))
              (cons xs "integer"))
          (is "sibling keeps default" (nav:type-annotation (second kids)) untyped)
          (nav:annotate-slice-node (second kids) xs "integer")
          (is "interned once"
              (fill-pointer (nav::sd-type-names (nav::sn-document (first kids))))
              2))
        ;; Piece: the growth path.
        (let ((builder (nav:make-piece-builder)))
          (nav:pb-start-element builder nil "doc" nil)
          (nav:pb-start-element builder nil "when" nil)
          (nav:pb-append-text builder "2026-08-14")
          (let* ((root (nav:piece-builder-root builder))
                 (when-node (first (nav:child-nodes
                                    (first (nav:child-nodes root))))))
            (nav:annotate-piece-node when-node xs "date")
            (nav:pb-end-element builder)
            (nav:pb-start-element builder nil "more" nil)
            (nav:pb-end-element builder)
            (nav:pb-end-element builder)
            (is "piece annotation sticks mid-build"
                (nav:type-annotation when-node) (cons xs "date"))
            (is "post-column record keeps default"
                (nav:type-annotation (second (nav:child-nodes
                                              (first (nav:child-nodes root)))))
                untyped)))
        ;; Every OTHER backend answers the defaults through the generic.
        (is "stp element default"
            (nav:type-annotation (cxml-stp:make-element "x")) untyped)))
    (format t "~&type-annotation-guard: ~D pass, ~D fail~%" pass fail)
    (values pass fail)))
