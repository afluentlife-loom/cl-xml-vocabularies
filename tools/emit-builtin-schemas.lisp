;;;; tools/emit-builtin-schemas.lisp — the schemas a processor is expected
;;;; to KNOW, extracted from the specifications that publish them.
;;;;
;;;; Usage (cold image, FROM THE PROJECT ROOT):
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --eval '(load "tools/emit-builtin-schemas.lisp")' \
;;;;        --eval '(builtin-schemas:emit)'
;;;;   ;; and to check the shipped copies are what the specs say:
;;;;   --eval '(builtin-schemas:check)'
;;;;
;;;; A query names a schema namespace with no location as a matter of
;;;; course — `import schema default element namespace
;;;; "http://www.w3.org/2005/xpath-functions"' is how QT3 validates
;;;; fn:json-to-xml's output — so the processor must have the schema
;;;; itself. F&O 3.1 reproduces it whole in appendix C.2; this tool takes
;;;; it from there (spec-queries' :section-pre) rather than copying a
;;;; file from a test corpus, so its provenance is the specification.
;;;; xml.xsd (src/xsd/, 2026-09-03) predates this tool and is a copy.

(defpackage #:builtin-schemas
  (:use #:cl)
  (:export #:emit #:check #:*schemas*))

(in-package #:builtin-schemas)

(defparameter *schemas*
  '(("src/xsd/schema-for-json.xsd" :fn-31 "schema-for-json")
    ;; the schema F&O 3.1 publishes for fn:analyze-string's result
    ;; (XSD:ANALYZE-STRING-SCHEMA-PATHNAME); added 2026-10-10
    ("src/xsd/schema-for-analyze-string.xsd" :fn-31 "schema-for-analyze-string")
    ;; …and the draft's, F&O 4.0 D.1, for a 4.0 result: its match-type
    ;; admits fn:lookahead-group (XSD:ANALYZE-STRING-SCHEMA-PATHNAME under
    ;; :|4.0|); added 2026-10-29 (internal record of 2026-10-29 S6)
    ("src/xsd/schema-for-analyze-string-40.xsd" :fn-40 "schema-for-analyze-string")
    ;; the schema F&O 4.0 (the 15 September 2026 draft, appendix D.3)
    ;; publishes for fn:csv-to-xml's result (XSD:CSV-SCHEMA-PATHNAME);
    ;; added 2026-10-12
    ("src/xsd/schema-for-csv.xsd" :fn-40 "schema-for-csv"))
  "(SHIPPED-PATH SPEC ANCHOR): the file, and the spec section whose
   <pre> it is.")

(defun root () (asdf:system-source-directory :cl-xml-vocabularies))

(defun ensure-spec-queries ()
  (unless (find-package "SPEC-QUERIES")
    (load (merge-pathnames "tools/spec-queries.lisp" (root)))))

(defun extracted (spec anchor)
  "The schema text the SPEC publishes under ANCHOR, with the trailing
   whitespace of the <pre> trimmed to one newline."
  (ensure-spec-queries)
  (let ((text (funcall (find-symbol "QUERY" "SPEC-QUERIES") :section-pre spec :id anchor)))
    (when (or (null text) (zerop (length text)))
      (error "builtin-schemas: ~a has no <pre> under #~a" spec anchor))
    (format nil "~a~%" (string-right-trim '(#\Space #\Tab #\Newline #\Return) text))))

(defun emit ()
  "Write every shipped schema from its specification."
  (loop for (path spec anchor) in *schemas*
        for file = (merge-pathnames path (root))
        do (with-open-file (o file :direction :output :if-exists :supersede
                                   :external-format :utf-8)
             (write-string (extracted spec anchor) o))
           (format t "~&emitted ~a~%" path)))

(defun check (&key (verbose t))
  "(values pass fail): each shipped schema is byte-identical to a fresh
   extraction."
  (let ((pass 0) (fail 0))
    (loop for (path spec anchor) in *schemas*
          for file = (merge-pathnames path (root))
          for ok = (and (probe-file file)
                        (string= (uiop:read-file-string file :external-format :utf-8)
                                 (extracted spec anchor)))
          do (if ok (incf pass) (incf fail))
             (when verbose
               (format t "~&  ~:[FAIL~;ok  ~]  ~a~:[ — STALE: regenerate with (builtin-schemas:emit)~;~]~%"
                       ok path ok)))
    (values pass fail)))
