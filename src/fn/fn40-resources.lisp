;;;; fn40-resources.lisp — fn:unparsed-binary (spec:fn-40#func-unparsed-binary “fn:unparsed-binary”), fn:csv-doc
;;;; (spec:fn-40#func-csv-doc “fn:csv-doc”) and fn:message (spec:fn-40#func-message “fn:message”).
;;;;
;;;; WHICH DRAFT. specs/functions-and-operators-40.xml, the QT4 CG Editor's
;;;; Draft of 15 September 2026. The two readers go through the one
;;;; resolver fn:unparsed-text uses, RETRIEVE-RESOURCE.

(in-package #:cl-xml-vocabularies/fn)

(defun fn:|unparsed-binary| (source)
  "fn:unparsed-binary($source as xs:string?) as xs:base64Binary?
   (spec:fn-40#func-unparsed-binary “fn:unparsed-binary”)

   `If the $source argument is the empty sequence, the function returns
   the empty sequence.' Otherwise `an atomic item of type xs:base64Binary
   containing the binary representation of the resource retrieved using
   the URI' — the octets RETRIEVE-RESOURCE gives, undecoded. err:FOUT1170
   `if the $source argument contains a fragment identifier, or if it
   cannot be resolved to an absolute URI …, or if it cannot be used to
   retrieve the binary representation of a resource'."
  (let ((item (if (and (consp source) (null (cdr source))) (car source) source)))
    (when item
      (let ((uri (to-xpath-string item)))
        (when (find #\# uri)
          (error "err:FOUT1170 — fn:unparsed-binary: ~a has a fragment identifier" uri))
        (let ((resource (handler-case (retrieve-resource uri)
                          ;; the trust door's refusal is its own FODC0016,
                          ;; not a resource that cannot be read (internal record of 2026-11-09's
                          ;; DOM:PATH-UNTRUSTED; internal record of 2026-11-15: QT4
                          ;; fn-load-xquery-module-600, -602)
                          (cl-xml-vocabularies/dom:path-untrusted (c) (error c))
                          (error () nil))))
          (unless resource
            (error "err:FOUT1170 — fn:unparsed-binary: cannot retrieve ~a" uri))
          (xt:make-base64-binary
           (coerce (resource-octets resource) '(simple-array (unsigned-byte 8) (*)))))))))

(defun fn:|csv-doc| (source &optional options)
  "fn:csv-doc($source as xs:string?, $options as map(*)? := {})
   as fn:parsed-csv-structure-record?  (spec:fn-40#func-csv-doc “fn:csv-doc”)

   `The effect of the two-argument function call fn:csv-doc($H, $M) is
   equivalent to the function composition fn:unparsed-text($H) =>
   fn:parse-csv($M)', and it is written as that. `If $source is the empty
   sequence, the function returns the empty sequence.' `The function may
   raise any error defined for the fn:unparsed-text or fn:parse-csv
   functions.' Its options' refusals name fn:csv-doc, the function called (*CSV-FUNCTION*,
   which fn:parse-csv reads; internal record of 2026-12-07) — fn:parse-csv's name until then."
  (let ((item (if (and (consp source) (null (cdr source))) (car source) source))
        (*csv-function* "fn:csv-doc"))
    (if item
        (fn:|parse-csv| (fn:|unparsed-text| item) options)
        ;; the options are still checked
        (progn (fn:|parse-csv| "" options) nil))))

(defun fn:|message| (input &optional label)
  "fn:message($input as item()*, $label as xs:string? := ())
   as empty-sequence()  (spec:fn-40#func-message “fn:message”)

   `Similar to fn:trace, the values of $input … and $label (if non-empty)
   may be output to an implementation-defined destination' — fn:trace's,
   *TRACE-OUTPUT* — and, `In contrast to fn:trace, the function returns
   the empty sequence.' `Any serialization of the implementation's log
   output must not raise an error': the value is printed, not serialized."
  (let ((label (if (and (consp label) (null (cdr label))) (car label) label)))
    (ignore-errors
     (format *trace-output* "~&[message~@[ ~A~]] ~S~%"
             (and label (plusp (length (to-xpath-string label))) (to-xpath-string label))
             input)))
  nil)
