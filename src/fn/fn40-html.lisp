;;;; fn40-html.lisp — fn:parse-html (spec:fn-40#func-parse-html “fn:parse-html”) and fn:html-doc
;;;; (spec:fn-40#func-html-doc “fn:html-doc”), the FRONT DOOR over the HTML-parser seam.
;;;;
;;;; WHICH DRAFT. specs/functions-and-operators-40.xml, the QT4 CG Editor's
;;;; Draft of 15 September 2026. Its options for fn:parse-html are
;;;; `encoding' and `fail-on-error'; it names no `method' or
;;;; `html-version' option, and `include-template-content' only inside a
;;;; note of spec:fn-40#html-parent-accessor “parent Accessor” that refers to `html-parser-options', which the
;;;; draft does not define.
;;;;
;;;; THE DOOR. Both functions reach an HTML parser through DOM:PARSE-HTML-
;;;; DOCUMENT alone (src/dom/html-parser.lisp), which dispatches on
;;;; DOM:*HTML-PARSER*; the parser in use today is cl-html5-parser
;;;; (src/dom/html5-xdm.lisp). Neither function knows which parser that is.
;;;;
;;;; In its own system, cl-xml-vocabularies/html, because the backend's
;;;; library is an optional dependency (cl-xml-vocabularies/dom-html5): the
;;;; functions exist exactly when a parser does, and are otherwise unknown
;;;; (XPST0017) rather than present and failing.

(in-package #:cl-xml-vocabularies/fn)

(defparameter +parse-html-options+ '("encoding" "fail-on-error")
  "The options spec:fn-40#func-parse-html “fn:parse-html” describes for fn:parse-html.")

(defun %parse-html-input (value)
  "The one item of VALUE as the seam takes it: a string `first encoded
   using UTF-8' in principle, so passed as characters — with a leading
   U+FEFF stripped, `since it might otherwise lead to an incorrect encoding
   inference' — or the octets of an xs:hexBinary or xs:base64Binary; NIL
   for the empty sequence. Anything else is err:XPTY0004."
  (let ((item (if (and (consp value) (null (cdr value))) (car value) value)))
    (cond ((null item) nil)
          ((consp item)
           (coded-error "err:XPTY0004 — fn:parse-html: a sequence of ~d items where one is required" (length item)))
          ((or (xt:hex-binary-p item) (xt:base64-binary-p item)) (xt:binary-octets item))
          ((stringp (xt:unwrap item))
           (let ((s (xt:unwrap item)))
             (if (and (plusp (length s)) (char= (char s 0) (code-char #xFEFF))) (subseq s 1) s)))
          (t (coded-error "err:XPTY0004 — fn:parse-html: ~s is not an xs:string, xs:hexBinary or xs:base64Binary" item)))))

(defun fn:|parse-html| (value &optional options)
  "fn:parse-html($value as (xs:string | xs:hexBinary | xs:base64Binary)?,
   $options as map(*)? := {}) as document-node(*:html)?  (spec:fn-40#func-parse-html “fn:parse-html”)

   `If $value is the empty sequence, the function returns the empty
   sequence.' Otherwise the input, with the options `encoding' and
   `fail-on-error', goes through the seam (DOM:PARSE-HTML-DOCUMENT) to the
   HTML parser in use, which answers the XDM tree of spec:fn-40#html-xdm-mapping “XDM Mapping from HTML DOM Nodes”."
  (let ((input (%parse-html-input value))
        (options (%options-map options +parse-html-options+ "fn:parse-html")))
    (when input
      (cl-xml-vocabularies/dom:parse-html-document
       input
       :encoding (%option-string options "encoding" "fn:parse-html")
       :fail-on-error (%option-boolean options "fail-on-error" "fn:parse-html" nil)))))

(defun fn:|html-doc| (source &optional options)
  "fn:html-doc($source as xs:string?, $options as map(*)? := {})
   as document-node(*:html)?  (spec:fn-40#func-html-doc “fn:html-doc”)

   `The effect of the two-argument function call fn:html-doc($H, $M) is
   equivalent to the function composition fn:unparsed-binary($H) =>
   fn:parse-html($M).' — written as that composition."
  (let ((octets (fn:|unparsed-binary| source)))
    (and octets (fn:|parse-html| octets options))))

;; The version gate computed its 4.0-only set from the functions defined
;; when it was first asked; these two may be defined after that — this
;; system is optional and can load late — so the set is computed again
;; (EVAL:FORGET-FN-40-ONLY-SYMBOLS) and fn:parse-html stays unknown under 3.1.
(cl-xml-vocabularies/eval::forget-fn-40-only-symbols)
