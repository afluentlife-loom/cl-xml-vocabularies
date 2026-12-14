;;;; probe-untyped-atomic.lisp — is xs:untypedAtomic a type here, or a string?
;;;;
;;;; Ten statements the XDM makes about the difference between
;;;; xs:untypedAtomic and xs:string, asked of the engine:
;;;;
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;     --eval '(asdf:load-system :cl-xml-vocabularies/impl)' \
;;;;     --load tools/probe-untyped-atomic.lisp
;;;;
;;;; It began as the instrument for deciding whether to distinguish the
;;;; two types at all (the answer was yes, at a measured cost of zero).
;;;; Kept because it does not assert: it REPORTS, and the rows still
;;;; wrong are the agenda — a bare xs:string is still accepted in
;;;; arithmetic and order comparisons where XPTY0004 is required.

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  ;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a
  ;; system loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(load-without-reload:load-without-reload :cl-xml-vocabularies/impl)
(in-package :cl-user)
(defun ev (expr src)
  (handler-case
      (cl-xml-vocabularies/xslt:transform-string
       (coerce (format nil "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:xs='http://www.w3.org/2001/XMLSchema'><xsl:output method='text'/><xsl:template match='/'><xsl:value-of select=\"~a\"/></xsl:template></xsl:stylesheet>" expr)
               '(simple-array character (*)))
       (coerce src '(simple-array character (*))))
    (error (c) (let ((s (princ-to-string c)))
                 (format nil "ERR ~a" (subseq s 0 (min 34 (length s))))))))
(format t "~&~%   what the spec says            expr                                  engine~%")
(dolist (row '(("untyped IS untypedAtomic  T" "data(/a) instance of xs:untypedAtomic" "<a>5</a>")
               ("untyped is NOT xs:string  F" "data(/a) instance of xs:string" "<a>5</a>")
               ("literal IS xs:string      T" "'5' instance of xs:string" "<a>5</a>")
               ("untyped + 1 = 6           6" "data(/a) + 1" "<a>5</a>")
               ("string + 1 = XPTY0004   ERR" "'5' + 1" "<a>5</a>")
               ("untyped < 10           true" "data(/a) lt 10" "<a>5</a>")
               ("string lt 10 = XPTY0004 ERR" "'5' lt 10" "<a>5</a>")
               ("untyped eq string      true" "data(/a) eq '5'" "<a>5</a>")
               ("count untyped in seq      1" "count(data(/a))" "<a>5</a>")
               ("node()/string() IS string T" "string(/a) instance of xs:string" "<a>5</a>")))
  (format t "~&   ~28a  ~40a  ~a~%" (first row) (second row) (ev (second row) (third row))))
