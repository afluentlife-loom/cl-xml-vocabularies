;;;; evaluate-guard.lisp — xsl:evaluate's contract, pinned.
;;;;
;;;; The suite's evaluate set is the broad measure (22 passing at
;;;; guard-writing, 20 named fails as the frontier); this pins what
;;;; v1 committed to: the dynamic string parses and evaluates with
;;;; the DECLARATION's namespaces, its own focus (absent unless
;;;; context-item= supplies one), its own variables (with-param
;;;; children), XTDE3160 for a string that does not parse, XTTE3210
;;;; for a context-item of more than one item.

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))

(defpackage #:evaluate-guard
  (:use #:cl)
  (:local-nicknames (#:xslt #:cl-xml-vocabularies/xslt))
  (:export #:check))

(in-package #:evaluate-guard)

(defun run (sheet src)
  ;; The guard's positive cases are a trusted caller — dynamic
  ;; evaluation is DEFAULT-DISABLED (see *dynamic-evaluation-enabled*)
  ;; and the guard both enables it here and pins the default below.
  (handler-case
      (values (let ((xslt:*dynamic-evaluation-enabled* t))
                (xslt:transform-string sheet src))
              nil)
    (error (c) (values nil (princ-to-string c)))))

(defun run-untrusted (sheet src)
  "As an UNCONFIGURED caller would: no enablement."
  (handler-case (values (xslt:transform-string sheet src) nil)
    (error (c) (values nil (princ-to-string c)))))

(defun sheet (body)
  (format nil "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" ~
               xmlns:w=\"urn:w\" version=\"3.0\">~
               <xsl:template match=\"/\"><o>~a</o></xsl:template>~
               </xsl:stylesheet>" body))

(defun check (&key verbose)
  (declare (ignore verbose))
  (let ((pass 0) (fail 0))
    (flet ((is (label ok)
             (if ok (incf pass)
                 (progn (incf fail)
                        (format t "~&  EVALUATE ~A failed~%" label)))))
      (multiple-value-bind (out e) (run (sheet "<xsl:evaluate xpath=\"'2+3'\"/>") "<d/>")
        (is "literal arithmetic" (and (null e) (search ">5<" out))))
      (multiple-value-bind (out e)
          (run (sheet "<xsl:evaluate xpath=\"'count(//i)'\" context-item=\".\"/>")
               "<d><i/><i/></d>")
        (is "context-item supplies the focus" (and (null e) (search ">2<" out))))
      (multiple-value-bind (out e)
          (run (sheet "<xsl:evaluate xpath=\"'$x * 2'\"><xsl:with-param name=\"x\" select=\"21\"/></xsl:evaluate>")
               "<d/>")
        (is "with-param becomes a variable" (and (null e) (search ">42<" out))))
      (multiple-value-bind (out e)
          (run (sheet "<xsl:evaluate xpath=\"'count(//w:i)'\" context-item=\".\"/>")
               "<d xmlns:w=\"urn:w\"><w:i/></d>")
        (is "declaration namespaces reach the dynamic expression"
            (and (null e) (search ">1<" out))))
      (multiple-value-bind (out e) (run (sheet "<xsl:evaluate xpath=\"'1 +'\"/>") "<d/>")
        (declare (ignore out))
        (is "non-parsing string is XTDE3160" (and e (search "XTDE3160" e))))
      (multiple-value-bind (out e)
          (run (sheet "<xsl:evaluate xpath=\"'1'\" context-item=\"(1,2)\"/>") "<d/>")
        (declare (ignore out))
        (is "two-item context-item is XTTE3210" (and e (search "XTTE3210" e))))
      ;; The security default: an unconfigured caller gets XTDE3175,
      ;; not an evaluation. David's call, 2026-08-14 — the capability
      ;; is granted at the trust boundary, never assumed.
      (multiple-value-bind (out e)
          (run-untrusted (sheet "<xsl:evaluate xpath=\"'2+3'\"/>") "<d/>")
        (declare (ignore out))
        (is "disabled by default is XTDE3175" (and e (search "XTDE3175" e)))))
    (format t "~&evaluate-guard: ~D pass, ~D fail~%" pass fail)
    (values pass fail)))
