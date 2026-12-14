;;;; check-map.lisp — the door of tools/perception/check-map.xsl, the compilation report's
;;;; check EXTENDED to a subsystem map (tools/perception/map.rnc), and of the map's two
;;;; transforms: place-levels.xsl (the control levels stamped onto a found map) and
;;;; map-to-lisp.xsl (the map's XSLT words in Common Lisp's). Outside src/: it needs the
;;;; engine and the compilation-report system loaded, and changes neither.
;;;;
;;;;   (perception-check:check-map OBSERVATION MAP :profile PROFILE)
;;;;      the observations of a map against what was observed at its doors: the comparison,
;;;;      mixing of the two budgets, the proposals, and a deployment frame's readiness;
;;;;   (perception-check:check-report REPORT REFERENCE)
;;;;      a compilation report against a reference, through the same stylesheet: exactly
;;;;      check.xsl's answer.
;;;; Each argument is a document's text, a pathname, or a parsed document node. Both answer
;;;; with the text of an observations document and never a verdict.

(defpackage #:perception-check
  (:use #:cl)
  (:export #:check-map #:check-report #:check-map-stylesheet #:place-levels #:map-to-lisp))

(in-package #:perception-check)

(defvar *check-map-stylesheet* nil "check-map.xsl, parsed once (CHECK-MAP-STYLESHEET).")

(defun check-map-stylesheet ()
  "tools/perception/check-map.xsl parsed (once per image); it imports check.xsl by a relative
   href, resolved against its own file."
  (or *check-map-stylesheet*
      (setf *check-map-stylesheet*
            (cl-xml-vocabularies/xslt:parse-stylesheet-file
             (asdf:system-relative-pathname "cl-xml-vocabularies" "tools/perception/check-map.xsl")))))

(defun document (x)
  "X — a document's text, a pathname, or a node already parsed — as a document node."
  (etypecase x
    (string (cl-xml-vocabularies/dom:parse-xml x))
    (pathname (cl-xml-vocabularies/dom:parse-xml (uiop:read-file-string x)))
    (t x)))

(defun check-map (observation map &key profile)
  "The observations of MAP against OBSERVATION (and PROFILE's frame when given), as text."
  (cl-xml-vocabularies/xslt:transform-to-string
   (check-map-stylesheet) (document observation)
   :parameters (append (list (cons "map" (document map)))
                       (and profile (list (cons "profile" (document profile)))))))

(defun check-report (report reference)
  "REPORT against REFERENCE through check-map.xsl, which hands a compilation report to the
   check.xsl it imports: the reference loaded by LOAD-REFERENCE first, as CHECK-REPORT does,
   so a loosening reference is refused the same way."
  (cl-xml-vocabularies/xslt:transform-to-string
   (check-map-stylesheet) (document report)
   :parameters (list (cons "reference" (cl-xml-vocabularies/compilation-report::load-reference reference)))))

(defun perception-stylesheet (name)
  "tools/perception/NAME parsed, once per image."
  (let ((key (intern (string-upcase name) :keyword)))
    (or (get key 'perception-stylesheet)
        (setf (get key 'perception-stylesheet)
              (cl-xml-vocabularies/xslt:parse-stylesheet-file
               (asdf:system-relative-pathname "cl-xml-vocabularies"
                                              (concatenate 'string "tools/perception/" name)))))))

(defun place-levels (map levels)
  "MAP as the finder wrote it (map.rnc 0.1) with LEVELS (tools/perception/levels.xml) stamped
   on: the map of map.rnc 0.2, as text (place-levels.xsl)."
  (cl-xml-vocabularies/xslt:transform-to-string
   (perception-stylesheet "place-levels.xsl") (document map)
   :parameters (list (cons "levels" (document levels)))))

(defun map-to-lisp (map)
  "MAP (map.rnc 0.2) in Common Lisp's words, as text (map-to-lisp.xsl): a dictionary lookup,
   with every word that has no Common Lisp term written as such (decision of 2026-12-12)."
  (cl-xml-vocabularies/xslt:transform-to-string
   (perception-stylesheet "map-to-lisp.xsl") (document map)))
