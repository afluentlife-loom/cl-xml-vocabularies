;;;; tools/xlink-rules-report.lisp — standalone numbers for
;;;; src/xlink/rules.xml, the XLink 1.1 rule catalogue
;;;; tools/xlink-rules.xsl extracts.
;;;;
;;;; NOT A GATE SUITE YET — matching the XQuery reader pilot's own
;;;; position (backlog_spec_to_code_pipeline.md): a ratchet would
;;;; assert a stability this first cut has not earned. Call
;;;; (xlink-rules-report:report) from a REPL with cl-xml-vocabularies/
;;;; impl already loaded (needs cl-xml-vocabularies/dom for
;;;; nav:parse-xml).
;;;;
;;;; WHAT IT CHECKS. Every <edge to="X"/> in the anchor-graph must
;;;; resolve to SOMETHING, or the extraction is quietly emitting a
;;;; typo — the reltable-closure discipline
;;;; (feedback_spec_prose_extraction.md) applied to a graph smaller
;;;; than the XQuery pilot's, and honestly scoped to it: this file
;;;; extracts 7 constraints + 9 attribute values + 1 keyword
;;;; definition, not the whole REC's glossary or bibliography, so a
;;;; target outside that set is checked against the 33 SECTION
;;;; anchors sections-derived.lisp already carries for :xlink-11
;;;; (from the acquisition) and, failing that, reported as
;;;; UNRESOLVED rather than assumed fine.

(defpackage #:xlink-rules-report
  (:use #:cl)
  (:export #:report))

(in-package #:xlink-rules-report)

(defparameter *rules-path*
  (merge-pathnames "src/xlink/rules.xml"
                    (asdf:system-source-directory :cl-xml-vocabularies)))

(defun local-ids (doc)
  "Every id this artefact itself defines: constraint/@id, value/@id,
   keyword-definition/@id."
  (let (ids)
    (labels ((walk (n)
               (when (eq (cl-xml-vocabularies/dom:node-type n) :element)
                 (when (member (cl-xml-vocabularies/dom:local-name n)
                                '("constraint" "value" "keyword-definition")
                                :test #'string=)
                   (dolist (a (cl-xml-vocabularies/dom:attributes n))
                     (when (string= (cl-xml-vocabularies/dom:local-name a) "id")
                       (push (cl-xml-vocabularies/dom:string-value a) ids)))))
               (dolist (c (cl-xml-vocabularies/dom:child-nodes n)) (walk c))))
      (walk (cl-xml-vocabularies/dom:document-element doc)))
    ids))

(defun section-ids ()
  "The 33 section anchors xlink-11-acquisition-2026-09 derived into
   sections-derived.lisp, read from the live table rather than
   re-parsing the spec — one source of truth. *DERIVED-SECTION-TITLES*
   is one flat list of (spec-keyword row...) groups, each row
   (number anchor title)."
  (let ((rows (cdr (assoc :xlink-11
                          cl-xml-vocabularies/spec-cohesion::*derived-section-titles*
                          :test #'eq))))
    (mapcar #'second rows)))

(defun edges (doc)
  (let (result)
    (labels ((walk (n)
               (when (and (eq (cl-xml-vocabularies/dom:node-type n) :element)
                          (string= (cl-xml-vocabularies/dom:local-name n) "edge"))
                 (let (from to)
                   (dolist (a (cl-xml-vocabularies/dom:attributes n))
                     (cond ((string= (cl-xml-vocabularies/dom:local-name a) "from")
                            (setf from (cl-xml-vocabularies/dom:string-value a)))
                           ((string= (cl-xml-vocabularies/dom:local-name a) "to")
                            (setf to (cl-xml-vocabularies/dom:string-value a)))))
                   (push (cons from to) result)))
               (dolist (c (cl-xml-vocabularies/dom:child-nodes n)) (walk c))))
      (walk (cl-xml-vocabularies/dom:document-element doc)))
    (nreverse result)))

(defun count-elements (doc local-name)
  (let ((n 0))
    (labels ((walk (x)
               (when (and (eq (cl-xml-vocabularies/dom:node-type x) :element)
                          (string= (cl-xml-vocabularies/dom:local-name x) local-name))
                 (incf n))
               (dolist (c (cl-xml-vocabularies/dom:child-nodes x)) (walk c))))
      (walk (cl-xml-vocabularies/dom:document-element doc)))
    n))

(defun report ()
  (let* ((text (with-open-file (s *rules-path* :external-format :utf-8)
                 (let ((str (make-string (file-length s))))
                   (subseq str 0 (read-sequence str s)))))
         (doc (cl-xml-vocabularies/dom:parse-xml text))
         (local (local-ids doc))
         (sections (ignore-errors (section-ids)))
         (all-edges (edges doc))
         (unresolved (remove-if (lambda (e)
                                   (or (member (cdr e) local :test #'string=)
                                       (member (cdr e) sections :test #'string=)))
                                 all-edges)))
    (format t "~&constraints: ~D~%" (count-elements doc "constraint"))
    (format t "value-semantics entries: ~D~%" (count-elements doc "value"))
    (format t "keyword-definitions: ~D~%" (count-elements doc "keyword-definition"))
    (format t "local ids: ~D~%" (length local))
    (format t "section ids known (from sections-derived.lisp): ~D~%" (length sections))
    (format t "edges total: ~D~%" (length all-edges))
    (format t "edges resolving to a LOCAL id: ~D~%"
            (count-if (lambda (e) (member (cdr e) local :test #'string=)) all-edges))
    (format t "edges resolving to a SECTION id: ~D~%"
            (count-if (lambda (e) (member (cdr e) sections :test #'string=)) all-edges))
    (format t "edges UNRESOLVED (neither local nor a known section): ~D~%"
            (length unresolved))
    (dolist (e unresolved)
      (format t "  ~A -> ~A~%" (car e) (cdr e)))
    (values (length all-edges) (length unresolved))))
