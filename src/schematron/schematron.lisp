;;;; src/schematron/schematron.lisp — the driver of the three stages
;;;; (include.xsl → expand.xsl → compile.xsl) and of the stylesheet they
;;;; produce. Everything Schematron MEANS lives in the stylesheets; this file
;;;; only runs them, and turns any refusal along the way — a stage's own
;;;; fn:error, or the engine rejecting the generated stylesheet — into one
;;;; SCHEMATRON-ERROR naming the stage.

(in-package #:cl-xml-vocabularies/schematron)

(define-condition schematron-error (error)
  ((stage :initarg :stage :reader schematron-error-stage)
   (cause :initarg :cause :reader schematron-error-cause))
  (:report (lambda (c s) (format s "Schematron schema error (~(~a~)): ~a"
                                 (schematron-error-stage c) (schematron-error-cause c)))))

(defparameter *stage-files* '(:include "include.xsl" :expand "expand.xsl" :compile "compile.xsl"))

(defvar *stages* (host:make-hash-table* :synchronized t)
  "Stage keyword -> a list of (READING-PROFILE . compiled stylesheet), one
   per profile it was asked under (STAGE), each compiled on first use. Synchronized:
   two threads compiling their first schemas fill it at once, and an
   unsynchronized table so written is corrupted (internal record of 2026-11-24).")

(defun stage (key)
  "The stage KEY's stylesheet compiled under the readings in force
   (NAV:*READING-PROFILE*), compiled on first use under them. A prepared
   stylesheet runs only under the readings it was compiled under
   (READINGS-DIFFER, decision of 2026-12-11), so one compiled under another profile
   is not reused: each profile that reads differently (NAV:SAME-READINGS-P)
   has its own (internal record of 2026-12-11: xqueryx-tests runs under reading T after a suite
   had filled the cache under none)."
  (let ((profile nav:*reading-profile*))
    (cdr (or (find-if (lambda (entry) (nav:same-readings-p (car entry) profile))
                      (gethash key *stages*))
             (let ((entry (cons profile
                                (let ((path (asdf:system-relative-pathname
                                             :cl-xml-vocabularies
                                             (concatenate 'string "src/schematron/" (getf *stage-files* key)))))
                                  (xslt:compile-stylesheet (nav:parse-file-with-base-uri path))))))
               (push entry (gethash key *stages*))
               entry)))))

(defmacro refusing-as (stage &body body)
  `(handler-case (progn ,@body)
     (schematron-error (e) (error e))
     (error (e) (error 'schematron-error :stage ,stage :cause (princ-to-string e)))))

(defun run-compiled (compiled node &optional parameters)
  "NODE through COMPILED, serialized as its xsl:output says and reparsed:
   every stage hands the next an ordinary document."
  (let ((result (xslt:transform-prepared compiled node :parameters parameters :finish :raw)))
    (nav:parse-xml (coerce (xslt:serialize-result result (xslt:xslt-stylesheet-output-spec compiled) compiled)
                           '(simple-array character (*))))))

(defun run-stage (key node &optional parameters)
  (refusing-as key (run-compiled (stage key) node parameters)))

(defun as-document (schema)
  "SCHEMA as a document node: a pathname is read with its base URI, so
   include/@href and extends/@href resolve against it."
  (if (or (pathnamep schema) (stringp schema))
      (nav:parse-file-with-base-uri (pathname schema))
      schema))

(defun schematron->xslt (schema &key (phase ""))
  "The XSLT stylesheet (a document node) that SCHEMA — a Schematron schema
   document node, or a pathname — compiles to under PHASE."
  ;; the schema too is read inside a refusal — its first stage's, :include —
  ;; as VALIDATE reads its instance inside :run's
  (let* ((included (run-stage :include (refusing-as :include (as-document schema))))
         (expanded (run-stage :expand included)))
    (run-stage :compile expanded (list (cons "phase" phase)))))

(defun compile-schematron (schema &key (phase ""))
  "SCHEMA compiled, ready for VALIDATE. Signals SCHEMATRON-ERROR."
  (let ((xsl (schematron->xslt schema :phase phase)))
    (refusing-as :generated (xslt:compile-stylesheet xsl))))

(defun validate (compiled instance &key parameters)
  "The SVRL report (a document node) of INSTANCE — a document node or a
   pathname — against COMPILED. PARAMETERS, a (name . value) alist,
   override the schema's params (2025, proposal #34)."
  ;; The instance is read INSIDE the refusal: a missing or malformed file is
  ;; a SCHEMATRON-ERROR of stage :run like any other refusal of the run,
  ;; not a raw reader error (found by the Swift port, 2026-10-19).
  (refusing-as :run
    (run-compiled compiled
                  (if (or (pathnamep instance) (stringp instance))
                      (nav:parse-file-with-base-uri (pathname instance))
                      instance)
                  parameters)))

(defun svrl-valid-p (svrl)
  "No failed assertion and no successful report."
  (let ((found nil))
    (labels ((walk (n)
               (when (and (eq (nav:node-type n) :element)
                          (string= (nav:namespace-uri n) "http://purl.oclc.org/dsdl/svrl")
                          (member (nav:local-name n) '("failed-assert" "successful-report") :test #'string=))
                 (setf found t))
               (unless found (mapc #'walk (nav:child-nodes n)))))
      (walk svrl))
    (not found)))
