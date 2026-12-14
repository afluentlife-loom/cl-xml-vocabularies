;;;; reference.lisp — the REFERENCE loader (internal record of 2026-12-11, decision of 2026-12-11).
;;;;
;;;; An architect's reference (reference.rnc) holds limits per subsystem. A subsystem
;;;; may tighten an ancestor's limit and never loosen it, which is the rule XSLT 3.0
;;;; applies to visibility: xsl:accept may only reduce it (XSLT 3.0 §3.5.3.2
;;;; @accepting-components, XTSE3040) and a final component cannot be overridden
;;;; (XSLT 3.0 §3.5.3.3 @package-overriding-components, XTSE3060). XSLT makes the broken case a static
;;;; error; so does this loader: a reference whose child limit is looser than an
;;;; ancestor's does not LOAD, and the error names the limit. That is a contradiction
;;;; in a document a person wrote, not a fact about the code, so decision of 2026-12-10's
;;;; "observations, never verdicts" — which governs what the check says about the
;;;; code — is not at stake. PROVISIONAL: decision of 2026-12-11 is a starting point.

(in-package #:cl-xml-vocabularies/compilation-report)

(defparameter +reference-namespace+ "urn:cl-xml-vocabularies:compilation-reference"
  "The reference's namespace.")

(defparameter +sweeps+ '("motionless" "consuming" "free-ranging")
  "The sweeps in order, the least reach first (XSLT 3.0 §19.6).")

(define-condition reference-invalid (error)
  ((why :initarg :why :reader reference-invalid-why))
  (:report (lambda (c s)
             (format s "The reference does not load: ~a" (reference-invalid-why c))))
  (:documentation "A reference that does not parse, does not validate against
   reference.rnc, or holds a max its aspect cannot take."))

(define-condition reference-loosens (error)
  ((subsystem :initarg :subsystem :reader reference-loosens-subsystem)
   (aspect :initarg :aspect :reader reference-loosens-aspect)
   (child-max :initarg :child-max :reader reference-loosens-child-max)
   (ancestor :initarg :ancestor :reader reference-loosens-ancestor)
   (ancestor-max :initarg :ancestor-max :reader reference-loosens-ancestor-max))
  (:report (lambda (c s)
             (format s "The reference does not load: subsystem ~s's limit ~a max=~s is looser than ~
                        ~a's ~a max=~s. A subsystem may only tighten its ancestors' limits, as ~
                        xsl:accept may only reduce a component's visibility (XSLT 3.0 §3.5.3.2, ~
                        XTSE3040) and a final component cannot be overridden (XSLT 3.0 §3.5.3.3, XTSE3060). ~
                        This rule is a starting point (decision of 2026-12-11)."
                     (reference-loosens-subsystem c) (reference-loosens-aspect c)
                     (reference-loosens-child-max c)
                     (let ((a (reference-loosens-ancestor c)))
                       (if a (format nil "subsystem ~s" a) "the reference root"))
                     (reference-loosens-aspect c) (reference-loosens-ancestor-max c))))
  (:documentation "A reference whose child limit is looser than an ancestor's limit on the
   same aspect: it does not load (decision of 2026-12-11)."))

(defvar *reference-grammar* nil
  "reference.rnc, compiled once (REFERENCE-GRAMMAR).")

(defun reference-grammar ()
  "The reference grammar, reference.rnc, compiled (once per image)."
  (or *reference-grammar*
      (setf *reference-grammar*
            (rng::compile-compact (uiop:read-file-string (system-file "reference.rnc"))))))

(defun limit-rank (aspect max)
  "MAX's place on ASPECT's order, a number; NIL when ASPECT cannot take it."
  (if (string= aspect "sweep")
      (position max +sweeps+ :test #'string=)
      (and (plusp (length max)) (every #'digit-char-p max) (parse-integer max))))

(defun ref-children (elem local)
  "ELEM's child elements named LOCAL in the reference's namespace, in document order."
  (remove-if-not (lambda (n) (and (eq (nav:node-type n) :element)
                                  (string= (nav:local-name n) local)
                                  (equal (nav:namespace-uri n) +reference-namespace+)))
                 (nav:child-nodes elem)))

(defun ref-attr (elem name)
  "ELEM's unprefixed attribute NAME's value, or NIL."
  (xslt::attr-value elem nil name))

(defun check-tightens (elem ancestors)
  "Signal REFERENCE-LOOSENS for the first limit of ELEM looser than a limit on the same
   aspect of one of ANCESTORS ((name . limits) pairs, the nearest first; the root's name
   NIL); REFERENCE-INVALID for a max its aspect cannot take. Then the same for ELEM's
   subsystems, with ELEM among their ancestors."
  (let ((limits (loop for l in (ref-children elem "limit")
                      for aspect = (ref-attr l "aspect")
                      for max = (ref-attr l "max")
                      unless (limit-rank aspect max)
                        do (error 'reference-invalid
                                  :why (format nil "the limit ~a max=~s is not ~:[a count~;one of ~{~a~^, ~}~]"
                                               aspect max (string= aspect "sweep") +sweeps+))
                      collect (list aspect max (limit-rank aspect max)))))
    (dolist (l limits)
      (dolist (a ancestors)
        (dolist (al (cdr a))
          (when (and (string= (first al) (first l)) (> (third l) (third al)))
            (error 'reference-loosens
                   :subsystem (ref-attr elem "name") :aspect (first l) :child-max (second l)
                   :ancestor (car a) :ancestor-max (second al))))))
    (let ((ancestors (cons (cons (ref-attr elem "name") limits) ancestors)))
      (dolist (s (ref-children elem "subsystem"))
        (check-tightens s ancestors)))))

(defun reference-document (source)
  "SOURCE, a reference, as a document node: a document or element node as given, a
   pathname read from its file, a string read as the document's text."
  (handler-case
      (etypecase source
        (pathname (nav:parse-xml (uiop:read-file-string source)))
        (string (nav:parse-xml source))
        (t source))
    (error (e) (error 'reference-invalid :why (format nil "it does not parse: ~a" e)))))

(defun load-reference (source)
  "Load the architect's reference SOURCE (REFERENCE-DOCUMENT's kinds) and answer its
   document node, for CHECK-REPORT. It must validate against reference.rnc, and every
   limit of every subsystem must be as tight as or tighter than its ancestors' limits on
   the same aspect: otherwise it does not load, REFERENCE-INVALID or REFERENCE-LOOSENS
   naming the limit (decision of 2026-12-11, provisional)."
  (let* ((doc (reference-document source))
         (root (if (eq (nav:node-type doc) :document)
                   (find :element (nav:child-nodes doc) :key #'nav:node-type)
                   doc)))
    (multiple-value-bind (ok why) (if root (rng:validate (reference-grammar) root) (values nil nil))
      (unless ok
        (error 'reference-invalid
               :why (or (getf why :message) "it does not validate against reference.rnc"))))
    (check-tightens root '())
    doc))
