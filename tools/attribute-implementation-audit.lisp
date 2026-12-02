;;;; attribute-implementation-audit.lisp — legal, but does anything read it?
;;;;
;;;; THE SHAPE THIS CATCHES. The attribute models in
;;;; src/xslt/attribute-models.lisp are derived from the W3C schema, so
;;;; the validator knows every attribute XSLT allows. The compiler
;;;; knows the ones it implements. Nothing compared the two, and the
;;;; difference is a specific and nasty failure mode:
;;;;
;;;;   RECOGNISED AND IGNORED — validation accepts the attribute, so
;;;;   the stylesheet compiles clean, and then the attribute does
;;;;   nothing at all. No error, no warning, silently wrong output.
;;;;
;;;; Found three times in one day, each from a different conformance
;;;; set, each after bucketing dozens of failures:
;;;;
;;;;   xsl:default-mode           `mode` set, 7 cases
;;;;   xsl:copy/@inherit-namespaces     `copy` set, part of 16
;;;;   xsl:copy-of/@copy-namespaces     `copy` set, part of 16
;;;;
;;;; One query answers it for the whole vocabulary at once.
;;;;
;;;; WHAT IT IS NOT. A global set difference, not per-element: the
;;;; compiler reads attributes in many functions and rarely near the
;;;; element they belong to, so asking "which element is this read
;;;; for?" would need dataflow this does not have. An attribute read
;;;; ANYWHERE counts as implemented. That under-reports — an attribute
;;;; implemented for xsl:element and ignored on xsl:copy looks fine
;;;; here — and the under-reporting is the honest direction: every
;;;; name it DOES report is definitely unread.
;;;;
;;;; ADVISORY. The engine is allowed to be incomplete. It is not
;;;; allowed for the incompleteness to be invisible, which is the same
;;;; posture as the spec-surface measurement in
;;;; tools/spec-code-conformance.lisp.

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))

(defpackage #:cl-xml-vocabularies/attribute-implementation-audit
  (:nicknames #:attribute-audit)
  (:use #:cl)
  (:export #:run #:unread-attributes))

(in-package #:cl-xml-vocabularies/attribute-implementation-audit)

(defparameter *xslt-source-glob* "src/xslt/**/*.lisp")

(defun read-attribute-names ()
  "Every attribute name the XSLT compiler asks for.

   Harvested from the two idioms it uses — (attr-value elem <ns> \"x\")
   and the literal string in a comparison against an attribute's
   local-name. A name mentioned in any string literal in these files
   counts; the cost of that looseness is under-reporting, which is the
   safe direction for a tool whose output is `this is definitely not
   implemented'."
  (let ((names (make-hash-table :test 'equal)))
    (dolist (file (directory (merge-pathnames *xslt-source-glob*
                                              (asdf:system-source-directory
                                               :cl-xml-vocabularies))))
      ;; The generated models are a declaration, not a reader.
      (unless (search "attribute-models" (namestring file))
        (with-open-file (in file :external-format :utf-8)
          (loop for line = (read-line in nil) while line
                do (let ((start 0))
                     (loop for open = (position #\" line :start start)
                           while open
                           for close = (position #\" line :start (1+ open))
                           while close
                           do (let ((token (subseq line (1+ open) close)))
                                (when (and (plusp (length token))
                                           (every (lambda (c)
                                                    (or (alpha-char-p c) (char= c #\-)))
                                                  token))
                                  (setf (gethash token names) t)))
                              (setf start (1+ close))))))))
    names))

(defun model-attribute-names ()
  "Every unqualified attribute the schema-derived models permit.

   Shadow spellings (`_x`) are excluded: they are substituted for `x`
   by the static pass, so the question of whether anything reads them
   is answered by whether anything reads `x`."
  (let ((names (make-hash-table :test 'equal))
        (models (symbol-value (find-symbol "+XSLT-ELEMENT-ATTRIBUTES+"
                                           "CL-XML-VOCABULARIES/XSLT"))))
    (dolist (row models names)
      (dolist (a (cdr row))
        (unless (and (plusp (length a)) (char= #\_ (char a 0)))
          (setf (gethash a names) (cons (car row) (gethash a names))))))))

(defun unread-attributes ()
  "(name . elements-allowing-it) for every attribute nothing reads."
  (let ((read (read-attribute-names))
        (out '()))
    (maphash (lambda (name elements)
               (unless (gethash name read)
                 (push (cons name (remove-duplicates elements :test #'equal)) out)))
             (model-attribute-names))
    (sort out #'string< :key #'car)))

(defparameter *declared-unread-count* 57
  "How many legal-but-unread attributes there were on 2026-08-13.

   A RATCHET, not a target. The engine is allowed to be incomplete —
   59 when first measured, 57 once `inherit-namespaces` was
   implemented — but the number must not GROW. A new entry means a new attribute the validator accepts
   and the compiler ignores, which is the worst combination: the
   stylesheet compiles clean and silently does nothing.

   Lower it when attributes get implemented. Raising it is a decision
   someone has to make on purpose, which is the whole point.")

(defun run (&key (verbose t))
  "Returns (values pass fail). Fails only when the count GROWS."
  (let ((unread (unread-attributes)))
    (when verbose
      (format t "~&~%  ---- attributes the models allow and nothing reads ----~%")
      (if (null unread)
          (format t "  none~%")
          (dolist (entry unread)
            (format t "  ~26a  allowed on ~D element~:P~@[: ~{~a~^ ~}~]~%"
                    (car entry) (length (cdr entry))
                    (when (<= (length (cdr entry)) 6) (cdr entry)))))
      (format t "~&  ~D attribute~:P legal but unread (ratchet: ~D). Each is a~%"
              (length unread) *declared-unread-count*)
      (format t "  stylesheet that compiles clean and then does nothing.~%"))
    (cond
      ((> (length unread) *declared-unread-count*)
       (when verbose
         (format t "~&  FAIL: was ~D, now ~D. A new attribute is recognised and~%"
                 *declared-unread-count* (length unread))
         (format t "  ignored — validation accepts it and nothing acts on it.~%"))
       (values 0 1))
      (t
       (when (and verbose (< (length unread) *declared-unread-count*))
         (format t "~&  ~D fewer than declared — lower *DECLARED-UNREAD-COUNT*.~%"
                 (- *declared-unread-count* (length unread))))
       (values 1 0)))))
