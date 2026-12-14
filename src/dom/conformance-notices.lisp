;;;; conformance-notices.lisp — what the engine is known to answer wrongly,
;;;; said where a run meets it (internal record of 2026-12-03, decision of 2026-12-03)
;;;;
;;;; A conformance notice never changes a result. Each cause is a row of
;;;; *CONFORMANCE-CAUSES*; its site calls NOTE-CONFORMANCE, which does nothing
;;;; unless a caller collects (CALL-COLLECTING-CONFORMANCE-NOTICES) and, where
;;;; one does, signals a CONFORMANCE-NOTICE once a cause and keeps it. The
;;;; condition is a WARNING with WARN's restart, MUFFLE-WARNING, which drops
;;;; it; it is signalled, not printed: a command prints what it collected
;;;; (tools/xslt-cli.lisp).
;;;;
;;;; The specifications leave warnings to the implementation: XSLT 3.0 §2.14
;;;; (Error Handling), `an implementation may report any condition found during
;;;; static analysis as a warning, provided that this does not prevent the
;;;; stylesheet being evaluated as described by this specification'; XPath 3.1
;;;; §2.3.1 (Kinds of Errors), `The circumstances in which warnings are raised,
;;;; and the ways in which warnings are handled, are implementation-defined'.
;;;; The strict mode does prevent it, so it is asked for, and its error's code
;;;; is in a namespace of this implementation's own.

(in-package #:cl-xml-vocabularies/dom)

(define-condition conformance-notice (warning)
  ((cause :initarg :cause :reader conformance-notice-cause)
   (spec :initarg :spec :reader conformance-notice-spec)
   (location :initarg :location :initform nil :reader conformance-notice-location)
   (what :initarg :what :reader conformance-notice-what))
  (:report (lambda (c s)
             (format s "conformance notice ~a (~a) at ~a: ~a"
                     (conformance-notice-cause c) (conformance-notice-spec c)
                     (or (conformance-notice-location c) "no place known")
                     (conformance-notice-what c))))
  (:documentation "The run met CAUSE, which the engine is known to answer
   wrongly: SPEC the section it departs from, LOCATION the module, WHAT the
   engine does. Its restart, MUFFLE-WARNING, drops it."))

(defparameter +conformance-error-namespace+ "urn:cl-xml-vocabularies:conformance"
  "The namespace of the strict mode's error code, NONCONFORMING: this
   implementation's own, never the standard one.")

(define-condition nonconforming-result (error)
  ((notice :initarg :notice :reader nonconforming-result-notice))
  (:report (lambda (c s)
             (format s "Q{~a}NONCONFORMING ~a" +conformance-error-namespace+
                     (nonconforming-result-notice c))))
  (:documentation "The strict mode's error, in place of a result that came with
   NOTICE."))

(defparameter *conformance-causes*
  '(;; type-of-record left with its cause (internal record of 2026-12-04: fn:type-of names a
    ;; record's label); constructed-in-any (internal record of 2026-12-04: the element is named
    ;; in no namespace); year-below-one (internal record of 2026-12-04: the AD calendar has no
    ;; year zero)
    (:opaque-base-uri "opaque-base-uri" "spec:fn-40#func-resolve-uri"
     "a reference was resolved against a base URI that is not hierarchical")
    (:prefix-with-whitespace "prefix-with-whitespace" "F&O 3.1 §10.2.5"
     "fn:namespace-uri-for-prefix answered for a prefix with whitespace at an edge, which is no prefix in scope")
    (:adaptive-datetimestamp "adaptive-datetimestamp" "spec:ser-40#adaptive-output"
     "the adaptive method wrote an xs:dateTimeStamp as an xs:dateTime"))
  "Each cause, (KEYWORD NAME SPEC WHAT): what a site names, what a notice
   prints, the section the engine departs from, and what it does.")

(defvar *conformance-collector* nil
  "NIL, or the open collection: a cons whose CAR is its notices, newest first.")

(defvar *conformance-location* nil
  "The module a notice is at, when its site knows no nearer place.")

(defun note-conformance (cause &optional location)
  "The run met CAUSE, a keyword of *CONFORMANCE-CAUSES*. Nothing where no
   caller collects; otherwise a CONFORMANCE-NOTICE signalled once a cause and
   kept, unless a handler muffles it. Answers NIL: a site goes on as it does
   without it."
  (let ((open *conformance-collector*))
    (when (and open (not (member cause (car open) :key #'car)))
      (destructuring-bind (name spec what) (rest (assoc cause *conformance-causes*))
        (let ((notice (make-condition 'conformance-notice
                                      :cause name :spec spec :what what
                                      :location (or location *conformance-location*))))
          (push (cons cause notice) (car open))
          (restart-case (signal notice)
            (muffle-warning ()
              :report "Drop the conformance notice."
              (setf (cdr (first (car open))) nil))))))
    nil))

(defun call-collecting-conformance-notices (thunk &key location strict)
  "THUNK called with the conformance notices of its extent collected: the
   list of them, in the order met, one a cause, then THUNK's own values.
   LOCATION names the module they are at. With STRICT, a notice is an error,
   NONCONFORMING-RESULT, in place of the values — but a READING-APPLIED notice
   (NOTE-READING-APPLIED) is not one: a reading the caller chose is no wrong answer."
  (let* ((*conformance-collector* (list '()))
         (*conformance-location* (or location *conformance-location*))
         (values (multiple-value-list (funcall thunk)))
         (notices (remove nil (mapcar #'cdr (reverse (car *conformance-collector*)))))
         (wrong (remove "reading-applied" notices :key #'conformance-notice-cause :test #'equal)))
    (when (and strict wrong)
      (error 'nonconforming-result :notice (first wrong)))
    (values-list (cons notices values))))

(defun note-reading-applied (switch value &optional location)
  "The reading SWITCH=VALUE (reading-profiles.lisp) decided an answer here: a READING-APPLIED
   notice through NOTE-CONFORMANCE, one a switch, naming the value, the other values and the
   switch's first section — nothing where no caller collects, never a change of result
   (internal record of 2026-12-09, decision of 2026-12-06). Its cause is its own keyword
   (:READING-APPLIED/SWITCH=VALUE, so a caller that outlives the profile's binding still
   reads the value), its name `reading-applied'. Where no profile was asked
   (*READING-PROFILE* NIL) nothing is said: the engine is as it was. Answers NIL."
  (when (and *conformance-collector* *reading-profile*)
    (let* ((row (find-reading-switch switch))
           (key (intern (format nil "READING-APPLIED/~a=~a" switch value) :keyword))
           (section (first (reading-switch-sections row)))
           (*conformance-causes*
             (cons (list key "reading-applied"
                         (if section (format nil "spec:~(~a~)#~a" (first section) (second section)) "")
                         (format nil "the reading ~(~a=~a~) decided this answer (the profile ~a; the other value~p: ~(~{~a~^, ~}~))"
                                 switch value (reading-profile-description)
                                 (length (remove value (reading-switch-values row)))
                                 (remove value (reading-switch-values row))))
                   *conformance-causes*)))
      (note-conformance key location)))
  nil)

(defun reading-decides (switch value &optional differs)
  "Is the reading SWITCH at VALUE (READING) — asked at a site where SWITCH may decide the answer.
   It is said (NOTE-READING-APPLIED) whichever value it has, but only where the other value(s)
   would have answered differently (internal record of 2026-12-09, decision of 2026-12-09): DIFFERS, a function of no
   arguments the site gives, says so, asked only where a notice could be said (a profile asked
   for and a caller collecting, or an API door recording); NIL, the site always decides. Where it
   decides, the API door's record (*READINGS-DECIDED*) keeps SWITCH=VALUE too, so an error the
   run then raises can name it (decision of 2026-12-09). A read site calls this, or READING where nothing
   is decided yet; the drift guard counts both."
  (let ((reading (reading switch)))
    (when (and *reading-profile* (or *conformance-collector* *readings-decided*)
               (or (null differs) (funcall differs)))
      (note-reading-applied switch reading)
      (when *readings-decided*
        (pushnew (cons switch reading) (car *readings-decided*) :test #'equal)))
    (eq reading value)))
