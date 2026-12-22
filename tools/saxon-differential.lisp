;;;; saxon-differential.lisp — the engine against SaxonC-HE, on the
;;;; hand corpus, compared CANONICALLY.
;;;;
;;;; WHY IT EXISTS, in one finding. Benchmarking a 3 MB WordprocessingML workload
;;;; against Saxon showed a 42-octet difference under Canonical XML,
;;;; and those 42 octets were exactly
;;;; `<?mso-application progid="Word.Document"?>` — the second line of
;;;; every such document. FINISH-WRAPPED-DOCUMENT discarded the
;;;; `_xsl-result` wrapper along with every top-level PI and comment
;;;; inside it. Three months of a green gate, a green scaffold
;;;; differential (2,475 documents) and a green piece differential
;;;; never saw it, because NONE OF THEM COMPARES A WHOLE DOCUMENT
;;;; AGAINST A REFERENCE IMPLEMENTATION. They compare us against
;;;; ourselves, in different modes.
;;;;
;;;; CANONICAL, not byte-for-byte. Two conformant processors may place
;;;; equivalent namespace declarations differently, order attributes
;;;; differently, and choose empty-element syntax differently — all of
;;;; which C14N normalises and none of which is a defect. Byte
;;;; comparison against a second implementation would be noise; that
;;;; lesson was paid for once already comparing our own two result
;;;; sinks.
;;;;
;;;; TEXT output is compared literally, since C14N is defined over an
;;;; XML infoset and a text result has none.
;;;;
;;;; ONE-SIDED REFUSALS ARE TALLIED, NOT FAILED. The corpus exercises
;;;; corners where the two processors legitimately differ on what they
;;;; accept, and a suite that reddens the gate for a feature gap stops
;;;; being read. A genuine CONTENT disagreement — both produced output
;;;; and the canonical forms differ — is the failure this exists to
;;;; catch. Refusal counts are reported so a drift in them is visible.
;;;;
;;;; Saxon is OPTIONAL: it needs a native library, and an image without
;;;; it reports zero cases rather than failing.
;;;;
;;;; TWO BACKENDS, ONE CHOICE (decision of 2026-11-20, internal record of 2026-11-20). SaxonC-HE (the
;;;; saxon-xslt binding, in this process) or Saxon-HE for Java
;;;; (tools/saxon-java.lisp, a JVM per call, found per host: MacPorts on the
;;;; Intel, Homebrew on the Apple M5 Max machine). SAXON_BACKEND (or *BACKEND*) names one —
;;;; saxonc, java — or auto, the default: SaxonC where it loads, else Java.
;;;; Every instrument that arbitrates against Saxon loads this file and
;;;; goes through SAXON-AVAILABLE-P and TRANSFORM-STRING, so the choice is
;;;; made here once; an absent backend is that instrument's existing
;;;; "unavailable" path.

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;; The oracle side parses with cxml-stp and reads it through the STP
;; navigator backend: declared here since 2026-10-02, when /impl stopped
;; bringing cxml-stp (narrative/stp-out-of-core-2026-10).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/dom-stp"))

(unless (find-package "XSLT-CASE-EMIT")
  (load (merge-pathnames "tools/emit-xslt-cases.lisp"
                         (asdf:system-source-directory :cl-xml-vocabularies))))

(unless (find-package "SAXON-JAVA")
  (load (merge-pathnames "tools/saxon-java.lisp"
                         (asdf:system-source-directory :cl-xml-vocabularies))))

(defpackage #:saxon-differential
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:xslt #:cl-xml-vocabularies/xslt))
  (:export #:check #:saxon-available-p #:transform-string #:saxon-error-code
           #:backend #:backend-version #:saxon-unavailable-reason #:*backend*))

(in-package #:saxon-differential)

(defvar *backend* nil
  "The Saxon backend asked for: :SAXONC, :JAVA or :AUTO. NIL (the default)
   reads SAXON_BACKEND — saxonc, java or auto — and is :AUTO when that is
   unset. Read once, by SAXON-AVAILABLE-P's first call.")

(defvar *saxon-ready* :unknown)

(defvar *saxon-backend* nil
  "The backend SAXON-AVAILABLE-P chose, :SAXONC or :JAVA; NIL while none.")

(defvar *saxon-unavailable-reason* nil
  "Why SAXON-AVAILABLE-P is NIL, once known.")

(defun backend ()
  "The backend asked for — *BACKEND*, else SAXON_BACKEND — as :SAXONC, :JAVA
   or :AUTO; an unknown SAXON_BACKEND warns and is :AUTO."
  (or *backend*
      (let ((env (uiop:getenv "SAXON_BACKEND")))
        (cond ((or (null env) (string= env "") (string-equal env "auto")) :auto)
              ((string-equal env "saxonc") :saxonc)
              ((string-equal env "java") :java)
              (t (warn "SAXON_BACKEND=~a is none of saxonc, java, auto: auto" env)
                 :auto)))))

(defun %saxonc-ready ()
  "T when SaxonC's native library loaded and a processor exists; NIL on any
   error. SAXON-AVAILABLE-P caches the answer: the load is not
   idempotent-cheap and a failure is permanent for the life of the image."
  (handler-case
      (progn (load-without-reload:load-without-reload :saxon-xslt)
             (funcall (find-symbol "LOAD-SAXON-LIBRARIES" "SAXON-XSLT"))
             ;; SaxonC's processor (its GraalVM isolate) leaves SIGCHLD
             ;; at SIG_DFL, and every child this image waits on after
             ;; it costs PROCESS-WAIT's 10 s: SBCL's handler back at
             ;; once, on either exit (decision of 2026-11-15, internal record of 2026-11-16; the
             ;; gate's own restores: RESTORE-SIGCHLD-HANDLER)
             (unwind-protect (funcall (find-symbol "MAKE-PROCESSOR" "SAXON-XSLT"))
               #-win32 (sb-sys:enable-interrupt sb-unix:sigchld #'sb-unix::sigchld-handler))
             t)
    (error () nil)))

(defun saxon-available-p ()
  "T when the backend BACKEND asks for is ready: SaxonC-HE's native library
   loaded with a processor (:SAXONC), Saxon-HE for Java found and answering
   (:JAVA), or — :AUTO, the default — SaxonC where it loads, else Java.
   *SAXON-BACKEND* names the one chosen, SAXON-UNAVAILABLE-REASON why none
   was. Cached for the life of the image, as the SaxonC load always was."
  (when (eq *saxon-ready* :unknown)
    (let ((asked (backend)))
      (setf *saxon-backend*
            (ecase asked
              (:saxonc (and (%saxonc-ready) :saxonc))
              (:java (and (saxon-java:java-available-p) :java))
              (:auto (cond ((%saxonc-ready) :saxonc)
                           ((saxon-java:java-available-p) :java))))
            *saxon-ready* (and *saxon-backend* t)
            *saxon-unavailable-reason*
            (unless *saxon-backend*
              (format nil "~(~a~): ~{~a~^; ~}" asked
                      (append (when (member asked '(:saxonc :auto))
                                (list "SaxonC-HE did not load"))
                              (when (member asked '(:java :auto))
                                (list (format nil "Saxon-HE for Java: ~a"
                                              (saxon-java:java-unavailable-reason))))))))))
  *saxon-ready*)

(defun saxon-unavailable-reason ()
  "Why SAXON-AVAILABLE-P is NIL — the backend asked for and what each one
   said — or NIL."
  *saxon-unavailable-reason*)

(defun backend-version ()
  "The chosen backend's product, \"SaxonC-HE 12.9 from Saxonica\" or
   \"Saxon-HE for Java HE 13.0\", or NIL when none is available."
  (when (saxon-available-p)
    (ecase *saxon-backend*
      (:saxonc (funcall (find-symbol "VERSION" "SAXON-XSLT")))
      (:java (format nil "Saxon-HE for Java ~a" (saxon-java:product-version))))))

(defun transform-string (stylesheet-text source-text)
  "STYLESHEET-TEXT over SOURCE-TEXT through the chosen backend: the
   serialized result as a string, or a SIGNALLED refusal whose code
   SAXON-ERROR-CODE reads — SAXON-XSLT:TRANSFORM-STRING's contract, which the
   Java arm keeps. The one door every instrument arbitrating against Saxon
   goes through (internal record of 2026-11-20); with no backend available it signals."
  (unless (saxon-available-p)
    (error "no Saxon backend: ~a" (saxon-unavailable-reason)))
  (ecase *saxon-backend*
    (:saxonc (funcall (find-symbol "TRANSFORM-STRING" "SAXON-XSLT") stylesheet-text source-text))
    (:java (saxon-java:transform-string stylesheet-text source-text))))

(defun saxon-error-code (condition)
  "The Saxon error code CONDITION carries — a refusal TRANSFORM-STRING
   signalled from either backend — or NIL."
  (if (typep condition 'saxon-java:saxon-java-error)
      (saxon-java:saxon-java-error-code condition)
      (let ((reader (and (find-package "SAXON-XSLT")
                         (find-symbol "SAXON-ERROR-CODE" "SAXON-XSLT"))))
        (and reader (ignore-errors (funcall reader condition))))))

(defun cases ()
  (append
   (loop for (name body source method)
           in (symbol-value (find-symbol "*CASES*" "XSLT-CASE-EMIT"))
         collect (list name
                       (funcall (find-symbol "STYLESHEET-TEXT" "XSLT-CASE-EMIT")
                                (format nil "<xsl:template match='/'>~a</xsl:template>" body)
                                method)
                       source method))
   (loop for (name templates source method)
           in (symbol-value (find-symbol "*MULTI-TEMPLATE-CASES*" "XSLT-CASE-EMIT"))
         collect (list name
                       (funcall (find-symbol "STYLESHEET-TEXT" "XSLT-CASE-EMIT")
                                templates method)
                       source method))))

(defun canonical (string)
  "STRING in Canonical XML, or NIL if it is not parseable as XML."
  (handler-case
      (nav:piece-to-c14n-octets
       (nav:pd-from-scaffold
        (nav:scaffold-parse (sb-ext:string-to-octets string :external-format :utf-8))))
    (error () nil)))

(defun ours (sheet-text source-text)
  (handler-case
      (let ((sheet (cxml:parse (coerce sheet-text '(simple-array character (*)))
                               (cxml-stp:make-builder))))
        (xslt:transform-to-string sheet
                                  (nav:parse-xml
                                   (coerce source-text '(simple-array character (*))))))
    (error () nil)))

(defun theirs (sheet-text source-text)
  (handler-case
      (transform-string sheet-text source-text)
    (error () nil)))

(defun %corpus-check (&key verbose)
  "The hand corpus against the chosen backend: (values PASS FAIL). PASS
   counts cases where both processors produced output and agreed;
   one-sided refusals are tallied."
  (if (not (saxon-available-p))
      (progn (when verbose
               (format t "~&~%  ---- saxon differential: UNAVAILABLE (~a) ----~%"
                       (saxon-unavailable-reason)))
             (values 0 0))
      (let ((pass 0) (fail 0) (both-refused 0) (saxon-only 0) (ours-only 0)
            (samples '()))
        (dolist (row (cases))
          (destructuring-bind (name sheet source method) row
            (let ((a (ours sheet source))
                  (b (theirs sheet source)))
              (cond
                ((and (null a) (null b)) (incf both-refused))
                ((null a) (incf saxon-only))
                ((null b) (incf ours-only))
                (t
                 (let ((agree
                         (if (string-equal (string method) "text")
                             ;; No infoset to canonicalise.
                             (string= a b)
                             (let ((ca (canonical a)) (cb (canonical b)))
                               (and ca cb (equalp ca cb))))))
                   (if agree
                       (incf pass)
                       (progn
                         (incf fail)
                         (when (< (length samples) 5)
                           (push (list name method
                                       :ours (subseq a 0 (min 90 (length a)))
                                       :saxon (subseq b 0 (min 90 (length b))))
                                 samples))))))))))
        (when verbose
          (format t "~&~%  ---- engine vs ~a, hand corpus, canonical ----~%" (backend-version))
          (format t "  agreed ~D, disagreed ~D; both refused ~D, saxon-only ~D, ours-only ~D~%"
                  pass fail both-refused saxon-only ours-only)
          (dolist (s (reverse samples)) (format t "    ~S~%" s)))
        (values pass fail))))

(defun check (&key verbose)
  "Returns (values PASS FAIL): the Java arm's own cells (SAXON-JAVA:SELF-TEST,
   internal record of 2026-11-20's pins, which need no Saxon and so run on every host and with
   every backend) and the hand corpus (%CORPUS-CHECK)."
  (multiple-value-bind (arm-pass arm-fail arm-failed) (saxon-java:self-test)
    (when (or verbose arm-failed)
      (format t "~&  ---- the Java arm's own cells: ~D pass, ~D fail ----~%" arm-pass arm-fail)
      (dolist (name arm-failed) (format t "    FAIL ~a~%" name)))
    (multiple-value-bind (pass fail) (%corpus-check :verbose verbose)
      (values (+ pass arm-pass) (+ fail arm-fail)))))
