;;;; owned-unicode.lisp — the HOST DRIFT ORACLE over the engine's own Unicode
;;;; tables (decisions 2381, 2005, 2377): OWNED-DRIFT, its cached verdict and
;;;; CHOOSE-UNICODE-PROVIDER's report.
;;;;
;;;; The owned tables themselves — case mapping, normalisation, the version
;;;; seam (internal record of 2026-12-08, decisions of 2026-12-08, 2026-12-08, 2026-12-08) — moved to the library
;;;; cl-xml-vocabularies/unicode (src/unicode/, internal record of 2026-12-12, decision of 2026-12-11),
;;;; which this package uses and re-exports. What stays here is what asks the
;;;; ENGINE's host layer (host:UNICODE-*, SB-UNICODE's on SBCL, a refusal where
;;;; there is none), which the library does not depend on.

(in-package #:cl-xml-vocabularies/text)

;;; ── The host as a cross-check, never a provider (decision of 2026-12-10) ────────────
;;;
;;; The owned tables answer, on every Lisp, SBCL included (decision of 2026-12-10,
;;; internal record of 2026-12-10). Until then (decision of 2026-12-08) the engine answered from SBCL's
;;; own Unicode when the host claimed the owned version and OWNED-DRIFT found
;;; no difference; it never did on a measured SBCL (2.6.9 is Unicode 15.0,
;;; and 18.0's drifts on the Cherokee casefold). The host's Unicode is now
;;; the cross-check's ORACLE only, asked through the host layer (host:UNICODE-*,
;;; SB-UNICODE's on SBCL, a refusal where there is none): OWNED-DRIFT lists
;;; every code point where the host answers otherwise, each a control
;;; (decision 2377, data/host-differences.sexp).

(defun host-unicode-version ()
  "The host SBCL's Unicode version as \"MAJOR.MINOR\": the latest version
   any character was assigned in (host:UNICODE-AGE, SB-UNICODE's AGE on SBCL),
   which SBCL names nowhere else (\"15.0\" on SBCL 2.6.9, \"18.0\" on 2.6.11);
   HOST:UNSUPPORTED on a host with no Unicode database."
  (let ((major 0) (minor 0))
    (dotimes (cp #x110000 (format nil "~d.~d" major minor))
      (unless (<= #xD800 cp #xDFFF)
        (multiple-value-bind (a b) (host:unicode-age (code-char cp))
          (when (and a (or (> a major) (and (= a major) (> b minor))))
            (setf major a minor b)))))))

(defun owned-drift (&optional (tables (load-owned-tables)))
  "Every code point where the host's Unicode (host:UNICODE-*, SB-UNICODE on
   SBCL) and TABLES answer a question differently, as (CODE . WHAT), WHAT one
   of :UPPER :LOWER :CASEFOLD :NFC :NFD :NFKC :NFKD (the code point alone),
   :CASED :CASE-IGNORABLE (Final_Sigma's context), :COMBINING-CLASS,
   :GENERAL-CATEGORY, :DECIMAL-DIGIT-VALUE (internal record of 2026-12-10: the evaluator's
   questions), :NUMERIC-VALUE (internal record of 2026-12-11: xsl:number's) or :COMPOSE (a
   primary composite's pair under NFC). NIL when they agree everywhere. The
   cross-check of decision of 2026-12-10: HOST:UNSUPPORTED on a host with no Unicode
   database."
  (let ((db (owned-database tables)) (out '()))
    (flet ((differ (code what) (push (cons code what) out)))
      (dotimes (cp #x110000)
        (unless (<= #xD800 cp #xDFFF)
          (let* ((ch (code-char cp)) (s (string ch)))
            (loop for (what ours host) in `((:upper ,(owned-upper tables) ,#'host:unicode-uppercase)
                                            (:lower ,(owned-lower tables) ,#'host:unicode-lowercase)
                                            (:casefold ,(owned-folds tables) ,#'host:unicode-casefold))
                  unless (string= (%map-string s ours) (funcall host s)) do (differ cp what))
            (dolist (form '(:nfc :nfd :nfkc :nfkd))
              (unless (string= (normalize s form db) (host:unicode-normalize s form)) (differ cp form)))
            (unless (eq (= 1 (sbit (owned-cased tables) cp)) (host:unicode-cased-p ch)) (differ cp :cased))
            (unless (eq (= 1 (sbit (owned-case-ignorable tables) cp)) (host:unicode-case-ignorable-p ch))
              (differ cp :case-ignorable))
            (unless (= (combining-class cp db) (host:unicode-combining-class ch)) (differ cp :combining-class))
            (unless (string= (general-category cp db) (host:unicode-general-category ch))
              (differ cp :general-category))
            (unless (eql (decimal-digit-value cp db) (host:unicode-decimal-value ch))
              (differ cp :decimal-digit-value))
            (unless (eql (numeric-value cp db) (host:unicode-numeric-value ch))
              (differ cp :numeric-value)))))
      (maphash (lambda (key composite)
                 (multiple-value-bind (first second) (floor key #x110000)
                   (unless (string= (host:unicode-normalize (map 'string #'code-char (list first second)) :nfc)
                                    (string (code-char composite)))
                     (differ composite :compose))))
               (ucd-composites db)))
    (sort out #'< :key #'car)))

;;; ── The drift verdict, cached (decision of 2026-12-08) ──────────────────────────────
;;;
;;; OWNED-DRIFT costs about a second, at every load on an 18.0 host. Its
;;; verdict is cached, keyed on what it depends on: the host's Unicode
;;; version, the SBCL version string and the SHA-256 of the owned manifest
;;; (DRIFT-VERDICT-KEY). Any key part changing, the file absent, unreadable
;;; or malformed: the drift is computed again and the verdict rewritten. A
;;; corrupt file is absent, never "equal" (decision of 2026-12-08: the check stays
;;; strict). The file lives in the FASL cache, beside the owned tables'
;;; translated directory (DRIFT-VERDICT-PATH): it is a derived build product
;;; of the same SBCL, and purging the FASL cache purges it.

(defun unicode-table-path (version)
  "src/unicode/ucd/VERSION.sexp, beside the stock pack in the source tree
   (src/text/ucd/ until internal record of 2026-12-12 moved the pack): since the legacy table
   sets left (internal record of 2026-12-08 slice 3), the drift verdict's place alone. Here,
   beside the drift oracle, since the seam moved to cl-xml-vocabularies/unicode
   (internal record of 2026-12-12); %SHA256-HEX, the digest the verdict's key takes, is the
   library's."
  (asdf:system-relative-pathname "cl-xml-vocabularies/text"
                                 (format nil "src/unicode/ucd/~a.sexp" version)))

(defun drift-verdict-key (host &optional (manifest (pack-file +owned-unicode-version+ :manifest t)))
  "The drift verdict's key (decision of 2026-12-08): (HOST-UNICODE-VERSION SBCL-VERSION
   MANIFEST-SHA-256), MANIFEST the owned tables' manifest file."
  (list host (lisp-implementation-version)
        (with-open-file (in manifest :element-type '(unsigned-byte 8))
          (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
            (read-sequence octets in)
            (%sha256-hex octets)))))

(defun drift-verdict-path ()
  "Where the verdict is cached: ASDF's output translation of
   src/unicode/ucd/owned-<version>.drift-verdict.sexp, in the FASL cache. Were
   there no translation (the path untranslated), the user cache directory."
  (let* ((source (unicode-table-path (format nil "owned-~a.drift-verdict" +owned-unicode-version+)))
         (translated (asdf:apply-output-translations source)))
    (if (equal (namestring translated) (namestring source))
        (merge-pathnames (format nil "cl-xml-vocabularies/~a-~a" (lisp-implementation-version)
                                 (file-namestring source))
                         (uiop:xdg-cache-home))
        translated)))

(defun read-drift-verdict (path key)
  "The verdict cached at PATH for KEY: (values :EQUAL NIL) or (values
   :DIFFERS DRIFT). NIL when the file is absent, unreadable, malformed or
   holds another key: never :EQUAL by default (decisions of 2026-12-08, 2026-12-08)."
  (ignore-errors
   (destructuring-bind (&key ((:key cached)) verdict drift)
       (with-open-file (in path :external-format :utf-8)
         (with-standard-io-syntax
           (let ((*read-eval* nil) (*package* (find-package "KEYWORD"))) (read in))))
     (cond ((not (equal cached key)) nil)
           ((and (eq verdict :equal) (null drift)) (values :equal nil))
           ((and (eq verdict :differs) (consp drift) (every #'consp drift)) (values :differs drift))))))

(defun cached-owned-drift (path key)
  "OWNED-DRIFT, its verdict cached at PATH under KEY: read when READ-DRIFT-VERDICT
   finds it, else computed and written (a write that fails is no error: the
   next load computes again)."
  (multiple-value-bind (verdict drift) (read-drift-verdict path key)
    (if verdict
        drift
        (let ((drift (owned-drift)))
          (ignore-errors
           (ensure-directories-exist path)
           (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
             (with-standard-io-syntax
               (let ((*package* (find-package "KEYWORD")) (*print-readably* nil)) ; strings as "…", not #A
                 ;; an :EQUAL verdict carries no :DRIFT (NIL would read back as :NIL)
                 (prin1 (if drift (list :key key :verdict :differs :drift drift) (list :key key :verdict :equal)) out)
                 (terpri out)))))
          drift))))

(defun choose-unicode-provider ()
  "The cross-check's verdict, in decision of 2026-12-08's terms: :HOST when the host's
   Unicode version is the owned one (major.minor) AND OWNED-DRIFT finds no
   difference; :OWNED otherwise. The drift's verdict is cached
   (CACHED-OWNED-DRIFT, decision of 2026-12-08). Second value the host's version,
   third the drift (NIL when not run). REPORTED, NOT OBEYED since decision
   2381: *UNICODE-PROVIDER* is :OWNED on every host, and nothing calls this
   when the file loads (on a host with no Unicode database it refuses,
   HOST:UNSUPPORTED)."
  (let ((host (host-unicode-version))
        (owned (subseq +owned-unicode-version+ 0 (position #\. +owned-unicode-version+ :from-end t))))
    (if (string/= host owned)
        (values :owned host nil)
        (let ((drift (cached-owned-drift (drift-verdict-path) (drift-verdict-key host))))
          (values (if drift :owned :host) host drift)))))

(defvar *unicode-provider* :owned
  "Who answers the owned doors: :OWNED, the owned tables, on every host
   (decision of 2026-12-10, internal record of 2026-12-10). Until then decision of 2026-12-08 chose it when this
   file loaded, :HOST (SB-UNICODE) when proved equal to them; that choice is
   now the cross-check's report alone (CHOOSE-UNICODE-PROVIDER).")
