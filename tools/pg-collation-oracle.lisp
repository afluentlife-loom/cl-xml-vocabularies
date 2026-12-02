;;;; tools/pg-collation-oracle.lisp — PostgreSQL + ICU as the collation
;;;; oracle.
;;;;
;;;; WHY THIS ONE. F&O 3.1 §5.3.3 says the parameters of the UCA
;;;; collation family "are based on the parameters defined in the
;;;; Locale Data Markup Language" and that "the normative specification
;;;; is found in [UTS #35]". ICU implements exactly that (CLDR root and
;;;; its keywords), PostgreSQL 10+ exposes ICU collations, and a
;;;; Postgres.app is installed here — so the arbiter of the comparator
;;;; is one `psql` away, and it is a THIRD implementation beside Saxon's
;;;; JDK collator and this engine's tables. Measured 2026-09-02 before
;;;; a line of Arc 4 was written: it answered every baseline cell of
;;;; docs/census-targets/collation-selection.md, and corrected the
;;;; reason given for one (`ł` is a secondary variant of `l` in DUCET
;;;; too; the engine's answer was a missing table, not a DUCET/CLDR
;;;; difference).
;;;;
;;;; VERSION IS PART OF EVERY ANSWER. A collation's order moves when
;;;; CLDR does, and PostgreSQL records the version per collation
;;;; (pg_collation_actual_version). Every result this file returns
;;;; carries that string, the way tools/saxon-ee-oracle.lisp carries
;;;; Saxon's — an oracle answer without its version is not evidence.
;;;;
;;;; NOTHING PERSISTS. Every probe runs `CREATE COLLATION … ; SELECT …`
;;;; inside BEGIN … ROLLBACK; the catalog is left as found.

;; Which PostgreSQL: the host's pg.env first (tools/pg-env.lisp, afl-tog
;; T4b, 2026-10-22), loaded beside this file.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "PG-ENV")
    (load (merge-pathnames "pg-env.lisp" (or *compile-file-truename* *load-truename*)))))

(defpackage #:pg-collation-oracle
  (:use #:cl)
  (:export #:available-p #:unavailable-reason #:icu-version #:icu-locale
           #:compare #:contains #:arbitrate #:run-pg-collation-oracle
           #:+uca-parameter-icu-keys+))
(in-package #:pg-collation-oracle)

(defparameter *psql-candidates*
  '("/Applications/Postgres.app/Contents/Versions/18/bin/psql"
    "/Applications/Postgres.app/Contents/Versions/latest/bin/psql"
    "/opt/homebrew/opt/postgresql@18/bin/psql"
    "/opt/homebrew/opt/postgresql/bin/psql"
    "psql")
  "Where psql may be when the host has no pg.env naming a PG_BIN; the first
   that answers `--version' wins. A pg.env PG_BIN replaces this list
   (PG-ENV:PSQL-CANDIDATES), so its psql is the only one asked.")

(defparameter *database* "postgres")

(defvar *psql* :unknown)
(defvar *unavailable-reason* nil)

(defun unavailable-reason () *unavailable-reason*)

(defun %run (args &key input)
  (handler-case
      (multiple-value-bind (out err code)
          ;; under pg.env's libpq variables, when the host has one
          (uiop:run-program (pg-env:command args)
                            :input (and input (make-string-input-stream input))
                                 :output :string :error-output :string
                                 :ignore-error-status t)
        (values out err code))
    (error (e) (values "" (princ-to-string e) 127))))

(defun available-p ()
  "Is a psql that reaches an ICU-built server available? Decided once."
  (when (eq *psql* :unknown)
    (setf *psql* nil)
    (dolist (c (pg-env:psql-candidates *psql-candidates*))
      (multiple-value-bind (out err code) (%run (list c "--version"))
        (declare (ignore err))
        (when (and (zerop code) (search "PostgreSQL" out))
          (multiple-value-bind (out2 err2 code2)
              (%run (list c "-d" *database* "-X" "-q" "-A" "-t" "-c"
                          "SELECT count(*) FROM pg_collation WHERE collprovider='i'"))
            (cond ((and (zerop code2) (plusp (or (parse-integer out2 :junk-allowed t) 0)))
                   (setf *psql* c) (return))
                  (t (setf *unavailable-reason*
                           (format nil "~a reachable but no ICU collations (~a)" c
                                   (string-trim '(#\Newline) err2)))))))))
    (unless (or *psql* *unavailable-reason*)
      (setf *unavailable-reason* "no psql answers --version"))
    ;; a pg.env that named the psql is part of the reason: the skip says
    ;; WHICH server was asked, never that some other one was (afl-tog T4b)
    (let ((note (pg-env:source-note)))
      (when (and note (null *psql*))
        (setf *unavailable-reason* (format nil "~a: ~a" note *unavailable-reason*)))))
  (and *psql* t))

(defparameter +uca-parameter-icu-keys+
  '(("strength"      "ks" (("primary" . "level1") ("1" . "level1")
                           ("secondary" . "level2") ("2" . "level2")
                           ("tertiary" . "level3") ("3" . "level3")
                           ("quaternary" . "level4") ("4" . "level4")
                           ("identical" . "identic") ("5" . "identic")))
    ("alternate"     "ka" (("non-ignorable" . "noignore") ("shifted" . "shifted")
                           ("blanked" . "shifted")))
    ("maxVariable"   "kv" (("space" . "space") ("punct" . "punct")
                           ("symbol" . "symbol") ("currency" . "currency")))
    ("caseFirst"     "kf" (("upper" . "upper") ("lower" . "lower")))
    ("caseLevel"     "kc" (("yes" . "true") ("no" . "false")))
    ("numeric"       "kn" (("yes" . "true") ("no" . "false")))
    ("backwards"     "kb" (("yes" . "true") ("no" . "false")))
    ("normalization" "kk" (("yes" . "true") ("no" . "false"))))
  "F&O 3.1 §5.3.3 keyword -> ICU/BCP 47 `-u-' key and value map. Beside
   the engine's +UCA-PARAMETER-VALUES+ on purpose: the two tables must
   agree on the keywords, and this one says how each reaches ICU.
   `blanked' has no ICU equivalent; at strengths below quaternary it
   orders identically to `shifted' (UTS #10 §4), which is how the
   oracle answers it. `lang' is the locale; `version' and `reorder'
   are not sent.")

(defun %uca-params (uri)
  (let ((q (position #\? uri)))
    (when q
      (loop for piece in (uiop:split-string (subseq uri (1+ q)) :separator ";")
            for eq = (position #\= piece)
            when eq collect (cons (subseq piece 0 eq) (subseq piece (1+ eq)))))))

(defun icu-locale (uri)
  "The ICU locale a UCA collation URI denotes, or NIL for a URI outside
   the family (codepoint is `C' at the call sites)."
  (when (and (>= (length uri) 36)
             (string= uri "http://www.w3.org/2013/collation/UCA" :end1 36))
    (let* ((params (%uca-params uri))
           (lang (or (cdr (assoc "lang" params :test #'string=)) "und"))
           (keys (loop for (kw . val) in params
                       for row = (assoc kw +uca-parameter-icu-keys+ :test #'string=)
                       for icu = (and row (cdr (assoc val (third row) :test #'string=)))
                       when icu collect (format nil "~a-~a" (second row) icu))))
      (if keys
          (format nil "~a-u-~{~a~^-~}" lang keys)
          lang))))

(defun icu-version ()
  "pg_collation_actual_version of the root ICU collation — the CLDR
   version every answer below is relative to."
  (when (available-p)
    (multiple-value-bind (out err code)
        (%run (list *psql* "-d" *database* "-X" "-q" "-A" "-t" "-c"
                    "SELECT pg_collation_actual_version('und-x-icu'::regcollation)"))
      (declare (ignore err))
      (and (zerop code) (string-trim '(#\Newline #\Space) out)))))

(defun %sql-string (s)
  (with-output-to-string (o)
    (write-char #\' o)
    (loop for c across s do (if (char= c #\') (write-string "''" o) (write-char c o)))
    (write-char #\' o)))

(defun arbitrate (cells)
  "Answer CELLS in one session. Each cell is (kind a b uri) with KIND
   :compare (answer -1/0/1) or :contains / :starts-with / :ends-with
   (answer T/NIL, via LIKE under a nondeterministic collation). Returns
   a list of answers in order, each a string, or :error for a cell
   psql refused. One CREATE COLLATION per distinct URI, all rolled
   back."
  (unless (available-p) (return-from arbitrate nil))
  (let* ((uris (remove-duplicates (remove nil (mapcar #'fourth cells)) :test #'string=))
         (names (loop for u in uris for i from 0 collect (cons u (format nil "oracle_c~d" i))))
         (sql (with-output-to-string (o)
                (format o "BEGIN;~%")
                (loop for (u . name) in names
                      for loc = (icu-locale u)
                      do (if loc
                             (format o "CREATE COLLATION ~a (provider=icu, locale=~a, deterministic=false);~%"
                                     name (%sql-string loc))
                             (format o "CREATE COLLATION ~a (provider=libc, locale='C');~%" name)))
                (loop for (kind a b uri) in cells
                      for coll = (if uri (cdr (assoc uri names :test #'string=)) "\"C\"")
                      for i from 0
                      do (ecase kind
                           (:compare
                            (format o "SELECT ~d, CASE WHEN ~a < ~a COLLATE ~a THEN -1 WHEN ~a > ~a COLLATE ~a THEN 1 ELSE 0 END;~%"
                                    i (%sql-string a) (%sql-string b) coll (%sql-string a) (%sql-string b) coll))
                           (:contains
                            (format o "SELECT ~d, (~a LIKE ~a COLLATE ~a)::int;~%"
                                    i (%sql-string a) (%sql-string (concatenate 'string "%" b "%")) coll))
                           (:starts-with
                            (format o "SELECT ~d, (~a LIKE ~a COLLATE ~a)::int;~%"
                                    i (%sql-string a) (%sql-string (concatenate 'string b "%")) coll))
                           (:ends-with
                            (format o "SELECT ~d, (~a LIKE ~a COLLATE ~a)::int;~%"
                                    i (%sql-string a) (%sql-string (concatenate 'string "%" b)) coll))))
                (format o "ROLLBACK;~%"))))
    (multiple-value-bind (out err code)
        (%run (list *psql* "-d" *database* "-X" "-q" "-A" "-t" "-v" "ON_ERROR_STOP=0")
              :input sql)
      (declare (ignore err code))
      (let ((answers (make-array (length cells) :initial-element :error)))
        (dolist (line (uiop:split-string out :separator '(#\Newline)))
          (let ((bar (position #\| line)))
            (when bar
              (let ((i (parse-integer line :end bar :junk-allowed t)))
                (when (and i (< i (length cells)))
                  (setf (aref answers i) (subseq line (1+ bar))))))))
        (coerce answers 'list)))))

(defun compare (a b uri)
  "-1 / 0 / 1 for A against B under URI (NIL = codepoint), or :error."
  (let ((r (first (arbitrate (list (list :compare a b uri))))))
    (if (stringp r) (parse-integer r) r)))

(defun contains (haystack needle uri)
  (let ((r (first (arbitrate (list (list :contains haystack needle uri))))))
    (cond ((equal r "1") t) ((equal r "0") nil) (t r))))

;;; -------------------------------------------------------------------
;;; The gate suite: the engine's answers against the oracle's
;;; -------------------------------------------------------------------

(defparameter +cells+
  (let ((u "http://www.w3.org/2013/collation/UCA")
        (cp "http://www.w3.org/2005/xpath-functions/collation/codepoint"))
    (list
     ;; the census's baseline rows R4..R9 and the parameter probes
     (list :compare "α" "Α" (format nil "~a?strength=primary" u))
     (list :compare "б" "z" (format nil "~a" u))
     (list :compare "ł" "l" (format nil "~a?strength=primary" u))
     (list :compare "ß" "ss" (format nil "~a?strength=primary" u))
     (list :compare "ß" "ss" (format nil "~a?strength=secondary" u))
     (list :compare "a9" "a10" (format nil "~a?numeric=yes" u))
     (list :compare "Chap2" "Chap10" (format nil "~a?lang=en;numeric=yes" u))
     (list :compare "de-luge" "deluge" (format nil "~a?strength=primary;alternate=shifted" u))
     ;; UTS #10 §10.1.3 IMPLICIT weights: a code point with no table
     ;; entry (U+0378 is unassigned; U+4E2D is a CJK ideograph outside
     ;; the generated blocks) sorts AFTER every explicit primary, and
     ;; two implicit ones sort by code point. The raw-codepoint
     ;; reading answers the opposite for the first two.
     (list :compare (string (code-char #x378)) "a" u)
     (list :compare (string (code-char #x4E2D)) "z" u)
     (list :compare (string (code-char #x4E2D)) (string (code-char #x4E01)) u)
     (list :compare "de-luge" "deluge" (format nil "~a?strength=quaternary;alternate=shifted" u))
     (list :compare "database" "data base" (format nil "~a?lang=en;alternate=blanked;strength=tertiary" u))
     (list :compare "A" "a" (format nil "~a?caseFirst=upper" u))
     (list :compare "a" "A" (format nil "~a" u))
     (list :compare "database" "Database" (format nil "~a?lang=en;strength=tertiary;caseFirst=upper" u))
     (list :compare "DATABASE" "DÃTAbase" (format nil "~a?lang=en;strength=primary;caseLevel=yes;caseFirst=lower" u))
     (list :compare "DATABÃSE" "DÃTABASE" (format nil "~a?lang=en;strength=tertiary;backwards=yes" u))
     (list :compare "cote" "côte" (format nil "~a?lang=fr;backwards=yes" u))
     (list :compare "coté" "côte" (format nil "~a?lang=fr;backwards=yes" u))
     (list :compare "a" "ä" (format nil "~a?strength=secondary" u))
     (list :compare "a" "ä" (format nil "~a?strength=primary" u))
     (list :compare "a" "B" (format nil "~a?strength=primary" u))
     (list :compare "b" "A" (format nil "~a?strength=primary" u))
     (list :compare "abc" "abd" cp)
     (list :compare "B" "a" cp)
     (list :contains "database" "dâta" (format nil "~a?lang=en;strength=primary" u))
     (list :contains "dâtÅbase" "âtabÃse" (format nil "~a?lang=en;strength=primary" u))
     (list :contains "strasse" "ß" (format nil "~a?strength=primary" u))
     (list :contains "xAx" "a" (format nil "~a?strength=primary" u))
     (list :contains "xAx" "a" cp)
     (list :starts-with "Straße" "strass" (format nil "~a?strength=primary" u))
     (list :ends-with "Straße" "SSE" (format nil "~a?strength=primary" u))))
  "The cells the suite arbitrates: the census's baseline rows and one
   cell per §5.3.3 parameter. Expectations are NOT written here — the
   oracle's answer is the expectation, pinned to its version.")

(defun %engine-answer (cell)
  (destructuring-bind (kind a b uri) cell
    (handler-case
        (let ((c (and uri (cl-xml-vocabularies/collation:resolve-collation uri))))
          (ecase kind
            (:compare (princ-to-string (cl-xml-vocabularies/collation:collation-compare
                                        a b :strength (and c (cl-xml-vocabularies/collation:collation-strength c) c))))
            (:contains (if (cl-xml-vocabularies/collation:collation-contains
                            a b :strength (and c (cl-xml-vocabularies/collation:collation-strength c) c)) "1" "0"))
            (:starts-with (if (cl-xml-vocabularies/collation:collation-starts-with
                               a b :strength (and c (cl-xml-vocabularies/collation:collation-strength c) c)) "1" "0"))
            (:ends-with (if (cl-xml-vocabularies/collation:collation-ends-with
                             a b :strength (and c (cl-xml-vocabularies/collation:collation-strength c) c)) "1" "0"))))
      (error (e) (format nil "ERR ~a" e)))))

(defun run-pg-collation-oracle (&key (cells +cells+) verbose)
  "Returns (values pass fail skip). SKIP is the whole cell count when
   the oracle is unavailable — an unarbitrated cell is not a pass."
  (format t "~%--- PostgreSQL/ICU collation oracle ---~%")
  (unless (available-p)
    (format t "  [skipped: ~a]~%" (unavailable-reason))
    (return-from run-pg-collation-oracle (values 0 0 (length cells))))
  (let ((version (icu-version))
        (oracle (arbitrate cells))
        (pass 0) (fail 0))
    (format t "  ICU collation version ~a~%" version)
    (loop for cell in cells for o in oracle
          for e = (%engine-answer cell)
          do (cond ((eq o :error)
                    (incf fail)
                    (format t "  x  ~s — oracle refused~%" cell))
                   ((string= (string-trim " " o) e)
                    (incf pass)
                    (when verbose (format t "  +  ~s = ~a~%" cell e)))
                   (t (incf fail)
                      (format t "  x  ~s — engine ~a, ICU ~a (v~a)~%" cell e o version))))
    (values pass fail 0)))
