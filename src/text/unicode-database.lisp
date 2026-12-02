;;;; unicode-database.lisp — the engine's ONE Unicode version seam (U1,
;;;; 2026-10-22).
;;;;
;;;; Every Unicode question the specs leave to the implementation's Unicode
;;;; version — a regex general category or block (F&O 3.1 §5.6.1 over XSD 1.1
;;;; Part 2 Appendix G), the regex i flag's case folding (F&O 3.1 §5.6.2;
;;;; CaseFolding.txt since internal record plan-0468), fn:normalize-unicode (F&O 3.1
;;;; §5.4.6) — is answered
;;;; from one UNICODE-DATABASE, the version *UNICODE-VERSION* names. The
;;;; tables are generated per version from the pinned UCD files
;;;; (tools/unicode-pins.tsv, tools/fn40-unicode-tables.sh) into
;;;; src/text/ucd/<version>.sexp, and read the first time a version is asked.
;;;;
;;;; Before this, the answers came from three Unicodes at once: cl-unicode's
;;;; 13.0 (heddle's categories, \d, \w), a hand table of XSD's 3.1 block
;;;; ranges with cl-unicode's 13.0 behind it for any name it lacked (a
;;;; script-shaped answer: 88 code points for \p{IsAdlam}, whose block has
;;;; 96), and SBCL's own sb-unicode (normalization). None was chosen; each was
;;;; whatever its library shipped.
;;;;
;;;; Source facts only are read; what UAX #15 derives from them — the full
;;;; composition exclusion and the primary composites — is derived here, once,
;;;; for every version (the Swift port's UnicodeDatabase derives the same).

(in-package #:cl-xml-vocabularies/text)

(defparameter +default-unicode-version+ "15.1.0"
  "THE ONE PLACE that names the Unicode version the engine answers from when
   nothing else is asked for. 15.1.0 because it is the version the QT4
   fn/graphemes.xml set was generated from and the version
   tools/fn40-unicode-tables.sh pins for the F&O 4.0 properties, so the
   engine's tables are one version; and the Swift port's shipped version, so
   both engines answer alike. To move it: a row in tools/unicode-pins.tsv,
   tools/fn40-unicode-tables.sh, and this string.")

(defparameter +shipped-unicode-versions+
  '("3.1.0" "4.1.0" "5.2.0" "6.0.0" "6.2.0" "7.0.0" "9.0.0" "15.1.0")
  "The versions with a table set in src/text/ucd/ — every row of
   tools/unicode-pins.tsv, which the tier-1 drift guard holds this list to.
   Beside the default: the versions the W3C suites ask for (QT3/QT4
   unicode-version 5.2, 6.0, 6.2 and 7.0; XSLT 3.0 regex-classes 3.1, 5.2 and
   6.0, unicode-90 9.0; normalize-unicode's NormalizationTest 4.1.0).")

(defvar *unicode-version* +default-unicode-version+
  "The Unicode version this run answers from: one of
   +SHIPPED-UNICODE-VERSIONS+, as \"major.minor.update\". A processor
   setting: bind it (WITH-UNICODE-VERSION) to run a query or a transform
   under another version. Read where a table is consulted, never cached
   across a change: a compiled regular expression is cached per version.")

(define-condition unicode-version-refused (error)
  ((requested :initarg :requested :reader unicode-version-refused-requested))
  (:report (lambda (c s)
             (format s "Unicode ~a is not shipped: the engine carries tables for ~{~a~^, ~} (tools/unicode-pins.tsv)"
                     (unicode-version-refused-requested c) +shipped-unicode-versions+)))
  (:documentation "A version asked for that has no table set: a refusal that names the
   ones there are, never a silent answer from the default."))

(defun canonical-unicode-version (version)
  "VERSION (\"5.2\", \"5.2.0\", \"15.1\") as the shipped spelling \"5.2.0\";
   UNICODE-VERSION-REFUSED for one with no table set. A catalogue's
   unicode-version dependency writes major.minor."
  (let* ((text (string-trim " " (string version)))
         (parts (count #\. text))
         (full (case parts (0 (format nil "~a.0.0" text)) (1 (format nil "~a.0" text)) (t text))))
    (or (find full +shipped-unicode-versions+ :test #'string=)
        (error 'unicode-version-refused :requested text))))

(defmacro with-unicode-version ((version) &body body)
  "Run BODY answering Unicode questions from VERSION (any spelling
   CANONICAL-UNICODE-VERSION accepts; refused if not shipped)."
  `(let ((*unicode-version* (canonical-unicode-version ,version)))
     ,@body))

(defstruct (unicode-database (:constructor %make-unicode-database) (:conc-name ucd-))
  "One version's tables, read from src/text/ucd/<version>.sexp."
  (version "" :type string)
  (sources #() :type simple-vector)
  (category-names #() :type simple-vector)
  ;; every code point's category id, an index into CATEGORY-NAMES
  (category-ids (make-array 0 :element-type '(unsigned-byte 8))
   :type (simple-array (unsigned-byte 8) (*)))
  ;; Blocks.txt's rows, (START END NAME), in order
  (blocks #() :type simple-vector)
  ;; loose name (UAX #44 LM3) -> ((START . END) …), in Blocks.txt's order
  (block-index (make-hash-table :test 'equal) :type hash-table)
  ;; code point -> nonzero canonical combining class
  (combining-classes (make-hash-table) :type hash-table)
  ;; code point -> (COMPAT-P . CODES)
  (decompositions (make-hash-table) :type hash-table)
  ;; FIRST * #x110000 + SECOND -> primary composite
  (composites (make-hash-table) :type hash-table)
  ;; the second code point of a canonical pair of a non-excluded character
  (composing-seconds (make-hash-table) :type hash-table)
  (listed-exclusions (make-hash-table) :type hash-table)
  ;; code point -> its simple case folding (CaseFolding.txt, C and S), for
  ;; the code points it moves (internal record plan-0468)
  (case-folds (make-hash-table) :type hash-table))

(defvar *unicode-databases* (make-hash-table :test 'equal :synchronized t)
  "Version -> its UNICODE-DATABASE, filled the first time a version is asked.")

(defvar *unicode-database-lock* (sb-thread:make-mutex :name "unicode-database")
  "Held while a table set is read, so two threads asking for one version
   read it once.")

(defun loose-name (name)
  "NAME compared loosely, as UAX #44 LM3 compares property values: case,
   spaces, `-' and `_' ignored — `BasicLatin', `basic_latin' and `Basic
   Latin' are one block."
  (string-downcase (remove-if (lambda (c) (member c '(#\Space #\- #\_))) name)))

(defun unicode-table-path (version)
  "The table set for VERSION, beside this file in the source tree."
  (asdf:system-relative-pathname "cl-xml-vocabularies/text"
                                 (format nil "src/text/ucd/~a.sexp" version)))

(defun read-unicode-tables (version)
  "VERSION's generated plist, read with *READ-EVAL* off: the file holds
   integers, strings and vectors of them, and nothing else may be read."
  (with-open-file (in (unicode-table-path version) :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*read-eval* nil) (*package* (find-package "KEYWORD")))
        (read in)))))

(defun expand-category-runs (runs)
  "RUNS (START ID START ID …) as one id per code point: each run filled to
   the next run's start."
  (let ((ids (make-array #x110000 :element-type '(unsigned-byte 8)))
        (n (length runs)))
    (loop for i from 0 below n by 2
          for start = (aref runs i)
          for end = (if (< (+ i 2) n) (aref runs (+ i 2)) #x110000)
          do (fill ids (aref runs (1+ i)) :start start :end end))
    ids))

(defun derive-compositions (db)
  "UAX #15's primary composites from DB's canonical pairs: a character
   whose canonical mapping is two code points composes unless it is a
   listed exclusion, a non-starter, or its mapping starts with one (the
   singletons are excluded by having one code point) — the Full Composition
   Exclusion, derived from source facts rather than read from
   DerivedNormalizationProps. Also the composing seconds F&O 3.1 §5.4.6
   names for FULLY-NORMALIZED."
  (let ((ccc (ucd-combining-classes db)) (excluded (ucd-listed-exclusions db)))
    (maphash (lambda (code entry)
               (destructuring-bind (compat-p . codes) entry
                 (when (and (not compat-p) (= (length codes) 2))
                   (destructuring-bind (first second) codes
                     (unless (gethash code excluded)
                       (setf (gethash second (ucd-composing-seconds db)) t))
                     (unless (or (gethash code excluded) (gethash code ccc) (gethash first ccc))
                       (setf (gethash (+ (* first #x110000) second) (ucd-composites db)) code))))))
             (ucd-decompositions db))))

(defun make-database-from-tables (plist)
  "A UNICODE-DATABASE from a generated table set's PLIST."
  (let ((db (%make-unicode-database
             :version (getf plist :version)
             :sources (getf plist :sources)
             :category-names (getf plist :category-names)
             :category-ids (expand-category-runs (getf plist :category-runs))
             :blocks (getf plist :blocks))))
    ;; A name may be several rows: Blocks-3.1.0 calls E000..F8FF,
    ;; F0000..FFFFD and 100000..10FFFD each `Private Use'.
    (loop for (start end name) across (ucd-blocks db)
          do (setf (gethash (loose-name name) (ucd-block-index db))
                   (append (gethash (loose-name name) (ucd-block-index db)) (list (cons start end)))))
    (let ((ccc (getf plist :combining-classes)))
      (loop for i from 0 below (length ccc) by 2
            do (setf (gethash (aref ccc i) (ucd-combining-classes db)) (aref ccc (1+ i)))))
    (loop for (code compat . codes) across (getf plist :decompositions)
          do (setf (gethash code (ucd-decompositions db)) (cons (= compat 1) codes)))
    (loop for code across (getf plist :composition-exclusions)
          do (setf (gethash code (ucd-listed-exclusions db)) t))
    (let ((folds (getf plist :case-folds #())))
      (loop for i from 0 below (length folds) by 2
            do (setf (gethash (aref folds i) (ucd-case-folds db)) (aref folds (1+ i)))))
    (derive-compositions db)
    db))

(defun unicode-database (&optional (version *unicode-version*))
  "The UNICODE-DATABASE for VERSION (default: the run's), read from its
   table set the first time it is asked for."
  (let ((v (canonical-unicode-version version)))
    (or (gethash v *unicode-databases*)
        (sb-thread:with-mutex (*unicode-database-lock*)
          (or (gethash v *unicode-databases*)
              (let ((db (make-database-from-tables (read-unicode-tables v))))
                (unless (string= (ucd-version db) v)
                  (error "src/text/ucd/~a.sexp holds the tables of Unicode ~a" v (ucd-version db)))
                (setf (gethash v *unicode-databases*) db)))))))

;;; ── General categories ───────────────────────────────────────────────────

(defun general-category (code &optional (db (unicode-database)))
  "The two-letter general category of CODE (an integer code point) in DB:
   Cn for one the version does not assign."
  (svref (ucd-category-names db) (aref (ucd-category-ids db) code)))

(defun case-fold (code &optional (db (unicode-database)))
  "CODE's simple case folding under DB (CaseFolding.txt, statuses C and S):
   the code point the regex i flag compares it by (spec:fn-40#flags
   “Flags”: case-variants). CODE itself when the version's folding does
   not move it — every code point the version has not assigned among them."
  (gethash code (ucd-case-folds db) code))

(defun category-mask (name db)
  "The category ids NAME denotes in DB as a bit mask — a two-letter
   category, or a one-letter major class (XSD 1.1 Part 2 §G.4.2.2 admits
   both) — or NIL for any other name."
  (let ((names (ucd-category-names db)))
    (case (length name)
      ((1 2) (let ((mask (loop for i from 0 below (length names)
                               for n = (svref names i)
                               when (if (= (length name) 1)
                                        (char= (char n 0) (char name 0))
                                        (string= n name))
                                 sum (ash 1 i))))
               (and (plusp mask) mask)))
      (t nil))))

(defun category-predicate (name &optional (db (unicode-database)))
  "A predicate on characters for the general category NAME (\"Lu\", \"L\")
   in DB, or NIL when NAME is no category."
  (let ((mask (category-mask name db)) (ids (ucd-category-ids db)))
    (declare (type (simple-array (unsigned-byte 8) (*)) ids))
    (and mask
         (let ((mask mask))
           (declare (type (unsigned-byte 32) mask))
           (lambda (char) (logbitp (aref ids (char-code char)) mask))))))

(defun category-ranges (name &optional (db (unicode-database)))
  "The code points of category NAME in DB as sorted disjoint (START . END)
   ranges, or NIL when NAME is no category."
  (let ((mask (category-mask name db)) (ids (ucd-category-ids db)) (out '()) (start nil))
    (when mask
      (dotimes (cp #x110000)
        (let ((in (logbitp (aref ids cp) mask)))
          (cond ((and in (null start)) (setf start cp))
                ((and (not in) start) (push (cons start (1- cp)) out) (setf start nil)))))
      (when start (push (cons start #x10FFFF) out))
      (nreverse out))))

;;; ── Blocks ───────────────────────────────────────────────────────────────

(defparameter +xsd10-block-names+
  '(("greek" (#x370 . #x3FF))
    ("combiningmarksforsymbols" (#x20D0 . #x20FF))
    ("privateuse" (#xE000 . #xF8FF) (#xF0000 . #xFFFFD) (#x100000 . #x10FFFD)))
  "XSD 1.0 Appendix F's names for blocks Unicode has since renamed or split,
   by loose name: IsGreek is Greek and Coptic, IsCombiningMarksforSymbols is
   Combining Diacritical Marks for Symbols, IsPrivateUse ALL THREE
   private-use ranges. Consulted only when the version's Blocks.txt has no
   block of the name (so 3.1.0's own Private Use block answers there), as the
   Swift port's legacyBlocks are.")

(defun block-ranges (name &optional (db (unicode-database)))
  "The (START . END) ranges of the block NAME names in DB (NAME without the
   `Is' of `\\p{IsX}'), compared loosely; XSD 1.0's renamed names after the
   version's own; NIL when the version has no such block."
  (let ((key (loose-name name)))
    (let ((own (gethash key (ucd-block-index db))))
      (cond (own own)
            (t (rest (assoc key +xsd10-block-names+ :test #'string=)))))))

(defun block-of (code &optional (db (unicode-database)))
  "The Blocks.txt name of the block holding CODE in DB, or NIL (No_Block)."
  (let ((blocks (ucd-blocks db)))
    (loop with lo = 0 with hi = (1- (length blocks))
          while (<= lo hi)
          do (let* ((mid (floor (+ lo hi) 2)) (b (svref blocks mid)))
               (cond ((< code (first b)) (setf hi (1- mid)))
                     ((> code (second b)) (setf lo (1+ mid)))
                     (t (return (third b))))))))

;;; ── Normalization (UAX #15) ──────────────────────────────────────────────

(defconstant +hangul-s-base+ #xAC00)
(defconstant +hangul-l-base+ #x1100)
(defconstant +hangul-v-base+ #x1161)
(defconstant +hangul-t-base+ #x11A7)
(defconstant +hangul-l-count+ 19)
(defconstant +hangul-v-count+ 21)
(defconstant +hangul-t-count+ 28)
(defconstant +hangul-n-count+ (* 21 28))
(defconstant +hangul-s-count+ (* 19 21 28))

(defun combining-class (code &optional (db (unicode-database)))
  "The canonical combining class of CODE in DB (0 for most)."
  (gethash code (ucd-combining-classes db) 0))

(defun decomposition-mapping (code &optional (db (unicode-database)))
  "UnicodeData's decomposition mapping of CODE in DB as (COMPAT-P . CODES),
   or NIL; Hangul syllables are algorithmic and not listed."
  (gethash code (ucd-decompositions db)))

(defun decompose-into (code compat db out)
  "Push CODE's full decomposition onto the adjustable vector OUT: the
   mapping applied recursively (compatibility mappings too when COMPAT), a
   Hangul syllable decomposed algorithmically (The Unicode Standard, chapter 3,
   `Conjoining Jamo Behavior')."
  (let ((s (- code +hangul-s-base+)))
    (if (< -1 s +hangul-s-count+)
        (let ((l (+ +hangul-l-base+ (floor s +hangul-n-count+)))
              (v (+ +hangul-v-base+ (floor (mod s +hangul-n-count+) +hangul-t-count+)))
              (tt (+ +hangul-t-base+ (mod s +hangul-t-count+))))
          (vector-push-extend l out)
          (vector-push-extend v out)
          (unless (= tt +hangul-t-base+) (vector-push-extend tt out)))
        (let ((entry (gethash code (ucd-decompositions db))))
          (if (and entry (or compat (not (car entry))))
              (dolist (c (cdr entry)) (decompose-into c compat db out))
              (vector-push-extend code out))))))

(defun canonical-order (codes db)
  "CODES (an adjustable vector) put in canonical order in place: each run of
   non-starters stably sorted by combining class (UAX #15 §1.3)."
  (let ((n (length codes)) (ccc (ucd-combining-classes db)))
    (loop with i = 0
          while (< i n)
          do (if (zerop (gethash (aref codes i) ccc 0))
                 (incf i)
                 (let ((j i))
                   (loop while (and (< j n) (plusp (gethash (aref codes j) ccc 0))) do (incf j))
                   (when (> (- j i) 1)
                     (replace codes (stable-sort (subseq codes i j) #'< :key (lambda (c) (gethash c ccc 0)))
                              :start1 i))
                   (setf i j))))
    codes))

(defun compose-pair (first second db)
  "The primary composite of FIRST + SECOND in DB, or NIL; Hangul LV and LVT
   composed algorithmically."
  (let ((l (- first +hangul-l-base+)) (s (- first +hangul-s-base+)))
    (cond ((and (< -1 l +hangul-l-count+) (< -1 (- second +hangul-v-base+) +hangul-v-count+))
           (+ +hangul-s-base+ (* (+ (* l +hangul-v-count+) (- second +hangul-v-base+)) +hangul-t-count+)))
          ((and (< -1 s +hangul-s-count+) (zerop (mod s +hangul-t-count+))
                (< 0 (- second +hangul-t-base+) +hangul-t-count+))
           (+ first (- second +hangul-t-base+)))
          (t (gethash (+ (* first #x110000) second) (ucd-composites db))))))

(defun canonical-compose (codes db)
  "CODES (decomposed, canonically ordered) canonically composed: each
   character joins the last starter when it is not blocked from it and the
   pair has a primary composite (UAX #15 §1.3, D117)."
  (let ((n (length codes)) (out (make-array (length codes) :fill-pointer 0)) (starter nil) (last-ccc -1))
    (dotimes (i n out)
      (let* ((c (aref codes i)) (ccc (combining-class c db)))
        (let ((composite (and starter
                              ;; not blocked: nothing kept since the starter
                              ;; (LAST-CCC 0 — a kept starter becomes the
                              ;; starter), or everything kept since it of a
                              ;; lower class
                              (or (zerop last-ccc) (< last-ccc ccc))
                              (compose-pair (aref out starter) c db))))
          (cond (composite (setf (aref out starter) composite))
                (t (when (zerop ccc) (setf starter (fill-pointer out)))
                   (setf last-ccc ccc)
                   (vector-push c out))))))))

(defun composing-character-p (code &optional (db (unicode-database)))
  "Is CODE a composing character in DB's Unicode version? fn:normalize-unicode
   defines it for FULLY-NORMALIZED, word for word the same in F&O 3.1 and 4.0:
   spec:fn-31#func-normalize-unicode (implements) “A composing character is a character that is one or both of the following” — optional in 3.1: an implementation may support FULLY-NORMALIZED;
   spec:fn-40#func-normalize-unicode (implements) “A composing character is a character that is one or both of the following” — unchanged in 4.0, and still optional.
   Its two clauses (the second character in the canonical decomposition
   mapping of a character not in the Composition Exclusion Table; of
   non-zero canonical combining class) are DERIVE-COMPOSITIONS's composing
   seconds and COMBINING-CLASS."
  (or (plusp (combining-class code db))
      (and (gethash code (ucd-composing-seconds db)) t)))

(defun fully-normalize (string db)
  "STRING converted to FULLY-NORMALIZED form, by the algorithm F&O 3.1 and
   4.0 state identically:
   spec:fn-31#func-normalize-unicode (implements) “A string is converted to FULLY-NORMALIZED form as follows: if the first character in the string is a composing character, prepend a single space (x20); convert the resulting string to normalization form NFC” — optional in 3.1;
   spec:fn-40#func-normalize-unicode (implements) “A string is converted to FULLY-NORMALIZED form as follows: if the first character in the string is a composing character, prepend a single space (x20); convert the resulting string to normalization form NFC” — unchanged in 4.0, still optional."
  (normalize (if (and (plusp (length string))
                      (composing-character-p (char-code (char string 0)) db))
                 (concatenate 'string " " string)
                 string)
             :nfc db))

(defun normalize (string form &optional (db (unicode-database)))
  "STRING in normalization FORM (:nfc, :nfd, :nfkc, :nfkd or
   :fully-normalized) under DB's Unicode version: full decomposition
   (compatibility mappings for the K forms), canonical ordering, then
   canonical composition for the C forms (UAX #15); :fully-normalized is
   NFC after FULLY-NORMALIZE's leading space. A string wholly below U+00A0
   is its own normal form in all five (no composing character is below it)
   and is returned as it is. FULLY-NORMALIZED was refused (FOCH0003) until
   2026-10-29."
  (cond ((every (lambda (ch) (< (char-code ch) #xA0)) string) string)
        ((eq form :fully-normalized) (fully-normalize string db))
        (t
         (let ((compat (member form '(:nfkc :nfkd)))
               (codes (make-array (length string) :adjustable t :fill-pointer 0)))
           (loop for ch across string do (decompose-into (char-code ch) compat db codes))
           (canonical-order codes db)
           (when (member form '(:nfc :nfkc))
             (setf codes (canonical-compose codes db)))
           (map 'string #'code-char codes)))))
