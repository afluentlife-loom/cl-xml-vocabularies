;;;; unicode-database.lisp — the engine's ONE Unicode version seam (U1,
;;;; 2026-10-22), the OWNED backend of cl-xml-vocabularies/unicode since
;;;; internal record of 2026-12-12 (decision of 2026-12-11): moved here from src/text/ unchanged but for
;;;; its package, the host shim (host.lisp) in place of the engine's host
;;;; layer, the remembered handle (CURRENT-UNICODE: an unversioned call no
;;;; longer resolves the version by name), and the protocol's door
;;;; (OPEN-UNICODE, refusing a version not held unless the caller asks for the
;;;; fallback, decision of 2026-12-11). cl-xml-vocabularies/text re-exports every name.
;;;;
;;;; Every Unicode question the specs leave to the implementation's Unicode
;;;; version — a regex general category or block (F&O 3.1 §5.6.1 over XSD 1.1
;;;; Part 2 Appendix G), the regex i flag's case folding (F&O 3.1 §5.6.2;
;;;; CaseFolding.txt since internal record of 2026-11-23), fn:normalize-unicode (F&O 3.1
;;;; §5.4.6) — is answered
;;;; from one UNICODE-DATABASE, the version *UNICODE-VERSION* names. The
;;;; stock version's tables ship as the ucd-pack src/unicode/ucd/unicode-18.0.0.tsv
;;;; (in the library since internal record of 2026-12-12; src/text/ucd/ until then);
;;;; an older version's are a pack an admin installs, generated from the
;;;; pinned UCD files (tools/unicode-pins.tsv) by `tools/ucd-tables.sh pack'
;;;; (internal record of 2026-12-08); either is read the first time its version is asked.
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

(in-package #:cl-xml-vocabularies/unicode)

(defparameter +stock-unicode-version+ "18.0.0"
  "THE stock Unicode version (decisions of 2026-12-08, 2026-12-08): the one whose tables
   ship in the tree as the ucd-pack src/unicode/ucd/unicode-VERSION.tsv, pinned
   by its manifest beside it (and by no row of tools/unicode-pins.tsv). The
   UV1 guard holds this string to the one stock manifest's version.")

(defparameter +default-unicode-version+ +stock-unicode-version+
  "THE ONE PLACE that names the Unicode version the engine answers from when
   nothing else is asked for: the stock version (decision of 2026-12-09, internal record of 2026-12-08
   slice 3), so regex categories and blocks, the i flag's folds and
   fn:normalize-unicode answer the same Unicode as case mapping, collation and
   the serializer's normalization. Until 2026-12-09 it was 15.1.0, the version
   the QT4 fn/graphemes.xml set was generated from; the grapheme tables
   (tools/fn40-unicode-tables.sh) still are, and are not read through this
   seam. A run names another version by WITH-UNICODE-VERSION.")

(defparameter +installable-unicode-versions+
  '("3.1.0" "4.1.0" "5.2.0" "6.0.0" "6.2.0" "7.0.0" "9.0.0" "15.1.0")
  "The versions an admin may install as packs (decision of 2026-12-08): every row of
   tools/unicode-pins.tsv, which pins each one's sources and which the UV1
   guard holds this list to. The versions the W3C suites ask for (QT3/QT4
   unicode-version 5.2, 6.0, 6.2 and 7.0; XSLT 3.0 regex-classes 3.1, 5.2
   and 6.0, unicode-90 9.0; normalize-unicode's NormalizationTest 4.1.0).")

(defvar *unicode-version* +default-unicode-version+
  "The Unicode version this run answers from: the stock version or an
   installed one (CANONICAL-UNICODE-VERSION), as \"major.minor.update\". A processor
   setting: bind it (WITH-UNICODE-VERSION) to run a query or a transform
   under another version. Read where a table is consulted, never cached
   across a change: a compiled regular expression is cached per version.")

(defvar *unicode-pack-directory*
  (let ((env (uiop:getenv "CL_XML_VOCABULARIES_UNICODE_PACKS")))
    (if (plusp (length env))
        (uiop:ensure-directory-pathname env)
        (merge-pathnames "cl-xml-vocabularies/unicode/" (uiop:xdg-data-home))))
  "Where installed Unicode packs live (internal record of 2026-12-08 slice 2): unicode-VERSION.tsv
   and its manifest, as tools/ucd-tables.sh pack writes them. Data, not cache:
   an admin installs a pack and a cache purge keeps it. Set at load from
   CL_XML_VOCABULARIES_UNICODE_PACKS, else $XDG_DATA_HOME/cl-xml-vocabularies/unicode/.
   A pack is read, and verified, once per image (*UNICODE-DATABASES*).")

(defvar *unicode-packs-found* (%make-table :test 'eq :weakness :key)
  "Pack directory (the pathname *UNICODE-PACK-DIRECTORY* holds, by identity) -> the
   installable versions CANONICAL-UNICODE-VERSION has found a pack for there, so an
   installed version is looked for on the file system once per directory, not at every
   Unicode question UNICODE-DATABASE answers (internal record of 2026-12-09: per call, fn/normalize-unicode.xml
   consed 13,766 MB against 2,673). A directory bound anew — a scratch one with no pack —
   is looked in afresh, so its refusal stands.")

(define-condition unicode-version-refused (unicode-version-unavailable)
  ;; the protocol's UNICODE-VERSION-UNAVAILABLE (decision of 2026-12-11): REQUESTED is
  ;; its slot too, and HELD names what the owned backend holds; the report is
  ;; this one's, unchanged (internal record of 2026-12-12)
  ((requested :initarg :requested :reader unicode-version-refused-requested))
  (:report (lambda (c s)
             (format s "Unicode ~a is neither this engine's stock version nor installable: the engine answers Unicode ~a, and installs packs of ~{~a~^, ~} (tools/unicode-pins.tsv)"
                     (unicode-version-refused-requested c) +stock-unicode-version+ +installable-unicode-versions+)))
  (:documentation "A version asked for that is neither the stock one nor installable: a
   refusal that names the ones there are, never a silent answer from the default."))

(define-condition unicode-pack-absent (unicode-version-refused)
  ((directory :initarg :directory :reader unicode-pack-absent-directory))
  (:report (lambda (c s)
             (let ((v (unicode-version-refused-requested c)))
               (format s "[CXUP0001] Unicode ~a is not installed. This engine answers Unicode ~a; a run that names ~a needs the pack unicode-~a.tsv in ~a — build it with `tools/ucd-tables.sh pack ~a` (sources pinned in tools/unicode-pins.tsv)."
                       v +stock-unicode-version+ v v (namestring (unicode-pack-absent-directory c)) v))))
  (:documentation "An installable version named (bound) with no pack installed and no
   legacy set: refused before any query runs, naming the pack and how to build it.
   The engine's code CXUP0001 (decision of 2026-12-09), its report's first word and
   EVAL:XPATH-ERROR-CODE's answer, so a query answers the code."))

(define-condition unicode-pack-refused (error)
  ((file :initarg :file :reader unicode-pack-refused-file)
   (actual :initarg :actual :reader unicode-pack-refused-actual)
   (expected :initarg :expected :reader unicode-pack-refused-expected)
   (pinned-by :initarg :pinned-by :reader unicode-pack-refused-pinned-by))
  (:report (lambda (c s)
             (format s "[CXUP0002] REFUSING the Unicode pack's ~a: its SHA-256 is ~a, and ~a pins ~a"
                     (unicode-pack-refused-file c) (unicode-pack-refused-actual c)
                     (unicode-pack-refused-pinned-by c) (unicode-pack-refused-expected c))))
  (:documentation "An installed pack whose table file is not its manifest's, or whose
   manifest records a source that is not the pins' (VERIFY-UNICODE-PACK): a pack
   built from other bytes is a refusal, never a different answer. The engine's
   code CXUP0002 (decision of 2026-12-09), as UNICODE-PACK-ABSENT carries CXUP0001."))

(defun canonical-unicode-version (version)
  "VERSION (\"5.2\", \"5.2.0\", \"18.0\") as the spelling \"5.2.0\": the stock
   version, or an installable one whose pack is installed (decision of 2026-12-08;
   the in-repo legacy sets left in internal record of 2026-12-08 slice 3); UNICODE-PACK-ABSENT
   (CXUP0001) for an installable one with no pack,
   UNICODE-VERSION-REFUSED for any other. A catalogue's unicode-version
   dependency writes major.minor."
  (let* ((text (string-trim " " (string version)))
         (parts (count #\. text))
         (full (case parts (0 (format nil "~a.0.0" text)) (1 (format nil "~a.0" text)) (t text))))
    (cond ((string= full +stock-unicode-version+) +stock-unicode-version+)
          ((not (find full +installable-unicode-versions+ :test #'string=))
           (error 'unicode-version-refused :requested text :provider :owned :held (provider-versions)))
          ((member full (gethash *unicode-pack-directory* *unicode-packs-found*) :test #'string=) full)
          ((probe-file (pack-file full :directory *unicode-pack-directory*))
           (push full (gethash *unicode-pack-directory* *unicode-packs-found*))
           full)
          (t (error 'unicode-pack-absent :requested full :directory *unicode-pack-directory*
                                         :provider :owned :held (provider-versions))))))

(defmacro with-unicode-version ((version &key fallback) &body body)
  "Run BODY answering Unicode questions from VERSION (any spelling
   CANONICAL-UNICODE-VERSION accepts). Refused when it is bound, before BODY
   runs: UNICODE-PACK-ABSENT for an installable version not installed,
   UNICODE-VERSION-REFUSED for one neither stock nor installable. With
   FALLBACK true (decision of 2026-12-11: only when the caller asks), a version not
   held is answered by the stock one instead, OPEN-UNICODE signalling the
   warning UNICODE-VERSION-FALLBACK; *UNICODE-VERSION* is then the version
   that answers. Without it the expansion is the one it always was."
  (if fallback
      `(let ((*unicode-version* (unicode-version (open-unicode ,version :fallback ,fallback))))
         ,@body)
      `(let ((*unicode-version* (canonical-unicode-version ,version)))
         ,@body)))

(defstruct (normalization-tables (:constructor %make-normalization-tables) (:conc-name nt-))
  "One database's normalisation data laid out for the per-character path
   (%NORMALIZATION-TABLES): built once from its source-fact tables, the first
   time a string is normalised under it. Each vector is only as long as the
   last code point it answers for; past its end every answer is 0."
  ;; code point -> canonical combining class
  (ccc (make-array 0 :element-type '(unsigned-byte 8)) :type (simple-array (unsigned-byte 8) (*)))
  ;; 1 where a code point has a canonical decomposition (Hangul syllables
  ;; aside: they are decomposed algorithmically)
  (canonical (make-array 0 :element-type 'bit) :type simple-bit-vector)
  ;; 1 where it has any decomposition, canonical or compatibility
  (compatible (make-array 0 :element-type 'bit) :type simple-bit-vector)
  ;; 1 where it can combine with a character before it under NFC: a primary
  ;; composite's second, or a conjoining jamo V or T
  (backward (make-array 0 :element-type 'bit) :type simple-bit-vector)
  ;; code point -> its full canonical / compatibility decomposition, a fixnum
  ;; vector, for the code points whose bit is 1
  (canonical-map (make-hash-table) :type hash-table)
  (compatible-map (make-hash-table) :type hash-table)
  ;; the longest full decomposition, and never less than a Hangul syllable's 3
  (widest 3 :type fixnum))

(defstruct (unicode-database (:constructor %make-unicode-database) (:conc-name ucd-))
  "One version's tables, read from its ucd-pack (the stock one in
   src/unicode/ucd/, an installed one in *UNICODE-PACK-DIRECTORY*)."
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
  ;; CompositionExclusions.txt's code points (the property
  ;; Composition_Exclusion); F&O's composing seconds, derived from them,
  ;; are cl-xml-vocabularies/text's since internal record of 2026-12-12
  (listed-exclusions (make-hash-table) :type hash-table)
  ;; code point -> its simple case folding (CaseFolding.txt, C and S), for
  ;; the code points it moves (internal record of 2026-11-23)
  (case-folds (make-hash-table) :type hash-table)
  ;; code point -> its Numeric_Value (UnicodeData field 8), a rational
  ;; (internal record of 2026-12-11); NIL when the pack has no numeric-value table (one built
  ;; before it)
  (numeric-values nil :type (or null hash-table))
  ;; UAX #15's quick check (internal record of 2026-12-12): one bit per code point, 1 where text
  ;; may be split before it for NFC / NFD (NORMALIZATION-BOUNDARIES), derived
  ;; from this database the first time NORMALIZE asks for the form
  (nfc-boundaries nil :type (or null simple-bit-vector))
  (nfd-boundaries nil :type (or null simple-bit-vector))
  ;; the normalisation path's typed tables (NORMALIZATION-TABLES), built from
  ;; this database the first time a string is normalised under it
  (normalization nil :type (or null normalization-tables)))

(defvar *unicode-databases* (%make-table :test 'equal)
  "Version -> its UNICODE-DATABASE, filled the first time a version is asked.")

(defvar *unicode-database-lock* (%make-lock "unicode-database")
  "Held while a table set is read, so two threads asking for one version
   read it once.")

(defun loose-name (name)
  "NAME compared loosely, as UAX #44 LM3 compares property values: case,
   spaces, `-' and `_' ignored — `BasicLatin', `basic_latin' and `Basic
   Latin' are one block."
  (string-downcase (remove-if (lambda (c) (member c '(#\Space #\- #\_))) name)))

(defun pack-file (version &key manifest (directory (asdf:system-relative-pathname "cl-xml-vocabularies/unicode"
                                                                                  "src/unicode/ucd/")))
  "VERSION's ucd-pack table file in DIRECTORY (the stock one, src/unicode/ucd/,
   by default: the library's own since internal record of 2026-12-12, src/text/ucd/ before), or
   with MANIFEST its manifest."
  (merge-pathnames (format nil "unicode-~a~:[~;.manifest~].tsv" version manifest) directory))

;;; ── ucd-pack 1: the one format, stock and installed (decision of 2026-12-08) ─────
;;;
;;; tools/ucd-tables.lisp WRITE-PACK's neutral form: UTF-8 lines, `#' a
;;; comment, `@pack 1 VERSION' heading the file, `@table NAME FIELD…'
;;; opening a table, every other line one row of TAB-separated fields, code
;;; points hexadecimal, a mapping code points separated by spaces, ranges
;;; inclusive. Beside it, unicode-VERSION.manifest.tsv: a `source' row per
;;; UCD file (name, URL, size, SHA-256) and a `table' row for the table file.

(defparameter +pack-category-names+
  #("Lu" "Ll" "Lt" "Lm" "Lo" "Mn" "Mc" "Me" "Nd" "Nl" "No" "Pc" "Pd" "Ps" "Pe"
    "Pi" "Pf" "Po" "Zs" "Zl" "Zp" "Sm" "Sc" "Sk" "So" "Cc" "Cf" "Cs" "Co" "Cn")
  "The general categories in the order a category id indexes (the generator's and the Swift port's).")

(defparameter +pack-tables+
  '(("general-category" :category-runs :runs) ("block" :blocks :rows)
    ("combining-class" :combining-classes :classes) ("decomposition" :decompositions :decompositions)
    ("composition-exclusion" :composition-exclusions :codes) ("case-fold-simple" :case-folds :pairs)
    ("case-fold-full" :case-folds-full :mappings) ("upper-simple" :simple-upper :pairs)
    ("lower-simple" :simple-lower :pairs) ("upper-special" :special-upper :mappings)
    ("lower-special" :special-lower :mappings) ("lower-final-sigma" :final-sigma :mappings)
    ("cased" :cased :ranges) ("case-ignorable" :case-ignorable :ranges)
    ("numeric-value" :numeric-values :values))
  "Each pack table: its name, the plist key MAKE-DATABASE-FROM-TABLES (or the
   owned provider) reads, and the shape of its rows.")

(defun %pack-split (text char)
  (loop with start = 0 for at = (position char text :start start)
        collect (subseq text start at) while at do (setf start (1+ at))))

(defun %pack-row (shape fields)
  "The elements one row of SHAPE adds to its table's vector."
  (flet ((hex (s) (parse-integer s :radix 16))
         (hexes (s) (loop for tok in (%pack-split s #\Space) when (plusp (length tok)) collect (parse-integer tok :radix 16))))
    (destructuring-bind (a &optional b c) fields
      (ecase shape
        (:runs (list (hex a) (or (position c +pack-category-names+ :test #'string=)
                                 (error "ucd-pack: unknown general category ~s" c))))
        (:rows (list (list (hex a) (hex b) c)))
        (:classes (list (hex a) (parse-integer b)))
        ((:pairs :ranges) (list (hex a) (hex b)))
        (:decompositions (list (list* (hex a) (if (string= b "compat") 1 0) (hexes c))))
        (:codes (list (hex a)))
        ;; a rational as UnicodeData writes it, 3, -1/2 or 2/12: no Lisp reader
        (:values (list (hex a) (let ((slash (position #\/ b)))
                                 (if slash
                                     (/ (parse-integer b :end slash) (parse-integer b :start (1+ slash)))
                                     (parse-integer b)))))
        (:mappings (list (cons (hex a) (hexes b))))))))

(defun read-unicode-pack (path)
  "PATH's ucd-pack 1 tables as the plist MAKE-DATABASE-FROM-TABLES takes
   (with the owned provider's case tables where the pack has them): THE
   engine's one reader of Unicode tables, for the stock version and an
   installed pack alike (decision of 2026-12-08). No Lisp reader is involved."
  (let ((plist '()) (version nil) (key nil) (shape nil) (rows '()))
    (flet ((close-table () (when key (setf (getf plist key) (coerce (nreverse rows) 'vector)) (setf rows '()))))
      (with-open-file (in path :external-format :utf-8)
        (loop for line = (read-line in nil) while line
              unless (or (zerop (length line)) (char= (char line 0) #\#))
                do (let ((fields (%pack-split line #\Tab)))
                     (cond ((string= (first fields) "@pack")
                            (unless (equal (second fields) "1") (error "~a is not ucd-pack 1" path))
                            (setf version (third fields)))
                           ((string= (first fields) "@table")
                            (close-table)
                            (destructuring-bind (&optional k s)
                                (rest (assoc (second fields) +pack-tables+ :test #'string=))
                              (unless k (error "~a: unknown table ~s" path (second fields)))
                              (setf key k shape s)))
                           (key (dolist (x (%pack-row shape fields)) (push x rows)))
                           (t (error "~a: a row before any @table" path))))))
      (close-table))
    (list* :version version :category-names +pack-category-names+ plist)))

(defun read-pack-manifest (path)
  "PATH's ucd-pack manifest as (:VERSION V :SOURCES ((NAME URL SIZE SHA256) …) :TABLE (NAME SIZE SHA256))."
  (let ((version nil) (sources '()) (table nil))
    (with-open-file (in path :external-format :utf-8)
      (loop for line = (read-line in nil) while line
            for f = (%pack-split line #\Tab)
            do (cond ((string= (first f) "@pack") (setf version (third f)))
                     ((string= (first f) "source")
                      (push (list (second f) (third f) (parse-integer (fourth f)) (fifth f)) sources))
                     ((string= (first f) "table")
                      (setf table (list (second f) (parse-integer (third f)) (fourth f)))))))
    (list :version version :sources (nreverse sources) :table table)))

(defun %source-row (base rows)
  "The manifest source row of ROWS for the UCD file BASE: one named BASE.txt
   (the stock manifest) or BASE-VERSION.txt (a pack built from the pins)."
  (find-if (lambda (row)
             (let ((name (first row)))
               (and (> (length name) (length base))
                    (string= base name :end2 (length base))
                    (find (char name (length base)) ".-"))))
           rows))

(defun pack-tables (table manifest)
  "The pack TABLE's plist (READ-UNICODE-PACK), its :SOURCES the SHA-256 of
   UnicodeData, CompositionExclusions, Blocks and CaseFolding as MANIFEST
   pins them (%SOURCE-ROW)."
  (let ((plist (read-unicode-pack table))
        (rows (getf (read-pack-manifest manifest) :sources)))
    (setf (getf plist :sources)
          (map 'vector (lambda (base) (fourth (%source-row base rows)))
               '("UnicodeData" "CompositionExclusions" "Blocks" "CaseFolding")))
    plist))

(defun unicode-pins-row (version)
  "VERSION's row of tools/unicode-pins.tsv as ((BASE SHA256) …), the five
   files it pins (decision of 2026-12-08), or NIL when no row names VERSION."
  (with-open-file (in (asdf:system-relative-pathname "cl-xml-vocabularies/unicode" "tools/unicode-pins.tsv")
                      :external-format :utf-8)
    (loop for line = (read-line in nil) while line
          for f = (%pack-split line #\Tab)
          when (string= (first f) version)
            return (mapcar #'list '("UnicodeData" "CompositionExclusions" "Blocks" "NormalizationTest" "CaseFolding")
                           (list (third f) (fourth f) (fifth f) (sixth f) (eighth f))))))

(defun verify-unicode-pack (version &optional (directory *unicode-pack-directory*))
  "VERSION's installed pack in DIRECTORY, verified before its first read: the
   table file's SHA-256 must be its manifest's `table' row, and each file
   tools/unicode-pins.tsv pins for VERSION must be a `source' row of the
   manifest with the pinned SHA-256; else UNICODE-PACK-REFUSED, naming the
   file and both hashes. The table file and the manifest."
  (let* ((table (pack-file version :directory directory))
         (manifest (pack-file version :manifest t :directory directory))
         (m (read-pack-manifest manifest))
         (got (with-open-file (in table :element-type '(unsigned-byte 8))
                (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
                  (read-sequence octets in)
                  ;; %SHA256-HEX is owned-unicode.lisp's, loaded after this file (internal record of 2026-12-08)
                  (funcall '%sha256-hex octets)))))
    (unless (equal got (third (getf m :table)))
      (error 'unicode-pack-refused :file (file-namestring table) :actual got
                                   :expected (third (getf m :table)) :pinned-by (file-namestring manifest)))
    (loop for (base sha) in (unicode-pins-row version)
          for row = (%source-row base (getf m :sources))
          unless (equal (fourth row) sha)
            do (error 'unicode-pack-refused :file (if row (first row) (format nil "~a-~a.txt" base version))
                                            :actual (or (fourth row) "(no row in the manifest)")
                                            :expected sha :pinned-by "tools/unicode-pins.tsv"))
    (values table manifest)))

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
   DerivedNormalizationProps. (F&O's composing seconds for FULLY-NORMALIZED
   are derived in cl-xml-vocabularies/text since internal record of 2026-12-12, from
   DECOMPOSITION-MAPPING and COMPOSITION-EXCLUSION-P.)"
  (let ((ccc (ucd-combining-classes db)) (excluded (ucd-listed-exclusions db)))
    (maphash (lambda (code entry)
               (destructuring-bind (compat-p . codes) entry
                 (when (and (not compat-p) (= (length codes) 2))
                   (destructuring-bind (first second) codes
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
    (let ((numeric (getf plist :numeric-values)))
      (when numeric
        (setf (ucd-numeric-values db) (make-hash-table))
        (loop for i from 0 below (length numeric) by 2
              do (setf (gethash (aref numeric i) (ucd-numeric-values db)) (aref numeric (1+ i))))))
    (derive-compositions db)
    db))

(defun unicode-version-tables (v)
  "The table plist of V (canonical): the stock pack for the stock version
   (READ-UNICODE-PACK, decision of 2026-12-08); an installable version's installed
   pack, verified first (VERIFY-UNICODE-PACK). A pack carries the version
   seam's tables only (decision of 2026-12-08)."
  (if (string= v +stock-unicode-version+)
      (pack-tables (pack-file v) (pack-file v :manifest t))
      (multiple-value-call #'pack-tables (verify-unicode-pack v))))

;;; ── The protocol's door, owned (internal record of 2026-12-12; the convention of internal record of 2026-12-11 round 2) ──
;;;
;;; A HANDLE is a provider at one Unicode version; the owned backend's handle
;;; IS its UNICODE-DATABASE, so every operation below takes one as it always
;;; took DB. The backend is chosen at load time (this file is loaded, or
;;; another backend's is, in its place): no generic function on a
;;; per-character path. A version is resolved, or refused, in one place,
;;; CANONICAL-UNICODE-VERSION, reached through OPEN-UNICODE, WITH-UNICODE-VERSION
;;; or, once per change of the run's version, CURRENT-UNICODE.

(defvar *current-unicode* nil
  "The remembered handle: (VERSION DIRECTORY . DATABASE), VERSION and
   DIRECTORY the very objects *UNICODE-VERSION* and *UNICODE-PACK-DIRECTORY*
   held when DATABASE was resolved for them. Replaced whole, never mutated, so
   a thread reads one consistent cell. Keyed on the pack directory too: a
   directory bound anew is resolved afresh, so its refusal (CXUP0001) stands,
   as *UNICODE-PACKS-FOUND*'s does.")

(defun %resolve-current-unicode (version directory)
  "CURRENT-UNICODE's miss: VERSION's database, resolved (and refused) as
   UNICODE-DATABASE resolves it, then remembered for VERSION and DIRECTORY."
  (let ((db (unicode-database version)))
    (setf *current-unicode* (list* version directory db))
    db))

(declaim (inline current-unicode))

(defun current-unicode ()
  "The handle for the run's version, *UNICODE-VERSION*, under the loaded
   backend: resolved once and remembered by EQ on *UNICODE-VERSION* and
   *UNICODE-PACK-DIRECTORY* (internal record of 2026-12-12), where an unversioned call resolved
   the version by name at every call until then (internal record of 2026-12-11 H12: about 35 ns on
   SBCL, 230 on CCL). Every operation's handle defaults to it; inline, so the
   remembered case is two special reads and two EQ tests at the call."
  (let ((cell *current-unicode*) (version *unicode-version*) (directory *unicode-pack-directory*))
    (if (and cell (eq (car cell) version) (eq (cadr cell) directory))
        (cddr cell)
        (%resolve-current-unicode version directory))))

(defun unicode-database (&optional (version nil version-p))
  "The UNICODE-DATABASE for VERSION, read from its tables
   (UNICODE-VERSION-TABLES) the first time it is asked for. With no VERSION,
   the run's: CURRENT-UNICODE, the handle remembered for *UNICODE-VERSION*
   (internal record of 2026-12-12), which resolves the version only when it changed."
  (if (not version-p)
      (current-unicode)
      (let ((v (canonical-unicode-version version)))
        (or (gethash v *unicode-databases*)
            (%with-lock (*unicode-database-lock*)
              (or (gethash v *unicode-databases*)
                  (let ((db (make-database-from-tables (unicode-version-tables v))))
                    (unless (string= (ucd-version db) v)
                      (error "the tables read for Unicode ~a hold the tables of Unicode ~a" v (ucd-version db)))
                    (setf (gethash v *unicode-databases*) db))))))))

(defun unicode-version (handle)
  "The Unicode version HANDLE answers, \"major.minor.update\": after a
   fallback (OPEN-UNICODE :FALLBACK T), the version that answers, not the one
   asked for."
  (ucd-version handle))

(defun provider-name ()
  "The loaded backend: :OWNED, the engine's own tables."
  :owned)

(defun provider-versions ()
  "The versions the owned backend holds: the stock one first, then each
   installable version whose pack is installed in *UNICODE-PACK-DIRECTORY*,
   in +INSTALLABLE-UNICODE-VERSIONS+'s order. Read from the file system
   (PROBE-FILE), never through CANONICAL-UNICODE-VERSION or its found-pack
   cache, so asking changes nothing."
  (cons +stock-unicode-version+
        (remove-if-not (lambda (v) (probe-file (pack-file v :directory *unicode-pack-directory*)))
                       +installable-unicode-versions+)))

(defun provider-operations (&optional handle)
  "The operations the owned backend answers at HANDLE: every one the
   protocol names (+UNICODE-OPERATIONS+), each wholly. The string case
   operations answer at the owned version, whatever the handle (decision
   2401)."
  (declare (ignore handle))
  (copy-list +unicode-operations+))

(defun %require-operations (handle require)
  "HANDLE, when the backend answers every operation REQUIRE names at it;
   else UNICODE-OPERATION-UNSUPPORTED naming the first it does not: a gap
   found when the handle is made, not halfway through a run."
  (let ((answered (provider-operations handle)))
    (dolist (operation require handle)
      (unless (find operation answered :key (lambda (entry) (if (consp entry) (car entry) entry)))
        (error 'unicode-operation-unsupported :provider (provider-name) :operation operation)))))

(defun open-unicode (version &key fallback require)
  "The handle for VERSION (any spelling CANONICAL-UNICODE-VERSION accepts):
   THE place a version is resolved or refused (decision of 2026-12-11). A version the
   backend does not hold is REFUSED by default — UNICODE-VERSION-REFUSED, or
   UNICODE-PACK-ABSENT (CXUP0001) for an installable one not installed, each a
   UNICODE-VERSION-UNAVAILABLE naming the versions held. Only with FALLBACK
   true does the stock version answer instead, after the warning
   UNICODE-VERSION-FALLBACK; UNICODE-VERSION of the handle then says which
   version answers. A pack that is installed but not its pins'
   (UNICODE-PACK-REFUSED, CXUP0002) is refused whatever FALLBACK says: it is
   no missing version but other bytes. REQUIRE, a list of operation names,
   refuses at once (UNICODE-OPERATION-UNSUPPORTED) when one is not answered."
  (%require-operations
   (handler-bind ((unicode-version-unavailable
                    (lambda (c)
                      (when fallback
                        (warn 'unicode-version-fallback
                              :provider (provider-name)
                              :requested (unicode-version-unavailable-requested c)
                              :answered +stock-unicode-version+)
                        (return-from open-unicode
                          (%require-operations (unicode-database +stock-unicode-version+) require))))))
     (unicode-database version))
   require))

;; The two hottest operations, INLINE ONLY BY OPT-IN (internal record of 2026-12-11 round 2's
;; mechanism (c)): declaimed inline here so their bodies are kept, then
;; NOTINLINE below, so a caller inlines them only under its own
;; (DECLARE (INLINE GENERAL-CATEGORY CASE-FOLD)) — and must be recompiled
;; when the backend changes, which nothing else here asks of it.
(declaim (inline general-category case-fold))

;;; ── General categories ───────────────────────────────────────────────────

(defun general-category (code &optional (db (current-unicode)))
  "The two-letter general category of CODE (an integer code point) in DB:
   Cn for one the version does not assign."
  (svref (ucd-category-names db) (aref (ucd-category-ids db) code)))

(defun case-fold (code &optional (db (current-unicode)))
  "CODE's simple case folding under DB (CaseFolding.txt, statuses C and S):
   the code point the regex i flag compares it by (spec:fn-40#flags
   “Flags”: case-variants). CODE itself when the version's folding does
   not move it — every code point the version has not assigned among them."
  (gethash code (ucd-case-folds db) code))

(declaim (notinline general-category case-fold))

(defun decimal-digit-value (code &optional (db (current-unicode)))
  "CODE's decimal digit value (0-9) in DB, or NIL when CODE is not Nd.
   Derived from the general-category table, which is all the pack carries:
   the Unicode Character Encoding Stability Policy makes the Nd characters
   exactly those with Numeric_Type=Decimal, encoded in contiguous runs of
   ten ascending from zero, so the value is CODE's offset in its maximal Nd
   run, modulo 10 (internal record of 2026-12-10; measured on the stock pack: 72 runs, every one
   whole decades, and equal to SBCL's decimal value at all 680 code points
   both versions assign Nd)."
  (let ((ids (ucd-category-ids db))
        (nd (position "Nd" (ucd-category-names db) :test #'string=)))
    (when (= (aref ids code) nd)
      (loop for start downfrom code
            while (and (> start 0) (= (aref ids (1- start)) nd))
            finally (return (mod (- code start) 10))))))

(defun numeric-value (code &optional (db (current-unicode)))
  "CODE's Numeric_Value in DB, as UnicodeData's field 8 writes it — an
   integer or a ratio (½ is 1/2, U+0F33 is -1/2) — or NIL when the field is
   empty: the pack's numeric-value table (internal record of 2026-12-11, decision of 2026-12-11). Field 8
   only, so the Unihan numerals (一, 三) have none, as in SBCL's
   NUMERIC-VALUE. An installed pack built before that table has none to
   ask: the stock pack's table answers it."
  (let ((table (or (ucd-numeric-values db)
                   (ucd-numeric-values (unicode-database +stock-unicode-version+)))))
    (and table (values (gethash code table)))))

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

(defun category-predicate (name &optional (db (current-unicode)))
  "A predicate on characters for the general category NAME (\"Lu\", \"L\")
   in DB, or NIL when NAME is no category."
  (let ((mask (category-mask name db)) (ids (ucd-category-ids db)))
    (declare (type (simple-array (unsigned-byte 8) (*)) ids))
    (and mask
         (let ((mask mask))
           (declare (type (unsigned-byte 32) mask))
           (lambda (char) (logbitp (aref ids (char-code char)) mask))))))

(defun category-ranges (name &optional (db (current-unicode)))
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
;;;
(defun block-ranges (name &optional (db (current-unicode)))
  "The (START . END) ranges of the block NAME names in DB's Blocks.txt,
   compared loosely (UAX #44 LM3); NIL when the version has no such block.
   The version's own blocks only: XSD 1.0's names for renamed blocks are
   cl-xml-vocabularies/text's BLOCK-RANGES, over this (internal record of 2026-12-12)."
  (gethash (loose-name name) (ucd-block-index db)))

(defun block-of (code &optional (db (current-unicode)))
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

(defun combining-class (code &optional (db (current-unicode)))
  "The canonical combining class of CODE in DB (0 for most)."
  (gethash code (ucd-combining-classes db) 0))

(defun decomposition-mapping (code &optional (db (current-unicode)))
  "UnicodeData's decomposition mapping of CODE in DB as (COMPAT-P . CODES),
   or NIL; Hangul syllables are algorithmic and not listed."
  (gethash code (ucd-decompositions db)))

(defun composition-exclusion-p (code &optional (db (current-unicode)))
  "Is CODE listed in DB's CompositionExclusions.txt — the UCD property
   Composition_Exclusion? The listed exclusions only, not the Full
   Composition Exclusion that UAX #15 derives from them, the singletons and
   the non-starter decompositions (DERIVE-COMPOSITIONS). An operation since
   internal record of 2026-12-12, so that a caller can derive F&O's composing character outside
   the library."
  (and (gethash code (ucd-listed-exclusions db)) t))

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

;;; ── The per-character path over typed tables ────────────────────────────
;;;
;;; DECOMPOSE-INTO, CANONICAL-ORDER and CANONICAL-COMPOSE above are the
;;; algorithm over the source-fact tables, a hash lookup per character and
;;; per step. NORMALIZE takes the same algorithm over tables laid out for it
;;; once per database (NORMALIZATION-TABLES): combining classes in a dense
;;; byte vector, a bit per code point for "decomposes" and for "combines
;;; backward", every decomposition flattened once into a fixnum vector, one
;;; fixnum buffer ordered by insertion sort and composed in place, and a
;;; composite asked for only when the second character can combine backward.
;;; The answers are the same; about half the time went to the hash lookups
;;; and most of the rest to generic arithmetic on untyped vectors.

(declaim (inline %class-of %bit-of %ensure-codes %ensure-characters))

(defun %class-of (code classes)
  "CODE's canonical combining class in CLASSES (NT-CCC): 0 past its end."
  (declare (type fixnum code) (type (simple-array (unsigned-byte 8) (*)) classes))
  (if (< code (length classes)) (aref classes code) 0))

(defun %bit-of (code bits)
  "CODE's bit in BITS: 0 past its end."
  (declare (type fixnum code) (type simple-bit-vector bits))
  (if (< code (length bits)) (sbit bits code) 0))

(defun %ensure-codes (codes m more)
  "CODES, or a longer buffer holding its first M, with room for MORE after them."
  (declare (type (simple-array fixnum (*)) codes) (type fixnum m more))
  (if (<= (+ m more) (length codes))
      codes
      (let ((longer (make-array (max (* 2 (length codes)) (+ m more 16)) :element-type 'fixnum)))
        (replace longer codes :end2 m)
        longer)))

(defun %ensure-characters (out w more)
  "OUT, or a longer string holding its first W characters, with room for MORE after them."
  (declare (type (simple-array character (*)) out) (type fixnum w more))
  (if (<= (+ w more) (length out))
      out
      (let ((longer (make-string (max (* 2 (length out)) (+ w more 16)))))
        (replace longer out :end2 w)
        longer)))

(defun %key-limit (table &optional (floor 0))
  "One past the greatest code point keyed in TABLE, and at least FLOOR."
  (let ((limit floor))
    (maphash (lambda (code value) (declare (ignore value)) (setf limit (max limit (1+ code)))) table)
    limit))

(defun %flat-decomposition (code compat db)
  "CODE's full decomposition in DB (DECOMPOSE-INTO, compatibility mappings too
   when COMPAT) as a fixnum vector."
  (let ((codes (make-array 4 :adjustable t :fill-pointer 0)))
    (decompose-into code compat db codes)
    (coerce codes '(simple-array fixnum (*)))))

(defun build-normalization-tables (db)
  "DB's NORMALIZATION-TABLES, from its combining classes, its decompositions
   (each flattened once, recursively, by DECOMPOSE-INTO) and its primary
   composites' seconds (%COMPOSITE-SECONDS), with the conjoining jamo V and T
   that Hangul composes algorithmically."
  (let* ((classes (ucd-combining-classes db))
         (decompositions (ucd-decompositions db))
         (seconds (%composite-seconds db))
         (limit (%key-limit decompositions))
         (nt (%make-normalization-tables
              :ccc (make-array (%key-limit classes) :element-type '(unsigned-byte 8) :initial-element 0)
              :canonical (make-array limit :element-type 'bit :initial-element 0)
              :compatible (make-array limit :element-type 'bit :initial-element 0)
              :backward (make-array (%key-limit seconds (+ +hangul-t-base+ +hangul-t-count+))
                                    :element-type 'bit :initial-element 0))))
    (maphash (lambda (code class) (setf (aref (nt-ccc nt) code) class)) classes)
    (maphash (lambda (code entry)
               (let ((full (%flat-decomposition code t db)))
                 (setf (sbit (nt-compatible nt) code) 1
                       (gethash code (nt-compatible-map nt)) full
                       (nt-widest nt) (max (nt-widest nt) (length full))))
               (unless (car entry)
                 (setf (sbit (nt-canonical nt) code) 1
                       (gethash code (nt-canonical-map nt)) (%flat-decomposition code nil db))))
             decompositions)
    (maphash (lambda (code yes) (declare (ignore yes)) (setf (sbit (nt-backward nt) code) 1)) seconds)
    (fill (nt-backward nt) 1 :start +hangul-v-base+ :end (+ +hangul-v-base+ +hangul-v-count+))
    (fill (nt-backward nt) 1 :start (1+ +hangul-t-base+) :end (+ +hangul-t-base+ +hangul-t-count+))
    nt))

(defun %normalization-tables (db)
  "DB's NORMALIZATION-TABLES, built the first time they are asked for
   (BUILD-NORMALIZATION-TABLES) and kept in DB. Two threads asking at once may
   each build them: they build the same tables, and whichever is kept answers
   alike."
  (or (ucd-normalization db)
      (setf (ucd-normalization db) (build-normalization-tables db))))

(defun %decompose-run (string start end compat nt codes)
  "The characters START..END of STRING fully decomposed into CODES from the
   start: each by its flattened decomposition in NT when its bit says it has
   one (the canonical ones, or any when COMPAT), a Hangul syllable
   algorithmically (The Unicode Standard, chapter 3, `Conjoining Jamo
   Behavior'), any other as itself. Returns CODES, or the longer buffer it
   outgrew, and the count."
  (declare (type (simple-array character (*)) string) (type fixnum start end)
           (type normalization-tables nt) (type (simple-array fixnum (*)) codes)
           (optimize speed))
  (let ((bits (if compat (nt-compatible nt) (nt-canonical nt)))
        (table (if compat (nt-compatible-map nt) (nt-canonical-map nt)))
        (widest (nt-widest nt))
        (m 0))
    (declare (type fixnum widest m))
    (loop for i of-type fixnum from start below end
          do (let* ((code (char-code (schar string i)))
                    (s (- code +hangul-s-base+)))
               (declare (type fixnum code s))
               (setf codes (%ensure-codes codes m widest))
               (cond ((< -1 s +hangul-s-count+)
                      (setf (aref codes m) (+ +hangul-l-base+ (floor s +hangul-n-count+))
                            (aref codes (+ m 1)) (+ +hangul-v-base+ (floor (mod s +hangul-n-count+) +hangul-t-count+)))
                      (incf m 2)
                      (let ((tt (mod s +hangul-t-count+)))
                        (unless (zerop tt)
                          (setf (aref codes m) (+ +hangul-t-base+ tt))
                          (incf m))))
                     ((= 1 (%bit-of code bits))
                      (let ((full (gethash code table)))
                        (declare (type (simple-array fixnum (*)) full))
                        (replace codes full :start1 m)
                        (incf m (length full))))
                     (t (setf (aref codes m) code)
                        (incf m)))))
    (values codes m)))

(defun %order-run (codes m classes)
  "The first M of CODES put in canonical order in place, as CANONICAL-ORDER
   orders them: each non-starter moved back past every character before it of
   a higher combining class in CLASSES, so each run of non-starters is stably
   sorted by class and no starter moves."
  (declare (type (simple-array fixnum (*)) codes) (type fixnum m)
           (type (simple-array (unsigned-byte 8) (*)) classes) (optimize speed))
  (loop for i of-type fixnum from 1 below m
        do (let* ((code (aref codes i)) (class (%class-of code classes)))
             (unless (zerop class)
               (let ((j (1- i)))
                 (declare (type fixnum j))
                 (loop while (and (>= j 0) (> (%class-of (aref codes j) classes) class))
                       do (setf (aref codes (1+ j)) (aref codes j))
                          (decf j))
                 (setf (aref codes (1+ j)) code)))))
  codes)

(defun %compose-run (codes m nt db)
  "The first M of CODES (decomposed, canonically ordered) canonically composed
   in place, as CANONICAL-COMPOSE composes them; the new count. COMPOSE-PAIR is
   asked only when the second character can combine backward (NT-BACKWARD): no
   other pair has a composite."
  (declare (type (simple-array fixnum (*)) codes) (type fixnum m)
           (type normalization-tables nt) (optimize speed))
  (let ((classes (nt-ccc nt)) (backward (nt-backward nt))
        (w 0) (starter -1) (last-class -1))
    (declare (type fixnum w starter last-class))
    (dotimes (r m w)
      (let* ((code (aref codes r)) (class (%class-of code classes))
             ;; not blocked: nothing kept since the starter, or everything
             ;; kept since it of a lower class
             (composite (and (>= starter 0)
                             (= 1 (%bit-of code backward))
                             (or (zerop last-class) (< last-class class))
                             (compose-pair (aref codes starter) code db))))
        (if composite
            (setf (aref codes starter) composite)
            (progn (when (zerop class) (setf starter w))
                   (setf last-class class
                         (aref codes w) code)
                   (incf w)))))))

(defun %normalize-run (string start end compat compose db codes)
  "UAX #15 over the characters START..END of STRING, a simple character
   string, in CODES from the start, over DB's typed tables: full decomposition
   (compatibility mappings too when COMPAT), canonical order, and canonical
   composition when COMPOSE. Returns CODES, or the longer buffer it outgrew,
   and the count."
  (let ((nt (%normalization-tables db)))
    (multiple-value-bind (codes m) (%decompose-run string start end compat nt codes)
      (%order-run codes m (nt-ccc nt))
      (values codes (if compose (%compose-run codes m nt db) m)))))

(defun %append-codes (out w codes m)
  "OUT, or the longer string it outgrew, with the first M of CODES written as
   characters after its first W; and the new count W + M."
  (declare (type (simple-array character (*)) out) (type fixnum w m)
           (type (simple-array fixnum (*)) codes) (optimize speed))
  (let ((out (%ensure-characters out w m)))
    (dotimes (k m) (setf (schar out (+ w k)) (code-char (aref codes k))))
    (values out (+ w m))))

(defun %simple-characters (string)
  "STRING as a (SIMPLE-ARRAY CHARACTER (*)): itself when it is one, else a copy."
  (if (typep string '(simple-array character (*)))
      string
      (coerce string '(simple-array character (*)))))

(defun %normalize-fully (string form db)
  "STRING in FORM (:nfc, :nfd, :nfkc or :nfkd) by the whole algorithm, every
   character through it: full decomposition (compatibility mappings for the K
   forms), canonical ordering, then canonical composition for the C forms
   (UAX #15), over DB's typed tables (%NORMALIZE-RUN). NORMALIZE's answer for
   the K forms, and what the quick check's boundaries are derived from
   (DERIVE-NORMALIZATION-BOUNDARIES). A fresh simple string."
  (let ((s (%simple-characters string)))
    (multiple-value-bind (codes m)
        (%normalize-run s 0 (length s) (and (member form '(:nfkc :nfkd)) t)
                        (and (member form '(:nfc :nfkc)) t) db
                        (make-array (+ (length s) 16) :element-type 'fixnum))
      (values (%append-codes (make-string m) 0 codes m)))))

;;; ── UAX #15's quick check (internal record of 2026-12-12) ───────────────────────────────────
;;;
;;; Text may be split before a BOUNDARY and each piece normalised alone (UAX
;;; #15's sections `Detecting Normalization Forms' and `Stable Code Points';
;;; not an F&O section, so written without a section sign). So a
;;; string of boundaries only is its own NFC and NFD, and in any other only
;;; the pieces that hold more than their boundary need the algorithm. The
;;; boundaries are derived from the database itself, per form, the first
;;; time the form is asked of it. internal record of 2026-12-11 measured the rule exact on
;;; 100,861 inputs in an instrument; internal record of 2026-12-12 put it here, the pieces
;;; normalised in one reused buffer rather than by a SUBSEQ and a call each
;;; (what made internal record of 2026-12-11's instrument slower than the whole algorithm for NFD
;;; of Latin text on CCL).

(defun %composite-seconds (db)
  "The code points that are the second of a primary composite in DB
   (DERIVE-COMPOSITIONS's pairs), as a table code -> T: the characters that
   can combine with one before them under NFC, Hangul's jamo aside. Derived
   from the composites since the i434 merge: internal record of 2026-12-12 read the composing
   seconds DERIVE-COMPOSITIONS kept, which internal record of 2026-12-12 moved out of the library
   as F&O's (cl-xml-vocabularies/text's COMPOSING-SECONDS); the boundaries
   derived from either are the same at 18.0.0, 3.1.0 and 15.1.0."
  (let ((seconds (make-hash-table)))
    (maphash (lambda (key code)
               (declare (ignore code))
               (setf (gethash (mod key #x110000) seconds) t))
             (ucd-composites db))
    seconds))

(defun %backward-combining-p (code seconds)
  "Can CODE combine with a character BEFORE it under NFC? A composite's
   second in SECONDS (%COMPOSITE-SECONDS) or a conjoining jamo V or T, which
   Hangul composes algorithmically (COMPOSE-PAIR)."
  (or (and (gethash code seconds) t)
      (< -1 (- code +hangul-v-base+) +hangul-v-count+)
      (< 0 (- code +hangul-t-base+) +hangul-t-count+)))

(defun derive-normalization-boundaries (db form &key seconds)
  "One bit per code point, 1 where text may be split before it for FORM (:nfc
   or :nfd): a code point of combining class 0 that is its own normal form —
   for NFD, one with no canonical decomposition (a Hangul syllable has one);
   for NFC, also one that combines with no character before it
   (%BACKWARD-COMBINING-P) and whose canonical decomposition does not begin
   with one that does (ICU's `composition boundary before'). That last clause
   is internal record of 2026-12-11's finding: Gurung Khema, Kirat Rai and Tulu-Tigalari (Unicode
   16.0) have NFC-stable starters whose decomposition begins with a composing
   second, and 39 NormalizationTest inputs differed without it. Surrogates
   are never boundaries. Only the code points with a canonical decomposition
   are put through the algorithm (%NORMALIZE-FULLY); every other one is its
   own NFC and NFD alone. SECONDS (a table code -> T) is the backward-combining
   set NFC's bits are derived from: by default the primary composites' seconds
   (%COMPOSITE-SECONDS). owned-unicode derives them from F&O's composing
   seconds as well and asserts the two agree at the stock version."
  (let ((bits (make-array #x110000 :element-type 'bit :initial-element 1)))
    (fill bits 0 :start #xD800 :end #xE000)
    (maphash (lambda (code class) (declare (ignore class)) (setf (sbit bits code) 0))
             (ucd-combining-classes db))
    (ecase form
      (:nfd
       (fill bits 0 :start +hangul-s-base+ :end (+ +hangul-s-base+ +hangul-s-count+))
       (maphash (lambda (code entry) (unless (car entry) (setf (sbit bits code) 0)))
                (ucd-decompositions db)))
      (:nfc
       (let ((seconds (or seconds (%composite-seconds db))))
         (maphash (lambda (code yes) (declare (ignore yes)) (setf (sbit bits code) 0))
                  seconds)
         (fill bits 0 :start +hangul-v-base+ :end (+ +hangul-v-base+ +hangul-v-count+))
         (fill bits 0 :start (1+ +hangul-t-base+) :end (+ +hangul-t-base+ +hangul-t-count+))
         (maphash (lambda (code entry)
                    (when (and (not (car entry)) (= 1 (sbit bits code)))
                      (let ((s (string (code-char code))))
                        (unless (and (string= s (%normalize-fully s :nfc db))
                                     (not (%backward-combining-p
                                           (char-code (char (%normalize-fully s :nfd db) 0))
                                           seconds)))
                          (setf (sbit bits code) 0)))))
                  (ucd-decompositions db)))))
    bits))

(defun normalization-boundaries (db form)
  "DB's boundary bits for FORM (:nfc or :nfd), derived the first time they are
   asked for (DERIVE-NORMALIZATION-BOUNDARIES) and kept in DB. Two threads
   asking at once may each derive them: they derive the same bits, and
   whichever is kept answers alike."
  (ecase form
    (:nfc (or (ucd-nfc-boundaries db)
              (setf (ucd-nfc-boundaries db) (derive-normalization-boundaries db :nfc))))
    (:nfd (or (ucd-nfd-boundaries db)
              (setf (ucd-nfd-boundaries db) (derive-normalization-boundaries db :nfd))))))

(defun %first-non-boundary (string bits)
  "The index of the first character of STRING that is no boundary in BITS, or
   NIL: the quick check's one pass over text that is already normal, typed for
   the usual string."
  (declare (type simple-bit-vector bits))
  (if (typep string '(simple-array character (*)))
      (let ((s string))
        (declare (type (simple-array character (*)) s) (optimize speed))
        (loop for i of-type fixnum from 0 below (length s)
              when (zerop (sbit bits (char-code (schar s i)))) return i))
      (position-if (lambda (ch) (zerop (sbit bits (char-code ch)))) string)))

(defun %lone-boundary-p (string i bits)
  "Is the piece at I of STRING, a simple character string, only its boundary
   character: I a boundary in BITS, and the next character one too, or none?"
  (declare (type (simple-array character (*)) string) (type fixnum i)
           (type simple-bit-vector bits) (optimize speed))
  (and (= 1 (sbit bits (char-code (schar string i))))
       (or (= (1+ i) (length string))
           (= 1 (sbit bits (char-code (schar string (1+ i))))))))

(defun %normalize-pieces (string first bits compose db)
  "STRING (with no boundary in BITS at FIRST) normalised piece by piece: the
   characters before the boundary that begins FIRST's piece copied as they
   are, then each piece that is only its boundary (%LONE-BOUNDARY-P) copied,
   and each run of the other pieces put through the algorithm together
   (%NORMALIZE-RUN), in one code buffer reused from run to run. A fresh simple
   string, as the whole algorithm gives."
  (declare (type simple-bit-vector bits))
  (let* ((s (%simple-characters string))
         (n (length s))
         (w (or (position-if (lambda (ch) (= 1 (sbit bits (char-code ch)))) s :end first :from-end t) 0))
         (i w)
         (out (make-string (+ n 8)))
         (codes (make-array 64 :element-type 'fixnum)))
    (declare (type (simple-array character (*)) s out) (type fixnum n w i))
    (replace out s :end2 w)
    (loop while (< i n)
          do (if (%lone-boundary-p s i bits)
                 (setf out (%ensure-characters out w 1)
                       (schar out w) (schar s i)
                       w (1+ w)
                       i (1+ i))
                 (let ((end (or (loop for j of-type fixnum from (1+ i) below n
                                      when (%lone-boundary-p s j bits) return j)
                                n)))
                   (multiple-value-bind (more m) (%normalize-run s i end nil compose db codes)
                     (setf codes more)
                     (multiple-value-setq (out w) (%append-codes out w codes m)))
                   (setf i end))))
    (subseq out 0 w)))

(defun %quick-normalize (string form db)
  "STRING in FORM, :nfc or :nfd, by the quick check: STRING itself when every
   character is a boundary of the form in DB, else %NORMALIZE-PIECES."
  (let* ((bits (normalization-boundaries db form))
         (first (%first-non-boundary string bits)))
    (if first
        (%normalize-pieces string first bits (eq form :nfc) db)
        string)))

(defun %below-a0-p (string)
  "Is every character of STRING below U+00A0, so that STRING is its own normal
   form in all four? Typed for the usual string."
  (if (typep string '(simple-array character (*)))
      (let ((s string))
        (declare (type (simple-array character (*)) s) (optimize speed))
        (loop for ch across s always (< (char-code ch) #xA0)))
      (every (lambda (ch) (< (char-code ch) #xA0)) string)))

(defun normalize (string form &optional (db (current-unicode)))
  "STRING in normalization FORM (:nfc, :nfd, :nfkc or :nfkd) under DB's
   Unicode version: full decomposition (compatibility mappings for the K
   forms), canonical ordering, then canonical composition for the C forms
   (UAX #15). A string wholly below U+00A0 is its own normal form in all four
   and is returned as it is. Any other FORM is refused: F&O's
   FULLY-NORMALIZED is no Unicode form, and is cl-xml-vocabularies/text's
   NORMALIZE, over this one, since internal record of 2026-12-12. NFC and NFD go by UAX #15's
   quick check (internal record of 2026-12-12, %QUICK-NORMALIZE): a string of boundaries only is
   returned as it is, as a string below U+00A0 always was, and in any other
   only the pieces that hold more than their boundary go through the
   algorithm; NFKC and NFKD go through it whole (%NORMALIZE-FULLY). The
   algorithm runs over the database's typed tables (%NORMALIZE-RUN)."
  (unless (member form '(:nfc :nfd :nfkc :nfkd))
    (error "Unicode normalization has no form ~s (UAX #15: :nfc, :nfd, :nfkc, :nfkd)" form))
  (cond ((%below-a0-p string) string)
        ((member form '(:nfc :nfd)) (%quick-normalize string form db))
        (t (%normalize-fully string form db))))
