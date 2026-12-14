;;;; tools/ucd-tables.lisp — THE ONE generator of the engine's Unicode tables,
;;;; at any version (internal record of 2026-12-08 slice 1, decisions of 2026-12-08, 2026-12-08). It replaces
;;;; EMIT-UCD (tools/fn40-unicode-tables.lisp, removed) and
;;;; tools/ucd-generate.lisp (removed): one reader of the UCD, one table set.
;;;;
;;;; THE SOURCES of a version are pinned by SHA-256 and never tracked:
;;;;   the owned (stock) version (+OWNED-VERSION+, 18.0.0) by the tracked
;;;;     stock pack's manifest src/unicode/ucd/unicode-18.0.0.manifest.tsv (name,
;;;;     URL, size, SHA-256 of eight files; internal record of 2026-12-08 slice 2, decisions of 2026-12-08,
;;;;     2110), cached in SOURCE-DIRECTORY;
;;;;   every other version by its row of tools/unicode-pins.tsv (five files),
;;;;     cached as <Name>-<version>.txt by tools/fn40-unicode-tables.sh.
;;;; VERIFY-SOURCES refuses (UCD-REFUSED, naming the file) one that is missing
;;;; or whose hash is not the pinned one.
;;;;
;;;; THE TABLES (READ-TABLES), every one the version seam
;;;; (src/unicode/unicode-database.lisp since internal record of 2026-12-12) and the owned provider
;;;; (src/unicode/owned-unicode.lisp) read: general categories, blocks,
;;;; combining classes, decompositions, listed composition exclusions, simple
;;;; and full case folds, simple upper and lower mappings, numeric values
;;;; (UnicodeData field 8, internal record of 2026-12-11) (all from UnicodeData,
;;;; CompositionExclusions, Blocks, CaseFolding: every version);
;;;; SpecialCasing's unconditional and Final_Sigma rows, Cased and
;;;; Case_Ignorable (from SpecialCasing and DerivedCoreProperties: only when the
;;;; version pins them — today the owned version alone).
;;;;
;;;; TWO WRITERS of one table set:
;;;;   WRITE-PACK      the NEUTRAL form, `ucd-pack 1': one UTF-8 text file of
;;;;                   tab-separated lines, `@table NAME FIELD…' opening each
;;;;                   table, code points in hexadecimal as the UCD writes them;
;;;;                   plus a manifest (each source's and the table file's
;;;;                   size and SHA-256). Read by splitting lines on TAB, so a
;;;;                   reader in any language needs no Lisp reader.
;;;;                   The engine reads it (READ-UNICODE-PACK): the stock
;;;;                   18.0.0 pack is committed in src/unicode/ucd/, the
;;;;                   library's (decision of 2026-12-08; src/text/ucd/ until internal record of 2026-12-12).
;;;;   WRITE-COMPILED  the legacy compiled form of the in-repo sets
;;;;                   src/text/ucd/VERSION.sexp (tools/fn40-unicode-tables.sh;
;;;;                   slice 3 removes them, decision of 2026-12-08).
;;;;
;;;; Usage, in any image, from the repository root (nothing of the engine loaded):
;;;;   (load "tools/ucd-tables.lisp")
;;;;   (ucd-tables:emit-pack "5.2.0" #p"/some/dir/")          ; an installable pack
;;;;   (ucd-tables:write-manifest (ucd-tables:source-directory) ucd-tables:+manifest+) ; at retrieval
;;;;   (ucd-tables:generate (ucd-tables:source-directory) ucd-tables:+manifest+ #p"src/unicode/ucd/") ; the stock pack

(defpackage #:ucd-tables
  (:use #:cl)
  (:export #:+owned-version+ #:+files+ #:+manifest+ #:+tables+ #:+pins+
           #:source-directory #:source-url #:sources #:verify-sources #:read-tables
           #:write-pack #:write-compiled #:emit-pack #:compile-version #:generate
           #:write-manifest #:read-manifest #:verify #:ucd-refused #:ucd-refused-name))

(in-package #:ucd-tables)

(defparameter +owned-version+ "18.0.0" "THE owned Unicode version (decision of 2026-12-08).")

(defparameter +files+
  '("UnicodeData.txt" "SpecialCasing.txt" "CaseFolding.txt" "DerivedCoreProperties.txt"
    "DerivedNormalizationProps.txt" "CompositionExclusions.txt" "NormalizationTest.txt" "Blocks.txt")
  "The owned version's UCD files, in manifest order (Blocks.txt since internal record of 2026-12-08).")

(defparameter +manifest+ "src/unicode/ucd/unicode-18.0.0.manifest.tsv"
  "The stock pack's manifest: it pins the stock version's sources (decision of 2026-12-08).")
(defparameter +tables+ "src/unicode/ucd/unicode-18.0.0.tsv"
  "The stock pack's table file, ucd-pack 1, which the engine reads (decision of 2026-12-08).")
(defparameter +pins+ "tools/unicode-pins.tsv")

(defparameter +pin-columns+ '("UnicodeData" "CompositionExclusions" "Blocks" "NormalizationTest" "CaseFolding")
  "The files a tools/unicode-pins.tsv row pins, in its upstream-names order.")

(defparameter +category-names+
  #("Lu" "Ll" "Lt" "Lm" "Lo" "Mn" "Mc" "Me" "Nd" "Nl" "No" "Pc" "Pd" "Ps" "Pe"
    "Pi" "Pf" "Po" "Zs" "Zl" "Zp" "Sm" "Sc" "Sk" "So" "Cc" "Cf" "Cs" "Co" "Cn")
  "The general categories in the order a compiled run's id indexes (the Swift port's order).")

(defparameter *root*
  (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname (or *load-truename* *compile-file-truename*)))
  "The repository root: relative paths above are from it.")

(defun tree (relative) (merge-pathnames relative *root*))

(defun source-url (name &optional (version +owned-version+))
  (format nil "https://www.unicode.org/Public/~a/ucd/~a" version name))

(defun source-directory (&optional (version +owned-version+))
  "Where the owned version's sources are cached: <cache>/cl-xml-vocabularies/ucd-VERSION/."
  (merge-pathnames (format nil "cl-xml-vocabularies/ucd-~a/" version) (uiop:xdg-cache-home)))

(define-condition ucd-refused (error)
  ((name :initarg :name :reader ucd-refused-name)
   (detail :initarg :detail :reader ucd-refused-detail))
  (:report (lambda (c s) (format s "REFUSING ~a: ~a" (ucd-refused-name c) (ucd-refused-detail c)))))

;;; ── Lines ────────────────────────────────────────────────────────────────

(defun read-lines (path)
  "PATH's lines as UTF-8, or Latin-1 when they are not (CaseFolding-3.txt's comment)."
  (flet ((lines (format) (with-open-file (in path :external-format format)
                           (loop for line = (read-line in nil) while line collect line))))
    ;; any error, not SB-INT:STREAM-DECODING-ERROR: no SBCL internal (dependency-pins)
    (handler-case (lines :utf-8) (error () (lines :latin-1)))))

(defun trim (s) (string-trim '(#\Space #\Tab) s))

(defun split (text char)
  (loop with start = 0 for at = (position char text :start start)
        collect (subseq text start at) while at do (setf start (1+ at))))

(defun fields (line)
  "LINE's `;'-separated fields before any `#', trimmed; NIL for no data."
  (let ((body (subseq line 0 (or (position #\# line) (length line)))))
    (and (plusp (length (trim body))) (mapcar #'trim (split body #\;)))))

(defun hexes (text) (loop for tok in (split (trim text) #\Space) when (plusp (length tok)) collect (parse-integer tok :radix 16)))

(defun ucd-rows (path)
  "Each data line of a UCD file as (START END FIELD1 FIELD2-or-NIL FIELD3-or-NIL)."
  (loop for line in (read-lines path) for f = (fields line)
        when f collect (let* ((cps (first f)) (dots (search ".." cps)))
                         (list* (parse-integer cps :end dots :radix 16)
                                (if dots (parse-integer cps :start (+ dots 2) :radix 16) (parse-integer cps :radix 16))
                                (rest f)))))

;;; ── Sources ──────────────────────────────────────────────────────────────

(defun sha256-hex (path)
  (unless (find-package "IRONCLAD") (asdf:load-system "ironclad"))
  (funcall (find-symbol "BYTE-ARRAY-TO-HEX-STRING" "IRONCLAD")
           (funcall (find-symbol "DIGEST-FILE" "IRONCLAD") :sha256 path)))

(defun file-size (path) (with-open-file (in path :element-type '(unsigned-byte 8)) (file-length in)))

(defun read-manifest (path)
  "PATH, a ucd-pack manifest (WRITE-PACK-MANIFEST), as (:VERSION V :RETRIEVED DATE :FILES ((NAME URL
   SIZE SHA256) …) :TABLE (NAME SIZE SHA256)); :TABLE NIL before the pack is written, :RETRIEVED NIL
   for a manifest written before decision of 2026-12-09."
  (let (version retrieved files table)
    (dolist (line (read-lines path))
      (let ((f (split line #\Tab)))
        (cond ((string= (first f) "@pack") (setf version (third f)))
              ((eql 0 (search "# retrieved " line)) (setf retrieved (subseq line (length "# retrieved "))))
              ((string= (first f) "source") (push (list (second f) (third f) (parse-integer (fourth f)) (fifth f)) files))
              ((string= (first f) "table") (setf table (list (second f) (parse-integer (third f)) (fourth f)))))))
    (list :version version :retrieved retrieved :files (nreverse files) :table table)))

(defun manifest-sources (dir manifest)
  "(BASE PATH URL SHA256) for each file MANIFEST pins, cached in DIR."
  (loop for (name url nil sha) in (getf (read-manifest manifest) :files)
        collect (list (subseq name 0 (search ".txt" name)) (merge-pathnames name dir) url sha)))

(defun pins-sources (version &optional (dir (merge-pathnames "cl-xml-vocabularies/sources/" (uiop:xdg-cache-home))))
  "(BASE PATH URL SHA256) for each file VERSION's tools/unicode-pins.tsv row pins, cached in DIR."
  (let ((row (or (loop for line in (read-lines (tree +pins+))
                       for f = (and (plusp (length line)) (char/= (char line 0) #\#) (split line #\Tab))
                       when (and f (string= (first f) version)) return f)
                 (error "tools/unicode-pins.tsv has no row for Unicode ~a" version))))
    (loop for base in +pin-columns+
          for upstream in (if (string= (seventh row) "-")
                              (mapcar (lambda (b) (format nil "~a.txt" b)) +pin-columns+)
                              (split (seventh row) #\,))
          for sha in (list (third row) (fourth row) (fifth row) (sixth row) (eighth row))
          collect (list base (merge-pathnames (format nil "~a-~a.txt" base version) dir)
                        (format nil "https://www.unicode.org/Public/~a/~a" (second row) upstream) sha))))

(defun sources (version)
  "VERSION's pinned sources: the owned manifest's for the owned version, the pins' row's otherwise."
  (if (string= version +owned-version+)
      (manifest-sources (source-directory) (tree +manifest+))
      (pins-sources version)))

(defun verify-sources (sources)
  "SOURCES, each present with its pinned SHA-256; UCD-REFUSED naming the first that is not."
  (loop for (nil path nil sha) in sources
        do (unless (probe-file path) (error 'ucd-refused :name (file-namestring path) :detail "not in the source directory"))
           (let ((got (sha256-hex path)))
             (unless (string= got sha)
               (error 'ucd-refused :name (file-namestring path)
                                   :detail (format nil "sha256 ~a (~d bytes), the pin is ~a" got (file-size path) sha)))))
  sources)

(defun verify (dir manifest)
  "The owned sources in DIR verified against MANIFEST (VERIFY-SOURCES); the manifest."
  (verify-sources (manifest-sources dir manifest))
  (read-manifest manifest))

(defun source-rows (sources)
  "SOURCES, ((NAME PATH URL SHA256) …), as manifest rows (NAME URL SIZE SHA256), NAME the file's."
  (loop for (nil p url sha) in sources collect (list (file-namestring p) url (file-size p) sha)))

(defun iso-date (universal-time)
  "UNIVERSAL-TIME's day, UTC, as YYYY-MM-DD."
  (multiple-value-bind (s m h day month year) (decode-universal-time universal-time 0)
    (declare (ignore s m h))
    (format nil "~d-~2,'0d-~2,'0d" year month day)))

(defun write-pack-manifest (manifest version rows &key table retrieved)
  "MANIFEST, the pack's manifest: the Unicode Character Database's provenance
   and licence notice, as the table file carries them (spec-licence's
   third-party check reads every file of src/unicode/ucd/; internal record of 2026-12-09), then
   a `# retrieved DATE' row when RETRIEVED is
   given (the day its sources were fetched; decision of 2026-12-09), a `source' row
   per one of ROWS, (NAME URL SIZE SHA256) as READ-MANIFEST reads them back
   (SOURCE-ROWS makes them from files), then, given the TABLE file, its
   `table' row (name, size, SHA-256)."
  (let ((tab (string #\Tab)))
    (with-open-file (out manifest :direction :output :if-exists :supersede :external-format :utf-8)
      (format out "# unicode-~a.manifest.tsv — GENERATED by tools/ucd-tables.lisp: the pack's sources and its table file.~%~
                   # Derived from the Unicode Character Database. Copyright © 1991-2026 Unicode, Inc.~%~
                   # Distributed under the Unicode License v3 (https://www.unicode.org/license.txt).~%~
                   ~@[# retrieved ~a~%~]@pack~a1~a~a~%" version retrieved tab tab version)
      (loop for (name url size sha) in rows
            do (format out "source~a~a~a~a~a~d~a~a~%" tab name tab url tab size tab sha))
      (when table
        (format out "table~a~a~a~d~a~a~%" tab (file-namestring table) tab (file-size table) tab (sha256-hex table))))))

(defun write-manifest (dir path &key (version +owned-version+))
  "PATH, the stock pack's manifest: each of +FILES+ in DIR as a `source' row (WRITE-PACK-MANIFEST),
   retrieved today. Run once, at retrieval; GENERATE then adds the table file's row and keeps the date."
  (write-pack-manifest path version
                       (source-rows (loop for name in +files+ for p = (merge-pathnames name dir)
                                          collect (list name p (source-url name version) (sha256-hex p))))
                       :retrieved (iso-date (get-universal-time))))

;;; ── Reading the tables ───────────────────────────────────────────────────

(defun unicode-data-rows (path)
  "UnicodeData as (CODE CATEGORY CCC DECOMPOSITION UPPER LOWER NUMERIC), NUMERIC field 8 as
   written; `<…, First>'/`<…, Last>' pairs returned second, as (FIRST LAST CATEGORY)."
  (let ((rows '()) (ranges '()) (first nil))
    (dolist (line (read-lines path))
      (when (plusp (length (trim line)))
        (let* ((f (split line #\;)) (code (parse-integer (first f) :radix 16)) (name (second f)))
          (cond ((search ", First>" name) (setf first code))
                ((search ", Last>" name) (push (list first code (third f)) ranges))
                (t (push (list code (third f) (parse-integer (fourth f)) (sixth f) (nth 12 f) (nth 13 f) (nth 8 f)) rows))))))
    (values (nreverse rows) (nreverse ranges))))

(defun category-runs (rows ranges)
  "Every code point's category id as START ID START ID …, a code point nothing names being Cn."
  (let ((ids (make-array #x110000 :element-type '(unsigned-byte 8) :initial-element 29)) (out '()))
    (flet ((id (cat) (or (position cat +category-names+ :test #'string=) (error "unknown general category ~s" cat))))
      (loop for (lo hi cat) in ranges do (fill ids (id cat) :start lo :end (1+ hi)))
      (loop for (code cat) in rows do (setf (aref ids code) (id cat))))
    (dotimes (cp #x110000 (coerce (nreverse out) 'vector))
      (when (or (zerop cp) (/= (aref ids cp) (aref ids (1- cp)))) (push cp out) (push (aref ids cp) out)))))

(defun simple-mappings (rows key)
  (coerce (loop for row in rows for m = (trim (or (funcall key row) ""))
                when (plusp (length m)) append (list (first row) (parse-integer m :radix 16)))
          'vector))

(defun numeric-values (rows path)
  "UnicodeData field 8, Numeric_Value, as CODE TEXT CODE TEXT …, TEXT the field as written: an
   integer or n/d, the numerator signed (U+0F33's -1/2) and not always reduced (the Meroitic
   twelfths, U+109F7 2/12). Plan-1031, decision of 2026-12-11: the pack carries the text, its reader
   the rational. A field that is not such a rational is UCD-REFUSED, naming PATH."
  (flet ((digits-p (s) (and (plusp (length s)) (every #'digit-char-p s))))
    (coerce (loop for row in rows for text = (trim (or (seventh row) ""))
                  when (plusp (length text))
                    append (let* ((slash (position #\/ text))
                                  (numerator (subseq text (if (char= (char text 0) #\-) 1 0) slash))
                                  (denominator (and slash (subseq text (1+ slash)))))
                             (unless (and (digits-p numerator)
                                          (or (null slash) (and (digits-p denominator)
                                                                (plusp (parse-integer denominator)))))
                               (error 'ucd-refused :name (file-namestring path)
                                                   :detail (format nil "U+~4,'0X's numeric value ~s is not a rational"
                                                                   (first row) text)))
                             (list (first row) text)))
            'vector)))

(defun special-casing (path)
  "SpecialCasing's unconditional rows (lower, upper) and Final_Sigma rows, each ((CODE . MAPPING) …).
   Language-tagged rows are not read: the case functions are locale-insensitive."
  (let (lower upper final)
    (loop for (code nil low nil up condition) in (ucd-rows path)
          do (cond ((string= (or condition "") "") (push (cons code (hexes low)) lower) (push (cons code (hexes up)) upper))
                   ((string= condition "Final_Sigma") (push (cons code (hexes low)) final))))
    (flet ((ordered (rows) (sort rows #'< :key #'first)))
      (values (ordered lower) (ordered upper) (ordered final)))))

(defun property-ranges (path property)
  "PROPERTY's code points in PATH as LO HI …, adjacent ranges merged."
  (let ((out '()))
    (loop for (lo hi name) in (sort (remove property (ucd-rows path) :key #'third :test-not #'equal) #'< :key #'first)
          do (if (and out (= (first out) (1- lo))) (setf (first out) hi) (progn (push lo out) (push hi out))))
    (coerce (nreverse out) 'vector)))

(defun check-full-composition-exclusion (path decompositions exclusions ccc)
  "UCD-REFUSED unless the Full Composition Exclusion the seam derives (listed exclusions,
   singletons, non-starter decompositions) is PATH's Full_Composition_Exclusion."
  (let ((derived (loop for (code compat . codes) in decompositions
                       when (and (zerop compat) (or (member code exclusions) (= (length codes) 1)
                                                    (getf ccc code) (getf ccc (first codes))))
                         collect code))
        (pinned (loop for (lo hi name) in (ucd-rows path) when (equal name "Full_Composition_Exclusion")
                      append (loop for cp from lo to hi collect cp))))
    (unless (equal (sort derived #'<) (sort pinned #'<))
      (error 'ucd-refused :name (file-namestring path)
                          :detail (format nil "Full_Composition_Exclusion has ~d, the derivation ~d" (length pinned) (length derived))))))

(defun read-tables (sources)
  "VERSION's tables from its (verified) SOURCES, as a plist in WRITE-COMPILED's key order."
  (flet ((src (base) (second (assoc base sources :test #'string=))))
    (multiple-value-bind (rows ranges) (unicode-data-rows (src "UnicodeData"))
      (let* ((ccc (loop for (code nil class) in rows unless (zerop class) append (list code class)))
             (decomp (loop for (code nil nil field) in rows for text = (trim field) when (plusp (length text))
                           collect (let ((tagged (char= (char text 0) #\<)))
                                     (list* code (if tagged 1 0) (hexes (if tagged (subseq text (1+ (position #\> text))) text))))))
             (excl (sort (remove-duplicates (loop for (lo hi) in (ucd-rows (src "CompositionExclusions"))
                                                  append (loop for cp from lo to hi collect cp)))
                         #'<))
             (folds (sort (ucd-rows (src "CaseFolding")) #'< :key #'first)))
        (when (src "DerivedNormalizationProps")
          (check-full-composition-exclusion (src "DerivedNormalizationProps") decomp excl ccc))
        (append
         (list :sources (map 'vector (lambda (b) (fourth (assoc b sources :test #'string=)))
                             '("UnicodeData" "CompositionExclusions" "Blocks" "CaseFolding"))
               :category-names +category-names+
               :category-runs (category-runs rows ranges)
               :blocks (map 'vector (lambda (r) (subseq r 0 3)) (ucd-rows (src "Blocks")))
               :combining-classes (coerce ccc 'vector) :decompositions (coerce decomp 'vector)
               :composition-exclusions (coerce excl 'vector)
               ;; CaseFolding: simple (C, S) for the regex i flag; full (C, F) for the owned casefold
               :case-folds (coerce (loop for (code nil status m) in folds when (member status '("C" "S") :test #'string=)
                                         append (list code (first (hexes m))))
                                   'vector)
               :case-folds-full (coerce (loop for (code nil status m) in folds when (member status '("C" "F") :test #'string=)
                                              collect (cons code (hexes m)))
                                        'vector)
               :simple-upper (simple-mappings rows #'fifth) :simple-lower (simple-mappings rows #'sixth)
               ;; field 8: xsl:number's numbering sequences (internal record of 2026-12-11, decision of 2026-12-11)
               :numeric-values (numeric-values rows (src "UnicodeData")))
         (when (and (src "SpecialCasing") (src "DerivedCoreProperties"))
           (multiple-value-bind (lower upper final) (special-casing (src "SpecialCasing"))
             (list :special-upper (coerce upper 'vector) :special-lower (coerce lower 'vector)
                   :final-sigma (coerce final 'vector)
                   :cased (property-ranges (src "DerivedCoreProperties") "Cased")
                   :case-ignorable (property-ranges (src "DerivedCoreProperties") "Case_Ignorable")))))))))

;;; ── Writing: the neutral pack ────────────────────────────────────────────

(defparameter +pack-tables+
  ;; KEY  TABLE NAME  SHAPE  FIELDS
  '((:category-runs "general-category" :runs "start end category")
    (:blocks "block" :rows "start end name")
    (:combining-classes "combining-class" :classes "code class")
    (:decompositions "decomposition" :decompositions "code kind mapping")
    (:composition-exclusions "composition-exclusion" :codes "code")
    (:case-folds "case-fold-simple" :pairs "code folded")
    (:case-folds-full "case-fold-full" :mappings "code mapping")
    (:simple-upper "upper-simple" :pairs "code mapped")
    (:simple-lower "lower-simple" :pairs "code mapped")
    (:special-upper "upper-special" :mappings "code mapping")
    (:special-lower "lower-special" :mappings "code mapping")
    (:final-sigma "lower-final-sigma" :mappings "code mapping")
    (:cased "cased" :ranges "start end")
    (:case-ignorable "case-ignorable" :ranges "start end")
    (:numeric-values "numeric-value" :values "code value"))
  "The pack's tables: where each comes from in READ-TABLES, its name, shape and fields.")

(defun write-rows (out shape value)
  (let ((tab (string #\Tab)))
    (flet ((hex (cp) (format nil "~4,'0X" cp)) (hexes (cps) (format nil "~{~4,'0X~^ ~}" cps)))
      (ecase shape
        (:runs (loop for i from 0 below (length value) by 2
                     do (format out "~a~a~a~a~a~%" (hex (aref value i)) tab
                                (hex (1- (if (< (+ i 2) (length value)) (aref value (+ i 2)) #x110000))) tab
                                (aref +category-names+ (aref value (1+ i))))))
        (:rows (loop for (lo hi name) across value do (format out "~a~a~a~a~a~%" (hex lo) tab (hex hi) tab name)))
        ((:classes :pairs :ranges)
         (loop for i from 0 below (length value) by 2
               do (format out "~a~a~:[~a~;~d~]~%" (hex (aref value i)) tab (eq shape :classes)
                          (if (eq shape :classes) (aref value (1+ i)) (hex (aref value (1+ i)))))))
        (:decompositions (loop for (code compat . codes) across value
                               do (format out "~a~a~:[canonical~;compat~]~a~a~%" (hex code) tab (= compat 1) tab (hexes codes))))
        (:codes (loop for cp across value do (format out "~a~%" (hex cp))))
        ;; field 8's text, as UnicodeData writes it: 3, 1/2, -1/2, 2/12
        (:values (loop for i from 0 below (length value) by 2
                       do (format out "~a~a~a~%" (hex (aref value i)) tab (aref value (1+ i)))))
        (:mappings (loop for (code . codes) across value do (format out "~a~a~a~%" (hex code) tab (hexes codes))))))))

(defun write-pack (tables sources version dir &key retrieved)
  "DIR/unicode-VERSION.tsv (the tables, `ucd-pack 1') and DIR/unicode-VERSION.manifest.tsv
   (RETRIEVED, the day the sources were fetched, then each source's name, URL, size and SHA-256,
   then the table file's). Returns the table file."
  (let ((path (merge-pathnames (format nil "unicode-~a.tsv" version) dir))
        (manifest (merge-pathnames (format nil "unicode-~a.manifest.tsv" version) dir))
        (tab (string #\Tab)))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (format out "# unicode-~a.tsv — GENERATED by tools/ucd-tables.lisp from the Unicode ~a Character Database.~%~
                   # Format ucd-pack 1: UTF-8 lines; `#' opens a comment line; `@table NAME FIELD...' opens a table;~%~
                   # every other line is one row of the open table, its fields separated by TAB. Code points are~%~
                   # hexadecimal; a mapping is code points separated by spaces. Ranges are inclusive.~%~
                   # Derived from the Unicode Character Database. Copyright © 1991-2026 Unicode, Inc.~%~
                   # Distributed under the Unicode License v3 (https://www.unicode.org/license.txt).~%~
                   @pack~a1~a~a~%" version version tab tab version)
      (loop for (key name shape fields) in +pack-tables+ for value = (getf tables key)
            when value do (format out "@table~a~a~a~a~%" tab name tab (substitute #\Tab #\Space fields))
                          (write-rows out shape value)))
    (write-pack-manifest manifest version (source-rows sources) :table path :retrieved retrieved)
    path))

;;; ── Writing: the engine's compiled form ──────────────────────────────────

(defun write-compiled (tables version path)
  "PATH: TABLES as the seam's plist (MAKE-DATABASE-FROM-TABLES takes it, once
   read). The engine reads no compiled set since internal record of 2026-12-08 slice 3 removed the
   in-repo ones; the owned-unicode packs cells compare a pack against it."
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*print-pretty* nil) (*print-readably* nil))
        ;; the header names no output file: the same tables are the same bytes wherever written
        (format out ";;;; Unicode ~a tables — GENERATED FILE, DO NOT HAND-EDIT (tools/ucd-tables.lisp).~%;;;;~%~
                     ;;;; The Unicode ~a tables the engine reads (src/unicode/unicode-database.lisp,~%~
                     ;;;; src/unicode/owned-unicode.lisp): ~{~(~a~)~^, ~}.~%~
                     ;;;; :sources holds the SHA-256 of UnicodeData, CompositionExclusions, Blocks and CaseFolding.~%;;;;~%~
                     ;;;; Derived from the Unicode Character Database. Copyright © 1991-2026 Unicode, Inc.~%~
                     ;;;; Distributed under the Unicode License v3 (https://www.unicode.org/license.txt).~%~
                     ;;;; Changes: the files' fields read into the vectors below, nothing else.~%~%(:version ~s"
                version version (loop for (k) on tables by #'cddr collect k) version)
        (loop for (key value) on tables by #'cddr
              do (format out "~% ~(~s~) #(" key)
                 (loop for x across value for i from 0
                       do (cond ((zerop i))
                                ((or (consp x) (zerop (mod i 16))) (format out "~%  "))
                                (t (write-char #\Space out)))
                          (if (consp x) (format out "(~{~s~^ ~})" x) (prin1 x out)))
                 (write-string ")" out))
        (format out ")~%")))))

;;; ── Entry points ─────────────────────────────────────────────────────────

(defun emit-pack (version dir)
  "Verify VERSION's sources, then write its neutral pack into DIR; retrieved the day the last of
   them entered the source cache (its write date)."
  (let ((sources (verify-sources (sources version))))
    (write-pack (read-tables sources) sources version dir
                :retrieved (iso-date (reduce #'max sources :key (lambda (s) (file-write-date (second s))))))))

(defun compile-version (version path)
  "Verify VERSION's sources, then write its compiled table set to PATH."
  (let ((sources (verify-sources (sources version))))
    (write-compiled (read-tables sources) version path)
    path))

(defun generate (dir manifest out)
  "The stock sources in DIR verified against MANIFEST, then the stock pack (WRITE-PACK) written into
   the directory OUT (src/unicode/ucd/ for the committed one, decision of 2026-12-08), keeping MANIFEST's
   retrieved date (decision of 2026-12-09); the table file."
  (let ((sources (verify-sources (manifest-sources dir manifest)))
        (m (read-manifest manifest)))
    (write-pack (read-tables sources) sources (getf m :version) out :retrieved (getf m :retrieved))))
