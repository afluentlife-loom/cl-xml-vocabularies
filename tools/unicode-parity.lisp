;;;; tools/unicode-parity.lisp — the CL and Swift engines' Unicode answers,
;;;; compared per version (U4, 2026-10-22).
;;;;
;;;; THE QUESTION. The two engines pin the same UCD files (the 15.1.0 and
;;;; 9.0.0 hashes of tools/unicode-pins.tsv are the Swift port's), generate
;;;; their tables with two generators, and answer from two seams. Do they
;;;; answer the same category, block and normalization questions? Asked over
;;;; a GENERATED set of code points per version: both sides of every
;;;; category run and every block edge, every code point with a combining
;;;; class, a decomposition or a composition exclusion, and the Hangul
;;;; ends — every place either side's data can change, so a disagreement
;;;; anywhere shows at one of them.
;;;;
;;;; THE COMPARISON FILE, one per version, one line per probed code point,
;;;; tab-separated:
;;;;
;;;;   CP  GC  BLOCK  CCC  DECOMPOSITION  NFC  NFD  NFKC  NFKD
;;;;
;;;;   CP             hexadecimal, no prefix (0041)
;;;;   GC             the two-letter general category
;;;;   BLOCK          Blocks.txt's name, or - for No_Block
;;;;   CCC            the canonical combining class, decimal
;;;;   DECOMPOSITION  - for none; else c: (canonical) or k: (a <tag>ged,
;;;;                  compatibility mapping) and the mapping's code points
;;;;                  in hexadecimal, space-separated
;;;;   NFC … NFKD     the code point's four normal forms, hexadecimal
;;;;                  space-separated; ? where the side cannot say
;;;;
;;;; and a header line `# exclusions HEX HEX …' (CompositionExclusions.txt's
;;;; listed set). Lines starting `#' otherwise are comments. A field
;;;; written ? is not compared.
;;;;
;;;; WHAT EACH SIDE WRITES. The CL side writes every field (CL-LINE; the
;;;; union probe set: every place EITHER side's data changes). The Swift
;;;; side writes every field too, from its own UnicodeDatabase and
;;;; UnicodeNormalizer: tools/unicode-parity-swift.sh builds those four
;;;; files of the port (Sources/XPath/UnicodeDatabase.swift,
;;;; UnicodeNormalization.swift, UnicodeTables_15_1_0.generated.swift,
;;;; Tests/XPathTests/UnicodeTables_9_0_0.generated.swift) standalone from
;;;; the read-only mirror ~/git/swift-xml-vocabularies.git with swiftc and
;;;; tools/unicode-parity-emit.swift, and has them answer the CL file's code
;;;; points. Where no swiftc is to hand, (REFRESH) writes the Swift side from
;;;; its generated TABLES alone, read here with `git show': GC, BLOCK, CCC,
;;;; DECOMPOSITION and the exclusions, the four normal forms ?.
;;;;
;;;; The Swift side's answers are kept as a TRACKED fixture,
;;;; test/data/unicode-parity/swift-<version>.tsv, so the gate's pin
;;;; (test-xquery-reader-uv4-swift-parity) needs neither mirror nor swiftc.

(unless (find-package "CL-XML-VOCABULARIES/TEXT")
  (asdf:load-system "cl-xml-vocabularies/text"))

(defpackage #:unicode-parity
  (:use #:cl)
  (:local-nicknames (#:text #:cl-xml-vocabularies/text))
  (:export #:probe-codes #:cl-line #:write-cl-file #:swift-tables #:swift-lines
           #:write-swift-fixture #:refresh #:compare-files #:compare-with-cl))

(in-package #:unicode-parity)

(defparameter *swift-mirror* (merge-pathnames "git/swift-xml-vocabularies.git/" (user-homedir-pathname))
  "The Swift package's mirror, read with `git show' only.")

(defparameter +swift-table-files+
  '(("15.1.0" . "Sources/XPath/UnicodeTables_15_1_0.generated.swift")
    ("9.0.0" . "Tests/XPathTests/UnicodeTables_9_0_0.generated.swift"))
  "The versions the Swift side ships a table set for, and where.")

;;; ── the Swift side, from its generated tables ───────────────────────────

(defun swift-source (rel &optional (rev "HEAD"))
  (uiop:run-program (list "git" "-C" (namestring *swift-mirror*) "show" (format nil "~a:~a" rev rel))
                    :output :string))

(defun swift-revision ()
  (string-trim '(#\Newline) (uiop:run-program (list "git" "-C" (namestring *swift-mirror*) "rev-parse" "HEAD")
                                              :output :string)))

(defun swift-array (text name)
  "The elements of `static let NAME: [T] = [ … ]' in TEXT: integers (0x…
   or decimal) and string literals."
  (let* ((at (or (search (format nil "static let ~a:" name) text)
                 (error "unicode-parity: no table ~a" name)))
         (open (position #\[ text :start (position #\= text :start at)))
         (close (position #\] text :start open))
         (body (subseq text (1+ open) close)) (out '()) (i 0))
    (loop while (< i (length body))
          do (let ((c (char body i)))
               (cond ((char= c #\")
                      (let ((end (position #\" body :start (1+ i))))
                        (push (subseq body (1+ i) end) out) (setf i (1+ end))))
                     ((digit-char-p c)
                      (let* ((end (or (position-if (lambda (ch) (member ch '(#\, #\Space #\Newline))) body :start i)
                                      (length body)))
                             (tok (subseq body i end)))
                        (push (if (and (> (length tok) 2) (string-equal "0x" tok :end2 2))
                                  (parse-integer tok :start 2 :radix 16)
                                  (parse-integer tok))
                              out)
                        (setf i end)))
                     (t (incf i)))))
    (coerce (nreverse out) 'vector)))

(defun swift-tables (version)
  "VERSION's Swift table set as a plist of vectors."
  (let ((text (swift-source (or (cdr (assoc version +swift-table-files+ :test #'string=))
                                (error "unicode-parity: the Swift side ships no ~a tables" version)))))
    (loop for k in '("categoryNames" "categoryRunStarts" "categoryRunIDs" "blockStarts" "blockEnds"
                     "blockNames" "combiningClassCodes" "combiningClassValues" "decompositionCodes"
                     "decompositionEntries" "decompositionData" "compositionExclusions")
          append (list (intern (string-upcase k) :keyword) (swift-array text k)))))

(defun last-le (vec code)
  "The index of the last element of sorted VEC that is <= CODE, or NIL."
  (let ((lo 0) (hi (1- (length vec))) (best nil))
    (loop while (<= lo hi)
          do (let ((mid (floor (+ lo hi) 2)))
               (if (<= (aref vec mid) code) (setf best mid lo (1+ mid)) (setf hi (1- mid)))))
    best))

(defun swift-answers (tables code)
  "GC BLOCK CCC DECOMPOSITION for CODE from the Swift tables, as strings."
  (destructuring-bind (&key categorynames categoryrunstarts categoryrunids blockstarts blockends blocknames
                         combiningclasscodes combiningclassvalues decompositioncodes decompositionentries
                         decompositiondata &allow-other-keys) tables
    (let* ((gc (aref categorynames (aref categoryrunids (last-le categoryrunstarts code))))
           (b (last-le blockstarts code))
           (block (if (and b (<= code (aref blockends b))) (aref blocknames b) "-"))
           (c (position code combiningclasscodes))
           (d (position code decompositioncodes)))
      (list gc block (format nil "~d" (if c (aref combiningclassvalues c) 0))
            (if d
                (let* ((e (aref decompositionentries d))
                       (off (ash (logand e #x7FFFFFFF) -8)) (len (logand e #xFF)))
                  (format nil "~a:~{~X~^ ~}" (if (logbitp 31 e) "k" "c")
                          (coerce (subseq decompositiondata off (+ off len)) 'list)))
                "-")))))

;;; ── the probe set and the CL side ───────────────────────────────────────

(defun probe-codes (db)
  "Every code point where VERSION's data can change, both sides of it:
   category runs and block edges, every combining class, decomposition and
   listed exclusion, and the Hangul syllable ends."
  (let ((set (make-hash-table)))
    (flet ((add (&rest codes) (dolist (c codes) (when (<= 0 c #x10FFFF) (setf (gethash c set) t)))))
      (loop for cp from 1 below #x110000
            unless (string= (text:general-category cp db) (text:general-category (1- cp) db))
              do (add (1- cp) cp))
      (loop for (lo hi) across (cl-xml-vocabularies/text::ucd-blocks db) do (add (1- lo) lo hi (1+ hi)))
      (maphash (lambda (c v) (declare (ignore v)) (add c)) (cl-xml-vocabularies/text::ucd-combining-classes db))
      (maphash (lambda (c v) (declare (ignore v)) (add c)) (cl-xml-vocabularies/text::ucd-decompositions db))
      (maphash (lambda (c v) (declare (ignore v)) (add c)) (cl-xml-vocabularies/text::ucd-listed-exclusions db))
      (add 0 #xAC00 #xAC01 #xD7A3 #xD7A4 #x10FFFF))
    (sort (loop for c being the hash-keys of set collect c) #'<)))

(defun hexes (string) (format nil "~{~X~^ ~}" (map 'list #'char-code string)))

(defun cl-line (code db)
  "CODE's comparison line, every field, from the CL seam."
  (let* ((d (text:decomposition-mapping code db))
         (s (string (code-char code)))
         (block (text:block-of code db)))
    (format nil "~4,'0X~c~a~c~a~c~d~c~a~c~a~c~a~c~a~c~a" code #\Tab
            (text:general-category code db) #\Tab (or block "-") #\Tab
            (text:combining-class code db) #\Tab
            (if d (format nil "~a:~{~X~^ ~}" (if (car d) "k" "c") (cdr d)) "-") #\Tab
            (hexes (text:normalize s :nfc db)) #\Tab (hexes (text:normalize s :nfd db)) #\Tab
            (hexes (text:normalize s :nfkc db)) #\Tab (hexes (text:normalize s :nfkd db)))))

(defun exclusions-line (codes)
  (format nil "# exclusions~{ ~X~}" (sort (copy-list codes) #'<)))

(defun cl-lines (version)
  (let ((db (text:unicode-database version)))
    (cons (exclusions-line (loop for c being the hash-keys of (cl-xml-vocabularies/text::ucd-listed-exclusions db) collect c))
          (mapcar (lambda (c) (cl-line c db)) (probe-codes db)))))

(defun write-cl-file (version path)
  "The CL side's comparison file for VERSION — the code points the Swift side
   is asked to answer, every field filled."
  (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
    (format o "# CL engine, Unicode ~a, every field (tools/unicode-parity.lisp)~%" version)
    (dolist (l (cl-lines version)) (write-line l o)))
  path)

(defun swift-probe-codes (tables)
  "The Swift side's own change points, both sides of each: its category run
   starts and block edges, and every code it lists a combining class, a
   decomposition or an exclusion for. Unioned with the CL side's, so a point
   where EITHER side's data changes is probed — taking the CL side's alone
   could not see a decomposition the CL side had lost (falsified
   2026-10-22: U+00C5's mapping removed, and the parity stayed green)."
  (let ((out '()))
    (flet ((add (c) (when (<= 0 c #x10FFFF) (push c out))))
      (loop for c across (getf tables :categoryrunstarts) do (add c) (add (1- c)))
      (loop for lo across (getf tables :blockstarts) do (add lo) (add (1- lo)))
      (loop for hi across (getf tables :blockends) do (add hi) (add (1+ hi)))
      (loop for key in '(:combiningclasscodes :decompositioncodes :compositionexclusions)
            do (loop for c across (getf tables key) do (add c))))
    out))

(defun union-probe-codes (tables db)
  (sort (remove-duplicates (append (probe-codes db) (swift-probe-codes tables))) #'<))

(defun swift-lines (version)
  "The Swift side's comparison lines for VERSION from its tables, over both
   sides' probe sets: normal forms ?."
  (let* ((tables (swift-tables version)) (db (text:unicode-database version)))
    (cons (exclusions-line (coerce (getf tables :compositionexclusions) 'list))
          (mapcar (lambda (c) (format nil "~4,'0X~c~{~a~^	~}~c?~c?~c?~c?" c #\Tab (swift-answers tables c) #\Tab #\Tab #\Tab #\Tab))
                  (union-probe-codes tables db)))))

(defun fixture-path (version)
  (asdf:system-relative-pathname "cl-xml-vocabularies" (format nil "test/data/unicode-parity/swift-~a.tsv" version)))

(defun write-swift-fixture (version)
  (let ((path (fixture-path version)))
    (ensure-directories-exist path)
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "# Swift engine, Unicode ~a — GC BLOCK CCC DECOMPOSITION and exclusions read from ~a~%# at swift-xml-vocabularies ~a (read-only mirror), by tools/unicode-parity.lisp; normal forms ? (the Swift side must emit them)~%"
              version (cdr (assoc version +swift-table-files+ :test #'string=)) (swift-revision))
      (dolist (l (swift-lines version)) (write-line l o)))
    path))

(defun refresh ()
  "Rewrite every Swift fixture from the mirror."
  (mapcar (lambda (row) (write-swift-fixture (car row))) +swift-table-files+))

;;; ── the comparison ──────────────────────────────────────────────────────

(defun parse-file-lines (lines)
  "Comparison LINES as (values TABLE EXCLUSIONS): TABLE code -> fields."
  (let ((table (make-hash-table)) (excl nil))
    (dolist (l lines)
      (cond ((eql 0 (search "# exclusions" l))
             (setf excl (mapcar (lambda (h) (parse-integer h :radix 16))
                                (remove "" (uiop:split-string (subseq l 12) :separator '(#\Space)) :test #'string=))))
            ((or (zerop (length l)) (char= (char l 0) #\#)))
            (t (let ((f (uiop:split-string l :separator '(#\Tab))))
                 (setf (gethash (parse-integer (first f) :radix 16) table) (rest f))))))
    (values table excl)))

(defparameter +field-names+ '(:gc :block :ccc :decomposition :nfc :nfd :nfkc :nfkd))

(defun compare-lines (a b)
  "Disagreements between two sets of comparison lines: (CODE FIELD A B),
   and (:exclusions …) when the listed sets differ. A ? field, or a code
   point one side does not list, is not compared."
  (multiple-value-bind (ta ea) (parse-file-lines a)
    (multiple-value-bind (tb eb) (parse-file-lines b)
      (append
       (unless (equal (sort (copy-list ea) #'<) (sort (copy-list eb) #'<))
         (list (list :exclusions (set-difference ea eb) (set-difference eb ea))))
       (loop for code being the hash-keys of ta using (hash-value fa)
             for fb = (gethash code tb)
             when fb
               append (loop for x in fa for y in fb for name in +field-names+
                            unless (or (string= x "?") (string= y "?") (string= x y))
                              collect (list code name x y)))))))

(defun file-lines (path) (uiop:read-file-lines path))

(defun compare-files (path-a path-b) (compare-lines (file-lines path-a) (file-lines path-b)))

(defun compare-with-cl (version &key (swift (file-lines (fixture-path version))))
  "VERSION's disagreements between the CL seam and the Swift side (its
   tracked fixture by default), over every code point the Swift side lists —
   the CL side answers each — and every one the CL side would probe itself:
   one the Swift side does not list is a disagreement (:unprobed), since the
   CL data changes where the fixture never asked. Returns (values
   DISAGREEMENTS COMPARED)."
  (let* ((db (text:unicode-database version))
         (listed (nth-value 0 (parse-file-lines swift)))
         (codes (sort (remove-duplicates (append (loop for c being the hash-keys of listed collect c)
                                                 (probe-codes db)))
                      #'<))
         (cl (cons (exclusions-line (loop for c being the hash-keys of (cl-xml-vocabularies/text::ucd-listed-exclusions db) collect c))
                   (mapcar (lambda (c) (cl-line c db)) codes))))
    (values (append (loop for c in (probe-codes db) unless (gethash c listed) collect (list c :unprobed))
                    (compare-lines cl swift))
            (length codes))))
