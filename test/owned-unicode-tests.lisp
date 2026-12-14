;;;; test/owned-unicode-tests.lisp — the gate label owned-unicode (internal record of 2026-12-08,
;;;; decisions of 2026-12-08, 2026-12-08, 2026-12-08, 2026-12-08): the engine's owned Unicode 18.0.0
;;;; case-mapping and normalisation tables.
;;;;
;;;;   ucd-generate  the generator (tools/ucd-tables.lisp since internal record of 2026-12-08): the manifest pins
;;;;                 the seven sources at 18.0.0; the cached sources match it; a
;;;;                 one-byte change planted in one is refused BY NAME;
;;;;                 regenerating twice is byte-identical and is the committed
;;;;                 file. The cells that read the sources skip on a host whose
;;;;                 cache lacks them (they are not tracked).
;;;;
;;;;   verdict-cache the drift verdict cached (internal record of 2026-12-08, decision of 2026-12-08): keyed on
;;;;                 the host's Unicode version, the SBCL version and the owned
;;;;                 manifest's SHA-256; read without computing the drift; a
;;;;                 changed key, a planted verdict under another key and a
;;;;                 corrupt file each recompute.
;;;;
;;;; Each cell is (LABEL OK DETAIL) or (LABEL :skip WHY). RUN returns
;;;; (values PASS FAIL SKIP).

(defpackage #:owned-unicode-tests
  (:use #:cl)
  (:export #:run))

(in-package #:owned-unicode-tests)

(defun tree-path (relative)
  (asdf:system-relative-pathname :cl-xml-vocabularies relative))

(defun ensure-generator ()
  ;; internal record of 2026-12-08: the one Unicode table generator (tools/ucd-generate.lisp's successor)
  (unless (find-package "UCD-TABLES") (load (tree-path "tools/ucd-tables.lisp"))))

(defun gen (name) (find-symbol name "UCD-TABLES"))

(defun file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence v in) v)))

(defun sources-cached-p ()
  (every (lambda (name) (probe-file (merge-pathnames name (funcall (gen "SOURCE-DIRECTORY")))))
         (symbol-value (gen "+FILES+"))))

(defun generator-cells (scratch)
  "The ucd-generate repair's cells."
  (ensure-generator)
  (let* ((manifest (tree-path (symbol-value (gen "+MANIFEST+"))))
         (tables (tree-path (symbol-value (gen "+TABLES+"))))
         (m (funcall (gen "READ-MANIFEST") manifest))
         (dir (funcall (gen "SOURCE-DIRECTORY")))
         (cells '()))
    (push (list "ucd-generate: the manifest pins the eight sources at 18.0.0, each from its unicode.org URL"
                (and (equal (getf m :version) "18.0.0")
                     (equal (mapcar #'first (getf m :files)) (symbol-value (gen "+FILES+")))
                     (every (lambda (row) (equal (second row) (funcall (gen "SOURCE-URL") (first row))))
                            (getf m :files))
                     (every (lambda (row) (= 64 (length (fourth row)))) (getf m :files)))
                (getf m :files))
          cells)
    (if (not (sources-cached-p))
        (push (list "ucd-generate: the sources (not tracked) are not cached on this host" :skip (namestring dir)) cells)
        (let ((planted (merge-pathnames "planted/" scratch)) (a (merge-pathnames "a/" scratch))
              (b (merge-pathnames "b/" scratch)))
          (push (list "ucd-generate: the cached sources match the manifest"
                      (handler-case (and (funcall (gen "VERIFY") dir manifest) t)
                        (error (e) (princ-to-string e)))
                      dir)
                cells)
          (ensure-directories-exist planted)
          (dolist (name (symbol-value (gen "+FILES+")))
            (uiop:copy-file (merge-pathnames name dir) (merge-pathnames name planted)))
          (let* ((victim (merge-pathnames "SpecialCasing.txt" planted)) (octets (file-octets victim)))
            ;; one byte of a data line: 00DF's upper mapping `0053 0053' becomes `0053 0054'
            (let ((at (search (map 'vector #'char-code "0053 0053;") octets)))
              (setf (aref octets (+ at 8)) (char-code #\4)))
            (with-open-file (out victim :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
              (write-sequence octets out)))
          (let ((refused (handler-case (progn (funcall (gen "VERIFY") planted manifest) nil)
                           (error (e) e))))
            (push (list "ucd-generate: a one-byte change planted in SpecialCasing.txt is refused by name"
                        (and refused (typep refused (gen "UCD-REFUSED"))
                             (equal (funcall (gen "UCD-REFUSED-NAME") refused) "SpecialCasing.txt"))
                        (and refused (princ-to-string refused)))
                  cells))
          (push (handler-case
                    ;; the stock pack (decision of 2026-12-08): table file and manifest
                    (let* ((ta (funcall (gen "GENERATE") dir manifest a)) (tb (funcall (gen "GENERATE") dir manifest b))
                           (ma (merge-pathnames (file-namestring manifest) a)))
                      (list "ucd-generate: regenerating the stock pack twice is byte-identical, and is the committed table file and manifest"
                            (and (equalp (file-octets ta) (file-octets tb))
                                 (equalp (file-octets ta) (file-octets tables))
                                 (equalp (file-octets ma) (file-octets manifest)))
                            (list (length (file-octets ta)) (length (file-octets tables)))))
                  (error (e)
                    (list "ucd-generate: regenerating the stock pack twice is byte-identical, and is the committed table file and manifest"
                          nil (princ-to-string e))))
                cells)))
    (nreverse cells)))

(defun text-fn (name) (symbol-function (find-symbol name "CL-XML-VOCABULARIES/TEXT")))

(defun codes (&rest codes) (map 'string #'code-char codes))

(defparameter +case-cells+
  '(;; LABEL FUNCTION INPUT EXPECTED, each a list of code points. Unicode 18
    ;; rows first: they fail on SBCL 2.6.9's own SB-UNICODE (Unicode 15.0)
    ("U+0295 is Lo in 18, not Cased: ʕΣ lowercases with a non-final sigma"
     "TO-LOWER-CASE" (#x295 #x3A3) (#x295 #x3C3))
    ("U+1171E is Mc in 18, not Case_Ignorable: AΣ𑜞B's sigma is final"
     "TO-LOWER-CASE" (#x41 #x3A3 #x1171E #x42) (#x61 #x3C2 #x1171E #x62))
    ("a 16.0 case pair: GARAY SMALL LETTER A uppercases" "TO-UPPER-CASE" (#x10D70) (#x10D50))
    ("a 16.0 case pair: GARAY CAPITAL LETTER A lowercases" "TO-LOWER-CASE" (#x10D50) (#x10D70))
    ;; SpecialCasing, unconditional rows (fn:upper-case / fn:lower-case's expansions)
    ("ß uppercases to SS" "TO-UPPER-CASE" (#xDF) (#x53 #x53))
    ("ﬃ uppercases to FFI" "TO-UPPER-CASE" (#xFB03) (#x46 #x46 #x49))
    ("ŉ uppercases to ʼN" "TO-UPPER-CASE" (#x149) (#x2BC #x4E))
    ("ΐ uppercases to three code points" "TO-UPPER-CASE" (#x390) (#x399 #x308 #x301))
    ("İ lowercases to i + U+0307 (the unconditional row)" "TO-LOWER-CASE" (#x130) (#x69 #x307))
    ;; the language-tagged rows are never applied
    ("I lowercases to i, not ı (tr/az rows not applied)" "TO-LOWER-CASE" (#x49) (#x69))
    ("éi uppercases to ÉI, not ÉİI (tr/az rows not applied)" "TO-UPPER-CASE" (#xE9 #x69) (#xC9 #x49))
    ;; Final_Sigma, the one language-independent context
    ("ΟΔΟΣ: final sigma" "TO-LOWER-CASE" (#x39F #x394 #x39F #x3A3) (#x3BF #x3B4 #x3BF #x3C2))
    ("ΣΑ: initial sigma is σ" "TO-LOWER-CASE" (#x3A3 #x391) (#x3C3 #x3B1))
    ("Σ alone is σ (no cased letter before it)" "TO-LOWER-CASE" (#x3A3) (#x3C3))
    ("ΑΣΑ: medial sigma is σ" "TO-LOWER-CASE" (#x391 #x3A3 #x391) (#x3B1 #x3C3 #x3B1))
    ("ΑΣ': a Case_Ignorable after it does not stop it being final" "TO-LOWER-CASE"
     (#x391 #x3A3 #x27) (#x3B1 #x3C2 #x27))
    ("Α'Σ: a Case_Ignorable before it is skipped back over" "TO-LOWER-CASE"
     (#x391 #x27 #x3A3) (#x3B1 #x27 #x3C2))
    ("ΑΣ'Α: Case_Ignorable then Cased after it: not final" "TO-LOWER-CASE"
     (#x391 #x3A3 #x27 #x391) (#x3B1 #x3C3 #x27 #x3B1))
    ("ΑΣ Α: a space ends the word: final" "TO-LOWER-CASE" (#x391 #x3A3 #x20 #x391) (#x3B1 #x3C2 #x20 #x3B1))
    ;; simple mappings SBCL's char functions miss (the v0.1 bug, QT3 fn-upper-case-18/19)
    ("µ uppercases to Μ" "TO-UPPER-CASE" (#xB5) (#x39C))
    ("ϴ lowercases to θ" "TO-LOWER-CASE" (#x3F4) (#x3B8))
    ;; full case folding
    ("ß folds to ss" "OWNED-CASEFOLD" (#xDF) (#x73 #x73))
    ("ẞ folds to ss" "OWNED-CASEFOLD" (#x1E9E) (#x73 #x73))
    ("a 16.0 fold: GARAY CAPITAL LETTER A folds to its small letter" "OWNED-CASEFOLD" (#x10D50) (#x10D70)))
  "The owned case mapping's cells, through TEXT's doors.")

(defun normalization-test-cells ()
  "NormalizationTest.txt at the owned version, IN FULL: every line checked
   for the conformance invariants (c2 = NFC(c1..c3), c4 = NFC(c4,c5),
   c3 = NFD(c1..c3), c5 = NFD(c4,c5), c4 = NFKC(c1..c5), c5 = NFKD(c1..c5)),
   and every code point Part 1 does not list is its own normal form in all
   four. Skips where the source is not cached."
  (ensure-generator)
  (let ((file (merge-pathnames "NormalizationTest.txt" (funcall (gen "SOURCE-DIRECTORY"))))
        (normalize (text-fn "OWNED-NORMALIZE")) (lines 0) (bad '()) (listed (make-hash-table)) (part nil))
    (if (not (probe-file file))
        (list (list "NormalizationTest.txt 18.0.0 (not cached on this host)" :skip file))
        (flet ((nf (form s) (funcall normalize s form)))
          (dolist (line (uiop:read-file-lines file :external-format :utf-8))
            (cond ((or (zerop (length line)) (char= (char line 0) #\#)))
                  ((char= (char line 0) #\@)
                   (setf part (string-trim " " (subseq line 0 (or (position #\# line) (length line))))))
                  (t (let ((c (mapcar (lambda (f) (map 'string #'code-char (funcall (gen "HEXES") f)))
                                      (subseq (uiop:split-string line :separator ";") 0 5))))
                       (incf lines)
                       (when (and (equal part "@Part1") (= (length (first c)) 1))
                         (setf (gethash (char-code (char (first c) 0)) listed) t))
                       (destructuring-bind (c1 c2 c3 c4 c5) c
                         (unless (and (every (lambda (x) (string= c2 (nf :nfc x))) (list c1 c2 c3))
                                      (every (lambda (x) (string= c4 (nf :nfc x))) (list c4 c5))
                                      (every (lambda (x) (string= c3 (nf :nfd x))) (list c1 c2 c3))
                                      (every (lambda (x) (string= c5 (nf :nfd x))) (list c4 c5))
                                      (every (lambda (x) (string= c4 (nf :nfkc x))) c)
                                      (every (lambda (x) (string= c5 (nf :nfkd x))) c))
                           (push (subseq line 0 (position #\# line)) bad)))))))
          (let ((unlisted-bad '()))
            (dotimes (cp #x110000)
              (unless (or (<= #xD800 cp #xDFFF) (gethash cp listed))
                (let ((s (string (code-char cp))))
                  (unless (every (lambda (form) (string= s (nf form s))) '(:nfc :nfd :nfkc :nfkd))
                    (push cp unlisted-bad)))))
            (list (list (format nil "owned-case-normalise: NormalizationTest.txt 18.0.0 in full, ~d lines, every invariant" lines)
                        (and (> lines 19000) (null bad)) (list (length bad) (subseq bad 0 (min 10 (length bad)))))
                  (list "owned-case-normalise: NormalizationTest.txt Part 1, every code point it does not list is its own normal form"
                        (null unlisted-bad)
                        (list (length unlisted-bad) (subseq unlisted-bad 0 (min 10 (length unlisted-bad)))))))))))

(defun search-site-p (line)
  "Does LINE name one of the four SB-UNICODE case or normalisation functions?"
  (let ((l (string-downcase line)))
    (some (lambda (name) (search (concatenate 'string "sb-unicode:" name) l))
          '("uppercase " "uppercase)" "lowercase " "lowercase)" "normalize-string" "casefold"))))

(defun case-normalise-cells ()
  "The owned-case-normalise repair's cells."
  (append
   (loop for (label fn input expected) in +case-cells+
         for got = (funcall (text-fn fn) (apply #'codes input))
         collect (list (format nil "owned-case-normalise: ~a" label)
                       (string= got (apply #'codes expected)) (map 'list #'char-code got)))
   (list (let ((got (funcall (text-fn "OWNED-NORMALIZE") (codes #x16D67 #x16D67) :nfc)))
           (list "owned-case-normalise: a 16.0 composite: KIRAT RAI E + E composes to AI (U+16D68)"
                 (string= got (codes #x16D68)) (map 'list #'char-code got)))
         (let ((got (funcall (text-fn "OWNED-NORMALIZE") (codes #x16D68) :nfd)))
           (list "owned-case-normalise: and U+16D68 decomposes to E + E"
                 (string= got (codes #x16D67 #x16D67)) (map 'list #'char-code got)))
         ;; internal record of 2026-12-11: MERGE-PATHNAMES, so `**' is a wildcard (TREE-PATH's
         ;; Unix-namestring parse made it a name: the scan read no file)
         (let ((sites (loop for file in (directory (merge-pathnames "src/**/*.lisp" (tree-path "")))
                            ;; the SBCL backend, the cross-check's oracle (internal record of 2026-12-10)
                            unless (equal (car (last (pathname-directory file))) "host")
                              append (loop for line in (uiop:read-file-lines file :external-format :utf-8)
                                           for n from 1
                                           when (search-site-p line)
                                             collect (format nil "~a:~d" (enough-namestring file (tree-path "")) n)))))
           (list "owned-case-normalise: no SB-UNICODE uppercase / lowercase / normalize-string / casefold call in src/ outside the SBCL backend src/host/ (owned-unicode.lisp included, decision of 2026-12-10)"
                 (null sites) sites)))
   (normalization-test-cells)))

(defun defer-and-drift-cells ()
  "The defer-and-drift repair's cells (decision of 2026-12-08). On a host whose
   Unicode is not the owned 18.0 (the 2.6.9 pin: 15.0) the owned copy loads
   and the choice, asked again, is :OWNED; the drift check is not vacuous:
   against that host it names the code points Unicode changed between them
   (U+0295 leaves Cased, U+1171E leaves Case_Ignorable, 16.0's Garay pair,
   the Kirat Rai composite). On a host at 18.0 the choice is :HOST exactly
   when the drift is empty."
  (let* ((host (funcall (text-fn "HOST-UNICODE-VERSION")))
         (provider (symbol-value (find-symbol "*UNICODE-PROVIDER*" "CL-XML-VOCABULARIES/TEXT")))
         (choice (multiple-value-list (funcall (text-fn "CHOOSE-UNICODE-PROVIDER")))))
    (if (string= host "18.0")
        (list (list "defer-and-drift: on an 18.0 host the choice is :HOST exactly when the drift is empty"
                    (and (eq provider (first choice)) (eq (first choice) (if (third choice) :owned :host)))
                    (list provider (length (third choice)) (subseq (third choice) 0 (min 10 (length (third choice)))))))
        (let ((drift (funcall (text-fn "OWNED-DRIFT"))))
          (list (list (format nil "defer-and-drift: on this host (Unicode ~a, not 18.0) the owned copy loads" host)
                      (and (eq provider :owned) (equal choice (list :owned host nil)))
                      (list provider choice))
                (list "defer-and-drift: the drift check against this host names the code points Unicode moved"
                      (every (lambda (row) (member row drift :test #'equal))
                             '((#x295 . :cased) (#x1171E . :case-ignorable) (#x10D50 . :lower)
                               (#x10D70 . :upper) (#x16D68 . :nfd)))
                      (list (length drift) (subseq drift 0 (min 10 (length drift))))))))))

(defun verdict-cache-cells (scratch)
  "The verdict-cache repair's cells (decision of 2026-12-08), against a cache file in
   SCRATCH with OWNED-DRIFT counted (the original still runs): the first ask
   computes and writes; the second reads, no drift computed; a changed
   manifest SHA-256 recomputes; an :EQUAL verdict planted under another key is
   ignored; a corrupt file recomputes and is never :EQUAL. On an 18.0 host the
   load's own cached verdict is :DIFFERS (the Cherokee casefold) and the owned
   tables answer; below 18.0 no verdict is cached at all."
  (let* ((cache (merge-pathnames "drift-verdict.sexp" scratch))
         (drift-symbol (find-symbol "OWNED-DRIFT" "CL-XML-VOCABULARIES/TEXT"))
         (original (symbol-function drift-symbol))
         (host (funcall (text-fn "HOST-UNICODE-VERSION")))
         (provider (symbol-value (find-symbol "*UNICODE-PROVIDER*" "CL-XML-VOCABULARIES/TEXT")))
         (count 0)
         (equal-host nil))
    (labels ((ask (key)
               "(NIL DRIFT COMPUTATIONS): the cached drift for KEY, and how often OWNED-DRIFT ran for it."
               (let* ((before count) (drift (funcall (text-fn "CACHED-OWNED-DRIFT") cache key)))
                 (list nil drift (- count before))))
             (computed (key) (let ((r (ask key))) (list (third r) (length (second r)))))
             (plant (form)
               "FORM written to the cache file: a string as it is, else printed as the writer prints (strings as \"…\")."
               (with-open-file (out cache :direction :output :if-exists :supersede)
                 (if (stringp form)
                     (write-string form out)
                     (with-standard-io-syntax
                       (let ((*package* (find-package "KEYWORD")) (*print-readably* nil)) (prin1 form out))))))
             (cell (label thunk)
               (handler-case (destructuring-bind (ok detail) (funcall thunk) (list label ok detail))
                 (error (e) (list label nil (princ-to-string e))))))
      (setf (symbol-function drift-symbol) (lambda (&rest args) (incf count) (if equal-host nil (apply original args))))
      (unwind-protect
           (let ((key (ignore-errors (funcall (text-fn "DRIFT-VERDICT-KEY") host)))
                 (first-drift nil))
             (list
              (cell "verdict-cache: SHA-256 answers FIPS 180-4's examples (one block, empty, two blocks)"
                    (lambda ()
                      (let ((got (mapcar (lambda (s) (funcall (text-fn "%SHA256-HEX") (map '(vector (unsigned-byte 8)) #'char-code s)))
                                         '("abc" "" "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"))))
                        (list (equal got '("ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
                                           "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
                                           "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"))
                              got))))
              (cell "verdict-cache: the first ask computes the drift once and writes the verdict"
                    (lambda ()
                      (let ((r (ask key)))
                        (setf first-drift (second r))
                        (list (and key (= 1 (third r)) (probe-file cache) t) (list key (third r) (probe-file cache))))))
              (cell "verdict-cache: the second ask reads the verdict, no drift computed"
                    (lambda ()
                      (let ((r (ask key)))
                        (list (and key (= 0 (third r)) (equal (second r) first-drift)) (list (third r) (length (second r)))))))
              (cell "verdict-cache: a changed manifest SHA-256 is another key, and recomputes"
                    (lambda ()
                      (let* ((copy (merge-pathnames "manifest.sexp" scratch))
                             (octets (file-octets (funcall (text-fn "PACK-FILE") "18.0.0" :manifest t))))
                        (setf (aref octets (1- (length octets))) (logxor 1 (aref octets (1- (length octets)))))
                        (with-open-file (out copy :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
                          (write-sequence octets out))
                        (let ((key2 (funcall (text-fn "DRIFT-VERDICT-KEY") host copy)))
                          (list (and (not (equal key2 key)) (= 1 (first (computed key2)))) (list key2 key))))))
              (cell "verdict-cache: an :EQUAL verdict planted under another key is ignored"
                    (lambda ()
                      (plant (list :key (list "18.0" "other" "0") :verdict :equal))
                      (let ((r (computed key))) (list (and (= 1 (first r)) (equal (second r) (length first-drift))) r))))
              (cell "verdict-cache: a corrupt file (truncated, or a malformed :EQUAL) recomputes and is never :EQUAL"
                    (lambda ()
                      (plant "(:key (\"18.0\" ")
                      (let ((r1 (computed key)))
                        (plant (list :key key :verdict :equal :drift 7))
                        (let ((r2 (computed key)))
                          (list (and (equal r1 (list 1 (length first-drift))) (equal r2 r1)) (list r1 r2))))))
              (cell "verdict-cache: an :EQUAL verdict (OWNED-DRIFT stubbed empty) is written, then read back as :EQUAL"
                    (lambda ()
                      (setf equal-host t)
                      (let* ((key3 (list host "equal-probe" "0")) (r1 (computed key3)) (r2 (computed key3)))
                        (setf equal-host nil)
                        (list (and (equal r1 '(1 0)) (equal r2 '(0 0))
                                   (eq :equal (funcall (text-fn "READ-DRIFT-VERDICT") cache key3)))
                              (list r1 r2)))))
              (if (string= host "18.0")
                  (cell "verdict-cache: on this 18.0 host the load's cached verdict is :DIFFERS (the Cherokee casefold) and the owned tables answer"
                        (lambda ()
                          (multiple-value-bind (verdict drift)
                              (funcall (text-fn "READ-DRIFT-VERDICT") (funcall (text-fn "DRIFT-VERDICT-PATH")) key)
                            (list (and (eq verdict :differs) (eq provider :owned) (= 86 (length drift))
                                       (every (lambda (row) (and (eq (cdr row) :casefold) (<= #x13A0 (car row) #x13F5))) drift))
                                  (list verdict provider (length drift) (subseq drift 0 (min 5 (length drift))))))))
                  (cell (format nil "verdict-cache: on this host (Unicode ~a, not 18.0) no verdict is cached and the owned tables answer" host)
                        (lambda ()
                          (let ((path (funcall (text-fn "DRIFT-VERDICT-PATH"))))
                            (list (and (eq provider :owned) (not (probe-file path))) (list provider path))))))))
        (setf (symbol-function drift-symbol) original)))))

(defun owned-seam-cells ()
  "The owned-18-full repair's cells (internal record of 2026-12-08, decision of 2026-12-08): the owned
   database answers every question of the version seam at 18.0.0 — general
   category, block, simple case fold — where the shipped 15.1.0 set answers
   the 15.1.0 answer; and no reader is switched: the seam's default is still
   15.1.0. U+10D50 GARAY CAPITAL LETTER A is new in Unicode 16.0."
  (let* ((owned (funcall (text-fn "OWNED-DATABASE") (funcall (text-fn "OWNED-TABLES"))))
         (old (funcall (text-fn "UNICODE-DATABASE") "15.1.0"))
         (manifest (funcall (text-fn "READ-PACK-MANIFEST") (funcall (text-fn "PACK-FILE") "18.0.0" :manifest t)))
         (cells '()))
    (flet ((cell (label fn code expected-owned expected-old)
             (let ((got (list (funcall (text-fn fn) code owned) (funcall (text-fn fn) code old))))
               (push (list label (equal got (list expected-owned expected-old)) got) cells))))
      (cell "owned-18-full: U+10D50 is Lu at 18.0.0 (Cn at 15.1.0)" "GENERAL-CATEGORY" #x10D50 "Lu" "Cn")
      (cell "owned-18-full: U+10D50 is in block Garay at 18.0.0 (no block at 15.1.0)" "BLOCK-OF" #x10D50 "Garay" nil)
      (cell "owned-18-full: U+10D50 simple-folds to U+10D70 at 18.0.0 (itself at 15.1.0)" "CASE-FOLD" #x10D50 #x10D70 #x10D50)
      (cell "owned-18-full: U+0041 is Lu at both" "GENERAL-CATEGORY" #x41 "Lu" "Lu")
      (cell "owned-18-full: U+0041 is in Basic Latin at both" "BLOCK-OF" #x41 "Basic Latin" "Basic Latin")
      (push (list "owned-18-full: the owned database is 18.0.0 and records the manifest's hashes of UnicodeData, CompositionExclusions, Blocks, CaseFolding"
                  (and (equal (funcall (text-fn "UCD-VERSION") owned) "18.0.0")
                       (equal (coerce (funcall (text-fn "UCD-SOURCES") owned) 'list)
                              (mapcar (lambda (name) (fourth (assoc name (getf manifest :sources) :test #'string=)))
                                      '("UnicodeData.txt" "CompositionExclusions.txt" "Blocks.txt" "CaseFolding.txt"))))
                  (funcall (text-fn "UCD-SOURCES") owned))
            cells)
      ;; internal record of 2026-12-08 slice 3 (decision of 2026-12-09): the default moved to the stock
      ;; version; until then this pinned "no reader switched", 15.1.0
      (push (list "default-18: the seam's default database is the stock 18.0.0 (decision of 2026-12-09)"
                  (equal (funcall (text-fn "UCD-VERSION") (funcall (text-fn "UNICODE-DATABASE"))) "18.0.0")
                  (funcall (text-fn "UCD-VERSION") (funcall (text-fn "UNICODE-DATABASE"))))
            cells))
    (nreverse cells)))

(defun stock-pack-cells ()
  "The stock-pack repair's cells (internal record of 2026-12-08 slice 2, decision of 2026-12-08): the
   stock 18.0.0 tables ship as ucd-pack 1, src/unicode/ucd/unicode-18.0.0.tsv
   (the library's since internal record of 2026-12-12, src/text/ucd/ before), whose size and
   SHA-256 its manifest pins; the owned tables are built from it by
   READ-UNICODE-PACK, the engine's one reader, and the compiled set's reader
   is not asked; no compiled owned set is left in either place."
  (let* ((table (funcall (text-fn "PACK-FILE") "18.0.0"))
         (manifest (funcall (text-fn "READ-PACK-MANIFEST") (funcall (text-fn "PACK-FILE") "18.0.0" :manifest t)))
         (counted (mapcar (lambda (name) (find-symbol name "CL-XML-VOCABULARIES/TEXT"))
                          ;; READ-UNICODE-TABLES, the compiled sets' reader, left
                          ;; with them (internal record of 2026-12-08 slice 3)
                          '("READ-UNICODE-PACK")))
         (originals (mapcar #'symbol-function counted))
         (counts (list 0)))
    (list
     (let ((octets (and (probe-file table) (file-octets table))))
       (list "stock-pack: src/unicode/ucd/unicode-18.0.0.tsv is ucd-pack 1, its size and SHA-256 the manifest's table row"
             (and octets (equal (getf manifest :version) "18.0.0")
                  (equal (getf manifest :table)
                         (list "unicode-18.0.0.tsv" (length octets) (funcall (text-fn "%SHA256-HEX") octets))))
             (getf manifest :table)))
     (let ((left (append (directory (tree-path "src/text/ucd/owned-*.*"))
                         (directory (tree-path "src/unicode/ucd/owned-*.*")))))
       (list "stock-pack: the compiled owned set is in neither src/text/ucd/ nor src/unicode/ucd/" (null left) left))
     (unwind-protect
          (progn
            (loop for sym in counted for original in originals for i from 0
                  do (let ((i i) (original original))
                       (setf (symbol-function sym) (lambda (&rest args) (incf (nth i counts)) (apply original args)))))
            (let ((db (handler-case (funcall (text-fn "OWNED-DATABASE") (funcall (text-fn "LOAD-OWNED-TABLES")))
                        (error (e) (princ-to-string e)))))
              (list "stock-pack: the owned tables are built by READ-UNICODE-PACK once, the compiled set's reader not asked"
                    (and (equal counts '(1)) (not (stringp db)) (equal (funcall (text-fn "UCD-VERSION") db) "18.0.0"))
                    (list counts (if (stringp db) db (funcall (text-fn "UCD-VERSION") db))))))
       (loop for sym in counted for original in originals do (setf (symbol-function sym) original))))))

(defun packs-cells (scratch)
  "The packs repair's cells (internal record of 2026-12-08 slice 2, decisions of 2026-12-08, 2026-12-08), with
   no legacy set (+SHIPPED-UNICODE-VERSIONS+ bound empty: slice 3's state),
   a fresh database cache and *UNICODE-PACK-DIRECTORY* bound to scratch: a
   6.0.0 pack EMIT-PACK builds from the pinned sources answers the seam as
   the legacy 6.0.0 set does; a table byte changed, or a source hash in the
   manifest that is not the pin, is refused naming the file and both hashes;
   a pack is verified once per image; an installable version with no pack is
   refused when bound, with the message; the case functions answer 18.0.0
   under a bound 6.0.0 (decision of 2026-12-08), and the pack holds no case table."
  (ensure-generator)
  (let* ((packs (merge-pathnames "packs/" scratch)) (empty (merge-pathnames "no-packs/" scratch))
         (tampered (merge-pathnames "tampered/" scratch)) (forged (merge-pathnames "forged/" scratch))
         (pkg "CL-XML-VOCABULARIES/TEXT")
         (sha-symbol (find-symbol "%SHA256-HEX" pkg)) (sha-original (symbol-function sha-symbol)) (hashes 0)
         ;; the generator's compiled form of the same sources, the legacy
         ;; in-repo 6.0.0 set's bytes until internal record of 2026-12-08 slice 3 removed it
         (legacy (ignore-errors
                  (let ((path (merge-pathnames "compiled-6.0.0.sexp" scratch)))
                    (funcall (gen "COMPILE-VERSION") "6.0.0" path)
                    (funcall (text-fn "MAKE-DATABASE-FROM-TABLES")
                             (with-open-file (in path :external-format :utf-8)
                               (with-standard-io-syntax
                                 (let ((*read-eval* nil) (*package* (find-package "KEYWORD"))) (read in)))))))))
    (if (null legacy)
        (list (list "packs: the 6.0.0 sources (not tracked) are not cached on this host" :skip nil))
        (labels ((fresh (dir thunk)
                   "THUNK's value, or the condition it signals, under DIR, no legacy set, a fresh cache."
                   (progv (mapcar (lambda (n) (find-symbol n pkg))
                                  '("*UNICODE-PACK-DIRECTORY*" "*UNICODE-DATABASES*"))
                       (list dir (make-hash-table :test 'equal :synchronized t))
                     (handler-case (funcall thunk) (error (e) e))))
                 (db () (funcall (text-fn "UNICODE-DATABASE") "6.0"))
                 (copy-pack (to)
                   (ensure-directories-exist to)
                   (dolist (name '("unicode-6.0.0.tsv" "unicode-6.0.0.manifest.tsv"))
                     (uiop:copy-file (merge-pathnames name packs) (merge-pathnames name to))))
                 (edit (path from to)
                   (let ((text (uiop:read-file-string path :external-format :utf-8)))
                     (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
                       (write-string (let ((at (search from text)))
                                       (concatenate 'string (subseq text 0 at) to (subseq text (+ at (length from)))))
                                     out))))
                 (refusal-names-p (e &rest strings)
                   (and (typep e (find-symbol "UNICODE-PACK-REFUSED" pkg))
                        (every (lambda (s) (search s (princ-to-string e))) strings))))
          (funcall (gen "EMIT-PACK") "6.0.0" packs)
          (copy-pack tampered) (copy-pack forged)
          ;; one byte of a data row: the block Basic Latin renamed Basic Latim
          (edit (merge-pathnames "unicode-6.0.0.tsv" tampered) (format nil "0000~c007F~cBasic Latin" #\Tab #\Tab)
                (format nil "0000~c007F~cBasic Latim" #\Tab #\Tab))
          (let* ((pinned (second (assoc "UnicodeData" (funcall (text-fn "UNICODE-PINS-ROW") "6.0.0") :test #'string=)))
                 (forgery (substitute #\0 #\9 pinned)))
            (edit (merge-pathnames "unicode-6.0.0.manifest.tsv" forged) pinned forgery)
            (let* ((table-sha (third (getf (funcall (text-fn "READ-PACK-MANIFEST")
                                                    (merge-pathnames "unicode-6.0.0.manifest.tsv" tampered))
                                           :table)))
                   (tampered-sha (funcall sha-original (file-octets (merge-pathnames "unicode-6.0.0.tsv" tampered)))))
              (setf (symbol-function sha-symbol) (lambda (octets) (incf hashes) (funcall sha-original octets)))
              (unwind-protect
                   (list
                    (let ((got (fresh packs (lambda ()
                                              (let ((d (db)))
                                                (list (funcall (text-fn "UCD-VERSION") d)
                                                      (equalp (funcall (text-fn "UCD-CATEGORY-IDS") d)
                                                              (funcall (text-fn "UCD-CATEGORY-IDS") legacy))
                                                      (equalp (funcall (text-fn "UCD-BLOCKS") d) (funcall (text-fn "UCD-BLOCKS") legacy))
                                                      (equalp (funcall (text-fn "UCD-SOURCES") d) (funcall (text-fn "UCD-SOURCES") legacy))
                                                      (equalp (funcall (text-fn "UCD-CASE-FOLDS") d) (funcall (text-fn "UCD-CASE-FOLDS") legacy))
                                                      (equalp (funcall (text-fn "UCD-DECOMPOSITIONS") d)
                                                              (funcall (text-fn "UCD-DECOMPOSITIONS") legacy))
                                                      (funcall (text-fn "GENERAL-CATEGORY") #x620 d)
                                                      (progn (db) hashes)))))))
                      (list "packs: a 6.0.0 pack built from the pinned sources answers the seam as the legacy 6.0.0 set (U+0620 Lo), verified once"
                            (equal got '("6.0.0" t t t t t "Lo" 1)) got))
                    (let ((e (fresh tampered #'db)))
                      (list "packs: a table byte changed is refused, naming unicode-6.0.0.tsv, its SHA-256 and the manifest's"
                            (refusal-names-p e "unicode-6.0.0.tsv" tampered-sha table-sha "unicode-6.0.0.manifest.tsv")
                            (princ-to-string e)))
                    (let ((e (fresh forged #'db)))
                      (list "packs: a manifest source hash that is not the pin is refused, naming UnicodeData-6.0.0.txt and both hashes"
                            (refusal-names-p e "UnicodeData-6.0.0.txt" forgery pinned "tools/unicode-pins.tsv")
                            (princ-to-string e)))
                    (let* ((ran nil)
                           (e (fresh empty (lambda ()
                                             (eval `(,(find-symbol "WITH-UNICODE-VERSION" pkg) ("6.0") (setf ran t)))))))
                      (list "packs: an installable version with no pack is refused when bound, before the body, with the message"
                            (and (typep e (find-symbol "UNICODE-PACK-ABSENT" pkg))
                                 (typep e (find-symbol "UNICODE-VERSION-REFUSED" pkg)) (not ran)
                                 (string= (princ-to-string e)
                                          (format nil "[CXUP0001] Unicode 6.0.0 is not installed. This engine answers Unicode 18.0.0; a run that names 6.0.0 needs the pack unicode-6.0.0.tsv in ~a — build it with `tools/ucd-tables.sh pack 6.0.0` (sources pinned in tools/unicode-pins.tsv)."
                                                  (namestring empty))))
                            (princ-to-string e)))
                    (let ((got (fresh packs (lambda ()
                                              (eval `(,(find-symbol "WITH-UNICODE-VERSION" pkg) ("6.0")
                                                      (list ,(find-symbol "*UNICODE-VERSION*" pkg)
                                                            (map 'list #'char-code (,(find-symbol "TO-UPPER-CASE" pkg) (codes #x10D70)))
                                                            (map 'list #'char-code (,(find-symbol "TO-LOWER-CASE" pkg) (codes #x10D50)))
                                                            (getf (,(find-symbol "READ-UNICODE-PACK" pkg)
                                                                   ,(merge-pathnames "unicode-6.0.0.tsv" packs))
                                                                  :special-upper :none))))))))
                      (list "packs: under a bound 6.0.0 the case functions answer 18.0.0 (Garay, new in 16.0), and the pack holds no case table (decision of 2026-12-08)"
                            (equal got '("6.0.0" (#x10D50) (#x10D70) :none)) got)))
                (setf (symbol-function sha-symbol) sha-original))))))))

(defun manifest-date-cells (scratch)
  "The manifest-date repair's cells (internal record of 2026-12-08 slice 3, decision of 2026-12-09): the
   stock manifest carries a `# retrieved DATE' row (the sexp manifest's
   :retrieved, 2026-12-08, lost in slice 2), READ-MANIFEST reads it back,
   and the committed manifest is byte for byte what WRITE-PACK-MANIFEST
   writes from its own rows and the table file."
  (ensure-generator)
  (let* ((committed (tree-path "src/unicode/ucd/unicode-18.0.0.manifest.tsv"))
         (rewritten (merge-pathnames "unicode-18.0.0.manifest.tsv" scratch))
         (m (ignore-errors (funcall (gen "READ-MANIFEST") committed))))
    (ignore-errors
     ;; READ-MANIFEST's rows, (NAME URL SIZE SHA256), are WRITE-PACK-MANIFEST's
     (funcall (gen "WRITE-PACK-MANIFEST") rewritten (getf m :version) (getf m :files)
              :table (tree-path "src/unicode/ucd/unicode-18.0.0.tsv") :retrieved (getf m :retrieved)))
    (list
     (list "manifest-date: the stock manifest's retrieved row is 2026-12-08, as READ-MANIFEST reads it"
           (and (search (format nil "~%# retrieved 2026-12-08~%") (uiop:read-file-string committed))
                (equal (getf m :retrieved) "2026-12-08"))
           (getf m :retrieved))
     (list "manifest-date: the committed stock manifest is what WRITE-PACK-MANIFEST writes from its rows"
           (and (probe-file rewritten) (equalp (file-octets committed) (file-octets rewritten)))
           (and (probe-file rewritten) (uiop:read-file-string rewritten))))))

(defparameter +numeric-value-cells+
  '(;; LABEL CODE EXPECTED: UnicodeData field 8 at 18.0.0, the rational as written
    ("No: ① U+2460 CIRCLED DIGIT ONE is 1" #x2460 1)
    ("Nl, a Roman numeral: Ⅼ U+216C ROMAN NUMERAL FIFTY is 50" #x216C 50)
    ("Nl, a CJK numeral: 〇 U+3007 IDEOGRAPHIC NUMBER ZERO is 0" #x3007 0)
    ("Lo, a CJK compatibility numeral: U+F96B is 3" #xF96B 3)
    ("a fraction: ½ U+00BD is 1/2" #xBD 1/2)
    ("the one negative value: U+0F33 TIBETAN DIGIT HALF ZERO is -1/2" #xF33 -1/2)
    ("a fraction field 8 writes unreduced: U+109F7 MEROITIC CURSIVE FRACTION TWO TWELFTHS, 2/12, is 1/6" #x109F7 1/6)
    ("the largest: U+16B61 PAHAWH HMONG NUMBER TRILLIONS is 1000000000000" #x16B61 1000000000000)
    ("no value: A U+0041" #x41 nil)
    ("no value in field 8: 一 U+4E00 (Unihan's kPrimaryNumeric is not read)" #x4E00 nil)
    ("an 18.0.0 Nl SBCL's 15.0 has not: U+12550 CUNEIFORM NUMERIC SIGN ONE N01 is 1" #x12550 1)
    ("an 18.0.0 fraction SBCL's 15.0 has not: U+16FF5 YANGQIN SIGN SLOW THREE HALF BEATS is 3/2" #x16FF5 3/2)
    ("a value given after 15.1: U+12226 CUNEIFORM SIGN MASH (Lo) is 1/2" #x12226 1/2))
  "internal record of 2026-12-11 (decision of 2026-12-11): xsl:number's Numeric_Value questions, put to the stock pack.")

(defun numeric-value-cells ()
  "The numeric-value repair's cells (internal record of 2026-12-11, decision of 2026-12-11): the stock pack
   carries UnicodeData field 8 as its numeric-value table and TEXT:NUMERIC-VALUE
   answers it at 18.0.0 — a No, an Nl Roman and CJK numeral, a fraction, the
   negative and the largest value, no value; and, where the sources are cached,
   the table is field 8 at every code point, read here from UnicodeData.txt
   without the generator."
  (ensure-generator)
  (let ((fn (find-symbol "NUMERIC-VALUE" "CL-XML-VOCABULARIES/TEXT"))
        (db (funcall (text-fn "UNICODE-DATABASE") "18.0.0")))
    (flet ((ask (code) (if (and fn (fboundp fn)) (funcall fn code db) :no-numeric-value-function)))
      (append
       (loop for (label code expected) in +numeric-value-cells+
             collect (let ((got (handler-case (ask code) (error (e) (princ-to-string e)))))
                       (list (format nil "numeric-value: ~a" label) (eql got expected) got)))
       (let ((source (merge-pathnames "UnicodeData.txt" (funcall (gen "SOURCE-DIRECTORY")))))
         (if (not (sources-cached-p))
             (list (list "numeric-value: the sources (not tracked) are not cached on this host" :skip (namestring source)))
             (let ((field8 (make-hash-table)))
               (dolist (line (uiop:read-file-lines source :external-format :utf-8))
                 (let ((f (uiop:split-string line :separator ";")))
                   (when (and (> (length f) 8) (plusp (length (nth 8 f))))
                     (setf (gethash (parse-integer (first f) :radix 16) field8)
                           (let* ((text (nth 8 f)) (slash (position #\/ text)))
                             (if slash
                                 (/ (parse-integer text :end slash) (parse-integer text :start (1+ slash)))
                                 (parse-integer text)))))))
               (let ((wrong (handler-case
                                (loop for cp below #x110000
                                      for got = (if (<= #xD800 cp #xDFFF) nil (ask cp))
                                      unless (eql got (gethash cp field8))
                                        collect (list cp (gethash cp field8) got))
                              (error (e) (list (princ-to-string e))))))
                 (list (list (format nil "numeric-value: the table is UnicodeData 18.0.0's field 8 at every code point (~d rows)"
                                     (hash-table-count field8))
                             (null wrong) (list (length wrong) (subseq wrong 0 (min 10 (length wrong))))))))))))))

(defun numbering-cells ()
  "The route's cells (internal record of 2026-12-11, decision of 2026-12-11): xsl:number's Unicode numbering
   sequences (XSLT 3.0 §12.4) ask the pack's numeric-value table, at the run's
   version (decision of 2026-12-11), not SBCL: a token whose value only 18.0.0 knows
   (U+12550 CUNEIFORM NUMERIC SIGN ONE N01, 16.0) numbers 3 as U+12552, where
   SBCL 2.6.9's 15.0 has no value and gave `3'; ① still numbers 5 as ⑤ and
   Ⅰ 4 as Ⅳ; and no src/ file outside the SBCL backend src/host/ calls
   SB-UNICODE."
  (let ((token (find-symbol "UNICODE-NUMBER-TOKEN" "CL-XML-VOCABULARIES/XSLT")))
    (append
     (if (not (and token (fboundp token)))
         (list (list "numbering: xsl:number is not loaded in this image" :skip nil))
         (loop for (label char n expected) in
               '(("an 18.0.0 Nl token: U+12550 numbers 3 as U+12552" #x12550 3 (#x12552))
                 ("① numbers 5 as ⑤" #x2460 5 (#x2464))
                 ("Ⅰ numbers 4 as Ⅳ" #x2160 4 (#x2163)))
               collect (let ((got (handler-case (map 'list #'char-code (funcall token (code-char char) n))
                                    (error (e) (princ-to-string e)))))
                         (list (format nil "numbering: ~a" label) (equal got expected) got))))
     ;; MERGE-PATHNAMES, not TREE-PATH: ASDF parses its argument as a Unix
     ;; namestring, so `**' and `*' there are names, not wildcards (no file)
     (let ((sites (loop for file in (directory (merge-pathnames "src/**/*.lisp" (tree-path "")))
                        unless (equal (car (last (pathname-directory file))) "host")
                          append (loop for line in (uiop:read-file-lines file :external-format :utf-8)
                                       for n from 1
                                       when (search "(sb-unicode:" line)
                                         collect (format nil "~a:~d" (enough-namestring file (tree-path "")) n)))))
       (list (list "numbering: no SB-UNICODE call in src/ outside the SBCL backend src/host/ (numeric-value* asks the pack)"
                   (null sites) sites))))))

(defun case-reader-export-cells ()
  "The owned case tables' readers are the library's API (internal record of 2026-12-12; internal record of 2026-12-12
   R2): OWNED-TABLES, and OWNED-CASED and OWNED-CASE-IGNORABLE — the Cased and
   Case_Ignorable bits Final_Sigma reads (Unicode §3.13), which the ports'
   case tables are emitted from (tools/emit-swift.lisp CASE-MAPPING-TABLES) —
   are external in CL-XML-VOCABULARIES/UNICODE, so no reader names them with
   two colons; and they answer: U+0041 is Cased, U+0027 Case_Ignorable."
  (let ((package "CL-XML-VOCABULARIES/UNICODE"))
    (append
     (loop for name in '("OWNED-TABLES" "OWNED-CASED" "OWNED-CASE-IGNORABLE")
           collect (let ((status (nth-value 1 (find-symbol name package))))
                     (list (format nil "case-readers: ~a is external in the Unicode library" name)
                           (eq status :external) status)))
     (let* ((tables (funcall (find-symbol "OWNED-TABLES" package)))
            (got (list (sbit (funcall (find-symbol "OWNED-CASED" package) tables) #x41)
                       (sbit (funcall (find-symbol "OWNED-CASE-IGNORABLE" package) tables) #x27))))
       (list (list "case-readers: U+0041 is Cased and U+0027 Case_Ignorable" (equal got '(1 1)) got))))))

(defun boundary-coincidence-cells ()
  "The quick check's NFC boundary bits derived two ways at the stock version:
   from the primary composites' seconds (the library's own derivation, its
   default) and from F&O's composing seconds (cl-xml-vocabularies/text's
   COMPOSING-SECONDS, which FULLY-NORMALIZED reads, and which the quick check
   read before the library and the XML layer split). The two sets differ only
   by seconds that are non-starters, and no non-starter is a boundary either
   way, so the bits agree; a pack in which they part fails here. And the
   derivation is not blind to the seconds it is given: from none, the bits
   differ, so the first cell compares something."
  (let* ((derive (find-symbol "DERIVE-NORMALIZATION-BOUNDARIES" "CL-XML-VOCABULARIES/UNICODE"))
         (composing (find-symbol "COMPOSING-SECONDS" "CL-XML-VOCABULARIES/TEXT"))
         (db (funcall (text-fn "OWNED-DATABASE") (funcall (text-fn "OWNED-TABLES"))))
         (version (funcall (text-fn "UCD-VERSION") db))
         (composites (funcall derive db :nfc))
         (composing-bits (funcall derive db :nfc :seconds (funcall composing db)))
         (none (funcall derive db :nfc :seconds (make-hash-table))))
    (flet ((differing (a b)
             (let ((x (bit-xor a b)))
               (list :differing (count 1 x) :first (position 1 x)))))
      (list (list (format nil "boundary-coincidence: the NFC boundary bits at ~a from the composites' seconds equal those from F&O's composing seconds"
                          version)
                  (and (equal version "18.0.0") (equal composites composing-bits))
                  (differing composites composing-bits))
            (list (format nil "boundary-coincidence: the derivation reads the seconds it is given (from none, the bits at ~a differ)"
                          version)
                  (not (equal composites none))
                  (differing composites none))))))

(defun run (&key (stream *standard-output*))
  "The gate suite owned-unicode. Returns (values PASS FAIL SKIP)."
  (let ((pass 0) (fail 0) (skip 0)
        (scratch (uiop:ensure-directory-pathname
                  (merge-pathnames (format nil "owned-unicode-~d-~d" (get-universal-time) (random 1000000))
                                   (uiop:temporary-directory)))))
    (ensure-directories-exist scratch)
    (unwind-protect
         (dolist (c (append (generator-cells scratch) (case-normalise-cells) (defer-and-drift-cells)
                         (verdict-cache-cells scratch) (owned-seam-cells) (boundary-coincidence-cells) (stock-pack-cells) (packs-cells scratch)
                         (manifest-date-cells scratch) (numeric-value-cells) (numbering-cells)
                         (case-reader-export-cells)))
           (destructuring-bind (label ok detail) c
             (cond ((eq ok :skip) (incf skip) (format stream "~&  owned-unicode SKIP ~a~%" label))
                   (ok (incf pass))
                   (t (incf fail) (format stream "~&  owned-unicode FAIL ~a~%    ~s~%" label detail)))))
      (uiop:delete-directory-tree scratch :validate t :if-does-not-exist :ignore))
    (format stream "~&owned-unicode: ~d pass, ~d fail, ~d skip~%" pass fail skip)
    (values pass fail skip)))
