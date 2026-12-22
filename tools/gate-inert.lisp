;;;; tools/gate-inert.lisp -- is a Lisp file's change invisible to the blocking
;;;; gate? tools/land.sh asks it of each .lisp/.asd file changed between the
;;;; gated commit G and the commit X it lands (internal record of 2026-12-15):
;;;;
;;;;   sbcl --non-interactive --load tools/gate-inert.lisp \
;;;;        --eval '(gate-inert:main :root "TREE/" :repo "REPO" :pairs "FILE")'
;;;;
;;;; FILE holds one `OLD-BLOB NEW-BLOB PATH' per line; each answers one line,
;;;; `GATE-INERT SAME PATH' or `GATE-INERT DIFFERENT PATH: WHY'. TREE is where
;;;; the reader is loaded from (src/source-parse/, two plain files, no ASDF);
;;;; REPO the repository holding the blobs.
;;;;
;;;; SAME means all of:
;;;;   the read forms are the same: both versions read to their end, and every
;;;;     form, comments set aside, has the same kinds and the same spelling of
;;;;     every token, string and character at every depth. A docstring is a
;;;;     string: a docstring change is DIFFERENT (blocking suites read
;;;;     docstrings: code-document, ncname-production, cold-compile-guard);
;;;;   the code's layout is the same: the lines with every comment removed,
;;;;     blank lines and trailing blanks aside, are the same lines. Raw-line
;;;;     scanners in the gate read code lines (boundary-control takes a
;;;;     column-0 paren for a form's start);
;;;;   every comment line a blocking suite reads is the same, in the same form:
;;;;     a line with a section sign, `spec:', `@grammar/', `W3C ', a link, the
;;;;     boundary waiver `string-safe', the comment form-address's cells
;;;;     select (+COMMENT-MARKERS+); a line holding a shape a raw-line
;;;;     scanner matches (+SCANNER-SHAPES+: `(in-package', `(error () ',
;;;;     `(ignore-errors ', the direct-load words, `:encapsulate', a
;;;;     defpackage clause head) or beginning with `('; and a line the
;;;;     citation extractor reads beside one (the line before a section sign,
;;;;     the line after a cut W3C id). Narrowed by internal record of 2026-12-15 from internal record of 2026-12-15's
;;;;     `an open paren followed by a letter', which refused every ordinary
;;;;     parenthetical; SCANNER-CHECK reads each scanner's own pattern list
;;;;     against +SCANNER-SHAPES+, so a pattern added to one cannot slip past;
;;;;   no #| |# comment changed: spec-code-conformance strips only `;';
;;;;   the file is not one whose comments are read whole: +COMMENT-READ-FILES+,
;;;;     a generated file (a marker in its first twelve lines), a literate
;;;;     tangle (a sibling .xhtml); and no phrase of +PHRASE-LISTS+ is dropped.
;;;; The shapes and files are internal record of 2026-12-15's: an instrumented gate run recorded
;;;; every function that opened a tracked .lisp file as data, and each was
;;;; read (its record lists them, and the ones that cut comments first).
;;;; Anything else is DIFFERENT, with the first reason found. ASCII only: the
;;;; section sign is spelt by its code.

(defpackage #:gate-inert
  (:use #:cl)
  (:export #:judge-text #:main #:read-line-p #:regex-samples #:scanner-check))

(in-package #:gate-inert)

(defparameter +comment-markers+
  (list (string (code-char #xA7)) "spec:" "http" "string-safe" "XTSE0010, grounded"
        "@grammar/")
  "Substrings that make a comment line one a blocking-gate suite reads: the
   citation extractor's section sign, spec keys and grammar anchors
   (src/spec-cohesion/extract.lisp: spec-links, spec-test-edges; its W3C test
   ids are W3C-TEST-ID-P's), a link,
   boundary-control's waiver, and the comment form-address's cells select by
   its text.")

(defparameter +scanner-shapes+
  (with-open-file (in (merge-pathnames "../data/gate-inert-shapes.sexp"
                                       (or *load-truename* *compile-file-truename*))
                      :external-format :utf-8)
    (let ((*read-eval* nil)) (read in)))
  "The code shapes the blocking suites' raw-line scanners match in comment
   text, read from data/gate-inert-shapes.sexp beside this tree's tools/ (kept
   as data: the scanners read tools/*.lisp and would count them here). Each
   (TEXT [:CI] [:WORD]): a comment line holding TEXT is one a blocking suite
   reads. A comment line beginning with `(' — boundary-control's form start,
   the extractor's definition and package lines — is read too; a `;' comment
   cannot begin so, a #| |# block can, and is compared whole.")

(defun sp (name &rest args)
  "Call source-parse's exported NAME: the package is loaded at run time."
  (apply (find-symbol name "CL-XML-VOCABULARIES/SOURCE-PARSE") args))

(defun load-reader (root)
  "The comment-preserving reader from ROOT's src/source-parse/: it never
   interns, so a file whose packages this image lacks reads all the same."
  (unless (find-package "CL-XML-VOCABULARIES/SOURCE-PARSE")
    (load (merge-pathnames "src/source-parse/package.lisp" root))
    (load (merge-pathnames "src/source-parse/parse.lisp" root))))

(defun comment-p (node)
  (member (sp "NODE-KIND" node) '(:comment :block-comment)))

(defun shape (node text)
  "NODE as a comparable tree, its comments set aside: kind, name, package
   and text at every depth, and a leaf's own spelling in TEXT."
  (let ((kids (sp "NODE-CHILDREN" node))
        (kind (sp "NODE-KIND" node)))
    (list kind (sp "NODE-NAME" node) (sp "NODE-PACKAGE" node) (sp "NODE-INTERNAL-P" node)
          (if (or kids (member kind '(:list :vector)))
              (sp "NODE-TEXT" node)
              (subseq text (sp "NODE-START" node) (sp "NODE-END" node)))
          (loop for k in kids unless (comment-p k) collect (shape k text)))))

(defun comments (forms)
  "Every comment node in FORMS at any depth, as (INDEX . NODE), INDEX the
   number of top-level non-comment forms before it (its form, or the next)."
  (let ((index 0) (found '()))
    (labels ((walk (node)
               (if (comment-p node)
                   (push (cons index node) found)
                   (mapc #'walk (sp "NODE-CHILDREN" node)))))
      (dolist (form forms (nreverse found))
        (walk form)
        (unless (comment-p form) (incf index))))))

(defun lines (text)
  "TEXT's lines, each right-trimmed of blanks, the blank ones dropped."
  (loop for line in (uiop:split-string text :separator '(#\Newline))
        for trimmed = (string-right-trim '(#\Space #\Tab #\Return) line)
        unless (string= trimmed "") collect trimmed))

(defun code-lines (text comments)
  "TEXT with the characters of COMMENTS ((INDEX . NODE) ...) blanked,
   newlines kept, as its LINES: the code as a line scanner sees it."
  (let ((code (copy-seq text)))
    (loop for (nil . node) in comments
          do (loop for i from (sp "NODE-START" node) below (sp "NODE-END" node)
                   unless (char= (char code i) #\Newline)
                     do (setf (char code i) #\Space)))
    (lines code)))

(defparameter +comment-read-files+
  '("tools/verify-everything.lisp"      ; SIGCHLD-CELLS, UV3-TIERED-TESTS, xforms rule 3: raw searches
    "tools/unicode-tier2.lisp"          ; UV3-TIERED-TESTS: needles in its text
    "tools/rev-uri.lisp"                ; MEMO-CHECKS: the first `(defun ...' in its text
    "tools/reltable.lisp" "tools/literate-server.lisp" ; ONTOLOGY-TERMS READ-DECLARED: first match in text
    "tools/changeset.lisp" "tools/outcome-graph.lisp"  ; ONTOLOGY-TERMS FROM-TEXT: terms in any text
    "src/xslt/static-exclusion.lisp"    ; static-expression-guard SOURCE-ORDER-PROBLEMS, the echo guard
    "tools/perf-ratchet.lisp" "test/source-parse-tests.lisp") ; %SBCL-LAUNCH-FORMS' allowed heads
  "Files whose comments a blocking suite reads in ways no line shape states
   (the first occurrence of a string, a form's head with the comments above
   it): any comment change in one is DIFFERENT. So is one in a GENERATED file
   (its first twelve lines declare it: ontology-freshness compares it byte for
   byte with its generator's output) and in a .lisp file tangled from a
   sibling .xhtml (literate-parity).")

(defun w3c-test-id-p (line)
  "Whether LINE holds `W3C ' then an id the citation extractor takes for a
   test id (FIND-TEST-ID-REFS, LIKELY-TEST-ID-P): letters, digits, `-' and
   `_', with a digit or a `-', not `test-id'; `W3C' not preceded by a letter
   or digit. `W3C DAWG' is prose, not an id."
  (loop for at = (search "W3C " line) then (search "W3C " line :start2 (1+ at))
        while at
        thereis (and (or (zerop at) (not (alphanumericp (char line (1- at)))))
                     (let* ((j (+ at 4))
                            (end (or (position-if-not (lambda (c) (or (alphanumericp c) (find c "-_")))
                                                      line :start j)
                                     (length line)))
                            (id (subseq line j end)))
                       (and (plusp (length id))
                            (not (string-equal id "test-id"))
                            (or (find-if #'digit-char-p id) (find #\- id)))))))

(defun error-code-p (line)
  "Whether LINE holds a W3C error code as code-document's line scan finds
   one (CODE-OCCURRENCES): four capital letters, four digits, no letter or
   digit on either side."
  (loop for i from 0 to (- (length line) 8)
          thereis (and (or (zerop i) (not (alphanumericp (char line (1- i)))))
                       (every #'upper-case-p (subseq line i (+ i 4)))
                       (every #'digit-char-p (subseq line (+ i 4) (+ i 8)))
                       (or (= (+ i 8) (length line)) (not (alphanumericp (char line (+ i 8))))))))

(defun read-line-p (line)
  "Whether a comment LINE is one a blocking-gate suite reads: a marker of
   +COMMENT-MARKERS+, a shape of +SCANNER-SHAPES+, or a line that begins with
   an open paren. An ordinary parenthetical — `(see above)', `(defun g)' in
   prose — is none of them (internal record of 2026-12-15; internal record of 2026-12-15's clause took any open paren
   followed by a letter)."
  (or (some (lambda (m) (search m line)) +comment-markers+)
      (w3c-test-id-p line)
      (error-code-p line)
      (some (lambda (shape)
              (destructuring-bind (text &rest options) shape
                (let ((test (if (member :ci options) #'char-equal #'char=)))
                  (if (member :word options)
                      ;; TEXT as a word: no letter or digit on either side
                      (loop for at = (search text line :test test)
                              then (search text line :test test :start2 (1+ at))
                            while at
                              thereis (and (or (zerop at) (not (alphanumericp (char line (1- at)))))
                                           (let ((e (+ at (length text))))
                                             (or (= e (length line)) (not (alphanumericp (char line e)))))))
                      (search text line :test test)))))
            +scanner-shapes+)
      (let ((trimmed (string-left-trim '(#\Space #\Tab) line)))
        (and (plusp (length trimmed)) (char= (char trimmed 0) #\()))))

(defun read-comment-lines (text comments)
  "The comment lines of COMMENTS a blocking-gate suite reads, in order, each
   (INDEX LINE), so one moved to another form differs too; and every #| |#
   comment whole, (INDEX :BLOCK TEXT). A comment line is read when READ-LINE-P
   says so, or by its neighbours (the citation extractor reads two lines at
   once): the line BEFORE a line with a section sign (its prose can declare
   the specification the citation is of: DECLARED-REFERENCE-ACROSS-LINES),
   and the line AFTER one whose W3C test id is cut by the line's end."
  (let* ((raw (uiop:split-string text :separator '(#\Newline)))
         (raw (coerce raw 'vector))
         (section (string (code-char #xA7))))
    (flet ((line-of (pos) (count #\Newline text :end pos))
           (raw-line (i) (and (<= 0 i) (< i (length raw)) (aref raw i))))
      (loop for (index . node) in comments
            for body = (subseq text (sp "NODE-START" node) (sp "NODE-END" node))
            if (eq (sp "NODE-KIND" node) :block-comment)
              collect (list index :block body)
            else
              nconc (let* ((n (line-of (sp "NODE-START" node)))
                           (next (raw-line (1+ n)))
                           (prev (raw-line (1- n)))
                           (context (or (and next (search section next))
                                        (and prev (search "W3C " prev)
                                             (let ((e (string-right-trim '(#\Space #\Tab #\Return) prev)))
                                               (and (plusp (length e)) (char= (char e (1- (length e))) #\-)))))))
                      (loop for line in (lines body)
                            when (or context (read-line-p line)) collect (list index line)))))))

(defun judge-text (old new)
  "NIL when NEW differs from OLD only where no blocking-gate suite looks (the
   file header's rule), else the first reason it does not, a string."
  (let* ((a (sp "PARSE-SOURCE" old)) (b (sp "PARSE-SOURCE" new))
         (fa (sp "SOURCE-FORMS" a)) (fb (sp "SOURCE-FORMS" b))
         (ca (comments fa)) (cb (comments fb)))
    (flet ((differ (x y)
             ;; the 1-based position of the first difference of X and Y
             (unless (equal x y) (1+ (or (mismatch x y :test #'equal) 0)))))
      (or (and (or (sp "CHECK-READING" a) (sp "CHECK-READING" b))
               "a version does not read to its end")
          (let ((i (differ (mapcar (lambda (f) (shape f old)) (remove-if #'comment-p fa))
                           (mapcar (lambda (f) (shape f new)) (remove-if #'comment-p fb)))))
            (and i (format nil "its read forms differ at top-level form ~d (a docstring is a read form)" i)))
          (let ((i (differ (code-lines old ca) (code-lines new cb))))
            (and i (format nil "its code's layout differs (code line ~d, comments and blank lines aside)" i)))
          (let* ((x (read-comment-lines old ca)) (y (read-comment-lines new cb))
                 (i (differ x y)))
            (and i (let ((line (or (nth (1- i) y) (nth (1- i) x))))
                     (format nil "a comment a blocking-gate suite reads changed: ~s"
                             (if (eq (second line) :block) "#| ... |#" (second line))))))))))

(defparameter +phrase-lists+
  '(("tools/dynamic-evaluation-guard.lisp" "+DOCSTRING-ECHOES+"))
  "Lists of (SOURCE-FILE PHRASE ...) a blocking suite checks are IN a source
   file's text, comments included (dynamic-evaluation-guard's docstring
   echoes: `the few phrases the engine's own comments repeat'). Read from the
   judge's tree at run time; a change that drops such a phrase from its file
   is DIFFERENT (PHRASE-DROPPED).")

(defun phrase-pairs (root)
  "Every (PATH PHRASE) of +PHRASE-LISTS+ as ROOT's sources hold them: each
   list's value read by the comment-preserving reader, its string literals
   taken in pairs."
  (loop for (file name) in +phrase-lists+
        for path = (merge-pathnames file root)
        when (probe-file path)
          nconc (let* ((text (uiop:read-file-string path :external-format :utf-8))
                       (form (find-if (lambda (f)
                                        (let ((ks (remove-if #'comment-p (sp "NODE-CHILDREN" f))))
                                          (and (second ks) (string-equal (or (sp "NODE-NAME" (second ks)) "") name))))
                                      (sp "SOURCE-FORMS" (sp "PARSE-SOURCE" text))))
                       (strings '()))
                  (when form
                    (labels ((walk (k)
                               (cond ((comment-p k))
                                     ((eq (sp "NODE-KIND" k) :string)
                                      (push (read-from-string (subseq text (sp "NODE-START" k) (sp "NODE-END" k))) strings))
                                     (t (mapc #'walk (sp "NODE-CHILDREN" k))))))
                      ;; the value only: the form's third child (its docstring is the fourth)
                      (walk (third (remove-if #'comment-p (sp "NODE-CHILDREN" form))))))
                  (loop for (p phrase) on (nreverse strings) by #'cddr collect (list p phrase)))))

(defun read-line-p-shape (text word)
  "Whether TEXT holds WORD, case aside, with no letter or digit on either side."
  (loop for at = (search word text :test #'char-equal)
          then (search word text :test #'char-equal :start2 (1+ at))
        while at
          thereis (and (or (zerop at) (not (alphanumericp (char text (1- at)))))
                       (let ((e (+ at (length word))))
                         (or (= e (length text)) (not (alphanumericp (char text e))))))))

(defun file-read-whole (path text root)
  "Why PATH's comments are read whole by a blocking suite (+COMMENT-READ-FILES+,
   a generated file, a literate tangle), a string, or NIL. TEXT is its old
   version; ROOT the judge's tree."
  (cond ((member path +comment-read-files+ :test #'string=)
         "its comments are read whole by a blocking suite (+COMMENT-READ-FILES+)")
        ((let ((head (subseq text 0 (let ((at 0))
                                      (dotimes (k 12 at)
                                        (setf at (or (position #\Newline text :start (min (1+ at) (length text)))
                                                     (length text))))))))
           (some (lambda (m) (read-line-p-shape head m))
                 '("do not hand-edit" "do not edit" "hand-edits will be overwritten" "generated by")))
         "a generated file (ontology-freshness compares it with its generator's output)")
        ((and root (probe-file (merge-pathnames (concatenate 'string (subseq path 0 (- (length path) 5)) ".xhtml")
                                                (uiop:ensure-directory-pathname root))))
         "a literate tangle (literate-parity compares it with its .xhtml)")))

(defun main (&key root repo pairs (stream *standard-output*))
  "One GATE-INERT line per `OLD NEW PATH' line of the file PAIRS, the blobs
   read from REPO, the reader loaded from ROOT. A blob that cannot be read,
   or an error judging it, is DIFFERENT, named; so is a change that drops a
   phrase of +PHRASE-LISTS+ from its file."
  (load-reader (uiop:ensure-directory-pathname root))
  (let ((phrases (ignore-errors (phrase-pairs (uiop:ensure-directory-pathname root)))))
    (dolist (line (lines (uiop:read-file-string pairs)))
      (destructuring-bind (old new &rest path) (uiop:split-string line :separator '(#\Space))
        (let* ((path (format nil "~{~a~^ ~}" path))
               (why (handler-case
                        (flet ((blob (sha)
                                 (uiop:run-program (list "git" "-C" repo "cat-file" "blob" sha)
                                                   :output :string :external-format :utf-8)))
                          (let ((a (blob old)) (b (blob new)))
                            (or (file-read-whole path a root)
                                (judge-text a b)
                                (let ((p (loop for (f phrase) in phrases
                                               thereis (and (string= f path) (search phrase a)
                                                            (not (search phrase b)) phrase))))
                                  (and p (format nil "a phrase a blocking suite requires in its text is gone: ~s" p))))))
                      (error (e) (format nil "it could not be judged: ~a" e)))))
          (if why
              (format stream "~&GATE-INERT DIFFERENT ~a: ~a~%" path why)
              (format stream "~&GATE-INERT SAME ~a~%" path)))))))

(defparameter +scanners+
  '(("test/discipline-guards.lisp" "DEFPARAMETER" "+DISCHARGE-HANDLER-SHAPES+" :strings)
    ("test/discipline-guards.lisp" "DEFUN" "COUNT-DISCHARGE-HANDLERS" (:uses "+DISCHARGE-HANDLER-SHAPES+"))
    ("test/discipline-guards.lisp" "DEFUN" "%TYPE-SPELLING-SCAN" :paren-led)
    ("test/discipline-guards.lisp" "DEFUN" "%DIRECT-LOAD-SCAN" :regex)
    ("test/discipline-guards.lisp" "DEFUN" "%ENCAPSULATION-SCAN" :regex)
    ("test/discipline-guards.lisp" "DEFUN" "%ENCAPSULATION-FILE-NICKNAMES" :paren-led :regex)
    ("src/spec-cohesion/extract.lisp" "DEFUN" "FIND-FRAGMENT-REFS" (:literal "spec:"))
    ("src/spec-cohesion/extract.lisp" "DEFUN" "FIND-GRAMMAR-ANCHORS" (:literal "@grammar/"))
    ("src/spec-cohesion/extract.lisp" "DEFUN" "FIND-TEST-ID-REFS" (:literal "W3C " "W3C test-1"))
    ("src/spec-cohesion/extract.lisp" "DEFUN" "IN-PACKAGE-LINE-PACKAGE" :paren-led)
    ("test/owned-unicode-tests.lisp" "DEFUN" "NUMBERING-CELLS" :paren-led)
    ("test/owned-unicode-tests.lisp" "DEFUN" "SEARCH-SITE-P" (:literal "sb-unicode:" "sb-unicode:casefold"))
    ("tools/dynamic-evaluation-guard.lisp" "DEFPARAMETER" "+DOCSTRING-ECHOES+" (:uses "src/"))
    ("test/engine-gaps.lisp" "DEFUN" "PLAN-0827-READING-CALLS" :regex)
    ("tools/fn40-check.lisp" "DEFUN" "CHECK-HTML-FRONT-DOOR" (:literal "html5-parser:"))
    ("tools/static-expression-guard.lisp" "DEFPARAMETER" "+ORDERED-MACROS+"
     (:literal "with-static-expression" "(with-static-expression x")
     (:literal "with-static-namespaces" "(defmacro with-static-namespaces"))
    ("tools/spec-code-conformance.lisp" "DEFUN" "EMBEDDED-CODE-SITE-P" (:literal "eval-error \"" "eval-error \"XPTY0004"))
    ("xforms/test/separation.lisp" "DEFPARAMETER" "+COUPLING-TEXT-PATTERN+" :regex-strings)
    ("xforms/test/separation.lisp" "DEFUN" "RULE-3-IF-ARG-VIOLATIONS" :paren-led))
  "The blocking suites' scanners that read comment text, each (FILE TYPE NAME
   HOW...): where its patterns are and how SCANNER-CHECK reads them —
   :STRINGS every string literal of the form but its docstring; :REGEX the
   string literals inside each CREATE-SCANNER call, joined, one sample per
   alternative; :PAREN-LED the literals that begin with `('; (:LITERAL S) S
   must be one of its literals; (:USES NAME) the form must still name NAME
   (its patterns are NAME's). Every pattern read must be one READ-LINE-P
   takes for read. The scanners that read comments only where they cannot
   be — a column-0 paren (boundary-control, %I2-SCAN's definitions,
   %LATE-BOUND-HOOK-SCAN), a line cut at `;' — are not listed: a comment
   change cannot reach them (internal record of 2026-12-15's record names each).")

(defun regex-samples (re)
  "One short string per top-level alternative of the regex RE that the
   alternative matches (a group's first branch, a quantified atom once or
   not at all, a class's first member), or :ANCHORED for an alternative that
   matches only at a line's start — which a `;' comment line, or a trailing
   comment, never is."
  (let ((i 0) (n (length re)))
    (labels ((peek () (and (< i n) (char re i)))
             (next () (prog1 (char re i) (incf i)))
             (class-sample ()
               ;; after `[': to the matching `]'
               ;; members kept as ranges (LO . HI): `a-z' one range, `\s' a blank
               (let ((negated (and (eql (peek) #\^) (next))) (first nil) (ranges '()))
                 (loop for c = (next)
                       until (and (char= c #\]) (or first ranges))
                       do (let ((m (if (char= c #\\)
                                       (let ((e (next))) (case e (#\s #\Space) (#\d #\0) (#\w #\a) (t e)))
                                       c)))
                            (if (and (eql (peek) #\-) (< (1+ i) n) (char/= (char re (1+ i)) #\]))
                                (progn (next) (push (cons m (next)) ranges))
                                (push (cons m m) ranges))
                            (unless first (setf first m))))
                 (if negated
                     (or (find-if-not (lambda (c) (some (lambda (r) (char<= (car r) c (cdr r))) ranges))
                                      " xa_0Z")
                         #\x)
                     first)))
             (atom* ()
               (let ((c (next)))
                 (case c
                   (#\\ (let ((e (next)))
                          (case e (#\s " ") (#\S "x") (#\d "0") (#\D "x") (#\w "a") (#\W " ")
                            ((#\b #\B) "") (t (string e)))))
                   (#\[ (string (class-sample)))
                   (#\. "x")
                   ((#\^ #\$) "")
                   (#\( (let ((look (and (eql (peek) #\?)
                                         (progn (next)
                                                (let ((k (next)))
                                                  (if (char= k #\<) (progn (next) t) (member k '(#\= #\!))))))))
                          (let ((branches (alternatives)))
                            (next)          ; the `)'
                            (if look "" (first branches)))))
                   (t (string c)))))
             (sequence* ()
               (with-output-to-string (s)
                 (loop while (and (peek) (not (member (peek) '(#\| #\)))))
                       do (let ((a (atom*)))
                            (case (peek)
                              ((#\? #\*) (next) (setf a ""))
                              (#\+ (next))
                              (#\{ (loop until (char= (next) #\}))))
                            (when (eql (peek) #\?) (next)) ; a lazy quantifier
                            (write-string a s)))))
             (alternatives ()
               (loop collect (sequence*)
                     while (eql (peek) #\|)
                     do (next))))
      ;; the top level, each alternative's anchoring read from its text
      (let ((starts (list 0)) (depth 0) (j 0))
        (loop while (< j n)
              do (case (char re j)
                   (#\\ (incf j))
                   (#\[ (loop do (incf j) until (or (>= j n) (char= (char re j) #\]))))
                   (#\( (incf depth))
                   (#\) (decf depth))
                   (#\| (when (zerop depth) (push (1+ j) starts))))
                 (incf j))
        (let ((samples (alternatives)))
          (loop for s in samples
                for start in (reverse starts)
                collect (if (and (< start n) (char= (char re start) #\^)) :anchored s)))))))

(defun scanner-check (&key root (stream *standard-output*))
  "Each scanner of +SCANNERS+ read from ROOT: its form is there, and every
   pattern its HOW reads is one READ-LINE-P takes for read on a comment line
   (`;; ' and the pattern). Prints each failure; (values PASS FAIL)."
  (load-reader (uiop:ensure-directory-pathname root))
  (let ((pass 0) (fail 0) (texts (make-hash-table :test #'equal)))
    (labels ((cell (ok fmt &rest args)
               (if ok (incf pass)
                   (progn (incf fail) (format stream "~&  [gate-inert FAIL] ~?~%" fmt args))))
             (kids (node) (remove-if #'comment-p (sp "NODE-CHILDREN" node)))
             (name (node) (and node (sp "NODE-NAME" node)))
             (strings (node text &optional skip)
               ;; every string literal under NODE but SKIP, as its value
               (let ((out '()))
                 (labels ((walk (k)
                            (cond ((eq k skip))
                                  ((eq (sp "NODE-KIND" k) :string)
                                   (push (read-from-string (subseq text (sp "NODE-START" k) (sp "NODE-END" k))) out))
                                  (t (mapc #'walk (kids k))))))
                   (walk node))
                 (nreverse out)))
             (scanner-strings (node text)
               ;; the literals inside each CREATE-SCANNER call, joined per call
               (let ((out '()))
                 (labels ((walk (k)
                            (let ((ks (kids k)))
                              (if (and ks (equal (name (first ks)) "CREATE-SCANNER"))
                                  (push (format nil "~{~a~}" (strings k text)) out)
                                  (mapc #'walk ks)))))
                   (walk node))
                 (nreverse out)))
             (flagged (pattern) (read-line-p (concatenate 'string ";; " pattern))))
      (dolist (entry +scanners+)
        (destructuring-bind (file type fname &rest hows) entry
          (let* ((text (or (gethash file texts)
                           (setf (gethash file texts)
                                 (uiop:read-file-string (merge-pathnames file root) :external-format :utf-8))))
                 (form (find-if (lambda (f)
                                  (let ((ks (and (not (comment-p f)) (kids f))))
                                    (and (string-equal (or (name (first ks)) "") type)
                                         (string-equal (or (name (second ks)) "") fname))))
                                (sp "SOURCE-FORMS" (sp "PARSE-SOURCE" text))))
                 (ks (and form (kids form)))
                 (doc (let ((d (fourth ks)))
                        (and d (eq (sp "NODE-KIND" d) :string)
                             (or (member type '("DEFPARAMETER" "DEFVAR") :test #'string-equal)
                                 (nthcdr 4 ks))
                             d)))
                 (all (and form (strings form text doc))))
            (cell form "~a ~a ~a is not in ~a: the scanner moved or was renamed — read it again and update +SCANNERS+"
                  file type fname file)
            (when form
              (dolist (how hows)
                (cond ((eq how :strings)
                       (dolist (p all)
                         (cell (flagged (string-right-trim " " p)) "~a's pattern ~s is not in +SCANNER-SHAPES+" fname p)))
                      ((eq how :paren-led)
                       (dolist (p (remove-if-not (lambda (p) (and (plusp (length p)) (char= (char p 0) #\())) all))
                         (cell (flagged p) "~a's pattern ~s is not in +SCANNER-SHAPES+" fname p)))
                      ((member how '(:regex :regex-strings))
                       ;; :REGEX-STRINGS: every literal (the docstring aside)
                       ;; is a regex, kept as a value and matched elsewhere
                       (dolist (re (if (eq how :regex) (scanner-strings form text) all))
                         (dolist (s (regex-samples re))
                           (cell (or (eq s :anchored) (flagged s))
                                 "~a's regex alternative matching ~s is not in +SCANNER-SHAPES+ (regex ~s)" fname s re))))
                      ((eq (first how) :literal)
                       (cell (member (second how) all :test #'string=)
                             "~a no longer holds ~s: read it again" fname (second how))
                       ;; (:LITERAL S SAMPLE): SAMPLE is what S begins in a
                       ;; match (a prefix the scanner reads only before an id)
                       (cell (flagged (or (third how) (second how)))
                             "~a's pattern ~s is not read" fname (or (third how) (second how))))
                      ((eq (first how) :uses)
                       (cell (search (string-upcase (second how)) (string-upcase (subseq text (sp "NODE-START" form) (sp "NODE-END" form))))
                             "~a no longer uses ~a: read it again" fname (second how)))))))))
      (values pass fail))))
