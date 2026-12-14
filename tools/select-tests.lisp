;;;; select-tests.lisp — which conformance sets a change can reach.
;;;;
;;;; THE OBSERVATION THIS IS BUILT ON.
;;;;
;;;; Both conformance corpora are already partitioned by the unit of
;;;; change. QT3 names its sets after the functions they test —
;;;; `fn/abs`, `op/divide-yearMonthDuration`, `map/get` — and XSLT30TS
;;;; names many of its sets after instructions — `for-each`, `choose`,
;;;; `analyze-string`. So a changed `fn:|abs|` selects `fn/abs` by
;;;; construction, with no coverage instrumentation and no new data
;;;; structure to maintain.
;;;;
;;;; TWO RULES, both learned the expensive way in this repo.
;;;;
;;;; 1. DERIVE THE MAPPING, NEVER MAINTAIN IT. A hand-kept list of
;;;;    "which tests matter" is the same kind of artifact as the QT3
;;;;    gate's set list (narrower than the engine's reach; hid 139
;;;;    failures) and the XSLT driver's assertion whitelist (missing
;;;;    the assertion used by 62% of the suite). Both looked fine.
;;;;    Everything here is read from the source and the catalogs at
;;;;    the moment it is asked.
;;;;
;;;; 2. OVER-SELECT, NEVER UNDER-SELECT. A change anywhere in
;;;;    src/fn/string.lisp selects every set named after a function
;;;;    that file defines, not just the one whose lines moved.
;;;;    Selecting too much costs seconds; selecting too few produces
;;;;    false confidence, which is the failure mode this repo has paid
;;;;    for twice.
;;;;
;;;; AND THE STANDING LIMIT: this is the INNER LOOP, not the arbiter.
;;;; It answers "did I obviously break something" in seconds. A change
;;;; is still not done until the gate is green — a selection reflects
;;;; what the code reaches TODAY, and the change may have made it
;;;; reach somewhere new. When nothing maps, this says so and tells
;;;; you to run the gate; it never returns an empty selection as
;;;; though that were good news.

(defpackage #:select-tests
  (:use #:cl)
  (:export #:changed-files #:selection-for #:selection-for-files
           #:report #:run-selected #:self-check))

(in-package #:select-tests)

(defparameter *repo*
  (asdf:system-source-directory :cl-xml-vocabularies))

;;; ===================================================================
;;; What changed
;;; ===================================================================

(defun git (&rest args)
  (let ((output (with-output-to-string (s)
                  (uiop:run-program (append '("git" "-C") (list (namestring *repo*))
                                            args)
                                    :output s :ignore-error-status t))))
    (remove "" (uiop:split-string output :separator '(#\Newline)) :test #'equal)))

(defun changed-files (&key (against nil))
  "Source files changed in the working tree, or against a git ref.

   Unstaged, staged and untracked all count: the point is what YOU
   changed, and a file's staging state says nothing about whether it
   can break a test."
  (remove-if-not
   (lambda (path) (and (search ".lisp" path) (search "src/" path)))
   (if against
       (git "diff" "--name-only" against)
       (append (git "diff" "--name-only")
               (git "diff" "--name-only" "--cached")
               (git "ls-files" "--others" "--exclude-standard")))))

;;; ===================================================================
;;; What those files define
;;; ===================================================================

(defun file-text (path)
  (let ((full (merge-pathnames path *repo*)))
    (when (probe-file full)
      (with-open-file (in full :external-format :utf-8)
        (let ((text (make-string (file-length in))))
          (subseq text 0 (read-sequence text in)))))))

(defun definition-head-p (text pos)
  "Is POS the start of a `(def...` form?"
  (and (< (+ pos 4) (length text))
       (string= "(def" text :start2 pos :end2 (+ pos 4))))

(defun defined-vocabulary-names (text)
  "Names DEFINED as `prefix:|local|` — any definition form.

   Every definition form, not just DEFUN: `fn:|abs|` is a DEFGENERIC,
   and scanning only for DEFUN silently missed it. That is this tool's
   whole failure mode — it does not break loudly, it just stops
   selecting something and stays green — so the scan is deliberately
   indiscriminate about the head and precise about the name.

   Scanned rather than READ: the file may not COMPILE right now, being
   mid-change is the premise, and a selector that needs valid input is
   useless exactly when it is wanted."
  (let ((names nil) (start 0) (limit (length text)))
    (loop
      (let ((hit (search "(def" text :start2 start)))
        (unless hit (return))
        (setf start (1+ hit))
        (when (definition-head-p text hit)
          ;; skip the head word, then whitespace, then read the name
          (let* ((head-end (or (position-if
                                (lambda (c) (member c '(#\Space #\Tab #\Newline)))
                                text :start hit)
                               limit))
                 (name-start (or (position-if-not
                                  (lambda (c) (member c '(#\Space #\Tab #\Newline)))
                                  text :start head-end)
                                 limit)))
            (when (< name-start limit)
              (let* ((bar (position #\| text :start name-start))
                     (colon (position #\: text :start name-start
                                          :end (min (or bar limit) limit))))
                ;; the vertical bar must sit immediately after the colon,
                ;; and both within this name token
                (when (and bar colon (= bar (1+ colon))
                           (< bar (+ name-start 24)))
                  (let ((end (position #\| text :start (1+ bar))))
                    (when end
                      (pushnew (cons (subseq text name-start colon)
                                     (subseq text (1+ bar) end))
                               names :test #'equal))))))))))
    (nreverse names)))

(defun definition-name-components (text)
  "Hyphen-delimited components of the names this file DEFINES.

   `(defun key-or-id-contains-p …)` yields key, or, id, contains — and
   that is how a file about key patterns reaches the `key` test-set:
   the word is in a FUNCTION NAME, never in the `(:key` form the first
   version looked for.

   Definitions only, not every identifier. Scanning all identifiers
   selected 65 of the 234 XSLT30 sets — over-selection so broad the
   inner loop would cost more than the arbiter it exists to avoid.
   `OVER-SELECT, NEVER UNDER-SELECT` is a rule about correctness, and
   it is worthless if obeying it makes the tool too slow to run: a
   selection nobody waits for is a selection nobody makes."
  (let ((words nil) (start 0))
    (loop
      (let ((hit (search "(def" text :start2 start)))
        (unless hit (return))
        (setf start (1+ hit))
        ;; skip the defining form, take the name that follows
        (let* ((head-end (or (position #\Space text :start hit) (length text)))
               (name-start (or (position-if-not
                                (lambda (c) (member c '(#\Space #\Tab #\Newline #\())) 
                                text :start head-end)
                               (length text)))
               (name-end (or (position-if
                              (lambda (c) (not (or (alphanumericp c)
                                                   (member c '(#\- #\* #\/ #\%)))))
                              text :start name-start)
                             (length text))))
          (when (< name-start name-end)
            (dolist (word (uiop:split-string
                           (string-downcase (subseq text name-start name-end))
                           :separator "-*/%"))
              (when (> (length word) 2) (pushnew word words :test #'equal)))))))
    words))

(defun mentioned-instructions (text)
  "Test-set names this file plausibly reaches.

   Both the `(:for-each` instruction forms AND identifier components,
   because an XSLT engine file names what it handles in its FUNCTION
   NAMES at least as often as in its dispatch keywords."
  (let ((names nil) (start 0))
    (loop
      (let ((hit (search "(:" text :start2 start)))
        (unless hit (return))
        (setf start (+ hit 2))
        (let ((end (position-if-not (lambda (c) (or (alpha-char-p c) (char= c #\-)))
                                    text :start start)))
          (when (and end (> end start))
            (pushnew (string-downcase (subseq text start end)) names :test #'equal)))))
    (union names (definition-name-components text) :test #'equal)))

;;; ===================================================================
;;; The catalogs — read, not remembered
;;; ===================================================================

(defun qt3-set-names ()
  "Every QT3 set on disk, as `fn/abs` style names."
  (let ((root (ignore-errors
               (funcall (find-symbol "QT3-PATH" "CL-XML-VOCABULARIES/TEST") ""))))
    (when root
      (loop for subdir in '("fn" "op" "map" "array" "math" "prod")
            append (loop for file in (directory
                                      (merge-pathnames
                                       (format nil "~a/*.xml" subdir) root))
                         collect (format nil "~a/~a" subdir (pathname-name file)))))))

(defun xslt30-set-names ()
  (ignore-errors
   (mapcar #'car (funcall (find-symbol "PARSE-CATALOG" "CL-XML-VOCABULARIES/TEST")))))

;;; ===================================================================
;;; The selection
;;; ===================================================================

(defstruct selection
  files            ; source files that changed
  qt3              ; QT3 set names to run
  xslt30           ; XSLT30 set names to run
  unmapped)        ; changed files nothing could be derived from

(defun source-module (file)
  "The `src/<module>/` a file lives in, or NIL."
  (let ((pos (search "src/" file)))
    (when pos
      (let* ((rest (subseq file (+ pos 4)))
             (slash (position #\/ rest)))
        (when slash (subseq rest 0 slash))))))

(defun split-on-hyphen (string)
  (loop with start = 0
        for pos = (position #\- string :start start)
        collect (subseq string start pos)
        while pos do (setf start (1+ pos))))

(defun module-named-sets (module available)
  "Sets carrying MODULE as a hyphen-delimited component of their name.

   The third derivation, added 2026-08-12 after a regex-backend change
   selected NOTHING and cost a full 379 s arbiter run to learn it was
   wrong. `src/regex/` reaches `regex`, `regex-classes`, `regex-syntax`
   and `regex-syntax-xslt20`; exact-equality matching saw none of them.

   Component matching, not substring: `map` must not select every set
   with `map` inside a longer word. And the breadth is measured, not
   hoped for — across all 36 modules this rule names 12 sets total, so
   it cannot become the whole-suite over-selection the header warns
   about. Re-measure it if the suite grows."
  (when module
    (remove-if-not
     (lambda (set)
       (member module (split-on-hyphen set) :test #'string-equal))
     available)))

(defun selection-for (&key (against nil))
  (selection-for-files (changed-files :against against)))

(defun selection-for-files (files)
  "The selection for an explicit file list.

   Split out from SELECTION-FOR so the mapping can be tested without a
   git working tree: a property about `src/fn/abs.lisp selects fn/abs`
   should not depend on what happens to be uncommitted today."
  (let* ((qt3-available (qt3-set-names))
         (xslt-available (xslt30-set-names))
         (qt3 nil) (xslt nil) (unmapped nil))
    (dolist (file files)
      (let ((text (file-text file))
            (before (+ (length qt3) (length xslt))))
        (when text
          ;; fn:/map:/array:/op: definitions -> same-named QT3 sets.
          (dolist (entry (defined-vocabulary-names text))
            (let* ((prefix (car entry))
                   (local (cdr entry))
                   (subdir (cond ((string= prefix "fn") "fn")
                                 ((string= prefix "op") "op")
                                 ((string= prefix "xmap") "map")
                                 ((string= prefix "xarray") "array")
                                 (t nil))))
              (when subdir
                (let ((name (format nil "~a/~a" subdir local)))
                  (when (member name qt3-available :test #'equal)
                    (pushnew name qt3 :test #'equal))))))
          ;; XSLT instruction handling -> same-named XSLT30 sets. Only
          ;; for files that plausibly implement instructions; every
          ;; file contains keywords, and matching all of them would
          ;; select the whole suite and mean nothing.
          (when (search "src/xslt/" file)
            (dolist (keyword (mentioned-instructions text))
              (when (member keyword xslt-available :test #'equal)
                (pushnew keyword xslt :test #'equal))))
          ;; The module a file lives in -> sets named after that module.
          (let ((module (source-module file)))
            (dolist (name (module-named-sets module xslt-available))
              (pushnew name xslt :test #'equal))
            (dolist (name (module-named-sets module qt3-available))
              (pushnew name qt3 :test #'equal)))
          (when (= before (+ (length qt3) (length xslt)))
            (push file unmapped)))))
    (make-selection :files files :qt3 (sort qt3 #'string<)
                    :xslt30 (sort xslt #'string<)
                    :unmapped (nreverse unmapped))))

(defun report (&key (against nil) (stream *standard-output*))
  (let ((s (selection-for :against against)))
    (format stream "~&~%=========================================~%")
    (format stream "  Test selection for ~D changed file~:P~%"
            (length (selection-files s)))
    (format stream "=========================================~%")
    (dolist (f (selection-files s)) (format stream "~&  changed  ~a~%" f))
    (format stream "~&~%  QT3 sets    (~D): ~{~a~^ ~}~%"
            (length (selection-qt3 s)) (selection-qt3 s))
    (format stream "~&  XSLT30 sets (~D): ~{~a~^ ~}~%"
            (length (selection-xslt30 s)) (selection-xslt30 s))
    (when (selection-unmapped s)
      (format stream "~&~%  NOTHING MAPPED from:~{~%    ~a~}~%"
              (selection-unmapped s))
      (format stream "~&  These reach code no set is named after — the engine core,~%")
      (format stream "~&  the parser, the evaluator. There is no shortcut for them:~%")
      (format stream "~&  run the gate.~%"))
    (when (and (null (selection-qt3 s)) (null (selection-xslt30 s)))
      (format stream "~&~%  NO SELECTION. This is not a pass — it means the change~%")
      (format stream "~&  cannot be narrowed and the gate is the only answer.~%"))
    s))

(defun run-selected (&key (against nil) (verbose nil))
  "Run the selected sets. Returns (values pass fail)."
  (let ((s (report :against against))
        (pass 0) (fail 0))
    (dolist (name (selection-qt3 s))
      (multiple-value-bind (run p f skip)
          (funcall (find-symbol "RUN-QT3-TEST-SET" "CL-XML-VOCABULARIES/TEST")
                   (format nil "~a.xml" name) :verbose verbose)
        (declare (ignore run skip))
        (incf pass p) (incf fail f)
        (format t "~&  qt3    ~34a ~4D pass ~4D fail~:[~;  <<<~]~%" name p f (plusp f))
        (finish-output)))
    (dolist (name (selection-xslt30 s))
      (multiple-value-bind (run p f skip)
          (funcall (find-symbol "RUN-XSLT30-TEST-SET" "CL-XML-VOCABULARIES/TEST")
                   name :verbose verbose)
        (declare (ignore run skip))
        (incf pass p) (incf fail f)
        (format t "~&  xslt30 ~34a ~4D pass ~4D fail~:[~;  <<<~]~%" name p f (plusp f))
        (finish-output)))
    (format t "~&~%  SELECTED TOTAL: ~D pass, ~D fail~%" pass fail)
    (format t "~&  Reminder: a green selection is not a green gate.~%")
    (finish-output)
    (values pass fail)))

;;; ===================================================================
;;; The property this tool has to satisfy
;;; ===================================================================

(defun self-check (&key (stream *standard-output*))
  "Returns (values pass fail).

   The properties are chosen against the way this KIND of tool fails.
   A selector does not break loudly — it quietly stops selecting
   something, and everything still looks green. So:

     * a file defining a function with a same-named set MUST select
       that set — the whole premise, checked rather than assumed;
     * a selection may only name sets that EXIST — a typo'd or stale
       name would silently select nothing;
     * a file that maps to nothing must be REPORTED as unmapped, not
       dropped. Silence is the dangerous answer: it is
       indistinguishable from `nothing to run`."
  (let ((pass 0) (fail 0))
    (flet ((check (ok label)
             (if ok (incf pass)
                 (progn (incf fail) (format stream "~&  x  ~a~%" label)))))
      ;; 1. The premise.
      (dolist (probe '(("src/fn/abs.lisp" . "fn/abs")
                       ("src/fn/boolean.lisp" . "fn/boolean")
                       ("src/fn/string.lisp" . "fn/string-join")))
        (let ((s (selection-for-files (list (car probe)))))
          (check (member (cdr probe) (selection-qt3 s) :test #'equal)
                 (format nil "~a should select ~a, selected ~a"
                         (car probe) (cdr probe) (selection-qt3 s)))))
      ;; 2. Every selected name exists.
      (let* ((available (qt3-set-names))
             (s (selection-for-files
                 (list "src/fn/abs.lisp" "src/fn/string.lisp" "src/map/functions.lisp"))))
        (check (every (lambda (n) (member n available :test #'equal))
                      (selection-qt3 s))
               "every selected QT3 set must exist on disk"))
      ;; 3. Unmappable files are reported, not dropped.
      (let ((s (selection-for-files (list "src/eval/eval.lisp"))))
        (check (and (null (selection-qt3 s))
                    (member "src/eval/eval.lisp" (selection-unmapped s) :test #'equal))
               "an unmappable file must be reported as unmapped"))
      ;; 4. The module rule. Regression: a regex-backend change once
      ;;    selected NOTHING and cost a full arbiter run to learn it
      ;;    was the wrong change — set names were matched by exact
      ;;    equality, so `regex` never reached `regex-classes`.
      ;;    Pinned on src/text/ since 2026-09-24: src/regex/ left this
      ;;    repository for heddle, its own library, and a file that is
      ;;    not here selects nothing. src/text/ is the same shape — no
      ;;    set is called `text', and three carry it as a component.
      (let ((s (selection-for-files (list "src/text/owned-unicode.lisp"))))
        (dolist (expected '("expand-text" "unparsed-text" "unparsed-text-lines"))
          (check (member expected (selection-xslt30 s) :test #'equal)
                 (format nil "src/text/ should select ~a, selected ~a"
                         expected (selection-xslt30 s)))))
      ;; 5. And it must stay a component match. Substring matching
      ;;    would make short module names select half the suite.
      (check (null (module-named-sets "map" '("unmapped-thing" "mapping")))
             "module matching must be by component, not substring"))
    (format stream "~&  select-tests self-check: ~D pass, ~D fail~%" pass fail)
    (values pass fail)))
