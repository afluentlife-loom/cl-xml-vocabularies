;;;; tools/gate-readers.lisp -- which blocking-gate suites read a path
;;;; (internal record of 2026-12-15). data/gate-readers.sexp maps a PATH CLASS to the blocking
;;;; suites that read the files in it; tools/land.sh asks it which suites a
;;;; documentation fix's paths need, and runs only those on X (a TARGETED
;;;; re-gate, tools/land-regate.sh):
;;;;
;;;;   sbcl --non-interactive --load tools/gate-readers.lisp \
;;;;        --eval '(gate-readers:main :root "TREE/" :paths "FILE")'
;;;;
;;;; FILE holds one path per line; each answers one line, `GATE-READERS MAPPED
;;;; PATH LABEL,LABEL...' or `GATE-READERS UNMAPPED PATH: WHY'. A .lisp/.asd
;;;; path is never mapped (the gate-inert judge decides it, or a full gate).
;;;;
;;;; THE EVIDENCE. data/gate-readers-evidence.sexp, derived (DERIVE) from one
;;;; instrumented blocking run (the arm
;;;; internal record of 2026-12-15, as $ARMS
;;;; recording every file the image opens or lists and every program it
;;;; starts, under the outermost suite's label): for each blocking suite, the
;;;; tracked non-Lisp files it opened, the directories it listed and the
;;;; tree paths its child programs were given, a whole directory written D/**
;;;; when the suite opened every tracked non-Lisp file under D. Why a run and
;;;; not the suites' sources: most readers build their paths (MERGE-PATHNAMES
;;;; of a root and a fragment, a walk of a directory), which no literal names.
;;;; What it cannot see: a file a CHILD process opens by itself (the run's
;;;; command lines are kept, so a child given a tree path is counted).
;;;;
;;;; THE CHECK (CHECK, run by the land-fix suite): every map row names only
;;;; blocking suites; every evidence entry's suite is one the row of each
;;;; tracked file it reaches names (a file no row maps needs a full gate, so
;;;; it is not judged). A blocking suite added since the evidence was taken
;;;; is SAFE, not red (internal record of 2026-12-16): never traced, it is taken to read every
;;;; path, so MAIN adds it to every mapped path's suites (a
;;;; `GATE-READERS-UNTRACED' line first says which and why) and CHECK reports
;;;; it on one line, so the map still gets traced again.

(defpackage #:gate-readers
  (:use #:cl)
  (:export #:read-map #:row-for #:classify #:derive #:check #:main
           #:glob-match-p #:blocking-labels))

(in-package #:gate-readers)

(defparameter *map-file* "data/gate-readers.sexp")
(defparameter *evidence-file* "data/gate-readers-evidence.sexp")

(defun read-sexp (path)
  (with-open-file (in path :external-format :utf-8)
    (let ((*read-eval* nil) (*package* (find-package '#:gate-readers))) (read in))))

(defun read-map (root)
  "The map's rows, in order: each (PATTERN :SUITES (LABEL ...) :WHY TEXT)."
  (getf (read-sexp (merge-pathnames *map-file* root)) :classes))

(defun glob-match-p (pattern path)
  "Whether PATH (relative, `/'-separated) matches PATTERN: `**' any run of
   characters, `*' any run without a `/', a PATTERN ending in `/' the whole
   directory under it; any other character itself."
  (labels ((m (i j)
             (cond ((= i (length pattern)) (= j (length path)))
                   ((and (< (1+ i) (length pattern))
                         (char= (char pattern i) #\*) (char= (char pattern (1+ i)) #\*))
                    (loop for k from j to (length path) thereis (m (+ i 2) k)))
                   ((char= (char pattern i) #\*)
                    (loop for k from j to (length path)
                          thereis (m (1+ i) k)
                          while (and (< k (length path)) (char/= (char path k) #\/))))
                   ((= j (length path)) nil)
                   ((char= (char pattern i) (char path j)) (m (1+ i) (1+ j))))))
    (if (and (plusp (length pattern)) (char= (char pattern (1- (length pattern))) #\/))
        (eql 0 (search pattern path))
        (m 0 0))))

(defun lisp-path-p (path)
  (let ((dot (position #\. path :from-end t)))
    (and dot (member (subseq path (1+ dot)) '("lisp" "asd") :test #'string=))))

(defun row-for (rows path)
  "The first row whose pattern PATH matches, or NIL."
  (find-if (lambda (row) (glob-match-p (first row) path)) rows))

(defun classify (rows path)
  "(values SUITES NIL) for a mapped PATH, (values NIL WHY) for one that is not."
  (cond ((lisp-path-p path) (values nil "a Lisp file (the gate-inert judge decides it, or a full gate)"))
        (t (let ((row (row-for rows path)))
             (if row
                 (values (getf (rest row) :suites) nil)
                 (values nil "in no class of data/gate-readers.sexp"))))))

;;; ── the blocking suites ────────────────────────────────────────────────

(defun blocking-labels (root)
  "Every label of data/gate-shards.sexp's blocks but the :LAND-TIME ones."
  (let* ((table (read-sexp (merge-pathnames "data/gate-shards.sexp" root)))
         (land (getf table :land-time)))
    (loop for b in (getf table :blocks)
          unless (member (first b) land :test #'string=)
            append (copy-list (rest b)))))

(defun git-lines (root &rest args)
  (remove "" (uiop:split-string
              (uiop:run-program (list* "git" "-C" (namestring root) args)
                                :output :string :external-format :utf-8)
              :separator '(#\Newline))
          :test #'string=))

(defun tracked-data-files (root &optional (rev "HEAD"))
  "Every tracked file at REV that is not a .lisp/.asd file."
  (remove-if #'lisp-path-p (git-lines root "ls-tree" "-r" "--name-only" rev)))

;;; ── the evidence, from a trace ─────────────────────────────────────────

(defun split-tabs (line) (uiop:split-string line :separator '(#\Tab)))

(defun relative (tree path)
  "PATH under TREE (a namestring ending in `/') as a relative path, its `.'
   and `D/..' segments folded (`tools/../data/x' is `data/x'), else NIL."
  (and (eql 0 (search tree path)) (> (length path) (length tree))
       (let ((out '()))
         (dolist (seg (uiop:split-string (subseq path (length tree)) :separator '(#\/)))
           (cond ((string= seg "."))
                 ((and (string= seg "..") out) (pop out))
                 (t (push seg out))))
         (format nil "~{~a~^/~}" (nreverse out)))))

(defun directory-glob (rel)
  "A DIRECTORY pattern's relative namestring as a glob: `*.*' is `*'."
  (let ((g rel))
    (loop for at = (search "*.*" g) while at
          do (setf g (concatenate 'string (subseq g 0 at) "*" (subseq g (+ at 3)))))
    g))

(defun collapse (files tracked)
  "FILES (relative) as globs: a directory D whose every TRACKED file is in
   FILES becomes D/**, outermost first; the rest stay files."
  (let ((have (make-hash-table :test #'equal)) (out '()) (dirs (make-hash-table :test #'equal)))
    (dolist (f files) (setf (gethash f have) t))
    ;; each tracked file's ancestor directories, and whether all under it are read
    (dolist (f tracked)
      (loop for at = (position #\/ f) then (position #\/ f :start (1+ at))
            while at
            do (let ((d (subseq f 0 (1+ at))))
                 (unless (gethash f have) (setf (gethash d dirs) :partial))
                 (unless (gethash d dirs) (setf (gethash d dirs) :whole)))))
    (let ((covered (make-hash-table :test #'equal)))
      (dolist (f (sort (copy-list files) #'string<))
        (let ((top (loop for at = (position #\/ f) then (position #\/ f :start (1+ at))
                         while at
                         for d = (subseq f 0 (1+ at))
                         when (eq (gethash d dirs) :whole) return d)))
          (cond ((null top) (push f out))
                ((gethash top covered))
                (t (setf (gethash top covered) t) (push (concatenate 'string top "**") out))))))
    (nreverse out)))

(defun derive (&key trace tree root (rev "HEAD") (out (merge-pathnames *evidence-file* root))
                    reported (readers '()) extend)
  "Write the evidence from TRACE (the readers arm's lines; TREE
   the traced worktree's root namestring) for the files tracked at REV in
   ROOT: for each blocking label, its reads, collapsed (COLLAPSE).
   EXTEND, an earlier evidence file: a TARGETED trace of the suites the
   earlier one lacks (internal record of 2026-12-15 R2) is added to it — the earlier file's
   traced labels and their reads are kept where this trace did not see the
   label, and its load-time reads are kept beside this trace's."
  (let* ((tree (namestring (uiop:ensure-directory-pathname tree)))
         (blocking (blocking-labels root))
         (tracked (tracked-data-files root rev))
         (tracked-set (let ((h (make-hash-table :test #'equal))) (dolist (f tracked h) (setf (gethash f h) t))))
         (opens (make-hash-table :test #'equal))   ; label -> files
         (globs (make-hash-table :test #'equal))   ; label -> directory globs / child paths
         (traced (make-hash-table :test #'equal))
         (kept-reads (make-hash-table :test #'equal)) ; label -> EXTEND's reads, as written
         ;; tracked files opened outside every suite: by the image's loads
         ;; or the gate's own harness — every suite's input, never mapped
         (at-load '()))
    (with-open-file (in trace :external-format '(:utf-8 :replacement #\?))
      (loop for line = (read-line in nil) while line
            do (destructuring-bind (&optional label kind what &rest more) (split-tabs line)
                 (declare (ignore more))
                 (when (and label what (string= label "-") (string= kind "open"))
                   (let ((rel (relative tree what)))
                     (when (and rel (gethash rel tracked-set))
                       (pushnew rel at-load :test #'string=))))
                 (when (and label what (member label blocking :test #'string=))
                   (setf (gethash label traced) t)
                   (cond ((string= kind "open")
                          (let ((rel (relative tree what)))
                            (when (and rel (gethash rel tracked-set))
                              (pushnew rel (gethash label opens) :test #'string=))))
                         ((string= kind "directory")
                          (let ((rel (relative tree what)))
                            (when rel
                              (pushnew (directory-glob rel) (gethash label globs) :test #'string=))))
                         ((string= kind "run")
                          ;; a child given a tree path: an absolute one under
                          ;; the tree, or `REV:PATH', counted as reading it
                          ;; (a directory whole)
                          (dolist (tok (uiop:split-string what :separator '(#\Space)))
                            (let* ((colon (position #\: tok))
                                   (p (or (relative tree tok)
                                          (and colon (plusp colon) (< colon 64)
                                               (not (find #\/ tok :end colon))
                                               (subseq tok (1+ colon))))))
                              (when (and p (plusp (length p))
                                         (or (gethash p tracked-set)
                                             (let ((d (string-right-trim "/" p)))
                                               (some (lambda (f) (eql 0 (search (concatenate 'string d "/") f)))
                                                     tracked))))
                                (pushnew (if (gethash p tracked-set) p
                                             (concatenate 'string (string-right-trim "/" p) "/**"))
                                         (gethash label globs) :test #'string=))))))))))
    ;; a suite the run REPORTED is traced, whether or not it opened anything
    ;; (many open nothing); READERS adds (LABEL READ ...) the arm cannot see —
    ;; a child image's reads, found by reading its source
    (dolist (l reported) (when (member l blocking :test #'string=) (setf (gethash l traced) t)))
    (loop for (label . reads) in readers
          do (dolist (r reads) (pushnew r (gethash label globs) :test #'string=)))
    (when extend
      (let* ((earlier (read-sexp extend))
             (kept (remove-if (lambda (l) (gethash l traced)) (getf earlier :traced))))
        (dolist (f (getf earlier :at-load)) (pushnew f at-load :test #'string=))
        (dolist (l kept)
          (when (member l blocking :test #'string=)
            (setf (gethash l traced) t
                  (gethash l kept-reads) (rest (assoc l (getf earlier :reads) :test #'string=)))))))
    (with-open-file (o out :direction :output :if-exists :supersede :external-format :utf-8)
      (format o ";;;; data/gate-readers-evidence.sexp -- GENERATED by tools/gate-readers.lisp DERIVE~%~
                 ;;;; from one instrumented blocking run and one of the loads (the arm~%~
                 ;;;; internal record of 2026-12-15); never~%~
                 ;;;; edit it: trace again and derive. Each suite's reads of tracked non-Lisp~%~
                 ;;;; files: files, D/** for a directory it read whole, and the directory~%~
                 ;;;; patterns it listed. data/gate-readers.sexp is checked against it.~%")
      (when extend
        (format o ";;;; EXTENDED (DERIVE :EXTEND) by a targeted trace of the suites added~%~
                   ;;;; since; the other suites' reads are the earlier trace's.~%"))
      (let ((*print-right-margin* 100) (*package* (find-package '#:gate-readers)))
        (format o "(:traced-at ~s~% :traced ~s~% :not-run ~s~% :at-load~% (~{~s~^~%  ~})~% :reads~% (" rev
                (sort (loop for k being the hash-keys of traced collect k) #'string<)
                (sort (remove-if (lambda (l) (gethash l traced)) (copy-list blocking)) #'string<)
                (sort at-load #'string<))
        (dolist (label (sort (copy-list blocking) #'string<))
          (let ((reads (or (gethash label kept-reads)
                           (append (collapse (gethash label opens) tracked)
                                   (sort (copy-list (gethash label globs)) #'string<)))))
            (when reads
              (format o "~%  (~s~{~%   ~s~})" label reads))))
        (format o "))~%")))
    out))

(defun derive-traces (traces &key root (rev "HEAD") (out (merge-pathnames *evidence-file* root))
                                  results readers extend)
  "DERIVE over several TRACES, each (FILE TREE): the gate run's (the arm as
   $ARMS) and a load run's (the arm loaded before the gate, so the engine's
   and the tests' loads are seen). Each line's TREE is rewritten to the first
   trace's, the lines joined in a temporary file."
  (let ((tree (namestring (uiop:ensure-directory-pathname (second (first traces)))))
        (joined (uiop:tmpize-pathname (merge-pathnames "gate-readers-joined.tsv" (uiop:temporary-directory)))))
    (unwind-protect
         (progn
           (with-open-file (o joined :direction :output :if-exists :supersede :external-format :utf-8)
             (loop for (file from) in traces
                   for prefix = (namestring (uiop:ensure-directory-pathname from))
                   do (with-open-file (in file :external-format '(:utf-8 :replacement #\?))
                        (loop for line = (read-line in nil) while line
                              do (write-line (loop with at = (search prefix line)
                                                   while at
                                                   do (setf line (concatenate 'string (subseq line 0 at) tree
                                                                              (subseq line (+ at (length prefix))))
                                                            at (search prefix line :start2 (+ at (length tree))))
                                                   finally (return line))
                                             o)))))
           (derive :trace joined :tree tree :root root :rev rev :out out :readers readers :extend extend
                   ;; RESULTS: the traced run's results stream; its suites
                   :reported (and results
                                  (let ((text (uiop:read-file-string results)) (out '()))
                                    (loop for at = (search "<suite name=\"" text)
                                            then (search "<suite name=\"" text :start2 (1+ at))
                                          while at
                                          do (let* ((s (+ at 13)) (e (position #\" text :start s)))
                                               (pushnew (subseq text s e) out :test #'string=)))
                                    out))))
      (uiop:delete-file-if-exists joined))))

;;; ── the check ──────────────────────────────────────────────────────────

(defun reached (read tracked)
  "The TRACKED files READ (a file, a glob, or a D/** directory) reaches."
  (if (find #\* read)
      (remove-if-not (lambda (f) (glob-match-p read f)) tracked)
      (and (member read tracked :test #'string=) (list read))))

(defun untraced-suites (blocking evidence)
  "The labels of BLOCKING the EVIDENCE never traced (neither :TRACED nor
   :NOT-RUN): suites added since the trace. Their reads are unknown, so they
   are taken to read EVERY path (internal record of 2026-12-16; internal record of 2026-12-16 R2(a)): MAIN adds them
   to every mapped path's suites, and CHECK reports them instead of failing."
  (remove-if (lambda (l) (or (member l (getf evidence :traced) :test #'string=)
                             (member l (getf evidence :not-run) :test #'string=)))
             blocking))

(defun answer (rows untraced paths stream)
  "MAIN's lines for PATHS: first, when UNTRACED is not empty, one
   `GATE-READERS-UNTRACED' line naming them and why; then one GATE-READERS
   line per path — a mapped path's suites are its row's and every UNTRACED
   suite (sorted, once each); an unmapped path stays unmapped (a full gate)."
  (when untraced
    (format stream "~&GATE-READERS-UNTRACED ~{~a~^,~}: blocking suite~p the readers map never traced, ~
                    so taken to read every path — run on X with each mapped path's suites (trace ~
                    ~:*~[them~;it~:;them~]: internal record of 2026-12-15, then DERIVE :EXTEND)~%"
            untraced (length untraced)))
  (dolist (p paths)
    (multiple-value-bind (suites why) (classify rows p)
      (if suites
          (format stream "~&GATE-READERS MAPPED ~a ~{~a~^,~}~%" p
                  (if untraced
                      (sort (remove-duplicates (append suites untraced) :test #'string=) #'string<)
                      suites))
          (format stream "~&GATE-READERS UNMAPPED ~a: ~a~%" p why)))))

(defun check (&key (root (asdf:system-source-directory :cl-xml-vocabularies))
                   (stream *standard-output*))
  "The map against the evidence and the shard table; prints each failure,
   returns (values PASS FAIL)."
  (let* ((rows (read-map root))
         (evidence (read-sexp (merge-pathnames *evidence-file* root)))
         (blocking (blocking-labels root))
         (tracked (tracked-data-files root))
         (pass 0) (fail 0))
    (flet ((cell (ok fmt &rest args)
             (if ok (incf pass)
                 (progn (incf fail) (format stream "~&  [gate-readers FAIL] ~?~%" fmt args)))))
      (dolist (row rows)
        (dolist (l (getf (rest row) :suites))
          (cell (member l blocking :test #'string=)
                "row ~s names ~s, which is no blocking suite (data/gate-shards.sexp)" (first row) l))
        (cell (not (lisp-path-p (first row)))
              "row ~s names a Lisp path: Lisp files are the gate-inert judge's" (first row)))
      (dolist (f (getf evidence :at-load))
        (let ((row (row-for rows f)))
          (cell (null row)
                "~s is read while the image loads (every suite's input), and row ~s maps it" f (first row))))
      ;; internal record of 2026-12-16: a blocking suite the trace never saw is SAFE, not red —
      ;; MAIN runs it for every mapped path — and REPORTED, so the map is
      ;; still extended: one line, never a failure
      (let ((untraced (untraced-suites blocking evidence)))
        (when untraced
          (format stream "~&  [gate-readers UNTRACED] ~{~s~^, ~}: not in the traced run, so run for every mapped path ~
                          until traced (internal record of 2026-12-15, then DERIVE :EXTEND)~%"
                  untraced)))
      ;; ...its cells, on planted data: an untraced suite is found, joins
      ;; every mapped path's suites once, is named with why, and leaves an
      ;; unmapped path a full gate; none untraced answers as before
      (let* ((rows '(("README.md" :suites ("b" "a") :why "planted")))
             (ev '(:traced ("a") :not-run ("b")))
             (planted (untraced-suites '("a" "b" "new") ev)))
        (cell (equal planted '("new")) "a planted untraced suite is found: ~s" planted)
        (cell (null (untraced-suites '("a" "b") ev)) "every suite traced or not-run: none untraced")
        (let ((out (with-output-to-string (s) (answer rows planted '("README.md" "src.txt") s))))
          (cell (search "GATE-READERS MAPPED README.md a,b,new" out)
                "the untraced suite joins the mapped path's suites: ~a" out)
          (cell (search "GATE-READERS-UNTRACED new: blocking suite the readers map never traced, so taken to read every path" out)
                "...and is named, with why: ~a" out)
          (cell (search "GATE-READERS UNMAPPED src.txt: in no class" out)
                "an unmapped path stays a full gate: ~a" out))
        (let ((out (with-output-to-string (s) (answer rows '() '("README.md") s))))
          (cell (equal out (format nil "GATE-READERS MAPPED README.md b,a~%"))
                "none untraced: the row's suites as they are, and no UNTRACED line: ~s" out)))
      (dolist (entry (getf evidence :reads))
        (let ((label (first entry)) (missing '()))
          (dolist (read (rest entry))
            (dolist (f (reached read tracked))
              (let ((row (row-for rows f)))
                (when (and row (not (member label (getf (rest row) :suites) :test #'string=)))
                  (pushnew (first row) missing :test #'string=)))))
          (cell (null missing)
                "~s reads files in ~{~s~^, ~} and the row does not name it" label (reverse missing)))))
    (values pass fail)))

;;; ── tools/land.sh's question ───────────────────────────────────────────

(defun main (&key root paths (stream *standard-output*))
  "One GATE-READERS line per path in the file PATHS, the map read from ROOT;
   a blocking suite its evidence never traced runs for every mapped path, named
   on one GATE-READERS-UNTRACED line first (ANSWER; internal record of 2026-12-16)."
  (let* ((root (uiop:ensure-directory-pathname root))
         (rows (read-map root))
         (untraced (untraced-suites (blocking-labels root)
                                    (read-sexp (merge-pathnames *evidence-file* root)))))
    (answer rows untraced
            (remove "" (uiop:split-string (uiop:read-file-string paths) :separator '(#\Newline))
                    :test #'string=)
            stream)))
