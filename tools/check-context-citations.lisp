;;;; tools/check-context-citations.lisp — the XQuery context table's
;;;; reader citations, checked in a second instead of in forty minutes.
;;;;
;;;; THE OCCASION. src/xquery/context-table.lisp joins each §2.1.1 /
;;;; §2.1.2 context component to the code that READS its carrier, and
;;;; the join is a (FILE LINE) citation. test/context-table-guard.lisp's
;;;; check "context-table every citation is on the line it claims"
;;;; verifies them, and it works — but it is only reachable through a
;;;; full gate run. Over 2026-08-26/27 the SAME mechanism fired five
;;;; times, every one of them an edit that added lines ABOVE a cited
;;;; line:
;;;;
;;;;   borg merge  +221 lines to src/eval/eval.lisp        5 citations
;;;;   40a2658     empty-order re-land                     2
;;;;   c76df79     +85 lines to src/dom/navigator.lisp     1
;;;;   006df36     review                                  3
;;;;   19b8bc7     +19 comment lines to environment.lisp   5 across 3 rows
;;;;
;;;; Each repair was mechanical and took about a minute once known. The
;;;; cost was never the repair; it was the forty-minute gate that
;;;; discovered it. THAT ASYMMETRY IS THE WHOLE DESIGN BRIEF: the same
;;;; judgment the guard makes, at a cost that lets it run before the
;;;; edit rather than after the gate.
;;;;
;;;; SAME JUDGMENT, DELIBERATELY. %line-names-carrier-p and
;;;; %definition-line-p below are transcriptions of the guard's
;;;; predicates of the same names, down to the trim-spaces-only and the
;;;; case-insensitive substring test. A pre-check that is STRICTER than
;;;; the gate cries wolf; one that is LOOSER is worse than none, because
;;;; a clean run then licenses the edit that the gate will red. If the
;;;; guard's predicates change, change these with them — the two are
;;;; one claim in two places, and the falsification protocol at the
;;;; bottom of this header is how that claim gets checked.
;;;;
;;;; WHAT THIS DOES NOT CHECK, so that a green run is not read as more
;;;; than it is. Only the citation half of the guard: every carrier is
;;;; named on the line it cites, the cited file exists, the carrier is
;;;; named SOMEWHERE in it, and no stored-carrier citation points at a
;;;; definition. The guard's other four suites — 39 rows, the coverage
;;;; and algebra enums, no carrier without a citation, the starvation
;;;; and algebra-consequence checks, and whether a named carrier still
;;;; RESOLVES in a running image — need the engine loaded and stay in
;;;; the gate. This is the drift that fires weekly, not the whole model.
;;;;
;;;; THE REPAIR IS BY CONTENT, NOT BY PROXIMITY. The guard reports
;;;; :ACTUALLY — the line NEAREST the citation that names the carrier —
;;;; and it is tempting to take that as the new line number. Do not.
;;;; For several rows the nearest hit is the carrier's own DEFVAR or a
;;;; docstring mention of it, and a SIBLING check in the same guard
;;;; ("context-table no stored-carrier citation is a definition line")
;;;; refuses exactly that. Taking :ACTUALLY verbatim trades one red for
;;;; another. So --fix relocates by CONTENT:
;;;;
;;;;   1. recover the TEXT the citation used to point at, from the most
;;;;      recent commit at which that file's cited line still named the
;;;;      carrier (git; the check half never shells out);
;;;;   2. find that exact text in the file as it is now;
;;;;   3. where the text repeats, PRESERVE THE OCCURRENCE INDEX — the
;;;;      k-th identical line in the old file becomes the k-th in the
;;;;      new one, which is what a pure textual search cannot do and is
;;;;      why `(or (environment-namespace-bindings env)`-shaped lines
;;;;      do not relocate onto their own siblings;
;;;;   4. REFUSE the repair if the landing line is a definition line.
;;;;      A tool that repairs one guard into another guard's failure has
;;;;      not repaired anything.
;;;;
;;;; No repair is ever invented: where the content has genuinely gone,
;;;; the row is reported with what was looked for and left alone.
;;;;
;;;; USAGE — via the wrapper, which is the only invocation that RUNS:
;;;;   tools/check-context-citations.sh          ; check
;;;;   tools/check-context-citations.sh --fix    ; repair by content
;;;;   tools/check-context-citations.sh --list   ; show every row
;;;;
;;;; or from a REPL / the gate image, with nothing else loaded:
;;;;   (load "tools/check-context-citations.lisp")
;;;;   (context-citations:run)          ; => T when clean
;;;;
;;;; NOT `sbcl --script` on this file directly: loading only DEFINES
;;;; (deliberately — see the Command line section at the bottom), so
;;;; that spelling would exit 0 having checked nothing, and a check
;;;; whose misspelling is a silent pass is this tool's own bug class.
;;;;
;;;; Exit codes: 0 clean, 1 findings, 2 the tool refused to judge (see
;;;; THE JOIN IS SELF-CHECKING, below).

(defpackage #:cl-xml-vocabularies/context-citations
  (:nicknames #:context-citations)
  (:use #:cl)
  (:export #:run #:*repo-root* #:*table-file*))

(in-package #:cl-xml-vocabularies/context-citations)

(defvar *repo-root*
  (if *load-truename*
      ;; tools/check-context-citations.lisp -> the repository root.
      (merge-pathnames (make-pathname :directory '(:relative :up))
                       (make-pathname :directory (pathname-directory *load-truename*)))
      *default-pathname-defaults*)
  "Repository root. Derived from this file's own location so the script
   runs from any working directory — the gate's other tools are invoked
   from the root, but a pre-edit check is invoked from wherever the
   editor happens to be.")

(defvar *table-file* "src/xquery/context-table.lisp")

;;; ===================================================================
;;; The guard's predicates, transcribed
;;; ===================================================================

(defun %line-names-carrier-p (line carrier-name)
  "Does LINE mention CARRIER-NAME? Transcribed from the guard: a
   case-insensitive substring test on the bare name, earmuffs and
   package qualifier kept, because that is how the source spells it."
  (and line
       (search (string-downcase carrier-name) (string-downcase line))))

(defun %definition-line-p (line)
  "Is LINE a DEFVAR / DEFPARAMETER / DEFCONSTANT? Transcribed from the
   guard's sibling check, which refuses a stored-carrier citation that
   points at the carrier's own definition rather than at a read."
  (and line
       (let ((trimmed (string-left-trim " " (string-downcase line))))
         (or (eql 0 (search "(defvar " trimmed))
             (eql 0 (search "(defparameter " trimmed))
             (eql 0 (search "(defconstant " trimmed))))))

(defparameter +stored-mechanisms+ '(:special :struct-slot :runtime-slot)
  "The mechanisms the definition-line check applies to, per the guard.")

;;; ===================================================================
;;; Reading files
;;; ===================================================================

(defun file-lines (relative-path)
  "The lines of RELATIVE-PATH under *REPO-ROOT*, or NIL if unreadable.
   Mirrors the guard's %citation-lines, including its refusal to be the
   outage: a path naming a directory, or one that will not decode, is
   NIL — a row to report, not a stack trace to die on."
  (let ((path (merge-pathnames relative-path *repo-root*)))
    (when (and (plusp (length relative-path))
               (pathname-name path)
               (probe-file path))
      (handler-case
          (with-open-file (in path :external-format '(:utf-8 :replacement #\?))
            (loop for line = (read-line in nil nil)
                  while line collect line))
        (error () nil)))))

;;; ===================================================================
;;; Extracting the citations
;;;
;;; THE JOIN IS SELF-CHECKING. Two passes over the same file, because
;;; each knows something the other cannot:
;;;
;;;   READ gives the authoritative (mechanism name file line) tuple and
;;;   the enclosing component, but not where in the table it is written.
;;;   A TEXTUAL scan gives the table line and the column of the number
;;;   — which --fix must have — but would have to guess the carrier.
;;;
;;; So both run and the results are ZIPPED in document order, and the
;;; (file . line) pairs must agree pairwise. They can only disagree if
;;; the table has grown a citation layout this file does not understand,
;;; and in that case the tool REFUSES rather than silently checking a
;;; subset. A pre-check that quietly covers 40 of 43 rows is the exact
;;; failure it exists to prevent.
;;; ===================================================================

(defstruct citation
  component mechanism name file line
  table-line num-start num-end)

(defun read-table-forms (relative-path)
  "Every top-level form of RELATIVE-PATH, read as data in a scratch
   package. Reading, never loading: the table is audited as text that
   happens to be Lisp, so this works on source that does not compile."
  (let* ((path (merge-pathnames relative-path *repo-root*))
         (scratch (or (find-package '#:context-citations-scratch)
                      (make-package '#:context-citations-scratch :use '(#:cl)))))
    (with-open-file (in path :external-format '(:utf-8 :replacement #\?))
      (let ((*package* scratch)
            (*read-eval* nil))
        (loop for form = (handler-case (read in nil :eof)
                           (error () :eof))
              until (eq form :eof)
              collect form)))))

(defun collect-carrier-tuples (form component)
  "(COMPONENT MECHANISM NAME FILE LINE) for every MAKE-CONTEXT-CARRIER
   in FORM, in document order, each tagged with the enclosing
   MAKE-CONTEXT-COMPONENT's name."
  (if (not (consp form))
      '()
      (let ((head (and (symbolp (car form)) (symbol-name (car form)))))
        (cond
          ((equal head "MAKE-CONTEXT-CARRIER")
           (list (list component (nth 1 form) (nth 2 form)
                       (nth 3 form) (nth 4 form))))
          (t
           (let ((component (if (equal head "MAKE-CONTEXT-COMPONENT")
                                (nth 1 form)
                                component)))
             ;; Walk conses by hand: a dotted tail in the table must not
             ;; become an error in the auditor.
             (loop for cell = form then (cdr cell)
                   while (consp cell)
                   append (collect-carrier-tuples (car cell) component))))))))

(defun scan-citation-text (lines)
  "(TABLE-LINE FILE LINE NUM-START NUM-END) for every textual
   \"src/….lisp\" NNN in LINES, in document order. NUM-START/NUM-END
   bound the digits, which is the only span --fix rewrites."
  (loop for text in lines
        for n from 1
        append (loop with len = (length text)
                     for i from 0 below len
                     when (char= (char text i) #\")
                       append (let ((close (position #\" text :start (1+ i))))
                                (when close
                                  (let ((file (subseq text (1+ i) close)))
                                    (when (and (eql 0 (search "src/" file))
                                               (let ((k (- (length file) 5)))
                                                 (and (plusp k)
                                                      (string= ".lisp" file :start2 k))))
                                      (let ((j (position-if-not
                                                (lambda (c) (member c '(#\Space #\Tab)))
                                                text :start (1+ close))))
                                        (when (and j (digit-char-p (char text j)))
                                          (let ((end (or (position-if-not #'digit-char-p
                                                                          text :start j)
                                                         len)))
                                            (list (list n file
                                                        (parse-integer text :start j :end end)
                                                        j end))))))))))))

(defun citations (&aux (lines (file-lines *table-file*)))
  "Every citation in the table, or a REFUSAL. Second value is NIL on
   success or a string saying why the tool will not judge."
  (unless lines
    (return-from citations (values '() (format nil "cannot read ~A" *table-file*))))
  (let ((tuples (loop for form in (read-table-forms *table-file*)
                      append (collect-carrier-tuples form nil)))
        (scanned (scan-citation-text lines)))
    (unless (= (length tuples) (length scanned))
      (return-from citations
        (values '()
                (format nil "~D carrier form~:P but ~D textual citation~:P in ~A~@
                             — the table has a citation layout this checker does not~@
                             understand. Refusing to check a subset."
                        (length tuples) (length scanned) *table-file*))))
    (let ((out '()))
      (loop for tuple in tuples
            for hit in scanned
            do (destructuring-bind (component mechanism name file line) tuple
                 (destructuring-bind (table-line s-file s-line num-start num-end) hit
                   (unless (and (equal file s-file) (eql line s-line))
                     (return-from citations
                       (values '()
                               (format nil "citation join disagrees at ~A:~D: ~
                                            read ~S ~A, scanned ~S ~A. Refusing."
                                       *table-file* table-line file line s-file s-line))))
                   (push (make-citation :component component :mechanism mechanism
                                        :name name :file file :line line
                                        :table-line table-line
                                        :num-start num-start :num-end num-end)
                         out))))
      (values (nreverse out) nil))))

;;; ===================================================================
;;; The judgment
;;; ===================================================================

(defun judge (citation cache)
  "One of :OK, :NO-FILE, :MISSING (the carrier is nowhere in the file),
   :STALE (named in the file, not on the cited line), or
   :DEFINITION-CITED. The last is the sibling guard, checked here too:
   it is the red a naive repair CREATES, so a checker that cannot see
   it cannot be trusted to repair."
  (let* ((file (citation-file citation))
         (lines (or (gethash file cache)
                    (setf (gethash file cache) (or (file-lines file) :none))))
         (name (citation-name citation)))
    (when (eq lines :none) (return-from judge :no-file))
    (let ((cited (nth (1- (citation-line citation)) lines)))
      (cond ((%line-names-carrier-p cited name)
             (if (and (member (citation-mechanism citation) +stored-mechanisms+)
                      (%definition-line-p cited))
                 :definition-cited
                 :ok))
            ((notany (lambda (l) (%line-names-carrier-p l name)) lines) :missing)
            (t :stale)))))

;;; ===================================================================
;;; git, for the repair only
;;; ===================================================================

(defun git (args)
  "git ARGS in *REPO-ROOT*, or NIL on any failure — no git, no repo, a
   bad revision. The CHECK half never calls this; a repair suggestion
   is a convenience, and its absence must not turn a finding into an
   error."
  (handler-case
      (let* ((out (make-string-output-stream))
             (process (sb-ext:run-program "git" args :search t :output out
                                          :error nil :wait t
                                          :directory *repo-root*)))
        (when (eql 0 (sb-ext:process-exit-code process))
          (get-output-stream-string out)))
    (error () nil)))

(defun git-file-lines (rev file)
  (let ((text (git (list "show" (format nil "~A:~A" rev file)))))
    (when text
      (with-input-from-string (in text)
        (loop for line = (read-line in nil nil) while line collect line)))))

(defun baseline-revisions (citation)
  "Revisions at which this citation might still have been true, newest
   first: the commit that last touched the citation's own line in the
   table, then the cited file's own recent history. The first pick is
   usually right — the citation was written against the file as it then
   stood — but a later reflow of the table line makes blame name a
   commit at which the citation was ALREADY stale, so the history is
   there as the fallback and the carrier-name test below is the arbiter."
  (let* ((blame (git (list "blame" "-L" (format nil "~D,~D"
                                                (citation-table-line citation)
                                                (citation-table-line citation))
                           "--porcelain" "--" *table-file*)))
         (sha (when blame
                (let ((end (position #\Space blame)))
                  (when (and end (= end 40)
                             (notevery (lambda (c) (char= c #\0)) (subseq blame 0 40)))
                    (subseq blame 0 40)))))
         (log (git (list "log" "-n" "30" "--format=%H" "--"
                         (citation-file citation)))))
    (append (when sha (list sha))
            (when log
              (with-input-from-string (in log)
                (loop for line = (read-line in nil nil) while line collect line))))))

(defstruct repair rev old-text occurrence total new-line reason)

(defun propose-repair (citation cache)
  "Where the cited text went, or why we will not say. Relocation is by
   CONTENT with the occurrence index preserved; a landing line that
   would trip the definition-line guard is REFUSED, not applied."
  (let ((name (citation-name citation))
        (now (gethash (citation-file citation) cache)))
    (when (eq now :none) (return-from propose-repair nil))
    (multiple-value-bind (old-text rev old-index old-total)
        (loop for rev in (baseline-revisions citation)
              for old = (git-file-lines rev (citation-file citation))
              for text = (nth (1- (citation-line citation)) old)
              when (%line-names-carrier-p text name)
                return (let ((same (loop for l in old for n from 1
                                         when (string= l text) collect n)))
                         (values text rev
                                 (1+ (or (position (citation-line citation) same) 0))
                                 (length same))))
      (unless old-text
        (return-from propose-repair
          (make-repair :reason "no revision in reach has the carrier on the cited line
                — the citation may never have been true, or its history is deeper
                than 30 commits. Relocate it by hand.")))
      (let* ((hits (loop for l in now for n from 1 when (string= l old-text) collect n))
             (target (cond ((null hits) nil)
                           ((= 1 (length hits)) (first hits))
                           ((<= old-index (length hits)) (nth (1- old-index) hits))
                           (t (first (sort (copy-list hits) #'<
                                           :key (lambda (n)
                                                  (abs (- n (citation-line citation))))))))))
        (cond
          ((null target)
           (make-repair :rev rev :old-text old-text :occurrence old-index
                        :total old-total
                        :reason "that exact line is no longer in the file — the reader
                itself was edited, so the row needs a human's judgment about
                what now reads the carrier."))
          ((and (member (citation-mechanism citation) +stored-mechanisms+)
                (%definition-line-p (nth (1- target) now)))
           (make-repair :rev rev :old-text old-text :occurrence old-index
                        :total old-total :new-line target
                        :reason "REFUSED: that line is a definition, which the
                sibling guard rejects. Cite a read."))
          (t (make-repair :rev rev :old-text old-text :occurrence old-index
                          :total old-total :new-line target)))))))

;;; ===================================================================
;;; Applying
;;; ===================================================================

(defun apply-repairs (repairs)
  "Rewrite the cited line numbers in the table. Only the digit span is
   touched, and every repair is computed against the UNEDITED table
   before any of them is written — a fix that shifted the offsets its
   siblings were computed from would be this file's own bug class."
  (let ((lines (file-lines *table-file*))
        ;; Right-to-left within a line: should the table ever put two
        ;; citations on one line, an earlier edit that changes the
        ;; digit COUNT would shift a later citation's column span.
        ;; Descending NUM-START makes the order safe instead of
        ;; layout-dependent.
        (repairs (sort (copy-list repairs)
                       (lambda (a b)
                         (let ((la (citation-table-line (car a)))
                               (lb (citation-table-line (car b))))
                           (or (< la lb)
                               (and (= la lb)
                                    (> (citation-num-start (car a))
                                       (citation-num-start (car b))))))))))
    (dolist (pair repairs)
      (destructuring-bind (citation . repair) pair
        (let* ((n (citation-table-line citation))
               (text (nth (1- n) lines)))
          (setf (nth (1- n) lines)
                (concatenate 'string
                             (subseq text 0 (citation-num-start citation))
                             (princ-to-string (repair-new-line repair))
                             (subseq text (citation-num-end citation)))))))
    (with-open-file (out (merge-pathnames *table-file* *repo-root*)
                         :direction :output :if-exists :supersede
                         :external-format :utf-8)
      (dolist (line lines) (write-line line out)))))

;;; ===================================================================
;;; Reporting
;;; ===================================================================

(defun report-finding (citation verdict repair)
  (format t "~&~%~A  ~(~A~) / ~A~%" verdict (citation-component citation)
          (citation-name citation))
  (format t "    cited     ~A:~D          (~A:~D)~%"
          (citation-file citation) (citation-line citation)
          *table-file* (citation-table-line citation))
  (cond
    ((null repair))
    ((repair-reason repair)
     (format t "    repair    ~A~%" (repair-reason repair))
     (when (repair-old-text repair)
       (format t "    was       ~S~%" (string-trim " " (repair-old-text repair))))
     (when (repair-new-line repair)
       (format t "    landing   ~A:~D~%" (citation-file citation)
               (repair-new-line repair))))
    (t
     (format t "    repair    -> ~A:~D   (content match~@[, occurrence ~D of ~D~])~%"
             (citation-file citation) (repair-new-line repair)
             (and (> (repair-total repair) 1) (repair-occurrence repair))
             (and (> (repair-total repair) 1) (repair-total repair)))
     (format t "    text      ~S~%" (string-trim " " (repair-old-text repair))))))

(defun run (&key fix list)
  "Check every reader citation in the context table. Returns T when
   clean. With :FIX, applies every repair that relocates by content and
   is not refused, and prints what it changed."
  (multiple-value-bind (citations refusal) (citations)
    (when refusal
      (format t "~&REFUSED: ~A~%" refusal)
      (return-from run :refused))
    (let ((cache (make-hash-table :test #'equal))
          (findings '()) (repairs '()))
      (dolist (c citations)
        (let ((verdict (judge c cache)))
          (when list
            (format t "~&~:[    ~;ok  ~] ~A:~D  ~A~%" (eq verdict :ok)
                    (citation-file c) (citation-line c) (citation-name c)))
          (unless (eq verdict :ok)
            (let ((repair (when (member verdict '(:stale :definition-cited))
                            (propose-repair c cache))))
              (push (list c verdict repair) findings)
              (when (and repair (repair-new-line repair)
                         (null (repair-reason repair)))
                (push (cons c repair) repairs))))))
      (setf findings (nreverse findings) repairs (nreverse repairs))
      (cond
        ((null findings)
         (format t "~&context-table citations: ~D checked, all on the line they claim.~%"
                 (length citations))
         t)
        (t
         (format t "~&context-table citations: ~D checked, ~D finding~:P.~%"
                 (length citations) (length findings))
         (dolist (f findings) (apply #'report-finding f))
         (cond
           ((and fix repairs)
            (apply-repairs repairs)
            (format t "~&~%--fix: rewrote ~D citation~:P in ~A~%"
                    (length repairs) *table-file*)
            (dolist (pair repairs)
              (format t "    ~A:~D  ~A  ~D -> ~D~%"
                      *table-file* (citation-table-line (car pair))
                      (citation-name (car pair))
                      (citation-line (car pair))
                      (repair-new-line (cdr pair))))
            (when (> (length findings) (length repairs))
              (format t "~&    ~D finding~:P left for a human — see above.~%"
                      (- (length findings) (length repairs))))
            (null (> (length findings) (length repairs))))
           (fix
            (format t "~&~%--fix: nothing to rewrite; every finding needs a human.~%")
            nil)
           (repairs
            (format t "~&~%Re-run with --fix to apply the ~D content relocation~:P above.~%"
                    (length repairs))
            nil)
           (t
            (format t "~&~%No finding relocates automatically; each needs a human.~%")
            nil)))))))

;;; ===================================================================
;;; Command line
;;;
;;; SBCL's *POSIX-ARGV* is identical under `--script FILE' and under
;;; `--load FILE' (measured: both are just the runtime's own path), so
;;; a file that auto-ran on load could not tell a pre-edit check from
;;; the gate image loading it for its functions. Rather than guess, the
;;; entry point is explicit — MAIN, called by tools/check-context-citations.sh,
;;; or (context-citations:run) from any REPL.
;;; ===================================================================

(defun main ()
  (let ((args (rest sb-ext:*posix-argv*)))
    (dolist (a args)
      (unless (member a '("--fix" "--list") :test #'equal)
        (format t "~&usage: check-context-citations.sh [--fix] [--list]~%")
        (sb-ext:exit :code 2)))
    ;; A checker that dies in a backtrace when its output is piped to
    ;; `head' is the outage the guard's own %citation-lines docstring
    ;; warns about, one layer out. But a broken pipe means the verdict
    ;; was TRUNCATED, so the exit is 1, not 0 — under `set -o pipefail'
    ;; a red tree piped through head must not report success. (In a
    ;; plain pipeline the shell reports head's status anyway; this
    ;; only matters when someone asked for the strict reading.)
    (handler-case
        (sb-ext:exit :code (case (run :fix (and (member "--fix" args :test #'equal) t)
                                      :list (and (member "--list" args :test #'equal) t))
                             ((t) 0)
                             ((:refused) 2)
                             (t 1)))
      (stream-error () (sb-ext:exit :code 1 :abort t)))))
