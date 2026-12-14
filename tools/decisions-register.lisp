;;;; tools/decisions-register.lisp — the decisions register (internal record of 2026-12-06;
;;;; decisions of 2026-12-06, 2026-12-06, 2026-12-06 and 2026-12-06; 1472 deferred).
;;;;
;;;; THE REGISTER, docs/decisions/register.xml (its grammar register.rnc
;;;; beside it): one row per question number put to David — the question
;;;; and the recommendation as the sources word them, his answer verbatim
;;;; (or the standing rule it was applied under), its status, kind and
;;;; authorship, the plans and commits that followed, the specification
;;;; sections it reads, and an external-framework edge kept empty (decision
;;;; 1472, deferred). PRIVATE (decision of 2026-12-06): tools/public-snapshot.sh
;;;; drops docs/decisions/ as it drops internal record docs/investigations/. A row may carry
;;;; a spec READING, the public entry (decision of 2026-12-06): the page
;;;; docs/where-the-specifications-leave-a-choice.md is its render.
;;;;
;;;;   (load "tools/decisions-register.lisp")
;;;;   (decisions-register:resolve-decision of 2026-12-05)  ; => :RESOLVED, why
;;;;   (decisions-register:resolve-carried-decision of 2026-12-07) ; may a commit carry it out? (internal record of 2026-12-08)
;;;;   (decisions-register:validate)               ; => T, or NIL and the first failure
;;;;   (decisions-register:write-pages)            ; the private page, then the public one
;;;;   (decisions-register:quote-problems)         ; every reading's quotes against the copies
;;;;   (decisions-register:review)                 ; the review queries, answered
;;;;   (decisions-register:decision-edges)         ; spec-test-edges' fourth source
;;;;   (decisions-register:evidence-xml)           ; the join: records' and commits' citations
;;;;   (decisions-register:write-queue-view)       ; the queue view, docs/decisions/queue.md
;;;;   (decisions-register:write-defaults-view)    ; the defaults applied, docs/decisions/defaults.md
;;;;
;;;; TWO HALVES. The TEXT half (ROW-INDEX, DECISION-REFERENCE,
;;;; RESOLVE-DECISION, DECISION-EDGES) reads the register as text and needs
;;;; no engine: tools/reason-resolver.lisp loads it into the structure
;;;; editors' image as well as the gate's. The ENGINE half (VALIDATE, the
;;;; renders, QUOTE-PROBLEMS, REVIEW) parses the register with the engine,
;;;; every engine and tool symbol looked up by name when it is called.
;;;;
;;;; A TREE WITHOUT THE REGISTER — the public snapshot — answers a decision
;;;; reference :UNVERIFIABLE (the input is absent, as a gate run another
;;;; host's ledger holds is), and the label skips its cells by name.

(defpackage #:decisions-register
  (:use #:cl)
  (:export #:+register+ #:+grammar+ #:+public-page+ #:+private-page+
           #:register-present-p #:row-index #:door-problems #:decision-reference #:resolve-decision
           #:+carried-statuses+ #:decision-trailer #:resolve-carried-decision
           #:decision-edges #:validate #:render-public #:render-private #:write-pages
           #:reading-quotes #:quote-problems #:anchor-problems #:section-problems
           #:*review-queries* #:review #:resolve-sections-file #:key-quotes-file
           #:*action-window-days* #:decision-mentions #:record-evidence #:commit-evidence
           #:evidence-xml #:evidence-document #:+queue-xsl+ #:+queue-page+
           #:render-queue-view #:write-queue-view
           #:+defaults-xsl+ #:+defaults-page+ #:reversed-numbers #:supersessions
           #:mark-superseded #:render-defaults-view #:write-defaults-view))

(in-package #:decisions-register)

(defparameter +register+ "docs/decisions/register.xml"
  "The register, relative to the system's directory.")

(defparameter +grammar+ "docs/decisions/register.rnc"
  "The register's grammar.")

(defparameter +private-page+ "docs/decisions/register.md"
  "The private page: rows by status, kind, authorship, topic and section.")

(defparameter +private-xsl+ "docs/decisions/register-to-md.xsl"
  "The private page's stylesheet (private with the register).")

(defparameter +public-page+ "docs/where-the-specifications-leave-a-choice.md"
  "The public page: one entry per row carrying a spec reading (decision of 2026-12-06).")

(defparameter +public-xsl+ "tools/decisions-register/readings-to-md.xsl"
  "The public page's stylesheet.")

;;; ------------------------------------------------------------ the text half

(defun root ()
  "The system's directory."
  (asdf:system-source-directory :cl-xml-vocabularies))

(defun path (rel &optional (root (root)))
  "REL, a project-relative path, under ROOT."
  (merge-pathnames rel (uiop:ensure-directory-pathname root)))

(defun register-present-p (&optional (root (root)))
  "The register's file in ROOT, or NIL — a public snapshot has none."
  (probe-file (path +register+ root)))

(defun attr-in (tag name)
  "NAME's value in TAG, the text of one start tag, or NIL."
  (let* ((needle (format nil " ~a=\"" name))
         (at (search needle tag)))
    (when at
      (let ((v0 (+ at (length needle))))
        (subseq tag v0 (position #\" tag :start v0))))))

(defun row-spans (text)
  "Each row of the register TEXT as (N START-TAG BODY), BODY its text up to
   its end tag."
  (loop for at = (search "<row n=\"" text) then (search "<row n=\"" text :start2 end)
        for end = (and at (or (search "</row>" text :start2 at) (length text)))
        while at
        collect (let* ((close (position #\> text :start at))
                       (tag (subseq text at (1+ close))))
                  (list (parse-integer (attr-in tag "n") :junk-allowed t) tag (subseq text close end)))))

(defvar *index* nil
  "ROW-INDEX's memo: (NAMESTRING WRITE-DATE . TABLE), read again when the
   file changes.")

(defun row-index (&optional (root (root)))
  "N -> (:status S :superseded-by M :action A) for every row of ROOT's register, read
   from its text; NIL when ROOT has no register.

   Unit: one entry per row."
  (let ((file (register-present-p root)))
    (when file
      (let ((name (namestring file))
            (date (file-write-date file)))
        (if (and *index* (string= (first *index*) name) (eql (second *index*) date))
            (cddr *index*)
            (let ((table (make-hash-table)))
              (loop for (n tag) in (row-spans (uiop:read-file-string file))
                    when n
                      do (setf (gethash n table)
                               (list :status (attr-in tag "status")
                                     :superseded-by (attr-in tag "superseded-by")
                                     :action (attr-in tag "action"))))
              (setf *index* (list* name date table))
              table))))))

(defun door-problems (&key (root (root)) (text (uiop:read-file-string (path +register+ root))))
  "Decision of 2026-12-08 (internal record of 2026-12-08): a door is set when a row is decided (decision
   2069), so a row whose status is open carries none. The numbers of TEXT's
   open rows (ROOT's register, by default) that record a door, in register
   order; NIL when none does. The grammar allows a door on any row; this is
   the check that refuses it on an open one.

   Unit: one number per refused row."
  (loop for (n tag) in (row-spans text)
        when (and n (equal (attr-in tag "status") "open") (attr-in tag "door"))
          collect n))

(defun decision-reference (ref rest)
  "What a reason's REF (and the REST after it) say of a decision: NIL when
   they name none; the number N when REF is decision-N (`directive
   decision of 2026-12-05 ...', in any kind) or REF is `decision' and REST begins with
   N (`directive decision of 2026-12-03'); :MALFORMED when REF begins so and no
   number follows."
  (flet ((leading-number (s)
           (let ((end (or (position-if-not #'digit-char-p s) (length s))))
             (and (plusp end) (parse-integer s :end end)))))
    (cond ((and (> (length ref) 9) (string-equal "decision-" ref :end2 9))
           (or (let ((tail (subseq ref 9)))
                 (and (every #'digit-char-p (string-right-trim ",.;:)" tail))
                      (leading-number tail)))
               :malformed))
          ((or (string-equal ref "decision") (string-equal ref "decision-"))
           (or (leading-number (string-left-trim " " rest)) :malformed)))))

(defun resolve-decision (n &key (root (root)))
  "Whether decision N has a row in ROOT's register: (values STATUS WHY),
   STATUS :RESOLVED, :UNRESOLVED (no row, or N not a number), or
   :UNVERIFIABLE when ROOT has no register (a public snapshot), WHY naming
   the row, or what is missing."
  (let ((index (and (integerp n) (row-index root))))
    (cond ((not (integerp n))
           (values :unresolved "the reason names a decision with no number"))
          ((null index)
           (values :unverifiable (format nil "decision ~d: the decisions register ~a is not in this tree" n +register+)))
          ((gethash n index)
           (destructuring-bind (&key status superseded-by &allow-other-keys) (gethash n index)
             (values :resolved (format nil "decision ~d is a row of ~a (~a~@[ by ~a~])" n +register+ status superseded-by))))
          (t (values :unresolved (format nil "decision ~d has no row in ~a" n +register+))))))

;;; THE DECISION TRAILER (internal record of 2026-12-08). A commit that carries out decision N
;;; says so in a trailer of its own, beside its Reason (whose grammar is
;;; untouched), one line a decision, above the Reason line:
;;;
;;;   Decision: 1745 — namespace nodes in document order
;;;   Reason: plan-step internal record of 2026-12-08#S2
;;;
;;; N must be a row whose status allows an action (RESOLVE-CARRIED-DECISION);
;;; tools/commit-reasons.lisp checks every such trailer in its window and
;;; tools/decision-trace.lisp reads them to answer what a decision changed.

(defparameter +carried-statuses+ '("decided" "applied-by-default" "superseded")
  "The statuses of a row a commit may carry out: decided, applied by default,
   or superseded (decided once: a commit before the supersession carried it
   out). Not open, deferred or unknown: nothing is decided to carry out.")

(defun decision-trailer (value)
  "The decision a Decision trailer's VALUE names (`Decision: N [text]'): N,
   or :MALFORMED when VALUE does not begin with a number followed by its end,
   a space, a comma or a semicolon."
  (let* ((v (string-left-trim '(#\Space #\Tab) value))
         (end (or (position-if-not #'digit-char-p v) (length v))))
    (if (and (plusp end) (or (= end (length v)) (member (char v end) '(#\Space #\Tab #\, #\;))))
        (parse-integer v :end end)
        :malformed)))

(defun resolve-carried-decision (n &key (root (root)))
  "Whether a commit may say it carries out decision N (a Decision trailer):
   (values STATUS WHY). :RESOLVED when N is a row whose status is one of
   +CARRIED-STATUSES+ (WHY saying so, and saying when the row's action is
   none or david: it calls for no change of the tree's, so the claim is worth
   a look); :UNRESOLVED when N has no row, or its status is open, deferred or
   unknown; :UNVERIFIABLE without the register (a public snapshot)."
  (multiple-value-bind (status why) (resolve-decision n :root root)
    (if (not (eq status :resolved))
        (values status why)
        (destructuring-bind (&key status action &allow-other-keys) (gethash n (row-index root))
          (if (member status +carried-statuses+ :test #'equal)
              (values :resolved (format nil "decision ~d is ~a~@[ (its action is ~a: it calls for no change of the tree's)~]"
                                        n status (and (member action '("none" "david") :test #'equal) action)))
              (values :unresolved (format nil "decision ~d is ~a: nothing is decided to carry out" n status)))))))

(defun decision-edges (&optional (root (root)))
  "spec-test-edges' fourth source, :decision (internal record of 2026-12-06, decision of 2026-12-06): an
   edge (:decision :register NIL decision-N KEY SECTION :reads CITED) for
   every section a row reads that spec-queries placed (a section element
   resolved=\"yes\"), KEY a keyword, SECTION the section's id, CITED how
   the sources wrote it. NIL without a register. Kept apart from the
   three test sources: a decision reads a section, it does not test it.

   Unit: one edge per (row, section) pair."
  (let ((file (register-present-p root)))
    (when file
      (loop for (n nil body) in (row-spans (uiop:read-file-string file))
            nconc (loop for at = (search "<section " body) then (search "<section " body :start2 (1+ at))
                        for tag = (and at (subseq body at (1+ (position #\> body :start at))))
                        while at
                        when (equal (attr-in tag "resolved") "yes")
                          collect (list :decision :register nil (format nil "decision-~d" n)
                                        (intern (string-upcase (attr-in tag "key")) :keyword)
                                        (attr-in tag "anchor") :reads (attr-in tag "cited")))))))

;;; ------------------------------------------------------------ the engine half

(defvar *here* (uiop:pathname-directory-pathname (or *load-truename* *compile-file-truename*))
  "This file's directory: the tools it loads are beside it.")

(defun sym (name package)
  "NAME in PACKAGE, or NIL: every engine and tool call goes through this."
  (let ((p (find-package package))) (and p (find-symbol name p))))

(defun call (name package &rest args)
  (apply (or (sym name package) (error "decisions-register: ~a::~a is not loaded" package name)) args))

(defun need-system (system)
  "SYSTEM loaded through the harness's LOAD-WITHOUT-RELOAD (internal record of 2026-11-28): a
   system loaded, none reloaded."
  (unless (find-package "LOAD-WITHOUT-RELOAD")
    (load (merge-pathnames "load-without-reload.lisp" *here*)))
  (call "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD" system))

(defun need-tool (package file)
  "tools/FILE, beside this one, loaded unless PACKAGE exists."
  (unless (find-package package)
    (handler-bind ((warning #'muffle-warning))
      (load (merge-pathnames file *here*)))))

(defun parse (file)
  "FILE parsed by the engine's XML reader."
  (need-system "cl-xml-vocabularies/xslt")
  (call "PARSE-XML" "CL-XML-VOCABULARIES/DOM" (pathname file)))

(defun xpath-string (xpath doc &optional variables)
  "XPath 3.1 over DOC through the engine, as a string; the register's names
   are matched with *: (its namespace is urn:cl-xml-vocabularies:decisions).
   VARIABLES, an alist of (NAME . VALUE), binds $NAME (the join's
   $evidence, internal record of 2026-12-06)."
  (let ((v (progv (list (sym "*DEFAULT-ELEMENT-NAMESPACE*" "CL-XML-VOCABULARIES/DOM")) (list "")
             (call "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL" xpath
                   :environment (call "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL"
                                      :context-item doc :variables variables)))))
    (cond ((stringp v) v) ((null v) "") (t (princ-to-string v)))))

(defun lines (string)
  (remove "" (uiop:split-string string :separator (string #\Newline)) :test #'string=))

(defun fields (line)
  "LINE's tab-separated fields."
  (uiop:split-string line :separator (string #\Tab)))

(defun validate (&key (root (root)))
  "Whether ROOT's register matches its grammar (register.rnc), through the
   engine's RELAX NG: T, or NIL and RNG:VALIDATE's first failure."
  (need-system "cl-xml-vocabularies/relaxng")
  (let* ((grammar (call "COMPILE-COMPACT" "CL-XML-VOCABULARIES/RELAXNG"
                        (uiop:read-file-string (path +grammar+ root))))
         (doc (parse (path +register+ root)))
         (element (find :element (call "CHILD-NODES" "CL-XML-VOCABULARIES/DOM" doc)
                        :key (lambda (n) (call "NODE-TYPE" "CL-XML-VOCABULARIES/DOM" n)))))
    (call "VALIDATE" "CL-XML-VOCABULARIES/RELAXNG" grammar element)))

(defun render (xsl &key (root (root)))
  "The register transformed by the stylesheet XSL (project-relative) with
   the engine's own XSLT, as a string."
  (need-system "cl-xml-vocabularies/xslt")
  (let ((sheet (path xsl root)))
    (call "TRANSFORM-TO-STRING" "CL-XML-VOCABULARIES/XSLT"
          (parse sheet) (parse (path +register+ root))
          :base-uri (call "PATH-TO-FILE-URI" "CL-XML-VOCABULARIES/FN" (truename sheet)))))

(defun render-public (&key (root (root)))
  "The public page, docs/where-the-specifications-leave-a-choice.md, as the
   register's readings give it (decision of 2026-12-06): each entry under its
   reading's slug, with its date and the sections it reads, and no decision
   number (decision of 2026-12-06; the private page keeps them)."
  (render +public-xsl+ :root root))

(defun render-private (&key (root (root)))
  "The private page, docs/decisions/register.md: rows by status, kind,
   authorship, topic and section, and the superseded chains."
  (render +private-xsl+ :root root))

(defun write-text (file text)
  (with-open-file (s file :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text s))
  file)

(defun write-pages (&key (root (root)))
  "Write the pages from ROOT's register: the private one, the public one,
   then the published register's front page (docs/decisions/README.md,
   tools/register-render.lisp; internal record of 2026-12-08). Returns their paths."
  (need-tool "REGISTER-RENDER" "register-render.lisp")
  (list (write-text (path +private-page+ root) (render-private :root root))
        (write-text (path +public-page+ root) (render-public :root root))
        (call "WRITE-FRONT" "REGISTER-RENDER" :root root)))

(defun reading-quotes (&key (root (root)) (doc (parse (path +register+ root))))
  "Every quote of every reading, as spec-links' row plist with the row's
   number and the quote's place among its reading's quotes:
   (:N N :INDEX I :KEY K :SECTION S :NUMBER NUM :FRAGMENT F :DIGEST D
    :XPATH X :HASH H :ID ID :LINK L :QUOTE Q).

   Unit: one plist per quote."
  (loop for line in (lines (xpath-string "string-join(//*:reading/*:quote ! string-join((string(../../@n), string(count(preceding-sibling::*:quote) + 1), string(@key), string(@section), string(@number), string(@fragment), string(@digest), string(@xpath), string(@hash), string(@id), string(@link), normalize-space(.)), codepoints-to-string(9)), codepoints-to-string(10))" doc))
        collect (destructuring-bind (n index key section number fragment digest xpath hash id link quote) (fields line)
                  (list :n (parse-integer n) :index (parse-integer index) :key key :section section
                        :number number :fragment (and (plusp (length fragment)) fragment)
                        :digest digest :xpath xpath :hash hash :id (and (plusp (length id)) id)
                        :link link :quote quote))))

(defun quote-problems (&key (root (root)) (quotes (reading-quotes :root root)))
  "Each reading's quote held as data/spec-links.sexp's rows are, by
   SPEC-LINKS:ROW-PROBLEMS: the copy's digest is the key's, the XPath
   selects one node holding the quote, the quote's hash is the key's, the
   link's text directive denotes it. (N INDEX PROBLEMS) for each quote that
   disagrees; NIL when all agree.

   Unit: one entry per quote that disagrees."
  (need-tool "SPEC-LINKS" "spec-links.lisp")
  (call "ENSURE-TOOLS" "SPEC-LINKS")
  (loop for q in quotes
        for problems = (call "ROW-PROBLEMS" "SPEC-LINKS" q)
        when problems
          collect (list (getf q :n) (getf q :index) problems)))

(defun anchor-problems (&key (root (root)) (doc (parse (path +register+ root))))
  "Each reading's engine-code anchor whose file does not define it: (N FILE
   NAME TYPE) when FILE (project-relative) is missing or holds no top-level
   (TYPE NAME ...) form; NIL when every anchor is there.

   Unit: one entry per anchor that is missing."
  (loop for line in (lines (xpath-string "string-join(//*:reading/*:code/*:anchor ! string-join((string(../../../@n), string(@file), string(@name), string(@type)), codepoints-to-string(9)), codepoints-to-string(10))" doc))
        for (n file name type) = (fields line)
        for text = (let ((p (probe-file (path file root)))) (and p (string-downcase (uiop:read-file-string p))))
        unless (and text (search (format nil "~%(~a ~a " (string-downcase type) (string-downcase name)) text))
          collect (list n file name type)))

(defun section-headings (key)
  "KEY's sections through spec-queries' semantic document: a table
   NUMBER -> (ID HEADING), NUMBER the heading's leading token (23.2, or E
   for a lettered appendix), HEADING the heading as the document prints it
   (spec-queries' :section-heading)."
  (need-tool "SPEC-QUERIES" "spec-queries.lisp")
  (let ((table (make-hash-table :test 'equal))
        (doc (call "SPEC-DOCUMENT" "SPEC-QUERIES" key)))
    (dolist (line (lines (call "EVALUATE" "SPEC-QUERIES"
                               "string-join(//*:section[@id] ! concat(@id, codepoints-to-string(9), normalize-space((*[matches(local-name(), '^h[1-6]$')])[1])), codepoints-to-string(10))"
                               doc))
             table)
      (destructuring-bind (id heading) (fields line)
        (let ((number (string-right-trim "." (subseq heading 0 (or (position #\Space heading) (length heading))))))
          (unless (gethash number table)
            (setf (gethash number table) (list id heading))))))))

(defun section-problems (&key (root (root)) (doc (parse (path +register+ root))))
  "Each placed section a row reads (resolved=\"yes\") whose heading in its
   document is not the one the row records — a section renamed or moved
   under the row: (values PROBLEMS SKIPPED), PROBLEMS (N KEY ANCHOR
   RECORDED NOW), SKIPPED (KEY WHY) for a document whose copy this tree
   lacks.

   Unit: one entry per (row, section) pair that disagrees."
  (need-tool "SPEC-QUERIES" "spec-queries.lisp")
  (let ((headings (make-hash-table :test 'equal)) problems skipped)
    (dolist (line (lines (xpath-string "string-join(//*:row/*:section[@resolved = 'yes'] ! string-join((string(../@n), string(@key), string(@anchor), string(@heading)), codepoints-to-string(9)), codepoints-to-string(10))" doc)))
      (destructuring-bind (n key anchor heading) (fields line)
        (let* ((kw (intern (string-upcase key) :keyword))
               (cell (cons key anchor))
               (now (or (gethash cell headings)
                        (setf (gethash cell headings)
                              (handler-case (call "QUERY" "SPEC-QUERIES" :section-heading kw :id anchor)
                                (error (e) (list :absent (princ-to-string e))))))))
          (cond ((and (consp now) (eq (first now) :absent))
                 (pushnew (list key (second now)) skipped :key #'first :test #'string=))
                ((string/= now heading)
                 (push (list n key anchor heading now) problems))))))
    (values (nreverse problems) (nreverse skipped))))

(defun resolve-sections-file (in out)
  "The backfill's section pass (internal record of 2026-12-06 S2): IN holds KEY<TAB>NUMBER
   lines, the sections the sources cite (`XSLT 3.0 §23.2'); OUT gets
   KEY<TAB>NUMBER<TAB>ID<TAB>HEADING for each, ID and HEADING as
   spec-queries' semantic document gives them (SECTION-HEADINGS), both
   empty when the key has no document or the number no section."
  (let ((tables (make-hash-table :test 'equal)))
    (with-open-file (o out :direction :output :if-exists :supersede :external-format :utf-8)
      (dolist (line (lines (uiop:read-file-string in)) out)
        (destructuring-bind (key number) (fields line)
          (let* ((table (or (gethash key tables)
                            (setf (gethash key tables)
                                  (or (ignore-errors (section-headings (intern (string-upcase key) :keyword)))
                                      (make-hash-table :test 'equal)))))
                 (hit (gethash number table)))
            (format o "~a~c~a~c~a~c~a~%" key #\Tab number #\Tab (or (first hit) "") #\Tab (or (second hit) ""))))))))

(defun key-quotes-file (in out)
  "The backfill's quote pass (internal record of 2026-12-06 S2): IN holds
   N<TAB>INDEX<TAB>KEY<TAB>FRAGMENT<TAB>TEXT lines, a reading's quotes as
   written; OUT gets N<TAB>INDEX<TAB>DIGEST<TAB>XPATH<TAB>HASH<TAB>ID<TAB>LINK<TAB>QUOTE<TAB>CLASS,
   spec-links' MAKE-ROW for each — the durable key, the public link and the
   quote as the copy spells it, or a CLASS (:no-fragment, :not-in-raw) and
   nothing else when the copy does not hold the text."
  (need-tool "SPEC-LINKS" "spec-links.lisp")
  (call "ENSURE-TOOLS" "SPEC-LINKS")
  (with-open-file (o out :direction :output :if-exists :supersede :external-format :utf-8)
    (dolist (line (lines (uiop:read-file-string in)) out)
      (destructuring-bind (n index key fragment text) (fields line)
        (let ((row (handler-case (call "MAKE-ROW" "SPEC-LINKS" key (and (plusp (length fragment)) fragment) text nil)
                     (error (e) (list :class (format nil "error: ~a" e))))))
          (format o "~{~a~^	~}~%"
                  (list n index (or (getf row :digest) "") (or (getf row :xpath) "") (or (getf row :hash) "")
                        (or (getf row :id) "") (or (getf row :link) "") (or (getf row :quote) "")
                        (or (getf row :class) ""))))))))

;;; ------------------------------------------------------------ the join (internal record of 2026-12-06)
;;;
;;; THE DECIDED SET AGAINST THE DONE SET (decision of 2026-12-06). The register says
;;; what was decided and, in each row's action, what the decision calls for;
;;; the investigation records and the commits say what was done. EVIDENCE
;;; joins them by the decision's number: a record's reason naming it
;;; (ref="decision-N": the record carries it out), a record's opening
;;; comment or title naming it, a commit's Reason trailer or message naming
;;; it (`decision N', `decisions N-M' read whole), and the row's own action
;;; plan when that plan has a record. The review queries decided-without-action
;;; and open-but-executed read it as $evidence; the queue view
;;; (WRITE-QUEUE-VIEW) renders the rows decided and not yet done.

(defparameter *action-window-days* 1
  "N, the days a decision whose action is a plan, a lane or a port may go
   with nothing citing it before decided-without-action lists it. ONE, from
   internal record of 2026-12-06's measure (s3-measure.txt): of rows 1000-1299 whose action is
   work and that something cites, 195 of 210 were cited within a day of
   their latest answer (rows 1300-1514: 97 of 98), so a day-old decision
   nothing cites is already the exception; and the list is report-only,
   where a line too many costs a glance and a drop missed costs a day — at
   two days, all five drops the list found on 2026-12-06 (1323, 1333, 1334,
   1351, 1360) stay hidden.")

(defun decision-mentions (text)
  "The decision numbers TEXT names after the word decision or decisions:
   decision-N, decision N, the lists after them (`decisions of 2026-12-06, 2026-12-06 and
   1431', `decision of 2026-11-29+1121') and ranges read whole (`decisions 1319-1323',
   `decisions of 2026-12-05 to 1353'; a range of more than 100 numbers is read as its
   two ends).

   Unit: one number per mention."
  (let ((found '()) (len (length text)))
    (labels ((digits-at (i)
               (let ((end (or (position-if-not #'digit-char-p text :start i) len)))
                 (when (> end i) (values (parse-integer text :start i :end end) end))))
             (sep-at (i seps)
               (loop for sep in seps
                     when (and (<= (+ i (length sep)) len)
                               (string-equal sep text :start2 i :end2 (+ i (length sep))))
                       return (+ i (length sep)))))
      (loop for at = (search "decision" text :test #'char-equal)
              then (search "decision" text :start2 (1+ at) :test #'char-equal)
            while at
            do (let ((i (+ at 8)))
                 (when (and (< i len) (char-equal (char text i) #\s)) (incf i))
                 (when (and (< i len) (member (char text i) '(#\- #\Space)))
                   (multiple-value-bind (n end) (digits-at (1+ i))
                     (loop while n
                           do (let ((to (sep-at end '("-" "–" " to "))))
                                (multiple-value-bind (m mend) (if to (digits-at to) (values nil nil))
                                  (cond ((and m (> m n))
                                         (if (<= (- m n) 100)
                                             (loop for k from n to m do (push k found))
                                             (progn (push n found) (push m found)))
                                         (setf end mend))
                                        (t (push n found)))))
                              (let ((next (sep-at end '(", and " ", " " and " "+" "/"))))
                                (if next
                                    (multiple-value-setq (n end) (digits-at next))
                                    (setf n nil)))))))))
    (nreverse found)))

(defun record-evidence (&key (root (root)))
  "Each investigation record's decision references: (ID STATUS OPENED CLOSED
   REASONS MENTIONS), REASONS the decisions its reasons name
   (ref=\"decision-N\": the record carries the decision out), MENTIONS those
   its opening comment and title name, before its first reason.

   Unit: one entry per record, internal record docs/investigations/*.xml."
  (loop for file in (directory (path "docs/investigations/*.xml" root))
        for text = (uiop:read-file-string file :external-format :utf-8)
        for start = (search "<record " text)
        when start
          collect (let ((tag (subseq text start (position #\> text :start start)))
                        (head (subseq text 0 (or (search "<reason" text) (length text))))
                        (reasons (loop with needle = "ref=\"decision-"
                                       for at = (search needle text) then (search needle text :start2 (1+ at))
                                       while at
                                       for n = (parse-integer text :start (+ at (length needle)) :junk-allowed t)
                                       when n collect n)))
                    (list (attr-in tag "id") (attr-in tag "status") (attr-in tag "opened") (attr-in tag "closed")
                          (remove-duplicates reasons) (remove-duplicates (decision-mentions head))))))

(defun commit-evidence (&key (root (root)))
  "Each commit on ROOT's HEAD whose message names a decision: (SHA DATE
   TRAILERS BODY), TRAILERS the decisions its Reason: lines name, BODY those
   the rest of its message names. A commit whose files all lie under
   docs/decisions/ keeps the register and carries nothing out: it is left
   out.

   Unit: one entry per commit naming a decision."
  (let ((out (uiop:run-program (list "git" "-C" (namestring root) "log" "--name-only"
                                     "--format=%x1e%h%x1f%cs%x1f%B%x1f")
                               :output :string :error-output nil :ignore-error-status t)))
    (loop for rec in (uiop:split-string out :separator (string (code-char 30)))
          for parts = (uiop:split-string rec :separator (string (code-char 31)))
          when (>= (length parts) 4)
            nconc (destructuring-bind (sha date message files &rest more) parts
                    (declare (ignore more))
                    (let ((names (lines files)) (trailers '()) (body '()))
                      (dolist (line (uiop:split-string message :separator (string #\Newline)))
                        (if (and (>= (length line) 7) (string= "Reason:" line :end2 7))
                            (setf trailers (append trailers (decision-mentions line)))
                            (setf body (append body (decision-mentions line)))))
                      (when (and (or trailers body)
                                 (notevery (lambda (f) (uiop:string-prefix-p "docs/decisions/" f)) names))
                        (list (list sha date (remove-duplicates trailers) (remove-duplicates body)))))))))

(defun today-string ()
  "Today as an xs:date's lexical form."
  (multiple-value-bind (s mi h d mo y) (get-decoded-time)
    (declare (ignore s mi h))
    (format nil "~4,'0d-~2,'0d-~2,'0d" y mo d)))

(defun xml-escape (string)
  "STRING with & < and \" escaped, for an attribute's value."
  (with-output-to-string (o)
    (loop for c across string
          do (case c
               (#\& (write-string "&amp;" o))
               (#\< (write-string "&lt;" o))
               (#\" (write-string "&quot;" o))
               (t (write-char c o))))))

(defun evidence-xml (&key (root (root)) (today (today-string)) (window *action-window-days*)
                          (records (record-evidence :root root)) (commits (commit-evidence :root root)))
  "The join's evidence as an XML string: <evidence today window> holding a
   <record id status opened closed/> per investigation record and a <cited n
   via first reason-by record-by commit-by closed-record open-record/> per
   decision number anything names. VIA the kinds of citation (record-reason,
   record-text, trailer, body), FIRST the earliest date among them (a
   record's: the day it was opened), REASON-BY the records whose reasons
   name it, RECORD-BY every record citing it, COMMIT-BY up to eight commits,
   CLOSED-RECORD / OPEN-RECORD yes when a closed / open record names it in
   its reasons (a record's opening text alone may name a decision it only
   reads)."
  (let ((cited (make-hash-table)))
    (flet ((note (n via by date status)
             (let ((e (or (gethash n cited)
                          (list :via '() :first nil :reason '() :record '() :commit '() :closed nil :open nil))))
               (pushnew via (getf e :via) :test #'string=)
               (when (and date (plusp (length date))
                          (or (null (getf e :first)) (string< date (getf e :first))))
                 (setf (getf e :first) date))
               (cond ((member via '("record-reason" "record-text") :test #'string=)
                      (pushnew by (getf e :record) :test #'string=)
                      ;; only a record's REASON carries the decision out: its
                      ;; opening text may name a decision it only reads (internal record of 2026-12-06
                      ;; names 1351, which it verifies and does not do)
                      (when (string= via "record-reason")
                        (pushnew by (getf e :reason) :test #'string=)
                        (if (equal status "closed") (setf (getf e :closed) t) (setf (getf e :open) t))))
                     (t (push by (getf e :commit))))
               (setf (gethash n cited) e))))
      (dolist (r records)
        (destructuring-bind (id status opened closed reasons mentions) r
          (declare (ignore closed))
          (dolist (n reasons) (note n "record-reason" id opened status))
          (dolist (n mentions) (note n "record-text" id opened status))))
      (dolist (c commits)
        (destructuring-bind (sha date trailers body) c
          (dolist (n trailers) (note n "trailer" sha date nil))
          (dolist (n body) (note n "body" sha date nil)))))
    (with-output-to-string (o)
      (format o "<evidence today=\"~a\" window=\"~d\">~%" today window)
      (dolist (r records)
        (destructuring-bind (id status opened closed &rest more) r
          (declare (ignore more))
          (format o "<record id=\"~a\" status=\"~a\" opened=\"~a\"~@[ closed=\"~a\"~]/>~%"
                  (xml-escape (or id "")) (or status "") (or opened "") closed)))
      (dolist (n (sort (loop for k being the hash-keys of cited collect k) #'<))
        (let* ((e (gethash n cited))
               (commits (reverse (getf e :commit))))
          (format o "<cited n=\"~d\" via=\"~{~a~^ ~}\" first=\"~a\" reason-by=\"~{~a~^ ~}\" record-by=\"~{~a~^ ~}\" commit-by=\"~{~a~^ ~}\"~:[~; closed-record=\"yes\"~]~:[~; open-record=\"yes\"~]/>~%"
                  n (sort (copy-list (getf e :via)) #'string<) (or (getf e :first) "")
                  (sort (copy-list (getf e :reason)) #'string<) (sort (copy-list (getf e :record)) #'string<)
                  (subseq commits 0 (min 8 (length commits)))
                  (getf e :closed) (getf e :open))))
      (format o "</evidence>~%"))))

(defun evidence-document (&key (root (root)) (today (today-string)) (window *action-window-days*))
  "EVIDENCE-XML parsed by the engine's XML reader: the document the join's
   queries read as $evidence and the queue view takes as its parameter."
  (need-system "cl-xml-vocabularies/xslt")
  (call "PARSE-XML" "CL-XML-VOCABULARIES/DOM" (evidence-xml :root root :today today :window window)))

(defparameter +queue-xsl+ "docs/decisions/queue-to-md.xsl"
  "The queue view's stylesheet (private with the register).")

(defparameter +queue-page+ "docs/decisions/queue.md"
  "The queue view's page: private and untracked (.gitignore), since it moves
   with every commit and every day.")

(defun render-queue-view (&key (root (root)) (evidence (evidence-document :root root)))
  "The queue view (decision of 2026-12-06): the register transformed by
   +QUEUE-XSL+ with EVIDENCE (EVIDENCE-DOCUMENT) as its parameter, as a
   string — the rows decided and not yet done by action with their ages,
   the deferred rows, David's own acts and the questions not answered."
  (need-system "cl-xml-vocabularies/xslt")
  (let ((sheet (path +queue-xsl+ root)))
    (call "TRANSFORM-TO-STRING" "CL-XML-VOCABULARIES/XSLT"
          (parse sheet) (parse (path +register+ root))
          :parameters (list (cons "evidence" evidence))
          :base-uri (call "PATH-TO-FILE-URI" "CL-XML-VOCABULARIES/FN" (truename sheet)))))

(defun write-queue-view (&key (root (root)) (file (path +queue-page+ root)) (evidence (evidence-document :root root)))
  "Write the queue view to FILE (by default docs/decisions/queue.md,
   private and untracked). Returns FILE."
  (write-text file (render-queue-view :root root :evidence evidence)))

(defparameter *review-queries*
  '((:reconsidered
     "Defaults later reversed or reconsidered: a row first settled by acceptance (an `apply recommendations' answer, a standing rule, or no words of David's) that a later row supersedes, or that David takes up again, on a later day, in words of his own."
     "string-join(//*:row[let $a := *:answer[1] return (not($a/@verbatim) or matches($a, 'recommend', 'i')) and (@status = 'superseded' or exists(*:answer[@verbatim][@date gt $a/@date][not(matches(normalize-space(.), '^[0-9 ,and to-]*(apply|go with|as) (the )?recommend[a-z]*\\.?$', 'i'))]))] ! (let $a := *:answer[1] return concat(@n, ' | ', @date, ' | ', @status, if (@superseded-by) then concat(' by ', @superseded-by) else '', ' | ', @kind, ' | taken up again ', string-join(distinct-values(*:answer[@date gt $a/@date]/@date), ' '))), codepoints-to-string(10))")
    (:conflicts
     "Decisions that may conflict: rows decided on different days that read one specification section (each section once), and spec-reading entries whose catalogue cases pin a reading the entry does not choose."
     "string-join((for $s in distinct-values(//*:row/*:section[@resolved = 'yes']/concat(@key, '#', @anchor)) return let $rows := //*:row[@status = ('decided', 'applied-by-default', 'superseded')][*:section[@resolved = 'yes'][concat(@key, '#', @anchor) = $s]] return if (count($rows) ge 2 and count(distinct-values($rows/@date)) ge 2) then concat('section ', $s, ' | ', string-join($rows/@n, ' ')) else (), //*:row[*:reading/*:cases/*:case[contains(@answers, 'booked')]] ! concat('entry ', @n, ' | the catalogue pins a reading the entry does not choose | ', string-join(*:reading/*:cases/*:case[contains(@answers, 'booked')]/@name, ' '))), codepoints-to-string(10))")
    (:not-acted
     "Recommendations accepted and never acted on: rows decided or applied whose recommendation begins with work (a plan, a fix, a re-record, a move) and that nothing followed — no plan named, no record's reason, no commit."
     "string-join(//*:row[@status = ('decided', 'applied-by-default')][not(*:followed/*)][matches(normalize-space(*:recommendation), '^(\\S+\\s){0,2}(->|→|own plan|small plan|a plan|plan |fix|re-record|regenerat|repair|add |move)', 'i')] ! concat(@n, ' | ', @date, ' | ', @topic, ' | ', @kind), codepoints-to-string(10))")
    (:clusters
     "Clusters that suggest a missing higher rule: a phrase recurring in eight or more housekeeping decisions, and a specification section that three or more rows read."
     "string-join((for $p in ('re-record|ceiling|floor', 'book(ed|ing)', 'port.{0,40}(follow|adopt|mirror)|follow(s)? CL', 'upstream|qt4cg', 'catalogue', 'citation|re-cit', 'census', 'own plan|small plan|light lane', 'next touch|at the next|later|when .{0,20} lands', 'no change|leave|keep') return let $rows := //*:row[@kind = 'housekeeping'][@status = ('decided', 'applied-by-default')][matches(string-join((*:question, *:recommendation), ' '), $p, 'i')] return if (count($rows) ge 8) then concat('phrase ', $p, ' | ', count($rows), ' rows | ', string-join(subsequence($rows/@n, 1, 15), ' ')) else (), for $s in distinct-values(//*:row/*:section[@resolved = 'yes']/concat(@key, '#', @anchor)) return let $rows := //*:row[*:section[@resolved = 'yes'][concat(@key, '#', @anchor) = $s]] return if (count($rows) ge 3) then concat('section ', $s, ' | ', count($rows), ' rows | ', string-join($rows/@n, ' ')) else ()), codepoints-to-string(10))")
    (:mislabelled
     "Reference-level questions settled as housekeeping: rows of kind housekeeping, settled by acceptance, that read a specification section spec-queries places, or whose question speaks of a reading, the text, implementation-defined behaviour, the W3C suite, conformance or upstream."
     "string-join(//*:row[@kind = 'housekeeping'][@status = ('decided', 'applied-by-default', 'superseded')][*:section[@resolved = 'yes'] or matches(string(*:question), '§|(^|\\W)readings?(\\W|$)|the text|implementation-(defined|dependent)|W3C|upstream|qt4cg|conform', 'i')] ! concat(@n, ' | ', @date, ' | ', @topic, ' | ', string-join(*:section[@resolved = 'yes']/concat(@key, ' §', @number), ', ')), codepoints-to-string(10))")
    (:decided-without-action
     "Decided and never carried out (internal record of 2026-12-06, decision of 2026-12-06): rows decided or applied by default whose action is a plan, a lane or a port, that no investigation record cites in its reasons and no commit names (in a Reason trailer or its message) and whose action plan has no record in this tree, N days (the evidence's window, *ACTION-WINDOW-DAYS*) or more after the decision's latest answer; a record's opening text alone does not count (it may name a decision it only reads). Report-only."
     "let $e := $evidence/*, $today := xs:date($e/@today), $w := xs:integer($e/@window), $cited := $e/*:cited[exists(tokenize(@via)[. ne 'record-text'])]/@n/string(), $records := $e/*:record/@id/string() return string-join(//*:row[@status = ('decided', 'applied-by-default')][@action = ('plan', 'lane', 'port')][not(string(@n) = $cited)][not(tokenize(string(@action-plan)) = $records)] ! (let $d := max((xs:date(@date), *:answer/@date ! xs:date(.))), $age := days-from-duration($today - $d) return if ($age ge $w) then concat(@n, ' | decided ', $d, ' | ', $age, ' days | ', @action, if (@action-plan) then concat(' ', @action-plan, ' (no record in this tree)') else ' (no plan numbered)', ' | ', @status, ' | ', @topic) else ()), codepoints-to-string(10))")
    (:open-but-executed
     "Done but still open (internal record of 2026-12-06, decision of 2026-12-06): rows of status open that an investigation record names in its reasons as the decision it carries out. Report-only."
     "let $e := $evidence/* return string-join(//*:row[@status = 'open'] ! (let $n := string(@n), $c := $e/*:cited[@n = $n][tokenize(@via) = 'record-reason'] return if ($c) then concat(@n, ' | asked ', @date, ' | ', @topic, ' | carried out by ', string($c/@reason-by), if ($c/@closed-record) then ' (a closed record)' else ' (an open record)') else ()), codepoints-to-string(10))")
    (:open
     "Questions asked and not yet answered."
     "string-join(//*:row[@status = 'open'] ! concat(@n, ' | ', @date, ' | ', @topic, ' | asked in ', string-join(distinct-values(*:asked-in/@plan), ' ')), codepoints-to-string(10))"))
  "The review queries over the register (decision of 2026-12-06): (NAME DOC XPATH),
   XPATH evaluated with the register's document as the context item, one
   candidate a line, each line numbers and attributes only (the register's
   quoted text stays in the register). Candidates, not verdicts: each is a
   question to put to David. REVIEW runs them.")

(defun review (&key (root (root)) (doc (parse (path +register+ root))) (stream *standard-output*)
                    (queries *review-queries*) evidence)
  "Run QUERIES (*REVIEW-QUERIES*) over ROOT's register, printing each
   query's name, intent and candidate lines to STREAM (NIL prints
   nothing). A query that reads $evidence (the join, internal record of 2026-12-06) gets
   EVIDENCE, by default ROOT's EVIDENCE-DOCUMENT, made once. Returns ((NAME
   . LINES) ...).

   Unit: one LINE per candidate."
  (let ((variables nil))
    (loop for (name doc-string xpath) in queries
          for found = (lines (xpath-string xpath doc
                                           (when (search "$evidence" xpath)
                                             (or variables
                                                 (setf variables
                                                       (list (cons "evidence"
                                                                   (or evidence (evidence-document :root root)))))))))
          do (when stream
               (format stream "~&== ~(~a~) — ~d candidate~:p~%   ~a~%~{   ~a~%~}" name (length found) doc-string found))
          collect (cons name found))))

;;; THE DEFAULTS PAGE (decision of 2026-12-06, internal record of 2026-12-06): the rows applied by
;;; default, for David to skim and reverse. A reversal is a later row whose
;;; answer says so; MARK-SUPERSEDED writes it into the earlier row, so the
;;; page, which lists status applied-by-default only, drops it.

(defparameter +defaults-xsl+ "docs/decisions/defaults-to-md.xsl"
  "The defaults page's stylesheet (private with the register).")

(defparameter +defaults-page+ "docs/decisions/defaults.md"
  "The defaults page: private and untracked (.gitignore), as the queue view
   is.")

(defun answer-texts (body)
  "The text of each answer element in a row's BODY (ROW-SPANS' third part)."
  (loop for at = (search "<answer" body) then (search "<answer" body :start2 next)
        for close = (and at (position #\> body :start at))
        for empty = (and close (char= #\/ (char body (1- close))))
        for end = (and close (if empty close (or (search "</answer>" body :start2 close) (length body))))
        for next = (and end (1+ end))
        while (and at close)
        collect (if empty "" (subseq body (1+ close) end))))

(defun reversed-numbers (text)
  "The row numbers an answer's TEXT reverses: `NNNN no' and `NNNN instead'
   (the replies the defaults page asks for), `reverses NNNN' and `supersedes
   NNNN', read word by word, case ignored; `NNNN no longer' and `NNNN no
   more' are not replies."
  (let ((words (uiop:split-string (string-downcase text)
                                  :separator '(#\Space #\Tab #\Newline #\Return #\, #\; #\: #\. #\( #\) #\" #\'))))
    (setf words (remove "" words :test #'string=))
    (flet ((number-p (w) (and (plusp (length w)) (every #'digit-char-p w))))
      (loop for (w next after) on words
            when (and next (number-p w) (member next '("no" "instead") :test #'string=)
                      (not (and (string= next "no") (member after '("longer" "more") :test #'equal))))
              collect (parse-integer w)
            when (and next (number-p next) (member w '("reverses" "supersedes") :test #'string=))
              collect (parse-integer next)))))

(defun supersessions (text)
  "Each (OLD NEW) of the register TEXT where an answer of row NEW reverses
   row OLD (REVERSED-NUMBERS), OLD is earlier than NEW and OLD's status is
   still applied-by-default: the defaults a later row supersedes and nothing
   has marked yet. The first later row to reverse a row is its NEW."
  (let ((spans (row-spans text))
        (status (make-hash-table))
        (found '()))
    (loop for (n tag) in spans when n do (setf (gethash n status) (attr-in tag "status")))
    (loop for (new nil body) in spans
          when new
            do (dolist (old (reversed-numbers (format nil "~{~a~^ ~}" (answer-texts body))))
                 (when (and (< old new)
                            (equal (gethash old status) "applied-by-default")
                            (not (assoc old found)))
                   (push (list old new) found))))
    (nreverse found)))

(defun mark-superseded (&key (root (root)) (file (path +register+ root)))
  "Mark in FILE each default a later row supersedes (SUPERSESSIONS): its
   status superseded and superseded-by the later row, in the place the
   grammar gives them; nothing else in the text moves. Writes FILE only when
   it marks a row. Returns the (OLD NEW) pairs marked."
  (let* ((text (uiop:read-file-string file :external-format :utf-8))
         (marks (supersessions text))
         (needle " status=\"applied-by-default\""))
    (when marks
      (loop for (old new) in marks
            for tag = (search (format nil "<row n=\"~d\"" old) text)
            for at = (search needle text :start2 tag :end2 (position #\> text :start tag))
            do (setf text (concatenate 'string (subseq text 0 at)
                                       (format nil " status=\"superseded\" superseded-by=\"~d\"" new)
                                       (subseq text (+ at (length needle))))))
      (write-text file text)
      (setf *index* nil))
    marks))

(defun render-defaults-view (&key (root (root)))
  "The defaults page (decision of 2026-12-06) as a string: ROOT's register transformed
   by +DEFAULTS-XSL+ — the rows applied by default, grouped by the answer
   that applied them, newest first, with how David reverses one."
  (render +defaults-xsl+ :root root))

(defun write-defaults-view (&key (root (root)) (file (path +defaults-page+ root)))
  "Mark the defaults later rows reverse (MARK-SUPERSEDED, which writes the
   register when it marks one), then write the defaults page to FILE (by
   default docs/decisions/defaults.md, private and untracked). Returns FILE
   and the (OLD NEW) pairs marked."
  (let ((marked (mark-superseded :root root)))
    (values (write-text file (render-defaults-view :root root)) marked)))
