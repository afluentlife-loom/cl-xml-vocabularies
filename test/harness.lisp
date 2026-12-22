;;;; harness.lisp — Test infrastructure.
;;;;
;;;; Two modes:
;;;; 1. generate-mocks: Run Plexippus XPath against real XML documents,
;;;;    capture results as mock data for testing.
;;;; 2. run-tests: Verify new implementations against mock data + direct tests.

(in-package #:cl-xml-vocabularies/test)

;;; ===================================================================
;;; Navigator spellings of the STP accessors the drivers grew up on
;;; ===================================================================
;;;
;;; The conformance drivers (qt3, xslt30, xqueryx) read catalogs, test
;;; sets, sources and RESULTS. Until 2026-08-19 they did so with cxml-
;;; stp's own API, which is why every transform result had to be
;;; materialised into an stp:document for them — the `:finish
;;; :document` contract existed for its readers. Now they read through
;;; the navigator and are indifferent to which backend built the tree.
;;; These four are the shim; they live here because harness loads
;;; first and every driver uses them.

(declaim (inline elt-p text-p))
(defun elt-p (n) (eq :element (nav:node-type n)))
(defun text-p (n) (eq :text (nav:node-type n)))

(defun element-children (node)
  "NODE's element children — STP's list-children filtered to elements."
  (remove-if-not #'elt-p (nav:child-nodes node)))

(defun attribute-value (elem local-name &optional (uri ""))
  "ELEM's attribute LOCAL-NAME in URI (default: no namespace), or NIL —
   STP's ATTRIBUTE-VALUE. Attributes are an AXIS in the navigator, not
   a keyed lookup, so this is a search."
  (let ((a (find-if (lambda (a) (and (string= (nav:local-name a) local-name)
                                     (equal (or (nav:namespace-uri a) "") uri)))
                    (nav:axis-attribute elem))))
    (and a (nav:string-value a))))

;;; ===================================================================
;;; The consing instrument: bytes consed, to the byte
;;; ===================================================================
;;;
;;; The per-set runners that feed the consing ceilings
;;; (test/consing-ceilings.lisp) — RUN-QT3-ALL-IMPLEMENTED,
;;; RUN-XSLT30-GATE, RUN-XSLT30-CEILINGS — read through this, once
;;; before a set and once after. It lives here because harness loads
;;; before both drivers.

(defun bytes-consed-exactly ()
  "The bytes this thread has consed to date, counted to the byte: the
   thread's open allocation region is closed first, then
   SB-EXT:GET-BYTES-CONSED is read.

   WHY THE REGION IS CLOSED. GET-BYTES-CONSED counts the bytes of
   allocation regions that have CLOSED; what the open region holds is
   not in it yet. Measured 2026-11-10, SBCL 2.6.9, arm64 (a region's
   page, SB-VM:GENCGC-PAGE-BYTES, is 65,536 there): (make-list 10) read
   0 bytes by GET-BYTES-CONSED alone and 160 with the region closed
   before each reading; (make-list 1000) read 16,000. A set's figure
   read bare therefore moves by up to a region or more at each end, by
   how full the regions happen to be: fn/dateTime.xml read 1.93 to 2.15
   MB across five gate-order images of the same trees, against an exact
   2,055,536 bytes (integration i75, decision of 2026-11-10 (a)). Closed first,
   two readings in the same order differ only by what the code did.

   Only the CALLING thread's region is closed; the conformance runners
   run their sets on one thread.

   SB-VM::CLOSE-THREAD-ALLOC-REGION is SBCL-internal, so it is looked
   up by name when this file is loaded. A build without it reads
   GET-BYTES-CONSED bare — the region-granular figure the ceilings were
   read with before 2026-11-10 — and says so once, at load, never an
   error.

   ANOTHER LISP (internal record of 2026-12-12) reads the host layer's count,
   HOST:BYTES-CONSED, with no region to close. Not the LOAD-TIME-VALUE
   below: Clozure CL 1.14's COMPILE-FILE takes a LOAD-TIME-VALUE whose
   value is NIL for true where it is tested bare (WHEN CLOSE), and
   funcalls NIL (data/host-differences.sexp ccl-load-time-value-nil-test,
   held by the ccl-smoke label's load-time-value census)."
  #-sbcl
  (cl-xml-vocabularies/host:bytes-consed)
  #+sbcl
  (let ((close (load-time-value
                (let ((s (find-symbol "CLOSE-THREAD-ALLOC-REGION" "SB-VM")))
                  (if (and s (fboundp s))
                      (fdefinition s)
                      (progn
                        (format t "~&  NOTE consing instrument: SB-VM::CLOSE-THREAD-ALLOC-REGION is absent from this SBCL; bytes consed are read bare, by closed allocation region (±a region per reading)~%")
                        nil))))))
    (when close (funcall close))
    (sb-ext:get-bytes-consed)))

;;; ===================================================================
;;; Test framework (minimal, no dependencies)
;;; ===================================================================

(defvar *test-count* 0)
(defvar *pass-count* 0)
(defvar *fail-count* 0)

(defvar *skip-count* 0
  "Cells this host could not run, each counted by SKIP-CHECK with the
   facility it lacks named. A cell that needs swiftc, osascript or an
   optional corpus was simply absent on a host without it, so one suite
   reported 1777 cells on the x86-64 Intel Mac MBP and 1730 on the x86-64 Linux machine, both `skip 0'
   (intel-gh H1, 2026-10-22): the populations differed and nothing said
   why. A skip keeps the population and says why.")

(defvar *failures* nil
  "List of names of tests that failed during the last run. Kept for
   backward-compatible `report` output — the richer structure is in
   `*failure-records*`.")

(defvar *failure-records* nil
  "For each failed test, a plist of
     (:name … :expected … :actual … :test … :captured …)
   where :captured is an alist of post-mortem state the test explicitly
   stashed via CAPTURE-STATE. For CHECK-ERROR misses, :expected is
   :error-signalled, :actual is :no-error; for CHECK-ERROR that caught
   a wrong condition type (rare — currently CHECK-ERROR takes any
   error) the record carries the condition object under :actual.
   Surfaced so a post-run session can probe the values that didn't
   match, not just the test names.")

(defvar *current-test-captures* nil
  "Alist of (key . value) pairs the currently-running test has
   stashed via CAPTURE-STATE. Rebound per-test by WITH-TEST-CAPTURES;
   drained onto *failure-records* when a test fails.")

(defvar *check-observer* nil
  "NIL, or a function of (NAME PASSED EXPECTED ACTUAL) told about every
   CHECK and CHECK-ERROR outcome. The gate points it at its results stream
   (tools/gate-results.lisp) while one is open; otherwise it stays NIL and
   costs CHECK one test (2026-10-07, narrative gate-results-stream-2026-10).")

(defvar *case-observer* nil
  "NIL, or a function of (CORPUS SET RECORDS) told about every corpus test
   SET a driver ran: RECORDS is the set's cases in run order, each a
   passing case's NAME, or (NAME OUTCOME CODE REASON) — read either with
   CASE-RECORD — OUTCOME one of :pass :fail :refused
   :skipped :excluded, CODE the error code a failing case raised (or NIL),
   REASON why a case was skipped, refused or excluded (a keyword or the
   driver's text). The gate points it at its results stream, which writes
   one <cases> element per set (tools/gate-results.lisp); the complement
   pass points it at its own. NIL costs a driver one test per case
   (afl-tog T1, 2026-10-22, docs/backlog/test-outcome-graph.xhtml).")

(defvar *case-corpus* nil
  "The corpus a driver's records name, when a caller runs another corpus
   through it: QT4 through the QT3 driver, XSLT 4.0 through the XSLT 3.0
   one (test/gate-40.lisp binds it). NIL means the driver's own.")

(defvar *case-selector* nil
  "NIL, or a function of (SET CASE) choosing which cases of a set a driver
   runs — a BAND's selection (internal record of 2026-11-28, decisions of 2026-11-27 and 2026-11-27: QT4's
   3.1-only cases at 3.1, XSLT 4.0's 3.0-only cases at 3.0, each in a set
   whose other cases the 4.0 gate runs). SET is the driver's name for the
   set (the QT3 driver's file path, the XSLT driver's set name), CASE the
   test-case element. It answers T (run the case), NIL (not this run's: not
   run, counted or recorded) or a reason keyword (skipped and recorded with
   that reason — a route to the suite that runs it). Read by CASE-SELECTED
   before a case does any work; NIL, every case, as without a band.")

(defvar *case-records* :off
  "The open set's records, newest first, while WITH-CASE-RECORDS collects
   for an observer; :OFF otherwise, when NOTE-CASE does nothing.")

(defvar *case-code* nil
  "The error code the case being judged raised, set by a driver's verdict
   path (NOTE-CASE-CODE) and read by NOTE-CASE. Bound per set by WITH-CASE-RECORDS; cleared by each
   NOTE-CASE.")

(defvar *case-reason* nil
  "Why the case being judged did not run, set by a driver path that knows
   it (a translator's refusal) and read by NOTE-CASE. Bound per set by WITH-CASE-RECORDS; cleared by each
   NOTE-CASE.")

(defvar *case-value* :none
  "What the case being judged returned, set by a driver's verdict path
   (NOTE-CASE-VALUE) once its evaluation answered, :NONE before (an empty
   sequence is NIL, a value). NOTE-CASE keeps it, with its renderer, for a
   :FAIL on *CASE-VALUES*; it is rendered and digested only when the gate
   writes the set's records (CASE-VALUE-DIGEST), outside the window a set's
   consing is measured in. Bound per set by WITH-CASE-RECORDS; cleared by
   each NOTE-CASE (internal record of 2026-11-29, decision of 2026-11-29).")

(defvar *case-value-renderer* nil
  "The function of one value that renders *CASE-VALUE* as the text its
   digest is taken of — the drivers' CASE-VALUE-RENDERING. Set with it by
   NOTE-CASE-VALUE.")

(defvar *case-values* '()
  "The open set's failing cases' values, newest first, each (NAME VALUE
   RENDERER), collected by NOTE-CASE while WITH-CASE-RECORDS collects for an
   observer, and read by the gate's case observer inside that extent: a
   :FAIL record's wrong value, digested when the gate writes the set
   (internal record of 2026-11-29).")

(defvar *case-pass-code* nil
  "True when the verdict path of the case being judged passed a raise
   whose code no comparison fixed — the catalogue accepts any code, or one
   of several, or the mismatch is declared — so NOTE-CASE records the pass
   with its code (NOTE-CASE-PASS-CODE; internal record of 2026-11-29). Cleared by each
   NOTE-CASE.")

(defmacro with-case-records ((corpus set) &body body)
  "Run BODY — one test set — collecting its NOTE-CASE records, then hand
   them to *CASE-OBSERVER* as (CORPUS SET RECORDS), with *CASE-CORPUS*
   ahead of CORPUS. Collects nothing when there is no observer. BODY's
   values are returned. *CASE-CODE* and *CASE-REASON* are bound here, per
   set, and cleared by each NOTE-CASE, so a driver need not bind them per
   case and nothing it leaves in them escapes the set. So are the failing
   cases' values (*CASE-VALUES*, with *CASE-VALUE* and its renderer) and
   *CASE-PASS-CODE* (internal record of 2026-11-29), which the observer reads inside this
   extent."
  `(let ((*case-records* (if *case-observer* '() :off))
         (*case-code* nil)
         (*case-reason* nil)
         (*case-value* :none)
         (*case-value-renderer* nil)
         (*case-values* '())
         (*case-pass-code* nil))
     (multiple-value-prog1 (progn ,@body)
       (when (and *case-observer* (listp *case-records*))
         (funcall *case-observer* (or *case-corpus* ,corpus) ,set
                  (nreverse *case-records*))))))

(defun note-case (name outcome &key code reason)
  "Record one case's outcome in the open set (WITH-CASE-RECORDS) and return
   OUTCOME. CODE and REASON default to what the verdict path left in
   *CASE-CODE* and *CASE-REASON*; a pass carries neither, unless its path
   marked its code as one no comparison fixed (*CASE-PASS-CODE*), when it
   is recorded (NAME :PASS CODE NIL). A :FAIL whose evaluation answered
   keeps its value for the observer (*CASE-VALUES*; internal record of 2026-11-29)."
  (when (listp *case-records*)
    ;; a pass is its NAME alone: one cons per passing case, not five, inside
    ;; the window a set's consing is measured in (CASE-RECORD reads it)
    (push (cond ((not (eq outcome :pass))
                 (list name outcome
                       (or code (and (eq outcome :fail) *case-code*))
                       (or reason *case-reason*)))
                ((and *case-pass-code* (or code *case-code*))
                 (list name :pass (or code *case-code*) nil))
                (t name))
          *case-records*)
    (when (and (eq outcome :fail) (not (eq *case-value* :none)))
      (push (list name *case-value* *case-value-renderer*) *case-values*))
    ;; the next case starts clean
    (setf *case-code* nil *case-reason* nil
          *case-value* :none *case-value-renderer* nil *case-pass-code* nil))
  outcome)

(defun case-record (record)
  "RECORD as (NAME OUTCOME CODE REASON …): a passing case is recorded as
   its NAME alone (NOTE-CASE), every other outcome as the list itself."
  (if (stringp record) (list record :pass nil nil) record))

(defun case-selected (set case)
  "Whether CASE of SET runs in this run: T, NIL or a reason keyword, as
   *CASE-SELECTOR* answers; T when there is no selector."
  (if *case-selector* (funcall *case-selector* set case) t))

(defun note-case-code (condition-or-code)
  "The case being judged raised CONDITION-OR-CODE — a condition, read with
   the engine's ERROR-CODE-NAME, or a code string. Kept only while records
   are collected, so a gate without an observer pays one test. The reader
   is called bare (internal record of 2026-11-26): its failure is raised, never recorded as a
   case that raised no code.

   A condition's code is recorded BY ITS EXPANDED NAME (decision of 2026-11-29,
   internal record of 2026-12-01), as QT3-RAISED-CODE renders it: the local part in the
   standard error namespace, else the EQName `Q{uri}local'. Until internal record of 2026-12-01
   it was ERROR-CODE-QNAME's lexical form with its prefix cut, so fn-error-2's
   myerr:toohighsal was registered `toohighsal', and a code moving to
   another namespace with the same local name moved nothing."
  (when (listp *case-records*)
    (let ((code (if (typep condition-or-code 'condition)
                    (funcall (find-symbol "ERROR-CODE-NAME" "CL-XML-VOCABULARIES/XSLT")
                             condition-or-code)
                    (and condition-or-code (princ-to-string condition-or-code)))))
      ;; a code string, as the catalogues write one: `err:XPTY0004' is
      ;; XPTY0004; an EQName `Q{uri}local' is kept whole
      (setf *case-code*
            (if (and code (not (eql 0 (search "Q{" code))) (position #\: code))
                (subseq code (1+ (position #\: code)))
                code)))))

(defun note-case-reason (reason)
  "The case being judged did not run, for REASON (a translator's refusal,
   say). Kept only while records are collected, inside the set's own
   binding (WITH-CASE-RECORDS)."
  (when (listp *case-records*)
    (setf *case-reason* reason)))

(defun note-case-value (value renderer)
  "The case being judged returned VALUE, rendered for its digest by
   RENDERER (a function of one value answering a string). Kept only while
   records are collected; NOTE-CASE keeps it for a :FAIL (internal record of 2026-11-29). Two
   assignments: nothing is rendered or consed here, inside the window a
   set's consing is measured in."
  (when (listp *case-records*)
    (setf *case-value* value *case-value-renderer* renderer)))

(defun note-case-pass-code ()
  "The case being judged passes a raise whose code no comparison fixed
   (any code accepted, one of several, a declared mismatch): NOTE-CASE
   records the pass with the code NOTE-CASE-CODE noted, so the gate's case
   register sees the code move (internal record of 2026-11-29, decision of 2026-11-29)."
  (when (listp *case-records*)
    (setf *case-pass-code* t)))

(defun case-raise-code (condition)
  "The code a case that ended in CONDITION is registered with, in a suite
   whose cases name no error codes (internal record of 2026-12-01, decision of 2026-11-29: the DAWG,
   Schematron and RELAX NG suites; a case another suite's driver crashed
   in): the engine's code BY ITS EXPANDED NAME when the condition
   carries one (XSLT:ERROR-CODE-QNAME without its fallback, then
   ERROR-CODE-NAME, as NOTE-CASE-CODE records one), else `condition:' and
   the condition's type, package-qualified, lower case — never a code the
   engine did not raise (internal record of 2026-11-26 F2). Both readers are called bare
   (internal record of 2026-11-26). The gate's flush calls this for a record whose code is a
   condition (VERIFY::%FLUSH-PENDING-CASES)."
  (if (funcall (find-symbol "ERROR-CODE-QNAME" "CL-XML-VOCABULARIES/XSLT") condition nil)
      (funcall (find-symbol "ERROR-CODE-NAME" "CL-XML-VOCABULARIES/XSLT") condition)
      (let ((type (type-of condition)))
        (format nil "condition:~(~a~)"
                (if (and (symbolp type) (symbol-package type))
                    (format nil "~a::~a" (package-name (symbol-package type)) (symbol-name type))
                    (princ-to-string type))))))

(defun case-value-host-roots ()
  "The host's own directories a wrong value can name, each (TEXT . TOKEN),
   longest first: the corpus cache (CORPUS-CACHE:CACHE-ROOT, where the
   suites read every corpus) and this tree, each as the one rule writes it
   as a file: URI (FN::PATH-TO-FILE-URI) and as its native namestring.
   CASE-VALUE-DIGEST writes TOKEN for each, so a digest booked on one host
   is the digest on another (internal record of 2026-12-17: xslt40's catalog-001 answers the
   invalid test set's URI under the cache, and its row, booked on M4 under
   /Users/…, was a finding on every Linux host under /home/…)."
  (let ((roots (remove nil (list (cons (ignore-errors (funcall (find-symbol "CACHE-ROOT" "CORPUS-CACHE")))
                                       "{corpora}/")
                                 (cons (ignore-errors (asdf:system-source-directory :cl-xml-vocabularies))
                                       "{tree}/"))
                       :key #'car))
        (out '()))
    (dolist (root roots)
      (let ((native (namestring (car root))))
        (push (cons (cl-xml-vocabularies/fn::path-to-file-uri native)
                    (concatenate 'string "file:///" (cdr root)))
              out)
        (push (cons native (cdr root)) out)))
    (sort out #'> :key (lambda (pair) (length (car pair))))))

(defun case-value-digest (value renderer)
  "The digest of a failing case's wrong VALUE: RENDERER's text for it, with
   every printed object address (` {10047A3B13}') taken out and each of the
   host's own directories written as its token (CASE-VALUE-HOST-ROOTS;
   internal record of 2026-12-17), as a 64-bit
   FNV-1a over its characters' codes, 16 hex digits. A rendering that
   signals is digested as `unrenderable:' and the condition's type, so the
   digest names its own failure rather than vanishing. Called when the
   gate writes a set's records, never inside the set (internal record of 2026-11-29)."
  (let ((text (handler-case
                  (let ((s (cl-ppcre:regex-replace-all " ?\\{[0-9A-Fa-f]{6,}\\}" (funcall renderer value) "")))
                    (dolist (root (case-value-host-roots) s)
                      (setf s (cl-ppcre:regex-replace-all (cl-ppcre:quote-meta-chars (car root)) s
                                                          (cdr root)))))
                (error (e) (format nil "unrenderable:~a" (type-of e)))))
        (h #xcbf29ce484222325))
    (loop for ch across text
          do (setf h (logand (* (logxor h (char-code ch)) #x100000001b3)
                             #xFFFFFFFFFFFFFFFF)))
    (format nil "~16,'0x" h)))

;;; ------------------------------------------------------------------
;;; A CHILD'S case sets, carried to its parent (internal record of 2026-12-07)
;;; ------------------------------------------------------------------
;;;
;;; A suite the gate runs in a child SBCL (tools/verify-everything.lisp's
;;; RUN-SUITE-IN-CHILD, -RETRYING) has no *CASE-OBSERVER* of the gate's: its
;;; WITH-CASE-RECORDS collected nothing, and scxml's set vanished from the
;;; results when internal record of 2026-12-07 moved it into a child (gate i420b's case-register,
;;; 47 findings). When the parent has an observer, the child's ENTRY runs inside
;;; CALL-COLLECTING-CASE-SETS, whose observer SERIALISES each set into the
;;; child's CHILD-RESULT answer; the parent hands each to REPLAY-CASE-SET,
;;; which gives its own *CASE-OBSERVER* the set through WITH-CASE-RECORDS
;;; itself, as the suite would have in the parent's image.

(defun %case-wire-string (string)
  "STRING as it crosses the child's one-line CHILD-RESULT: itself when it
   holds no line break, else (:WIRE . ESCAPED), backslash, LF and CR written
   \\\\, \\n and \\r. %CASE-UNWIRE reverses it."
  (if (find-if (lambda (c) (member c '(#\Newline #\Return))) string)
      (cons :wire
            (with-output-to-string (out)
              (loop for c across string
                    do (case c
                         (#\\ (write-string "\\\\" out))
                         (#\Newline (write-string "\\n" out))
                         (#\Return (write-string "\\r" out))
                         (t (write-char c out))))))
      string))

(defun %case-unwire (x)
  "X with every (:WIRE . ESCAPED) of %CASE-WIRE-STRING read back to its
   string, through conses."
  (cond ((and (consp x) (eq (car x) :wire) (stringp (cdr x)))
         (let ((s (cdr x)))
           (with-output-to-string (out)
             (loop with i = 0
                   while (< i (length s))
                   do (let ((c (char s i)))
                        (if (and (char= c #\\) (< (1+ i) (length s)))
                            (progn (write-char (case (char s (1+ i))
                                                 (#\n #\Newline)
                                                 (#\r #\Return)
                                                 (t (char s (1+ i))))
                                               out)
                                   (incf i 2))
                            (progn (write-char c out) (incf i))))))))
        ((consp x) (cons (%case-unwire (car x)) (%case-unwire (cdr x))))
        (t x)))

(defun %case-wire-reason (reason)
  "A record's REASON as it crosses: a keyword or NIL itself; another symbol as
   the keyword of its name (written the same, its name downcased); a string
   wired; anything else its PRINC text, wired."
  (cond ((null reason) nil)
        ((keywordp reason) reason)
        ((symbolp reason) (intern (symbol-name reason) "KEYWORD"))
        ((stringp reason) (%case-wire-string reason))
        (t (%case-wire-string (princ-to-string reason)))))

(defun %case-wire-record (record)
  "One NOTE-CASE RECORD as a child sends it: a passing NAME itself; else
   (NAME OUTCOME CODE REASON), a CODE that is a CONDITION named as the gate's
   flush names one (CASE-RAISE-CODE, which the parent would have called on
   it), every string wired. Readable with *READ-EVAL* off in CL-USER."
  (if (stringp record)
      (%case-wire-string record)
      (destructuring-bind (name outcome &optional code reason) record
        (list (%case-wire-string (if (stringp name) name (princ-to-string name)))
              outcome
              (cond ((null code) nil)
                    ((typep code 'condition) (%case-wire-string (case-raise-code code)))
                    ((stringp code) (%case-wire-string code))
                    (t (%case-wire-string (princ-to-string code))))
              (%case-wire-reason reason)))))

(defun %case-wire-value (entry)
  "One *CASE-VALUES* ENTRY, (NAME VALUE RENDERER), as a child sends it:
   (NAME TEXT), TEXT what CASE-VALUE-DIGEST hashes before it takes the
   addresses out — RENDERER's text, or `unrenderable:' and the condition's
   type when it signals — so the parent's digest of TEXT under #'IDENTITY is
   the one the gate would have taken of VALUE."
  (destructuring-bind (name value renderer) entry
    (list (%case-wire-string (if (stringp name) name (princ-to-string name)))
          (%case-wire-string
           (handler-case (funcall renderer value)
             (error (e) (format nil "unrenderable:~a" (type-of e))))))))

(defun %case-wire-set (corpus set records values)
  "One set's (CORPUS SET RECORDS VALUES) as a child sends it, an element of
   CALL-COLLECTING-CASE-SETS' :CASE-SETS: %CASE-WIRE-RECORD of each record
   and %CASE-WIRE-VALUE of each failing value, newest first as *CASE-VALUES*
   holds them."
  (list (%case-wire-string (princ-to-string corpus))
        (%case-wire-string (if (stringp set) set (princ-to-string set)))
        (mapcar #'%case-wire-record records)
        (mapcar #'%case-wire-value values)))

(defun %child-plist-answer-p (x)
  "True when X is one proper plist with integer :PASS and :FAIL — the plist
   answer a child's ENTRY may give (VERIFY::%CHILD-PLIST-ANSWER's shape)."
  (and (consp x)
       (null (cdr (last x)))
       (evenp (length x))
       (integerp (getf x :pass))
       (integerp (getf x :fail))))

(defun call-collecting-case-sets (thunk)
  "In a CHILD SBCL whose parent has a case observer: call THUNK, which
   answers ENTRY's values as a list, with *CASE-OBSERVER* one that SERIALISES
   each set (%CASE-WIRE-SET, inside the set's extent, where *CASE-VALUES* is
   bound) — never the gate's own — and answer the list the child prints as
   CHILD-RESULT. With no set collected, THUNK's list itself: the base's
   answer. Else ONE plist: ENTRY's own plist answer (%CHILD-PLIST-ANSWER-P)
   with :CASE-SETS added, or (:VALUES LIST :CASE-SETS SETS); SETS in run
   order, each (CORPUS SET RECORDS VALUES). The parent reads it with
   VERIFY::%CHILD-CASE-SETS and replays each set (REPLAY-CASE-SET;
   internal record of 2026-12-07)."
  (let* ((sets '())
         (values (let ((*case-observer*
                         (lambda (corpus set records)
                           (push (%case-wire-set corpus set records *case-values*) sets)))
                       (*case-corpus* nil))
                   (funcall thunk))))
    (cond ((null sets) values)
          ((and (= 1 (length values)) (%child-plist-answer-p (first values)))
           (list (append (first values) (list :case-sets (reverse sets)))))
          (t (list (list :values values :case-sets (reverse sets)))))))

(defun replay-case-set (corpus set records values)
  "Hand one set a CHILD collected (CALL-COLLECTING-CASE-SETS) to this image's
   *CASE-OBSERVER* exactly as the suite's WITH-CASE-RECORDS would have here:
   through WITH-CASE-RECORDS itself, CORPUS as the child resolved it
   (*CASE-CORPUS* NIL), RECORDS in run order, and the failing cases' values
   bound as *CASE-VALUES* for the observer to read in the extent — each
   (NAME TEXT #'IDENTITY), so the digest the gate takes (CASE-VALUE-DIGEST)
   is the one it would have taken in-image. With no observer it does
   nothing, as the macro does. Answers how many records the set held
   (internal record of 2026-12-07)."
  (let ((corpus (%case-unwire corpus))
        (set (%case-unwire set))
        (records (%case-unwire records))
        (values (%case-unwire values))
        (*case-corpus* nil))
    (with-case-records (corpus set)
      (when (listp *case-records*)
        (setf *case-records* (reverse records)
              *case-values* (mapcar (lambda (v) (list (first v) (second v) #'identity))
                                    values))))
    (length records)))

(defun reset-counts ()
  (setf *test-count* 0
        *pass-count* 0
        *fail-count* 0
        *skip-count* 0
        *failures* nil
        *failure-records* nil))

(defvar *advisories* '()
  "The ADVISORIES the consing and skip ratchets printed in this image, newest
   first, each (SUITE TEXT): a set under half its consing ceiling
   (test/consing-ceilings.lisp), under its skip ceiling
   (test/skip-ceilings.lisp, the 4.0 gates' :tighten-skip). Each is a
   ceiling a later regression can hide under. Advisory one by one — a gate
   must not go red because something got better — but not unbounded:
   RUN-ALL's advisory-cap suite fails when more are outstanding than its
   cap (internal record of 2026-11-09, review G8: 54 such lines in gate i69a, none red). RUN-ALL
   empties it before the first suite.")

(defun note-advisory (suite text)
  "Register one advisory of SUITE (its label, \"xslt30-consing-ceilings\")
   saying TEXT on *ADVISORIES*; returns TEXT. The caller still prints it."
  (push (list suite text) *advisories*)
  text)

(defmacro with-test-captures (&body body)
  "Rebind *CURRENT-TEST-CAPTURES* to a fresh list around BODY so any
   CAPTURE-STATE calls during the test accumulate into a per-test
   scratch area. Intended to wrap a single test; composed test runners
   may wrap each CHECK individually."
  `(let ((*current-test-captures* nil))
     ,@body))

(defun capture-state (key value)
  "Stash VALUE under KEY on the current test's captured-state alist.
   If the test later fails, the capture list appears in the test's
   *failure-records* entry under :captured, so a post-run probe can
   inspect what the test was looking at when it diverged.

   No-op when called outside WITH-TEST-CAPTURES. Returns VALUE so
   the call can be inline-wrapped around a computation:
     (let ((x (capture-state :intermediate (expensive-compute))))
       (is (equal x 42)))"
  (push (cons key value) *current-test-captures*)
  value)

(defun %record-failure (&key name expected actual test condition)
  "Stash the failed check onto both *failures* (names-only, legacy)
   and *failure-records* (richer). Internal."
  (push name *failures*)
  (push (list :name name
              :expected expected
              :actual (or actual condition)
              :test (and test (or (nth-value 2 (function-lambda-expression test))
                                  test))
              :condition condition
              :captured (copy-alist *current-test-captures*))
        *failure-records*))

(defvar *unicode-pack-cells* nil
  "T inside WITH-UNICODE-PACK-CELLS: cells that ask for an installable Unicode
   version, which this host answers only from an installed pack (internal record of 2026-12-08
   slice 3, the in-repo sets left). A cell whose evaluation was refused
   UNICODE-PACK-ABSENT for the host's own pack directory is then a SKIP-CHECK
   naming the pack, never a failure: not applicable here, by name.")

(defvar *unicode-pack-absent* nil
  "The version a cell's evaluation found not installed (NOTE-UNICODE-PACK-ABSENT),
   read and cleared by the CHECK of that cell.")

(defvar *host-unicode-pack-directory*
  (let ((p (find-package "CL-XML-VOCABULARIES/TEXT")))
    (and p (symbol-value (find-symbol "*UNICODE-PACK-DIRECTORY*" p))))
  "The host's pack directory, as the image loaded it (NIL in a test system
   without the text layer). A cell that binds its own (a scratch directory, to
   provoke the refusal) is judged as written.")

(defun note-unicode-pack-absent (c)
  "Inside WITH-UNICODE-PACK-CELLS, note C's version when C refuses a pack of
   the host's own directory; declines, so the cell's own handler sees C."
  (flet ((text (name) (symbol-function (find-symbol name "CL-XML-VOCABULARIES/TEXT"))))
    (when (and *unicode-pack-cells*
               (equal (funcall (text "UNICODE-PACK-ABSENT-DIRECTORY") c) *host-unicode-pack-directory*))
      (setf *unicode-pack-absent* (funcall (text "UNICODE-VERSION-REFUSED-REQUESTED") c)))))

(defun call-with-unicode-pack-cells (thunk name)
  "Call THUNK, the test function NAME, with the pack-absent note armed. The
   note is taken where the refusal is signalled — an encapsulation of
   TEXT:CANONICAL-UNICODE-VERSION, removed after — so it runs inside any
   handler a cell establishes, which usually turns the refusal into a value
   (CHECK then counts the cell a skip). A refusal no cell handles ends NAME:
   its remaining cells are one skip naming the pack."
  (let* ((*unicode-pack-cells* t) (*unicode-pack-absent* nil)
         (text (find-package "CL-XML-VOCABULARIES/TEXT"))
         (canonical (find-symbol "CANONICAL-UNICODE-VERSION" text))
         (absent (find-symbol "UNICODE-PACK-ABSENT" text)))
    (host:unencapsulate canonical 'unicode-pack-cells)
    (host:encapsulate canonical 'unicode-pack-cells
                        (lambda (f version)
                          (handler-bind ((condition (lambda (c) (when (typep c absent) (note-unicode-pack-absent c)))))
                            (funcall f version))))
    (unwind-protect
         (block run
           (handler-bind ((condition
                            (lambda (c)
                              (when (and (typep c absent) *unicode-pack-absent*)
                                (let ((v (shiftf *unicode-pack-absent* nil)))
                                  (return-from run
                                    (skip-check (format nil "~(~a~): its remaining cells" name)
                                                (format nil "Unicode pack unicode-~a.tsv (tools/ucd-tables.sh pack ~a)" v v))))))))
             (funcall thunk)))
      (host:unencapsulate canonical 'unicode-pack-cells))))

(defmacro with-unicode-pack-cells (&body forms)
  "Run FORMS, each a test function's call whose cells may ask for an
   installable Unicode version, each under CALL-WITH-UNICODE-PACK-CELLS: a
   cell whose pack this host lacks is a skip naming the pack (internal record of 2026-12-08
   slice 3), and a function the refusal ends skips its remaining cells, by
   its name. The gate hosts build every pack, and there every cell runs."
  `(progn
     ,@(mapcar (lambda (form)
                 `(call-with-unicode-pack-cells (lambda () ,form) ',(if (consp form) (first form) form)))
               forms)))

(defun check (name expected actual &key (test #'equalp))
  "Compare EXPECTED and ACTUAL. Track pass/fail. Inside
   WITH-UNICODE-PACK-CELLS, a cell whose Unicode pack this host has not
   installed is a SKIP-CHECK naming it instead."
  (when *unicode-pack-absent*
    (let ((v (shiftf *unicode-pack-absent* nil)))
      (return-from check
        (skip-check name (format nil "Unicode pack unicode-~a.tsv (tools/ucd-tables.sh pack ~a)" v v)))))
  (incf *test-count*)
  (cond ((funcall test expected actual)
         (incf *pass-count*)
         (when *check-observer* (funcall *check-observer* name t expected actual))
         (format t "  ~A  ~A~%" #\+ name))
        (t
         (when *check-observer* (funcall *check-observer* name nil expected actual))
         (incf *fail-count*)
         (%record-failure :name name
                          :expected expected
                          :actual actual
                          :test test)
         (format t "  ~A  ~A~%     expected: ~S~%     got:      ~S~%"
                 #\x name expected actual))))

(defun check-error (name thunk)
  "Verify that THUNK signals an error."
  (incf *test-count*)
  (handler-case
      (progn (funcall thunk)
             (incf *fail-count*)
             (when *check-observer*
               (funcall *check-observer* name nil :error-signalled :no-error))
             (%record-failure :name name
                              :expected :error-signalled
                              :actual :no-error)
             (format t "  ~A  ~A (expected error, got none)~%" #\x name))
    (error ()
      (incf *pass-count*)
      (when *check-observer*
        (funcall *check-observer* name t :error-signalled :error-signalled))
      (format t "  ~A  ~A~%" #\+ name))))

(defun skip-check (name facility)
  "Count the cell NAME as a skip because this host lacks FACILITY (\"swiftc\",
   \"osascript (JXA)\", \"the optional corpus xforms11-tests\"): a cell, so
   the population is the same on every host, neither passed nor failed, and
   printed with the facility named. Call it with the very NAME the cell
   carries where the facility is present, and never evaluate the cell's
   value: it may need the absent facility (intel-gh H1, 2026-10-22)."
  (incf *test-count*)
  (incf *skip-count*)
  (format t "  ~A  ~A~%     skip: no ~A on this host~%" #\- name facility))

(defmacro with-spec-copies ((name &rest copies) &body body)
  "Run BODY, a cell or a run of cells that reads the spec copies COPIES (spec-
   cache keys, as SPEC-COPIES:COPY-PRESENT-P takes them; internal record of 2026-12-01). When one
   is absent — the public snapshot carries no specs/ — the cell NAME counts
   as one skip naming the copy (SKIP-CHECK), and BODY is not run. A reader
   inside BODY that reaches a copy COPIES does not list (SPEC-COPIES:
   REQUIRE-COPY) abandons BODY the same way. With every copy present BODY
   runs as it did."
  (let ((cell (gensym "CELL")) (skip (gensym "SKIP")) (absent (gensym "ABSENT")))
    `(let ((,cell ,name))
       (flet ((,skip (copy) (skip-check ,cell (spec-copies:copy-name copy)) nil))
         (let ((,absent (first (spec-copies:absent-copies (list ,@copies)))))
           (if ,absent
               (,skip ,absent)
               (spec-copies:call-skipping-absent (lambda () ,@body) #',skip)))))))

(defun report ()
  "Print the counts; (values pass fail), and skip third when SKIP-CHECK
   counted any — a suite with no host-dependent cell reports as before."
  (format t "~%~D tests: ~D passed, ~D failed~[~:;, ~:*~D skipped~]~%"
          *test-count* *pass-count* *fail-count* *skip-count*)
  (when *failures*
    (format t "Failures:~%~{  - ~A~%~}" (reverse *failures*)))
  (when *failure-records*
    (format t "~%Post-run introspection: ~D failure record~:P on ~
               *FAILURE-RECORDS* (name, expected, actual, test, ~
               condition, captured state). Probe with (find … ~
               *failure-records* :key (getf … :name) :test #'equal).~%"
            (length *failure-records*)))
  (if (plusp *skip-count*)
      (values *pass-count* *fail-count* *skip-count*)
      (values *pass-count* *fail-count*)))

(defun call-watching-reloads (thunk)
  "Call THUNK with ASDF:PERFORM watched for its extent: (values RELOADED
   RESULT). RELOADED is the names of the systems, loaded when THUNK began,
   that a LOAD-OP was performed on while it ran — a system this run had
   loaded, loaded again — in the order first met; NIL when none was. A
   system first loaded during THUNK is not one. RESULT is THUNK's values,
   as a list. Such a reload puts each reloaded file's code back over
   whatever the run redefined (internal record of 2026-11-26 F6: a falsification arm,
   silently), and a reload that compiles nothing leaves no new load time to
   see it by (internal record of 2026-11-14), so the watch is on the action, not the times.

   Made for the xforms label (internal record of 2026-11-27, its XR1) and moved here so every
   label's run is watched (internal record of 2026-11-27, decision of 2026-11-27): RUN-ALL's
   RUN-SUITE-FN calls each label through it. Re-entrant: each call
   encapsulates ASDF:PERFORM under a name of its own, so a watch inside a
   watch (xforms' inside its label's) sees what the outer one sees."
  (let ((loaded (asdf:already-loaded-systems))
        (reloaded '())
        (name (make-symbol "RELOAD-WATCH"))
        (result '()))
    (host:encapsulate 'asdf:perform name
                        (lambda (perform operation component &rest more)
                          (when (typep operation 'asdf:load-op)
                            (let ((system (asdf:component-name (asdf:component-system component))))
                              (when (member system loaded :test #'string=)
                                (pushnew system reloaded :test #'string=))))
                          (apply perform operation component more)))
    (unwind-protect (setf result (multiple-value-list (funcall thunk)))
      (host:unencapsulate 'asdf:perform name))
    (values (reverse reloaded) result)))

(defun load-without-reload (system &rest keys)
  "Load SYSTEM and reload no system already loaded; the system, as
   ASDF:FIND-SYSTEM gives it. When SYSTEM is loaded
   (ASDF:COMPONENT-LOADED-P) no ASDF session opens; when it is not,
   ASDF:LOAD-SYSTEM with KEYS and :FORCE-NOT every loaded system, so the
   session loads SYSTEM and those of its dependencies not yet loaded, and
   performs nothing on the rest.

   Why not ASDF:REQUIRE-SYSTEM (internal record of 2026-11-27 F3): in ASDF 3.3.1 that is
   (UNLESS (COMPONENT-LOADED-P S) (LOAD-SYSTEM S)) with no :FORCE-NOT, so
   a session for an absent system plans every loaded system below it, and
   in an image that met serapeum's cold-cache race (internal record of 2026-11-14) reloads ~40
   of them under the run — TEST-X51C's load of schematron did. Every
   in-image load in test/ and tools/ that internal record of 2026-11-27 censused as a mid-run
   load calls this (decision of 2026-11-28, internal record of 2026-11-28). A file LOADed where the test
   system may not be reaches this very DEFUN through
   tools/load-without-reload.lisp, which reads it out of this file."
  (unless (asdf:component-loaded-p system)
    (apply #'asdf:load-system system :force-not (asdf:already-loaded-systems) keys))
  (asdf:find-system system))

(defun %feature-gated-files ()
  "(PATHNAME . FEATURE) for each source file of this project's registered
   systems that ASDF loads only under an :IF-FEATURE (internal record of 2026-12-09: the layer's
   backends, src/host/facade.lisp under :SBCL and src/host/ccl.lisp under
   :CCL). Two such files under different features are ALTERNATIVES: one
   image loads one of them. Here, beside the harness, because two checks ask
   SM:DUPLICATE-FUNCTION-DEFINITIONS and must answer alike: discipline-guards'
   TEST-GUARD-NO-DUPLICATE-FUNCTION-DEFINITIONS and xqueryx-tests' L8."
  (let ((out '()))
    (labels ((walk (c)
               (let ((f (asdf/component:component-if-feature c)))
                 (when (and f (typep c 'asdf:cl-source-file))
                   (push (cons (namestring (asdf:component-pathname c)) f) out)))
               (when (typep c 'asdf:parent-component)
                 (mapc #'walk (asdf:component-children c)))))
      (dolist (name (asdf:registered-systems))
        (when (and (>= (length name) 19) (string= "cl-xml-vocabularies" name :end2 19))
          (let ((s (asdf:find-system name nil))) (when s (walk s))))))
    out))

(defun %feature-gated-alternatives-p (sites &optional (gated (%feature-gated-files)))
  "True when SITES, a duplicate's ((OPERATOR FILE ORDINAL) …) from
   SM:DUPLICATE-FUNCTION-DEFINITIONS, are once in each of several files no
   image loads together — each under its own :IF-FEATURE (GATED, from
   %FEATURE-GATED-FILES): a backend's alternatives, not a replacement
   (internal record of 2026-12-09's facade.lisp and ccl.lisp)."
  (let ((features (mapcar (lambda (s) (cdr (assoc (namestring (second s)) gated
                                                  :test #'string=)))
                          sites)))
    (and (every #'identity features)
         (= (length sites)
            (length (remove-duplicates (mapcar (lambda (s) (namestring (second s))) sites)
                                       :test #'string=))
            (length (remove-duplicates features :test #'equal))))))

(defun settle-heap ()
  "Prepare an allocation measurement: a full GC, then the post-collection
   work it queued, run HERE. GET-BYTES-CONSED is process-global, and on
   SBCL 2.6.9 a collection hands its after-work to the finalizer thread
   (src/code/final.lisp's RUN-PENDING-FINALIZERS: the after-GC hooks, the
   user finalizers, and on x86-64 SB-VM::IMMOBILE-CODE-DEALLOC-1 for every
   dead code object in immobile space), which then conses inside whatever
   is measured next. Called here it drains that queue on this thread,
   before the reading.

   Found twice on x86-64 (WSL2), never on the arm64 Macs, which have no
   immobile space: 2026-10-07, \"guard15 steady-state match-p conses zero
   bytes\" read 229,344 — the regex consed nothing (without the GC, or with
   a 0.5 s pause after it, 0); drained, every guard15 measurement is 0 on
   both. 2026-12-06 (internal record of 2026-12-06), xqueryx-tests' \"B1 bytes per
   xslt-params iteration\" read 3,587 against 1,150 in the label's image
   and 802 alone: the first full GC there left 14,208 dead code objects,
   whose deallocation consed 7,109,184 bytes on the finalizer thread inside
   the pin's 4000-iteration reading."
  (host:gc :full t)
  (host:run-pending-finalizers))

;;; Post-run accessors — probe *FAILURE-RECORDS* without hand-crafting
;;; GETF chains.

(defun failure-record (test-name)
  "Return the failure-record plist for TEST-NAME, or NIL if the test
   passed or wasn't run. String comparison on :name."
  (find test-name *failure-records*
        :key (lambda (r) (getf r :name))
        :test #'equal))

(defun failed-test-names ()
  "Vector of names of all failed tests in the most recent run, in
   recording order (most-recent first — reverse to replay in run
   order)."
  (map 'vector (lambda (r) (getf r :name)) *failure-records*))

;;; ===================================================================
;;; Mock generation from Plexippus XPath
;;; ===================================================================

(defvar *mock-documents* (make-hash-table :test 'equal)
  "Named XML documents parsed for mock generation.")

(defvar *mock-results* (make-hash-table :test 'equal)
  "Cache of (doc-name . xpath-expr) -> result for mock data.")

(defun register-document (name xml-string)
  "Parse and register an XML document for mock generation."
  (setf (gethash name *mock-documents*)
        (cxml:parse xml-string (stp:make-builder))))

(defun mock-evaluate (doc-name xpath-expr)
  "Evaluate XPATH-EXPR against named document using Plexippus.
   Caches result for later comparison."
  (let* ((doc (or (gethash doc-name *mock-documents*)
                  (error "Unknown document: ~A" doc-name)))
         (key (cons doc-name xpath-expr))
         (result (xpath:evaluate xpath-expr doc)))
    (setf (gethash key *mock-results*)
          (normalize-result result))
    (gethash key *mock-results*)))

(defun normalize-result (result)
  "Convert Plexippus result to a comparable CL value.
   Node-sets become lists of alists with local-name, text, attributes."
  (cond ((xpath:node-set-p result)
         (xpath:map-node-set->list #'node-to-alist result))
        ((typep result 'double-float) result)
        ((stringp result) result)
        ((eq result t) t)
        ((eq result nil) nil)
        (t result)))

(defun node-to-alist (node)
  "Convert an XML node to a simple alist for comparison."
  (list (cons :local-name (xpath-protocol:local-name node))
        (cons :namespace-uri (xpath-protocol:namespace-uri node))
        (cons :text (xpath:string-value node))))

;;; ===================================================================
;;; Standard test documents
;;; ===================================================================

(defun register-standard-documents ()
  "Register a set of real-world-like XML documents for testing."

  (register-document "simple"
    "<test a='1' b='2'>
       <child>hello world</child>
       <child>goodbye</child>
       <other attr='value'>text</other>
     </test>")

  (register-document "namespaced"
    "<root xmlns='http://example.com/default'
           xmlns:ns='http://example.com/ns'>
       <item id='1'>first</item>
       <ns:item id='2'>second</ns:item>
       <item id='3'>third</item>
     </root>")

  (register-document "numeric"
    "<data>
       <value>10</value>
       <value>20</value>
       <value>30</value>
       <value>5</value>
       <value>15</value>
     </data>")

  (register-document "nested"
    "<library>
       <book genre='fiction' pages='320'>
         <title>The Great Novel</title>
         <author>Jane Smith</author>
       </book>
       <book genre='science' pages='450'>
         <title>Quantum Physics</title>
         <author>John Doe</author>
       </book>
       <book genre='fiction' pages='280'>
         <title>Short Stories</title>
         <author>Jane Smith</author>
       </book>
     </library>")

  (register-document "mixed-content"
    "<p>This is <b>bold</b> and <i>italic</i> text.</p>"))

;;; ===================================================================
;;; Generate mock data from Plexippus
;;; ===================================================================

(defun generate-mocks ()
  "Run Plexippus XPath expressions against standard documents.
   Returns an alist of ((doc . expr) . result) for use in tests."
  (register-standard-documents)
  (let ((mocks nil))
    (flet ((mock (doc expr)
             (let ((result (mock-evaluate doc expr)))
               (push (cons (cons doc expr) result) mocks)
               result)))
      ;; String functions
      (mock "simple" "string(//child)")
      (mock "simple" "string-length(string(//child))")
      (mock "simple" "concat(string(//child), '!')")
      (mock "simple" "contains(string(//child), 'hello')")
      (mock "simple" "starts-with(string(//child), 'hello')")
      (mock "simple" "substring(string(//child), 7)")
      (mock "simple" "substring-before(string(//child), ' ')")
      (mock "simple" "substring-after(string(//child), ' ')")
      (mock "simple" "translate(string(//child), 'aeiou', 'AEIOU')")
      (mock "simple" "normalize-space('  hello   world  ')")
      ;; Numeric
      (mock "simple" "test/@a + test/@b")
      (mock "numeric" "count(//value)")
      (mock "numeric" "sum(//value)")
      ;; Boolean
      (mock "simple" "true()")
      (mock "simple" "false()")
      (mock "simple" "not(false())")
      (mock "simple" "boolean(//child)")
      (mock "simple" "boolean(//nonexistent)")
      ;; Node selection
      (mock "simple" "//child")
      (mock "simple" "/test/child[1]")
      (mock "simple" "/test/child[last()]")
      (mock "simple" "/test/*")
      (mock "nested" "//book[@genre='fiction']")
      (mock "nested" "//book[number(@pages) > 300]")
      (mock "nested" "//author")
      (mock "nested" "count(//book)")
      ;; String value extraction
      (mock "nested" "string(//title)")
      (mock "nested" "//title[contains(., 'Short')]")
      ;; Mixed content
      (mock "mixed-content" "string(//p)")
      (mock "mixed-content" "//b")
      )
    (format t "Generated ~D mock results~%" (length mocks))
    (nreverse mocks)))

;;; ===================================================================
;;; Cross-validation: compare Plexippus result with new fn: impl
;;; ===================================================================

(defun cross-validate-string-functions ()
  "Test fn: string functions against Plexippus mock data."
  (register-standard-documents)
  (format t "~%--- String Functions (cross-validated) ---~%")

  ;; string-length
  (let ((plx (mock-evaluate "simple" "string-length(string(//child))")))
    (check "fn:string-length vs plexippus"
           (round plx)  ; plexippus returns double
           (funcall 'fn:|string-length| "hello world")))

  ;; concat
  (let ((plx (mock-evaluate "simple" "concat(string(//child), '!')")))
    (check "fn:concat vs plexippus"
           plx
           (funcall 'fn:|concat| "hello world" "!")))

  ;; contains
  (check "fn:contains vs plexippus"
         t
         (xt:cl-bool (funcall 'fn:|contains| "hello world" "hello")))

  ;; starts-with
  (check "fn:starts-with vs plexippus"
         t
         (xt:cl-bool (funcall 'fn:|starts-with| "hello world" "hello")))

  ;; substring (1-based)
  (let ((plx (mock-evaluate "simple" "substring(string(//child), 7)")))
    (check "fn:substring vs plexippus"
           plx
           (funcall 'fn:|substring| "hello world" 7)))

  ;; substring-before
  (let ((plx (mock-evaluate "simple" "substring-before(string(//child), ' ')")))
    (check "fn:substring-before vs plexippus"
           plx
           (funcall 'fn:|substring-before| "hello world" " ")))

  ;; substring-after
  (let ((plx (mock-evaluate "simple" "substring-after(string(//child), ' ')")))
    (check "fn:substring-after vs plexippus"
           plx
           (funcall 'fn:|substring-after| "hello world" " ")))

  ;; normalize-space
  (let ((plx (mock-evaluate "simple" "normalize-space('  hello   world  ')")))
    (check "fn:normalize-space vs plexippus"
           plx
           (funcall 'fn:|normalize-space| "  hello   world  ")))

  ;; translate
  (let ((plx (mock-evaluate "simple" "translate(string(//child), 'aeiou', 'AEIOU')")))
    (check "fn:translate vs plexippus"
           plx
           (funcall 'fn:|translate| "hello world" "aeiou" "AEIOU"))))

(defun cross-validate-numeric-functions ()
  "Test fn: numeric functions against Plexippus mock data."
  (register-standard-documents)
  (format t "~%--- Numeric Functions (cross-validated) ---~%")

  ;; sum
  (let ((plx (mock-evaluate "numeric" "sum(//value)")))
    (check "fn:sum vs plexippus"
           plx
           (coerce (funcall 'fn:|sum| '(10 20 30 5 15)) 'double-float)))

  ;; count
  (let ((plx (mock-evaluate "numeric" "count(//value)")))
    (check "fn:count vs plexippus"
           plx
           (coerce (funcall 'fn:|count| '(10 20 30 5 15)) 'double-float))))

(defun cross-validate-boolean-functions ()
  "Test fn: boolean functions against Plexippus mock data."
  (register-standard-documents)
  (format t "~%--- Boolean Functions (cross-validated) ---~%")

  (check "fn:true vs plexippus"
         (mock-evaluate "simple" "true()")
         (xt:cl-bool (funcall 'fn:|true|)))

  (check "fn:false vs plexippus"
         (mock-evaluate "simple" "false()")
         (xt:cl-bool (funcall 'fn:|false|)))

  (check "fn:not(false) vs plexippus"
         (mock-evaluate "simple" "not(false())")
         (xt:cl-bool (funcall 'fn:|not| nil))))

;;; ===================================================================
;;; Direct tests (no Plexippus dependency, for 2.0+ features)
;;; ===================================================================

(defun test-math-functions ()
  "Test math: functions directly."
  (format t "~%--- Math Functions ---~%")
  (check "math:pi" pi (funcall 'math:|pi|) :test (lambda (a b) (< (abs (- a b)) 1d-10)))
  (check "math:sqrt(9)" 3.0d0 (funcall 'math:|sqrt| 9))
  (check "math:sqrt(nil)" nil (funcall 'math:|sqrt| nil))
  (check "math:exp(0)" 1.0d0 (funcall 'math:|exp| 0))
  (check "math:log(1)" 0.0d0 (funcall 'math:|log| 1))
  (check "math:pow(2,10)" 1024.0d0 (funcall 'math:|pow| 2 10))
  (check "math:sin(0)" 0.0d0 (funcall 'math:|sin| 0))
  (check "math:cos(0)" 1.0d0 (funcall 'math:|cos| 0))
  (check "math:atan2(0,1)" 0.0d0 (funcall 'math:|atan2| 0 1))
  ;; xs:decimal operands are the XPATH-DECIMAL struct, not a CL number.
  ;; Until 2026-09-09 every wrapper answered NaN for one (found by an
  ;; independent oracle over a stylesheet); the promotion is
  ;; XN:XNUM-REAL-OPERAND, and these are the cells that go red without it.
  (flet ((dec (n) (xn:make-xpath-decimal n)))
    (check "math:sqrt(xs:decimal(4))" 2.0d0 (funcall 'math:|sqrt| (dec 4)))
    (check "math:log10(xs:decimal(100))" 2.0d0 (funcall 'math:|log10| (dec 100)))
    (check "math:log(xs:decimal(0)) is -INF" xn:+negative-infinity+ (funcall 'math:|log| (dec 0)))
    (check "math:exp(xs:decimal(0))" 1.0d0 (funcall 'math:|exp| (dec 0)))
    (check "math:exp10(xs:decimal(2))" 100.0d0 (funcall 'math:|exp10| (dec 2)))
    (check "math:sin(xs:decimal(0))" 0.0d0 (funcall 'math:|sin| (dec 0)))
    (check "math:pow(2, xs:decimal(3))" 8.0d0 (funcall 'math:|pow| 2 (dec 3)))
    (check "math:pow(xs:decimal(2), 3)" 8.0d0 (funcall 'math:|pow| (dec 2) 3))
    (check "math:atan2(xs:decimal(0), xs:decimal(1))" 0.0d0 (funcall 'math:|atan2| (dec 0) (dec 1)))
    ;; Through the evaluator: the literal 4.0 is a decimal, 2.5 a ratio —
    ;; both are xs:decimal and both must answer.
    (check "xpath math:sqrt(4.0)" 2.0d0 (xeval:evaluate-xpath "math:sqrt(4.0)"))
    (check "xpath math:log10(10 div 4)" (log 2.5d0 10.0d0) (xeval:evaluate-xpath "math:log10(10 div 4)")
           :test (lambda (a b) (< (abs (- a b)) 1d-12)))))

(defun test-sequence-protocol ()
  "Test sequence protocol with different backing types."
  (format t "~%--- Sequence Protocol ---~%")

  ;; Lists
  (check "empty(nil)" t (seq:empty nil))
  (check "empty(list)" nil (seq:empty '(1 2 3)))
  (check "head(list)" 1 (seq:head '(1 2 3)))
  (check "tail(list)" '(2 3) (seq:tail '(1 2 3)))
  (check "count(list)" 3 (seq:count '(1 2 3)))
  (check "reverse(list)" '(3 2 1) (seq:reverse '(1 2 3)))

  ;; Vectors
  (check "empty(#())" t (seq:empty #()))
  (check "empty(vector)" nil (seq:empty #(1 2 3)))
  (check "head(vector)" 1 (seq:head #(1 2 3)))
  (check "tail(vector)" #(2 3) (seq:tail #(1 2 3)))
  (check "count(vector)" 3 (seq:count #(1 2 3)))
  (check "reverse(vector)" #(3 2 1) (seq:reverse #(1 2 3)))

  ;; Cross-type operations
  (check "for-each on list" '(2 4 6) (seq:for-each (lambda (x) (* 2 x)) '(1 2 3)))
  (check "filter on list" '(2 4) (seq:filter #'evenp '(1 2 3 4 5)))
  (check "fold-left sum" 15 (seq:fold-left #'+ '(1 2 3 4 5) 0))
  (check "fold-right" '(1 2 3) (seq:fold-right #'cl:cons '(1 2 3) nil))
  (check "distinct-values" '(1 2 3) (seq:distinct-values '(1 2 3 2 1)))
  (check "index-of" '(2 4) (seq:index-of* '(10 20 30 20) 20))
  (check "subsequence(1-based)" '(20 30) (seq:subsequence* '(10 20 30 40) 2 2))
  (check "insert-before" '(10 99 20 30) (seq:insert-before* '(10 20 30) 2 99))
  (check "remove" '(10 30) (seq:remove* '(10 20 30) 2))
  (check "append" '(1 2 3 4) (seq:append* '(1 2) '(3 4)))
  (check "materialize(vector)" '(1 2 3) (seq:materialize #(1 2 3))))

(defun test-fn-sequence-functions ()
  "Test fn: sequence functions via protocol."
  (format t "~%--- fn: Sequence Functions ---~%")
  (check "fn:empty(nil)" t (xt:cl-bool (funcall 'fn:|empty| nil)))
  (check "fn:exists(list)" t (xt:cl-bool (funcall 'fn:|exists| '(1))))
  (check "fn:head" 1 (funcall 'fn:|head| '(1 2 3)))
  (check "fn:tail" '(2 3) (funcall 'fn:|tail| '(1 2 3)))
  (check "fn:count" 3 (funcall 'fn:|count| '(1 2 3)))
  ;; A bare vector is an XPath array — a SINGLE item — so fn:count is 1,
  ;; not 3 (per XPath 3.1; atomization does not apply to fn:count's item()*).
  (check "fn:count(array is one item)" 1 (funcall 'fn:|count| #(1 2 3)))
  (check "fn:sum" 6 (funcall 'fn:|sum| '(1 2 3)))
  (check "fn:avg" 2 (funcall 'fn:|avg| '(1 2 3)))
  (check "fn:min" 1 (funcall 'fn:|min| '(3 1 2)))
  (check "fn:max" 3 (funcall 'fn:|max| '(3 1 2)))
  (check "fn:reverse" '(3 2 1) (funcall 'fn:|reverse| '(1 2 3)))
  (check "fn:distinct-values" '(1 2 3) (funcall 'fn:|distinct-values| '(1 2 3 2 1)))
  (check "fn:index-of" '(2 4) (funcall 'fn:|index-of| '(10 20 30 20) 20))
  (check "fn:subsequence" '(20 30) (funcall 'fn:|subsequence| '(10 20 30 40) 2 2))
  (check "fn:insert-before" '(10 99 20 30) (funcall 'fn:|insert-before| '(10 20 30) 2 99))
  (check "fn:remove" '(10 30) (funcall 'fn:|remove| '(10 20 30) 2))
  (check "fn:deep-equal" t (xt:cl-bool (funcall 'fn:|deep-equal| '(1 2 3) '(1 2 3))))
  (check "fn:deep-equal(ne)" nil (xt:cl-bool (funcall 'fn:|deep-equal| '(1 2) '(1 3))))
  (check-error "fn:exactly-one(empty)" (lambda () (funcall 'fn:|exactly-one| nil)))
  (check-error "fn:exactly-one(many)" (lambda () (funcall 'fn:|exactly-one| '(1 2))))
  (check-error "fn:one-or-more(empty)" (lambda () (funcall 'fn:|one-or-more| nil)))
  (check "fn:zero-or-one(empty)" nil (funcall 'fn:|zero-or-one| nil))
  (check "fn:zero-or-one(one)" 42 (funcall 'fn:|zero-or-one| '(42))))

(defun test-map-functions ()
  "Test map: functions."
  (format t "~%--- Map Functions ---~%")
  (let ((m (funcall 'xmap:|entry| "name" "Alice")))
    (check "map:entry+size" 1 (funcall 'xmap:|size| m))
    (check "map:get" "Alice" (funcall 'xmap:|get| m "name"))
    (check "map:contains(t)" t (funcall 'xmap:|contains| m "name"))
    (check "map:contains(nil)" nil (funcall 'xmap:|contains| m "missing"))
    (let ((m2 (funcall 'xmap:|put| m "age" 30)))
      (check "map:put(new)" 2 (funcall 'xmap:|size| m2))
      (check "map:put(immutable)" 1 (funcall 'xmap:|size| m)))
    (let ((m3 (funcall 'xmap:|remove| m "name")))
      (check "map:remove" 0 (funcall 'xmap:|size| m3)))
    (check "map:keys" '("name") (funcall 'xmap:|keys| m))))

(defun test-array-functions ()
  "Test array: functions."
  (format t "~%--- Array Functions ---~%")
  (let ((a #(10 20 30)))
    (check "array:size" 3 (funcall 'xarray:|size| a))
    (check "array:get(1)" 10 (funcall 'xarray:|get| a 1))
    (check "array:get(3)" 30 (funcall 'xarray:|get| a 3))
    (check "array:head" 10 (funcall 'xarray:|head| a))
    (check "array:tail" #(20 30) (funcall 'xarray:|tail| a))
    (check "array:reverse" #(30 20 10) (funcall 'xarray:|reverse| a))
    (check "array:append" #(10 20 30 40) (funcall 'xarray:|append| a 40))
    (check "array:subarray" #(20 30) (funcall 'xarray:|subarray| a 2 2))
    (check "array:put" #(10 99 30) (funcall 'xarray:|put| a 2 99))
    (check "array:remove" #(10 30) (funcall 'xarray:|remove| a 2))
    (check "array:insert-before" #(10 99 20 30) (funcall 'xarray:|insert-before| a 2 99))
    (check "array:join" #(10 20 30 40 50) (funcall 'xarray:|join| (list #(10 20 30) #(40 50))))
    (check "array:flatten" '(1 2 3 4) (funcall 'xarray:|flatten| #(1 #(2 3) 4)))))

;;; ===================================================================
;;; Main entry point
;;; ===================================================================

(defun run-tests ()
  "Run all tests: protocol, direct, and cross-validated against Plexippus."
  (reset-counts)
  (format t "~%========================================~%")
  (format t "  XPath Function Test Suite~%")
  (format t "========================================~%")

  ;; Protocol tests
  (test-sequence-protocol)

  ;; Direct function tests
  (test-math-functions)
  (test-fn-sequence-functions)
  (test-map-functions)
  (test-array-functions)

  ;; Cross-validated against Plexippus
  (cross-validate-string-functions)
  (cross-validate-numeric-functions)
  (cross-validate-boolean-functions)

  ;; Report
  (format t "~%========================================~%")
  (report))
