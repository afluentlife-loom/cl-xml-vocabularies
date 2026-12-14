;;;; failure-workbench.lisp — an in-memory ledger of failing conformance
;;;; cases, for fast bulk re-runs after an engine edit.
;;;;
;;;; David, after error-triage's repair measured 1043 failures across
;;;; 29 sets: "we need a specialist test harness that keeps as many of
;;;; the failing tests in memory to allow fast bulk tests (maybe with
;;;; memoised context) so quick investigations can be done to see if
;;;; we can find common cause ... Looking to improve iteration speed."
;;;;
;;;; Scoped in narrative/failure-workbench-2026-08.md before any code
;;;; was written. THE MEASUREMENT THAT SHAPED THIS: a warm image
;;;; already runs the `error` set's 579 cases in ~80ms. The slowness
;;;; this tool answers is not per-case cost — it is COLD LOAD, and the
;;;; violent bimodality of a few expensive cases (one probed case ran
;;;; in 2ms inside a 33-second SET) meaning per-SET reruns waste time
;;;; on an expensive passing tail a per-CASE ledger skips entirely.
;;;;
;;;; THIS FILE IS L0+L1+L2+L3 of that scope: the failing-test ledger
;;;; and bulk rerun (L0/L1), operand-level assert diagnosis (L2), and
;;;; eval-pattern observability (L3, below) — David's own question,
;;;; "is our logging good enough to catch repeated eval patterns?".
;;;;
;;;; DEPENDENCIES: `(asdf:load-system "cl-xml-vocabularies/test")`
;;;; brings in test/xslt30-driver.lisp (an ASDF component of that
;;;; system), including the *FWB-CAPTURE* seam added to it alongside
;;;; this file. tools/error-triage.lisp (CLASSIFY / CLASSIFY-
;;;; DIVERGENCE — reused, not reinvented; no second taxonomy here) and
;;;; tools/advice.lisp (the memoisation mechanism — see WITH-MEMOISED-
;;;; PARSING below) are loose files outside every system, loaded
;;;; relative to this file so `(load "tools/failure-workbench.lisp")`
;;;; is the only setup a fresh image needs.

(require :asdf)

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(load-without-reload:load-without-reload "cl-xml-vocabularies/test")

;; test/xslt30-driver.lisp — including *FWB-CAPTURE* and REGISTER-
;; FWB-CAPTURE, added to it alongside this file — is an ASDF component
;; of cl-xml-vocabularies/test (see the .asd), so the LOAD-SYSTEM above
;; already brings it in current. Only error-triage.lisp and advice.lisp
;; are loose files this system does not know about.
;;
;; Bootstrapped as a plain LET, not a package-qualified special: the
;; obvious `cl-xml-vocabularies/failure-workbench::*project-root*`
;; cannot be READ before that package exists (a `::`-qualified symbol
;; needs its package at READ time, unlike FIND-SYMBOL at runtime). The
;; *load-truename*-relative trick itself is spec-prose.lisp's — a file
;; that finds its own siblings needs no configuration and no
;; assumption about the caller's CWD.
(let ((root (or (and *load-truename*
                     (merge-pathnames "../" (make-pathname
                                              :directory (pathname-directory *load-truename*))))
                *default-pathname-defaults*)))
  (unless (find-package "CL-XML-VOCABULARIES/ERROR-TRIAGE")
    (load (merge-pathnames "tools/error-triage.lisp" root)))
  (unless (find-package "CL-XML-VOCABULARIES/ADVICE")
    (load (merge-pathnames "tools/advice.lisp" root))))

(defpackage #:cl-xml-vocabularies/failure-workbench
  (:nicknames #:fwb)
  (:use #:cl)
  (:local-nicknames
    ;; nav: is a FILE-local PLN, never a symbol's home package — this
    ;; file establishes it itself rather than inheriting whatever the
    ;; last-loaded file happened to declare (CLAUDE.md's own warning
    ;; on this: "a prefix like nav: resolves via the FILE's in-package,
    ;; never via a symbol's home package").
    (#:nav #:cl-xml-vocabularies/dom))
  (:export #:collect #:rerun #:report #:clear #:count-entries
           #:*ledger*
           ;; L2
           #:q #:diagnose #:diagnose-all #:render-operand
           ;; L3
           #:eval-pattern-tally))

(in-package #:cl-xml-vocabularies/failure-workbench)

;;; ===================================================================
;;; The ledger
;;; ===================================================================

(defstruct fwb-entry
  set-name case-name
  ts-root tc ts-dir            ; catalog handles — RERUN needs no re-parse
  shape want got path          ; classification, from etriage
  desc                         ; the description text this shape came from
  status                       ; :fail (until RERUN flips it) or :pass
  last-ms                      ; wall time of the most recent run
  capture)                     ; plist stashed via TEST::*FWB-CAPTURE*, or NIL

(defvar *ledger* (make-hash-table :test 'equal)
  "SET-NAME/CASE-NAME (a string — unique, human-readable, greppable in
   a printed report) → FWB-ENTRY. Populated by COLLECT, consulted and
   updated by RERUN. Survives across calls in one image; CLEAR resets
   it.")

(defun entry-key (set-name case-name)
  (format nil "~a/~a" set-name case-name))

(defun count-entries () (hash-table-count *ledger*))

(defun clear () (clrhash *ledger*) (values))

;;; ===================================================================
;;; Classification — REUSING etriage, not duplicating it
;;; ===================================================================

(defun classify-failure (desc)
  "(values SHAPE WANT GOT PATH) for one failure description — the
   error-shaped piles from ETRIAGE:CLASSIFY when the failure mentions
   an expected error, else ETRIAGE:CLASSIFY-DIVERGENCE's shapes.
   Exactly the dispatch RUN performs internally in error-triage.lisp;
   duplicated here (six lines) rather than restructured out of RUN,
   because RUN's own job — printing an aggregate report — has no
   reason to return per-failure classifications to a caller."
  (multiple-value-bind (pile want got) (etriage:classify desc)
    (if pile
        (values pile want got nil)
        (multiple-value-bind (shape path) (etriage:classify-divergence desc)
          (values (or shape :unclassified) nil nil path)))))

;;; ===================================================================
;;; L0 — COLLECT
;;; ===================================================================

(defun collect (&key (sets etriage:*default-sets*) (verbose t))
  "Run every set in SETS once and add each FAILING case to *LEDGER*,
   with its catalog handles (for RERUN — no re-parse of the catalog
   ever needed again), its classification, and — via the driver's
   *FWB-CAPTURE* seam — its post-transform state (result doc, compiled
   stylesheet, secondary results map).

   Re-collecting a set OVERWRITES its entries (by ENTRY-KEY) rather
   than duplicating them — collecting is idempotent per case.

   Returns the number of failing cases added or refreshed."
  (let ((added 0) (t0 (get-internal-real-time)))
    (dolist (set-name sets)
      (let ((cat-entry (assoc set-name (cl-xml-vocabularies/test::parse-catalog)
                              :test #'equal)))
        (if (null cat-entry)
            (warn "fwb:collect: no such test set ~S — skipped" set-name)
            (let* ((ts-path (cdr cat-entry))
                   (ts-dir (make-pathname :defaults ts-path :name nil :type nil))
                   (ts-root (cl-xml-vocabularies/dom:document-element
                             (cl-xml-vocabularies/test::parse-xml-file ts-path)))
                   (cases (cl-xml-vocabularies/test::find-children ts-root "test-case"))
                   (capture (make-hash-table :test 'equal))
                   (cl-xml-vocabularies/test::*fwb-capture* capture))
              (dolist (tc cases)
                (let* ((case-name (cl-xml-vocabularies/test::attr tc "name"))
                       (case-t0 (get-internal-real-time)))
                  (multiple-value-bind (result desc)
                      (handler-case
                          (cl-xml-vocabularies/test::run-single-test-case
                            ts-root tc ts-dir :verbose nil)
                        (error (c) (values :fail (format nil "case died: ~A" c))))
                    (when (eq result :fail)
                      (multiple-value-bind (shape want got path) (classify-failure desc)
                        (setf (gethash (entry-key set-name case-name) *ledger*)
                              (make-fwb-entry
                                :set-name set-name :case-name case-name
                                :ts-root ts-root :tc tc :ts-dir ts-dir
                                :shape shape :want want :got got :path path
                                :desc desc :status :fail
                                :last-ms (round (* 1000 (- (get-internal-real-time) case-t0))
                                                internal-time-units-per-second)
                                :capture (gethash case-name capture)))
                        (incf added))))))))))
    (when verbose
      (format t "~&fwb:collect — ~D failures added/refreshed across ~D sets ~
                 (~D total in ledger) in ~,1Fs~%"
              added (length sets) (count-entries)
              (/ (- (get-internal-real-time) t0) internal-time-units-per-second)))
    added))

;;; ===================================================================
;;; L1 — RERUN, memoised, with flip clustering
;;; ===================================================================

(defvar *parse-cache* (make-hash-table :test 'equal)
  "Namestring → parsed document, for the PARSE-XML-FILE advice REBUILD
   installs. Persists across calls (cleared only by :FRESH T or a
   fresh image) — the test corpus does not change mid-session; if a
   session edits catalog XML directly, :FRESH T is the escape hatch.")

(defvar *compile-cache* (make-hash-table :test 'equal)
  "(STYLESHEET-NODE . KEYS) → compiled stylesheet, for the COMPILE-
   STYLESHEET advice REBUILD installs. Only pays off when PARSE-XML-
   FILE is ALSO memoised (same path → EQ document object), which is
   why both caches live in the same dynamic extent below.")

(defmacro with-memoised-parsing ((&key fresh) &body body)
  "BODY, with CL-XML-VOCABULARIES/TEST::PARSE-XML-FILE and
   CL-XML-VOCABULARIES/XSLT::COMPILE-STYLESHEET memoised for BODY's
   dynamic extent via ADVICE:WITH-ADVICE. FRESH clears both caches
   first — running once memoised and once fresh and DIFFERING is
   itself a defect signal (the scope's own point): engine state
   leaking into a doc-keyed weak cache would surface here as
   cross-case contamination, invisible to any single-case run."
  `(progn
     (when ,fresh (clrhash *parse-cache*) (clrhash *compile-cache*))
     (advice:with-advice
         ((cl-xml-vocabularies/test::parse-xml-file
           (lambda (original path)
             (let ((key (namestring path)))
               (or (gethash key *parse-cache*)
                   (setf (gethash key *parse-cache*) (funcall original path))))))
          (cl-xml-vocabularies/xslt::compile-stylesheet
           (lambda (original node &rest keys)
             (let ((key (list* node keys)))
               (or (gethash key *compile-cache*)
                   (setf (gethash key *compile-cache*) (apply original node keys)))))))
       ,@body)))

(defun matching-entries (only)
  "Ledger entries whose SHAPE is in ONLY (a keyword or list of
   keywords), or all entries when ONLY is NIL."
  (let ((wanted (and only (if (listp only) only (list only))))
        (out '()))
    (maphash (lambda (k v) (declare (ignore k))
               (when (or (null wanted) (member (fwb-entry-shape v) wanted))
                 (push v out)))
             *ledger*)
    (nreverse out)))

(defun report-flips (label entries)
  "Print ENTRIES clustered by SHAPE — cases that flipped together
   under the same edit and share the same divergence/error shape are
   the common-cause candidates the whole workbench exists to surface."
  (unless entries (return-from report-flips))
  (format t "~&~%  ~a (~D):~%" label (length entries))
  (let ((by-shape (make-hash-table :test 'eq)))
    (dolist (e entries) (push e (gethash (fwb-entry-shape e) by-shape)))
    (maphash
      (lambda (shape es)
        (format t "~&    ~a  (~D case~:P)~%" shape (length es))
        (dolist (e (sort (copy-list es) #'string< :key #'fwb-entry-case-name))
          (format t "~&      ~a/~a~%" (fwb-entry-set-name e) (fwb-entry-case-name e))))
      by-shape)))

(defun rerun (&key only fresh (verbose t))
  "Re-execute every ledger entry matching ONLY (default: all), using
   its STORED catalog handles — no catalog re-parse, no re-discovery
   of which cases exist. Reports FLIPS (status change since the
   entry's last run) and CLUSTERS cases that flipped in the SAME
   direction in THIS call: the common-cause signal the scope named —
   an edit that fixes one XTDE0930-shaped bug tends to flip its whole
   cluster together, and the cluster is the thing worth reading, not
   the individual case names.

   Returns (values NEWLY-PASSING NEWLY-FAILING STILL-FAILING), each a
   list of FWB-ENTRY."
  (let ((entries (matching-entries only))
        (newly-passing '()) (newly-failing '()) (still-failing '())
        (t0 (get-internal-real-time)))
    (with-memoised-parsing (:fresh fresh)
      (dolist (e entries)
        (let ((case-t0 (get-internal-real-time))
              (was (fwb-entry-status e)))
          (multiple-value-bind (result desc)
              (handler-case
                  (cl-xml-vocabularies/test::run-single-test-case
                    (fwb-entry-ts-root e) (fwb-entry-tc e) (fwb-entry-ts-dir e)
                    :verbose nil)
                (error (c) (values :fail (format nil "case died: ~A" c))))
            (setf (fwb-entry-last-ms e)
                  (round (* 1000 (- (get-internal-real-time) case-t0))
                        internal-time-units-per-second))
            (cond
              ((and (eq result :pass) (eq was :fail))
               (setf (fwb-entry-status e) :pass)
               (push e newly-passing))
              ((and (not (eq result :pass)) (eq was :pass))
               (setf (fwb-entry-status e) :fail (fwb-entry-desc e) desc)
               (push e newly-failing))
              (t (setf (fwb-entry-status e) (if (eq result :pass) :pass :fail))
                 (unless (eq result :pass) (push e still-failing))))))))
    (when verbose
      (format t "~&~%fwb:rerun — ~D entries, ~,1Fs~%"
              (length entries)
              (/ (- (get-internal-real-time) t0) internal-time-units-per-second))
      (report-flips "NEWLY PASSING" newly-passing)
      (report-flips "NEWLY FAILING (regression)" newly-failing)
      (format t "~&  still failing: ~D~%" (length still-failing)))
    (values newly-passing newly-failing still-failing)))

;;; ===================================================================
;;; A plain report over the current ledger, no rerun
;;; ===================================================================

(defun report ()
  "The ledger's current shape distribution, without re-executing
   anything — what COLLECT (or the last RERUN) left behind."
  (let ((by-shape (make-hash-table :test 'eq)) (by-status (make-hash-table :test 'eq)))
    (maphash (lambda (k v) (declare (ignore k))
               (incf (gethash (fwb-entry-shape v) by-shape 0))
               (incf (gethash (fwb-entry-status v) by-status 0)))
             *ledger*)
    (format t "~&fwb ledger — ~D entries~%" (count-entries))
    (format t "  status: ~{~a~^, ~}~%"
            (loop for k being the hash-keys of by-status using (hash-value v)
                  collect (format nil "~a ~D" k v)))
    (format t "  by shape:~%")
    (dolist (e (sort (loop for k being the hash-keys of by-shape using (hash-value v)
                          collect (cons k v))
                     #'> :key #'cdr))
      (format t "    ~18a ~4D~%" (car e) (cdr e)))
    (values)))

;;; ===================================================================
;;; L2 — oracle intermediates: query retained state, decompose failed
;;; comparisons into their two operand VALUES.
;;;
;;; MEASURED before building, per this arc's own established discipline
;;; (the regex-engine correction earlier in the session): CHECK-
;;; ASSERT-XPATH already appends a truncated rendering of the WHOLE
;;; result document to a failing plain-<assert>'s description — the
;;; :xpath-predicate bucket is not zero-diagnostic. What is missing is
;;; narrower and still real: for `/out/a[@name="Andy"] = "Zero"`, the
;;; existing message shows the entire <out> tree and leaves a reader
;;; to find the relevant <a> by eye. DECOMPOSE below shows the two
;;; SIDES of the comparison that actually failed, directly.
;;; ===================================================================

(defparameter *comparison-ir-tags*
  '(:= :/= :< :<= :> :>= :EQ :NE :LT :LE :GT :GE)
  "The XPath 2.0 general- and value-comparison IR tags, each shaped
   (OP LEFT-IR RIGHT-IR) in the parser's output — read off src/eval/
   eval.lisp's own EVAL-XPATH-IR dispatch, not guessed. §3.5.1/§3.5.2.")

(defun entry-environment (entry)
  "An environment for re-evaluating expressions against ENTRY's
   retained state, built the same way CHECK-ASSERT-XPATH builds one
   for the original check: context item is the RAW result when the
   transform produced one, the result document otherwise — RESULT-
   CONTEXT-ITEM's own rule, mirrored here because the capture's
   :RAW-RESULT is exactly what that function reads via the special it
   binds, and this call site is standalone, outside any binding of
   that special. Returns NIL when ENTRY has no capture (COLLECT ran
   without failing, or ran before the capture seam existed for this
   set)."
  (let ((capture (fwb-entry-capture entry)))
    (unless capture (return-from entry-environment nil))
    (cl-xml-vocabularies/eval:make-environment
      :context-item (or (getf capture :raw-result) (getf capture :result-doc)))))

(defun q (entry expr)
  "Evaluate XPath EXPR against ENTRY's retained result — the 'xml
   database' read the scope named: retained result documents are live
   piece documents, and this engine is an XPath engine, so querying
   them costs one call. Returns the raw XDM value; RENDER-OPERAND
   below is the human-readable half.

   Signals a plain error when ENTRY has no capture — the earlier
   design note in ENTRY-ENVIRONMENT's docstring is the reason, and an
   opaque NIL return here would look like \"query answered nothing\"
   rather than \"nothing was captured to query\"."
  (let ((env (entry-environment entry)))
    (unless env (error "fwb:q: ~a/~a has no captured state to query"
                       (fwb-entry-set-name entry) (fwb-entry-case-name entry)))
    (cl-xml-vocabularies/eval:evaluate-xpath expr :environment env)))

(defun render-operand (value)
  "A short, COMPARISON-RELEVANT rendering of an XPath VALUE: string-
   value for a node — the SAME view a general comparison itself
   atomizes to before comparing (XPath 2.0 §3.5.1), so this is not a
   simplification, it is what the failed comparison actually looked
   at — and PRINC for an atomic. A sequence beyond a few items is
   truncated with a count, since a wall of text would bury the one
   item that mattered; this is a diagnostic aid, not a serializer."
  (labels ((one (item)
             (cond
               ((null item) "()")
               ((nav:node-p item)
                (format nil "~a[~a]"
                        (or (ignore-errors (nav:local-name item))
                            (nav:node-type item))
                        (cl-xml-vocabularies/test::truncate-for-message
                          (nav:string-value item) 80)))
               (t (cl-xml-vocabularies/test::truncate-for-message
                    (princ-to-string item) 80))))
           (items (value)
             (cond
               ((cl-xml-vocabularies/sequences:xpath-range-p value)
                (cl-xml-vocabularies/sequences:materialize value))
               ((listp value) value)
               (t (list value)))))
    (let ((seq (items value)))
      (cond
        ((null seq) "()")
        ((> (length seq) 4)
         (format nil "(~{~a~^, ~}, … ~D more)"
                 (mapcar #'one (subseq seq 0 3)) (- (length seq) 3)))
        ((= (length seq) 1) (one (first seq)))
        (t (format nil "(~{~a~^, ~})" (mapcar #'one seq)))))))

(defun find-failing-leaf-assert (assert-elem result-doc tc ts-dir compiled)
  "The single leaf assertion element responsible for ASSERT-ELEM being
   false — descending through any-of/all-of exactly as CHECK-ASSERTION
   itself does (test/xslt30-driver.lisp), so the element this returns
   is the SAME one CHECK-ASSERTION actually judged, not a guess from
   re-parsing a description string.

   NIL when ASSERT-ELEM already passed, or when it is an any-of where
   EVERY branch failed — each branch failed on its own terms there,
   and naming one over another would be arbitrary."
  (let ((tag (nav:local-name assert-elem)))
    (cond
      ((equal tag "all-of")
       (dolist (child (cl-xml-vocabularies/test::find-assertion-children assert-elem) nil)
         (unless (cl-xml-vocabularies/test::check-assertion
                   child result-doc tc ts-dir compiled)
           (return (find-failing-leaf-assert child result-doc tc ts-dir compiled)))))
      ((equal tag "any-of") nil)
      (t (unless (cl-xml-vocabularies/test::check-assertion
                   assert-elem result-doc tc ts-dir compiled)
           assert-elem)))))

(defun find-failing-assert-for-entry (entry)
  "The leaf <assert> element ENTRY's failure traces to, re-discovered
   by walking the same assertion list the driver checked — NIL if
   ENTRY has no capture, or the failing assertion was not a plain
   <assert> (an assert-xml/assert-count/… mismatch has its own shape,
   not a comparison to decompose)."
  (let ((capture (fwb-entry-capture entry)))
    (unless capture (return-from find-failing-assert-for-entry nil))
    (let* ((result-doc (getf capture :result-doc))
           (compiled (getf capture :compiled))
           (tc (fwb-entry-tc entry))
           (ts-dir (fwb-entry-ts-dir entry))
           (result-node (cl-xml-vocabularies/test::find-first-child tc "result")))
      (dolist (a (cl-xml-vocabularies/test::find-assertion-children result-node) nil)
        (let ((leaf (find-failing-leaf-assert a result-doc tc ts-dir compiled)))
          (when (and leaf (equal (nav:local-name leaf) "assert"))
            (return leaf)))))))

(defun locate-failing-comparison (ir env)
  "Walk IR looking for the comparison responsible for a FALSE overall
   result, evaluating as it goes. Returns (values OP LEFT-IR LEFT-
   VALUE RIGHT-IR RIGHT-VALUE) for the first comparison found to be
   false, or NIL when IR's top form is not (or does not reduce to) a
   comparison — the caller falls back to whatever CHECK-ASSERT-XPATH
   already computed for the whole assertion.

   Unwraps :AND one level at a time, left-to-right, stopping at the
   first FALSE conjunct — XPath's own AND evaluation order (§3.6), and
   the natural reading of \"why did this fail\": the first thing that
   went wrong. Does NOT walk into :OR — a false OR needs EVERY branch
   false, more than a short diagnostic should try to show."
  (cond
    ((member (car ir) *comparison-ir-tags*)
     (let* ((l-ir (second ir)) (r-ir (third ir))
            (l-val (cl-xml-vocabularies/eval:eval-ir-with-environment l-ir env))
            (r-val (cl-xml-vocabularies/eval:eval-ir-with-environment r-ir env)))
       (values (car ir) l-ir l-val r-ir r-val)))
    ((eq (car ir) :AND)
     (let* ((l-ir (second ir)) (r-ir (third ir))
            (l-truthy (cl-xml-vocabularies/types:xpath-truthy
                        (cl-xml-vocabularies/eval:eval-ir-with-environment l-ir env))))
       (if (not l-truthy)
           (locate-failing-comparison l-ir env)
           (locate-failing-comparison r-ir env))))
    (t nil)))

(defun diagnose (entry)
  "For a failing ENTRY, print the two operand VALUES of the specific
   comparison responsible — the L2 payoff the scope named: 'assert
   /out/a[@name=\"Andy\"] = \"Zero\": LEFT was a[7], RIGHT was \"Zero\"'
   instead of a whole-tree dump a reader has to search by eye.

   Falls back to a plain notice, not a crash, when: ENTRY has no
   capture (an unset/unrecollected set); the failing assertion is not
   a plain <assert> (assert-xml and friends have their own diagnosis
   shape); or the assertion's top form is not a comparison the parser
   recognises (a bare EBV test like `empty(...)`, where the whole-
   result rendering CHECK-ASSERT-XPATH already produced — visible in
   ENTRY's own DESC — is the right answer already)."
  (let ((leaf (find-failing-assert-for-entry entry)))
    (unless leaf
      (format t "~&~a/~a: no plain <assert> to decompose (see .desc)~%"
              (fwb-entry-set-name entry) (fwb-entry-case-name entry))
      (return-from diagnose (values)))
    (let* ((expr (nav:string-value leaf))
           (env (entry-environment entry))
           (ir (handler-case (cl-xml-vocabularies/parser:parse-xpath expr)
                 (error (c)
                   (format t "~&~a/~a: cannot re-parse ~S: ~A~%"
                           (fwb-entry-set-name entry) (fwb-entry-case-name entry)
                           expr c)
                   (return-from diagnose (values))))))
      (multiple-value-bind (op l-ir l-val r-ir r-val)
          (handler-case (locate-failing-comparison ir env)
            (error (c) (values nil nil (format nil "~A" c) nil nil)))
        (declare (ignore l-ir r-ir))
        (if op
            (format t "~&~a/~a: assert ~a~%  LEFT  = ~a~%  RIGHT = ~a~%"
                    (fwb-entry-set-name entry) (fwb-entry-case-name entry)
                    expr (render-operand l-val) (render-operand r-val))
            (format t "~&~a/~a: assert ~a — not a comparison this decomposes; ~
                       see .desc for the whole-result rendering~%"
                    (fwb-entry-set-name entry) (fwb-entry-case-name entry) expr))))
    (values)))

(defun diagnose-all (&key (only :xpath-predicate) (limit nil))
  "DIAGNOSE every ledger entry matching ONLY, up to LIMIT (NIL = all).
   The bulk form: run once over the :xpath-predicate pile after a
   COLLECT and read every operand pair without a per-case call."
  (let ((entries (matching-entries only)))
    (dolist (e (if limit (subseq entries 0 (min limit (length entries))) entries))
      (diagnose e))
    (values)))

;;; ===================================================================
;;; L3 — eval-pattern observability
;;;
;;; David's own question, verbatim: "is our logging good enough to
;;; catch repeated eval patterns?" ADVICE:WITH-ADVICE around EVAL-
;;; FUNCTION-CALL (src/eval/eval.lisp) — the dispatch point for every
;;; fn:/xs:/map:/array:/user function call, not the hot recursive
;;; EVAL-XPATH-IR that fires for every expression NODE (a path step,
;;; an operator, a literal) — instrumenting that would both slow a
;;; bulk run by touching the single hottest function in the evaluator
;;; and drown the signal in node-level noise nobody asked about.
;;; EVAL-FUNCTION-CALL fires once per CALL, which is the granularity
;;; "repeated eval pattern" actually means.
;;;
;;; THE AXIS THIS ADDS, DISTINCT FROM L0-L2: L0/L1 cluster failures by
;;; SHAPE (what kind of mismatch); L2 explains ONE case's comparison.
;;; L3 asks which FUNCTIONS the failing population exercises, and
;;; whether a function shows up across many DIFFERENTLY-SHAPED
;;; failures — the strongest structural hint that one implementation
;;; gap is masquerading as several unrelated bugs.
;;;
;;; ADVICE, DELIBERATELY NOT A STANDING COUNTER: the tally exists for
;;; one call's dynamic extent. The scope's own bar for promoting this
;;; to an engine-side instrument is "demonstrated recurring value" —
;;; not met by a single build-and-verify session, so it stays here.
;;; ===================================================================

(defvar *current-fwb-entry* nil
  "Bound around each case a bulk operation re-runs, read by the
   EVAL-FUNCTION-CALL advice below to attribute a call to the entry
   whose re-run produced it. A tools/-local special, unlike *FWB-
   CAPTURE* — nothing outside this file's own advice wrapper reads it,
   so it needs no seam in the driver.")

(defun call-key (ir)
  "NAME/ARITY for a function-call IR's (NAME . ARG-IRS) — the same
   granularity XPST0017 arity errors already use, so a tally entry
   reads as a real signature a reader would recognise, not an
   internal shape."
  (format nil "~a/~d" (car ir) (length (cdr ir))))

(defun eval-pattern-tally (&key only (top 25) (verbose t))
  "Re-run every ledger entry matching ONLY (default: the whole
   ledger), tallying every EVAL-FUNCTION-CALL invocation by NAME/
   ARITY. Reports, for each function, how many DISTINCT CASES called
   it (the common-cause axis — a function called 400 times by ONE
   looping case is a hot loop, not a pattern; a function called once
   each by 12 different cases across 4 different failure SHAPES is
   the pattern) and how many distinct shapes those cases span.

   Prints the TOP by distinct-caller count, most cases first. Returns
   a plist (:calls TOTAL-CALL-COUNTS-ALIST :callers DISTINCT-CASE-
   COUNTS-ALIST :shape-spread SHAPE-COUNT-ALIST), each sorted the
   same way, for a caller that wants the numbers without the print.

   Genuinely RE-RUNS the matching cases (like RERUN, not a static
   scan of stored state) — the tally has to observe execution, and
   nothing about the ledger's retained CAPTURE tells you what ran
   along the way to it."
  (let ((call-counts (make-hash-table :test 'equal))
        (caller-sets (make-hash-table :test 'equal))
        (entries (matching-entries only))
        (t0 (get-internal-real-time)))
    (advice:with-advice
        ((cl-xml-vocabularies/eval::eval-function-call
          (lambda (original ir env)
            (when *current-fwb-entry*
              (let ((key (call-key ir)))
                (incf (gethash key call-counts 0))
                ;; PUSHNEW by entry IDENTITY (EQ): each entry is one
                ;; struct instance per COLLECT, so this dedupes to
                ;; "how many DISTINCT cases", not raw call volume.
                (pushnew *current-fwb-entry* (gethash key caller-sets)
                        :test #'eq)))
            (funcall original ir env))))
      (dolist (e entries)
        (let ((*current-fwb-entry* e))
          (handler-case
              (cl-xml-vocabularies/test::run-single-test-case
                (fwb-entry-ts-root e) (fwb-entry-tc e) (fwb-entry-ts-dir e)
                :verbose nil)
            (error () nil)
            (storage-condition () nil)))))
    (let* ((by-callers
             (sort (loop for k being the hash-keys of caller-sets using (hash-value es)
                        collect (list k (length es)
                                      (length (remove-duplicates
                                               (mapcar #'fwb-entry-shape es)))
                                      es))
                  #'> :key #'second))
           (by-calls (sort (loop for k being the hash-keys of call-counts using (hash-value v)
                                collect (cons k v))
                          #'> :key #'cdr)))
      (when verbose
        (format t "~&~%fwb:eval-pattern-tally — ~D entries, ~,1Fs~%"
                (length entries)
                (/ (- (get-internal-real-time) t0) internal-time-units-per-second))
        (format t "  ~30a ~8a ~8a ~a~%" "function/arity" "cases" "shapes" "calls")
        (dolist (row (subseq by-callers 0 (min top (length by-callers))))
          (destructuring-bind (key n-cases n-shapes es) row
            (declare (ignore es))
            (format t "  ~30a ~8D ~8D ~D~%"
                    key n-cases n-shapes (cdr (assoc key by-calls :test #'equal))))))
      (list :calls by-calls
            :callers (mapcar (lambda (r) (cons (first r) (second r))) by-callers)
            :shape-spread (mapcar (lambda (r) (cons (first r) (third r))) by-callers)))))
