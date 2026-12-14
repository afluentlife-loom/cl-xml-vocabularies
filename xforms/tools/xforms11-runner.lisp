;;;; xforms/tools/xforms11-runner.lisp — the XForms 1.1 model-level catalogue,
;;;; checked on the in-process FormModel (XF2, 2026-10-18; before it, as far as
;;;; the engine could check without an XForms processor)
;;;; (XForms Q5, 2026-10-15; moved into xforms/ with its catalogue, XL3,
;;;; 2026-10-16). A tool, loaded by LOAD as the project's tools/ are; the
;;;; XForms pins load it (xforms/test/xf5-model-catalogue.lisp).
;;;;
;;;; THE CATALOGUE. xforms/data/xforms11-model-cases.xml (grammar:
;;;; xforms/data/xforms11-model-cases.rnc) restates chapters 4, 6, 7 and 10 of the W3C
;;;; XForms 1.1 Test Suite (the :XFORMS11-TESTS corpus of data/corpora.sexp) as
;;;; machine checks: per case, the pass criterion verbatim, the scenarios
;;;; (steps from xforms-ready, then what must hold) or why none can be stated.
;;;;
;;;; WHAT IT CHECKS ON (XF2, 2026-10-18). The in-process FormModel
;;;; (xforms/src/form-model.lisp, XF1): each scenario on a FRESH model of the
;;;; case's form, initialized through xforms-ready (XForms 1.1 §4.2); its steps
;;;; in order — activate a trigger by label or id (XForms 1.1 §4.6.8), the
;;;; user's input into a bound control (XForms 1.1 §4.6.1), an event
;;;; dispatched — then each expectation judged:
;;;;   - a <node> check: the value of what REF selects and the FormModel's
;;;;     INHERITED model item properties (XForms 1.1 §6.1), or its absence;
;;;;   - a <value> check: EXPR's string as a control shows it, XPath 1.0's
;;;;     string() (the FormModel's 1.1 profile); a <count>: count(NODESET);
;;;;   - <message> checks: the messages the steps made shown (initialization's
;;;;     when there are none), matched in order, at the stated level;
;;;;     <no-message>; <exception>: the event the form halted on.
;;;; Expressions are evaluated as XForms 1.1 §7.2 sets the context (the
;;;; FormModel's PROBE-CONTEXT). A state check on a halted form fails, except
;;;; one that asks that nothing be seen (SEES-NOTHING-P). What the FormModel
;;;; does not do is NOT RUN, with its reason: a submission, an author schema's
;;;; type, the engine's if() gap.
;;;;
;;;; THE GATE. CASE-OUTCOMES over the catalogue, judged against the booking
;;;; xforms/data/xforms11-model-gate.sexp by JUDGE-BOOKING (the 4.0 gates'
;;;; shape, test/gate-40.lisp) in the xforms suite
;;;; (xforms/test/xf2-catalogue-gate.lisp); WRITE-BOOKING re-books after a
;;;; measured change, keeping each non-passing case's hand-written cause.
;;;;
;;;; Usage (a pinned cold sbcl; it loads what it needs):
;;;;   (load "xforms/tools/xforms11-runner.lisp")
;;;;   (xforms11-runner:run)            ; per-chapter counts, fails, not-run reasons
;;;;   (xforms11-runner:run :verbose t) ; one line per check

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a
  ;; system loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
  (load (merge-pathnames "../../tools/load-without-reload.lisp"
                         #.(or *compile-file-truename* *load-truename*))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; LOAD-WITHOUT-RELOAD, not LOAD-SYSTEM nor REQUIRE-SYSTEM (internal record of 2026-11-27,
  ;; internal record of 2026-12-02): the XForms pins LOAD this file in the middle of the xforms
  ;; label's run (XF5-RUNNER), and a LOAD-SYSTEM there plans every loaded
  ;; system below it again — in an image that met serapeum's cold-cache
  ;; race (internal record of 2026-11-14) that session recompiled iter.lisp and reloaded the
  ;; engine and the xforms systems under the run. REQUIRE-SYSTEM skips a
  ;; system already loaded, but loads an absent one with no :FORCE-NOT, so
  ;; that session plans the loaded systems below it too (ASDF 3.3.1,
  ;; internal record of 2026-11-27 F3): with the race forced, LOADing this file after the test
  ;; system reloaded 32 of them (internal record of 2026-12-02 X1). The helper loads only what
  ;; is missing and reloads nothing; in a cold image it loads everything,
  ;; as before.
  (load-without-reload:load-without-reload "cl-xml-vocabularies/impl")
  (load-without-reload:load-without-reload "cl-xml-vocabularies/relaxng")
  (load-without-reload:load-without-reload "cl-xml-vocabularies/corpora"))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; the processor the catalogue is checked on (XF2, 2026-10-17): the
  ;; in-process FormModel, xforms/src/form-model.lisp
  (load-without-reload:load-without-reload "cl-xml-vocabularies-xforms"))

(defpackage #:xforms11-runner
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:rng #:cl-xml-vocabularies/relaxng)
                    (#:xf #:cl-xml-vocabularies-xforms))
  (:export #:run #:read-catalogue #:check-case #:check-inline #:case-verdict #:coverage #:fidelity #:fidelity-case
           #:*project-root* #:case-outcomes #:read-booking #:judge-booking #:write-booking #:booking-path))

(in-package #:xforms11-runner)

(defvar *project-root*
  (merge-pathnames "../" (make-pathname :name nil :type nil
                                        :defaults #.(or *compile-file-truename* *load-truename*)))
  "The xforms/ directory whose data/ catalogue is read: this source file's
   parent's parent, captured at read time (as tools/corpus-cache.lisp does).
   Moved with the runner from the checkout's tools/ to xforms/tools/
   (2026-10-16, XL3), so it names xforms/ now.")

(defparameter +xforms-ns+ "http://www.w3.org/2002/xforms")

;;; ── Reading ──────────────────────────────────────────────────────────

(defun read-text (path)
  "The text of the XML file PATH, decoded by its declared encoding (the
   suite's forms are ISO-8859-1, the catalogue UTF-8)."
  (let ((latin (with-open-file (s path :external-format :latin-1)
                 (let ((str (make-string (file-length s))))
                   (subseq str 0 (read-sequence str s))))))
    (if (search "ISO-8859-1" latin :end2 (min 200 (length latin)) :test #'char-equal)
        latin
        (with-open-file (s path :external-format :utf-8)
          (let ((str (make-string (file-length s))))
            (subseq str 0 (read-sequence str s)))))))

(defun parse-file (path)
  (nav:parse-xml (coerce (read-text path) '(simple-array character (*)))))

(defun elements (node)
  (remove-if-not (lambda (n) (eq (nav:node-type n) :element)) (nav:child-nodes node)))

(defun named (node local &optional (ns ""))
  (remove-if-not (lambda (e) (and (string= (nav:local-name e) local)
                                  (string= (or (nav:namespace-uri e) "") ns)))
                 (elements node)))

(defun attr (element name &optional (ns ""))
  (let ((a (find-if (lambda (a) (and (string= (nav:local-name a) name)
                                     (string= (or (nav:namespace-uri a) "") ns)))
                    (nav:attributes element))))
    (and a (nav:string-value a))))

(defun descendants (node)
  (loop for e in (elements node) append (cons e (descendants e))))

(defun suite-root ()
  (merge-pathnames "Test/XForms1.1/Edition1/"
                   (corpus-cache:corpus-root :xforms11-tests)))

(defun catalogue-path () (merge-pathnames "data/xforms11-model-cases.xml" *project-root*))
(defun grammar-path () (merge-pathnames "data/xforms11-model-cases.rnc" *project-root*))

(defun read-catalogue ()
  "The catalogue's document element, after it is checked against its
   grammar. Refuses an invalid catalogue: its counts would mean nothing."
  (let* ((root (nav:document-element (parse-file (catalogue-path))))
         (grammar (rng::compile-compact (uiop:read-file-string (grammar-path)))))
    (unless (rng:validate grammar root)
      (error "xforms11-runner: ~a is not valid against ~a" (catalogue-path) (grammar-path)))
    root))

;;; ── Evaluation ───────────────────────────────────────────────────────

;;; ── The form ─────────────────────────────────────────────────────────

;;; ── Binds and model item properties ──────────────────────────────────

;;; ── Checks ───────────────────────────────────────────────────────────

(defstruct run-state
  "One scenario's FormModel (FM), the exception event it halted on (HALTED),
   what it could not do (UNSUPPORTED), and how many messages it had shown
   when the scenario's steps began (SEEN)."
  fm halted unsupported (seen 0))

(defparameter +suite-expression-profile+ :xpath-1.0-compat
  "The expression profile every form model of this runner is made with
   (XF:MAKE-FORM-MODEL :EXPRESSION-PROFILE), selected EXPLICITLY (internal record of 2026-10-27,
   2026-10-27): the FormModel's default is XPath 3.1, but the W3C XForms 1.1
   suite measures XForms 1.1, whose expressions XForms 1.1 §7 says `are based
   on [XPath 1.0]', so its booking (data/xforms11-model-gate.sexp) is
   measured in XPath 1.0 compatibility mode, as it was booked. On 3.1 four
   cases move (6.1.4.b, 6.1.5.a, 7.8.1.a, 7.9.6.a; internal record of 2026-10-27 S3).")

(defun open-model (doc base)
  "DOC run as a FormModel through xforms-ready (XForms 1.1 §4.2) — BASE the
   form's location, which an instance's src resolves against — as a
   RUN-STATE, in +SUITE-EXPRESSION-PROFILE+."
  (handler-case (make-run-state :fm (xf:make-form-model doc :base base
                                                            :expression-profile +suite-expression-profile+))
    (xf:xforms-fatal (c) (make-run-state :fm (xf:xforms-fatal-form-model c) :halted (xf:xforms-fatal-event c)))
    (xf:lens-refused (c) (make-run-state :unsupported (princ-to-string c)))
    (xf:form-model-unsupported (c) (make-run-state :unsupported (princ-to-string c)))))

(defun check-eval (fm check expr)
  "EXPR as a check states it (the catalogue grammar's ctx): evaluated with
   the root element of the default instance of the check's model, or of its
   instance, as context, narrowed by its context expression (XForms 1.1
   §7.2)."
  (xf:form-model-eval fm expr :model (attr check "model") :instance (attr check "instance")
                              :context (attr check "context")))

(defun check-nodes (fm check expr)
  (let ((v (check-eval fm check expr)))
    (remove-if-not #'nav:node-p (if (listp v) v (list v)))))

(defun check-string (fm check expr)
  "EXPR's string as the check states it, as a control shows it: the
   FormModel's XPath 1.0 string() (the 1.1 profile's), in CHECK-EVAL's
   context."
  (xf:form-model-string fm expr :model (attr check "model") :instance (attr check "instance")
                                :context (attr check "context")))

(defun run-step (state step)
  "One scenario STEP on STATE's FormModel (the catalogue grammar's steps):
   activate the trigger with that label or id (XForms 1.1 §4.6.8), the user's
   input into the control bound to REF (XForms 1.1 §4.6.1), or an event
   dispatched to TARGET (the first model when there is none). Returns a
   problem when the step names nothing the form has; a fatal exception or
   something unsupported is recorded in STATE."
  (let ((fm (run-state-fm state)) (kind (nav:local-name step)))
    (handler-case
        (cond ((string= kind "activate")
               (unless (xf:form-model-activate fm :label (and (attr step "trigger") (collapse (attr step "trigger")))
                                                  :id (attr step "id"))
                 (format nil "activate: no control ~a" (or (attr step "trigger") (attr step "id")))))
              ((string= kind "input")
               (let ((node (first (check-nodes fm step (attr step "ref")))))
                 (if node
                     (progn (xf:form-model-input fm node (nav:string-value step)) nil)
                     (format nil "input: ~a selects nothing" (attr step "ref")))))
              ((string= kind "dispatch")
               (unless (xf:form-model-dispatch fm (attr step "name") (attr step "target"))
                 (format nil "dispatch: no target ~a" (attr step "target")))))
      (xf:xforms-fatal (c) (setf (run-state-halted state) (xf:xforms-fatal-event c)) nil)
      ;; the runner's own probe (an input's ref) failing is the runner's
      ;; problem, not the form's halt (decision of 2026-11-14)
      (xf:probe-failed (c) (format nil "~a: ~a" kind c))
      (xf:form-model-unsupported (c) (setf (run-state-unsupported state) (princ-to-string c)) nil))))

(defun bool-text (b) (if b "true" "false"))

(defun collapse (s)
  "S whitespace-collapsed, as a control renders text (the catalogue's
   comparison rule, data/xforms11-model-cases.rnc)."
  (let ((words '()) (start nil))
    (loop for i from 0 to (length s)
          for c = (and (< i (length s)) (char s i))
          do (if (and c (not (member c '(#\Space #\Tab #\Newline #\Return))))
                 (unless start (setf start i))
                 (when start (push (subseq s start i) words) (setf start nil))))
    (format nil "~{~a~^ ~}" (nreverse words))))

(defun check-node (fm check)
  "A <node> check: the first node REF selects — its value, the model item
   properties the check states (the FormModel's inherited state, XForms 1.1
   §6.1), its absence, or a value it must not show. Returns (values PROBLEMS
   NOT-RUN), NOT-RUN a reason when a stated validity rests on a type this
   FormModel cannot judge (an author schema's)."
  (let* ((node (first (check-nodes fm check (attr check "ref"))))
         (problems '()))
    (cond ((attr check "not-value")
           (when (and node (string= (collapse (nav:string-value node)) (collapse (attr check "not-value"))))
             (push (format nil "value ~s, which must not be seen" (attr check "not-value")) problems)))
          ((attr check "absent")
           (when node (push "ref selects a node; absent expected" problems)))
          ((null node) (push "ref selects nothing" problems))
          (t
           (when (and (attr check "valid") (not (xf:node-type-known-p fm node)))
             (return-from check-node (values nil "a type no built-in names (an author schema's)")))
           (let ((state (xf:node-state fm node)))
             (flet ((cmp (name expected actual)
                      (when (and expected (string/= expected actual))
                        (push (format nil "~a: expected ~s, got ~s" name expected actual) problems))))
               (cmp "value" (let ((v (attr check "value"))) (and v (collapse v))) (collapse (nav:string-value node)))
               (dolist (p '("relevant" "readonly" "required" "valid"))
                 (cmp p (attr check p) (bool-text (getf state (intern (string-upcase p) :keyword)))))))))
    (values (nreverse problems) nil)))

(defun check-value (fm check)
  "A <value> check: string(EXPR), as an xforms:output value= shows it
   (XForms 1.1 §8.1.5), whitespace collapsed on both sides."
  (let ((got (collapse (princ-to-string (check-string fm check (attr check "expr")))))
        (want (collapse (nav:string-value check))))
    (unless (equal got want) (list (format nil "expected ~s, got ~s" want got)))))

(defun check-count (fm check)
  "A <count> check: the number of nodes NODESET selects."
  (let ((got (length (check-nodes fm check (attr check "nodeset"))))
        (want (parse-integer (string-trim " " (nav:string-value check)))))
    (unless (= got want) (list (format nil "expected ~d nodes, got ~d" want got)))))

(defun message-matches-p (check message)
  "Does MESSAGE, (LEVEL TEXT), show what the <message> or <no-message> CHECK
   names — its text, whitespace collapsed, at its level when it states one?"
  (and (string= (collapse (second message)) (collapse (nav:string-value check)))
       (or (null (attr check "level")) (string= (attr check "level") (first message)))))

(defun sees-nothing-p (check)
  "Does CHECK ask that nothing be seen — a <value> whose content is empty
   (\"You must see no value\"), a <node> with not-value or absent? On a form
   that has halted (XForms 1.1 §4.5: \"Fatal error (halts processing)\")
   nothing is shown, so such a check holds (the suite's 7.8.2.c: \"an
   xforms-binding-exception message or a fatal error … You must see no value
   for the Invalid Property output\")."
  (let ((kind (nav:local-name check)))
    (or (and (string= kind "value") (string= (collapse (nav:string-value check)) ""))
        (and (string= kind "node") (or (attr check "not-value") (attr check "absent")) t))))

(defun judge-state (fm check)
  "A <node>, <value> or <count> check on FM: (:PASS), (:FAIL PROBLEMS) or
   (:NOT-RUN REASON)."
  (handler-case
      (let ((kind (nav:local-name check)))
        (multiple-value-bind (problems not-run)
            (cond ((string= kind "node") (check-node fm check))
                  ((string= kind "value") (check-value fm check))
                  ((string= kind "count") (check-count fm check)))
          (cond (not-run (list :not-run not-run))
                (problems (list :fail problems))
                (t (list :pass)))))
    (xf:form-model-unsupported (c) (list :not-run (princ-to-string c)))
    (xf:xforms-fatal (c) (list :fail (list (format nil "the check raised ~a" (xf:xforms-fatal-event c)))))
    (xf:probe-failed (c) (list :fail (list (format nil "the check's probe failed: ~a" c))))
    (error (e) (list :fail (list (format nil "raised: ~a" e))))))

(defun judge-expect (state check messages cursor)
  "One expectation of a scenario judged on STATE: (values OUTCOME CURSOR),
   OUTCOME (:PASS) / (:FAIL PROBLEMS) / (:NOT-RUN REASON). MESSAGES are those
   the scenario's steps made shown (initialization's when it has none);
   CURSOR is what of them is left after the message checks before this one,
   which match in order (the catalogue grammar: \"in order among the
   scenario's message checks\"). A state check on a halted form fails: it has
   halted (XForms 1.1 §4.5: \"Fatal error (halts processing)\")."
  (let ((kind (nav:local-name check)) (fm (run-state-fm state)))
    (flet ((verdict (problems) (if problems (list :fail problems) (list :pass))))
      (cond ((run-state-unsupported state) (values (list :not-run (run-state-unsupported state)) cursor))
            ((string= kind "exception")
             (values (verdict (unless (equal (run-state-halted state) (attr check "event"))
                                (list (format nil "~a not dispatched~@[ (halted on ~a)~]"
                                              (attr check "event") (run-state-halted state)))))
                     cursor))
            ((string= kind "message")
             (let ((hit (member-if (lambda (m) (message-matches-p check m)) cursor)))
               (values (verdict (unless hit (list (format nil "no message ~s after the earlier ones; shown: ~s"
                                                          (collapse (nav:string-value check)) (mapcar #'second messages)))))
                       (if hit (rest hit) cursor))))
            ((string= kind "no-message")
             (values (verdict (if (string= (collapse (nav:string-value check)) "")
                                  (and messages (list (format nil "messages shown: ~s" (mapcar #'second messages))))
                                  (and (some (lambda (m) (message-matches-p check m)) messages)
                                       (list "the message was shown"))))
                     cursor))
            ((and (run-state-halted state) (sees-nothing-p check)) (values (list :pass) cursor))
            ((run-state-halted state) (values (list :fail (list (format nil "halted on ~a" (run-state-halted state)))) cursor))
            ((null fm) (values (list :fail (list "no FormModel")) cursor))
            (t (values (judge-state fm check) cursor))))))

(defvar *case-halts* :off
  "While CASE-OUTCOMES checks a case, the exception events its scenarios'
   forms halted on (XForms 1.1 §4.5.1), newest first; :OFF otherwise, when
   CHECK-SCENARIO keeps none. The suite's own error names: what a case that
   does not pass is registered with (internal record of 2026-12-01, decision of 2026-11-29).")

(defun check-scenario (doc base scenario)
  "SCENARIO on a fresh FormModel of DOC: its state after xforms-ready, its
   steps in order (a step that names nothing, a halt or something unsupported
   ends them), then each expectation judged — ((KIND OUTCOME) …)."
  (let* ((state (open-model doc base))
         (fm (run-state-fm state))
         (step-p (lambda (e) (member (nav:local-name e) '("activate" "input" "dispatch") :test #'string=)))
         (steps (remove-if-not step-p (elements scenario)))
         (problem nil))
    (when (and fm steps (not (run-state-halted state)) (not (run-state-unsupported state)))
      (setf (run-state-seen state) (length (xf:form-model-message-log fm)))
      (dolist (s steps)
        (unless (or problem (run-state-halted state) (run-state-unsupported state))
          (setf problem (run-step state s)))))
    (when (and (listp *case-halts*) (run-state-halted state))
      (pushnew (run-state-halted state) *case-halts* :test #'equal))
    (let* ((messages (and fm (nthcdr (run-state-seen state) (xf:form-model-message-log fm))))
           (cursor messages))
      (loop for check in (remove-if step-p (elements scenario))
            collect (list (nav:local-name check)
                          (if problem
                              (list :fail (list problem))
                              (multiple-value-bind (outcome rest) (judge-expect state check messages cursor)
                                (setf cursor rest)
                                outcome)))))))

(defun case-verdict (outcomes)
  "A case's verdict from its checks' OUTCOMES (see CHECK-CASE)."
  (let ((kinds (mapcar #'first outcomes)))
    (cond ((member :fail kinds) :fail)
          ((every (lambda (k) (eq k :pass)) kinds) :pass)
          ((member :pass kinds) :partial)
          (t :not-run))))

(defun check-case (case &key doc base)
  "CASE's verdict and its checks: (VERDICT . ((KIND OUTCOME) ...)). VERDICT
   is :NOT-CHECKABLE, :PASS (every check run and agreeing), :FAIL (one
   disagreed), :PARTIAL (some passed, the rest not run) or :NOT-RUN. Each
   scenario runs on a fresh FormModel of the case's form (CHECK-SCENARIO);
   DOC and BASE, when given, are checked instead of the suite's file."
  (if (named case "not-checkable")
      (list :not-checkable)
      (multiple-value-bind (doc base)
          (if doc
              (values doc base)
              (handler-case (let ((path (merge-pathnames (attr case "path") (suite-root))))
                              (values (parse-file path) path))
                (error (e) (return-from check-case (list :fail (list "form" (list :fail (list (princ-to-string e)))))))))
        (let ((results (loop for scenario in (named case "scenario")
                             append (check-scenario doc base scenario))))
          (cons (case-verdict (mapcar #'second results)) results)))))

(defun check-inline (form-text case-text)
  "CHECK-CASE on a form and a catalogue <case> given as TEXT — the door the
   pins use (xforms/test/xf5-model-catalogue.lisp, XF Q5;
   xforms/test/xf2-catalogue-gate.lisp, XF2), so they need no corpus."
  (flet ((parse (s) (nav:parse-xml (coerce s '(simple-array character (*))))))
    (check-case (nav:document-element (parse case-text))
                :doc (parse form-text) :base *default-pathname-defaults*)))

;;; ── The run ──────────────────────────────────────────────────────────

(defparameter +driver-ns+ "http://www.w3c.org/MarkUp/Forms/XForms/Test/11"
  "The namespace of the suite's driver pages (driverPages/xml/), which list
   each chapter's testCase entries.")

(defun driver-rows (chapter-number)
  "The driver page of chapter CHAPTER-NUMBER as rows (NAME SECTION
   DESCRIPTION LINK), whitespace collapsed, in the page's order — each
   testCase's testCaseName, testCaseSection, testCaseDescription and
   testCaseLink, the link without its leading `../../'. The ONE reading of a
   driver page (COVERAGE and FIDELITY both ask it)."
  (let ((driver (nav:document-element
                 (parse-file (merge-pathnames (format nil "driverPages/xml/XF11TestSuiteChpt~a.xml" chapter-number)
                                              (suite-root))))))
    (loop for spec in (named driver "specChapter" +driver-ns+)
          append (loop for tc in (named spec "testCase" +driver-ns+)
                       collect (mapcar (lambda (field)
                                         (let* ((e (first (named tc field +driver-ns+)))
                                                (v (and e (collapse (nav:string-value e)))))
                                           (if (and v (string= field "testCaseLink") (eql 0 (search "../../" v)))
                                               (subseq v 6)
                                               v)))
                                       '("testCaseName" "testCaseSection" "testCaseDescription" "testCaseLink"))))))

(defun coverage (catalogue)
  "The catalogue against the suite: for each chapter, the case ids must be
   the driver page's testCaseName list in order, and every case's file must
   exist. Returns the problems, NIL when it covers the chapters exactly."
  (let ((problems '()))
    (dolist (chapter (named catalogue "chapter"))
      (let* ((n (attr chapter "number"))
             (names (mapcar #'first (driver-rows n)))
             (ids (mapcar (lambda (c) (attr c "id")) (named chapter "case"))))
        (unless (equal names ids)
          (push (format nil "chapter ~a: ~d ids, the driver page lists ~d~@[; first difference at ~a~]"
                        n (length ids) (length names)
                        (loop for a in ids for b in names unless (equal a b) return a))
                problems))
        (dolist (c (named chapter "case"))
          (unless (probe-file (merge-pathnames (attr c "path") (suite-root)))
            (push (format nil "~a: no file ~a" (attr c "id") (attr c "path")) problems)))))
    (nreverse problems)))

(defun fidelity-case (case doc row)
  "Is CASE (a catalogue <case>) the suite's own text? DOC is its form, ROW its
   DRIVER-ROWS row. The problems, NIL when it is: the id, section, title and
   path are the driver page's; the criterion is the form's instruction labels
   (each xforms:label saying `must', joined in document order) or, in a form
   with none, the whole text of one of its elements — verbatim, whitespace
   collapsed; every <activate trigger=…> names a trigger or submit of the
   form by its label. Written 2026-10-16 (XL3) to re-check the catalogue the
   Q5 session left uncommitted against the suite rather than trust it."
  (let* ((problems '())
         (all (cons (nav:document-element doc) (descendants (nav:document-element doc))))
         (xf (lambda (e local) (and (string= (nav:local-name e) local)
                                    (equal (nav:namespace-uri e) +xforms-ns+))))
         (text (lambda (e) (collapse (nav:string-value e))))
         (criterion (funcall text (first (named case "criterion"))))
         (musts (loop for e in all
                      when (and (funcall xf e "label") (search "must" (funcall text e) :test #'char-equal))
                        collect (funcall text e)))
         (triggers (loop for e in all
                         when (or (funcall xf e "trigger") (funcall xf e "submit"))
                           collect (let ((l (first (named e "label" +xforms-ns+)))) (and l (funcall text l))))))
    (destructuring-bind (name section description link) row
      (loop for (what want got) in (list (list "id" name (attr case "id"))
                                         (list "section" section (attr case "section"))
                                         (list "title" description (collapse (or (attr case "title") "")))
                                         (list "path" link (attr case "path")))
            unless (equal want got)
              do (push (format nil "~a: the driver page says ~s, the catalogue ~s" what want got) problems)))
    (unless (if musts
                (string= criterion (format nil "~{~a~^ ~}" musts))
                (some (lambda (e) (string= criterion (funcall text e))) all))
      (push (format nil "criterion is not the form's text: ~s" criterion) problems))
    (dolist (scenario (named case "scenario"))
      (dolist (step (named scenario "activate"))
        (let ((label (attr step "trigger")))
          (when (and label (not (member (collapse label) triggers :test #'equal)))
            (push (format nil "activate ~s: no trigger or submit has that label" label) problems)))))
    (nreverse problems)))

(defun fidelity (catalogue)
  "FIDELITY-CASE over every case of CATALOGUE against the suite: the
   problems, each prefixed by its case id; NIL when every case is the suite's
   own text. Run after COVERAGE (it pairs cases with driver rows by order)."
  (loop for chapter in (named catalogue "chapter")
        append (loop for case in (named chapter "case")
                     for row in (driver-rows (attr chapter "number"))
                     append (mapcar (lambda (p) (format nil "~a ~a" (attr case "id") p))
                                    (handler-case
                                        (fidelity-case case (parse-file (merge-pathnames (attr case "path") (suite-root))) row)
                                      (error (e) (list (format nil "unreadable: ~a" e))))))))

(defun booking-path ()
  "The catalogue's gate booking, xforms/data/xforms11-model-gate.sexp."
  (merge-pathnames "data/xforms11-model-gate.sexp" *project-root*))

(defun case-outcomes (catalogue)
  "Each machine-checkable case of CATALOGUE run on the FormModel: (ID
   VERDICT DETAIL CODE CHECKS), DETAIL the first failing or not-run check's
   (KIND OUTCOME REASON), or NIL for a pass; CODE the exception events the
   case's forms halted on (*CASE-HALTS*, joined by spaces), NIL for none;
   CHECKS every check's (KIND OUTCOME) — the case's answer, which the gate's
   case register digests for a case that does not pass (internal record of 2026-12-01, decision
   1120). JUDGE-BOOKING and WRITE-BOOKING read the first three."
  (loop for chapter in (named catalogue "chapter")
        append (loop for case in (named chapter "case")
                     for (r halts) = (let ((*case-halts* '()))
                                       (list (check-case case) (reverse *case-halts*)))
                     unless (eq (first r) :not-checkable)
                       collect (list (attr case "id") (first r)
                                     (find-if (lambda (c) (not (eq (first (second c)) :pass))) (rest r))
                                     (and halts (format nil "~{~a~^ ~}" halts))
                                     (rest r)))))

(defun read-booking (&optional (path (booking-path)))
  "The booking plist at PATH: (:measured TEXT :cases ((ID VERDICT) …)
   :causes ((ID :class CLASS :reason TEXT) …)), or (:cases NIL) when there
   is none (every case then unbooked, every one red)."
  (if (probe-file path)
      (with-open-file (s path)
        (let ((*read-eval* nil) (*package* (find-package "XFORMS11-RUNNER")))
          (read s)))
      (list :cases nil)))

(defun judge-booking (outcomes booking)
  "OUTCOMES (CASE-OUTCOMES) against BOOKING, the gate-40 judgement per case
   (test/gate-40.lisp): every finding is red — (KIND ID DETAIL), KIND
   :UNBOOKED (a case with no row), :REGRESSION (booked :pass, not passing),
   :STALE (booked otherwise, now passing), :CHANGED (another non-passing
   verdict), :MISSING (booked, not run), :UNEXPLAINED (a non-passing case
   with no cause), :STALE-CAUSE (a cause for a case booked :pass). NIL is
   green."
  (let ((rows (getf booking :cases)) (causes (getf booking :causes)) (findings '()))
    (flet ((note (kind id detail) (push (list kind id detail) findings)))
      (loop for (id verdict detail) in outcomes
            for row = (assoc id rows :test #'string=)
            do (cond ((null row) (note :unbooked id verdict))
                     ((eq (second row) verdict))
                     ((eq (second row) :pass) (note :regression id detail))
                     ((eq verdict :pass) (note :stale id (second row)))
                     (t (note :changed id (list (second row) verdict detail)))))
      (loop for (id verdict) in rows
            do (unless (assoc id outcomes :test #'string=) (note :missing id verdict))
               (let ((cause (assoc id causes :test #'string=)))
                 (cond ((and (not (eq verdict :pass)) (null cause)) (note :unexplained id verdict))
                       ((and (eq verdict :pass) cause) (note :stale-cause id (getf (rest cause) :class)))))))
    (nreverse findings)))

(defun write-booking (outcomes &key (stream *standard-output*) (measured "") (causes (getf (read-booking) :causes)))
  "Print the booking file for OUTCOMES — measured, never written by hand —
   with CAUSES, the hand-written cause of each case that does not pass, kept
   from the current booking. Re-book after a measured change."
  (let ((*package* (find-package "XFORMS11-RUNNER")) (*print-case* :downcase))
    (format stream ";;;; xforms/data/xforms11-model-gate.sexp — the XForms 1.1 model-level~%~
                    ;;;; catalogue's gate booking (XF2): each machine-checkable case's verdict on~%~
                    ;;;; the in-process FormModel, MEASURED (xforms11-runner:write-booking), and the~%~
                    ;;;; cause of each that does not pass, written by hand with its class —~%~
                    ;;;; :form-model, :compiler, :xpath-compat, :catalogue, :renderer, :out-of-slice.~%~
                    ;;;; Judged by xforms11-runner:judge-booking in the xforms suite~%~
                    ;;;; (xforms/test/xf2-catalogue-gate.lisp): any difference is red.~%")
    (format stream "(:measured ~s~% :cases (" measured)
    (loop for (id verdict) in outcomes
          for first = t then nil
          do (format stream "~:[~%         ~;~](~s ~s)" first id verdict))
    (format stream ")~% :causes (")
    (loop for c in causes
          for first = t then nil
          do (format stream "~:[~%          ~;~]~s" first c))
    (format stream "))~%")))

(defun not-run-class (detail)
  "A not-run reason without its case's particulars (the expression), so the
   reasons count by kind."
  (let ((s (princ-to-string detail)))
    (subseq s 0 (or (search " — " s) (length s)))))

(defun run (&key verbose (stream *standard-output*))
  "Check every case on the FormModel; print per-chapter counts, every
   failure, and why checks were not run. Returns the per-chapter rows."
  (let* ((rows '()) (reasons (make-hash-table :test #'equal)) (fails '())
         (catalogue (read-catalogue))
         (uncovered (coverage catalogue)))
    (format stream "~&Catalogue: valid against its grammar; coverage of the driver pages: ~:[exact~;~:*~{~a~^; ~}~]~%"
            uncovered)
    (format stream "~&Fidelity to the suite's text (ids, sections, titles, paths, criteria, triggers): ~:[exact~;~:*~{~a~^; ~}~]~%"
            (and (null uncovered) (fidelity catalogue)))
    (dolist (chapter (named catalogue "chapter"))
      (let ((row (list :chapter (attr chapter "number") :cases 0 :not-checkable 0
                       :pass 0 :partial 0 :not-run 0 :fail 0
                       :checks 0 :checks-pass 0 :checks-fail 0 :checks-not-run 0)))
        (dolist (case (named chapter "case"))
          (let* ((r (check-case case)) (verdict (first r)))
            (incf (getf row :cases))
            (incf (getf row verdict))
            (dolist (c (rest r))
              (destructuring-bind (kind (outcome &optional detail)) c
                (incf (getf row :checks))
                (incf (getf row (ecase outcome (:pass :checks-pass) (:fail :checks-fail) (:not-run :checks-not-run))))
                (case outcome
                  (:not-run (incf (gethash (not-run-class detail) reasons 0)))
                  (:fail (push (list (attr case "id") kind detail) fails)))
                (when verbose
                  (format stream "~&  ~a ~a ~(~a~)~@[ ~a~]~%" (attr case "id") kind outcome detail))))))
        (push row rows)))
    (setf rows (nreverse rows))
    (format stream "~&~%| chapter | cases | not machine-checkable | pass | partial | fail | not run | checks | pass | fail | not run |~%|---|---|---|---|---|---|---|---|---|---|---|~%")
    (dolist (r rows)
      (format stream "| ~a | ~d | ~d | ~d | ~d | ~d | ~d | ~d | ~d | ~d | ~d |~%"
              (getf r :chapter) (getf r :cases) (getf r :not-checkable) (getf r :pass)
              (getf r :partial) (getf r :fail) (getf r :not-run)
              (getf r :checks) (getf r :checks-pass) (getf r :checks-fail) (getf r :checks-not-run)))
    (format stream "~&~%Checks not run, by reason:~%")
    (let ((rs '())) (maphash (lambda (k v) (push (cons k v) rs)) reasons)
      (dolist (r (sort rs #'> :key #'cdr)) (format stream "  ~4d  ~a~%" (cdr r) (car r))))
    (format stream "~&~%Failures (~d):~%" (length fails))
    (dolist (f (reverse fails)) (format stream "  ~a ~a: ~{~a~^; ~}~%" (first f) (second f) (third f)))
    rows))
