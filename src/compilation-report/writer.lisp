;;;; writer.lisp — the compilation report's WRITER (internal record of 2026-12-11; decisions of 2026-12-11, 2026-12-11).
;;;;
;;;; THE STATE IT READS. XSLT:*COMPILATION-OBSERVER* hands an observer the finished
;;;; COMPILE-STATE. HARVEST-STATE reads it DURING that call (the compiler takes the
;;;; template list apart once the observer returns), through this documented reader
;;;; set of src/xslt's internals — the one place the report depends on them:
;;;;   COMPILE-STATE-VISIBILITY, -DECLARED-VISIBILITY, -COMPONENT-SOURCES (visibility,
;;;;     declared and resolved, and where each component came from);
;;;;   COMPILE-STATE-PACKAGE-NAME, -PACKAGE-VERSION, -EXPLICIT-PACKAGE-P;
;;;;   COMPILE-STATE-ALL-TEMPLATES, -ALL-FUNCTIONS, -GLOBALS, -MODES (the components);
;;;;   IR-VARIABLE-REFERENCE-NAMES (the walk XPST0008's check makes);
;;;;   and the streamability analysis's SA-BODY with the bindings CHECK-STREAMABILITY
;;;;   makes (CALL-WITH-ANALYSIS), as SA-CHECK-TEMPLATE and SA-CHECK-FUNCTION ask it.
;;;; A refactor of any of these is caught by this system's cells, not by a silent gap.
;;;;
;;;; WHAT IT WRITES. compilation-report.rnc, version 0.1: canonical, so an unchanged
;;;; stylesheet gives a byte-identical report (the grammar's header says how).
;;;;
;;;; DECLARED OR HYPOTHETICAL (decision of 2026-12-11). Every template rule's posture and sweep
;;;; are asked; a rule of a mode declared streamable is asked="declared" — the
;;;; compiler has judged it, and the value here is the one it judged — and any other
;;;; is asked="hypothetical": what it would be if it were declared. Asking changes no
;;;; compile result: the analysis runs inside a handler that keeps every condition it
;;;; signals in here, and a hypothetical free-ranging is a value, never a refusal.

(in-package #:cl-xml-vocabularies/compilation-report)

(defparameter +aspects+
  '(("visibility" "xslt-30" "visibility" "3.5.3.1")
    ("posture" "xslt-30" "posture" "19.4")
    ("sweep" "xslt-30" "sweep" "19.6")
    ("scope-of-variables" "xslt-30" "scope-of-variables" "9.9"))
  "Each aspect's anchor, static in version 0.1 (internal record of 2026-12-11 question 7): (name spec anchor
   section), as spec-queries found them (internal record of 2026-12-11 evidence/record.log: visibility
   '3.5.3.1 Visibility of Components', posture '19.4 Determining the Posture of a
   Construct', sweep '19.6 The Sweep of a Construct', scope-of-variables '9.9 Scope of
   Variables').")

(defun name-text (n)
  "N as report text: a name symbol as its EQName Q{uri}local, a mode keyword as
   #unnamed or #all, a string as itself."
  (cond ((null n) "")
        ((eq n :default) "#unnamed")
        ((keywordp n) (format nil "#~(~a~)" n))
        ((symbolp n) (format nil "Q{~a}~a" (or (ignore-errors (eqname:name-uri n)) "") (symbol-name n)))
        (t (princ-to-string n))))

(defun esc (s)
  "S as an XML attribute value: the five delimiters escaped, a line end or tab a space."
  (with-output-to-string (o)
    (loop for c across (princ-to-string s)
          do (case c
               (#\& (write-string "&amp;" o))
               (#\< (write-string "&lt;" o))
               (#\> (write-string "&gt;" o))
               (#\" (write-string "&quot;" o))
               ((#\Newline #\Tab #\Return) (write-char #\Space o))
               (t (write-char c o))))))

(defun source-text (sources)
  "A component's sources (COMPILE-STATE-COMPONENT-SOURCES) as sorted text: local,
   override, or used:NAME for the package it was accepted from."
  (format nil "~{~a~^ ~}"
          (sort (mapcar (lambda (s)
                          (cond ((keywordp s) (string-downcase s))
                                ((xslt::xslt-stylesheet-p s)
                                 (format nil "used:~a" (name-text (xslt::xslt-stylesheet-package-name s))))
                                ;; PROCESS-USE-PACKAGE files the xsl:use-package ELEMENT
                                (t (let ((n (ignore-errors (xslt::attr-value s nil "name"))))
                                     (if n (format nil "used:~a" n) "other")))))
                        sources)
                #'string<)))

(defun global-reads (form globals)
  "The globals FORM references by name, as sorted EQName texts (IR-VARIABLE-REFERENCE-NAMES
   ∩ GLOBALS). A local with a global's name is not told apart: an upper bound."
  (let ((names (ignore-errors (xslt::ir-variable-reference-names form))))
    (sort (remove-duplicates (mapcar #'name-text (intersection names globals :test #'eq))
                             :test #'string=)
          #'string<)))

(defun call-with-analysis (state thunk)
  "THUNK under the bindings CHECK-STREAMABILITY makes for STATE (src/xslt/streamability.lisp):
   the state the analysis reads, the user-function rule, every global's declared type,
   the processor's extensions on, nothing enclosing."
  (let ((xslt::*sa-state* state)
        (xe::*stream-user-function-rule* #'xslt::sa-user-function-call)
        (xe::*stream-type-declines* nil)
        (xe::*stream-variable-postures* nil)
        (xe::*stream-variable-types* nil)
        (xe::*stream-declared-variable-types* (xslt::sa-global-declared-types state))
        (xe::*stream-extensions* t)
        (xslt::*sa-in-fork* nil)
        (xslt::*sa-iterate-params* nil)
        (xslt::*sa-enclosing-group-posture* nil)
        (xslt::*sa-construct* nil))
    (funcall thunk)))

(defun measure (thunk)
  "(posture sweep) as lowercase texts from THUNK's two values, or (\"unassessed\" nil)
   when the analysis signals: something in the construct it has no rule for, or a rule
   that refuses it. Nothing it signals leaves here."
  (handler-case (multiple-value-bind (p s) (funcall thunk)
                  (list (string-downcase p) (string-downcase s)))
    (error () (list "unassessed" nil))))

(defun rule-stream (tmpl)
  "A template rule's (posture sweep), as SA-CHECK-TEMPLATE judges it (XSLT 3.0 §6.6.4):
   its body striding under its pattern's match type, its parameters' types in scope, the
   posture adjusted for its declared result type — asked of every rule."
  (measure
   (lambda ()
     (xslt::with-sa-context (:striding (xslt::sa-pattern-match-type (xslt::xslt-template-pattern tmpl)))
       (let ((xe::*stream-variable-types*
               (append (xslt::sa-param-types (xslt::xslt-template-params tmpl))
                       xe::*stream-variable-types*))
             (xe::*stream-declared-variable-types*
               (append (xslt::sa-declared-types (xslt::xslt-template-params tmpl))
                       xe::*stream-declared-variable-types*)))
         (multiple-value-bind (bp bs bu) (xslt::sa-body (xslt::xslt-template-body tmpl))
           (values (xslt::sa-type-adjusted bp bs bu (xslt::xslt-template-as-type tmpl)) bs)))))))

(defun function-stream (fn)
  "A function's (category posture sweep): with a streamability category, its body as
   SA-CHECK-FUNCTION judges it (XSLT 3.0 §19.8.5); unclassified, (\"unclassified\" nil nil)."
  (let ((category (xslt::sa-function-category fn)))
    (if (eq category :unclassified)
        (list "unclassified" nil nil)
        (cons (string-downcase category)
              (measure
               (lambda ()
                 (let ((params (xslt::xslt-function-params fn)))
                   (multiple-value-bind (bp bs bu)
                       (let ((xe::*stream-variable-postures* (xslt::sa-streaming-parameter-binding fn category))
                             (xe::*stream-variable-types* (xslt::sa-param-types params))
                             (xe::*stream-declared-variable-types*
                               (append (xslt::sa-declared-types params) xe::*stream-declared-variable-types*)))
                         (xslt::sa-body (xslt::xslt-function-body fn) :posture :roaming :type xe::+node-kinds+))
                     (xslt::sa-type-adjusted bp bs bu (xslt::xslt-function-return-type fn))))))))))

(defun streamable-modes (state)
  "The keys of STATE's modes declared streamable=\"yes\" (SA-CHECK-MODES' list)."
  (loop for key being the hash-keys of (xslt::compile-state-modes state)
          using (hash-value policy)
        when (xslt::xslt-mode-policy-streamable policy) collect key))

(defun own-component-p (home)
  "Is HOME (a template's, function's or global's) this package's own: no home, or
   :USING-PACKAGE-ROOT (CHECK-VARIABLE-REFERENCES' test)?"
  (or (null home) (eq home :using-package-root)))

(defun harvest-components (state)
  "STATE's components, each (kind name arity visibility declared source): every key of
   its visibility table, the package's own and the accepted ones."
  (let ((declared (xslt::compile-state-declared-visibility state))
        (sources (xslt::compile-state-component-sources state))
        (components '()))
    (maphash (lambda (key v)
               (let* ((long (consp (cdr key)))
                      (d (gethash key declared)))
                 (push (list (string-downcase (princ-to-string (car key)))
                             (name-text (if long (second key) (cdr key)))
                             (and long (third key))
                             (string-downcase v) (and d (string-downcase d))
                             (source-text (gethash key sources)))
                       components)))
             (xslt::compile-state-visibility state))
    components))

(defun harvest-rules (state globals)
  "STATE's own template rules, each (mode match asked (posture sweep) reads): asked
   \"declared\" in a mode declared streamable (or #all when one is), \"hypothetical\"
   otherwise. Under CALL-WITH-ANALYSIS."
  (let ((streamable (streamable-modes state)))
    (loop for tm in (xslt::compile-state-all-templates state)
          for mode = (xslt::xslt-template-mode tm)
          when (and (xslt::xslt-template-pattern tm) (own-component-p (xslt::xslt-template-home tm)))
            collect (list (name-text mode)
                          (xslt::sa-pattern-source (xslt::xslt-template-pattern tm))
                          (if (or (member mode streamable) (and (eq mode :all) streamable))
                              "declared" "hypothetical")
                          (rule-stream tm)
                          (global-reads (xslt::xslt-template-body tm) globals)))))

(defun harvest-bodies (state globals)
  "STATE's own named templates (name reads), functions (name arity stream reads) and
   globals (name kind reads), as a plist :TEMPLATES :FUNCTIONS :GLOBALS. Under
   CALL-WITH-ANALYSIS (a categorised function's stream is asked)."
  (list :templates (loop for tm in (xslt::compile-state-all-templates state)
                         when (and (null (xslt::xslt-template-pattern tm))
                                   (xslt::xslt-template-name tm)
                                   (own-component-p (xslt::xslt-template-home tm)))
                           collect (list (name-text (xslt::xslt-template-name tm))
                                         (global-reads (xslt::xslt-template-body tm) globals)))
        :functions (loop for fn in (xslt::compile-state-all-functions state)
                         when (own-component-p (xslt::xslt-function-home fn))
                           collect (list (name-text (xslt::xslt-function-name fn))
                                         (length (xslt::xslt-function-params fn))
                                         (function-stream fn)
                                         (global-reads (xslt::xslt-function-body fn) globals)))
        :globals (loop for g in (xslt::compile-state-globals state)
                       when (own-component-p (sixth g))
                         collect (list (name-text (third g)) (string-downcase (second g))
                                       (global-reads (fourth g) globals)))))

(defun harvest-state (state)
  "What STATE, a finished COMPILE-STATE, holds for the report, as a plist — read now,
   during the observer's call. Only the package's own templates, functions and globals
   (OWN-COMPONENT-P); accepted ones appear as components with a used: source."
  (let ((globals (mapcar #'third (xslt::compile-state-globals state))))
    (list* :package (name-text (xslt::compile-state-package-name state))
           :package-version (or (xslt::compile-state-package-version state) "")
           :explicit (and (xslt::compile-state-explicit-package-p state) t)
           :components (harvest-components state)
           (call-with-analysis state
                               (lambda ()
                                 (list* :rules (harvest-rules state globals)
                                        (harvest-bodies state globals)))))))

(defun canonical (rows &rest keys)
  "ROWS sorted on the texts of KEYS, each an accessor: the report's canonical order,
   never hash-table or document order. Rows equal on every key keep no order of their
   own, so KEYS must make every row's identity."
  (sort (copy-list rows)
        (lambda (a b)
          (loop for k in keys
                for x = (princ-to-string (or (funcall k a) ""))
                for y = (princ-to-string (or (funcall k b) ""))
                unless (string= x y) return (string< x y)
                finally (return nil)))))

(defun write-reads (names out)
  "A reads element per name, in the order given (already sorted)."
  (dolist (n names) (format out "<reads name=\"~a\"/>" (esc n))))

(defun write-components (h out)
  "H's component elements, by kind, name and arity."
  (dolist (c (canonical (getf h :components) #'first #'second #'third))
    (destructuring-bind (kind name arity vis declared source) c
      (format out "~&    <component kind=\"~a\" name=\"~a\"~@[ arity=\"~a\"~] visibility=\"~a\"~@[ declared=\"~a\"~]~:[~; source=\"~:*~a\"~]/>"
              (esc kind) (esc name) arity vis declared
              (and (plusp (length source)) (esc source))))))

(defun write-rules (h out)
  "H's rule elements, by mode and match; an identical pair after the first carries
   its ordinal. The posture and sweep, or posture=\"unassessed\"."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (r (canonical (getf h :rules) #'first #'second))
      (destructuring-bind (mode match asked stream rds) r
        (let ((n (incf (gethash (list mode match) seen 0))))
          (format out "~&    <rule mode=\"~a\" match=\"~a\"~:[~; ordinal=\"~:*~a\"~] asked=\"~a\" posture=\"~a\"~@[ sweep=\"~a\"~]>"
                  (esc mode) (esc match) (and (> n 1) n) asked (first stream) (second stream))
          (write-reads rds out)
          (format out "</rule>"))))))

(defun write-bodies (h out)
  "H's template, function and global elements, each by its identity."
  (dolist (tm (canonical (getf h :templates) #'first))
    (format out "~&    <template name=\"~a\">" (esc (first tm)))
    (write-reads (second tm) out)
    (format out "</template>"))
  (dolist (f (canonical (getf h :functions) #'first #'second))
    (destructuring-bind (name arity (category &optional posture sweep) rds) f
      (format out "~&    <function name=\"~a\" arity=\"~a\" category=\"~a\"~:[~; asked=\"declared\"~]~@[ posture=\"~a\"~]~@[ sweep=\"~a\"~]>"
              (esc name) arity category posture posture sweep)
      (write-reads rds out)
      (format out "</function>")))
  (dolist (g (canonical (getf h :globals) #'first))
    (format out "~&    <global name=\"~a\" kind=\"~a\">" (esc (first g)) (second g))
    (write-reads (third g) out)
    (format out "</global>")))

(defun report-package-text (harvest module &key errors parse-error)
  "One package element as text: for HARVEST (HARVEST-STATE's plist) of a stylesheet that
   compiled; with ERRORS, its greedy static-error set, each (code message uri line column);
   with PARSE-ERROR, its message. MODULE names the stylesheet, relative to the caller's root."
  (with-output-to-string (out)
    (cond (parse-error
           (format out "~&  <package module=\"~a\" status=\"parse-error\" message=\"~a\"/>"
                   (esc module) (esc parse-error)))
          (errors
           (format out "~&  <package module=\"~a\" status=\"static-errors\">" (esc module))
           (dolist (e (canonical (mapcar (lambda (e) (list (princ-to-string (first e)) (fourth e))) errors)
                                 #'first #'second))
             (format out "~&    <static-error code=\"~a\"~@[ line=\"~a\"~]/>" (esc (first e))
                     (and (integerp (second e)) (second e))))
           (format out "~&  </package>"))
          (t
           (format out "~&  <package module=\"~a\" status=\"compiled\"~:[~; name=\"~:*~a\"~]~:[~; package-version=\"~:*~a\"~] explicit=\"~:[false~;true~]\">"
                   (esc module)
                   (let ((n (getf harvest :package))) (and (plusp (length n)) (esc n)))
                   (let ((v (getf harvest :package-version))) (and (plusp (length v)) (esc v)))
                   (getf harvest :explicit))
           (write-components harvest out)
           (write-rules harvest out)
           (write-bodies harvest out)
           (format out "~&  </package>")))))

(defun write-report (package-texts out &key engine)
  "The whole report to the stream OUT: the root with the version (and ENGINE, the commit,
   when given), the aspects' anchors, then PACKAGE-TEXTS (REPORT-PACKAGE-TEXT's), in the
   order given — a caller with several sorts them by module."
  (format out "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<compilation-report xmlns=\"~a\" version=\"~a\"~@[ engine=\"~a\"~]>"
          +report-namespace+ +report-version+ (and engine (esc engine)))
  (dolist (a +aspects+)
    (format out "~&  <aspect name=\"~a\" spec=\"~a\" anchor=\"~a\" section=\"~a\"/>"
            (first a) (second a) (third a) (fourth a)))
  ;; each text was written to a stream of its own, so its leading fresh-line
  ;; emitted nothing: the line break is made here
  (dolist (p package-texts)
    (fresh-line out)
    (write-string (string-left-trim '(#\Newline) p) out))
  (format out "~&</compilation-report>~%"))

(defun report-observer (sink)
  "An observer for XSLT:*COMPILATION-OBSERVER*: each state it is handed is harvested at
   once and the harvest given to SINK, a function of one argument; a harvest that
   signals gives SINK (:HARVEST-ERROR text) instead, so the observer never signals into
   the compilation."
  (lambda (state)
    (funcall sink (handler-case (harvest-state state)
                    (error (c) (list :harvest-error (princ-to-string c)))))))

(defun report-stylesheet (stylesheet-node module &key compile-args)
  "Compile STYLESHEET-NODE (XSLT:COMPILE-STYLESHEET with COMPILE-ARGS) with the report's
   observer bound, and answer (values compiled package-text): the compiled stylesheet, or
   NIL when it does not compile; and its package element, named MODULE. A stylesheet that
   does not compile is reported with its whole static-error set (XSLT:GREEDY-STATIC-ERRORS,
   *STATIC-ERROR-POLICY* :ALL), compiled once more for that. The compiled stylesheet is
   the one COMPILE-STYLESHEET gives without the observer."
  (let* ((harvests '())
         (compiled (let ((xslt:*compilation-observer* (report-observer (lambda (h) (push h harvests)))))
                     (handler-case (apply #'xslt:compile-stylesheet stylesheet-node compile-args)
                       (error () nil))))
         ;; a compilation that compiles others (a static fn:transform) is observed
         ;; after them: its own harvest is the newest
         (harvest (first harvests)))
    (when (and compiled (eq (first harvest) :harvest-error))
      (error "The compilation report could not be harvested: ~a" (second harvest)))
    (values compiled
            (if compiled
                (report-package-text harvest module)
                (report-package-text
                 nil module
                 :errors (or (apply #'xslt:greedy-static-errors stylesheet-node compile-args)
                             ;; refused, yet nothing the greedy policy records:
                             ;; reported as one error with no code
                             (list (list "" "" nil nil nil))))))))

(defun compile-with-report (stylesheet-node &key (module "") engine compile-args)
  "The report's API door (internal record of 2026-12-11 question 8): compile STYLESHEET-NODE with the report
   (REPORT-STYLESHEET) and answer (values compiled report-text) — the compiled stylesheet
   or NIL, and a whole report holding its one package, named MODULE, with ENGINE (the
   commit) on the root when given."
  (multiple-value-bind (compiled text) (report-stylesheet stylesheet-node module :compile-args compile-args)
    (values compiled
            (with-output-to-string (out) (write-report (list text) out :engine engine)))))
