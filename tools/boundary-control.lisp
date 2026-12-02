;;;; boundary-control.lisp — the boundary-control DSL, v0.
;;;;
;;;; "Detectors are perception so could feed a compiler" (David,
;;;; 2026-08-07). A boundary between two models (XDM/CL here) is ONE
;;;; declared object over five nouns — values, doors, seams, names,
;;;; detectors — and DEFINE-BOUNDARY compiles the declaration into
;;;; executable gate checks. Evidence base: gaps 21-35, sixteen
;;;; boundary bugs, zero composition bugs
;;;; (feedback_requisite_variety_parsimony, tightened heuristic).
;;;;
;;;; v0 compiles three check kinds:
;;;;   :value predicate-rules  → source lint (a vectorp in an
;;;;       XDM-facing top-level form requires a stringp guard in the
;;;;       same form, or an explicit `string-safe` waiver comment)
;;;;   :boolean-producers      → generated probes through the
;;;;       consumer channel: string((E) eq true() or (E) eq false())
;;;;       must be "true" — a bare-NIL producer yields empty, EBV
;;;;       false, and the detector fires (gap-32 mechanized)
;;;;   :doors / :seams         → declaration↔code coherence: every
;;;;       cited translator must be fbound. (The inverse — code
;;;;       doors absent from the declaration — is v1, via cg:.)
;;;;
;;;;   (load "tools/boundary-control.lisp")   ; engine loaded
;;;;   (boundary-control:check)               ; (values pass fail report)

(defpackage #:boundary-control
  (:use #:cl)
  (:export #:define-boundary #:check #:*boundaries*))

(in-package #:boundary-control)

(defvar *boundaries* nil
  "Alist of (name . clauses). DEFINE-BOUNDARY replaces by name.")

(defmacro define-boundary (name &body clauses)
  `(progn
     (setf *boundaries*
           (cons (cons ',name ',clauses)
                 (remove ',name *boundaries* :key #'car)))
     ',name))

;;; ------------------------------------------------------------------
;;; Check 1: value predicate-rule lint over source
;;; ------------------------------------------------------------------

(defun %repo-path (relative)
  (merge-pathnames relative
                   (asdf:system-source-directory :cl-xml-vocabularies)))

(defun %top-level-forms (path)
  "Split a source file into rough top-level forms (textual: a new
   form starts at column-0 open paren). Good enough for the lint;
   the reader-based route arrives with the v1 cg-driven checks."
  (let ((forms nil) (current nil))
    (with-open-file (s path)
      (loop for line = (read-line s nil) while line do
        (when (and (plusp (length line)) (char= (char line 0) #\())
          (when current (push (nreverse current) forms))
          (setf current nil))
        (push line current)))
    (when current (push (nreverse current) forms))
    (mapcar (lambda (lines) (format nil "~{~a~%~}" lines))
            (nreverse forms))))

(defun %lint-predicate-rule (rule scan-paths)
  "RULE: (trigger :requires guard). Every top-level form in
   SCAN-PATHS mentioning (TRIGGER must also mention GUARD or carry
   the waiver comment."
  (destructuring-bind (trigger &key requires (waiver "string-safe")) rule
    (let* ((trigger-str (format nil "(~(~a~)" trigger))
           (guard-str (format nil "~(~a~)" (if (consp requires)
                                               (second requires)
                                               requires)))
           (problems nil))
      (dolist (rel scan-paths)
        (dolist (path (directory (%repo-path rel)))
          (dolist (form (%top-level-forms path))
            (when (and (search trigger-str form)
                       (not (search guard-str form))
                       (not (search waiver form)))
              (let ((head (subseq form 0 (min 60 (length form)))))
                (push (format nil "~a: ~a without ~a guard in: ~a…"
                              (file-namestring path) trigger-str
                              guard-str (substitute #\Space #\Newline head))
                      problems))))))
      problems)))

;;; ------------------------------------------------------------------
;;; Check 2: boolean-producer probes through the consumer channel
;;; ------------------------------------------------------------------

(defun %probe-boolean-producer (name sample-expr)
  "A boolean-signature producer must yield an xt boolean: the probe
   (E) eq true() or (E) eq false() collapses a bare-NIL return to
   empty → EBV false → detected."
  (handler-case
      (let* ((expr (format nil "string(((~a) eq true()) or ((~a) eq false()))"
                           sample-expr sample-expr))
             (result (cl-xml-vocabularies/eval:evaluate-xpath
                       (coerce expr '(simple-array character (*)))
                       :environment (cl-xml-vocabularies/eval:make-environment))))
        (unless (equal result "true")
          (format nil "~a: probe ~a => ~s (bare-NIL or non-boolean return)"
                  name sample-expr result)))
    (error (c)
      (format nil "~a: probe ~a signaled: ~a"
              name sample-expr
              (let ((s (princ-to-string c))) (subseq s 0 (min 60 (length s))))))))

(defun %eval-surface (expr)
  (princ-to-string
    (cl-xml-vocabularies/eval:evaluate-xpath
      (coerce expr '(simple-array character (*)))
      :environment (cl-xml-vocabularies/eval:make-environment))))

(defun %probe-notation (channel a b mode)
  "MODE :distinct — the channel carries state, so the two surface
   forms must render differently. MODE :same — the variation is
   NOT a channel, so the reader must normalize both to one
   canonical form."
  (handler-case
      (let ((ra (%eval-surface a))
            (rb (%eval-surface b)))
        (ecase mode
          (:distinct
           (when (equal ra rb)
             (list (format nil "notation ~(~a~): ~a and ~a both => ~s — declared channel LOST (reader dropped state)"
                           channel a b ra))))
          (:same
           (unless (equal ra rb)
             (list (format nil "notation ~(~a~): ~a => ~s but ~a => ~s — surface variation SURVIVED (undeclared complexity leaked past the reader)"
                           channel a ra b rb))))))
    (error (c)
      (list (format nil "notation ~(~a~) probe signaled: ~a" channel
                    (let ((s (princ-to-string c)))
                      (subseq s 0 (min 50 (length s)))))))))

;;; ------------------------------------------------------------------
;;; Check 3: door/seam declaration↔code coherence
;;; ------------------------------------------------------------------

(defun %check-citation (kind name via)
  "Resolve a PKG::NAME citation — case-preserved first (lowercase
   vocabulary packages like com.afluentlife.fn), upcased fallback
   (ordinary packages). A citation may be a function OR a special
   variable (seams can be dynamic policies)."
  (let ((sym (etypecase via
               (symbol via)
               (string
                (let ((colon (search "::" via)))
                  (when colon
                    (let ((pkg-name (subseq via 0 colon))
                          (sym-name (subseq via (+ colon 2))))
                      (or (let ((p (find-package pkg-name)))
                            (and p (find-symbol sym-name p)))
                          (let ((p (find-package (string-upcase pkg-name))))
                            (and p (find-symbol (string-upcase sym-name)
                                                p)))))))))))
    (unless (and sym (or (fboundp sym) (macro-function sym) (boundp sym)))
      (format nil "~(~a~) ~a cites ~a — not fbound/bound (declaration↔code drift)"
              kind name via))))


;;; ------------------------------------------------------------------
;;; v1 check A: node-protocol users must declare a convention
;;; ------------------------------------------------------------------
;;;
;;; The gap-38 bug in detector form. fn:xml-to-json was implemented
;;; taking node()? and given no *fn-arg-conventions* entry, so its
;;; document argument atomized to a string — the gap-2 hazard, at
;;; introduction. The signature manifest could not catch it because
;;; the manifest is hand-written and the function was not in it.
;;; This asks the SOURCE instead: a fn: function whose body reaches
;;; for the node protocol is handling nodes, and therefore owes a
;;; convention.

(defparameter *node-protocol-markers*
  '("dom:node-p" "dom:node-type" "dom:string-value" "dom:child-nodes"
    "dom:local-name" "dom:namespace-uri" "dom:attributes"
    "dom:parent-node" "dom:document-element" "dom:axis-")
  "Calls that mean the code is treating a value as a NODE.")

(defun %fn-defun-name (form)
  "The vocabulary local-name of a (defun fn:|name| ...) form, or NIL."
  (let ((p (search "(defun fn:|" form)))
    (when p
      (let* ((start (+ p (length "(defun fn:|")))
             (end (position #\| form :start start)))
        (when end (subseq form start end))))))

(defun %has-fo-signature-p (local)
  "Does fn:LOCAL have an F&O 3.1 signature row in eval's
   *DERIVED-FN-SIGNATURES*? Such a function's conventions are checked
   against its declared types by fn-signature-conformance."
  (let ((sym (find-symbol "*DERIVED-FN-SIGNATURES*" "CL-XML-VOCABULARIES/EVAL")))
    (and sym (boundp sym)
         (some (lambda (spec)
                 (some (lambda (row) (and (string= (first row) "fn")
                                          (string-equal (second row) local)))
                       (cdr spec)))
               (symbol-value sym)))))

(defun %check-node-protocol-conventions (scan-paths)
  (let ((problems nil)
        (table-fn (find-symbol "ARG-CONVENTIONS-FOR-FN"
                               "CL-XML-VOCABULARIES/EVAL")))
    (when table-fn
      (dolist (rel scan-paths)
        (dolist (path (directory (%repo-path rel)))
          (dolist (form (%top-level-forms path))
            (let ((name (%fn-defun-name form)))
              (when (and name
                         (some (lambda (m) (search m form))
                               *node-protocol-markers*)
                         ;; a 0-arg context function reaches the node
                         ;; through the FOCUS, not through a parameter
                         (not (search "focus-item-required" form))
                         ;; `node-safe`: the function PRODUCES or
                         ;; incidentally handles a node rather than
                         ;; RECEIVING one in a parameter, so :atomic
                         ;; is the right convention
                         (not (search "node-safe" form))
                         ;; SCOPED 2026-09-27: a function with an F&O
                         ;; 3.1 signature row is covered by
                         ;; fn-signature-conformance's DERIVED check,
                         ;; which reads the declared parameter types
                         ;; instead of inferring them from this text
                         ;; (and fired today on a dead branch of
                         ;; fn:stream-available, an xs:string?
                         ;; parameter). The lint keeps the functions
                         ;; with nothing to derive from — the XSLT ones.
                         (not (%has-fo-signature-p name))
                         (null (funcall table-fn name)))
                (push (format nil "fn:~a touches the node protocol but has NO arg-conventions entry (~a) — the gap-2/38 hazard"
                              name (file-namestring path))
                      problems)))))))
    problems))

;;; ------------------------------------------------------------------
;;; v1 check B: inverse door detection — doors in CODE vs declared
;;; ------------------------------------------------------------------
;;;
;;; Every invocation door consults the conventions table; therefore
;;; the callers of ARG-CONVENTIONS-FOR-FN are exactly the doors that
;;; exist. Comparing that set against the declaration catches a door
;;; added in code without being declared (the direction the v0
;;; citation check could not see).

(defvar *graph-unchecked* nil
  "Checks skipped this run because the code graph was absent, as
   strings. Reported by CHECK as a visible line, NOT as a failure: the
   graph missing is a degraded run, not a defect in the code under
   test — but a degraded run that says nothing is indistinguishable
   from a clean one, which is the whole point of collecting these.")

(defun %cg-fn (name)
  "The CG function NAME, or NIL when the code graph is not loaded.

   FIND-PACKAGE FIRST. `(find-symbol \"REACHES\" \"CG\")` SIGNALS a
   package-error when CG does not exist, and at %CHECK-SINK's site that
   call was unguarded — so a run without the graph did not degrade, it
   CRASHED the whole suite with PACKAGE-DOES-NOT-EXIST. Measured
   2026-08-28 by running boundary-control without loading
   tools/code-graph.lisp."
  (let ((pkg (find-package "CG")))
    (when pkg
      (let ((sym (find-symbol name pkg)))
        (when (and sym (fboundp sym)) sym)))))

(defun %check-inverse-doors (declared-doors)
  (let* ((cg (%cg-fn "CALLERS"))
         (callers (and cg (ignore-errors
                            (funcall cg "ARG-CONVENTIONS-FOR-FN")))))
    ;; RECORDED, not skipped. Without this the check returned NIL
    ;; problems whenever the graph was absent — reporting success by
    ;; saying nothing, which reads exactly like having run and found
    ;; nothing. (Masked until 2026-08-28 by %CHECK-SINK crashing first;
    ;; guarding that crash without this would have REVEALED the
    ;; silence rather than fixed it.)
    (unless callers
      (pushnew "inverse-door check UNCHECKED — the code graph is not loaded"
               *graph-unchecked* :test #'string=))
    (when callers
      (flet ((sym-name (s)
               ;; compare on the symbol NAME only: declarations write
               ;; pkg::name, cg reports pkg:name for externals
               (let ((p (position #\: s :from-end t)))
                 (string-upcase (if p (subseq s (1+ p)) s)))))
        (let ((declared (mapcar #'sym-name declared-doors))
              (undeclared nil))
          (dolist (c callers)
            (unless (member (sym-name c) declared :test #'string=)
              (push c undeclared)))
          (mapcar (lambda (c)
                    (format nil "undeclared door: ~a consults the conventions table but no (:door … :via …) names it"
                            c))
                  undeclared))))))

;;; ------------------------------------------------------------------
;;; v1 check C: policy variables must be globally special
;;; ------------------------------------------------------------------
;;;
;;; The gap-43 hazard, which failed SILENTLY: parse-json's policy
;;; defvars sat below their binding site in the file, so at compile
;;; time the names were not special and (let ((*escape-mode* …)))
;;; created LEXICAL bindings. The options were read correctly and
;;; then ignored, with no warning anywhere.

(defun %special-p (sym)
  (eq (sb-int:info :variable :kind sym) :special))

(defun %check-policy-specialness (scan-paths)
  (let ((problems nil))
    (dolist (rel scan-paths)
      (dolist (path (directory (%repo-path rel)))
        (with-open-file (s path)
          (loop for line = (read-line s nil) while line do
            (multiple-value-bind (start end)
                (cl-ppcre:scan "\\((?:let|let\\*)\\s*\\(\\(\\s*(\\*[^ ()]+\\*)" line)
              (declare (ignore end))
              (when start
                (let* ((m (nth-value 1 (cl-ppcre:scan-to-strings
                                         "\\((?:let|let\\*)\\s*\\(\\(\\s*(\\*[^ ()]+\\*)"
                                         line)))
                       (name (and m (plusp (length m)) (aref m 0))))
                  (when name
                    (let* ((colon (search "::" name))
                           (sym (if colon
                                    (let ((pk (find-package (subseq name 0 colon))))
                                      (and pk (find-symbol
                                                (string-upcase
                                                  (subseq name (+ colon 2)))
                                                pk)))
                                    (find-symbol (string-upcase name)
                                                 "CL-XML-VOCABULARIES/FN"))))
                      (when (and sym (not (%special-p sym)))
                        (push (format nil "~a binds ~a which is NOT globally special — LEXICAL binding, policy silently inert (gap-43 class)"
                                      (file-namestring path) name)
                              problems)))))))))))
    problems))


;;; ------------------------------------------------------------------
;;; :sink — "no value may reach here un-crossed"
;;; ------------------------------------------------------------------
;;;
;;; The declaration the variety calculus needs (David, 2026-08-07):
;;; doors say where crossings happen and chokepoints say what they
;;; route through, but nothing said which points MUST NOT be reached
;;; without crossing. A sink names such a point and the guards that
;;; are supposed to protect it.
;;;
;;; What is checkable TODAY is the forward direction: every declared
;;; guard must actually REACH its sink. The converse — that
;;; everything reaching the sink passes through a guard, i.e. that
;;; the guard DOMINATES it — is the deficit term of the variety
;;; calculus, and it needs the declared dynamic edges merged into
;;; the graph first (cg: cannot see hook or function-item edges:
;;; (cg:callers "SERIALIZE-ITEMS-FOR-FN") is NIL though fn:serialize
;;; calls it every time). Declared now so the vocabulary is complete
;;; and the deficit computation has somewhere to attach.

(defun %check-sink (sink-name guards)
  "Forward coherence: each declared guard must reach the sink."
  (let ((reaches-fn (%cg-fn "REACHES"))
        (problems nil))
    (flet ((sym-name (s)
             ;; compare on the symbol NAME: declarations write
             ;; pkg::name, the graph reports pkg:name for externals.
             ;; (Same mismatch the door check hit; reintroduced here
             ;; and caught by the check failing on three sinks I knew
             ;; to be correct — worth a shared helper.)
             (let ((p (position #\: (princ-to-string s) :from-end t)))
               (string-upcase (if p (subseq (princ-to-string s) (1+ p))
                                  (princ-to-string s))))))
    (unless reaches-fn
      (pushnew "sink reachability UNCHECKED — the code graph is not loaded"
               *graph-unchecked* :test #'string=))
    (when reaches-fn
      (dolist (g guards)
        (let* ((reachable (ignore-errors (funcall reaches-fn g)))
               (hit (and reachable
                         (find (sym-name sink-name) reachable
                               :key #'sym-name :test #'string=))))
          ;; A guard whose query comes back EMPTY is not a guard that
          ;; passed: the graph could not see it. Recorded so a blind
          ;; spot cannot masquerade as coherence — the file's own note
          ;; above says dynamic edges are invisible, and this is where
          ;; that invisibility would otherwise read as success.
          (unless reachable
            (pushnew (format nil "sink ~a: guard ~a UNCHECKED — the graph returned no reachable set"
                             sink-name g)
                     *graph-unchecked* :test #'string=))
          (when (and reachable (not hit))
            (push (format nil "sink ~a: declared guard ~a does not REACH it — the declaration is wrong, or the route is a dynamic edge the graph cannot see"
                          sink-name g)
                  problems))))))
    problems))

;;; ------------------------------------------------------------------
;;; The compiler: clauses → check closures
;;; ------------------------------------------------------------------

(defun %compile-boundary-checks (name clauses)
  (declare (ignore name))
  (let ((checks nil)
        (scan-paths (cdr (assoc :scan-paths clauses))))
    ;; v1 whole-boundary checks (not per-clause)
    (when scan-paths
      (push (lambda () (%check-node-protocol-conventions scan-paths)) checks)
      (push (lambda () (%check-policy-specialness scan-paths)) checks))
    (dolist (clause clauses)
      (case (car clause)
        (:value
         (let ((rule (getf (cddr clause) :predicate-rule)))
           (when rule
             (push (lambda () (%lint-predicate-rule rule scan-paths))
                   checks))))
        (:boolean-producers
         (dolist (producer (cdr clause))
           (destructuring-bind (pname sample) producer
             (push (let ((pn pname) (s sample))
                     (lambda ()
                       (let ((problem (%probe-boolean-producer pn s)))
                         (when problem (list problem)))))
                   checks))))
        ;; :notation channel -- the reader's obligation, made
        ;; checkable in BOTH directions (David's principle,
        ;; 2026-08-07: "a reader should only have to handle the
        ;; complexity implicit in the information contained within a
        ;; number's canonical vs surface form"). :CARRIES pairs must
        ;; stay DISTINCT (the channel is real state the reader must
        ;; preserve); :COLLAPSES pairs must become IDENTICAL (surface
        ;; variation with no payload — the reader normalizes it away
        ;; and downstream carries no complexity for it).
        (:notation
         (destructuring-bind (kind cname &key carries collapses via) clause
           (declare (ignore kind))
           (dolist (pair carries)
             (push (let ((c cname) (a (first pair)) (b (second pair)))
                     (lambda () (%probe-notation c a b :distinct)))
                   checks))
           (dolist (pair collapses)
             (push (let ((c cname) (a (first pair)) (b (second pair)))
                     (lambda () (%probe-notation c a b :same)))
                   checks))
           (when via
             (push (let ((c cname) (v via))
                     (lambda ()
                       (let ((problem (%check-citation :notation c v)))
                         (when problem (list problem)))))
                   checks))))
        (:round-trip
         (destructuring-bind (kind rname &key probe expect) clause
           (declare (ignore kind))
           (push (let ((rn rname) (p probe) (e expect))
                   (lambda ()
                     (handler-case
                         (let ((result (cl-xml-vocabularies/eval:evaluate-xpath
                                         (coerce p '(simple-array character (*)))
                                         :environment
                                         (cl-xml-vocabularies/eval:make-environment))))
                           (unless (equal result e)
                             (list (format nil "round-trip ~a: ~s => ~s, expected ~s"
                                           rn p result e))))
                       (error (c)
                         (list (format nil "round-trip ~a signaled: ~a" rn
                                       (let ((s (princ-to-string c)))
                                         (subseq s 0 (min 60 (length s))))))))))
                 checks)))
        (:syntax
         (destructuring-bind (kind char &key tier readtable via) clause
           (declare (ignore kind tier))
           (push (let ((c char) (rt readtable) (v via))
                   (lambda ()
                     (let ((table (named-readtables:find-readtable rt)))
                       (cond
                         ((null table)
                          (list (format nil "syntax #~a: readtable ~s not defined" c rt)))
                         ((not (let ((*readtable* table))
                                 (get-dispatch-macro-character #\# c)))
                          (list (format nil "syntax #~a: not installed in ~s" c rt)))
                         ((let ((problem (%check-citation :syntax c v)))
                            (when problem (list problem))))))))
                 checks)))
        (:sink
         (destructuring-bind (kind sname &key at guarded-by) clause
           (declare (ignore kind))
           (when at
             (push (let ((s sname) (a at))
                     (lambda ()
                       (let ((problem (%check-citation :sink s a)))
                         (when problem (list problem)))))
                   checks))
           (when (and at guarded-by)
             (push (let ((s at) (g guarded-by))
                     (lambda () (%check-sink s g)))
                   checks))))
        ((:door :seam)
         (destructuring-bind (kind dname &key via wrap at) clause
           (dolist (cite (remove nil (list at)))
             (push (let ((k kind) (d dname) (c cite))
                     (lambda ()
                       (let ((problem (%check-citation k d c)))
                         (when problem (list problem)))))
                   checks))
           (let ((cite (or via wrap)))
             (when cite
               (push (let ((k kind) (d dname) (c cite))
                       (lambda ()
                         (let ((problem (%check-citation k d c)))
                           (when problem (list problem)))))
                     checks)))))))
    (nreverse checks)))

(defun check ()
  "Run every declared boundary's compiled checks.
   Returns (values pass fail report-string)."
  (let ((problems nil) (n-checks 0) (*graph-unchecked* nil))
    (dolist (entry *boundaries*)
      (dolist (check (%compile-boundary-checks (car entry) (cdr entry)))
        (incf n-checks)
        (setf problems (append problems (funcall check)))))
    ;; The inverse-door check is a property of the WHOLE system, not
    ;; of one boundary: "which code sites consult the conventions
    ;; table" has a single answer, so it runs once against the union
    ;; of every boundary's declared doors. (Registered per-boundary
    ;; first, which made each boundary report the others' doors as
    ;; undeclared — a scoping bug in the detector, not in the code
    ;; under test.)
    ;; a door has a SITE (:at — where the crossing happens) and a
    ;; CHOKEPOINT (:via — what it routes through). The citation check
    ;; verifies chokepoints; the inverse check compares SITES, since
    ;; that is what consulting the conventions table identifies. The
    ;; distinction was forced by the detector: declaring only :via
    ;; left eval-function-call permanently "undeclared".
    (let ((all-doors (loop for entry in *boundaries*
                           append (loop for c in (cdr entry)
                                        when (eq (car c) :door)
                                          append (remove nil
                                                   (list (getf (cddr c) :at)
                                                         (getf (cddr c) :via)))))))
      (when all-doors
        (incf n-checks)
        (setf problems (append problems (%check-inverse-doors all-doors)))))
    (let ((unchecked (reverse *graph-unchecked*)))
      ;; PRINTED HERE, not left to the caller. verify-everything shows
      ;; a suite's report only `(when (plusp fail))`, so a run that
      ;; PASSES while degraded would carry its UNCHECKED lines in a
      ;; string nobody prints — the same shape as the silence this
      ;; commit is fixing, one level up. Printing from inside the
      ;; check makes the degraded run visible wherever it is invoked.
      (dolist (u unchecked)
        (format t "~&  ?  boundary-control: ~a~%" u))
      (values (if problems 0 1)
              (length problems)
              (concatenate
               'string
               (if problems
                   (format nil "boundary-control: ~d problem~:p:~%~{  ~a~%~}"
                           (length problems) problems)
                   (format nil "boundary-control: ~d compiled checks OK across ~d boundar~:@p"
                           n-checks (length *boundaries*)))
               (if unchecked
                   (format nil "~%boundary-control: ~d check~:p UNCHECKED:~%~{  ?  ~a~%~}"
                           (length unchecked) unchecked)
                   ""))))))

;;; ==================================================================
;;; The declared boundary: XDM ↔ Common Lisp
;;; ==================================================================

(define-boundary xdm/host
  (:inside :xdm :outside :common-lisp)
  (:scan-paths "src/fn/*.lisp" "src/map/*.lisp" "src/array/*.lisp"
               "src/types/*.lisp" "src/protocol/*.lisp")

  ;; -- values ------------------------------------------------------
  ;; The host-subtype mismatch: CL says string⊂vector; XDM says a
  ;; string is an ITEM. Any vectorp dispatch in XDM-facing code
  ;; must guard with stringp (or carry a `string-safe` waiver).
  ;; Instances retired: string-join (gap-23), sort keys (gap-26),
  ;; array:flatten (gap-28), materialize (gap-23 root).
  (:value string :hazard (:host-subtype-of vector)
          :predicate-rule (vectorp :requires (not stringp)))

  ;; The NIL conflation: booleans are :true/:false past the xt
  ;; boundary; a bare-NIL boolean producer reads as EMPTY at
  ;; comparison seams (gap-32). Every boolean-signature function
  ;; is probed via the consumer channel.
  (:boolean-producers
    ("boolean" "boolean(1)")
    ("not" "not(1)")
    ("exists" "exists(1)")
    ("empty" "empty(())")
    ("contains" "contains('ab','a')")
    ("starts-with" "starts-with('ab','a')")
    ("ends-with" "ends-with('ab','b')")
    ("matches" "matches('a','a')")
    ("contains-token" "contains-token('a b','a')")
    ("deep-equal" "deep-equal(1,1)")
    ("doc-available" "doc-available('no-such-file-xyz.xml')")
    ("unparsed-text-available" "unparsed-text-available('no-such-xyz.txt')")
    ("has-children" "has-children(parse-xml('<a/>'))")
    ("lang" "lang('en', parse-xml('<a xml:lang=\"en\"/>')/a)")
    ("codepoint-equal" "codepoint-equal('a','a')")
    ("castable" "1 castable as xs:integer"))

  ;; -- doors -------------------------------------------------------
  ;; Every function-invocation door cites its conventions
  ;; chokepoint; arity is slot data. Enumerated per the tightened
  ;; heuristic (gaps 2/26/28/29/35).
  (:door direct-call
         :at "cl-xml-vocabularies/eval::eval-function-call"
         :via "cl-xml-vocabularies/eval::coerce-fn-arg")
  (:door function-item
         :via "cl-xml-vocabularies/eval::eval-named-fn-ref")
  (:door hof-callback
         :via "cl-xml-vocabularies/fn::coerce-to-xpath-function")
  (:door focus-default
         :via "cl-xml-vocabularies/fn::focus-item-required")
  (:door constructor-call
         :via "cl-xml-vocabularies/eval::cast-value")
  ;; found by the v1 inverse check: the value-level twin of the
  ;; direct-call door (partial application fills its holes with
  ;; runtime values, not IR, and routes here)
  (:door applied-values
         :via "cl-xml-vocabularies/eval::apply-named-function")
  ;; consults the table for INTROSPECTION, not to cross — declared
  ;; so the inverse check stays quiet without being blinded
  (:door legacy-introspection
         :via "cl-xml-vocabularies/eval::node-preserving-fn-p")

  ;; -- sinks -------------------------------------------------------
  ;; Points nothing may reach without having crossed. The guards
  ;; named here are what the deficit term will require to DOMINATE
  ;; each sink once declared dynamic edges are merged into the
  ;; graph; today the check is the forward direction only.
  (:sink string-rendering
         :at "cl-xml-vocabularies/fn::to-xpath-string"
         :guarded-by ("CL-XML-VOCABULARIES/EVAL:EVAL-FUNCTION-CALL"))
  (:sink arithmetic-primitives
         :at "cl-xml-vocabularies/eval::atomize-for-arithmetic"
         :guarded-by ("CL-XML-VOCABULARIES/EVAL:EVAL-XPATH-IR"))
  (:sink cast-application
         :at "cl-xml-vocabularies/eval::apply-xs-constructor"
         :guarded-by ("CL-XML-VOCABULARIES/EVAL:CAST-VALUE"))

  ;; -- notation channels -------------------------------------------
  ;; What a NUMBER's (or value's) surface form carries beyond its
  ;; value, and what it must NOT carry. Each :carries pair is state
  ;; the reader is obliged to preserve; each :collapses pair is
  ;; surface variation the reader must normalize away so no
  ;; downstream consumer pays for it. Measured 2026-08-07, then
  ;; declared — never the reverse.
  ;;
  ;; NOTE the projection distinction: the TYPE channel survives in
  ;; the VALUE (xs:byte(100) instance of xs:byte) but string() drops
  ;; it deliberately (all of xs:integer/xs:double/xs:decimal of 1
  ;; render "1"). Channels are declared per projection; these probes
  ;; are all through the string projection.
  (:notation decimal-scale
             ;; XSD's term is SCALE (digits after the point), and the
             ;; citation check corrected both the symbol and the
             ;; vocabulary — I declared "precision" against an
             ;; accessor that does not exist.
             :via "cl-xml-vocabularies/xnum::xpath-decimal-scale"
             ;; RE-DECLARED 2026-08-08 (gap 46g), from :carries.
             ;; Scale is a genuine channel in the VALUE — the :via
             ;; accessor still reports 2 for xs:decimal('1.50') — but
             ;; through the STRING projection it is spec-required to
             ;; be LOST: F&O 3.1 §19.1.3 drops trailing zeros when
             ;; casting xs:decimal to xs:string, so '1.50' and '1.5'
             ;; must both render "1.5" and xs:decimal('2.0') must
             ;; render "2". This is the projection distinction the
             ;; note above already draws for the TYPE channel.
             ;;
             ;; It moved to :collapses rather than being deleted, so
             ;; the probe keeps teeth in the other direction: if
             ;; scale ever leaks back into the rendering, :same
             ;; fires. The detector was RIGHT that the behaviour
             ;; changed; what it had encoded was our implementation
             ;; rather than the spec's requirement — the same error
             ;; the narrow-integer pin made about rounding.
             :collapses (("string(xs:decimal('1.50'))"
                          "string(xs:decimal('1.5'))")
                         ("string(xs:decimal('2.0'))"
                          "string(xs:decimal('2'))")))
  (:notation timezone-presence
             :carries (("string(xs:date('2002-11-23'))"
                        "string(xs:date('2002-11-23Z'))")
                       ("string(xs:date('2002-11-23Z'))"
                        "string(xs:date('2002-11-23-05:00'))")
                       ("string(xs:time('09:00:00'))"
                        "string(xs:time('09:00:00Z'))")))
  (:notation lexical-space
             :carries (("string(xs:hexBinary('D74D'))"
                        "string(xs:hexBinary('D74D') cast as xs:base64Binary)")))
  (:notation type-tag
             ;; carried in the VALUE, not the string projection
             :carries (("string(xs:byte('100') instance of xs:byte)"
                        "string(xs:short('100') instance of xs:byte)")))
  (:notation numeric-surface
             ;; pure surface — no payload; the reader canonicalizes
             :collapses (("string(xs:integer('007'))" "string(xs:integer('7'))")
                         ("string(xs:integer('+5'))" "string(xs:integer('5'))")
                         ("string(xs:integer(' 7 '))" "string(xs:integer('7'))")
                         ("string(xs:double('1e2'))" "string(xs:double('100'))")
                         ("string(xs:decimal('0005.10'))"
                          "string(xs:decimal('5.10'))")))

  ;; -- syntax ------------------------------------------------------
  ;; Reader-macro doors: crossings with LITERAL SYNTAX, opt-in via
  ;; named readtables (never global). Value tier #$ predates the
  ;; DSL; expression tier #? parses XPath at READ time (compile-
  ;; time parse errors, dumpable IR, function-item result that
  ;; composes through the hof-callback door); document tier #X
  ;; validates at read time, constructs at load time.
  (:syntax #\$ :tier :value :readtable :xdm-syntax
           :via "cl-xml-vocabularies/types::read-xpath-literal")
  (:syntax #\? :tier :expression :readtable :xdm-syntax
           :via "cl-xml-vocabularies/eval::read-xpath-expression")
  (:syntax #\X :tier :document :readtable :xdm-syntax
           :via "cl-xml-vocabularies/eval::read-xml-literal")

  ;; -- seams -------------------------------------------------------
  (:seam arithmetic
         :wrap "cl-xml-vocabularies/eval::atomize-for-arithmetic")
  (:seam string-crossing
         :wrap "cl-xml-vocabularies/fn::to-xpath-string")
  (:seam carrier-crossing
         :wrap "cl-xml-vocabularies/sequences::materialize")
  (:seam map-keys
         :wrap "cl-xml-vocabularies/map::canonical-key")
  (:seam ebv
         :wrap "cl-xml-vocabularies/fn::effective-boolean-value"))


;;; ==================================================================
;;; The second boundary: JSON ↔ XDM — the cross-domain test of the
;;; DSL (gap-38), and the first CANONICAL-TOTAL model-boundary
;;; member declared as such: parse ⊣ serialize doors with
;;; round-trip laws as the species' detector kind.
;;; ==================================================================

(define-boundary json/xdm
  (:inside :xdm :outside :json)

  ;; -- values ------------------------------------------------------
  ;; Declared DEVIATION, not a lurking surprise: spec maps JSON
  ;; numbers to xs:double; this engine preserves integers (queued —
  ;; flipping it interacts with canonical double rendering).
  ;; JSON null maps to the EMPTY SEQUENCE per spec — present-null
  ;; vs absent-key is observable via map:contains (gap-32's
  ;; empty/false separation is what makes this sound).
  (:value json-number :policy :integer-preserving
          :deviation "F&O says xs:double; queued with canonical-double")
  (:value json-null :inside :empty-sequence)
  (:value json-object-order :policy :unspecified
          :deviation "hash-backed maps do not preserve entry order")

  ;; -- doors -------------------------------------------------------
  (:door parse       :via "com.afluentlife.fn::parse-json")
  (:door doc         :via "com.afluentlife.fn::json-doc")
  (:door to-xml      :via "com.afluentlife.fn::json-to-xml")
  (:door from-xml    :via "com.afluentlife.fn::xml-to-json")

  ;; -- seams -------------------------------------------------------
  (:seam duplicates :wrap "cl-xml-vocabularies/fn::*json-duplicates*")

  ;; -- syntax ------------------------------------------------------
  (:syntax #\J :tier :value :readtable :xdm-syntax
           :via "cl-xml-vocabularies/eval::read-json-literal")

  ;; -- round-trip laws (unit/counit of parse ⊣ serialize) ----------
  (:round-trip object
    :probe "xml-to-json(json-to-xml('{\"a\":1}'))"
    :expect "{\"a\":1}")
  (:round-trip nested
    :probe "xml-to-json(json-to-xml('{\"a\":[1,\"x\",true,null]}'))"
    :expect "{\"a\":[1,\"x\",true,null]}")
  (:round-trip escapes
    :probe "xml-to-json(json-to-xml('{\"a\":\"he said \\\"hi\\\"\"}'))"
    :expect "{\"a\":\"he said \\\"hi\\\"\"}")
  (:round-trip empties
    :probe "xml-to-json(json-to-xml('[]'))"
    :expect "[]")
  (:round-trip via-values
    :probe "string(map:get(parse-json(xml-to-json(json-to-xml('{\"k\":\"v\"}'))), 'k'))"
    :expect "v"))
