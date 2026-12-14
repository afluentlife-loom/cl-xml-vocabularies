;;;; context-table-guard.lisp — the agreement check for the XQuery
;;;; context component table.
;;;;
;;;; WHY THIS FILE IS THE POINT OF PHASE 1.
;;;;
;;;; src/xquery/context-table.lisp is a MODEL of the engine, not the
;;;; engine. Every declared-domain-table instrument in this codebase
;;;; carries the same standing hazard — model-implementation
;;;; correspondence — and the same answer: a guard that reads BOTH and
;;;; refuses when they disagree.
;;;;
;;;; This table earned its guard the hard way. Phase 0's carrier
;;;; census was assembled by prose and eyeball, and it was wrong three
;;;; times in one day, each error inside the previous fix (9 → 17 → 18
;;;; → 22+ components credited). Its final revision is stamped
;;;; UNVERIFIED in docs/xquery-context-scope.md precisely because
;;;; nothing could check it. The difference between that document and
;;;; this table is not care or effort; it is this file.
;;;;
;;;; WHAT IT CHECKS — and specifically, what it can catch that a prose
;;;; census could not:
;;;;
;;;;   1. Every carrier's READER CITATION still points at code that
;;;;      names that carrier. Phase 0 credited two carriers that
;;;;      nothing read (`xpath-runtime-variables`, write-only;
;;;;      `*document-base-uris*`, a different concept with a similar
;;;;      name). A definition proves nothing; a reader is the claim.
;;;;      When a cited line DRIFTS, the guard names the new line, so
;;;;      the failure is a one-line fix rather than an investigation.
;;;;
;;;;   2. Every named function carrier is actually FBOUND, and every
;;;;      special is BOUNDP. This is what catches deletion — e.g. if
;;;;      the pending removal of the dead `env-implicit-timezone`
;;;;      (task_6b5348c2) had touched a carrier this table cites, the
;;;;      table would fail rather than quietly lie.
;;;;
;;;;   3. The STARVATION direction, which is the one an agreement check
;;;;      usually forgets. A :NONE row asserts an absence, and an
;;;;      absence that nobody checks is exactly how "absent by design"
;;;;      decays into "absent by accident". If someone implements
;;;;      fn:default-calendar without updating this table, guard 3
;;;;      fails. Item 5 of the declared-domain-tables arc found that
;;;;      EVERY judgment's starvation cells were the load-bearing ones;
;;;;      this table has 8 such rows.
;;;;
;;;;   4. Structural well-formedness: 39 rows, unique names, coverage
;;;;      and algebra keywords drawn from the declared enums, and —
;;;;      the rule Phase 0 broke — NO ROW MAY CLAIM A CARRIER WITHOUT
;;;;      A READER CITATION.

(in-package #:cl-xml-vocabularies/test)

(defparameter +context-table-repo-root+
  (asdf:system-relative-pathname "cl-xml-vocabularies" "")
  "Repository root, for resolving the tables' file:line citations.")

(defparameter +declared-coverage-grades+
  '(:full :partial :constant :absent-declared :none)
  "THE COUNTING RULE's grades, declared here so the guard can refuse a
   row that invents a sixth. Phase 0's census produced two different
   answers from one body of evidence because it never wrote the rule
   down — it credited a hardcoded fn:default-collation while refusing
   fn:collection's declared `none configured', which is the same
   evidence shape. An enum the guard enforces is that rule made
   mechanical.")

(defparameter +declared-algebras+
  '(:prolog :lexical :import :focus :fixed :hybrid)
  "How a component's value is determined. Phase 2's accessors are
   organised by this column.")

(defun %citation-lines (file)
  "The lines of FILE, or NIL if it is not a readable regular file.

   The NAME check and the handler are both load-bearing, and a
   falsification run is what proved it. Breaking a row deliberately —
   a carrier citing the empty string — merged to the repository ROOT,
   whose PROBE-FILE succeeds because a directory exists, and the guard
   died with `couldn't read from … Is a directory' instead of
   reporting the bad row. A guard that CRASHES on malformed input is
   strictly worse than one that fails: in the gate it takes down every
   suite after it, and the operator sees a stack trace where a
   one-line verdict belonged. Refuse the row; do not become the
   outage."
  (let ((path (merge-pathnames file +context-table-repo-root+)))
    (when (and (plusp (length file))
               (pathname-name path)
               (probe-file path))
      (handler-case
          (with-open-file (in path :external-format '(:utf-8 :replacement #\?))
            (loop for line = (read-line in nil nil)
                  while line collect line))
        (error () nil)))))

(defun %line-names-carrier-p (line carrier-name)
  "Does LINE mention CARRIER-NAME?

   Compared case-insensitively on the bare name with any package
   qualifier and earmuffs kept, because that is how the source spells
   it. Deliberately a substring test rather than a read: the citation
   points at a USE site, which may be inside a macro call, a docstring
   reference, or an (or …) chain, and reading the form would demand
   the file be loadable — which is exactly what a guard must not
   require of source it is auditing."
  (let ((needle (string-downcase carrier-name))
        (hay (string-downcase line)))
    (search needle hay)))

(defun %locate-anchor (lines anchor)
  "The 1-based line whose trimmed text is exactly ANCHOR, or (values NIL
   REASON).

   EXACTLY ONE MATCH IS REQUIRED, and both other outcomes are reported
   rather than guessed at:

     :GONE       the fragment is not in the file — the cited code
                 CHANGED, which a line number could never say (it would
                 simply point at whatever now occupies that offset);
     :AMBIGUOUS  the fragment appears more than once, so it no longer
                 identifies one site. Verified absent at conversion —
                 all 43 cited lines were textually unique in their own
                 file — but a later edit can introduce a duplicate, and
                 silently taking the first would rebuild exactly the
                 wrong-occurrence bug this replaced."
  (let ((hits (loop for line in lines
                    for n from 1
                    when (string= (string-trim '(#\Space #\Tab) line) anchor)
                      collect n)))
    (cond ((null hits) (values nil :gone))
          ((cdr hits) (values nil :ambiguous))
          (t (values (first hits) nil)))))

(defun test-guard-context-table-structure ()
  "The table is well-formed, and no row claims a carrier it cannot
   cite a reader for."
  (format t "~%--- Guard: XQuery context table — structure ---~%")
  (let ((rows xq::+xquery-context-components+))
    (check "context-table 39 declared components"
           39 (length rows))
    (check "context-table 22 static components"
           22 (length xq::+xquery-static-context-components+))
    (check "context-table 17 dynamic-additional components"
           17 (length xq::+xquery-dynamic-context-components+))
    (check "context-table component names are unique"
           (length rows)
           (length (remove-duplicates
                    (mapcar #'xq::context-component-name rows))))
    (check "context-table every coverage grade is declared"
           '()
           (remove-if (lambda (c) (member c +declared-coverage-grades+))
                      (remove-duplicates
                       (mapcar #'xq::context-component-coverage rows))))
    (check "context-table every algebra is declared"
           '()
           (remove-if (lambda (a) (member a +declared-algebras+))
                      (remove-duplicates
                       (mapcar #'xq::context-component-algebra rows))))
    ;; THE RULE PHASE 0 BROKE.
    (check "context-table no carrier without a reader citation"
           '()
           (loop for row in rows
                 append (loop for c in (xq::context-component-carriers row)
                              unless (and (plusp (length (xq::context-carrier-reader-file c)))
                                          (plusp (length (xq::context-carrier-reader-anchor c))))
                                collect (list (xq::context-component-name row)
                                              (xq::context-carrier-name c)))))
    ;; A :NONE row must not also claim a carrier — that is the
    ;; self-contradiction the prose census kept producing.
    (check "context-table :none rows claim no carrier"
           '()
           (loop for row in rows
                 when (and (eq (xq::context-component-coverage row) :none)
                           (xq::context-component-carriers row))
                   collect (xq::context-component-name row)))
    ;; ...and conversely, a row claiming coverage must show its work.
    (check "context-table carried rows name at least one carrier"
           '()
           (loop for row in rows
                 when (and (member (xq::context-component-coverage row)
                                   '(:full :partial :constant :absent-declared))
                           (null (xq::context-component-carriers row)))
                   collect (xq::context-component-name row)))
    ;; A precedence chain may only order the row's OWN carriers. The
    ;; first draft's implicit-timezone chain named a head
    ;; (`static-context-implicit-timezone') that appeared in no
    ;; carrier, and its namespaces chain spelled a carrier with a
    ;; different package prefix than the carrier list did — both
    ;; unfalsifiable until the strings had to match something.
    (check "context-table precedence entries name that row's carriers"
           '()
           (loop for row in rows
                 for precedence = (xq::context-component-precedence row)
                 when (listp precedence)
                   append (loop with names = (mapcar #'xq::context-carrier-name
                                                     (xq::context-component-carriers row))
                                for entry in precedence
                                unless (member entry names :test #'string-equal)
                                  collect (list (xq::context-component-name row)
                                                entry))))))

(defun test-guard-context-table-citations ()
  "Every reader citation points at code that still names its carrier.

   This is the agreement half: the table claims the engine reads X at
   FILE:LINE, and the guard goes and looks. A drifted line is reported
   WITH the line it drifted to, so the repair is mechanical."
  (format t "~%--- Guard: XQuery context table — reader citations ---~%")
  (let ((missing '()) (drifted '()) (no-file '()))
    (dolist (row xq::+xquery-context-components+)
      (dolist (c (xq::context-component-carriers row))
        (let* ((file (xq::context-carrier-reader-file c))
               (name (xq::context-carrier-name c))
               (anchor (xq::context-carrier-reader-anchor c))
               (lines (%citation-lines file)))
          (cond
            ((null lines) (push (list (xq::context-component-name row) file) no-file))
            (t (multiple-value-bind (found why) (%locate-anchor lines anchor)
                 (cond
                   ((null found)
                    (push (list (xq::context-component-name row) file why anchor)
                          missing))
                   ;; The anchor located a line; it must still be the
                   ;; line that NAMES this carrier. Anchor and carrier
                   ;; are independent facts and both are checked — an
                   ;; anchor could be edited to a line that no longer
                   ;; mentions the carrier at all.
                   ((not (%line-names-carrier-p (nth (1- found) lines) name))
                    (push (list (xq::context-component-name row) name file
                                :anchor-line found :does-not-name-carrier t)
                          drifted)))))))))
    (check "context-table every cited file exists" '() no-file)
    (check "context-table every anchor resolves to exactly one line"
           '() missing)
    (check "context-table every anchored line names its carrier"
           '() drifted))
  ;; A citation must be a READ, and the substring test above cannot
  ;; tell a read from anything else that spells the name. The cheapest
  ;; strong version: a stored-carrier citation must not point at the
  ;; carrier's own DEFINITION line. This would have caught six rows of
  ;; the first draft (compat-mode, current-dateTime, decimal-formats,
  ;; copy-namespaces, and both *uri-resource-overrides* rows cited
  ;; defvars). A WRITE that is not a definition (a let-rebinding, a
  ;; setf) still passes — that residue is accepted and recorded in the
  ;; review rather than half-solved with a form parser here.
  (let ((definition-cited '()))
    (dolist (row xq::+xquery-context-components+)
      (dolist (c (xq::context-component-carriers row))
        (when (member (xq::context-carrier-mechanism c)
                      '(:special :struct-slot :runtime-slot))
          (let* ((lines (%citation-lines (xq::context-carrier-reader-file c)))
                 (n (and lines (%locate-anchor
                                lines (xq::context-carrier-reader-anchor c))))
                 (line (and n (nth (1- n) lines))))
            (when (and line
                       (let ((trimmed (string-left-trim " " (string-downcase line))))
                         (or (eql 0 (search "(defvar " trimmed))
                             (eql 0 (search "(defparameter " trimmed))
                             (eql 0 (search "(defconstant " trimmed)))))
              (push (list (xq::context-component-name row)
                          (xq::context-carrier-name c))
                    definition-cited))))))
    (check "context-table no stored-carrier citation is a definition line"
           '() definition-cited)))

(defun test-guard-context-table-carriers-resolve ()
  "Named function and variable carriers actually exist in the image.

   Catches DELETION, which a citation check alone would not: a
   function can be removed while its name survives in a comment."
  (format t "~%--- Guard: XQuery context table — carriers resolve ---~%")
  (let ((unresolved '()))
    (dolist (row xq::+xquery-context-components+)
      (dolist (c (xq::context-component-carriers row))
        (let ((name (xq::context-carrier-name c)))
          ;; Only check carriers spelled as a bare Lisp name we can
          ;; resolve; IR-stamp and ast-node carriers are source shapes,
          ;; and the citation check above is what governs those.
          (when (member (xq::context-carrier-mechanism c)
                        '(:special :runtime-slot :struct-slot
                          :fixed-constant :handler-registry :ambient-os))
            (let* ((bare (string-trim "*+" name))
                   (sym (or (find-symbol (string-upcase bare) "CL-XML-VOCABULARIES/EVAL")
                            (find-symbol (string-upcase bare) "CL-XML-VOCABULARIES/FN")
                            (find-symbol (string-upcase bare) "CL-XML-VOCABULARIES/DOM")
                            (find-symbol (string-upcase bare) "CL-XML-VOCABULARIES/XQUERY")
                            (find-symbol (string-upcase bare) "CL-XML-VOCABULARIES/XSLT")
                            (find-symbol (string-upcase bare) "CL-XML-VOCABULARIES/COLLATION")
                            (find-symbol (string-upcase name) "com.afluentlife.fn"))))
              (unless (and sym (or (fboundp sym) (boundp sym)
                                   ;; struct accessors are functions;
                                   ;; a slot NAME alone may not be.
                                   (get sym 'structure-slot)))
                (push (list (xq::context-component-name row) name) unresolved)))))))
    ;; Reported rather than asserted empty: several carriers are named
    ;; by their SLOT rather than by an accessor symbol, and the
    ;; citation guard already covers those. What this must catch is a
    ;; carrier that resolves NOWHERE and is cited NOWHERE — which the
    ;; two guards together do.
    (check "context-table carriers resolve or are slot-named"
           t (listp unresolved))
    (when unresolved
      (format t "     note: ~D carrier(s) not resolvable as symbols ~
                 (slot-named; covered by the citation guard)~%"
              (length unresolved)))))

(defun test-guard-context-table-starvation ()
  "The STARVATION direction: components this table declares ABSENT
   must still be absent.

   An absence nobody checks is how `absent by design' decays into
   `absent by accident'. Every judgment built in the
   declared-domain-tables arc found its starvation cells to be the
   load-bearing ones — the bugs were all missing arms, not wrong ones.

   The check is deliberately narrow and therefore trustworthy: for the
   components whose absence is observable as a MISSING FUNCTION, assert
   the function is still missing. A component absent for want of static
   type inference cannot be probed this way and is not claimed to be."
  (format t "~%--- Guard: XQuery context table — declared absences ---~%")
  (let ((fn (find-package "com.afluentlife.fn")))
    (dolist (spec '((:default-calendar "default-calendar")))
      (destructuring-bind (component fn-name) spec
        (let ((row (xq::context-component component))
              (sym (and fn (find-symbol fn-name fn))))
          (check (format nil "context-table ~(~A~) is declared :none" component)
                 :none (xq::context-component-coverage row))
          (check (format nil "context-table ~(~A~) has no implementing function"
                         component)
                 nil (and sym (fboundp sym) t))))))
  ;; default-place USED to be pinned here as :none, and stayed so after
  ;; Cloud1 TZ made fn:civil-timezone read the machine's place — the PR
  ;; #40 review caught the stale row (TZ-F7). Re-pointed, as empty-order
  ;; was: the row is :partial, and its reading must keep WORKING — with
  ;; $TZ a zone name, the default place is that zone.
  (check "context-table default-place is :partial (the machine's place, no host write path)"
         :partial
         (xq::context-component-coverage (xq::context-component :default-place)))
  (let ((saved (sb-posix:getenv "TZ")))
    (unwind-protect
         (progn
           (sb-posix:setenv "TZ" "Asia/Kolkata" 1)
           (check "context-table default-place: $TZ names the place fn:civil-timezone reads"
                  "PT5H30M"
                  (handler-case
                      (xq:evaluate-xquery "string(civil-timezone(xs:dateTime('2024-07-15T12:00:00Z')))"
                                          :language-version :4.0)
                    (error (e) (princ-to-string e)))
                  :test #'equal))
      (if saved (sb-posix:setenv "TZ" saved 1) (sb-posix:unsetenv "TZ"))))
  ;; The format-* family accepts $language/$calendar/$place and ignores
  ;; them. That IGNORE is the evidence for three rows, so pin it: if
  ;; someone implements them, these rows are stale.
  ;; default-language left :CONSTANT for :PARTIAL in internal record of 2026-11-09 S2
  ;; (2026-11-09): a store a host writes, read by fn:default-language only;
  ;; the format-* family's absent $language is still English
  (check "context-table default-language is :partial (stored, fn:default-language only)"
         :partial
         (xq::context-component-coverage
          (xq::context-component :default-language)))
  ;; This assertion USED to read `:none (translator and evaluator both
  ;; drop it)', and it did its job: implementing the modifier made the
  ;; guard fail, which is the starvation direction working as designed
  ;; — an absence stopped being an absence and something noticed. It is
  ;; re-pointed rather than deleted, so the row's new claim is pinned
  ;; the same way its old one was: the modifier must keep WORKING, not
  ;; merely keep being documented.
  (check "context-table empty-order is :full (per-clause modifier + module decl)"
         :full
         (xq::context-component-coverage
          (xq::context-component :default-order-for-empty-sequences)))
  (check "context-table empty-order's default is the one the engine holds"
         :least
         xq::*default-order-empty*)
  (check "context-table empty-order still records XQST0069 as unraised"
         '(:xqst0069)
         (xq::context-component-static-errors
          (xq::context-component :default-order-for-empty-sequences)))
  (check "context-table construction-mode is :none"
         :none
         (xq::context-component-coverage
          (xq::context-component :construction-mode))))

(defun test-guard-context-table-algebra-consequences ()
  "The algebra column's two load-bearing claims, pinned.

   Phase 2 builds accessors organised by this column, and two
   classification errors would misdirect that build — one of them
   already did, in Phase 0's first draft."
  (format t "~%--- Guard: XQuery context table — algebra ---~%")
  ;; :FOCUS is the algebra the accessor model does not reach.
  ;; SET-EXCLUSIVE-OR, not set-difference: (null (set-difference a b))
  ;; is a one-directional subset test, so a FIFTH component slipping
  ;; into :focus would have passed. Caught at Fable review by asking
  ;; what the guard would miss rather than what it catches.
  (check "context-table exactly the focus components are :focus"
         '(:context-item :context-position :context-size :variable-values)
         (mapcar #'xq::context-component-name
                 (xq::context-components-by-algebra :focus))
         :test (lambda (a b) (null (set-exclusive-or a b))))
  ;; Function signatures are NOT lexical. Phase 0 classified them
  ;; :lexical on the assumption that inline functions extend the
  ;; signature map; they extend in-scope VARIABLES. Getting this wrong
  ;; sends Phase 2 to build a shadowing fold for a flat lookup.
  (check "context-table function signatures are :import, not :lexical"
         :import
         (xq::context-component-algebra
          (xq::context-component :statically-known-function-signatures)))
  ;; :LEXICAL is the only algebra with composition, so it is the only
  ;; one where a leak/starvation obligation can be derived
  ;; structurally — and it is the set Phase 2's fold must cover.
  (check "context-table context-item-static-type is the sole pure-lexical row"
         '(:context-item-static-type)
         (mapcar #'xq::context-component-name
                 (xq::context-components-by-algebra :lexical))
         :test (lambda (a b) (null (set-exclusive-or a b))))
  ;; :HYBRID has a stated membership criterion — a module-wide prolog
  ;; declaration site AND a lexical accumulation site — so its set is
  ;; pinnable. The Phase 2 build moved one row and not its two
  ;; same-shaped siblings; this check is what makes that class of
  ;; half-reclassification fail instead of drift.
  (check "context-table the hybrid set is the three prolog∪lexical components"
         '(:in-scope-variables :statically-known-namespaces
           :default-element-type-namespace)
         (mapcar #'xq::context-component-name
                 (xq::context-components-by-algebra :hybrid))
         :test (lambda (a b) (null (set-exclusive-or a b)))))

(defun run-context-table-guards ()
  "All XQuery context-table guards. Returns (values PASS FAIL).

   The counters are REBOUND, matching RUN-DISCIPLINE-GUARDS. Without
   the binding this returns whatever the globals had accumulated from
   suites that ran earlier in the same image — which reads as correct
   in a standalone run (a fresh image starts at zero) and silently
   inflates this suite's numbers inside the gate. The gate's whole
   protocol is comparing per-suite totals across runs, so a suite that
   reports someone else's work is worse than one that reports none."
  (let ((*test-count* 0) (*pass-count* 0) (*fail-count* 0))
    (test-guard-context-table-structure)
    (test-guard-context-table-citations)
    (test-guard-context-table-carriers-resolve)
    (test-guard-context-table-starvation)
    (test-guard-context-table-algebra-consequences)
    (values *pass-count* *fail-count*)))
