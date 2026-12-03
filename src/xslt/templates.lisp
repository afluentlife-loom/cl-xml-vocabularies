;;;; templates.lisp — XSLT template rule table + dispatch.
;;;;
;;;; For M1 the table is just a list of XSLT-TEMPLATEs. Dispatch walks
;;;; the list, keeps every template whose pattern matches the context
;;;; node, and returns the winner by:
;;;;   1. Highest import-precedence
;;;;   2. Highest priority (explicit or computed default)
;;;;   3. Latest document order
;;;;
;;;; Later we can index by (mode, principal-kind, name) for O(1)
;;;; candidate lookup; the list scan is fine for M1 correctness.

(in-package #:cl-xml-vocabularies/xslt)

(defstruct template-table
  "Ordered list of templates plus a mode→templates index, plus the
   dispatch index: mode → (name-table generic . by-kind), where NAME-TABLE
   maps (kind . local-name) to the templates whose pattern's LAST step is
   that name test, GENERIC holds every other template of the mode
   (wildcards, kind tests, unions with a generic branch, variables,
   anchors), and BY-KIND maps each node kind to the generic ones that can
   match a node of it (internal record plan-0656 R4) — every list of (TEMPLATE . MATCHER)
   records. See TEMPLATE-CANDIDATES. The technique, its prior art and its
   measurement: spec:doc-template-rules#rule-index (implements) “Rules are filed by what they can match”."
  (templates nil :type list)
  (by-mode   nil)
  (dispatch  nil))

(defun pattern-dispatch-keys (p)
  "The (kind . local-name) keys under which pattern P can match, or
   :GENERIC when its innermost step is not a plain name test — the
   pattern must then be tried against every node. A union answers with
   the keys of all its branches, or :GENERIC if any branch is."
  (etypecase p
    (pattern-union
     (let ((keys '()))
       (dolist (b (pattern-union-branches p) keys)
         (let ((k (pattern-dispatch-keys b)))
           (if (eq k :generic)
               (return :generic)
               (setf keys (union keys k :test #'equal)))))))
    ;; The subclasses (combination, context-item, variable, anchored)
    ;; have no step list to key on.
    ((or pattern-combination pattern-context-item pattern-variable pattern-anchored)
     :generic)
    (pattern
     (let* ((step (car (last (pattern-steps p))))
            (name (and step (getf step :name-symbol)))
            (axis (and step (getf step :axis))))
       (cond
         ((or (null step) (null name)) :generic)
         ((eq axis :lookup-membership) :generic)
         (t (let ((local (if (symbolp name) (symbol-name name) name)))
              (case axis
                (:attribute (list (cons :attribute local)))
                ((:child :descendant :descendant-or-self :self)
                 (list (cons :element local)))
                (t :generic)))))))))

(defun %child-step-node-kinds (step)
  "The node kinds a child- or descendant-axis STEP can select (the axis
   holds no attribute, namespace or document node — COMPILE-STEP's KIND-OK
   test): an element for a name test or `*', the kind a text(), comment()
   or processing-instruction() test names, else every child kind."
  (let ((raw (getf step :raw-test)))
    (cond ((or (eq raw '*) (getf step :name-symbol)) (list :element))
          ((and (consp raw) (eq (car raw) :kind-test)
                (member (second raw) '(:text :comment :processing-instruction)))
           (list (second raw)))
          (t (list :element :text :comment :processing-instruction)))))

(defun pattern-node-kinds (p)
  "The node kinds (NAV:NODE-TYPE's keywords) pattern P can match, or :ANY.
   A pattern's last step is tested against the node itself, so its axis
   and node test bound the kinds: `/' the document node, an attribute step
   attributes, a child step what %CHILD-STEP-NODE-KINDS says; a union the
   union of its branches'. Anything else — a predicate pattern, a variable,
   an anchored or structured pattern, a forward expression, a `//'
   connector, the self axis, a key()/id() membership — :ANY. Conservative
   only by being larger: a kind left out is a kind P cannot match."
  (cond
    ((typep p 'pattern-union)
     (let ((kinds '()))
       (dolist (b (pattern-union-branches p) kinds)
         (let ((k (pattern-node-kinds b)))
           (if (eq k :any) (return :any) (setf kinds (union kinds k)))))))
    ((or (not (eq (type-of p) 'pattern)) (pattern-forward-ir p)) :any)
    ((null (pattern-steps p)) (list :document))
    (t (let ((step (car (last (pattern-steps p)))))
         (cond ((getf step :connector) :any)
               ((eq (getf step :axis) :attribute) (list :attribute))
               ((eq (getf step :axis) :namespace) (list :namespace))
               ((member (getf step :axis) '(:child :descendant)) (%child-step-node-kinds step))
               (t :any))))))

(defun kind-settles-match-p (p)
  "Is P's match against a node of one of its PATTERN-NODE-KINDS settled by
   the kind alone? True of a relative one-step pattern with no predicate
   whose test admits every node its axis holds of that kind: text(),
   comment(), processing-instruction() with no target, node() or `*' on
   the child axis; node() or `*' on the attribute axis (`@*'). Such a
   pattern evaluates no XPath, so PATTERN-MATCHES-P's bindings around it
   change nothing: its answer is COMPILE-STEP's test of the node, true for
   every node of the kind."
  (and (eq (type-of p) 'pattern)
       (not (pattern-forward-ir p))
       (not (pattern-absolute-p p))
       (pattern-steps p)
       (null (cdr (pattern-steps p)))
       (let* ((step (first (pattern-steps p)))
              (raw (getf step :raw-test)))
         (and (not (getf step :connector))
              (null (getf step :predicates))
              (or (and (eq (getf step :axis) :child)
                       (or (eq raw '*) (eq raw :node)
                           (equal raw '(:kind-test :text))
                           (equal raw '(:kind-test :comment))
                           (equal raw '(:kind-test :processing-instruction))))
                  (and (eq (getf step :axis) :attribute)
                       (or (eq raw '*) (eq raw :node))))))))

(declaim (inline %dispatch-node-kinds))

(defun %dispatch-node-kinds ()
  "The node kinds the template dispatch files its generic rules under
   (internal record plan-0656 R4), in the order of the per-mode simple-vector
   BUILD-TEMPLATE-TABLE writes and TEMPLATE-CANDIDATES indexes."
  '(:document :element :attribute :text :comment :processing-instruction :namespace))

(defun %kind-candidate-records (generic kind)
  "The (TEMPLATE . MATCHER) records of the GENERIC templates (in their
   order) whose pattern can match a node of KIND: MATCHER T when the kind
   settles the match (KIND-SETTLES-MATCH-P), a function of the node when
   the pattern is a plain path under named parents (`breath-mark/text()',
   %NAME-PATH-MATCHER, internal record plan-0700 R2), else NIL (PATTERN-MATCHES-P
   decides)."
  (loop for tm in generic
        for p = (xslt-template-pattern tm)
        for kinds = (pattern-node-kinds p)
        when (or (eq kinds :any) (member kind kinds))
          collect (cons tm (or (and (listp kinds) (kind-settles-match-p p))
                               (%name-path-matcher p)))))

(defun %name-path-matcher (p)
  "A function of a node answering whether pattern P matches it, when P is a
   relative path of plain name tests — no predicate, no `//', no key()/id()
   or forward step, child steps above a last child or attribute step:
   `notehead-text', `tied/@dash-length', `a/c/d', and with a last step of
   text(), comment(), processing-instruction(), node() or `*' under named
   parents, `breath-mark/text()' — else NIL. The function
   runs the steps' own compiled tests (COMPILE-STEP's :TEST), the last
   against the node and each one before it against the next parent up:
   what MATCH-PATTERN-ON-NODE and WALK-UP-MATCHING do for such a pattern,
   without PATTERN-MATCHES-P's door. Nothing that door binds is read by a
   name test: its bindings (*MATCHING-ITEM*, the current output URI, the
   pattern's static context, the regex groups) serve XPath a predicate or a
   forward step evaluates, and a name test's namespace was resolved when
   the step was compiled (COMPILE-NODE-TEST). internal record plan-0700 R2: internal record plan-0695 F2 —
   15,956 of XT-Speedo musicxml-tests-003's 16,705 pattern asks a
   transform were branches of two such unions (`notehead-text |
   tied/@dash-length | …', XSLT 3.0 §6.5 having made each branch a rule of
   its own), each through the door."
  (when (and (eq (type-of p) 'pattern)
             (not (pattern-forward-ir p))
             (not (pattern-absolute-p p))
             (pattern-steps p))
    (let ((steps (reverse (pattern-steps p))))
      (when (and (every (lambda (step)
                          (and (null (getf step :connector))
                               (null (getf step :predicates))
                               (functionp (getf step :test))))
                        steps)
                 ;; the last step a name test, or one of the plain kind
                 ;; tests KIND-SETTLES-MATCH-P admits (`breath-mark/text()');
                 ;; every step above it a name test
                 (or (getf (first steps) :name-symbol)
                     (member (getf (first steps) :raw-test)
                             '(* :node (:kind-test :text) (:kind-test :comment)
                               (:kind-test :processing-instruction))
                             :test #'equal))
                 (every (lambda (step) (getf step :name-symbol)) (rest steps))
                 (member (getf (first steps) :axis) '(:child :attribute))
                 (every (lambda (step) (eq (getf step :axis) :child)) (rest steps)))
        (let ((last-test (getf (first steps) :test))
              (parent-tests (mapcar (lambda (step) (getf step :test)) (rest steps))))
          (declare (function last-test))
          (lambda (node)
            (and (nav:node-p node)
                 (funcall last-test node)
                 (loop for test of-type function in parent-tests
                       for n = (nav:parent-node node) then (nav:parent-node n)
                       always (and n (funcall test n))))))))))

(defun build-template-table (templates &optional enclosing-modes)
  "TEMPLATES' dispatch table. ENCLOSING-MODES are the mode keys of the
   stylesheet's enclosing modes, which `mode=\"#all\"' rules do not reach:
   spec:xslt-40#using-modes “Using Modes” — the token #all makes `the template rule
   … applicable to all modes other than enclosing modes' (2026-10-13,
   P4)."
  (let ((by-mode (make-hash-table :test 'eq))
        (dispatch (make-hash-table :test 'eq)))
    (dolist (tmpl templates)
      (push tmpl (gethash (xslt-template-mode tmpl) by-mode)))
    (maphash (lambda (k v) (setf (gethash k by-mode) (nreverse v)))
             by-mode)
    ;; `mode="#all"` — a rule in EVERY mode (XSLT 3.0 §6.6.1). It
    ;; cannot be expanded where the other modes are (COMPILE-TEMPLATE
    ;; sees one element; the set of modes is a whole-stylesheet fact),
    ;; so it is expanded HERE, the one place with every template in
    ;; hand. Merged by DOCUMENT-ORDER rather than appended, because
    ;; declaration order is a tiebreak TEMPLATE-BETTER-P actually
    ;; uses; the :ALL bucket is kept as well, so a mode with no rules
    ;; of its own still finds them (see TEMPLATE-CANDIDATES).
    (let ((all (gethash :all by-mode)))
      (when all
        (maphash
         (lambda (mode tmpls)
           (unless (or (eq mode :all) (member mode enclosing-modes))
             (setf (gethash mode by-mode)
                   (stable-sort (append tmpls (copy-list all))
                                #'< :key #'xslt-template-document-order))))
         by-mode)))
    ;; The dispatch index. A template whose pattern's last step is a
    ;; NAME test can only match a node of that name, so it is filed
    ;; under (kind . local); everything else is tried for every node.
    ;; Before this every node was matched against every template of
    ;; the mode — a 50-template stylesheet (XT-Speedo musicxml to20)
    ;; ran 50 pattern matches per node, 23% of its profile
    ;; (2026-08-18); the file header had recorded the index as the
    ;; obvious next step since M1.
    (maphash
     (lambda (mode tmpls)
       (let ((by-name (make-hash-table :test 'equal))
             (generic '()))
         (dolist (tmpl tmpls)
           (let ((keys (pattern-dispatch-keys (xslt-template-pattern tmpl))))
             (if (eq keys :generic)
                 (push tmpl generic)
                 (dolist (k keys) (push tmpl (gethash k by-name))))))
         ;; Every list holds (TEMPLATE . MATCHER) records (TEMPLATE-CANDIDATES);
         ;; a named rule's MATCHER is its plain name path's own tests where
         ;; it is one (%NAME-PATH-MATCHER, internal record plan-0700 R2), else NIL.
         (maphash (lambda (k v)
                    (setf (gethash k by-name)
                          (mapcar (lambda (tm)
                                    (cons tm (%name-path-matcher (xslt-template-pattern tm))))
                                  (nreverse v))))
                  by-name)
         (setf generic (nreverse generic))
         ;; …and the generic rules by NODE KIND (internal record plan-0656 R4): a rule
         ;; tried for every node was tried for nodes its pattern cannot
         ;; match — text() at every element of XT-Speedo xsltmark-dbonerow,
         ;; six generic rules at every node of the musicxml timepart and
         ;; parttime cases, about 1,250 instructions a try — so each kind
         ;; gets the rules that can match it (PATTERN-NODE-KINDS), with the
         ;; match settled by the kind where it is (KIND-SETTLES-MATCH-P).
         ;; A simple-vector indexed as %DISPATCH-NODE-KINDS lists them,
         ;; never an alist: a kind with no rules filed as (:namespace)
         ;; reads as a keyword-headed IR node to the xslt30-ir-shape
         ;; walker (i381).
         (setf (gethash mode dispatch)
               (list by-name
                     (mapcar (lambda (tm) (cons tm nil)) generic)
                     (map 'simple-vector
                          (lambda (kind) (%kind-candidate-records generic kind))
                          (%dispatch-node-kinds))
                     ;; …and a named node's records by its name SYMBOL
                     ;; (%NAMED-CANDIDATES, internal record plan-0685 R8): 64 entries for
                     ;; elements, 64 for attributes
                     (make-array 128 :initial-element nil)))))
     by-mode)
    (make-template-table :templates templates :by-mode by-mode :dispatch dispatch)))

(defun %named-candidates (entry node kind generic)
  "The (TEMPLATE . MATCHER) records of the dispatch ENTRY for NODE, an
   element or attribute (KIND): those filed under its (kind . local-name),
   then GENERIC, its kind's generic ones.

   Read from the entry's FRONT by the node's name SYMBOL (internal record plan-0685 R8):
   one of 64 entries for each kind, chosen by the symbol's hash, holds
   #(SYMBOL RECORDS) for the last name that chose it. Asked at every
   template dispatch, the index's own road — an EQUAL hash of a fresh
   (kind . local-name) cons, its string hashed, and an APPEND of the two
   lists — was about 580 instructions a dispatch, 16.6% of XT-Speedo
   xsltmark-dbonerow's transform (0.972x A/B, identity 0.979x). The
   records depend only on the name and the kind, and an entry is a fresh
   vector replaced whole, so a reader on another thread sees an old entry
   or a new one, either of them an answer. A node with no name symbol
   takes the index's road."
  (let ((symbol (nav:node-name-symbol node)))
    (flet ((indexed ()
             (let ((named (gethash (cons kind (nav:local-name node)) (car entry))))
               (if named (append named generic) generic))))
      (if (null symbol)
          (indexed)
          (let* ((front (the simple-vector (cadddr entry)))
                 (slot (+ (if (eq kind :element) 0 64) (logand (sxhash symbol) 63)))
                 (e (svref front slot)))
            (if (and e (eq (svref e 0) symbol))
                (svref e 1)
                (let ((records (indexed)))
                  (setf (svref front slot) (vector symbol records))
                  records)))))))

(defun template-candidates (table node mode)
  "The templates of MODE whose pattern could match NODE, as (TEMPLATE .
   MATCHER) records in dispatch order: those filed under NODE's (kind .
   local-name), then the generic ones — for a node of a kind the index
   knows, only those whose pattern can match that kind (PATTERN-NODE-KINDS,
   internal record plan-0656 R4). MATCHER is T when the kind settles the match, a function
   of the node for a named rule whose pattern is a plain name path
   (%NAME-PATH-MATCHER, internal record plan-0700 R2), NIL when
   PATTERN-MATCHES-P decides. Every template not returned cannot match NODE."
  (let ((entry (or (gethash mode (template-table-dispatch table))
                   ;; No rules of this mode's own: `mode="#all"` rules
                   ;; still apply to it.
                   (gethash :all (template-table-dispatch table)))))
    (if (null entry)
        (mapcar (lambda (tm) (cons tm nil)) (gethash mode (template-table-by-mode table)))
        ;; An ATOMIC item (xsl:apply-templates may select values in
        ;; 3.0) has no name; only the generic patterns — `.` with a
        ;; predicate, say — can match it.
        (let* ((kind (and (nav:node-p node) (nav:node-type node)))
               (index (and kind (position kind (%dispatch-node-kinds) :test #'eq)))
               (generic (if index (svref (caddr entry) index) (cadr entry))))
          (if (member kind '(:element :attribute))
              (%named-candidates entry node kind generic)
              generic)))))

(defun pattern-source-of (p)
  "The pattern text a template was written with, for a report — a
   union carries it on the union, every other kind on the base struct."
  (typecase p
    (pattern-union (pattern-union-source p))
    (pattern (pattern-source p))
    (t p)))

(defvar *xsl-warning-sink* nil
  "When non-NIL (an adjustable vector), the processor's WARNINGS are
   collected here, one string each in emission order, instead of being
   written to *error-output* — the warning twin of *XSL-MESSAGE-SINK*.
   XSLT 3.0 §6.6.1 leaves them to us: `The form and destination of such
   warnings is implementation-defined.' The XSLT30TS catalog's
   <assert-warning> asks only that one was output. Here, not beside the
   message sink, because the first emitter (SELECT-TEMPLATE) loads first.")

(defun xslt-warning (format-control &rest args)
  "Output a processor warning: into *XSL-WARNING-SINK* when one is bound,
   to *ERROR-OUTPUT* otherwise."
  (let ((text (apply #'format nil format-control args)))
    (if *xsl-warning-sink*
        (vector-push-extend text *xsl-warning-sink*)
        (format *error-output* "~&Warning: ~A~%" text))
    nil))

(defun select-template (table node &key (mode :default) env on-multiple-match
                                         warn-on-multiple-match)
  "Return the best-matching XSLT-TEMPLATE for NODE in MODE, or NIL.

   ENV is the surrounding XPath environment (variables in scope at
   the dispatch site) used by `match=` predicates per XSLT 3.0 §5.5.3.
   Callers from instruction execution should pass
   (xpath-env-from-context ctx); legacy callers may omit it, in
   which case predicates with `$var` references won't resolve. ENV may be
   a function of no arguments that makes it, called only if a candidate's
   pattern reads it (TEMPLATE-MATCHES, internal record plan-0702 R1).

   ON-MULTIPLE-MATCH is the mode's xsl:mode policy (:use-last or
   :fail). XSLT 3.0 §6.4, verbatim: \"If this leaves more than one
   matching template rule, ... the on-multiple-match attribute of the
   xsl:mode declaration ... If the value is fail, a dynamic error is
   raised [ERR XTDE0540]\" — two candidates tied on import precedence
   AND priority after every earlier rule. Until 2026-09-05 the policy
   was parsed and never consulted (XSLT30TS match-082b/082c/260)."
  (let ((candidates (template-matches table node mode env)))
    ;; One match is the winner, and no two are in conflict: the ranking
    ;; and the policy below have nothing to decide (internal record plan-0656 R4 — a copy,
    ;; a sort and a dedupe at every node of a built-in-rule walk).
    (when (and candidates (null (cdr candidates)))
      (return-from select-template (first candidates)))
    (when candidates
      (let* ((ranked (stable-sort (copy-list candidates) #'template-better-p))
             ;; The branches of ONE union template are several rules for
             ;; next-match's purposes (EXPAND-UNION-TEMPLATE) but not
             ;; several rules in conflict with each other: `para[foo] |
             ;; para[text()]` matching a para both ways is one rule
             ;; firing (mode-1516/1517). Branch copies share the BODY.
             (distinct (remove-duplicates ranked :key #'xslt-template-body
                                          :test #'eq :from-end t)))
        (when (and (or (eq on-multiple-match :fail) warn-on-multiple-match)
                   (cdr distinct)
                   (= (xslt-template-import-precedence (first distinct))
                      (xslt-template-import-precedence (second distinct)))
                   (= (xslt-template-priority (first distinct))
                      (xslt-template-priority (second distinct))))
          (if (eq on-multiple-match :fail)
              (xslt-error
                "XTDE0540 — more than one template rule matches in a mode ~
                 declared on-multiple-match=\"fail\": ~S and ~S"
                (pattern-source-of (xslt-template-pattern (first distinct)))
                (pattern-source-of (xslt-template-pattern (second distinct))))
              ;; warning-on-multiple-match="yes" (XSLT 3.0 §6.6.1): `Requests
              ;; the processor to output a warning message in the case where
              ;; an xsl:apply-templates instruction selects an item that
              ;; matches multiple template rules having the same import
              ;; precedence and priority.' The last one is used.
              (xslt-warning
                "more than one template rule matches in mode ~A, with the same ~
                 import precedence and priority: ~S and ~S; the last is used"
                mode
                (pattern-source-of (xslt-template-pattern (first distinct)))
                (pattern-source-of (xslt-template-pattern (second distinct))))))
        (first ranked)))))

(defun template-matches (table node mode &optional env)
  "The templates of MODE whose pattern matches NODE, in dispatch order: a
   candidate's MATCHER (TEMPLATE-CANDIDATES) answers when it is T or a
   function of the node (a plain name path's, %NAME-PATH-MATCHER), else
   PATTERN-MATCHES-P.

   ENV is the XPath environment PATTERN-MATCHES-P reads, or a FUNCTION of no
   arguments that makes it, called at the first candidate that goes to
   PATTERN-MATCHES-P and not at all when every candidate's matcher answers
   (internal record plan-0702 R1): a template dispatch (APPLY-TEMPLATE-TO-NODE) passes
   XPATH-ENV-FROM-CONTEXT so, and xsltmark-dbonerow built it at each of
   239,981 dispatches for the 10,000 asks of `row[id='0432']'. Nothing
   between the dispatch's start and that ask changes the transform
   context's variables or its node, the environment's only inputs, so the
   value is the same."
  (loop for (tmpl . matcher) in (template-candidates table node mode)
        when (cond ((eq matcher t) t)
                   (matcher (funcall (the function matcher) node))
                   (t (when (functionp env)
                        (setf env (funcall (the function env))))
                      (pattern-matches-p (xslt-template-pattern tmpl) node env)))
          collect tmpl))

(defun template-better-p (a b)
  (cond
    ((> (xslt-template-import-precedence a)
        (xslt-template-import-precedence b)) t)
    ((< (xslt-template-import-precedence a)
        (xslt-template-import-precedence b)) nil)
    ((> (xslt-template-priority a) (xslt-template-priority b)) t)
    ((< (xslt-template-priority a) (xslt-template-priority b)) nil)
    ((> (xslt-template-document-order a)
        (xslt-template-document-order b)) t)
    (t nil)))

;;; ===================================================================
;;; xsl:apply-imports / xsl:next-match support
;;; ===================================================================
;;;
;;; XSLT 2.0 §6 specifies two instructions that re-resolve template
;;; selection with the currently-executing template treated as
;;; "already considered":
;;;
;;;   xsl:apply-imports — consider only templates of STRICTLY LOWER
;;;     import-precedence than the current one. Used to layer overrides:
;;;     a top-level stylesheet template can delegate to the imported
;;;     stylesheet's version via apply-imports. (XSLT 1.0 carried this
;;;     forward unchanged.)
;;;
;;;   xsl:next-match — consider the next-best template in the FULL
;;;     ranking (precedence-then-priority-then-doc-order), regardless
;;;     of import-precedence boundary. Lets a higher-priority template
;;;     delegate to the lower-priority one. (XSLT 2.0 addition.)
;;;
;;; Both fall back to the built-in template rules if no template
;;; remains after the filter (spec §6.7 — same behaviour as
;;; apply-templates when no user template matches).

(defun select-next-match (table node mode after-tmpl env)
  "Return the best template that matches NODE in MODE and ranks
   STRICTLY LOWER than AFTER-TMPL by template-better-p. NIL if no
   such template exists (caller falls back to built-in)."
  (let ((candidates
          (remove-if (lambda (cand)
                       (or (eq cand after-tmpl)
                           (template-better-or-equal-p cand after-tmpl)))
                     (template-matches table node mode env))))
    (when candidates
      (first (stable-sort (copy-list candidates) #'template-better-p)))))

(defun import-precedence-floor (precedence)
  "The floor of the interval PRECEDENCE's module owns: every module it
   imports, directly or not, lies strictly between the two. Computed,
   not recorded — %ALLOCATE-IMPORT-PRECEDENCE halves intervals, so an
   import's precedence p is the midpoint of an interval of width
   2/denominator(p), and its floor is p - 1/denominator(p); the
   principal (an integer) owns (p - 1, p)."
  (if (integerp precedence)
      (1- precedence)
      (- precedence (/ 1 (denominator precedence)))))

(defun select-apply-imports (table node mode after-tmpl env)
  "Return the best template that matches NODE in MODE among those
   IMPORTED INTO THE MODULE of AFTER-TMPL — XSLT 3.0 §6.7: xsl:apply-
   imports \"considers only those template rules that were imported
   (directly or indirectly) into the stylesheet module containing the
   current template rule\" — i.e. precedence strictly inside that
   module's interval (IMPORT-PRECEDENCE-FLOOR). NIL if none remain
   (caller falls back to built-in). \"Strictly lower precedence\" alone
   was this test while sibling imports shared one precedence; once they
   were ordered, a rule in the LATER import reached the earlier one's
   (apply-imports-001)."
  (let* ((threshold (xslt-template-import-precedence after-tmpl))
         (floor (import-precedence-floor threshold)))
    (let ((candidates
            (remove-if-not
              (lambda (cand)
                (< floor (xslt-template-import-precedence cand) threshold))
              (template-matches table node mode env))))
      (when candidates
        (first (stable-sort (copy-list candidates) #'template-better-p))))))

(defun template-better-or-equal-p (a b)
  "T iff A is not STRICTLY worse than B — i.e. A ranks at least as
   high as B under (precedence, priority, doc-order). Used by
   select-next-match to filter out candidates that aren't strictly
   below the current template."
  (not (template-better-p b a)))
