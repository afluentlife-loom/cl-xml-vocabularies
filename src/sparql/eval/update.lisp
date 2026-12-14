;;;; update.lisp — every SPARQL Update operation in one place.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Why this file exists
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; SPARQL 1.1 Update defines twelve operations (§3.1, §3.2) that
;;;; mutate the dataset state. They share a small amount of structure:
;;;; each operation reads from zero or more graphs, writes to zero or
;;;; more graphs, with a specific write semantics and a specific
;;;; missing-source-error policy. Pre-v0.18.24 they lived as twelve
;;;; sibling defuns in eval/eval.lisp with a top-level dispatcher
;;;; calling each by name.
;;;;
;;;; Consolidating into one file with the decision table at the top
;;;; makes "what does each op do to graphs" visible in one window,
;;;; same as the equality.lisp / ebv.lisp pattern at the value level.
;;;; When a new op lands (RDF 1.2 may add some), it's a row addition.
;;;; When a spec semantics shifts (SILENT propagation, error class,
;;;; atomic ordering), the audit is one screen.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; The decision table
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; Op             | Read source     | Write target  | Write mode      | Missing-src
;;;; ---------------|-----------------|---------------|-----------------|------------
;;;; CLEAR target   | —               | target        | wipe            | no
;;;; DROP target    | —               | target        | wipe + remove   | no
;;;; CREATE iri     | —               | iri           | new-empty       | reverse*
;;;; COPY src→dst   | src             | dst           | wipe-then-copy  | yes
;;;; MOVE src→dst   | src             | dst, drop src | wipe-then-copy  | yes
;;;; ADD src→dst    | src             | dst           | merge           | yes
;;;; LOAD iri→g     | external IRI    | g (or default)| merge           | yes
;;;; INSERT DATA    | template (ground)| per-template | merge           | no
;;;; DELETE DATA    | template (ground)| per-template | cond-remove     | no
;;;; INSERT/DELETE/ | WHERE solutions | per-template  | mode-per-op     | no
;;;;   DELETE-INSERT|                 |               |                 |
;;;; DELETE WHERE   | pattern         | per-pattern   | cond-remove     | no
;;;; WITH iri inner | (rebinds default) — inner op semantics             |
;;;; ;-sequence     | left-to-right; each op sees cumulative state       |
;;;;
;;;; * CREATE's missing-source-error is reversed: the error case is the
;;;;   target ALREADY EXISTING, not it being missing.
;;;;
;;;; All "missing-src error" cases are swallowed under SILENT. CREATE's
;;;; reverse case is also swallowed under SILENT.
;;;;
;;;; Targets:
;;;;   :default        — the dataset's default graph
;;;;   :named          — every named graph (CLEAR/DROP only)
;;;;   :all            — default + every named graph (CLEAR/DROP only)
;;;;   iri-string      — a specific named graph
;;;;
;;;; Write modes:
;;;;   wipe            — empty the graph; keep the named-graph slot
;;;;   wipe + remove   — empty AND remove from dataset's named-graph list
;;;;                     (named graphs only; default-graph can't be removed)
;;;;   new-empty       — create an empty named graph at the IRI
;;;;   wipe-then-copy  — wipe the target, then copy every source triple
;;;;   merge           — add source triples not already in target
;;;;   cond-remove     — remove target triples that appear in the
;;;;                     instantiated template (no-op when absent)
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Atomicity
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; Per §3.1.3 the DELETE/INSERT/MODIFY ops materialise the delete
;;;; and insert sets against the PRE-modification state before
;;;; applying either. So template instantiation happens first, then
;;;; deletes, then inserts. Two-step apply is required because
;;;; otherwise a row that an INSERT introduces could match a later
;;;; iteration of the WHERE matcher in a single-pass implementation.
;;;; (We materialise solutions up-front, so the issue is moot in our
;;;; implementation, but the order is still observable for
;;;; same-triple delete-then-insert.)

(in-package #:cl-xml-vocabularies/sparql)

;;; ===================================================================
;;; Top-level dispatcher
;;; ===================================================================

(defun dispatch-update (form ds)
  "SPARQL Update dispatcher. FORM is one of:
     (:clear target [:silent T])
     (:drop  target [:silent T])
     (:create iri  [:silent T])
     (:copy src dst [:silent T])
     (:move src dst [:silent T])
     (:add  src dst [:silent T])
     (:load-update :iri iri :into-graph iri-or-nil :silent silent)
     (:insert-data :triples template)
     (:delete-data :triples template)
     (:modify :delete d-template :insert i-template :using using :where pattern)
     (:delete-where :where pattern)
     (:with iri inner-op)
     (:update-sequence :ops (op1 op2 …))

   Returns DS. Mutates DS in place (each op may add/remove triples
   or remove named graphs).

   The dispatcher's cond arms ARE the decision table — when adding
   a new op, the table row at the top of this file and the cond arm
   here are one paired edit."
  (case (car form)
    ;; --- Graph-management (no source) -------------------------------
    (:clear           (op-clear-or-drop form ds :mode :clear))
    (:drop            (op-clear-or-drop form ds :mode :drop))
    (:create          (op-create form ds))

    ;; --- Graph-management (source → target) ------------------------
    (:copy            (op-graph-copy-move-add form ds :mode :copy))
    (:move            (op-graph-copy-move-add form ds :mode :move))
    (:add             (op-graph-copy-move-add form ds :mode :add))
    (:load-update     (op-load form ds))

    ;; --- Ground-triple mutation (template, no WHERE) ---------------
    (:insert-data     (op-insert-or-delete-data form ds :mode :insert))
    (:delete-data     (op-insert-or-delete-data form ds :mode :delete))

    ;; --- WHERE-driven mutation -------------------------------------
    (:modify          (op-modify form ds))
    (:delete-where    (op-delete-where form ds))

    ;; --- Scoping / sequencing --------------------------------------
    (:with            (op-with form ds))
    (:update-sequence (op-update-sequence form ds))

    (t (error 'sparql-internal-error
              :message (format nil "unsupported update form: ~S"
                               (car form))))))

;;; ===================================================================
;;; Shared primitives
;;; ===================================================================

(defun wipe-graph (g)
  "Empty G in place. Used by CLEAR and the wipe-then-copy mode of
   COPY / MOVE. The graph itself remains — distinct from
   remove-named-graph which removes the dataset slot."
  (let ((triples (copy-list (rdf:graph-triples g))))
    (dolist (tr triples)
      (rdf:graph-remove g tr))))

(defun resolve-graph-target (ds target &key create-if-missing)
  "TARGET is :default or an iri-string. Returns the graph, or NIL
   if the named graph doesn't exist and CREATE-IF-MISSING is NIL.
   With CREATE-IF-MISSING T, creates an empty named graph."
  (cond
    ((eq target :default) (rdf:dataset-default-graph ds))
    ((stringp target)
     (or (rdf:dataset-named-graph ds target)
         (and create-if-missing
              (let ((g (rdf:make-graph)))
                (rdf:dataset-add-named-graph ds target g)
                g))))
    (t (error 'sparql-internal-error
              :message (format nil "unknown graph target: ~S" target)))))

(defun remove-named-graph (ds iri)
  "Remove the named-graph slot at IRI from DS. No-op if absent."
  (setf (rdf:dataset-named-graphs ds)
        (remove iri (rdf:dataset-named-graphs ds)
                :key #'car :test #'string=)))

(defun missing-named-source-p (ds src)
  "True iff SRC is a named-graph IRI and that graph isn't in DS.
   :default never counts as missing — the default graph is always
   conceptually present (possibly empty)."
  (and (stringp src)
       (null (rdf:dataset-named-graph ds src))))

(defun signal-or-swallow (silent fmt &rest args)
  "If SILENT, return NIL (the swallow path). Otherwise signal
   sparql-runtime-error with the formatted message. Used by COPY /
   MOVE / ADD / LOAD / CREATE for the missing-source / already-
   exists cases."
  (cond
    (silent nil)
    (t (error 'sparql-runtime-error
              :message (apply #'format nil fmt args)))))

(defun copy-triples-into (src-graph dst-graph &key dedup-against-dst)
  "Copy every triple from SRC-GRAPH into DST-GRAPH. When
   DEDUP-AGAINST-DST is T (ADD's merge mode), skip triples already
   present in DST-GRAPH. NIL skips the check (COPY/MOVE wipe DST
   first, so dedup is unnecessary)."
  (rdf:do-triples (tr src-graph)
    (let ((s (rdf:triple-subject tr))
          (p (rdf:triple-predicate tr))
          (o (rdf:triple-object tr)))
      (when (or (not dedup-against-dst)
                (not (rdf:graph-contains-p dst-graph s p o)))
        (rdf:graph-add-triple dst-graph s p o)))))

;;; ===================================================================
;;; CLEAR / DROP
;;; ===================================================================

(defun op-clear-or-drop (form ds &key mode)
  "CLEAR target / DROP target. MODE ∈ {:clear :drop} — same logic
   for the default/named/all ranges and named-iri targets, differing
   only in whether the named-graph SLOT is also removed (DROP) or
   just emptied (CLEAR). The default graph can't be removed, only
   emptied — DROP DEFAULT degenerates to CLEAR DEFAULT."
  (let ((target (second form)))
    (flet ((on-graph (g) (when g (wipe-graph g))))
      (cond
        ((eq target :default)
         (on-graph (rdf:dataset-default-graph ds)))
        ((eq target :named)
         (dolist (entry (rdf:dataset-named-graphs ds))
           (on-graph (cdr entry)))
         (when (eq mode :drop)
           (setf (rdf:dataset-named-graphs ds) nil)))
        ((eq target :all)
         (on-graph (rdf:dataset-default-graph ds))
         (dolist (entry (rdf:dataset-named-graphs ds))
           (on-graph (cdr entry)))
         (when (eq mode :drop)
           (setf (rdf:dataset-named-graphs ds) nil)))
        ((stringp target)
         (let ((g (rdf:dataset-named-graph ds target)))
           (cond
             ((null g) nil)  ; absent target — silent no-op
             (t (on-graph g)
                (when (eq mode :drop)
                  (remove-named-graph ds target))))))
        (t (error 'sparql-internal-error
                  :message (format nil "unknown ~A target: ~S"
                                   mode target))))
      ds)))

;;; ===================================================================
;;; CREATE
;;; ===================================================================

(defun op-create (form ds)
  "CREATE [SILENT] GRAPH iri — add an empty named graph. §3.1.2 says
   creating an existing graph is an error unless SILENT, in which
   case the existing graph is left untouched."
  (let ((iri (second form))
        (silent (getf (cddr form) :silent)))
    (cond
      ((rdf:dataset-named-graph ds iri)
       (signal-or-swallow silent
                          "CREATE: graph ~A already exists" iri))
      (t (rdf:dataset-add-named-graph ds iri (rdf:make-graph))))
    ds))

;;; ===================================================================
;;; COPY / MOVE / ADD
;;; ===================================================================

(defun op-graph-copy-move-add (form ds &key mode)
  "Three graph-to-graph ops sharing the same shape, §3.2.3 COPY, §3.2.4
   MOVE and §3.2.5 ADD:
     :copy — wipe dst, copy src → dst
     :move — wipe dst, copy src → dst, then drop src (named only)
     :add  — merge src into dst (no wipe)
   All three: missing source is an error swallowed under SILENT,
   same-source-as-dest is a no-op."
  (let* ((src (second form))
         (dst (third form))
         (silent (getf (cdddr form) :silent)))
    (cond
      ((missing-named-source-p ds src)
       (signal-or-swallow silent
                          "~A: source graph ~A does not exist"
                          mode src))
      (t
       (let ((src-graph (resolve-graph-target ds src))
             (dst-graph (resolve-graph-target ds dst
                                              :create-if-missing t)))
         (when (and src-graph dst-graph (not (eq src-graph dst-graph)))
           (when (member mode '(:copy :move))
             (wipe-graph dst-graph))
           (copy-triples-into src-graph dst-graph
                              :dedup-against-dst (eq mode :add))
           (when (eq mode :move)
             ;; MOVE removes the source named-graph slot from the
             ;; dataset; for :default, wiping the graph IS removal-
             ;; equivalent since the default slot can't be removed.
             (cond
               ((stringp src) (remove-named-graph ds src))
               (t (wipe-graph src-graph))))))))
    ds))

;;; ===================================================================
;;; LOAD
;;; ===================================================================

(defun op-load (form ds)
  "LOAD [SILENT] <iri> [INTO GRAPH <iri>] — fetch the document at
   IRI, parse via the RDF reader appropriate for its extension, and
   add the triples to the target (the named graph at INTO-GRAPH if
   given, else the default graph). SILENT swallows fetch / parse
   errors per §3.1.4.

   Recognised schemes: file: (direct local), absolute pathnames.
   http(s) and unknown schemes error (swallowed under SILENT). The
   DAWG SILENT tests deliberately use unrecognised schemes to
   verify the swallow path."
  (let* ((args (rest form))
         (iri (getf args :iri))
         (into-graph (getf args :into-graph))
         (silent (getf args :silent)))
    (handler-case
        (let* ((triples (load-iri-as-triples iri))
               (target (cond
                         (into-graph
                          (resolve-graph-target ds into-graph
                                                :create-if-missing t))
                         (t (rdf:dataset-default-graph ds)))))
          (dolist (tr triples)
            (rdf:graph-add-triple target
                                  (rdf:triple-subject tr)
                                  (rdf:triple-predicate tr)
                                  (rdf:triple-object tr)))
          ds)
      (error (c)
        (cond
          (silent ds)
          (t (error 'sparql-runtime-error
                    :message (format nil "LOAD ~A failed: ~A" iri c))))))))

;;; ===================================================================
;;; INSERT DATA / DELETE DATA
;;; ===================================================================

(defun op-insert-or-delete-data (form ds &key mode)
  "INSERT DATA / DELETE DATA: ground-triple template, no WHERE.
   Template items can be plain triple-patterns (target the default
   graph) or `(:graph-template iri triples)` containers (target the
   named graph at iri). DELETE DATA on absent triples is a no-op
   (no error).

   The template is grounded first (internal record of 2026-12-07): each blank node the parser
   wrote as a placeholder variable (`[]', `_:b', a reified triple's or an
   annotation's reifier) is one fresh blank node for the whole operation,
   and a triple term with one inside it the RDF:TRIPLE it then is
   (INSTANTIATE-TEMPLATE-TRIPLE). Before, the placeholder variable itself
   went into the graph."
  (let* ((triples (getf (rest form) :triples))
         (sol nil))
    (dolist (item triples)
      (dolist (pat (if (graph-template-form-p item) (third item) (list item)))
        (dolist (name (template-bnode-var-names pat))
          (unless (solution-bound-p sol name)
            (setf sol (solution-bind sol name (rdf:new-blank-node)))))))
    (flet ((ground (tr) (or (instantiate-template-triple tr sol nil) tr)))
      (multiple-value-bind (default-trs named-trs)
          (classify-template-triples triples)
        (let ((default-g (rdf:dataset-default-graph ds)))
          (dolist (tr default-trs)
            (apply-data-triple (ground tr) default-g mode)))
        (dolist (cell named-trs)
          (let* ((iri (car cell)) (tr (ground (cdr cell)))
                 (g (cond
                      ((eq mode :insert)
                       (resolve-graph-target ds iri :create-if-missing t))
                      (t (rdf:dataset-named-graph ds iri)))))
            (when g (apply-data-triple tr g mode))))
        ds))))

(defun apply-data-triple (tr g mode)
  "Apply a single ground triple to G per MODE (:insert / :delete).
   Insert is dedup'd (no-op if present); delete is conditional
   (no-op if absent)."
  (let ((s (first tr)) (p (second tr)) (o (third tr)))
    (case mode
      (:insert (unless (rdf:graph-contains-p g s p o)
                 (rdf:graph-add-triple g s p o)))
      (:delete (when (rdf:graph-contains-p g s p o)
                 (rdf:graph-remove g (rdf:make-triple :subject s
                                                      :predicate p
                                                      :object o)))))))

;;; ===================================================================
;;; DELETE / INSERT / MODIFY  (WHERE-driven)
;;; ===================================================================

(defun op-modify (form ds)
  "DELETE { d-template } INSERT { i-template }
   USING <iri>* USING NAMED <iri>* WHERE { pattern }.
   Per §3.1.3 @where-drives-both: WHERE solutions drive both templates. The spec
   evaluates DELETE then INSERT atomically against the pre-
   modification state — we materialise the delete and insert sets
   first against the pre-state, then apply, to match that.

   Template items can be plain triple-patterns (target the default
   graph) or `(:graph-template iri triples)` containers (target the
   named graph at iri)."
  (let* ((args (rest form))
         (delete-template (getf args :delete))
         (insert-template (getf args :insert))
         (using (getf args :using))
         (pattern (getf args :where))
         (where-ds (if using (build-using-dataset ds using) ds))
         (solutions
           (let ((*current-graph* (rdf:dataset-default-graph where-ds)))
             (eval-group-pattern pattern where-ds (list nil))))
         (to-delete nil)
         (to-insert nil))
    (labels ((target-graph (iri create-if-missing)
               ;; §3.1.3 @insert-creates-graph: INSERT creates the named graph if absent;
               ;; DELETE leaves it absent (deleting from a missing
               ;; graph is a no-op). CREATE-IF-MISSING differentiates.
               (cond
                 ((null iri) (rdf:dataset-default-graph ds))
                 (create-if-missing
                  (resolve-graph-target ds iri :create-if-missing t))
                 (t (rdf:dataset-named-graph ds iri))))
             (collect-from-template (template sol* into create-if-missing)
               (dolist (item template)
                 (cond
                   ((graph-template-form-p item)
                    (let* ((iri (let ((g (second item)))
                                  ;; GRAPH ?g: the solution's graph name,
                                  ;; and no target when it binds none
                                  ;; (internal record of 2026-12-07)
                                  (if (variable-form-p g)
                                      (let ((v (resolve-pattern-slot g sol*)))
                                        (if (stringp v) v :unbound))
                                      g)))
                           (target (and (not (eq iri :unbound))
                                        (target-graph iri create-if-missing)))
                           (inner-pats (third item)))
                      (when target
                        (dolist (pat inner-pats)
                          (let ((tr (instantiate-template-triple pat sol* nil)))
                            (when tr (funcall into (cons target tr))))))))
                   (t
                    (let ((tr (instantiate-template-triple item sol* nil)))
                      (when tr
                        (funcall into (cons (rdf:dataset-default-graph ds)
                                            tr)))))))))
      (dolist (sol solutions)
        (when delete-template
          (collect-from-template delete-template sol
                                  (lambda (e) (push e to-delete))
                                  nil))                          ; delete: don't create
        (when insert-template
          (let ((sol* sol))
            ;; Template-bnode handling: one fresh bnode per template-
            ;; bnode per solution. Bind once across the whole insert
            ;; template so the same template-bnode in multiple graphs
            ;; resolves to the same fresh bnode.
            (dolist (item insert-template)
              (let ((pats (if (graph-template-form-p item)
                              (third item) (list item))))
                (dolist (pat pats)
                  ;; inside a triple-term pattern too (internal record of 2026-12-07)
                  (dolist (name (template-bnode-var-names pat))
                    (unless (solution-bound-p sol* name)
                      (setf sol* (solution-bind sol* name (rdf:new-blank-node))))))))
            (collect-from-template insert-template sol*
                                    (lambda (e) (push e to-insert))
                                    t)))))                       ; insert: create-if-missing
    ;; Apply DELETEs first (per §3.1.3 @delete-before-insert) then INSERTs.
    (dolist (entry to-delete)
      (apply-data-triple (cdr entry) (car entry) :delete))
    (dolist (entry to-insert)
      (apply-data-triple (cdr entry) (car entry) :insert))
    ds))

(defun op-delete-where (form ds)
  "DELETE WHERE { pattern } — the pattern doubles as both the
   matcher and the delete template. Equivalent to
   `DELETE { pattern } WHERE { pattern }`. GRAPH clauses in the
   pattern target the named graph for deletion."
  (let* ((pattern (getf (rest form) :where))
         (template (extract-delete-template pattern))
         (solutions (eval-group-pattern pattern ds (list nil))))
    (labels ((target-graph (iri)
               (cond
                 ((null iri) (rdf:dataset-default-graph ds))
                 (t (rdf:dataset-named-graph ds iri)))))
      (dolist (sol solutions)
        (dolist (item template)
          (cond
            ((graph-template-form-p item)
             (let ((g (target-graph (second item))))
               (when g
                 (dolist (pat (third item))
                   (let ((tr (instantiate-template-triple pat sol nil)))
                     (when tr (apply-data-triple tr g :delete)))))))
            (t
             (let ((tr (instantiate-template-triple item sol nil)))
               (when tr
                 (apply-data-triple tr
                                    (rdf:dataset-default-graph ds)
                                    :delete))))))))
    ds))

;;; ===================================================================
;;; WITH  (scoping)
;;; ===================================================================

(defun op-with (form ds)
  "WITH iri <update> — evaluate the inner update with the named
   graph at IRI as the active default. Per §3.1.2 WITH doesn't
   change the dataset's default-graph slot permanently; it
   substitutes the inner op's view of 'default'. We swap the slot
   temporarily and restore via unwind-protect."
  (let* ((iri (second form))
         (inner-op (third form))
         (named (resolve-graph-target ds iri :create-if-missing t))
         (saved-default (rdf:dataset-default-graph ds)))
    (unwind-protect
         (progn
           (setf (rdf:dataset-default-graph ds) named)
           (dispatch-update inner-op ds))
      (setf (rdf:dataset-default-graph ds) saved-default))
    ds))

;;; ===================================================================
;;; ; — sequence
;;; ===================================================================

(defun op-update-sequence (form ds)
  "Run a sequence of update operations against DS left-to-right.
   Each op sees the cumulative state from the previous ones."
  (let ((ops (getf (rest form) :ops)))
    (dolist (op ops ds)
      (dispatch-update op ds))))
