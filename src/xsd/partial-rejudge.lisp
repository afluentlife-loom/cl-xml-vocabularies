;;;; partial-rejudge.lisp — partial validation after an edit, judged locally
;;;; (docs/backlog/form-partial-validation.xhtml, P4; afl-fp, 2026-10-21).
;;;;
;;;; REJUDGE takes a JUDGEMENT and one EDIT already made to its tree, and
;;;; judges again only what the edit can change. The result is the
;;;; judgement PARTIAL-VALIDATE would give afresh, unit by unit: the same
;;;; units, each with the same verdict and the same findings.
;;;;
;;;; WHAT IS RE-OPENED, for the XSD half. The frames are run again from ONE
;;;; element, the TOP, re-opened by how its frame was opened before
;;;; (%XSD-RUN-FRAMES: VFRAME-OPENED), so its parent is not re-entered:
;;;;   (:VALUE N)       the element N is, or owns: its own frame. A value
;;;;                    changes no child's name, so its parent's content
;;;;                    model reads the same and is not stepped again.
;;;;   (:INSERTED C)    C's parent: its content model stepped over its
;;;;                    children's names, and C judged with its subtree.
;;;;   (:REMOVED P C)   P: its content model stepped again; C's units gone.
;;;; Under the top, a child whose frame opens as before (the same kind,
;;;; type and declaration) is REUSED: its start tag is read again, for the
;;;; content model's sake, but its earlier findings stand and its subtree is
;;;; not entered. A child that opens differently, because the content model
;;;; now reads differently, is judged again with its subtree; one with no
;;;; frame now loses its units (a skipped child keeps a unit, its finding's
;;;; subject).
;;;; Then the identity-constraint scopes among the top's ancestors are
;;;; checked again, inner to outer, over the node types and key tables the
;;;; run kept; and the document-wide ID/IDREF obligation is re-read for
;;;; the ID values the re-judged units carried or named, before or after
;;;; (%XSD-RUN-CARRIERS, -REFERRERS), through NOTE-ID-CONSTRAINTS and
;;;; %COMPLAIN-UNRESOLVED-IDREF, the owners of those complaints.
;;;;
;;;; ITS COST is the top's own start-tag work, one start tag per child of
;;;; the top, the re-judged subtrees, the scopes' checks, and the carriers
;;;; of the affected ID values: O(depth + width of the edited parent +
;;;; affected scopes), not the instance's size. The judgement's global
;;;; finding list is kept by removing the replaced findings and appending
;;;; the new ones, O(findings); its order is then not the fresh run's (each
;;;; unit's findings are what P4 holds equal).

(in-package #:cl-xml-vocabularies/xsd)

(defstruct (%rejudge (:constructor %make-rejudge))
  "One rejudge's bookkeeping: RERUN, the elements whose frames ran again;
   REUSED, the children reused (a set); TOUCHED, the units to read their
   findings again (a set); REMOVED, the findings replaced (a set); VALUES,
   the ID values whose obligation is to be re-read; MADE, the ID findings
   made again."
  (made '())
  (rerun '())
  (reused (make-hash-table :test 'eq))
  (touched (make-hash-table :test 'eq))
  (removed (make-hash-table :test 'eq))
  (values '()))

(defun %rejudge-forget (rj findings)
  (dolist (f findings) (setf (gethash f (%rejudge-removed rj)) t)))

(defun %rejudge-clear-element (run rj element)
  "ELEMENT's own findings, identity-constraint findings, key tables and ID
   contributions taken out of RUN, to be made again."
  (%rejudge-forget rj (gethash element (%xsd-run-frame-findings run)))
  (%rejudge-forget rj (gethash element (%xsd-run-ic-findings run)))
  (remhash element (%xsd-run-frame-findings run))
  (remhash element (%xsd-run-ic-findings run))
  (let ((tables (%xsd-run-ic-tables run)))
    (when tables (setf (car tables) (remove element (car tables) :key #'second))))
  (dolist (a (cons element (nav:attributes element)))
    (let ((ids (gethash a (%xsd-run-id-findings run))))
      (when ids (%rejudge-forget rj (car ids)) (%rejudge-forget rj (cdr ids)))
      (remhash a (%xsd-run-id-findings run))))
  (setf (%rejudge-values rj)
        (append (%xsd-retract-contributions run element) (%rejudge-values rj))))

(defun %rejudge-drop (run rj node)
  "NODE's unit and every unit under it gone from the judgement, with what
   RUN kept for them."
  (let ((j (%xsd-run-judgement run)))
    (dolist (kid (gethash node (%xsd-run-kids run))) (%rejudge-drop run rj kid))
    (remhash node (%xsd-run-kids run))
    (when (eq (nav:node-type node) :element)
      (%rejudge-clear-element run rj node)
      (remhash node (%xsd-run-frames run)))
    (let* ((unit (unit-state j node)) (parent (and unit (unit-parent unit))))
      (when parent
        (setf (gethash (unit-node parent) (%xsd-run-kids run))
              (remove node (gethash (unit-node parent) (%xsd-run-kids run))))))
    (remhash node (%rejudge-touched rj))
    (remhash node (judgement-units j))))

(defun %rejudge-touch-subtree (run rj node)
  (setf (gethash node (%rejudge-touched rj)) t)
  (dolist (kid (gethash node (%xsd-run-kids run))) (%rejudge-touch-subtree run rj kid)))

(defun %rejudge-reusable-p (run node child)
  "Does CHILD, NODE's frame just opened, open as NODE's frame did before:
   the same kind, and for a declared one the same type and declaration?"
  (let ((before (first (gethash node (%xsd-run-frames run)))) (now (vframe-opened child)))
    (and before now (unit-state (%xsd-run-judgement run) node)
         (eq (first before) (first now))
         (or (eq (first now) :lax)
             (and (eq (second before) (second now)) (eq (third before) (third now)))))))

(defun %rejudge-element-child (run rj frame unit c plan)
  "Element child C of FRAME's element under a rejudge: reused, judged again
   by PLAN's mode, or judged afresh with its subtree. Returns C when it got
   no frame."
  (let ((ctx (%xsd-run-ctx run)) (mode (gethash c plan)))
    (setf (%xsd-run-candidate run) (and (null mode) c) (%xsd-run-held run) '())
    (let ((child (%vframe-child ctx frame c)))
      (setf (%xsd-run-candidate run) nil)
      (cond ((null child) c)
            ((and (null mode) (%rejudge-reusable-p run c child))
             ;; its start tag's complaints stand from before
             (%rejudge-forget rj (%xsd-run-held run))
             (setf (gethash c (%rejudge-reused rj)) t
                   (gethash c (%rejudge-touched rj)) t)
             (%vframe-release ctx child)
             nil)
            ((eq mode :shallow) (%rejudge-drive run rj child unit plan) nil)
            (t (%rejudge-drop run rj c)
               (%partial-drive run child unit)
               (%rejudge-touch-subtree run rj c)
               nil)))))

(defun %rejudge-frameless (run rj c unit path)
  "C, a child that got no frame in the rejudge: its units gone, and, when a
   skip reading took it, a fresh unit (its finding's subject)."
  (let ((skipped (member c (%xsd-run-skipped run))))
    (%rejudge-drop run rj c)
    (when skipped
      (%partial-unit run c unit path)
      (setf (gethash c (%rejudge-touched rj)) t))))

(defun %rejudge-drive (run rj frame parent plan)
  "%PARTIAL-DRIVE for the frames a rejudge runs again: FRAME's element's
   own work made again, each element child through
   %REJUDGE-ELEMENT-CHILD."
  (let* ((ctx (%xsd-run-ctx run)) (element (vframe-element frame)) (frameless '()))
    (%rejudge-clear-element run rj element)
    (let ((unit (%partial-open-unit run frame parent)))
      (setf (unit-recoveries unit) '() (unit-completion unit) '()
            (unit-value unit) nil (unit-typed-value unit) nil)
      (push element (%rejudge-rerun rj))
      (setf (gethash element (%rejudge-touched rj)) t)
      (dolist (a (nav:attributes element)) (setf (gethash a (%rejudge-touched rj)) t))
      (unless (eq (vframe-kind frame) :dead)
        (dolist (c (nav:child-nodes element))
          (setf (vctx-unit ctx) element)
          (case (nav:node-type c)
            (:text (%vframe-text ctx frame c))
            (:element (let ((none (%rejudge-element-child run rj frame unit c plan)))
                        (when none (push none frameless)))))))
      (dolist (c (nreverse frameless))
        (%rejudge-frameless run rj c unit (child-path (vframe-path frame) (nav:local-name c))))
      (setf (vctx-unit ctx) element)
      (%partial-close ctx frame unit)
      (%vframe-close ctx frame)
      (%vframe-release ctx frame))))

(defun %rejudge-open (run element)
  "ELEMENT's frame opened again as it was before (FRAMES), or NIL when it
   had none."
  (let ((info (gethash element (%xsd-run-frames run))) (ctx (%xsd-run-ctx run)))
    (when info
      (destructuring-bind (opened path own-ic decl kind) info
        (declare (ignore decl kind))
        (let ((parent-ic (car (last opened))))
          (let ((*ic-node-types* parent-ic))
            (if (eq (first opened) :lax)
                (%lax-frame ctx element path (or parent-ic own-ic))
                (%vframe-open ctx element (second opened) (third opened) path (or parent-ic own-ic)))))))))

(defun %rejudge-scopes (run rj top)
  "The identity constraints of every ancestor of TOP that declares any,
   checked again, inner to outer, by CHECK-IDENTITY-CONSTRAINTS over the
   node types and key tables RUN kept."
  (let ((ctx (%xsd-run-ctx run)) (j (%xsd-run-judgement run)))
    (loop for unit = (unit-parent (unit-state j top)) then (unit-parent unit)
          while unit
          do (let* ((a (unit-node unit)) (info (gethash a (%xsd-run-frames run))))
               (when info
                 (destructuring-bind (opened path own-ic decl kind) info
                   (declare (ignore opened))
                   (when (and decl (element-decl-identity-constraints decl)
                              (not (member kind '(:dead :nilled :lax))))
                     (%rejudge-forget rj (gethash a (%xsd-run-ic-findings run)))
                     (remhash a (%xsd-run-ic-findings run))
                     (let ((tables (%xsd-run-ic-tables run)))
                       (setf (car tables) (remove a (car tables) :key #'second))
                       (setf (vctx-unit ctx) a)
                       (let ((*ic-node-types* own-ic))
                         (check-identity-constraints a decl path (vctx-complain-fn ctx) tables)))
                     (setf (gethash a (%rejudge-touched rj)) t))))))))

(defun %carrier-order-key (record)
  (%contribution-owner record))

(defun %rejudge-duplicates (run rj v)
  "The xs:ID value V's binding findings made again: its carriers in
   document order, those that bind an element first (ID-BINDING-ELEMENT;
   the validation root's own content binds none), each judged for V alone
   as NOTE-ID-CONSTRAINTS judges it — the first against nothing, so a first
   that binds no element (and so none does) is the clause 1 finding, each
   after it against the first, a duplicate when it binds another element.
   Until internal record of 2026-11-24 (decision of 2026-11-23) the first was not judged, having nothing
   to be a duplicate of."
  (let ((carriers (stable-sort (stable-sort (copy-list (gethash v (%xsd-run-carriers run)))
                                            #'nav:document-order-lessp :key #'%carrier-order-key)
                               (lambda (a b) (and a (not b)))
                               :key (lambda (r) (id-binding-element (first r))))))
    (dolist (r carriers)
      (let* ((u (sixth r)) (cell (gethash u (%xsd-run-id-findings run))))
        (when cell (%rejudge-forget rj (car cell)) (setf (car cell) '()))
        (setf (gethash u (%rejudge-touched rj)) t)))
    (loop for r in carriers
          for first-node = nil then (first (first carriers))
          do (destructuring-bind (node value type path label u) r
               (let ((scratch (make-hash-table :test 'equal)) (made '()))
                 (when first-node (setf (gethash v scratch) first-node))
                 (note-id-constraints node value type path label scratch
                                      (lambda (control &rest args) (push (apply #'format nil control args) made))
                                      v)
                 (dolist (m (nreverse made))
                   (let ((f (%xsd-make-finding run m u nil nil t)))
                     (%xsd-store run f) (push f (%rejudge-made rj)))))))))

(defun %rejudge-unresolved (run rj unit-node)
  "UNIT-NODE's unresolved IDREF findings made again, record by record and
   token by token in the order noted, by %COMPLAIN-UNRESOLVED-IDREF against
   the ID values carried now."
  (let ((cell (gethash unit-node (%xsd-run-id-findings run))) (made '()))
    (when cell (%rejudge-forget rj (cdr cell)) (setf (cdr cell) '()))
    (setf (gethash unit-node (%rejudge-touched rj)) t)
    (let ((owner (if (eq (nav:node-type unit-node) :attribute) (nav:parent-node unit-node) unit-node)))
      (dolist (r (gethash owner (%xsd-run-contributions run)))
        (multiple-value-bind (ids names) (%contribution-values r)
          (declare (ignore ids))
          (dolist (v names)
            (let ((record (list v (fourth r) (fifth r))))
              (when (eq (%idref-record-unit run record) unit-node)
                (let ((carried (make-hash-table :test 'equal)))
                  (when (gethash v (%xsd-run-carriers run)) (setf (gethash v carried) t))
                  (%complain-unresolved-idref carried record
                                              (lambda (control &rest args)
                                                (push (apply #'format nil control args) made))))))))))
    (dolist (m (nreverse made))
      (let ((f (%xsd-make-finding run m unit-node t nil t)))
        (%xsd-store run f) (push f (%rejudge-made rj))))))

(defun %rejudge-ids (run rj)
  "The ID/IDREF obligation re-read for the values the rejudge touched: the
   records the re-run frames noted made RUN's (all but a reused child's),
   then each value's duplicates, and each unit naming one, made again."
  (let ((values (remove-duplicates
                 (append (%xsd-commit-contributions run (lambda (owner) (not (gethash owner (%rejudge-reused rj)))))
                         (%rejudge-values rj))
                 :test #'equal))
        (referring (make-hash-table :test 'eq)))
    (dolist (v values)
      (%rejudge-duplicates run rj v)
      (dolist (r (gethash v (%xsd-run-referrers run)))
        (setf (gethash (%idref-record-unit run (list v (fourth r) (fifth r))) referring) t)))
    ;; a re-run unit's records are under the values it names now
    (maphash (lambda (u flag) (declare (ignore flag))
               (when (unit-state (%xsd-run-judgement run) u) (%rejudge-unresolved run rj u)))
             referring)))

(defun %rejudge-target (run edit)
  "(values TOP PLAN DROPPED) for EDIT: the element the frames run again
   from, the children to judge with their subtree, and the node whose units
   go; TOP NIL when nothing judged is changed, :AFRESH when only a fresh
   judgement will do (an edit of the document node's own children)."
  (let ((plan (make-hash-table :test 'eq)))
    (ecase (first edit)
      (:value (let* ((n (second edit))
                     (e (if (eq (nav:node-type n) :attribute) (nav:parent-node n) n)))
                (values (and (gethash e (%xsd-run-frames run)) e) plan nil)))
      (:inserted (let* ((c (second edit)) (p (nav:parent-node c)))
                   (setf (gethash c plan) :full)
                   (cond ((or (null p) (not (eq (nav:node-type p) :element))) (values :afresh plan nil))
                         ((gethash p (%xsd-run-frames run)) (values p plan nil))
                         (t (values nil plan nil)))))
      (:removed (destructuring-bind (p c) (rest edit)
                  (cond ((not (eq (nav:node-type p) :element)) (values :afresh plan c))
                        (t (values (and (gethash p (%xsd-run-frames run)) p) plan c))))))))

(defun %xsd-rejudge-afresh (j)
  "J made the judgement PARTIAL-VALIDATE gives its node now: (values J
   every unit)."
  (let ((fresh (%xsd-partial-validate (judgement-node j) (judgement-schema j) (judgement-mode j)
                                      (judgement-type j) (judgement-recovery j))))
    (setf (judgement-units j) (judgement-units fresh) (judgement-findings j) (judgement-findings fresh)
          (judgement-data j) (judgement-data fresh)
          (%xsd-run-judgement (judgement-data j)) j)
    (values j (loop for n being the hash-keys of (judgement-units j) collect n))))

(defun %xsd-rejudge-context (run j)
  "A validation context for RUN's rejudge, with RUN's hooks, key tables and
   a fresh ID table telling RUN what it notes."
  (let ((ctx (%make-validation-context (judgement-schema j) (judgement-mode j) nil nil nil
                                       (and (%xsd-run-ids-p run) (%xsd-id-table run))
                                       (nav:current-safety))))
    (setf (vctx-partial-run ctx) run
          (vctx-on-violation ctx) (lambda (complaint document-p) (%xsd-run-note run complaint document-p))
          (vctx-on-content-fail ctx) (%xsd-content-failed run)
          (vctx-ic-tables ctx) (%xsd-run-ic-tables run))
    ctx))

(defun %xsd-rejudge (j edit)
  "The XSD half of REJUDGE (this file's header): (values J REJUDGED)."
  (let ((run (judgement-data j)))
    (multiple-value-bind (top plan dropped) (%rejudge-target run edit)
      (cond
        ((eq top :afresh) (%xsd-rejudge-afresh j))
        (t
         (let ((rj (%make-rejudge)) (ctx (%xsd-rejudge-context run j)))
           (setf (%xsd-run-ctx run) ctx (%xsd-run-skipped run) '() (%xsd-run-incoming run) '())
           (when dropped (%rejudge-drop run rj dropped))
           (when top
             (let ((frame (%rejudge-open run top)) (unit (unit-state j top)))
               (when frame (%rejudge-drive run rj frame (unit-parent unit) plan)))
             (%rejudge-scopes run rj top))
           (when (%xsd-run-ids-p run) (%rejudge-ids run rj))
           ;; the frames' own complaints (not the ID ones, made again above)
           (let ((new '()))
             (dolist (c (reverse (vctx-violations ctx)))
               (unless (gethash c (%rejudge-removed rj))
                 (let ((f (%xsd-finding run c))) (%xsd-store run f) (push f new))))
             (let ((touched (loop for n being the hash-keys of (%rejudge-touched rj) collect n)))
               ;; the children of a re-run element read its content findings
               (dolist (e (%rejudge-rerun rj))
                 (dolist (k (gethash e (%xsd-run-kids run)))
                   (unless (gethash k (%rejudge-touched rj)) (push k touched))))
               (%xsd-derive run touched)
               (setf (judgement-findings j)
                     (append (remove-if (lambda (f) (gethash f (%rejudge-removed rj))) (judgement-findings j))
                             (nreverse new) (reverse (%rejudge-made rj))))
               (values j (remove-if-not (lambda (n) (unit-state j n)) touched))))))))))

(defun rejudge (judgement edit)
  "JUDGEMENT (PARTIAL-VALIDATE's) told of one EDIT its tree has had, made
   through the piece document's mutation calls: (:VALUE NODE), an
   element's text or an attribute's value changed in place; (:INSERTED
   NODE), the element NODE now in the tree; (:REMOVED PARENT NODE), NODE no
   longer PARENT's child. Judges again only what the edit can change (this
   file's header; DOM:DTD-REJUDGE for a DTD's) and returns (values
   JUDGEMENT REJUDGED), REJUDGED the nodes whose units were judged again.
   Each unit then has the verdict and findings PARTIAL-VALIDATE would give
   it afresh."
  (if (eq (judgement-kind judgement) :dtd)
      (nav:dtd-rejudge judgement edit)
      (%xsd-rejudge judgement edit)))
