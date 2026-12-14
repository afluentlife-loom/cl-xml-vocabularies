;;;; xforms/src/form-feed.lisp — the FormModel's change feed as an event
;;;; stream a target subscribes to (XF3, 2026-10-18): the design note's
;;;; section 2.1 changes() → AsyncSequence<ChangeBatch>, with section 2.2's
;;;; ordering requirements, in process.
;;;;
;;;; ONE OWNER. Every batch is built by CLOSE-BATCH and delivered by
;;;; PUBLISH-BATCH, and nothing else reaches a subscriber. The guarantees the
;;;; design note asks of a backend hold here by construction:
;;;;   - "One batch per perform": a batch is closed only at the end of a host
;;;;     operation (RUN-OPERATION), after its deferred update and everything
;;;;     the update's handlers did — "A batch is never split across the
;;;;     deferred-update boundary, so a client never shows a state the model
;;;;     never had" (section 2.2);
;;;;   - "Total order": batches carry consecutive revisions and every
;;;;     subscriber receives them in that order, even when a subscriber writes
;;;;     to the model from inside its delivery (the write's batch waits until
;;;;     the current one has reached every subscriber);
;;;;   - "A gap … makes the client fetch snapshot(since: R)": SUBSCRIBE with
;;;;     :SINCE R first delivers the retained batches after R.
;;;; A subscription is a callback (pushed) or a queue (pulled with
;;;; NEXT-CHANGE-BATCH, AsyncSequence's next()).
;;;;
;;;; A BATCH (section 2.1): (:REVISION R :VALUES ((BIND-KEY . NODE) …)
;;;; :STATES ((BIND-KEY NODE MIP NEW) …) :INSERTED ((REPEAT-KEY NODE AFTER) …)
;;;; :DELETED (NODE …) :REBUILT BOOLEAN) — "XForms' refresh notifications as
;;;; data: xforms-value-changed, the six MIP events, xforms-insert,
;;;; xforms-delete". BIND-KEY / REPEAT-KEY is NIL for a node no bind / repeat
;;;; addresses; AFTER the item before the new one in its repeat, or NIL. A
;;;; :VALUES node is one written, or one a control reads now in place of
;;;; another, with another value (refresh, decision of 2026-11-14): a target that reads
;;;; only the feed sees every value a control shows. Likewise :STATES holds,
;;;; after the states measured against the baseline, each state a control's
;;;; new node differs in from its old one (refresh, decision of 2026-11-15).

(in-package #:cl-xml-vocabularies-xforms)

;;; ── Recording ────────────────────────────────────────────────────────

(defun record-change (fm kind data &optional change)
  "Add one entry to the open batch, (KIND DATA CHANGE). KIND is what the
   action that made the edit reports it as, and CHANGE the edit's record
   (DOM:APPLY-CHANGE's):
     :VALUE     DATA the node written — the bound element, also when the edit
                was of its one text node, and the element a text node was
                eliminated from; or, with no CHANGE, the element of a text
                node written, whose entry has the record, or a node a
                control reads now in place of another (REFRESH);
     :INSERTED  CHANGE's inserted node;
     :DELETED   CHANGE's removed node, DATA; no CHANGE when the action was
                given the node twice;
     :STATE     DATA (NODE . MIP), no edit: a rebound control's state;
     :REBUILT   DATA T, no edit."
  (push (list kind data change) (form-model-batch fm)))

(defun bound-nodes (fm)
  "Each (BIND-KEY . NODE) the binds apply, document order."
  (loop for m in (form-model-models fm)
        append (loop for b in (all-binds m)
                     append (mapcar (lambda (n) (cons (fm-bind-key b) n)) (bind-node-list m (fm-bind-key b))))))

(defun reset-state-baseline (fm)
  "Record each bound node's state as the baseline the next batch's state
   changes are measured against."
  (setf (form-model-state-baseline fm)
        (mapcar (lambda (pair) (list (car pair) (cdr pair) (node-state fm (cdr pair)))) (bound-nodes fm))))

(defun state-changes (fm)
  "(BIND-KEY NODE MIP NEW) for each bound node whose inherited state differs
   from the baseline: the six MIP events of a refresh, as data. Then
   (BIND-KEY NODE :VALIDITY NEW) when the node's validity of three moved to
   or from :PENDING (afl-fp P5, 2026-10-21), the one move :VALID's boolean
   does not tell: a field still to be filled, then filled wrongly, is
   invalid all along to XForms 1.1 §4.3.3. With no schema validity is never
   pending, so such a form's feed is what it was."
  (let ((old (form-model-state-baseline fm)))
    (loop for (key . node) in (bound-nodes fm)
          for was = (third (find-if (lambda (o) (and (equal (first o) key) (eq (second o) node))) old))
          for now = (node-state fm node)
          append (loop for mip in '(:relevant :readonly :required :valid)
                       unless (and was (eq (and (getf was mip) t) (and (getf now mip) t)))
                         collect (list key node mip (getf now mip)))
          when (and (not (eq (getf was :validity :valid) (getf now :validity)))
                    (member :pending (list (getf was :validity) (getf now :validity))))
            collect (list key node :validity (getf now :validity)))))

;;; ── Building a batch ─────────────────────────────────────────────────

(defun node-bind-key (fm node)
  "The key of the first bind (document order) whose nodes include NODE, or
   NIL — the BindKey a value change is reported under."
  (car (find node (bound-nodes fm) :key #'cdr)))

(defun inserted-entry (fm node)
  "NODE, inserted, as (REPEAT-KEY NODE AFTER): the first run-time repeat
   whose collection holds it, and the item before it there."
  (loop for (repeat nil items) in (runtime-repeats fm)
        for pos = (position node items)
        when pos return (list (attr repeat "key") node (and (plusp pos) (nth (1- pos) items)))
        finally (return (list nil node nil))))

(defun rebound-states (fm raw measured)
  "MEASURED (STATE-CHANGES) and, after it, each (NODE . MIP) refresh
   recorded in RAW for a control rebound to another node (decision of 2026-11-15)
   that MEASURED does not hold, as (BIND-KEY NODE MIP NEW), NEW read now:
   the node's own state may not have moved, so the baseline cannot see it."
  (let ((out (reverse measured)))
    (loop for (kind data) in raw
          when (and (eq kind :state)
                    (not (find-if (lambda (s) (and (eq (second s) (car data)) (eq (third s) (cdr data)))) out)))
            do (push (list (node-bind-key fm (car data)) (car data) (cdr data)
                           (getf (node-state fm (car data)) (cdr data)))
                     out))
    (nreverse out)))

(defun entry-nodes (raw kind)
  "The nodes the entries of KIND in RAW report, in order, read from each
   one's change record (RECORD-CHANGE): of an insert the node inserted, of a
   delete the node removed, of a value the node written."
  (loop for (k data change) in raw
        when (eq k kind)
          append (cond ((null change) (list data))
                       ((eq kind :inserted) (list (first (dom:change-inserted change))))
                       ((eq kind :deleted) (dom:change-removed change))
                       (t (list data)))))

;;; ── Batches inside an edit set (internal record of 2026-12-06, decision of 2026-12-05) ────────────
;;;
;;; internal record of 2026-12-05's failed-set cell: a form over a change log's document wrote,
;;; then failed fatally inside the log's set; the log undid the write and
;;; published nothing, the feed had already delivered it. Inside an open set
;;; the feed is a VIEW of it (DOM::EDIT-SET-VIEW): each batch closed there is
;;; held in a FRAME of the innermost set, (SET REVISION BASELINE BATCHES), the
;;; revision and state baseline as they were before its first batch; the
;;; frames, FORM-MODEL-HELD, newest first. The outermost set's commit releases
;;; every frame in order; a rollback drops its frames and every newer one, and
;;; puts the revision and baseline back. Outside a set a batch is published at
;;; once, as decisions of 2026-11-15 and 2026-11-16 have it.

(defun hold-batch (fm batch revision baseline)
  "BATCH, closed inside the open edit set, held in the set's frame; REVISION
   and BASELINE the feed's before it, kept by a new frame."
  (let ((set dom::*edit-set*)
        (frame (first (form-model-held fm))))
    (unless (and frame (eq (first frame) set))
      (let ((new (list set revision baseline '())))
        (push new (form-model-held fm))
        (dom::edit-set-view (lambda () (release-held fm new)) (lambda () (drop-held fm new)) set)
        (setf frame new)))
    (setf (fourth frame) (append (fourth frame) (list batch)))
    batch))

(defun release-held (fm frame)
  "The outermost set FRAME is part of has committed: its batches retained and
   published, in order. NIL when FRAME is no longer held (the model's
   initialization drops what it closed)."
  (when (member frame (form-model-held fm) :test #'eq)
    (setf (form-model-held fm) (remove frame (form-model-held fm) :test #'eq))
    (dolist (batch (fourth frame))
      (setf (form-model-batches fm) (append (form-model-batches fm) (list batch)))
      (publish-batch fm batch))
    t))

(defun drop-held (fm frame)
  "FRAME's set has rolled back: its batches and every newer frame's dropped,
   the feed's revision and state baseline as they were before its first."
  (let ((tail (member frame (form-model-held fm) :test #'eq)))
    (when tail
      (setf (form-model-revision fm) (second frame)
            (form-model-state-baseline fm) (third frame)
            (form-model-held fm) (rest tail))
      t)))

(defun close-batch (fm)
  "End one host operation: the open batch, if anything changed, becomes the
   next revision's ChangeBatch, retained on the feed and published. Its
   values, inserts and deletes are read from the edits' change records
   (ENTRY-NODES), its states measured against the baseline. Inside an open
   edit set (DOM::WITH-EDIT-SET) it is HELD, published only when the set
   commits and dropped when it rolls back (HOLD-BATCH, internal record of 2026-12-06, decision
   1356): no subscriber is told an edit the set then undoes."
  (let* ((raw (reverse (form-model-batch fm)))
         (states (rebound-states fm raw (state-changes fm))))
    (setf (form-model-batch fm) '())
    (when (or raw states)
      (let ((revision (form-model-revision fm))
            (baseline (form-model-state-baseline fm))
            (batch (list :revision (incf (form-model-revision fm))
                         :values (mapcar (lambda (n) (cons (node-bind-key fm n) n))
                                         (remove-duplicates (entry-nodes raw :value) :from-end t))
                         :states states
                         :inserted (mapcar (lambda (n) (inserted-entry fm n)) (entry-nodes raw :inserted))
                         :deleted (entry-nodes raw :deleted)
                         :rebuilt (and (assoc :rebuilt raw) t))))
        (if dom::*edit-set*
            (progn (reset-state-baseline fm)
                   (hold-batch fm batch revision baseline))
            (progn (setf (form-model-batches fm) (append (form-model-batches fm) (list batch)))
                   (reset-state-baseline fm)
                   (publish-batch fm batch)))
        batch))))

;;; ── Subscriptions ────────────────────────────────────────────────────

(defstruct (subscription (:constructor %make-subscription (function)))
  "A target's subscription to the feed: FUNCTION, called with each batch, or
   NIL for a pulled subscription, whose batches wait in QUEUE."
  function (queue '()) (active t))

(defun deliver (subscription batch)
  (when (subscription-active subscription)
    (if (subscription-function subscription)
        (funcall (subscription-function subscription) batch)
        (setf (subscription-queue subscription)
              (append (subscription-queue subscription) (list batch))))))

(defun publish-batch (fm batch)
  "THE door to every subscriber: BATCH to each, in subscription order. A
   batch closed while one is being published (a subscriber wrote to the
   model) waits, so every subscriber receives revision R before any receives
   R+1 — section 2.2's \"Total order\"."
  (setf (form-model-unpublished fm) (append (form-model-unpublished fm) (list batch)))
  (unless (form-model-publishing fm)
    (setf (form-model-publishing fm) t)
    (unwind-protect
         (loop while (form-model-unpublished fm)
               do (let ((next (pop (form-model-unpublished fm))))
                    (dolist (s (copy-list (form-model-subscribers fm))) (deliver s next))))
      (setf (form-model-publishing fm) nil))))

(defun form-model-subscribe (fm &key function since)
  "subscribe: a SUBSCRIPTION to FM's change feed — FUNCTION called with each
   batch as it is published, or, without one, a queue NEXT-CHANGE-BATCH pulls.
   SINCE, a revision, first delivers the retained batches after it (section
   2.2: \"A gap … makes the client fetch snapshot(since: R)\")."
  (let ((s (%make-subscription function)))
    (when since
      (dolist (b (form-model-changes-since fm since)) (deliver s b)))
    (setf (form-model-subscribers fm) (append (form-model-subscribers fm) (list s)))
    s))

(defun form-model-unsubscribe (fm subscription)
  "End SUBSCRIPTION: nothing more is delivered to it."
  (setf (subscription-active subscription) nil
        (form-model-subscribers fm) (remove subscription (form-model-subscribers fm)))
  nil)

(defun next-change-batch (subscription)
  "The next batch of a pulled SUBSCRIPTION, or NIL when none is waiting —
   AsyncSequence's next(), without the waiting: an in-process model has
   published everything there is by the time its caller regains control."
  (pop (subscription-queue subscription)))

(defun form-model-changes (fm)
  "changes(): every ChangeBatch so far, oldest first."
  (form-model-batches fm))

(defun form-model-changes-since (fm revision)
  "The retained batches after REVISION, oldest first: snapshot(since: R)."
  (remove-if-not (lambda (b) (> (getf b :revision) revision)) (form-model-batches fm)))
