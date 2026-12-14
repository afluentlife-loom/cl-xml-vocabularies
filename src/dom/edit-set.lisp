;;;; edit-set.lisp — WITH-EDIT-SET: a set of edits of piece documents made
;;;; atomic by an undo journal, nestable as savepoints (internal record of 2026-12-05, decision
;;;; 1354; internal record of 2026-12-05's s2-spec.txt, its THE ATOMIC COMMIT), and the edit history a committed set
;;;; keeps (decision of 2026-12-05). The write side — the journal's entries and
;;;; JOURNALED-SETF — is edit-journal.lisp; this is the side that reads and
;;;; restores a document's slots, so it follows piece.lisp, mutation.lisp and
;;;; change.lisp.
;;;;
;;;; A set TOUCHES a document before its first write of it (PD-CHECK-EDIT, the
;;;; check every edit takes, and the documents WITH-EDIT-SET is given): the
;;;; record count, each slot an edit may replace or count in, and the fill of
;;;; each of their vectors — O(slots), not O(records), against PD-CHECKPOINT's
;;;; copy of every column. COMMIT of a nested set leaves its entries to its
;;;; parent; COMMIT of the outermost drops the journal and keeps the change
;;;; records. ROLLBACK — any way out of the set's extent but its return —
;;;; undoes the journal newest first to the set's mark, then puts each touched
;;;; document's slots and fills back: appends truncated, a handle of an
;;;; appended record retired (STALE-NODE), a side-table key of one dropped.
;;;; PD-REBUILD is refused while a set is open (EDIT-INSIDE-EDIT-SET).

(in-package #:cl-xml-vocabularies/dom)

(defparameter +edit-set-slots+
  '(pd-top pd-edits pd-kinds pd-parents pd-next-siblings pd-first-children pd-attr-counts
    pd-name-ids pd-content-buffers pd-content-offs pd-content-lens pd-run-ends
    pd-ns-declarations pd-late-attributes pd-non-inheriting pd-raw-text pd-cdata-text
    pd-wrappers pd-content-strings pd-type-ids pd-element-type pd-nursery-start pd-cards
    pd-tombstones)
  "The piece-document slots an edit set puts back on rollback: every one an edit
   replaces, counts in or appends to, but the interned names and type names
   (QNAMES, QNAME-IDS, NAME-SYMBOLS, NAME-CACHE, TYPE-NAMES, TYPE-NAME-IDS),
   the buffers registered (BUFFERS, REGISTERED) and the creation order, which
   only grow and which an extra entry leaves correct.")

(defun %take-edit-snapshot (document)
  "DOCUMENT, a piece document, as an EDIT-SNAPSHOT."
  (let ((slots (loop for accessor in +edit-set-slots+
                     collect (cons accessor (funcall accessor document)))))
    (%make-edit-snapshot
     document (pd-record-count document) slots
     (cons (let ((fresh (aref (pd-buffers document) 0))) (cons fresh (fill-pointer fresh)))
           (loop for (nil . value) in slots
                 when (and (arrayp value) (array-has-fill-pointer-p value))
                   collect (cons value (fill-pointer value)))))))

(defun edit-set-touch (document)
  "Make DOCUMENT one of the open set's, and of each set it is nested in, before
   the set's first write of it: a snapshot (O(slots)) for each that has none.
   Every edit calls this through PD-CHECK-EDIT."
  (let ((snapshot nil))
    (loop for set = *edit-set* then (edit-set-parent set)
          while set
          until (%edit-set-snapshot-of set document)
          do (push (cons document (or snapshot (setf snapshot (%take-edit-snapshot document))))
                   (edit-set-snapshots set)))
    document))

(defun %undo-journal (journal mark)
  "Undo JOURNAL's entries from its end back to MARK, newest first, and drop them."
  (loop for i from (- (fill-pointer journal) 4) downto mark by 4
        do (let ((kind (aref journal i)) (object (aref journal (+ i 1)))
                 (key (aref journal (+ i 2))) (old (aref journal (+ i 3))))
             (ecase kind
               ((:aref :type) (setf (aref object key) old))
               (:gethash (if (eq old '%absent)
                             (remhash key object)
                             (setf (gethash key object) old)))
               (:pn-index (setf (pn-index object) old))
               (:card (replace object object :start1 key :start2 (1+ key))
                (decf (fill-pointer object))))))
  (setf (fill-pointer journal) mark))

(defun %restore-edit-snapshot (snapshot)
  "Put SNAPSHOT's document back as the snapshot has it (the file's head): the
   handles of the records appended since retired, each vector's fill, each
   slot's value, then any side-table key of an appended record dropped."
  (let* ((document (edit-snapshot-document snapshot))
         (mark (edit-snapshot-records snapshot))
         (grown (> (pd-record-count document) mark))
         (wrappers (pd-wrappers document)))
    (when (and grown (array-has-fill-pointer-p wrappers))
      (loop for i from mark below (fill-pointer wrappers)
            for handle = (aref wrappers i)
            when handle do (setf (pn-index handle) -1)))
    (loop for (vector . fill) in (edit-snapshot-fills snapshot)
          do (setf (fill-pointer vector) fill))
    (loop for (accessor . value) in (edit-snapshot-slots snapshot)
          do (funcall (fdefinition (list 'setf accessor)) value document))
    (when grown
      (dolist (table (list (pd-ns-declarations document) (pd-late-attributes document)
                           (pd-non-inheriting document) (pd-raw-text document)
                           (pd-cdata-text document)))
        (when (plusp (hash-table-count table))
          (maphash (lambda (record value)
                     (declare (ignore value))
                     (when (>= record mark) (remhash record table)))
                   table))))
    document))

(defvar *edit-history-window* 1000
  "How many committed sets each document's edit history keeps, newest first
   (NIL: all). The web change log keeps 1000 sets of its own (OPEN-CHANGE-LOG)
   and reads only the newest of this history, at its commit: its readers since
   R read its own sets (internal record of 2026-12-06, decision of 2026-12-05). 0 keeps none, and its sets
   then name no history revision.")

(defvar *edit-histories* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "Each piece document an edit set has committed changes of → (REVISION . SETS),
   SETS newest first, each (:REVISION n :LABEL label :CHANGES (change …)).
   Weak: a document no one holds takes its history with it.")

(defun %trim-edit-history (history)
  "HISTORY (REVISION . SETS) cut in place to *EDIT-HISTORY-WINDOW* sets: a walk
   of the window, no consing."
  (let ((window *edit-history-window*))
    (when window
      (if (zerop window)
          (setf (cdr history) '())
          (let ((last (nthcdr (1- window) (cdr history))))
            (when last (setf (cdr last) '())))))
    history))

(defun document-edit-history (document)
  "The sets committed of DOCUMENT (a piece document), newest first: each a
   plist (:REVISION n :LABEL label :CHANGES (DOM:CHANGE …)), its changes in the
   order made. The edit history decision of 2026-12-05 keeps: the change records, no
   undo entries. At most *EDIT-HISTORY-WINDOW* of them: a commit trims the
   history only every window-th revision, this read trims it first."
  (let ((history (gethash document *edit-histories*)))
    (and history (cdr (%trim-edit-history history)))))

(defun %keep-edit-history (set)
  "SET, an outermost set just committed: each touched document's changes kept
   as one set of its history, with the next revision."
  (let ((changes (reverse (edit-set-changes set))))
    (dolist (entry (edit-set-snapshots set))
      (let* ((document (car entry))
             (own (remove-if-not (lambda (change)
                                   (let ((target (change-target change)))
                                     (and (piece-node-p target) (eq (pn-document target) document))))
                                 changes)))
        (when own
          (let* ((history (or (gethash document *edit-histories*)
                              (setf (gethash document *edit-histories*) (cons 0 '()))))
                 (revision (incf (car history))))
            (push (list :revision revision :label (edit-set-label set) :changes own) (cdr history))
            ;; trimmed every window-th revision, in place: amortized O(1), no
            ;; consing; the history holds under twice the window between trims
            ;; (DOCUMENT-EDIT-HISTORY trims before it answers)
            (when (and *edit-history-window* (plusp *edit-history-window*)
                       (zerop (mod revision *edit-history-window*)))
              (%trim-edit-history history))))))))

(defun edit-set-view (publish rollback &optional (set *edit-set*))
  "Tell a VIEW of SET's edits of the set's end (the projections of internal record of 2026-12-05's
   specification, internal record of 2026-12-06): PUBLISH, a function of no arguments or NIL, called once the
   OUTERMOST set it is part of has committed, outside it (no set open, so what
   it does is no edit of the set's); ROLLBACK, likewise, called when SET or a
   set it is committed into rolls back, after the documents are put back,
   newest view first. A nested set's commit leaves its views to its parent.
   A feed that holds what it would publish until the set ends is one."
  (setf (edit-set-views set) (append (edit-set-views set) (list (cons publish rollback))))
  set)

(defun %commit-edit-set (set)
  "SET's edits stand. Nested: its changes are its parent's, its journal entries
   stay for the parent's rollback, its views are the parent's. Outermost: the
   journal is dropped and the changes kept as the edit history (decision
   1358); its views are published by CALL-WITH-EDIT-SET once it is closed."
  (let ((parent (edit-set-parent set)))
    (if parent
        (setf (edit-set-changes parent) (append (edit-set-changes set) (edit-set-changes parent))
              (edit-set-views parent) (append (edit-set-views parent) (edit-set-views set)))
        (progn (setf (fill-pointer (edit-set-journal set)) 0)
               (%keep-edit-history set)))))

(defun %rollback-edit-set (set)
  "SET's edits undone: its journal entries newest first, then each document it
   touched put back as it was when touched (%RESTORE-EDIT-SNAPSHOT); then each
   view's ROLLBACK, newest first (EDIT-SET-VIEW)."
  (%undo-journal (edit-set-journal set) (edit-set-mark set))
  (dolist (entry (edit-set-snapshots set))
    (%restore-edit-snapshot (cdr entry)))
  (setf (edit-set-changes set) '())
  (let ((views (reverse (edit-set-views set))))
    (setf (edit-set-views set) '())
    (loop for (nil . rollback) in views
          when rollback do (funcall rollback))))

(defun call-with-edit-set (thunk &key documents label)
  "THUNK's values, its edits of piece documents one EDIT SET (WITH-EDIT-SET)."
  (let* ((parent *edit-set*)
         (journal (if parent
                      (edit-set-journal parent)
                      (make-array 64 :adjustable t :fill-pointer 0)))
         (set (%make-edit-set parent journal (fill-pointer journal) label))
         (done nil))
    ;; the recorder in force is told none of a rolled-back set's edits: what it
    ;; was told is put back with the documents (internal record of 2026-12-06, decision of 2026-12-05; what
    ;; APPLY-UPDATES did by hand)
    (when *change-recorder*
      (let ((recorder *change-recorder*) (told (recorder-told *change-recorder*)))
        (edit-set-view nil (lambda () (setf (recorder-told recorder) told)) set)))
    (multiple-value-prog1
        (let ((*edit-set* set))
          (unwind-protect
               (progn
                 (dolist (document documents) (edit-set-touch document))
                 (multiple-value-prog1 (funcall thunk) (setf done t)))
            (if done (%commit-edit-set set) (%rollback-edit-set set))))
      ;; an outermost set committed and closed: its views published, in order
      (unless parent
        (loop for (publish . nil) in (edit-set-views set)
              when publish do (funcall publish))))))

(defmacro with-edit-set ((&key documents label) &body body)
  "BODY's edits of piece documents as one set: kept when BODY returns, undone
   on any other way out of it (an error, a THROW, an abort). DOCUMENTS, piece
   documents the set touches at once; any other is touched at its first edit
   (EDIT-SET-TOUCH). Nested, a SAVEPOINT: its rollback undoes its own edits
   alone, its commit leaves them to the enclosing set. LABEL names the set in
   the edit history (DOCUMENT-EDIT-HISTORY). The atomicity of XQUF 3.0 §8.2.3
   upd:applyUpdates (APPLY-UPDATES)."
  `(call-with-edit-set (lambda () ,@body) :documents ,documents :label ,label))
