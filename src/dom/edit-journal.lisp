;;;; edit-journal.lisp — the undo journal's write side: the open EDIT SET, and
;;;; the one form an in-place write of a piece document goes through while one
;;;; is open (internal record of 2026-12-05, decision of 2026-12-05; internal record of 2026-12-05's s2-spec.txt, its THE
;;;; ATOMIC COMMIT).
;;;;
;;;; An edit writes a piece document IN PLACE (mutation.lisp's head). An editor
;;;; that must leave no trace of a set of edits that fails part-way — XQUF 3.0
;;;; §8.2.3 upd:applyUpdates: `if upd:applyUpdates raises an error, the
;;;; resulting XDM instance reflects no changes' — opens an EDIT SET
;;;; (WITH-EDIT-SET, edit-set.lisp) and every write the set's edits make is one
;;;; of three kinds, each undone its own way:
;;;;
;;;;   APPEND     a record past the record count, bytes past the fresh buffer's
;;;;              fill, a name or a type name interned: undone by TRUNCATION to
;;;;              the marks the set took (PB-ROLLBACK's shape); names stay.
;;;;   SLOT       a lazy table or column installed, a light document's columns
;;;;              released, a counter: undone by putting back the slot's value
;;;;              as it was when the set first touched the document — O(slots).
;;;;   IN PLACE   a cell that existed when the set first touched the document:
;;;;              JOURNALED-SETF pushes (KIND OBJECT KEY OLD) before the write;
;;;;              the journal is undone newest first.
;;;;
;;;; Defined BEFORE piece.lisp, whose writers an edit reaches
;;;; (PUSH-NS-DECLARATION, PD-NOTE-CARD, the type-id writers), so they can use
;;;; the macro; the side that reads a document's slots is edit-set.lisp, after
;;;; change.lisp. With no set open a journaled write costs one special
;;;; variable's reading and a branch.

(in-package #:cl-xml-vocabularies/dom)

(defvar *edit-set* nil
  "The innermost open EDIT-SET (WITH-EDIT-SET), or NIL: an in-place write is
   then journaled for no one, and costs this variable's reading more.")

(defstruct (edit-snapshot (:constructor %make-edit-snapshot (document records slots fills)))
  "A piece document as an edit set first touched it: its RECORDS (the record
   count, the mark appends are truncated to), SLOTS ((ACCESSOR . VALUE) for
   each slot an edit may replace or count in) and FILLS ((VECTOR . FILL) for
   each of those values with a fill pointer, and the fresh-bytes buffer)."
  document
  (records 0 :type fixnum)
  slots
  fills)

(defstruct (edit-set (:constructor %make-edit-set (parent journal mark label)))
  "One open set of edits (WITH-EDIT-SET). JOURNAL is the outermost set's
   vector of in-place entries, four cells an entry, shared by the sets nested
   in it: a nested set is a SAVEPOINT, MARK the journal's fill when it opened.
   SNAPSHOTS ((DOCUMENT . EDIT-SNAPSHOT) …) the documents it has touched, the
   last looked up kept beside it; CHANGES the DOM:CHANGEs its edits answered,
   newest first, kept by a committed outermost set as the documents' edit
   history (decision of 2026-12-05); VIEWS ((PUBLISH . ROLLBACK) …) what a view asked
   to be told of the set's end (EDIT-SET-VIEW, internal record of 2026-12-06), oldest first."
  parent
  journal
  (mark 0 :type fixnum)
  (snapshots '())
  (last-document nil)
  (last-snapshot nil)
  (changes '())
  label
  (views '()))

(define-condition edit-inside-edit-set (error)
  ((node :initarg :node :initform nil :reader edit-inside-edit-set-node)
   (operation :initarg :operation :initform nil :reader edit-inside-edit-set-operation))
  (:report (lambda (c s)
             (format s "~@[~A ~]refused: an edit set is open, and its journal ~
                        addresses records by index (PD-REBUILD moves them)"
                     (edit-inside-edit-set-operation c))))
  (:documentation
   "An operation an open edit set cannot undo: PD-REBUILD, which copies a run
    to new indices and retires the old ones' handles."))

(defun %edit-set-snapshot-of (set document)
  "SET's snapshot of DOCUMENT, or NIL when SET has not touched it."
  (if (eq document (edit-set-last-document set))
      (edit-set-last-snapshot set)
      (let ((hit (cdr (assoc document (edit-set-snapshots set) :test #'eq))))
        (when hit
          (setf (edit-set-last-document set) document
                (edit-set-last-snapshot set) hit))
        hit)))

(defun %journal-push (set kind object key old)
  "One entry on SET's journal: KIND (:AREF, :TYPE, :GETHASH, :PN-INDEX, :CARD),
   the OBJECT written, the KEY in it and the OLD value."
  (let ((journal (edit-set-journal set)))
    (vector-push-extend kind journal)
    (vector-push-extend object journal)
    (vector-push-extend key journal)
    (vector-push-extend old journal)))

(defun %journal-cell (document record kind object key old)
  "Journal an in-place write of DOCUMENT in the open set, unless the set has
   not touched DOCUMENT (a tree built while it is open, no target of it) or
   the cell belongs to RECORD, an index past the record count the set's
   innermost level took — a record appended in it, whose cells truncation
   undoes. RECORD NIL: a cell of no record (a handle's index)."
  (let* ((set *edit-set*)
         (snapshot (%edit-set-snapshot-of set document)))
    (when (and snapshot
               (not (and record (>= (the fixnum record) (edit-snapshot-records snapshot)))))
      (%journal-push set kind object key old))
    nil))

(defun %journal-card (document cards position)
  "Journal a card inserted at POSITION of CARDS, DOCUMENT's card table
   (PD-NOTE-CARD): undone by taking it out again."
  (let* ((set *edit-set*))
    (when (%edit-set-snapshot-of set document)
      (%journal-push set :card cards position nil))
    nil))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %journaled-setf-form (document place value)
    "The form JOURNALED-SETF makes of one PLACE and VALUE (its docstring)."
    (let ((kind :aref))
      (when (eq (first place) :type)
        (setf kind :type place (second place)))
      (let ((new (gensym "NEW")))
        (ecase (first place)
          (aref
           (destructuring-bind (vector index) (rest place)
             (let ((v (gensym "VECTOR")) (i (gensym "INDEX")))
               `(let* ((,v ,vector) (,i ,index) (,new ,value))
                  (when *edit-set* (%journal-cell ,document ,i ,kind ,v ,i (aref ,v ,i)))
                  (setf (aref ,v ,i) ,new)))))
          (gethash
           (destructuring-bind (key table) (rest place)
             (let ((k (gensym "KEY")) (tb (gensym "TABLE")))
               `(let* ((,k ,key) (,tb ,table) (,new ,value))
                  (when *edit-set* (%journal-cell ,document ,k :gethash ,tb ,k (gethash ,k ,tb '%absent)))
                  (setf (gethash ,k ,tb) ,new)))))
          (pn-index
           (destructuring-bind (node) (rest place)
             (let ((w (gensym "HANDLE")))
               `(let* ((,w ,node) (,new ,value))
                  (when *edit-set* (%journal-cell ,document nil :pn-index ,w nil (pn-index ,w)))
                  (setf (pn-index ,w) ,new))))))))))

(defmacro journaled-setf (document &rest pairs)
  "SETF of each PLACE to its VALUE, as SETF takes them, DOCUMENT's in-place
   writes: while an edit set is open each is journaled first (%JOURNAL-CELL),
   so a rollback puts the old value back. A PLACE is (AREF vector index) —
   INDEX a record's, as every column's is; (:TYPE (AREF ids index)), a type-id
   write, journaled as a :TYPE entry; (GETHASH key table), KEY a record
   index, as every side table's is; or (PN-INDEX handle). Returns the last
   VALUE."
  `(progn ,@(loop for (place value) on pairs by #'cddr
                  collect (%journaled-setf-form document place value))))
