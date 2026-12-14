;;;; mutation.lisp — the edit layer over the record/buffer substrate.
;;;;
;;;; Implements docs/scaffold-mutation-spec.md §4–§8. The scaffold
;;;; stays read-only and source-side, exactly as backlog_slice_scaffold
;;;; scoped it; the MUTABLE document is a piece-document, which already
;;;; had every mechanism a mutable document needs (a buffer vector, a
;;;; fresh-bytes buffer, growable columns and caches, and a side table
;;;; for records that cannot join a run). A scaffold enters edit mode
;;;; through one whole-document blit (pd-from-scaffold).
;;;;
;;;; The three things that ride beside the base columns (§4.3):
;;;;
;;;;  - NURSERY. New records are appended past the base count; the
;;;;    columns are adjustable, so this is vector-push-extend.
;;;;    pd-nursery-start marks the boundary.
;;;;  - CARD TABLE. A sorted vector of "parent whose child list
;;;;    changed" indices. pd-run-dirty-p is one binary search over it
;;;;    against the run-ends column (both in piece.lisp, beside the
;;;;    reader that consults them).
;;;;  - TOMBSTONES. Attribute removal marks the record kind 6;
;;;;    `attributes` skips it and attr-count keeps counting slots, so
;;;;    the run stays contiguous and no index scan is misled.
;;;;
;;;; Structural edits write parents / next-siblings / first-children IN
;;;; PLACE: the mutable document is private (the blit copies structure
;;;; and shares only bytes), so there is nothing to shadow and a direct
;;;; aref is cheaper than a null check.

(in-package #:cl-xml-vocabularies/dom)

;;; ------------------------------------------------------------------
;;; The borrow discipline (§4.6, §4.6.1, §14bis.5, §14bis.6)
;;;
;;; A read extent is a SHARED borrow; every edit is an EXCLUSIVE one.
;;; *document-order-index* is the engine's existing read borrow — bound
;;; for the dynamic extent of a transform or an XPath evaluation — and
;;; it covers the ROOT, the coarsest cover, so it conflicts with every
;;; edit. That makes today's whole-document check the degenerate case
;;; of the general rule rather than a separate mechanism.

(define-condition borrow-conflict (error)
  ((node :initarg :node :initform nil :reader borrow-conflict-node)
   (operation :initarg :operation :initform nil :reader borrow-conflict-operation))
  (:report (lambda (c s)
             (format s "~@[~A ~]refused: a conflicting borrow of ~
                        ~:[the document~;~:*~S~] is live"
                     (borrow-conflict-operation c) (borrow-conflict-node c))))
  (:documentation
   "The general refusal (§4.6.1 rule 1): an edit whose cover intersects
    a live borrow. `edit-inside-read-extent` is its root-case subtype."))

(define-condition edit-inside-read-extent (borrow-conflict)
  ()
  (:report (lambda (c s)
             (format s "~@[~A ~]refused: a *document-order-index* read ~
                        extent is live — a transform or evaluation is ~
                        in progress and nothing may move inside it"
                     (borrow-conflict-operation c))))
  (:documentation
   "§4.7 step 1 / §14bis.6: the ROOT case of `borrow-conflict`, and a
    SUBTYPE of it. Signalled when *document-order-index* is bound."))

(defvar *read-borrows* '()
  "Live read borrows, innermost first. Each is a node whose LOGICAL
   subtree is borrowed. v1 answers :root to pd-borrow-granularity, so
   any live borrow conflicts with any edit (§4.6.1 rule 4).")

(defun pd-borrow-granularity ()
  "Which granularity of §4.6.1 @rule-4-granularity rule 4 this build implements.

   v1 answers :root — consistent with §4.6.1's @own-note own note that \"an
   evaluator that knows its scope is one subtree may borrow that
   subtree instead; nothing in v1 does\". DECLARED rather than
   inferred (§14bis.5) because both values are correct and a law
   cannot otherwise tell a permitted choice from a defect."
  :root)

(defun call-with-read-extent (node thunk)
  (let ((*read-borrows* (cons node *read-borrows*)))
    (funcall thunk)))

(defmacro with-read-extent ((node) &body body)
  "Take a read borrow of NODE's logical subtree for the dynamic extent
   of BODY (§4.6.1). Edits whose cover intersects it signal
   `borrow-conflict`; at :root granularity that is every edit."
  `(call-with-read-extent ,node (lambda () ,@body)))

(defun pd-check-edit (node &optional operation)
  "The exclusive-borrow check every edit op takes, this file's
   `RefMut`. Checked at runtime, not hoped for."
  (when *document-order-index*
    (error 'edit-inside-read-extent :node node :operation operation))
  (when *read-borrows*
    (error 'borrow-conflict :node node :operation operation))
  ;; an open edit set takes the document's snapshot before its first write
  ;; (internal record of 2026-12-05): every edit's writes come after this check
  (when *edit-set* (edit-set-touch (pn-document node)))
  ;; counted once admitted: PIECE-DOCUMENT-EDITS (internal record of 2026-11-26)
  (incf (pd-edits (pn-document node)))
  node)

;;; ------------------------------------------------------------------
;;; Link primitives. The child chain is first-children + next-siblings;
;;; rebuilding it from a list is both the simplest splice and the one
;;; that cannot leave a half-written chain behind.

(defun %pd-children (doc parent)
  (loop for c = (aref (pd-first-children doc) parent)
          then (aref (pd-next-siblings doc) c)
        while (/= c -1)
        collect c))

(defun %pd-set-children (doc parent children)
  (journaled-setf doc (aref (pd-first-children doc) parent) (if children (first children) -1))
  (loop for rest on children
        do (journaled-setf doc
                           (aref (pd-parents doc) (first rest)) parent
                           (aref (pd-next-siblings doc) (first rest)) (if (rest rest) (second rest) -1))))

(defun %pd-detach (doc i)
  "Unlink a record. §4.3: a subtree deletion is NOT a tombstone — the
   records stay physically inside the parent's run, which is exactly
   why that run is now dirty."
  (journaled-setf doc
                  (aref (pd-parents doc) i) -1
                  (aref (pd-next-siblings doc) i) -1))

;;; ------------------------------------------------------------------
;;; Namespace carriage on insert (§4.9 + §14bis.4)
;;;
;;; pb-blit and pb-walk-copy both carry "every in-scope binding EXCEPT
;;; the element's own prefix", because the element's own binding is
;;; implied by its name when materialised into STP. That is true of the
;;; SERIALISER and false of the navigator: namespace-uri-for-prefix
;;; reads declarations only. Inserting `<b xmlns='urn:d'>` under a
;;; differently-defaulted parent would then leave b's prefix resolving
;;; to the parent's URI while b's record says urn:d — invisible to
;;; compare-trees (names carry their URI per record) and to the oracle
;;; (STP re-emits it), and visible only to namespace-carriage-defects.
;;; So the insert path carries the SOURCE's whole in-scope scope minus
;;; what the destination already provides, own prefix included.

(defun %pd-carry-namespaces-into (doc record source parent-node)
  "Declare on RECORD every in-scope binding of SOURCE that PARENT-NODE's
   scope does not already provide, plus §14bis.4's @undeclaration-arm undeclaration arm."
  (when (and (= 1 (aref (pd-kinds doc) record))
             (eq :element (node-type source)))
    (let ((in-scope (in-scope-namespace-bindings source)))
      (dolist (binding in-scope)
        (let ((at-parent (namespace-uri-for-prefix parent-node (car binding))))
          (unless (equal (or at-parent "") (cdr binding))
            ;; first-wins, so whatever the blit already carried stands
            (push-ns-declaration doc record binding))))
      ;; §14bis.4 @undeclare-under-default: a fragment in NO namespace, inserted under a parent
      ;; carrying a default, must UNDECLARE — the rule of §4.9 declares
      ;; nothing here, because the source has no default to carry.
      (let ((source-default (or (cdr (assoc "" in-scope :test #'string=)) ""))
            (parent-default (or (namespace-uri-for-prefix parent-node "") "")))
        (when (and (string= source-default "")
                   (plusp (length parent-default)))
          (push-ns-declaration doc record (cons "" "")))))))

;;; ------------------------------------------------------------------
;;; Copying a fragment in

(defun %pd-with-nodes (with)
  "The nodes WITH denotes: a list as itself, a DOCUMENT node as its
   children (§5), any other node as a one-element list. Nodes from any
   backend are accepted — slice-nodes take the blit path, everything
   else walk-copies (§14bis.10)."
  (cond ((null with) '())
        ((listp with) with)
        ((eq :document (node-type with)) (child-nodes with))
        (t (list with))))

(defun %pd-append-with-carriage (builder nodes parent-node)
  "Append NODES under BUILDER's open element; return the list of
   top-level record indices actually created, with namespace carriage
   fixed on each element top against PARENT-NODE's scope.

   Node-to-record is NOT one-to-one: two adjacent text nodes merge into
   one record in pb-append-text, so the correspondence is discovered by
   watching the open element's last-child rather than assumed."
  (let ((doc (pb-document builder))
        (tops '()))
    (dolist (node nodes)
      (let ((before (cdr (first (pb-stack builder)))))
        (pb-append-copy builder node)
        (let ((after (cdr (first (pb-stack builder)))))
          (when (/= after before)
            (push after tops)
            (%pd-carry-namespaces-into doc after node parent-node)))))
    (nreverse tops)))

(defun %pd-build-fragment (doc nodes parent-node)
  "Copy NODES into DOC as a fresh nursery block; return the top-level
   record indices, in order.

   A scratch HOLDER record gives pb-append-child somewhere to write the
   chain: writing it under PARENT-NODE directly would clobber the
   parent's real first-child link before the splice decides where the
   block belongs. The holder is unlinked afterwards and is unreachable
   garbage a rebuild reclaims — the same disposition as any other
   retired record."
  (if (null nodes)
      '()
      (let* ((holder (pd-add-record doc 1))
             (builder (%make-piece-builder :document doc
                                           :stack (list (cons holder -1))))
             (tops (%pd-append-with-carriage builder nodes parent-node)))
        (journaled-setf doc (aref (pd-first-children doc) holder) -1)
        tops)))

;;; ------------------------------------------------------------------
;;; Text merging at the seams (scaffold-mutation-spec.md §4.9; XQUF 3.0 §8.2.3)

(defun %pd-merge-text (doc into from)
  "Fold FROM's content onto INTO's — the earlier record wins."
  (let ((combined (concatenate 'string
                               (pn-content (piece-node-at doc into))
                               (pn-content (piece-node-at doc from)))))
    (multiple-value-bind (off len) (pd-append-fresh doc combined)
      (journaled-setf doc
            (aref (pd-content-buffers doc) into) 0
            (aref (pd-content-offs doc) into) off
            (aref (pd-content-lens doc) into) len
            (aref (pd-content-strings doc) into) nil))))

(defun %pd-normalise-text (doc parent inserted)
  "Merge adjacent text siblings under PARENT into the earlier record and
   drop empty text records. Returns INSERTED with every dissolved record
   replaced by its SURVIVOR and duplicates collapsed — scaffold-mutation-spec.md §14bis.3's return
   contract: one handle per surviving inserted node, addressing the
   CONTENT that was inserted rather than the record it first landed in.
   Second value: a function of any record, its SURVIVOR, itself when it was
   not dissolved, NIL when it was dropped."
  (let ((survivor (make-hash-table))
        (kept '())
        (dropped '())
        (previous -1))
    (dolist (child (%pd-children doc parent))
      (if (and (/= previous -1)
               (= 3 (aref (pd-kinds doc) previous))
               (= 3 (aref (pd-kinds doc) child)))
          (progn (%pd-merge-text doc previous child)
                 (setf (gethash child survivor) previous)
                 (push child dropped))
          (progn (push child kept)
                 (setf previous child))))
    (setf kept (nreverse kept))
    (dolist (child kept)
      (when (and (= 3 (aref (pd-kinds doc) child))
                 (zerop (aref (pd-content-lens doc) child)))
        (push child dropped)))
    (when dropped
      (setf kept (remove-if (lambda (c) (member c dropped)) kept))
      (%pd-set-children doc parent kept)
      (dolist (d dropped) (%pd-detach doc d)))
    (labels ((final (i) (let ((s (gethash i survivor))) (if s (final s) i))))
      (values (remove-duplicates
               (remove-if-not (lambda (i) (member i kept)) (mapcar #'final inserted))
               :from-end t)
              (lambda (i) (let ((s (final i))) (and (not (member s dropped)) s)))))))

;;; ------------------------------------------------------------------
;;; The one structural primitive, and the forms derived from it

(defun %pd-splice (parent-node with start count &optional operation (normalise t))
  "Replace COUNT of PARENT-NODE's children from position START with
   copies of WITH. Every structural edit in this file funnels here, so
   the borrow check, the card entry and the text normalisation are
   stated once. NORMALISE NIL leaves adjacent and empty text records as
   the edit made them, for an editor that merges them once a set of edits
   is done (PD-NORMALISE-TEXT): XQUF 3.0 §8.2.3 merges `as a net result of
   the above steps', after deletes that address the original text nodes
   by identity (internal record of 2026-11-16)."
  (pd-check-edit parent-node operation)
  (let* ((doc (pn-document parent-node))
         (parent (pn-live-index parent-node))
         (children (%pd-children doc parent))
         (start (max 0 (min start (length children))))
         (count (max 0 (min count (- (length children) start))))
         (doomed (subseq children start (+ start count)))
         (inserted (%pd-build-fragment doc (%pd-with-nodes with) parent-node)))
    (%pd-set-children doc parent
                      (append (subseq children 0 start)
                              inserted
                              (subseq children (+ start count))))
    (dolist (d doomed) (%pd-detach doc d))
    ;; §4.3: one entry per PARENT whose child list changed.
    (pd-note-card doc parent)
    (mapcar (lambda (i) (piece-node-at doc i))
            (if normalise
                (%pd-normalise-text doc parent inserted)
                inserted))))

(defun %pd-position (doc parent node)
  (position (pn-live-index node) (%pd-children doc parent)))

(defun pd-replace-children (parent &key from to with (normalise t))
  "THE primitive (§5). Replace PARENT's children in the inclusive range
   [FROM, TO] — child nodes, NIL meaning an open end, both NIL meaning
   all — with the nodes of WITH. Returns the inserted nodes as
   piece-node handles of PARENT's document, in document order. NORMALISE
   NIL defers the text merge (%PD-SPLICE, PD-NORMALISE-TEXT). A FROM or TO
   that is no child of PARENT is refused, nothing edited: until internal record of 2026-12-03 it
   was taken for an open end, so an edit of a node no longer there destroyed
   its former siblings."
  (pd-check-edit parent 'pd-replace-children)
  (let* ((doc (pn-document parent))
         (children (%pd-children doc (pn-live-index parent))))
    (flet ((place (node)
             (or (and (eq doc (pn-document node))
                      (position (pn-live-index node) children))
                 (error "PD-REPLACE-CHILDREN: ~S is no child of ~S" node parent))))
      (let ((start (if from (place from) 0))
            (end (if to (place to) (1- (length children)))))
        (%pd-splice parent with start (max 0 (1+ (- end start)))
                    'pd-replace-children normalise)))))

(defun pd-delete-node (node &optional (normalise t))
  "replace-children(parent, node, node, ()) — §5. NORMALISE NIL defers
   the text merge (%PD-SPLICE)."
  (pd-check-edit node 'pd-delete-node)
  (let* ((doc (pn-document node))
         (parent (parent-node node)))
    (when parent
      (%pd-splice parent '() (%pd-position doc (pn-live-index parent) node) 1
                  'pd-delete-node normalise))))

(defun pd-insert-before (ref with &optional (normalise t))
  (pd-check-edit ref 'pd-insert-before)
  (let* ((doc (pn-document ref))
         (parent (parent-node ref)))
    (when parent
      (%pd-splice parent with (%pd-position doc (pn-live-index parent) ref) 0
                  'pd-insert-before normalise))))

(defun pd-insert-after (ref with &optional (normalise t))
  (pd-check-edit ref 'pd-insert-after)
  (let* ((doc (pn-document ref))
         (parent (parent-node ref)))
    (when parent
      (%pd-splice parent with
                  (1+ (%pd-position doc (pn-live-index parent) ref)) 0
                  'pd-insert-after normalise))))

(defun pd-append-child (parent with &optional (normalise t))
  (pd-check-edit parent 'pd-append-child)
  (%pd-splice parent with
              (length (%pd-children (pn-document parent) (pn-live-index parent)))
              0 'pd-append-child normalise))

(defun pd-normalise-text (parent)
  "Merge PARENT's adjacent text children and drop its empty ones — the
   merge an edit made with NORMALISE NIL deferred (%PD-SPLICE), for an
   editor that does it once its set of edits is done: XQUF 3.0 §8.2.3,
   `If, as a net result of the above steps, the children property of some
   node contains adjacent text nodes, these adjacent text nodes are merged
   into a single text node … If, as a net result of the above steps, the
   children property of some node contains an empty text node, that empty
   text node is deleted' (internal record of 2026-11-16). Returns PARENT and, second, a function
   of a node of its document: the node that holds its text now, the node
   itself when it was not merged away, NIL when it was dropped (internal record of 2026-12-04)."
  (pd-check-edit parent 'pd-normalise-text)
  (let* ((doc (pn-document parent))
         (survivor (nth-value 1 (%pd-normalise-text doc (pn-live-index parent) '()))))
    (values parent
            (lambda (node)
              (let ((record (funcall survivor (pn-live-index node))))
                (and record (piece-node-at doc record)))))))

;;; ------------------------------------------------------------------
;;; A whole-document checkpoint (internal record of 2026-11-21: XQUF 3.0 §8.2.3's atomicity)
;;;
;;; An edit writes a piece document's columns IN PLACE (this file's head),
;;; so an editor that must leave no trace of a set of edits that failed
;;; part-way keeps the document as it was before the first: every column
;;; and table copied, the fresh-bytes buffer's fill pointer and every
;;; handle's index kept. Restoring writes them back, so the document, its
;;; handles (EQ, a retired one live again) and its readers are as they
;;; were. The builder's own rollback (PB-CHECKPOINT) covers a builder's
;;; appends; this covers any edit.

(defun %pd-checkpoint-value (value)
  "VALUE as a checkpoint keeps it: a vector (not a string) or a table
   copied, since an edit writes both in place — a table's list values
   copied too (%PD-APPEND-ATTRIBUTE NCONCs a late-attribute list); the
   shared empty tables and columns (PD-ENSURE-*), and anything else,
   themselves."
  (typecase value
    (hash-table
     (if (or (eq value *pd-empty-eq-table*) (eq value *pd-empty-eql-table*)
             (eq value *pd-empty-equal-table*))
         value
         (let ((copy (make-hash-table :test (hash-table-test value)
                                      :size (max 1 (hash-table-count value)))))
           (maphash (lambda (k v) (setf (gethash k copy) (if (consp v) (copy-list v) v))) value)
           copy)))
    (string value)
    (vector
     (cond ((or (eq value *pd-empty-cards*) (eq value *pd-empty-type-names*)) value)
           ((or (adjustable-array-p value) (array-has-fill-pointer-p value))
            (replace (make-array (length value) :element-type (array-element-type value)
                                                :adjustable t :fill-pointer (length value))
                     value))
           (t (copy-seq value))))
    (t value)))

(defun %pd-slot-accessor (slot)
  "The PD- reader of piece-document slot SLOT; its writer is (SETF reader)."
  (find-symbol (concatenate 'string "PD-" (symbol-name slot)) '#:cl-xml-vocabularies/dom))

(defun pd-checkpoint (doc)
  "A checkpoint of piece document DOC for PD-RESTORE: (DOC SLOTS HANDLES
   FRESH-FILL) — every slot of the record (RECORD-SLOT-NAMES, so a slot
   added later is kept too) as %PD-CHECKPOINT-VALUE keeps it, each handle
   with its index, the fresh-bytes buffer's fill pointer (its bytes are
   only ever appended). O(records)."
  (list doc
        (loop for slot in (cl-xml-vocabularies/records:record-slot-names 'piece-document)
              for accessor = (%pd-slot-accessor slot)
              collect (cons accessor (%pd-checkpoint-value (funcall accessor doc))))
        (loop for w across (pd-wrappers doc)
              when w collect (cons w (pn-index w)))
        (fill-pointer (aref (pd-buffers doc) 0))))

(defun pd-restore (checkpoint)
  "Write CHECKPOINT (PD-CHECKPOINT's) back into its document: every slot,
   every handle's index, the fresh-bytes buffer's fill pointer. Once."
  (destructuring-bind (doc slots handles fresh-fill) checkpoint
    (loop for (accessor . value) in slots
          do (funcall (fdefinition (list 'setf accessor)) value doc))
    (loop for (w . index) in handles do (setf (pn-index w) index))
    (setf (fill-pointer (aref (pd-buffers doc) 0)) fresh-fill)
    doc))

;;; ------------------------------------------------------------------
;;; Attributes (§4.9, measured: replace IN PLACE with a kind-6 revive
;;; arm, 38x the write throughput of append-and-clobber and no
;;; dead-record growth)

(defun %pd-attribute-records (doc element)
  (append (loop for a from (1+ element)
                  to (+ element (aref (pd-attr-counts doc) element))
                collect a)
          (copy-list (gethash element (pd-late-attributes doc)))))

(defun pd-set-attribute (element prefix local uri value)
  "Replace the same (uri, local) IN PLACE, reviving it if tombstoned;
   else append a new record. Never creates a duplicate — the clobber
   happens at WRITE time, so no reader pays for uniqueness (§4.9).
   Returns the attribute node."
  (pd-check-edit element 'pd-set-attribute)
  (let* ((doc (pn-document element))
         (i (pn-live-index element))
         (local (or local ""))
         (uri (or uri ""))
         (name-id (pd-intern-name doc prefix local uri))
         (hit (find-if (lambda (record)
                         (let ((name (aref (pd-qnames doc)
                                           (aref (pd-name-ids doc) record))))
                           (and name
                                (string= (second name) local)
                                (string= (third name) uri))))
                       (%pd-attribute-records doc i))))
    (multiple-value-bind (off len) (pd-append-fresh doc value)
      (cond
        (hit
         ;; The revive arm IS the entire fix for tombstone revival: the
         ;; scan matches through the name, which a tombstoned record
         ;; still carries, so without this the record would read as a
         ;; live attribute again without its kind ever changing back.
         (when (= 6 (aref (pd-kinds doc) hit))
           (journaled-setf doc (aref (pd-kinds doc) hit) 2)
           (decf (pd-tombstones doc)))
         ;; …and the handle comes back to life with it. pd-remove-
         ;; attribute stales the wrapper IN ITS SLOT rather than
         ;; dropping it, precisely so a revive is EQ-preserving: this
         ;; is the only observable difference between reviving a record
         ;; and appending a fresh one.
         (let ((w (aref (pd-wrappers doc) hit)))
           (when (and w (minusp (pn-index w)))
             (journaled-setf doc (pn-index w) hit)))
         (journaled-setf doc
               (aref (pd-name-ids doc) hit) name-id
               (aref (pd-content-buffers doc) hit) 0
               (aref (pd-content-offs doc) hit) off
               (aref (pd-content-lens doc) hit) len
               (aref (pd-content-strings doc) hit) nil)
         ;; No card entry: no new record and no structural change, so
         ;; the run stays contiguous and blittable.
         (piece-node-at doc hit))
        (t (%pd-append-attribute doc i name-id off len))))))

(defun %pd-append-attribute (doc element name-id off len)
  "A new attribute record on ELEMENT (an index of DOC) named NAME-ID, its
   value the fresh bytes OFF/LEN; its handle."
  (let ((record (pd-add-record doc 2 :parent element :name-id name-id
                                     :content-off off
                                     :content-len len)))
    ;; APPEND, not NCONC: an open edit set journals the list's old head, which
    ;; a NCONC would extend in place (internal record of 2026-12-05)
    (journaled-setf doc
                    (gethash element (pd-ensure-late-attributes doc))
                    (append (gethash element (pd-late-attributes doc)) (list record)))
    (pd-note-card doc element)
    (piece-node-at doc record)))

(defun pd-add-attribute (element prefix local uri value)
  "A NEW attribute on ELEMENT, even beside one of the same name — unlike
   PD-SET-ATTRIBUTE, which replaces that one in place. For an editor that
   applies several edits whose NET result has one attribute of a name, the
   one it is about to remove left in place meanwhile: XQUF 3.0 §8.2.3
   applies upd:insertAttributes before upd:delete, and `During processing of
   a pending update list, an XDM instance may temporarily violate a data
   model constraint'. The caller answers for the end state. Returns the
   attribute node."
  (pd-check-edit element 'pd-add-attribute)
  (let ((doc (pn-document element)))
    (multiple-value-bind (off len) (pd-append-fresh doc value)
      (%pd-append-attribute doc (pn-live-index element)
                            (pd-intern-name doc prefix (or local "") (or uri ""))
                            off len))))

(defun pd-carry-type (node source)
  "NODE, a record an edit has just made as a copy of SOURCE by name and
   string (PD-ADD-ATTRIBUTE), takes SOURCE's type annotation — or, SOURCE
   unvalidated, the is-id / is-idrefs sentinel it carries (NODE-ID-KIND).
   XQUF 3.0 §8.1.6 upd:insertAttributes: `attributes: Modified to add the
   nodes in $content' — the nodes, properties and all: an attribute that
   `validate strict' typed xs:ID is an ID where it lands (QT4
   removeType-valskip-repnode-005), one copied under construction preserve
   an IDREF (-ins-013). 2026-10-24."
  (let ((annotation (type-annotation source)))
    (cond ((not (equal annotation (default-type-annotation source)))
           (annotate-piece-node node (car annotation) (cdr annotation)))
          ((node-id-kind source)
           (mark-piece-node-id-kind node (node-id-kind source))))
    node))

(defun pd-isolate-namespace-scope (element bindings)
  "Make ELEMENT, a piece element, a scope ROOT that declares BINDINGS,
   ((PREFIX . URI) …): its in-scope namespaces are then BINDINGS with what
   its own name implies, and none an ancestor holds (%PB-MARK-SCOPE-ROOT,
   the mark a no-inherit copy takes). A declaration ELEMENT already carries
   for a prefix stands (PUSH-NS-DECLARATION, first wins); the xml prefix is
   never declared. A piece tree derives an element's scope from its
   ancestors, so this is how an edit says that ELEMENT keeps the namespaces
   it had and takes none from where it now is: XQUF 3.0 §8.2.3 propagates
   the bindings an update marks only `If $inherit-namespaces is true'.
   2026-10-24."
  (pd-check-edit element 'pd-isolate-namespace-scope)
  (let ((doc (pn-document element))
        (i (pn-live-index element)))
    (dolist (binding bindings)
      (unless (string= (car binding) "xml")
        (push-ns-declaration doc i binding)))
    (%pb-mark-scope-root doc i)
    element))

(defun pd-remove-attribute (element attribute)
  "Tombstone (kind = 6). No card entry — the run stays contiguous, and
   every index scan that could meet the record tests for a kind it no
   longer has."
  (pd-check-edit element 'pd-remove-attribute)
  (let* ((doc (pn-document element))
         (a (pn-live-index attribute)))
    (when (/= 6 (aref (pd-kinds doc) a))
      (journaled-setf doc
                      (aref (pd-kinds doc) a) 6
                      (aref (pd-content-strings doc) a) nil)
      (incf (pd-tombstones doc))
      ;; §4.9's @tombstone-accessor clarification: reaching an accessor on a tombstone means
      ;; a handle to a REMOVED attribute is being read, which is §4.8's
      ;; stale-handle case — signalling is preferred. Marking the
      ;; wrapper is how every accessor gets that for free; the
      ;; alternative, a kind test inside pn-name, would put a branch on
      ;; local-name, which the attribute axis and node-test-matches-p
      ;; both sit on. The wrapper stays in its slot so a revive can
      ;; restore it and keep EQ (see pd-set-attribute).
      (let ((w (aref (pd-wrappers doc) a)))
        (when w (journaled-setf doc (pn-index w) -1)))
      (when (and (piece-node-p attribute) (not (minusp (pn-index attribute))))
        (journaled-setf doc (pn-index attribute) -1)))
    nil))

;;; ------------------------------------------------------------------
;;; Content repoint (§4.9 @content-repoint, §14bis.9)

(defun pd-set-content (node string &optional (normalise t))
  "Write STRING to the fresh buffer and repoint NODE's (buffer, off,
   len). No structure changes and no card entry — the cheapest edit in
   the design. Empty content deletes a TEXT node, and only text:
   `<!---->` is well-formed, so a comment, a PI's data and an
   attribute's value may all be empty (§14bis.9). NORMALISE NIL defers
   that deletion, and the merge of the text it leaves adjacent, to
   PD-NORMALISE-TEXT (%PD-SPLICE): the text node stays in its place,
   empty, so a later edit of the same set still finds it there (XQUF 3.0
   §8.2.3; internal record of 2026-12-03)."
  (pd-check-edit node 'pd-set-content)
  (let* ((doc (pn-document node))
         (i (pn-live-index node))
         (kind (aref (pd-kinds doc) i))
         (string (or string "")))
    (cond
      ((and normalise (= kind 3) (zerop (length string)))
       (let ((parent (aref (pd-parents doc) i)))
         (unless (= parent -1)
           (%pd-splice (piece-node-at doc parent) '()
                       (position i (%pd-children doc parent)) 1
                       'pd-set-content))
         nil))
      (t
       (multiple-value-bind (off len) (pd-append-fresh doc string)
         (journaled-setf doc
               (aref (pd-content-buffers doc) i) 0
               (aref (pd-content-offs doc) i) off
               (aref (pd-content-lens doc) i) len
               (aref (pd-content-strings doc) i) nil))
       node))))

;;; ------------------------------------------------------------------
;;; Renaming (XQUF 3.0 §8.1.11 upd:rename; docs/backlog/xquery-update.xhtml)

(defun %pd-bind-namespace (doc element prefix uri &optional declare)
  "Make PREFIX resolve to URI at ELEMENT (a piece node of DOC): nothing
   when it does already, else a declaration on ELEMENT itself
   (PUSH-NS-DECLARATION, first wins), by DECLARE when given, a function of
   ELEMENT, PREFIX and URI (BIND-NAMESPACE). URI \"\" with PREFIX \"\" is the
   undeclaration of the default namespace. A declaration ELEMENT already
   carries for PREFIX is not replaced: the update facility refuses every
   rename that would rebind one (XUDY0023) before it reaches here — except
   an element renamed into no namespace under its OWN default declaration,
   which keeps the declaration (docs/backlog/xquery-update.xhtml)."
  (unless (equal (or (namespace-uri-for-prefix element prefix) "") uri)
    (if declare
        (funcall declare element prefix uri)
        (push-ns-declaration doc (pn-live-index element) (cons prefix uri)))))

(defun pd-keep-default-namespace (element default)
  "Declare on ELEMENT, a piece element, the default namespace DEFAULT — \"\"
   undeclares it — unless ELEMENT declares one itself (PUSH-NS-DECLARATION,
   first wins): ELEMENT keeps that default whatever its parent comes to
   bind. A piece tree derives an element's scope from its ancestors, so this
   is how a default binding created on a parent is kept from its children:
   XQUF 3.0 §8.2.7 upd:propagateNamespace propagates a binding whose
   `$prefix as xs:NCName' — never the empty prefix — and F&O 4.0 fn:update
   gives a renamed element's in-scope namespaces `a binding for the prefix and
   the namespace URI of its new name', its children none (internal record of 2026-11-30: QT4
   namespace-errors-q16, fn-update-xquf-namespace-errors-q16). For an
   element being built (a piece builder's) as well as an edited one."
  (push-ns-declaration (pn-document element) (pn-live-index element) (cons "" default))
  element)

(defun %pd-keep-namespaces (doc element before prefix)
  "Keep in scope at ELEMENT (a piece node of DOC, just renamed to a name
   written with PREFIX) every binding of BEFORE, its in-scope namespaces
   before the rename, that the rename does not itself change: each is
   declared on ELEMENT where it no longer resolves (PUSH-NS-DECLARATION) —
   a binding only the old name implied. PREFIX's own is the new name's
   to settle (XQUF 3.0 §8.1.11 adds it, or removes the empty prefix's),
   so it is left to %PD-BIND-NAMESPACE. The empty prefix's UNDECLARATION
   (\"\" . \"\") is a binding too: a no-namespace element renamed into a
   prefix keeps its default undeclared."
  (loop for (p . u) in before
        unless (or (equal p prefix)
                   (equal (or (namespace-uri-for-prefix element p) "") u))
          do (push-ns-declaration doc (pn-live-index element) (cons p u))))

(defun pd-rename (node prefix local uri)
  "upd:rename's effect (XQUF 3.0 §8.1.11): NODE, an element, attribute or
   processing instruction, is named {URI}LOCAL written with PREFIX. `The
   namespaces property of $target is modified to add a namespace binding
   derived from $newName, if this binding did not already exist' — for an
   attribute `the namespaces property of parent($target)' — and `If
   $newname has no prefix and no namespace URI, the namespaces property of
   $target is modified by removing the binding (if any) for the empty
   prefix'. A processing instruction's name is its target, LOCAL. No
   structure changes and no card entry: the name is one column.

   Those are the ONLY changes to an element's namespaces property: every
   other binding in scope before the rename is in scope after it, on the
   element and so on what inherits from it. A binding the old NAME alone
   implied (a constructed or copied element's own prefix, which the piece
   reader derives from the name, IN-SCOPE-NAMESPACE-BINDINGS) is declared
   on the element first (%PD-KEEP-NAMESPACES), as XQUF 3.0 §5.6 has a copy
   keep them: `all in-scope-namespaces of the original element are
   retained in the new copy'. Until internal record of 2026-11-22 (decision of 2026-11-22) a renamed
   copy dropped its old prefix's binding, from itself and its
   descendants (QT4 upd-transform-with-021, id-rename-expr-033, -059)."
  (pd-check-edit node 'pd-rename)
  (let* ((doc (pn-document node))
         (i (pn-live-index node))
         (prefix (or prefix ""))
         (uri (or uri ""))
         (before (and (eq (node-type node) :element) (in-scope-namespace-bindings node))))
    (journaled-setf doc (aref (pd-name-ids doc) i) (pd-intern-name doc prefix local uri))
    (case (node-type node)
      (:element
       (%pd-keep-namespaces doc node before prefix)
       (%pd-bind-namespace doc node prefix uri))
      (:attribute
       (let ((parent (parent-node node)))
         (when (and parent (plusp (length prefix)))
           (%pd-bind-namespace doc parent prefix uri)))))
    node))

;;; ------------------------------------------------------------------
;;; The two flags (§4.3, §6.8)

(defun pd-run-dirty-p (node)
  "Does any recorded edit fall inside NODE's record run? NIL means the
   run is contiguous and blittable at full speed. Accepts any node, the
   document node included — its run is [0, record-count) (§14bis.8)."
  (pd-run-dirty-index-p (pn-document node) (pn-live-index node)))

(defun pd-edited-p (node)
  "Has this document any edit layer at all? EXACT, not sticky
   (§14bis.2): three O(1) terms, recomputed. So reviving the last
   tombstone on an otherwise-unedited document returns it to NIL, and
   §6.8's order-by-index guard is RECOVERABLE rather than forfeited for
   the life of the document."
  (let ((doc (pn-document node)))
    (or (plusp (fill-pointer (pd-cards doc)))
        (> (pd-record-count doc) (pd-nursery-start doc))
        (plusp (pd-tombstones doc)))))

;;; ------------------------------------------------------------------
;;; Entering edit mode (§4.2)

(defun pd-from-scaffold (node)
  "Enter edit mode: one whole-document blit of a scaffold into a fresh
   piece-document whose columns are PRIVATE — O(records), no content
   copied, the scaffold's buffers adopted rather than duplicated. A
   piece node is already editable and is returned unchanged."
  (if (piece-node-p node)
      node
      (let* ((builder (make-piece-builder))
             (doc (pb-document builder))
             (root (piece-builder-root builder)))
        (%pd-append-with-carriage
         builder
         (if (eq :document (node-type node)) (child-nodes node) (list node))
         root)
        ;; Everything blitted is BASE; the nursery starts here.
        (setf (pd-nursery-start doc) (pd-record-count doc))
        root)))

;;; ------------------------------------------------------------------
;;; Regional collection (§4.7)
;;;
;;; The layout is FRACTAL — a run is document-shaped — so collection
;;; acts on a run, not on the pool. Rebuild blits ONE run by LINKS into
;;; a fresh contiguous block at the end of the columns and splices it
;;; in; that run is clean again while its ancestors stay dirty until
;;; they are rebuilt in turn.

(defun %pd-count-tombstones (doc element)
  (let ((n 0))
    (loop for a from (1+ element)
            to (+ element (aref (pd-attr-counts doc) element))
          when (= 6 (aref (pd-kinds doc) a)) do (incf n))
    (dolist (r (gethash element (pd-late-attributes doc)) n)
      (when (= 6 (aref (pd-kinds doc) r)) (incf n)))))

(defun %pd-rekey (doc old new)
  "Move the index-keyed side tables a rebuild carries (§6.4).
   late-attributes is deliberately absent: the new block is index-clean,
   so late attributes DISSOLVE into the contiguous attribute range."
  (let ((ns (gethash old (pd-ns-declarations doc))))
    (when ns
      (setf (gethash new (pd-ensure-ns-declarations doc)) (copy-alist ns))))
  (when (gethash old (pd-raw-text doc))
    (setf (gethash new (pd-ensure-raw-text doc)) t))
  (when (gethash old (pd-cdata-text doc))
    (setf (gethash new (pd-ensure-cdata-text doc)) t))
  ;; the mark's VALUE moves: T (a boundary) or :LOCAL (own bindings only)
  (let ((mark (gethash old (pd-non-inheriting doc))))
    (when mark
      (setf (gethash new (pd-ensure-non-inheriting doc)) mark)))
  (let ((ids (pd-type-ids doc)))
    ;; a type of its own, or the mark that keeps an element xs:untyped
    ;; in a tree whose elements default to another (2026-10-08)
    (when (and ids (< old (length ids))
               (or (plusp (aref ids old))
                   (= (aref ids old) +untyped-element-type-id+)))
      (setf ids (%pd-type-ids-covering doc (max (length ids) (pd-record-count doc))))
      (setf (aref ids new) (aref ids old)))))

(defun %pd-copy-record (doc old &optional (parent -1))
  (let ((new (pd-add-record doc (aref (pd-kinds doc) old)
                            :parent parent
                            :name-id (aref (pd-name-ids doc) old)
                            :content-buffer (aref (pd-content-buffers doc) old)
                            :content-off (aref (pd-content-offs doc) old)
                            :content-len (aref (pd-content-lens doc) old))))
    (setf (aref (pd-content-strings doc) new)
          (aref (pd-content-strings doc) old))
    (%pd-rekey doc old new)
    new))

(defun %pd-rebuild-copy (doc node map)
  "Copy NODE's LOGICAL subtree into fresh records in pre-order —
   element, its LIVE attributes, then its children — so the block is
   index-clean: attributes contiguous, attr-counts recomputed, late
   attributes and surviving tombstones dissolved.

   Returns (values new-index tombstones-dropped)."
  (let* ((old (pn-index node))
         (kind (aref (pd-kinds doc) old))
         (new (%pd-copy-record doc old))
         (dropped 0))
    (setf (gethash old map) new)
    (when (= kind 1)
      ;; the RECORDS: ATTRIBUTES would add what a schema gives a typed element
      ;; by default, made at each reading and stored nowhere (internal record of 2026-12-04)
      (let ((attributes (pn-attributes node)))
        (incf dropped (%pd-count-tombstones doc old))
        (setf (aref (pd-attr-counts doc) new) (length attributes))
        (dolist (a attributes)
          (let* ((oa (pn-index a))
                 (na (%pd-copy-record doc oa new)))
            (setf (gethash oa map) na)))))
    (let ((previous -1))
      (dolist (child (child-nodes node))
        (multiple-value-bind (nc d) (%pd-rebuild-copy doc child map)
          (incf dropped d)
          (setf (aref (pd-parents doc) nc) new)
          (if (= previous -1)
              (setf (aref (pd-first-children doc) new) nc)
              (setf (aref (pd-next-siblings doc) previous) nc))
          (setf previous nc))))
    (values new dropped)))

(defun %pd-drop-cards (doc map)
  "Drop card entries by LOGICAL subtree membership — the domain of the
   old->new map — not by the physical interval, which does not contain
   a nursery descendant's index (§4.7's correction)."
  (let* ((cards (pd-cards doc))
         (kept (loop for k from 0 below (fill-pointer cards)
                     for v = (aref cards k)
                     unless (nth-value 1 (gethash v map)) collect v)))
    (setf (fill-pointer cards) 0)
    (dolist (v kept) (vector-push-extend v cards))))

(defun %pd-retire-wrappers (doc retired map forward)
  "Visit the old block's wrappers — ALWAYS (§4.7 step 4). With
   forwarding a live wrapper is repointed and placed at its new index
   (EQ preserved); otherwise it is marked -1 and every accessor on it
   signals `stale-node` (§14bis.7). pn-document is never touched
   (§14bis.1)."
  (dolist (i retired)
    (let ((w (aref (pd-wrappers doc) i)))
      (when w
        (setf (aref (pd-wrappers doc) i) nil)
        (let ((new (gethash i map)))
          (if (and forward new)
              (setf (pn-index w) new
                    (aref (pd-wrappers doc) new) w)
              (setf (pn-index w) -1)))))))

(defun pd-rebuild (node &key forward)
  "Regional collection of ONE run into a fresh contiguous block,
   spliced in. Returns (values new-node old->new-map), the map being a
   FUNCTION total on the rebuilt run's logical subtree and NIL outside
   it. The whole-document case is (pd-rebuild root :forward t) — there
   is deliberately no separate \"flatten\" entity.

   §14bis.1: the block is appended to the SAME document, root case
   included; a rebuild never changes the document.

   Refused while an edit set is open (EDIT-INSIDE-EDIT-SET): the set's
   journal addresses records by index, which a rebuild moves (internal record of 2026-12-05)."
  (when *edit-set* (error 'edit-inside-edit-set :node node :operation 'pd-rebuild))
  (pd-check-edit node 'pd-rebuild)
  (let* ((doc (pn-document node))
         (old (pn-live-index node))
         (root-case (zerop (aref (pd-kinds doc) old)))
         (base (pd-record-count doc))
         (map (make-hash-table))
         (dropped 0)
         (new-top nil))
    (cond
      (root-case
       ;; The document RECORD stays at index 0 — document-element and
       ;; the wrapper the caller holds both address it there — so only
       ;; its children are re-blitted.
       (setf (gethash 0 map) 0)
       (let ((previous -1))
         (dolist (child (child-nodes node))
           (multiple-value-bind (nc d) (%pd-rebuild-copy doc child map)
             (incf dropped d)
             (setf (aref (pd-parents doc) nc) 0)
             (if (= previous -1)
                 (setf (aref (pd-first-children doc) 0) nc)
                 (setf (aref (pd-next-siblings doc) previous) nc))
             (setf previous nc)))
         (when (= previous -1)
           (setf (aref (pd-first-children doc) 0) -1))))
      (t
       (multiple-value-setq (new-top dropped) (%pd-rebuild-copy doc node map))))
    ;; The block was laid down in pre-order, so its run-ends are known.
    (when (> (pd-record-count doc) base)
      (pd-fill-run-ends doc base (pd-record-count doc)))
    (unless root-case
      ;; The splice is DIRECTIONAL: it writes the PARENT's first-child
      ;; link, or the previous sibling's next-link (§4.6.1).
      (let ((parent (aref (pd-parents doc) old)))
        (if (= parent -1)
            (setf (aref (pd-parents doc) new-top) -1)
            (progn
              (%pd-set-children doc parent
                                (substitute new-top old (%pd-children doc parent)))
              (pd-note-card doc parent)))))
    (%pd-drop-cards doc map)
    (if root-case
        ;; Every live record is now freshly built: no cards, no
        ;; tombstones, and the nursery starts over. Index order is
        ;; document order again (§6.8).
        (setf (fill-pointer (pd-cards doc)) 0
              (pd-tombstones doc) 0
              (pd-nursery-start doc) (pd-record-count doc))
        (setf (pd-tombstones doc) (max 0 (- (pd-tombstones doc) dropped))))
    (%pd-retire-wrappers doc
                         (if root-case
                             (loop for i from 1 below base collect i)
                             (loop for k being the hash-keys of map collect k))
                         map forward)
    (values (piece-node-at doc (if root-case 0 new-top))
            (lambda (index) (gethash index map)))))

;;; ------------------------------------------------------------------
;;; The first consumer: the XSLT static pass as a filtered blit (§8.1)

(defun %pb-filtered-attributes (builder element attribute-fn)
  "Apply ATTRIBUTE-FN to each of ELEMENT's attributes in SOURCE order,
   then write pass-throughs BEFORE rewrites.

   §5's correction: a REWRITTEN name beats a pass-through of the same
   (uri, local) on the same element IN EITHER ORDER. attribute-fn runs
   in source order over pb-add-attribute, whose rule is last-wins, so
   ordering by kind rather than by arrival is what reproduces the
   pinned answer when the shadow attribute comes first.

   Each written record takes its SOURCE attribute's type annotation
   (%PB-CARRY-ANNOTATION, the rule every other copy path uses) — the
   filtered blit is what xsl:strip-space runs over a validated source,
   and until 2026-09-06 it wrote bare records, so a strictly validated
   GEDCOM lost every annotation the moment the stylesheet declared
   strip-space (XSLT30TS validation-0201: `element(*, DateType)' false
   on a Date the environment had validated)."
  (let ((pass '())
        (rewritten '()))
    (dolist (a (attributes element))
      (let ((result (if attribute-fn
                        (funcall attribute-fn element a)
                        (list (piece-copy-prefix a) (local-name a)
                              (namespace-uri a) (string-value a)))))
        (when result
          (destructuring-bind (prefix local uri value) result
            (if (and (equal local (local-name a))
                     (equal (or uri "") (or (namespace-uri a) "")))
                (push (cons (list prefix local uri value) a) pass)
                (push (cons (list prefix local uri value) a) rewritten))))))
    (flet ((write-all (specs)
             (dolist (entry (nreverse specs))
               (let ((record (apply #'pb-add-attribute builder (car entry))))
                 (%pb-carry-annotation builder record (cdr entry))))))
      (write-all pass)
      (write-all rewritten))))

(defun emptied-whitespace-node-p (node)
  "Is NODE a whitespace text node schema validation marked insignificant
   (MARK-PIECE-NODE-INSIGNIFICANT / MARK-SLICE-NODE-INSIGNIFICANT, schema-
   aware arc 6d), in either backend? XDM 3.1 const-psvi-text empties it
   and const-infoset-text discards an empty text node, so a copy of its
   tree holds no such node: PB-BLIT-TEXT answered this for slices; the
   piece arm of %PB-FILTERED-NODE asks it here (streamable-019, a
   validation=\"strict\" source whose position() counted the whitespace
   between elements, 2026-10-06)."
  (cond ((slice-node-p node) (slice-node-insignificant-p node))
        ((piece-node-p node) (%pn-insignificant-p (pn-document node) (pn-index node)))))

(defun emptied-whitespace-present-p (node)
  "Does NODE's document hold any whitespace text node validation marked
   insignificant (EMPTIED-WHITESPACE-NODE-P), in either backend? One scan
   of the type-ids column, which only a validated document has: the
   test a caller makes before paying for a rebuild that drops them."
  (let ((ids (cond ((piece-node-p node) (pd-type-ids (pn-document node)))
                   ((slice-node-p node) (sd-type-ids (sn-document node))))))
    (and ids (find +insignificant-whitespace-type-id+ ids) t)))

(defun %pb-filtered-node (builder node keep-p attribute-fn inherited)
  (ecase (node-type node)
    (:document
     (dolist (child (child-nodes node))
       (%pb-filtered-node builder child keep-p attribute-fn inherited)))
    (:element
     ;; A NIL keep-p omits the whole RUN — descendants are never
     ;; visited, so neither hook is called below an omitted element.
     (when (or (null keep-p) (funcall keep-p node))
       (let ((record (pb-start-element builder (piece-copy-prefix node)
                                       (local-name node) (namespace-uri node))))
         ;; The copy keeps the source's type annotation and is-id mark
         ;; (see %PB-FILTERED-ATTRIBUTES for the case that found it).
         (%pb-carry-annotation builder record node))
       (let ((scope (%pb-declare-carriage builder node inherited)))
         (%pb-filtered-attributes builder node attribute-fn)
         (dolist (child (child-nodes node))
           (%pb-filtered-node builder child keep-p attribute-fn scope)))
       (pb-end-element builder)))
    ;; Text records inside kept runs are blitted unchanged — pb-blit-
    ;; text references the scaffold's buffer rather than materialising
    ;; the string. KEEP-P is consulted for text too (2026-08-19): the
    ;; XSLT source-tree strip (xsl:strip-space) is exactly a decision
    ;; per whitespace-only text node, and it was the last reason the
    ;; transform copied its SOURCE into STP. An element-only KEEP-P is
    ;; unchanged by this — a hook that ignores text answers T for it.
    (:text (when (and (or (null keep-p) (funcall keep-p node))
                      (not (emptied-whitespace-node-p node)))
             (if (slice-node-p node)
                 (pb-blit-text builder node)
                 (pb-append-text builder (string-value node)))))
    (:comment (pb-append-comment builder (string-value node)))
    (:processing-instruction
     (pb-append-processing-instruction builder (or (local-name node) "")
                                       (string-value node)))
    ((:attribute :namespace) nil)))

(defun %pb-declare-carriage (builder source inherited)
  "Declare on the OPEN element every in-scope binding of SOURCE that
   INHERITED does not already provide — own prefix included, for the
   reason given above %pd-carry-namespaces-into — plus §14bis.4's
   undeclaration arm. Returns the scope now in force."
  (let ((in-scope (in-scope-namespace-bindings source)))
    (dolist (binding in-scope)
      (unless (equal (cdr (assoc (car binding) inherited :test #'string=))
                     (cdr binding))
        (pb-declare-namespace builder (car binding) (cdr binding) :errorp nil)))
    (let ((source-default (or (cdr (assoc "" in-scope :test #'string=)) ""))
          (inherited-default (or (cdr (assoc "" inherited :test #'string=)) "")))
      (if (and (string= source-default "") (plusp (length inherited-default)))
          (progn (pb-declare-namespace builder "" "" :errorp nil)
                 (cons (cons "" "") in-scope))
          in-scope))))

(defun pb-filtered-blit (builder node &key keep-p attribute-fn)
  "pb-blit with a per-element keep decision and an attribute rewrite
   hook — the shape the XSLT static pass needs (§8.1), which retires
   commit 42935e9's re-parse into STP and the mid-compile switch to
   another tree family.

   KEEP-P (node) -> boolean, called for ELEMENTS and TEXT; NIL omits
   the node — a whole run for an element, one record for text.
   ATTRIBUTE-FN (element attribute) -> (prefix local uri value), or NIL
   to drop the attribute."
  (%pb-filtered-node builder node keep-p attribute-fn nil)
  builder)
