;;;; piece.lisp — the piece-table RESULT document (scaffold-mutation-spec.md §4;
;;;; an undeclared § here is that document's).
;;;;
;;;; The port of the Swift piece table (narrative/piece-table-2026-08):
;;;; the output twin of scaffold.lisp. Where the scaffold is a parse-
;;;; side, read-only map over source octets, this is built
;;;; incrementally by the XSLT engine as its result sink. Three
;;;; properties are the point:
;;;;
;;;;  - NAMES ARE INTERNED ONCE. A result has thousands of nodes and a
;;;;    few dozen distinct names; each record carries an index into one
;;;;    name table. Low entropy made cheap.
;;;;  - CONTENT IS SLICES over registered buffers. Freshly computed
;;;;    text goes to an append-only octet buffer; a subtree copied from
;;;;    a scaffold source is a run of records whose slices point at the
;;;;    SCAFFOLD'S buffers — the structural blit: xsl:copy-of without
;;;;    copying a byte of content.
;;;;  - THE RESULT IS NAVIGATOR-READABLE. A piece-node answers the same
;;;;    generics every other backend answers, so the next pipeline
;;;;    stage can consume a transform's output with no serialise and no
;;;;    reparse between the stages.
;;;;
;;;; Four defects the Swift build paid for are carried over as design
;;;; facts rather than rediscovered: the attribute-range trap when an
;;;; element has no attributes yet; the LATE-ATTRIBUTE recovery (both
;;;; engines accept an attribute after children, 1.0-style, and the
;;;; oracle's answer has the late attribute winning); namespace
;;;; declarations are LAST-wins per prefix; and a generic-walk copy
;;;; carries namespace nodes exactly the way the tree copy does — no
;;;; more, no less — because the mode differential compares bytes.

(in-package #:cl-xml-vocabularies/dom)

;;; THE SIDE TABLES ARE LAZY. A piece document has six hash tables —
;;; scaffold registrations, name ids, namespace declarations, late
;;; attributes, non-inheriting marks, type-name ids — and a fresh
;;; document with all six was measured at 3.0 KB against 0.5 KB for
;;; the STP result-tree fragment it is meant to replace (2026-08-18).
;;; Most piece documents are small temporary trees that write to none
;;; of them. So each slot starts as a SHARED, NEVER-WRITTEN empty table
;;; of the right test: every reader keeps its plain GETHASH (an empty
;;; table answers NIL), and the write sites go through the
;;; PD-ENSURE-<table> functions below, which install a real table on
;;; first write. A drift guard asserts the shared tables stay empty —
;;; a writer that bypasses ENSURE would corrupt every document at
;;; once, which is exactly the kind of failure that must be loud.

(defvar *pd-empty-eq-table* (make-hash-table :test 'eq))
(defvar *pd-empty-eql-table* (make-hash-table :test 'eql))
(defvar *pd-empty-equal-table* (make-hash-table :test 'equal))

;;; Two COLUMNS take the same shape (internal record of 2026-11-25, decision of 2026-11-24): CARDS,
;;; written only by an edit, and TYPE-NAMES, written only by a validator,
;;; which every fresh document allocated and almost none writes (176 bytes
;;; of a parentless constructed node's 2.7 KB). Each starts as a shared,
;;; never-written vector; PD-ENSURE-CARDS and PD-ENSURE-TYPE-NAMES install a
;;; document's own on its first write, and the drift guard asserts these
;;; stay as made.
(defvar *pd-empty-cards* (make-array 0 :element-type 'fixnum :adjustable t :fill-pointer 0))

(defvar *pd-empty-type-names* (make-array 1 :adjustable t :fill-pointer 1 :initial-element nil))

(defun pd-shared-empty-tables-clean-p ()
  "T iff no writer has bypassed PD-ENSURE-*. Consulted by the gate."
  (and (zerop (hash-table-count *pd-empty-eq-table*))
       (zerop (hash-table-count *pd-empty-eql-table*))
       (zerop (hash-table-count *pd-empty-equal-table*))
       (zerop (fill-pointer *pd-empty-cards*))
       (= 1 (fill-pointer *pd-empty-type-names*))
       (null (aref *pd-empty-type-names* 0))))

;; A RECORD (src/records): DEFSTRUCT in release, layout-stable under
;; :cl-xml-vocabularies-dev-records, so a slot change here no longer
;; means restarting the image (CLAUDE.md's 2026-08-17 incident was this
;; struct). Copy with COPY-PIECE-DOCUMENT, never COPY-STRUCTURE — in dev
;; mode that would share the slot table between copy and original.
(cl-xml-vocabularies/records:define-record (piece-document (:conc-name pd-))
  ;; See *DOCUMENT-CREATION-COUNTER* (scaffold.lisp): the tree's place
  ;; in creation order, the tie-break DOCUMENT-ORDER-LESSP uses across
  ;; trees — a union of two temporary trees answers the older first.
  (creation-order (incf *document-creation-counter*) :type fixnum)
  ;; What a TOP-LEVEL node (a record whose parent is record 0) answers
  ;; as its parent, other than record 0 itself, which is NIL here. ONE
  ;; slot for two states that never meet, so that PARENT-NODE pays one
  ;; read at record 0 for a document that is neither (internal record of 2026-11-26), as it
  ;; did before the mount:
  ;;   :DETACHED  record 0 is a CONTAINER, not a document node the
  ;;     top-level nodes belong to: a sequence constructor evaluated under
  ;;     `as=` yields PARENTLESS nodes (XSLT 3.0 §9.4 — the items
  ;;     themselves, not a temporary tree), and the sequence sink builds
  ;;     each of them in a piece document of its own. PARENT-NODE answers
  ;;     NIL for a node whose parent record is 0 here, so ROOT is the node
  ;;     itself, `..` is empty and XSLT 3.0 §5.5.3's child-or-top rule
  ;;     applies (XSLT30TS match-215/233/274/275). Set by the sink
  ;;     (PD-DETACHED-TOP-P), never by a parse. 2026-09-05.
  ;;   a NODE  the node this document is MOUNTED at (internal record of 2026-11-26, decision
  ;;     918): a lazy assembly's part, built alone, answers as though it
  ;;     stood where its xi:include stands in the assembly's skeleton —
  ;;     PARENT-NODE of a record whose parent is the document is the
  ;;     include's parent, so fn:root and the ancestor axes reach the
  ;;     skeleton, and document order places the part's nodes at the
  ;;     include (%MOUNTED-ORDER). Set by MOUNT-PIECE-DOCUMENT (PD-MOUNT),
  ;;     never by a parse or a builder.
  (top nil)
  ;; The edit operations this document has taken, counted by
  ;; PD-CHECK-EDIT, the door every one passes (mutation.lisp) — content
  ;; repoints included, which PD-EDITED-P cannot see, and exact for a
  ;; document a builder made, whose NURSERY-START stays 0 (internal record of 2026-11-26: a
  ;; lazy assembly writes out an edited part before evicting it).
  (edits 0 :type fixnum)
  ;; Buffer 0 is the fresh-bytes buffer; others are registered from
  ;; scaffold sources at first blit. Registration copies nothing —
  ;; the scaffold never mutates after its scan.
  (buffers (let ((v (make-array 1 :adjustable t :fill-pointer 1)))
             (setf (aref v 0)
                   (make-array 0 :element-type '(unsigned-byte 8)
                                 :adjustable t :fill-pointer 0))
             v))
  (registered *pd-empty-eq-table*)
  ;; One entry per DISTINCT name: (prefix local uri) — prefix and uri
  ;; may be NIL. Index 0 is the no-name sentinel.
  (qnames (let ((v (make-array 1 :adjustable t :fill-pointer 1)))
            (setf (aref v 0) nil)
            v))
  (qname-ids *pd-empty-equal-table*)
  ;; PD-INTERN-NAME's DIRECT-MAPPED CACHE (internal record of 2026-11-30, decision of 2026-11-30): NIL
  ;; until the first name, then +PD-NAME-CACHE-SLOTS+ fixnum ids (0 empty),
  ;; a slot chosen by cheap features of the local name and verified against
  ;; the id's own QNAMES entry — the model %INTERN-NAME-SLICE's. A copy
  ;; sharing it is safe: a slot is only ever a candidate, checked against
  ;; the reading document's own QNAMES.
  (name-cache nil)
  ;; THE SYMBOL COLUMN, parallel to QNAMES — a name's (URI, local) pair
  ;; as a symbol homed in the namespace's package, EQ across documents
  ;; and EQ to the same name resolved from a stylesheet.
  ;;
  ;; The scaffold has carried this since names were interned there; a
  ;; piece document did not, so every name test against a piece-backed
  ;; source fell to the string comparison. That is the SLOW path, and
  ;; it is the path a multi-stage pipeline takes at every stage after
  ;; the first — stage B reading stage A's records is precisely the
  ;; case the piece pipeline exists for, and it was giving up the
  ;; optimisation the scaffold source had just been given.
  ;;
  ;; Cheaper here than in the scaffold: QNAMES is ALREADY one entry per
  ;; distinct name, so the symbol is computed once per NAME at intern
  ;; time — never on the read path, so no reader writes.
  ;;
  ;; Two qname ids can share one symbol: QNAMES keys on (prefix, local,
  ;; uri) while identity is (uri, local), so `w:p` and `foo:p` bound to
  ;; one namespace are two entries and one symbol. That is correct —
  ;; the prefix is serialisation, not identity.
  (name-symbols (let ((v (make-array 1 :adjustable t :fill-pointer 1)))
                  (setf (aref v 0) nil)
                  v))
  ;; Parallel record arrays; index = record id = document order
  ;; (modulo late attributes, which ride a side table).
  (kinds (make-array 0 :element-type '(unsigned-byte 8)
                       :adjustable t :fill-pointer 0))
  ;; the record-index columns: RECORD-INDEX's width (internal record of 2026-12-08)
  (parents (make-record-index-column) :type record-index-vector)
  (next-siblings (make-record-index-column) :type record-index-vector)
  ;; STORED here, though the parsed scaffold derives its first child
  ;; (SD-FIRST-CHILD; internal record of 2026-12-08, decision of 2026-12-08): a piece record's first
  ;; child is not always the record after its attributes. A late attribute
  ;; (PB-ADD-ATTRIBUTE after children) and a nursery record arrive out of
  ;; order, and mutation (mutation.lisp) relinks children in place, so
  ;; i + 1 + attr-count names no child. Every PD-FIRST-CHILDREN read reads
  ;; this column.
  (first-children (make-record-index-column) :type record-index-vector)
  (attr-counts (make-record-index-column) :type record-index-vector)
  (name-ids (make-i32) :type i32vec)
  (content-buffers (make-i32) :type i32vec)
  (content-offs (make-i32) :type i32vec)
  (content-lens (make-i32) :type i32vec)
  ;; The RUN-END column (mutation substrate, spec §4.1): run-end(i) is
  ;; the index one past the last record of i's contiguous run. It used
  ;; to be DERIVED by walking parent links to a next-sibling, which is
  ;; correct only while the links are pristine — spec §4.4's worked
  ;; example is a CLEAN sibling whose derived end swallows the record
  ;; an in-place insertion appended elsewhere. Storing it makes the end
  ;; O(1), makes it right for nursery records (whose derived end would
  ;; walk backwards into base indices), and is what pd-run-dirty-p
  ;; needs for its own correctness. The document record (kind 0) is not
  ;; in the column: its run is always [0, record-count) — see pd-run-end.
  (run-ends (make-record-index-column) :type record-index-vector)
  ;; xmlns declarations, only where made: record → alist in
  ;; declaration order, updated in place (LAST wins per prefix).
  (ns-declarations *pd-empty-eql-table*)
  ;; Attributes that arrived AFTER the element's children — records
  ;; that cannot join the contiguous run. XSLT calls this XTDE0410,
  ;; but the tree builder recovers (STP replaces/accepts), so this
  ;; side table exists for byte-parity with it: record → list of
  ;; attribute record ids, in arrival order.
  (late-attributes *pd-empty-eql-table*)
  ;; xsl:copy/@inherit-namespaces="no" marks, applied at
  ;; materialisation: record → T.
  (non-inheriting *pd-empty-eql-table*)
  ;; Text records built with disable-output-escaping="yes" in a FINAL
  ;; result (XSLT 3.0 §26.2: `the final result tree provides an
  ;; additional boolean property disable-escaping associated with every
  ;; character in a text node'): record → T. Such a run is never merged
  ;; with a neighbour (PB-APPEND-RAW-TEXT), so the property is per record.
  (raw-text *pd-empty-eql-table*)
  ;; Text records an XSLT 4.0 xsl:text / xsl:value-of with cdata="yes"
  ;; built in a FINAL result (spec:xslt-40#generating-cdata “Generating CDATA Sections”: `a request to the
  ;; processor to serialize the text node as a CDATA section'): record →
  ;; T, its own record like a raw-text run (PB-APPEND-CDATA-TEXT).
  (cdata-text *pd-empty-eql-table*)
  ;; Lazy wrappers and content strings, one slot per record. Grown
  ;; alongside the record arrays.
  (wrappers (make-array 0 :adjustable t :fill-pointer 0))
  (content-strings (make-array 0 :adjustable t :fill-pointer 0))
  ;; The TYPE-ANNOTATION column (schema-aware slice 1) — the same
  ;; lazy shape as the scaffold's: NIL until a validator annotates,
  ;; then one i32 per record into TYPE-NAMES (id 0 = untyped
  ;; sentinel). Unlike the scaffold, records here GROW after the
  ;; column exists; the writer extends and the reader bounds-checks.
  (type-ids nil)
  (type-names *pd-empty-type-names*)
  (type-name-ids *pd-empty-equal-table*)
  ;; The type an ELEMENT record with no type id of its own (id 0, or past
  ;; the column) answers, as a (uri . local) pair — NIL for the
  ;; unvalidated xs:untyped. One write per TREE: XQuery's construction
  ;; mode preserve gives every element it constructs xs:anyType (XQuery
  ;; 3.1 §3.9.1.3), and stamping each one cost fn/fold-left.xml +33% in
  ;; consing (2026-10-08). A copied element that must stay xs:untyped in
  ;; such a tree carries +UNTYPED-ELEMENT-TYPE-ID+. See TYPE-ANNOTATION.
  (element-type nil)
  ;; ---- the edit layer (mutation.lisp; spec §4.3) -------------------
  ;; The NURSERY boundary: the record count at the moment the document
  ;; entered edit mode (pd-from-scaffold) or was last root-rebuilt.
  ;; Records at or past it were appended by an edit.
  (nursery-start 0 :type fixnum)
  ;; The CARD TABLE: a SORTED, deduplicated vector of record indices,
  ;; one entry per PARENT whose child list changed. pd-run-dirty-p(R)
  ;; is "any entry e with R <= e < run-end(R)" — one binary search.
  ;; Content repoints and in-place attribute replacement record
  ;; nothing; only structural change does.
  (cards *pd-empty-cards*)
  ;; Live kind-6 (tombstoned attribute) records. A counter, not a flag:
  ;; pd-edited-p is EXACT (§14bis.2), so reviving the last tombstone
  ;; returns an otherwise-unedited document to "not edited".
  (tombstones 0 :type fixnum))

;;; The two states of the TOP slot under the names their readers and
;;; writers use (internal record of 2026-11-26): a detached top and a mount never meet — a lazy
;;; assembly's part is built as a document, never by the sequence sink.
(declaim (inline pd-detached-top-p (setf pd-detached-top-p) pd-mount))

(defun pd-detached-top-p (doc)
  "T when DOC's record 0 is a container, not a document node (its TOP)."
  (eq (pd-top doc) :detached))

(defun (setf pd-detached-top-p) (value doc)
  "Mark DOC's record 0 a container (VALUE true) or a document node again."
  (setf (pd-top doc)
        (cond (value :detached)
              ((eq (pd-top doc) :detached) nil)
              (t (pd-top doc))))
  value)

(defun pd-mount (doc)
  "The node DOC is mounted at (MOUNT-PIECE-DOCUMENT), or NIL."
  (let ((top (pd-top doc)))
    (if (eq top :detached) nil top)))

(macrolet ((define-ensure (name accessor test)
             `(defun ,name (doc)
                ,(format nil "The ~A table of DOC, installing a real one on first write." accessor)
                (let ((table (,accessor doc)))
                  (if (or (eq table *pd-empty-eq-table*)
                          (eq table *pd-empty-eql-table*)
                          (eq table *pd-empty-equal-table*))
                      (setf (,accessor doc) (make-hash-table :test ',test))
                      table)))))
  (define-ensure pd-ensure-registered pd-registered eq)
  (define-ensure pd-ensure-qname-ids pd-qname-ids equal)
  (define-ensure pd-ensure-ns-declarations pd-ns-declarations eql)
  (define-ensure pd-ensure-late-attributes pd-late-attributes eql)
  (define-ensure pd-ensure-non-inheriting pd-non-inheriting eql)
  (define-ensure pd-ensure-raw-text pd-raw-text eql)
  (define-ensure pd-ensure-cdata-text pd-cdata-text eql)
  (define-ensure pd-ensure-type-name-ids pd-type-name-ids equal))

(defun pd-ensure-cards (doc)
  "The CARDS column of DOC, installing a real one on first write."
  (let ((cards (pd-cards doc)))
    (if (eq cards *pd-empty-cards*)
        (setf (pd-cards doc) (make-array 0 :element-type 'fixnum :adjustable t :fill-pointer 0))
        cards)))

(defun pd-ensure-type-names (doc)
  "The TYPE-NAMES column of DOC, installing a real one on first write."
  (let ((names (pd-type-names doc)))
    (if (eq names *pd-empty-type-names*)
        (setf (pd-type-names doc) (make-array 1 :adjustable t :fill-pointer 1 :initial-element nil))
        names)))

(defstruct (piece-node (:conc-name pn-)
                       (:print-function
                        (lambda (n s d)
                          (declare (ignore d))
                          (print-unreadable-object (n s :type t)
                            (format s "~D ~A" (pn-index n)
                                    (ignore-errors (local-name n)))))))
  (document nil :type piece-document)
  (index 0 :type fixnum))

(define-condition stale-node (error)
  ((node :initarg :node :reader stale-node-handle :initform nil))
  (:report (lambda (c s)
             (format s "handle ~S is stale: the run it addressed was ~
                        rebuilt without forwarding"
                     (stale-node-handle c))))
  (:documentation
   "Signalled by every accessor on a handle an unforwarded rebuild
    retired. Spec §4.7 step 4 / §14bis.7: staleness is BOTH the
    `index := -1` marking and a signal — a handle must never silently
    read whatever record now occupies its old slot."))

(declaim (inline pn-live-index))
(defun pn-live-index (node)
  "NODE's record index, or `stale-node` if it was retired (§14bis.7)."
  (let ((i (pn-index node)))
    (if (minusp i) (error 'stale-node :node node) i)))

(defun piece-node-at (doc index)
  "The wrapper for a record, created once — EQ is index identity, the
   same contract scaffold-node keeps for the document-order cache."
  (or (aref (pd-wrappers doc) index)
      (setf (aref (pd-wrappers doc) index)
            (make-piece-node :document doc :index index))))

(defun pd-add-record (doc kind &key (parent -1) (name-id 0)
                                    (content-buffer 0) (content-off 0)
                                    (content-len 0))
  ;; the record limit's door (internal record of 2026-12-07): one compare a record — LENGTH, as
  ;; a light document's columns have no fill pointer
  (when (>= (length (pd-kinds doc)) *in-memory-tree-record-limit*)
    (refuse-past-in-memory-tree-limit :constructed))
  ;; a light document's columns are held at their length (PD-MAKE-LIGHT)
  (unless (array-has-fill-pointer-p (pd-parents doc))
    (%pd-release-records doc))
  (vector-push-extend kind (pd-kinds doc))
  (vector-push-extend parent (pd-parents doc))
  (vector-push-extend -1 (pd-next-siblings doc))
  (vector-push-extend -1 (pd-first-children doc))
  (vector-push-extend 0 (pd-attr-counts doc))
  (vector-push-extend name-id (pd-name-ids doc))
  (vector-push-extend content-buffer (pd-content-buffers doc))
  (vector-push-extend content-off (pd-content-offs doc))
  (vector-push-extend content-len (pd-content-lens doc))
  ;; A fresh record has no descendants yet: its run is [i, i+1). An
  ;; element that goes on to acquire attributes or children has this
  ;; overwritten when it closes (pb-end-element) or when a block is
  ;; blitted in (pd-fill-run-ends).
  (vector-push-extend (fill-pointer (pd-kinds doc)) (pd-run-ends doc))
  (vector-push-extend nil (pd-wrappers doc))
  (vector-push-extend nil (pd-content-strings doc))
  (1- (fill-pointer (pd-kinds doc))))

(defun %pd-release-records (doc)
  "Make a light DOC's record columns growable again (PD-MAKE-LIGHT held
   them at their length): each an adjustable copy with its fill pointer at
   the record count and room to grow. Called by PD-ADD-RECORD, the one place
   a record is added, before its first write."
  (flet ((growable (v)
           (let ((n (length v)))
             (replace (make-array (max 8 (* 2 n)) :element-type (array-element-type v)
                                                  :adjustable t :fill-pointer n)
                      v))))
    (setf (pd-parents doc) (growable (pd-parents doc))
          (pd-next-siblings doc) (growable (pd-next-siblings doc))
          (pd-first-children doc) (growable (pd-first-children doc))
          (pd-attr-counts doc) (growable (pd-attr-counts doc))
          (pd-name-ids doc) (growable (pd-name-ids doc))
          (pd-content-buffers doc) (growable (pd-content-buffers doc))
          (pd-content-offs doc) (growable (pd-content-offs doc))
          (pd-content-lens doc) (growable (pd-content-lens doc))
          (pd-run-ends doc) (growable (pd-run-ends doc))
          (pd-wrappers doc) (growable (pd-wrappers doc))
          (pd-content-strings doc) (growable (pd-content-strings doc)))
    doc))

(declaim (inline pd-record-count))
(defun pd-record-count (doc) (fill-pointer (pd-kinds doc)))

(defun constructed-tree-since (node since)
  "(values RECORDS DOCUMENT) when NODE belongs to a constructed tree (a piece
   document) that was made AFTER the creation order SINCE — a value of
   *DOCUMENT-CREATION-COUNTER* read earlier: its record count, every node
   of the tree its document record included, and the document itself, the
   tree's identity. NIL for a node of any other tree, or of one made at or
   before SINCE. Constant time: one predicate, one comparison, a fill
   pointer. Asked by fn:generate's byte estimate (internal record of 2026-11-06 S1), which
   charges a tree its own $step built by its size and an existing tree as
   a reference."
  (when (piece-node-p node)
    (let ((doc (pn-document node)))
      (when (> (pd-creation-order doc) since)
        (values (pd-record-count doc) doc)))))

(defun piece-builder-record-count (builder)
  "How many records BUILDER's document holds — its document record
   included, so 1 means nothing has been written."
  (pd-record-count (pb-document builder)))

(defun piece-builder-content-mark (builder)
  "A mark after which ANY content BUILDER receives grows its record count:
   the record count now, with the current text run ended — adjacent text
   otherwise merges into the last text record and adds none. Only for
   asking whether content arrived after a point (XTDE1490's principal
   URI); a later text node becomes its own record."
  (setf (pb-last-was-text builder) nil)
  (pd-record-count (pb-document builder)))

(defconstant +open-run+ -1
  "The run-ends cell of an element opened by PB-START-ELEMENT and not yet
   closed: its run is answered, not stored (PD-RUN-END).")

(defun pd-run-end (doc i)
  "One past the last record of I's run. The DOCUMENT record's run is
   always [0, record-count) — it has no fixed end while the builder or
   an edit is still appending, so it is answered rather than stored.

   An element the builder has OPENED and not yet closed is the same case
   (+OPEN-RUN+ in the column, written by PB-START-ELEMENT): the log only
   appends, so every record added since it opened is inside it, and its
   run is answered as [i, record-count) until PB-END-ELEMENT stores the
   real end. Until 2026-10-07 an open element's run was its own record
   alone, [i, i+1) — a tree read WHILE it grows (the gate's results
   stream, narrative gate-results-stream-2026-10) saw the running
   element's string value as \"\"."
  (if (zerop (aref (pd-kinds doc) i))
      (pd-record-count doc)
      (let ((end (aref (pd-run-ends doc) i)))
        (if (= end +open-run+) (pd-record-count doc) end))))

(defun pd-fill-run-ends (doc start end)
  "Fill run-ends for the pre-order-contiguous block [START, END) whose
   parent links are already written. One stack pass: a record's run
   ends where the first record that is not its descendant begins."
  (let ((parents (pd-parents doc))
        (run-ends (pd-run-ends doc))
        (stack '()))
    (loop for k from start below end
          do (loop while (and stack (/= (aref parents k) (the fixnum (first stack))))
                   do (setf (aref run-ends (pop stack)) k))
             (push k stack))
    (loop while stack do (setf (aref run-ends (pop stack)) end))))

;;; The card table (spec §4.3). Kept here rather than in mutation.lisp
;;; because it is part of the document's representation and the one
;;; index-scanning reader on this side — string-value — consults it.

(defun pd-card-position (doc index)
  "Lower bound: the position of the first card entry >= INDEX."
  (let ((cards (pd-cards doc)))
    (loop with lo fixnum = 0
          with hi fixnum = (fill-pointer cards)
          while (< lo hi)
          do (let ((mid (ash (+ lo hi) -1)))
               (if (< (aref cards mid) index)
                   (setf lo (1+ mid))
                   (setf hi mid)))
          finally (return lo))))

(defun pd-note-card (doc index)
  "Record INDEX as a parent whose child list changed, keeping the table
   sorted and deduplicated."
  (let ((cards (pd-ensure-cards doc))
        (pos (pd-card-position doc index)))
    (unless (and (< pos (fill-pointer cards)) (= (aref cards pos) index))
      ;; an open edit set takes it out again on rollback (internal record of 2026-12-05)
      (when *edit-set* (%journal-card doc cards pos))
      (vector-push-extend index cards)
      (loop for k downfrom (1- (fill-pointer cards)) above pos
            do (setf (aref cards k) (aref cards (1- k))))
      (setf (aref cards pos) index))
    index))

(defun pd-run-dirty-index-p (doc i)
  "Does any recorded edit fall inside record I's run? One binary search."
  (let ((cards (pd-cards doc)))
    (and (plusp (fill-pointer cards))
         (let ((pos (pd-card-position doc i)))
           (and (< pos (fill-pointer cards))
                (< (aref cards pos) (pd-run-end doc i)))))))

(defun %pd-release-names (doc)
  "Make a light DOC's name columns growable again and its name table real
   (PD-MAKE-LIGHT held QNAMES and NAME-SYMBOLS at their length and returned
   QNAME-IDS to the shared empty table): the table rebuilt from QNAMES, an
   entry an id. Called by PD-INTERN-NAME on a miss, before its first write."
  (flet ((growable (v)
           (let ((n (length v)))
             (replace (make-array (max 4 (* 2 n)) :adjustable t :fill-pointer n) v))))
    (let ((qnames (growable (pd-qnames doc))))
      (setf (pd-qnames doc) qnames
            (pd-name-symbols doc) (growable (pd-name-symbols doc)))
      (loop for id from 1 below (length qnames)
            do (setf (gethash (aref qnames id) (pd-ensure-qname-ids doc)) id))
      doc)))

(defun %pd-intern-name-key (doc prefix local uri)
  "PD-INTERN-NAME's EQUAL path: the canonical (prefix local uri) key looked
   up in QNAME-IDS, interning on a miss. PREFIX, LOCAL and URI already
   normalized (NIL is \"\")."
  (let* ((key (list prefix local uri))
         (known (gethash key (pd-qname-ids doc))))
    (or known
        ;; a light document's table is made on its first new name
        (and (not (array-has-fill-pointer-p (pd-qnames doc)))
             (gethash key (pd-qname-ids (%pd-release-names doc))))
        (progn
          (vector-push-extend key (pd-qnames doc))
          ;; Kept parallel, and computed HERE so the read path never
          ;; writes. Through the same door the scanner and the name
          ;; test use, which is what makes the symbols EQ.
          (vector-push-extend
           (let ((local (second key)) (uri (third key)))
             (when (plusp (length local))
               (intern local (scaffold-namespace-package uri))))
           (pd-name-symbols doc))
          (setf (gethash key (pd-ensure-qname-ids doc))
                (1- (fill-pointer (pd-qnames doc))))))))

(defconstant +pd-name-cache-slots+ 32
  "Slots of a piece document's NAME-CACHE: a power of two.")

(defun pd-intern-name (doc prefix local uri)
  "The id for a name, interning on first use. NIL and \"\" prefix/uri
   are the same name — one canonical key, or `<a>` and `<a>` from two
   code paths would be two entries.

   A NAME ALREADY SEEN is answered by DOC's direct-mapped NAME-CACHE
   (internal record of 2026-11-30, decision of 2026-11-30; %INTERN-NAME-SLICE's model): one slot, chosen
   by the local name's length and end characters and the URI's length,
   holding an id checked against that id's own QNAMES entry — EQ first, so
   a literal result element or attribute, whose name strings are the
   compiled stylesheet's own and the same objects at every instantiation,
   is answered by three EQs; EQUAL second, so a computed name (fresh
   strings) is answered without consing. Only a miss, or a slot another
   name holds, takes the canonical key and the EQUAL table, and leaves its
   id in the slot. Until then every output element and attribute consed
   the key and hashed it with EQUAL: about 900 instructions and 48 bytes a
   call, 13% of xsltmark-xslbench1's transform. A name not made of strings
   takes the EQUAL path alone."
  (let ((prefix (or prefix "")) (local (or local "")) (uri (or uri "")))
    (if (not (and (stringp prefix) (stringp local) (stringp uri)))
        (%pd-intern-name-key doc prefix local uri)
        (let* ((cache (or (pd-name-cache doc)
                          (setf (pd-name-cache doc)
                                (make-array +pd-name-cache-slots+ :element-type 'fixnum
                                                                  :initial-element 0))))
               (n (length local))
               (slot (logand (logxor (* 7 n) (length uri)
                                     (if (plusp n)
                                         (logxor (char-code (char local 0))
                                                 (ash (char-code (char local (1- n))) 2))
                                         0))
                             (1- +pd-name-cache-slots+)))
               (id (aref cache slot))
               (qnames (pd-qnames doc)))
          (declare (type (simple-array fixnum (*)) cache) (type fixnum id))
          (flet ((same (a b) (or (eq a b) (equal a b))))
            (if (and (plusp id) (< id (length qnames))
                     (let ((entry (aref qnames id)))
                       (and (same local (second entry))
                            (same uri (third entry))
                            (same prefix (first entry)))))
                id
                (setf (aref cache slot) (%pd-intern-name-key doc prefix local uri))))))))

(defun %pd-hold-records (doc)
  "Hold DOC's record columns at the record count: each of the nine record
   columns, WRAPPERS and CONTENT-STRINGS a simple vector of its length,
   where the builder left an array header and room for eight (KINDS keeps
   its fill pointer, the count). PD-ADD-RECORD releases them."
  (when (array-has-fill-pointer-p (pd-parents doc))
    (flet ((held (v) (subseq v 0)))
      (setf (pd-parents doc) (held (pd-parents doc))
            (pd-next-siblings doc) (held (pd-next-siblings doc))
            (pd-first-children doc) (held (pd-first-children doc))
            (pd-attr-counts doc) (held (pd-attr-counts doc))
            (pd-name-ids doc) (held (pd-name-ids doc))
            (pd-content-buffers doc) (held (pd-content-buffers doc))
            (pd-content-offs doc) (held (pd-content-offs doc))
            (pd-content-lens doc) (held (pd-content-lens doc))
            (pd-run-ends doc) (held (pd-run-ends doc))
            (pd-wrappers doc) (held (pd-wrappers doc))
            (pd-content-strings doc) (held (pd-content-strings doc)))))
  doc)

(defun %pd-hold-names (doc)
  "Hold DOC's names at what they are: QNAMES and NAME-SYMBOLS simple
   vectors of their length, QNAME-IDS the shared empty table — the table
   is an index of QNAMES that only a new name needs, and a document of one
   or two names keeps 544 bytes of it. PD-INTERN-NAME releases them."
  (when (array-has-fill-pointer-p (pd-qnames doc))
    (setf (pd-qnames doc) (subseq (pd-qnames doc) 0)
          (pd-name-symbols doc) (subseq (pd-name-symbols doc) 0)
          (pd-qname-ids doc) *pd-empty-equal-table*
          ;; …and PD-INTERN-NAME's cache, made again by the next intern
          (pd-name-cache doc) nil))
  doc)

(defun pd-make-light (doc)
  "DOC, a finished tree, made LIGHT: only what its records need, its
   columns and name table made growable again on their first write
   (decision of 2026-11-24, internal record of 2026-11-25). For the tree a constructor builds for a
   parentless node (XQuery 3.1 §3.9: `C has no parent'), which a fresh
   builder made a document of its own: measured (internal record of 2026-11-25 S1), 2.2 to 2.9
   KB beside one node, against 67 to 148 bytes for the same node as a
   tree's child — nine record columns of an array header and eight entries
   each, a name table of one name, and their kin. Held: the record columns
   (%PD-HOLD-RECORDS), the names (%PD-HOLD-NAMES); CARDS and TYPE-NAMES
   are shared until written in every document (PD-ENSURE-CARDS,
   PD-ENSURE-TYPE-NAMES). Node identity, document order (the creation
   order is the document's) and every reader are untouched: a reader reads
   a simple vector as it read an adjustable one. Returns DOC."
  (%pd-hold-records doc)
  (%pd-hold-names doc))

(defun pn-name-symbol (node)
  "NODE's name as a SYMBOL — the piece-document counterpart of
   SN-NAME-SYMBOL, and EQ to it for the same expanded name. NIL for a
   record carrying no name."
  (let ((doc (pn-document node)))
    (aref (pd-name-symbols doc)
          (aref (pd-name-ids doc) (pn-live-index node)))))

(defun pd-append-fresh (doc string)
  "Append STRING's UTF-8 bytes to the fresh buffer; return
   (values offset length).

   ONE REPLACE into the buffer's simple data vector, the buffer grown first
   to at least twice its size when the bytes do not fit (internal record of 2026-11-29 R2,
   decision of 2026-11-29). Until then every byte was a VECTOR-PUSH-EXTEND: the
   text an fn:unparsed-text result builds went through here a byte at a
   time, 64% to 73% of XT-Speedo's regex-replace and regex-analyze
   transforms (internal record of 2026-11-29 F2). The same bytes at the same offset."
  (let* ((bytes (cl-xml-vocabularies/text:encode-string string))
         (buffer (aref (pd-buffers doc) 0))
         (offset (fill-pointer buffer))
         (end (+ offset (length bytes))))
    (declare (type octets bytes) (type fixnum offset end))
    (when (< (array-dimension buffer 0) end)
      (adjust-array buffer (max end (* 2 (array-dimension buffer 0)))))
    (setf (fill-pointer buffer) end)
    (host:with-array-data ((data buffer) (start) (data-end))
      (declare (ignore data-end) (type octets data))
      (replace data bytes :start1 (+ start offset)))
    (values offset (length bytes))))

(defun pd-register-scaffold (doc scaffold)
  "The buffer ids for a scaffold's two buffers, registering on first
   use. Returns (values source-id decoded-id).

   KEYED BY THE SCAFFOLD'S SOURCE OCTETS, not by the scaffold: the blit
   keeps only the two buffers, which BUFFERS already holds, so the key
   costs nothing further and the scaffold document — its columns, node
   wrappers and side tables — is garbage once the run is laid down. Until
   2026-10-16 the key was the scaffold itself, so a temporary tree built
   from many small parsed documents held every one of them whole: XSLT
   4.0 json-to-xml-013 (209,579 json-to-xml calls copied into one
   variable) kept 209,582 scaffold documents live, ~2.1 GB after a full
   GC for a 19 MB input (afl-el EL3). A second scaffold over the SAME
   octets reuses the ids only when its decoded buffer is the same object
   too; otherwise it registers its own pair."
  (let* ((source (sd-source scaffold))
         (known (gethash source (pd-registered doc))))
    (if (and known (eq (aref (pd-buffers doc) (cdr known)) (sd-decoded scaffold)))
        (values (car known) (cdr known))
        (let ((source-id (fill-pointer (pd-buffers doc))))
          (vector-push-extend source (pd-buffers doc))
          (vector-push-extend (sd-decoded scaffold) (pd-buffers doc))
          (setf (gethash source (pd-ensure-registered doc))
                (cons source-id (1+ source-id)))
          (values source-id (1+ source-id))))))

(defun pn-content (node)
  "The content string of a record, decoded from its slice lazily and
   cached.

   Decoded by :START/:END over the shared buffer, NOT through a
   displaced array: SBCL keeps a weak back-pointer on the target of
   every displaced array and prunes that list with REMOVE-IF-NOT as it
   grows, so the k-th record decoded from one buffer paid for the k-1
   before it — quadratic over a document. Measured 2026-09-16 on the
   XSLT30TS's 5 MB big-transactions.xml stripped into a piece document
   (sx-instance-of-017): `transaction[@value > N]' over 8,000 records
   0.21 s, 4,000 0.06 s, the full 100,000 218 s, sb-sprof 100% under
   %MAKE-ARRAY → REMOVE-IF-NOT / WEAK-POINTER-VALUE; the scaffold path
   answered in 0.07 s.

   Decoded by %UTF8-SLICE-STRING, which counts the characters and makes
   the string once, where OCTETS-TO-STRING grows it by VECTOR-PUSH-EXTEND
   and copies it (the scaffold's reason, SD-STRING). Malformed octets —
   NIL from the slice decoder — still go to OCTETS-TO-STRING, so its
   replacement or error is unchanged."
  (let* ((doc (pn-document node)) (i (pn-live-index node)))
    (or (aref (pd-content-strings doc) i)
        (setf (aref (pd-content-strings doc) i)
              (let ((len (aref (pd-content-lens doc) i)))
                (if (zerop len)
                    ""
                    (let ((buffer (aref (pd-buffers doc)
                                        (aref (pd-content-buffers doc) i)))
                          (off (aref (pd-content-offs doc) i)))
                      (or (%utf8-slice-string buffer off (+ off len))
                          (cl-xml-vocabularies/text:decode-octets
                           buffer :start off :end (+ off len))))))))))

(defun pn-subtree-end (node)
  "The end of NODE's record run, O(1) from the run-ends column. Was a
   walk up the parent links to a next-sibling; spec §4.4 shows why a
   derived end is unsafe once anything has been edited in place."
  (pd-run-end (pn-document node) (pn-index node)))

(defun pn-name (node)
  (let ((id (aref (pd-name-ids (pn-document node)) (pn-live-index node))))
    (and (plusp id) (aref (pd-qnames (pn-document node)) id))))

;;; ------------------------------------------------------------------
;;; The navigator backend — the same twelve methods as every other

(defmethod node-p ((n piece-node)) t)

(defmethod node-type ((n piece-node))
  (ecase (aref (pd-kinds (pn-document n)) (pn-live-index n))
    (0 :document) (1 :element) (2 :attribute)
    (3 :text) (4 :comment) (5 :processing-instruction)))

(defmethod local-name ((n piece-node))
  (let ((name (pn-name n))) (and name (second name))))

(defmethod name ((n piece-node)) (pn-name-symbol n))

;;; THE ONE NAME MATCHER (internal record of 2026-11-19, decision of 2026-11-19): NAMED-NODE-P below.
(declaim (inline node-name-symbol named-node-p))

(defun node-name-symbol (node)
  "NODE's NAME, the expanded name as its symbol (decision of 2026-11-19): one SVREF
   on a slice or a piece, the backend's NAME method otherwise. The
   accessor NAMED-NODE-P reads; the slice and piece arms are NAME's own
   methods inlined (1.37 times faster than the generic over 80,000
   elements, internal record of 2026-11-19 S1), not a second rule."
  (cond ((slice-node-p node) (sn-name-symbol node))
        ((piece-node-p node) (pn-name-symbol node))
        (t (name node))))

(defun named-node-p (node symbol principal-type)
  "Is NODE of PRINCIPAL-TYPE and named SYMBOL? THE ONE NAME MATCHER
   (internal record of 2026-11-19, decision of 2026-11-19): a name test is the node of the principal node
   kind whose expanded QName equals the test's (XPath 3.1 §3.3.2.2), and
   NAME is the expanded QName, so the test is EQ on NAME against the symbol
   SLICE-NAME-TEST-SYMBOL resolves once a test. APPLY-STEP,
   COMPILE-NODE-TEST, %DESCENDANT-QNAME-WALK, NODE-TEST-MATCHES-P and the
   kind-test name rule ask it, and the stream fold compares the same symbol
   on its events.

   Until internal record of 2026-11-19 four of those carried their own slice / piece / string
   dispatch, whose string arm compared LOCAL-NAME and a memoised
   NAMESPACE-URI because some backend's NAME was interned per call (phase
   C, 2026-08-23: 4 ms against the string path's 1 ms over 80,000 STP
   elements). Every tree the evaluator holds stores NAME now (internal record of 2026-11-19,
   internal record of 2026-11-19), where NAME and EQ measured under the string path (internal record of 2026-11-19
   S1); only a raw foreign tree, which no evaluator door passes, still pays
   an INTERN per call, and still answers the right name."
  (and (eq (node-type node) principal-type)
       (eq symbol (node-name-symbol node))))

(defmethod namespace-uri ((n piece-node))
  ;; "" for no namespace, NOT nil — the protocol's dialect, learned
  ;; the expensive way by the scaffold differential.
  (let ((name (pn-name n))) (if name (third name) "")))

(defmethod qualified-name ((n piece-node))
  (let ((name (pn-name n)))
    (when name
      (if (plusp (length (first name)))
          (concatenate 'string (first name) ":" (second name))
          (second name)))))

(defmethod parent-node ((n piece-node))
  (let* ((doc (pn-document n))
         (p (aref (pd-parents doc) (pn-live-index n))))
    (cond ((= p -1) nil)
          ((/= p 0) (piece-node-at doc p))
          ;; ONE read at record 0 for both states (internal record of 2026-11-26): NIL, the
          ;; document node is the parent.
          (t (let ((top (pd-top doc)))
               (cond ((null top) (piece-node-at doc 0))
                     ;; A detached top: record 0 is a container, not a parent.
                     ((eq top :detached) nil)
                     ;; A MOUNTED part (internal record of 2026-11-26): its top-level nodes stand
                     ;; where the include stands, so their parent is the
                     ;; include's.
                     (t (parent-node top))))))))

(defun mount-piece-document (document node)
  "Mount DOCUMENT (a piece node; its document is meant) at NODE, a node of
   another tree — a lazy assembly's part at its xi:include (internal record of 2026-11-26,
   decision of 2026-11-25): from then on its top-level nodes answer NODE's parent as
   theirs and sort where NODE stands (%MOUNTED-ORDER). NIL unmounts.
   Returns DOCUMENT. A document with a detached top is refused: its
   top-level nodes have no parent to answer, and the two states share the
   TOP slot (internal record of 2026-11-26). *MOUNTED-DOCUMENTS* counts the mounts made and not
   unmounted, the guard DOCUMENT-ORDER-INDEX consults the mount behind."
  (let* ((doc (pn-document document))
         (was (pd-mount doc)))
    (when (pd-detached-top-p doc)
      (error "a piece document with a detached top cannot be mounted: ~S" document))
    (cond ((and node (null was)) (incf *mounted-documents*))
          ((and (null node) was) (decf *mounted-documents*)))
    (setf (pd-top doc) node)
    document))

(defun piece-document-mount (document)
  "The node DOCUMENT's piece document is mounted at, or NIL."
  (pd-mount (pn-document document)))

(defun %piece-creation-order (node)
  "(values CREATION-ORDER MOUNT) of piece node NODE's document: its place in
   creation order, and the node it is mounted at or NIL. %NODE-CREATION-ORDER
   answers for a piece node through this one call, compiled where the
   record's accessors are inline, so the cross-tree order reads the mount
   beside the creation order it already reads, behind the test it already
   makes (internal record of 2026-11-26)."
  (let ((doc (pn-document node)))
    (values (pd-creation-order doc) (pd-mount doc))))

(defun piece-document-edits (document)
  "How many edit operations DOCUMENT's piece document has taken since it
   was made (PD-CHECK-EDIT counts each)."
  (pd-edits (pn-document document)))

(defun %storage-bytes (vector)
  "The bytes VECTOR holds: itself, and for an array with a fill pointer or
   adjustable its storage vector too."
  (if (typep vector '(simple-array * (*)))
      (host:primitive-object-size vector)
      (+ (host:primitive-object-size vector)
         (host:primitive-object-size (host:%array-data vector)))))

(defun %cached-string-bytes (buffer start end)
  "The most bytes the string a record of content BUFFER[START, END) decodes
   to can take (%PIECE-CONTENT-STRING): a base string of END - START
   characters when every octet is ASCII, else a character string of at
   most as many characters as octets."
  (let ((n (- end start)))
    (if (loop for i from start below end always (< (aref buffer i) 128))
        (max 32 (* 16 (ceiling (+ 16 n 1) 16)))
        (max 32 (* 16 (ceiling (+ 16 (* 4 n)) 16))))))

(defun piece-document-bytes (document)
  "(values HELD BOUND) for DOCUMENT's piece document, from its own columns
   and never from the heap (internal record of 2026-11-26, decision of 2026-11-25): HELD the bytes its
   record columns, names and content buffers occupy — a buffer it shares
   with the scaffold it was copied from counted whole, as it keeps it
   alive — and BOUND those plus the most that navigating it can add, which
   internal record of 2026-11-26 S1 measured as all of what queries leave on a document (99.8%
   of the growth): one wrapper a record (PIECE-NODE-AT) and one cached
   string a record with content. Both a function of the records alone, so
   two lives of the same records answer the same."
  (let* ((doc (pn-document document))
         (records (pd-record-count doc))
         (held (+ (host:primitive-object-size doc)
                  (reduce #'+ (list (pd-kinds doc) (pd-parents doc) (pd-next-siblings doc)
                                    (pd-first-children doc) (pd-attr-counts doc) (pd-name-ids doc)
                                    (pd-content-buffers doc) (pd-content-offs doc)
                                    (pd-content-lens doc) (pd-run-ends doc) (pd-wrappers doc)
                                    (pd-content-strings doc) (pd-qnames doc) (pd-name-symbols doc)
                                    (pd-buffers doc))
                          :key #'%storage-bytes)
                  (loop for buffer across (pd-buffers doc) sum (%storage-bytes buffer))
                  (if (pd-type-ids doc) (%storage-bytes (pd-type-ids doc)) 0)))
         (wrapper (host:primitive-object-size (piece-node-at doc 0)))
         (strings (loop for i below records
                        for len = (aref (pd-content-lens doc) i)
                        when (plusp len)
                          sum (let ((off (aref (pd-content-offs doc) i)))
                                (%cached-string-bytes (aref (pd-buffers doc) (aref (pd-content-buffers doc) i))
                                                      off (+ off len))))))
    (values held (+ held (* records wrapper) strings))))

(defmethod child-nodes ((n piece-node))
  (let ((doc (pn-document n))
        (out '()))
    ;; the STORED first child: a piece document keeps its column, as the
    ;; parsed scaffold no longer does (PIECE-DOCUMENT's FIRST-CHILDREN, internal record of 2026-12-08)
    (loop for c = (aref (pd-first-children doc) (pn-live-index n))
            then (aref (pd-next-siblings doc) c)
          while (/= c -1)
          do (push (piece-node-at doc c) out))
    (nreverse out)))

(defun pn-attributes (n)
  "The attribute nodes the piece document records for N: its ATTRIBUTES
   method, and what the tree serializer reads of a document no schema typed
   (%PIECE-ATTRIBUTES; internal record of 2026-12-02 R6)."
  (let* ((doc (pn-document n)) (i (pn-live-index n))
         (count (aref (pd-attr-counts doc) i))
         (late (gethash i (pd-late-attributes doc))))
    ;; Spec §4.9, measured: a document with no tombstones and an
    ;; element with no late attributes takes the shipped scan VERBATIM
    ;; — no kind test, and not even the nconc/mapcar allocation.
    ;; `attributes` has 26 callers including the attribute axis,
    ;; document-order-index and node-test-matches-p; dedupe-on-read was
    ;; benchmarked at 3.9x/6.9x and rejected. Only edited documents pay.
    (if (and (null late) (zerop (pd-tombstones doc)))
        (loop for a from (1+ i) to (+ i count)
              collect (piece-node-at doc a))
        (let ((kinds (pd-kinds doc)))
          (nconc (loop for a from (1+ i) to (+ i count)
                       unless (= (aref kinds a) 6)
                         collect (piece-node-at doc a))
                 (loop for r in late
                       unless (= (aref kinds r) 6)
                         collect (piece-node-at doc r)))))))

(defmethod attributes ((n piece-node)) (pn-attributes n))

(defun %pn-insignificant-p (doc index)
  "T when INDEX is marked +INSIGNIFICANT-WHITESPACE-TYPE-ID+ (schema-
   aware arc 6d) — bounds-checked, since PD-TYPE-IDS grows on demand
   at annotation time and may be shorter than INDEX for a record
   appended afterward (never itself insignificant in that case)."
  (let ((ids (pd-type-ids doc)))
    (and ids (< index (length ids))
         (= (aref ids index) +insignificant-whitespace-type-id+))))

(defun pn-write-text-by-links (node out)
  "The text of NODE's subtree by walking child links — the fallback for
   a run the card table says is no longer contiguous."
  (let ((doc (pn-document node)))
    (loop for c = (aref (pd-first-children doc) (pn-index node))
            then (aref (pd-next-siblings doc) c)
          while (/= c -1)
          do (let ((kind (aref (pd-kinds doc) c)))
               (cond ((and (= kind 3) (not (%pn-insignificant-p doc c)))
                      (write-string (pn-content (piece-node-at doc c)) out))
                     ((= kind 1)
                      (pn-write-text-by-links (piece-node-at doc c) out)))))))

(defun pn-text-chars (node)
  "The characters NODE's string value copies (an element's or a document's
   descendant text), counted as STRING-VALUE walks them — what it asks the
   ledger for (internal record of 2026-11-22)."
  (let ((doc (pn-document node)) (i (pn-live-index node)))
    (if (pd-run-dirty-index-p doc i)
        (labels ((by-links (index)
                   (loop for c = (aref (pd-first-children doc) index)
                           then (aref (pd-next-siblings doc) c)
                         while (/= c -1)
                         sum (let ((kind (aref (pd-kinds doc) c)))
                               (cond ((and (= kind 3) (not (%pn-insignificant-p doc c)))
                                      (length (pn-content (piece-node-at doc c))))
                                     ((= kind 1) (by-links (pn-index (piece-node-at doc c))))
                                     (t 0))))))
          (by-links (pn-index node)))
        (loop for k from (1+ i) below (pd-run-end doc i)
              when (and (= (aref (pd-kinds doc) k) 3)
                        (not (%pn-insignificant-p doc k)))
                sum (length (pn-content (piece-node-at doc k)))))))

(defmethod string-value ((n piece-node))
  (let* ((doc (pn-document n)) (i (pn-live-index n))
         (kind (aref (pd-kinds doc) i)))
    (if (or (= kind 0) (= kind 1))
        ;; Spec §4.3: the index scan is valid exactly while the run is
        ;; contiguous. A dirty run link-walks instead — the fast path
        ;; degrades PER SUBTREE, not per document. The copy asked for first
        ;; (internal record of 2026-11-22; the port's `a node's string value').
        (with-output-to-string (out)
          (meter-ask (* 4 (pn-text-chars n)) "a node's string value")
          (if (pd-run-dirty-index-p doc i)
              (pn-write-text-by-links n out)
              (let ((end (pd-run-end doc i)))
                (loop for k from (1+ i) below end
                      when (and (= (aref (pd-kinds doc) k) 3)
                                (not (%pn-insignificant-p doc k)))
                        do (write-string (pn-content (piece-node-at doc k))
                                         out)))))
        (pn-content n))))

(defmethod document-element ((n piece-node))
  (let ((doc (pn-document n)))
    (loop for c = (aref (pd-first-children doc) 0)
            then (aref (pd-next-siblings doc) c)
          while (/= c -1)
          when (= (aref (pd-kinds doc) c) 1)
            return (piece-node-at doc c))))

(defun %scope-parent (doc probe)
  "The element whose scope the element record PROBE of DOC inherits: its
   parent, or, past a copy's boundary (a distance in PD-NON-INHERITING,
   %PB-MARK-COPY-BOUNDARY), the element its copy landed in, that many
   ancestors up — XQuery 3.1 §3.9.1.3: `the copied node inherits all the
   in-scope namespaces of the constructed node'; its copied ancestors' are
   not its. -1 past the root. IN-SCOPE-NAMESPACE-BINDINGS' step (internal record of 2026-12-05)."
  (let* ((marks (pd-non-inheriting doc))
         (mark (and (plusp (hash-table-count marks)) (gethash probe marks))))
    (if (integerp mark)
        (loop repeat mark
              while (/= probe -1)
              do (setf probe (aref (pd-parents doc) probe))
              finally (return probe))
        (aref (pd-parents doc) probe))))

(defmethod in-scope-namespace-bindings ((n piece-node))
  "(namespace-reflection-2026-08 phase 2 — the actual bug, found by
   comparing this against STP's own reader rather than by the
   fixup-timing theory the scope opened with): an element's OWN name
   IMPLIES a binding — <p:a xmlns:p=\"uri\"/> declares p by being
   named with it, <a xmlns=\"uri\"/> declares the DEFAULT the same
   way (XML Names §5) — and stp-navigator.lisp's reader has always
   derived it from the element's qname. This one never did; it read
   only PD-NS-DECLARATIONS, an EXPLICIT log xsl:copy's own writer
   (COPY-NAMESPACE-NODES, builder.lisp) deliberately never populates
   for an element's own prefix, on the documented assumption that
   the destination's reader derives it the way STP's does — an
   assumption this method broke. Confirmed live: a piece element
   built `<a xmlns=\"uri:a\">` with no explicit xsl:namespace call
   answered an EMPTY scope, not one binding \"\" to uri:a.

   The name-implied binding is derived for EVERY element on the
   ancestor walk, not only the queried one — the fable review of the
   first cut caught the half-fix by probing: seeding only OWN made
   `<p:a xmlns:p=…>`'s copied CHILD answer xml-only, because the
   copy writer skips the top's own prefix (assuming the reader
   derives it) and the child's walk then found it nowhere. STP's
   reader notes each ancestor's own binding inside its loop; this
   one now does the same. Nearest-wins shadowing applies to implied
   bindings exactly as to explicit ones — an element's own name
   binding IS its nearest declaration for that prefix. Per element,
   the explicit log and the name-implied entry can only agree
   (PB-DECLARE-NAMESPACE rejects a contradicting redeclaration —
   \"the tree builder rejects both\", above), so their relative
   order within one probe is immaterial.

   STOPS at a PD-NON-INHERITING boundary exactly as STP's own reader
   does (stp-navigator.lisp): xsl:copy/@inherit-namespaces=\"no\"
   withholds an element's inherited namespace nodes from everything
   BELOW it — its own scope is unaffected, which is why the test is
   on the STEP (walking past it) rather than on the element itself.
   PD-NON-INHERITING was written by PB-MARK-NON-INHERITING and never
   read until now — copy-0613 (INHERIT=\"false\") was the probe that
   found the gap: the ancestor walk had no boundary at all, so a
   non-inheriting element's descendants saw everything above it
   anyway. The boundary excludes the marked ancestor's name-implied
   binding along with its explicit ones — same reasoning, same
   UNTIL."
  (let ((doc (pn-document n))
        (own (pn-index n))
        (bindings '())
        ;; Set when the walk passes an unprefixed element in NO
        ;; namespace (the queried one or a closer ancestor) before any
        ;; default binding has been seen. If an ancestor's default
        ;; binding is then reached, what the scope actually holds for
        ;; "" is the UNDECLARATION ("" . "") — Namespaces in XML §6.2 /
        ;; XSLT 3.0 §5.7.3 fixup — and that is pushed in its place. If no
        ;; ancestor binds a default there is nothing to undeclare and
        ;; NO entry is made: the other backends' readers report none
        ;; either, and navigator-conformance holds all of them to the
        ;; same answer (the first draft pushed ("" . "") unconditionally
        ;; and failed 33 of its checks — `NIL vs (("" . ""))`).
        ;;
        ;; Found in the rung-3 review, 2026-08-22: xsl:element stopped
        ;; inventing an `ns1:` prefix for a default-namespace parent,
        ;; the parent began binding the DEFAULT as Saxon does, and its
        ;; no-namespace child answered that its default was the
        ;; parent's — and serialised as a bare `<g/>`, which re-parses
        ;; INTO the parent's namespace. The invented prefix had been
        ;; masking the missing half of the name-implied rule.
        (pending-undeclare nil)
        ;; The ancestor walked is :WITHHELD (PB-MARK-LOCAL-NAMESPACES): its
        ;; binding is not the element's, and no outer one of that name is
        ;; either — XSLT 3.0 §5.7.1 Constructing Complex Content copies a
        ;; namespace node down `unless that element or an intermediate
        ;; element already has a namespace node with the same name'. Passed
        ;; over until internal record of 2026-12-04, so the outer one reached past it.
        (withheld nil))
   (flet ((%note-binding (p u)
            ;; Nearest wins. A default binding reached PAST a closer
            ;; no-namespace element is not what that element's scope
            ;; holds — the undeclaration is.
            (unless (assoc p bindings :test #'string=)
              (push (if (or withheld
                            (and (zerop (length p)) (plusp (length u)) pending-undeclare))
                        (cons p "")
                        (cons p u))
                    bindings)))
          ;; what an ANCESTOR keeps from its descendants; the queried
          ;; element's own scope is unaffected
          (%mark (probe)
            (if (= probe own) nil (gethash probe (pd-non-inheriting doc)))))
    ;; the next element is the parent, or past a copy's boundary the
    ;; element the copy landed in (%SCOPE-PARENT; internal record of 2026-12-05)
    (loop for probe = own then (%scope-parent doc probe)
          while (/= probe -1)
          ;; UNTIL BEFORE DO: LOOP clauses run in the order WRITTEN,
          ;; and stepping INTO a non-inheriting ancestor must stop the
          ;; walk BEFORE that ancestor's bindings — implied and
          ;; explicit both — are collected. Written the other way
          ;; round the first time (DO then UNTIL), the boundary's
          ;; declarations were gathered then discarded-by-stopping-
          ;; too-late: correct for querying the boundary element
          ;; itself, wrong for anything below it — caught by the pin,
          ;; not by reasoning about it.
          until (member (%mark probe) '(t :local-root))
          ;; A :LOCAL ancestor (PB-MARK-LOCAL-NAMESPACES) keeps its own
          ;; bindings, implied and explicit, to itself; the walk goes on
          ;; past it to what IT inherited.
          ;; A :WITHHELD one keeps them to itself too, and each stops an
          ;; outer binding of its name (%NOTE-BINDING).
          unless (eq (%mark probe) :local)
          do (setf withheld (eq (%mark probe) :withheld))
             (when (= (aref (pd-kinds doc) probe) 1)
               (let* ((qname (aref (pd-qnames doc)
                                   (aref (pd-name-ids doc) probe)))
                      (prefix (first qname)) (uri (third qname)))
                 ;; The name-implied binding, in BOTH directions: a
                 ;; prefixed or namespaced name declares its binding by
                 ;; being named with it; an unprefixed NO-namespace name
                 ;; undeclares the default — see PENDING-UNDECLARE above.
                 (if (and (zerop (length prefix)) (zerop (length uri)))
                     (unless (assoc "" bindings :test #'string=)
                       (setf pending-undeclare t))
                     (%note-binding prefix uri))))
             (dolist (pair (gethash probe (pd-ns-declarations doc)))
               (%note-binding (or (car pair) "") (or (cdr pair) "")))
          ;; A scope ROOT (PB-MARK-COPY-NOT-INHERITING) keeps its own
          ;; bindings and inherits nothing: the walk ends AFTER it.
          until (member (gethash probe (pd-non-inheriting doc)) '(:root :local-root)))
    ;; A PREFIX bound, nearest, to "" is UNDECLARED — XML Names 1.1
    ;; §6.1's `xmlns:p=""', recorded by a copy or a constructor — and so
    ;; is not in scope: it shadowed the ancestor's binding in the walk
    ;; above and is dropped here, as the scaffold's own reader answers
    ;; (QT3 XQST0085b, K2-Serialization-20; X11, 2026-10-15). The DEFAULT's
    ;; ("" . "") stays: it is the undeclaration other readers report too.
    (nreverse (remove-if (lambda (b) (and (plusp (length (car b))) (zerop (length (cdr b)))))
                         bindings)))))

(defmethod namespace-uri-for-prefix ((n piece-node) prefix)
  "The generic's raw answer over the record's scope: the nearest
   declaration, else \"\" for the default prefix and the XML and xmlns
   namespaces for xml and xmlns (RAW-NAMESPACE-URI-FOR-PREFIX). The ASSOC
   alone answered NIL for those three until internal record of 2026-11-10."
  (raw-namespace-uri-for-prefix prefix (in-scope-namespace-bindings n)))

(defmethod type-annotation ((n piece-node))
  "A positive type id names the record's own annotation; id 0 (or none)
   is the tree's default — PD-ELEMENT-TYPE for an element, when the
   tree has one; a negative id is a property sentinel and answers the
   unvalidated default (+UNTYPED-ELEMENT-TYPE-ID+ is the one written
   for that alone)."
  (let* ((doc (pn-document n))
         (ids (pd-type-ids doc))
         (i (pn-index n))
         (id (if (and ids (< i (length ids))) (aref ids i) 0)))
    (cond ((plusp id) (aref (pd-type-names doc) id))
          ((and (zerop id) (pd-element-type doc) (= (aref (pd-kinds doc) i) 1))
           (pd-element-type doc))
          (t (default-type-annotation n)))))

(defmethod typed-value-of ((n piece-node))
  (or (annotation-typed-value n) (call-next-method)))

(defun %pd-type-ids-covering (doc count)
  "DOC's type-id column, created or grown so that it covers COUNT records
   (its fill pointer is COUNT) — the one growth every writer of the column
   shares: ANNOTATE-PIECE-NODE, the MARK-PIECE-NODE-* writers, %PD-REKEY.

   The CAPACITY grows geometrically. Until 2026-10-08 each writer grew the
   column to exactly the current record count, and an annotation lands
   while the builder is still appending — validation annotates as it
   builds — so every annotation of a new record copied the whole column:
   O(n²) in the records. Measured 2026-10-11 on QT3 app/Demos `itunes'
   (iTunesMusicLibrary.xml, 393,688 growths): the environment source's
   validation consed 582 GB in 18.8 s; geometrically, 1.2 GB in 1.4 s
   (gap report lead L12).

   Records newly covered are ZEROED, not trusted: PB-ROLLBACK truncates
   the fill pointer and leaves a rolled-back annotation above it, which a
   later growth would otherwise expose to the record that reuses the
   index."
  (let ((ids (pd-type-ids doc)))
    (cond ((null ids)
           (setf (pd-type-ids doc)
                 (make-array count :element-type '(signed-byte 32)
                                   :adjustable t :fill-pointer count
                                   :initial-element 0)))
          ((< (fill-pointer ids) count)
           (let ((covered (fill-pointer ids)))
             (when (< (array-dimension ids 0) count)
               (setf ids (adjust-array ids (max count (* 2 (array-dimension ids 0)))
                                       :initial-element 0)))
             (setf (fill-pointer ids) count)
             (fill ids 0 :start covered :end count)))
          (t ids))))

(defun annotate-piece-node (node uri local)
  "Stamp NODE's record with the type named URI/LOCAL — the piece
   table's validator write port. The column covers the CURRENT record
   count on demand (%PD-TYPE-IDS-COVERING): an annotation can land while
   the builder is still appending."
  (let* ((doc (pn-document node))
         (ids (%pd-type-ids-covering doc (fill-pointer (pd-kinds doc)))))
    (journaled-setf doc
                    (:type (aref ids (pn-index node)))
          (intern-type-name (pd-ensure-type-names doc) (pd-ensure-type-name-ids doc)
                            uri local))))

(defun %collapsed-octets-p (octets start length)
  "Do the LENGTH octets of the buffer OCTETS from START hold no tab, line feed or
   carriage return, and no space that leads, trails or follows another? In UTF-8
   the octets 9, 10, 13 and 32 are only ever those four characters. The buffer is
   read through its simple data vector."
  (declare (type fixnum start length))
  (host:with-array-data ((data octets) (from start) (to (+ start length)) :check-fill-pointer nil)
    (declare (type octets data))
    (loop with space = t
          for i of-type fixnum from from below to
          for o = (aref data i)
          do (cond ((> o 32) (setf space nil))
                   ((= o 32) (when space (return nil)) (setf space t))
                   ((or (= o 9) (= o 10) (= o 13)) (return nil))
                   (t (setf space nil)))
          finally (return (or (= from to) (not space))))))

(defun attribute-white-space-collapsed-p (attribute)
  "Is ATTRIBUTE's value, a scaffold's or a piece document's, already what
   whiteSpace collapse makes of it, so that no value of that facet changes it
   (XSD 1.1 Part 2 §4.3.6 whiteSpace)? Asked of the octets its document keeps, no
   string made: a validation asks it of each valid attribute of a tree that holds
   one to normalize (XSD::%HAND-NORMALIZED-VALUE). NIL, its string to be asked, for
   an attribute of another backend. internal record of 2026-12-04."
  (cond
    ((slice-node-p attribute)
     (let* ((doc (sn-document attribute)) (i (sn-index attribute)))
       (%collapsed-octets-p (if (logtest +sd-flag-decoded-content+ (aref (sd-flagbits doc) i))
                                (sd-decoded doc)
                                (sd-source doc))
                            (aref (sd-content-offs doc) i) (aref (sd-content-lens doc) i))))
    ((piece-node-p attribute)
     (let* ((doc (pn-document attribute)) (i (pn-live-index attribute)))
       (%collapsed-octets-p (aref (pd-buffers doc) (aref (pd-content-buffers doc) i))
                            (aref (pd-content-offs doc) i) (aref (pd-content-lens doc) i))))))

(defun uncollapsed-attribute-p (node)
  "May an attribute in NODE's tree hold white space whiteSpace collapse would
   change? False only when none does: a validation then has no value to normalize
   and asks nothing of each attribute (XSD:VALIDATE-INSTANCE). One pass over the
   records, NODE's own for a scaffold and its whole document's for a piece tree,
   whose edits leave a subtree no range of its own; true, unread, of another
   backend. internal record of 2026-12-04."
  (flet ((any (kinds start end offsets lengths buffer)
           ;; BUFFER, a function of a record, answers the buffer it reads
           (declare (type fixnum start end) (type function buffer))
           (with-i32-column-data ((offsets offsets) (lengths lengths))
             (host:with-array-data ((kinds kinds) (from start) (to end))
               (declare (type octets kinds))
               (loop for i of-type fixnum from from below to
                     thereis (and (= (aref kinds i) +kind-attribute+)
                                  (not (%collapsed-octets-p (funcall buffer i) (aref offsets i) (aref lengths i)))))))))
    (declare (dynamic-extent #'any))
    (cond
      ((slice-node-p node)
       (let* ((doc (sn-document node)) (source (sd-source doc)) (decoded (sd-decoded doc)))
         (host:with-array-data ((flags (sd-flagbits doc)) (from) (to))
           (declare (ignore from to) (type octets flags))
           (any (sd-kinds doc) (sn-index node) (sn-subtree-end node) (sd-content-offs doc) (sd-content-lens doc)
                (lambda (i)
                  (declare (type fixnum i))
                  (if (logtest +sd-flag-decoded-content+ (aref flags i)) decoded source))))))
      ((piece-node-p node)
       (let* ((doc (pn-document node)) (buffers (pd-buffers doc)))
         (with-i32-column-data ((ids (pd-content-buffers doc)))
           (any (pd-kinds doc) 0 (length (pd-kinds doc)) (pd-content-offs doc) (pd-content-lens doc)
                (lambda (i) (declare (type fixnum i)) (aref buffers (aref ids i)))))))
      (t t))))

(defun uncollapsed-leaf-text-p (node)
  "May a text node in NODE's tree whose parent element has no element child hold
   white space whiteSpace collapse would change? False only when none does: a
   validation then has no element of simple content whose [schema normalized
   value] is not its text, and asks nothing of each element (XSD:VALIDATE-
   INSTANCE). The white space between elements, in element-only or mixed
   content, is passed over by its siblings. One pass over the text records, as
   UNCOLLAPSED-ATTRIBUTE-P's over the attributes: NODE's own for a scaffold, its
   whole document's for a piece tree; true, unread, of another backend. internal record of 2026-12-05."
  (flet ((any (kinds start end offsets lengths parents first-child next-sibling buffer)
           ;; BUFFER, a function of a record, answers the buffer it reads;
           ;; FIRST-CHILD and NEXT-SIBLING, functions of a record, its child
           ;; links, each backend's own readers (internal record of 2026-12-08: the scaffold's
           ;; are SD-FIRST-CHILD's and SD-NEXT-SIBLING's, the piece
           ;; document's its stored columns). PARENTS is absolute in both.
           (declare (type fixnum start end) (type function buffer first-child next-sibling))
           (with-i32-column-data ((offsets offsets) (lengths lengths)
                                  (parents parents record-index-simple))
             (host:with-array-data ((kinds kinds) (from start) (to end))
               (declare (type octets kinds))
               (flet ((leaf-p (p)
                        ;; an element none of whose children is an element
                        (declare (type fixnum p))
                        (and (>= p 0) (= (aref kinds p) +kind-element+)
                             (loop for c of-type fixnum = (funcall first-child p)
                                     then (funcall next-sibling c)
                                   while (>= c 0)
                                   never (= (aref kinds c) +kind-element+)))))
                 (loop for i of-type fixnum from from below to
                       thereis (and (= (aref kinds i) +kind-text+)
                                    (not (%collapsed-octets-p (funcall buffer i) (aref offsets i) (aref lengths i)))
                                    (leaf-p (rd-parent parents i)))))))))
    (declare (dynamic-extent #'any))
    (cond
      ((slice-node-p node)
       (let* ((doc (sn-document node)) (source (sd-source doc)) (decoded (sd-decoded doc)))
         (host:with-array-data ((flags (sd-flagbits doc)) (from) (to))
           (declare (ignore from to) (type octets flags))
           (any (sd-kinds doc) (sn-index node) (sn-subtree-end node) (sd-content-offs doc) (sd-content-lens doc)
                (sd-parents doc)
                (lambda (p) (declare (type fixnum p)) (sd-first-child doc p))
                (lambda (c) (declare (type fixnum c)) (sd-next-sibling doc c))
                (lambda (i)
                  (declare (type fixnum i))
                  (if (logtest +sd-flag-decoded-content+ (aref flags i)) decoded source))))))
      ((piece-node-p node)
       (let* ((doc (pn-document node)) (buffers (pd-buffers doc)))
         (with-i32-column-data ((ids (pd-content-buffers doc)))
           (any (pd-kinds doc) 0 (length (pd-kinds doc)) (pd-content-offs doc) (pd-content-lens doc)
                (pd-parents doc)
                (lambda (p) (declare (type fixnum p)) (aref (pd-first-children doc) p))
                (lambda (c) (declare (type fixnum c)) (aref (pd-next-siblings doc) c))
                (lambda (i) (declare (type fixnum i)) (aref buffers (aref ids i)))))))
      (t t))))

(defun write-piece-attribute-value (attribute string)
  "The piece ATTRIBUTE's string is STRING, its [schema normalized value] (XDM 3.1
   §6.3.4 Construction from a PSVI): a validator's write port, as
   ANNOTATE-PIECE-NODE is, for a tree its caller has just made and no one has
   read. No edit: no borrow is asked, none counted, no one told; a tree others
   hold is edited by APPLY-CHANGE. internal record of 2026-12-04."
  (let ((doc (pn-document attribute)) (i (pn-live-index attribute)))
    (multiple-value-bind (off len) (pd-append-fresh doc string)
      (journaled-setf doc
            (aref (pd-content-buffers doc) i) 0
            (aref (pd-content-offs doc) i) off
            (aref (pd-content-lens doc) i) len
            (aref (pd-content-strings doc) i) nil))
    attribute))

(defmethod node-id-kind ((n piece-node))
  (let* ((doc (pn-document n)) (ids (pd-type-ids doc)))
    (when (and ids (< (pn-index n) (length ids)))
      (case (aref ids (pn-index n))
        (#.+is-id-type-id+ :id)
        (#.+is-idrefs-type-id+ :idref)
        (t nil)))))

(defmethod strip-input-annotations ((node piece-node))
  "The document NODE (a wrapper over its record) is what a transform
   holds, never the struct; the answer is the same record's wrapper
   over the stripped copy."
  (let* ((doc (pn-document node))
         (ids (pd-type-ids doc)))
    ;; A tree whose elements DEFAULT to a type (PD-ELEMENT-TYPE) is typed
    ;; with no column at all; its copy drops the default too.
    (if (and (null ids) (null (pd-element-type doc)))
        node
        ;; The record's own copier: COPY-STRUCTURE copies the
        ;; REPRESENTATION, which for a dev-mode record is one shared slot
        ;; table — the setf below would strip the original too.
        (let ((copy (copy-piece-document doc)))
          ;; The wrappers cache holds nodes whose PN-DOCUMENT is the
          ;; original; shared, every node read from the copy would
          ;; answer from the typed column (measured 2026-09-04: five
          ;; strip cells red on the first cut). The copy starts empty.
          (setf (pd-type-ids copy) (and ids (%strip-annotation-column
                                             ids (pd-type-names doc)
                                             ;; a node of DOC, the typed original
                                             (lambda (index) (piece-node-at doc index))))
                (pd-element-type copy) nil
                (pd-wrappers copy) (make-array (length (pd-wrappers doc))
                                               :adjustable t
                                               :fill-pointer (length (pd-wrappers doc))
                                               :initial-element nil))
          ;; a new document node: the side tables keyed on the old one
          ;; follow it (internal record of 2026-12-07, internal record of 2026-12-07 F3)
          (carry-stripped-document-properties node (piece-node-at copy (pn-index node)))))))

(defun mark-piece-node-id-kind (node kind)
  "Stamp NODE's record with the is-id (:ID) or is-idrefs (:IDREF)
   sentinel — the property strip keeps once the annotation is gone.
   Grows the column through %PD-TYPE-IDS-COVERING."
  (let* ((doc (pn-document node))
         (ids (%pd-type-ids-covering doc (fill-pointer (pd-kinds doc)))))
    (journaled-setf doc
                    (:type (aref ids (pn-index node)))
          (ecase kind (:id +is-id-type-id+) (:idref +is-idrefs-type-id+)))))

(defun mark-piece-node-untyped (node)
  "Stamp element NODE's record with +UNTYPED-ELEMENT-TYPE-ID+: it answers
   xs:untyped although its tree's elements default to PD-ELEMENT-TYPE.
   Grows the column through %PD-TYPE-IDS-COVERING."
  (let* ((doc (pn-document node))
         (ids (%pd-type-ids-covering doc (fill-pointer (pd-kinds doc)))))
    (journaled-setf doc (:type (aref ids (pn-index node))) +untyped-element-type-id+)))

(defun mark-piece-node-unvalidated (node)
  "Write NODE's record so that it answers its kind's UNVALIDATED default
   (DEFAULT-TYPE-ANNOTATION) and carries no is-id / is-idrefs sentinel:
   xs:untyped for an element, xs:untypedAtomic for an attribute. An element
   of a tree whose elements default to a type takes
   +UNTYPED-ELEMENT-TYPE-ID+ (MARK-PIECE-NODE-UNTYPED); anything else the
   tree default, id 0, which a tree with no type column answers already —
   it is not grown for it. The update facility's writer for XQUF 3.0
   §8.2.6 upd:setToUntyped and a copy modify's copy (XQUF 3.0 §5.6: `the type-name
   property is set to xs:untyped, and the nilled, is-id, and is-idrefs
   properties are set to false'), 2026-10-24."
  (let ((doc (pn-document node)))
    (cond ((and (pd-element-type doc) (= (aref (pd-kinds doc) (pn-index node)) 1))
           (mark-piece-node-untyped node))
          ((let ((ids (pd-type-ids doc)))
             (and ids (< (pn-index node) (length ids))))
           (journaled-setf doc (:type (aref (pd-type-ids doc) (pn-index node))) 0)))))

(defun mark-piece-node-type-removed (node)
  "XQUF 3.0 §8.2.5 upd:removeType's write to NODE itself, an element or an
   attribute (its caller walks the ancestors): `If $N is an element node
   … If type-name is not equal to xs:untyped, then type-name is set to
   xs:anyType … nilled, is-id, and is-idrefs are set to false. If $N is an
   attribute node … type-name is set to xs:untypedAtomic … is-id and
   is-idrefs are set to false.' An untyped element keeps xs:untyped and
   loses only a sentinel (MARK-PIECE-NODE-UNVALIDATED), as an attribute
   does. 2026-10-24."
  (if (and (eq (node-type node) :element)
           (not (equal (type-annotation node) (default-type-annotation node))))
      (annotate-piece-node node +xs-uri+ "anyType")
      (mark-piece-node-unvalidated node)))

(defun mark-current-attribute-id-kind (builder uri local kind)
  "The is-id / is-idrefs mark for the attribute Q{URI}LOCAL of the
   OPEN element — what xsl:attribute records under a strip
   construction in place of the annotation it validated against."
  (let* ((doc (pb-document builder))
         (element (pb-current builder))
         (count (aref (pd-attr-counts doc) element))
         (candidates (append (loop for a from (1+ element) to (+ element count)
                                   collect a)
                             (gethash element (pd-late-attributes doc)))))
    (dolist (record candidates)
      (let ((name (aref (pd-qnames doc) (aref (pd-name-ids doc) record))))
        (when (and name
                   (string= (second name) (or local ""))
                   (string= (third name) (or uri "")))
          (mark-piece-node-id-kind (make-piece-node :document doc :index record) kind)
          (return record))))))

(defun mark-piece-node-insignificant (node)
  "Stamp NODE's record with +INSIGNIFICANT-WHITESPACE-TYPE-ID+ — the
   validator's write port for PSVI whitespace stripping, growing the
   column exactly like ANNOTATE-PIECE-NODE, through %PD-TYPE-IDS-COVERING
   (the SAME column; see that constant's docstring for why one column
   safely serves both writers)."
  (let* ((doc (pn-document node))
         (ids (%pd-type-ids-covering doc (fill-pointer (pd-kinds doc)))))
    (journaled-setf doc (:type (aref ids (pn-index node))) +insignificant-whitespace-type-id+)))

;;; ------------------------------------------------------------------
;;; The incremental writer

;; defined in size-contracts.lisp, which loads after the stream layer
(declaim (ftype function size-contracts-checked-p pb-blit-checked))

(defstruct (piece-builder (:conc-name pb-)
                          (:constructor %make-piece-builder))
  (document nil :type piece-document)
  ;; (record . last-child) per open element; document record at bottom.
  (stack '() :type list)
  (last-was-text nil :type boolean)
  ;; PB-DECLARE-NAMESPACES' one-entry memo: (scope-list prefix filtered . rule),
  ;; the rule *STYLESHEET-NAMESPACE-NODES* (%PB-SCOPE-MINUS).
  ;; A copy of 88k elements from one source scope with one prefix asks
  ;; the same question 88k times; the answer is one list object.
  (ns-memo nil :type list)
  ;; Whether this builder's blits check their size contract
  ;; (PB-BLIT-CHECKED, size-contracts.lisp): *SAFETY* read ONCE, here,
  ;; so a blit below safety 2 pays a slot test and nothing more.
  (size-checked (size-contracts-checked-p) :type boolean))

(defun make-piece-builder ()
  (let* ((doc (make-piece-document))
         (builder (%make-piece-builder :document doc)))
    (pd-add-record doc 0)
    (setf (pb-stack builder) (list (cons 0 -1)))
    builder))

(defun pb-current (builder) (car (first (pb-stack builder))))

(defun pb-last-appended-node (builder)
  "The node most recently appended under the open element (or the
   document), as a piece-node — NIL when nothing has been appended
   there yet. For a caller that must pair a copy it just emitted with
   the node it copied from (xsl:copy-of copy-accumulators=\"yes\",
   XSLT 3.0 §18.2.5) without re-walking the tree."
  (let ((top (first (pb-stack builder))))
    (and top (/= (cdr top) -1)
         (piece-node-at (pb-document builder) (cdr top)))))

(defun piece-builder-root (builder)
  "The finished result as its document piece-node — the value a next
   pipeline stage consumes directly, with no serialise and no reparse."
  (piece-node-at (pb-document builder) 0))

;;; ===================================================================
;;; Checkpoint / rollback (xsl:try — XSLT 3.0 §8.3;
;;; try-catch-rollback-2026-08)
;;; ===================================================================
;;;
;;; What this is: an UNDO MEMO. PB-CHECKPOINT saves, at the mark, the
;;; record count and fresh-buffer fill (everything appended after them
;;; is dropped by setting the fill pointers back) and a copy of every
;;; cell a later append can overwrite in a record that ALREADY exists —
;;; the builder stack, each open frame's spine cells (first child,
;;; attribute count, side tables, its last child's next-sibling and
;;; content), and each open element's attribute records, which
;;; PB-ADD-ATTRIBUTE rewrites when it replaces one in place.
;;; PB-ROLLBACK writes the saved cells back. Nothing records writes
;;; while the try body runs; the memo is complete because of a measured
;;; structural fact: XSLT instruction
;;; execution nests properly (a frame's closing PB-END-ELEMENT call
;;; always runs from the SAME call that made its opening PB-START-
;;; ELEMENT call, never from a callee), so no frame open before a
;;; PB-CHECKPOINT can ever be CLOSED from within the extent PB-
;;; CHECKPOINT is guarding — only APPENDED to. That is why "every
;;; frame open at mark time" is the exact and complete set of records
;;; whose cells need saving; nothing deeper in the document can reach
;;; back to mutate a pre-mark cell.
;;;
;;; Saving EVERY pre-mark frame uniformly (not only the original
;;; top-of-stack, which is provably the only one actually at risk — see
;;; the paragraph above) trades a few redundant cons cells for not
;;; depending on that finer argument holding in every future append
;;; path. The tripwire if it ever doesn't is the differential in
;;; test/engine-gaps.lisp's TEST-TRY-CATCH-ROLLBACK (`differential —
;;; full column state restored'), which compares the record columns,
;;; the fresh buffer and the stack across a checkpoint, a busy body and
;;; a rollback.

(defstruct pb-checkpoint
  (record-count 0 :type fixnum)
  (buffer0-fill 0 :type fixnum)
  ;; A fresh copy of PB-STACK's conses — restoring this one slot
  ;; undoes every push/pop AND every (setf (cdr frame) ...) the try
  ;; body made, for every frame (pre- and post-mark alike; post-mark
  ;; frames are simply not in this copy, so restoring the slot drops
  ;; them along with their would-be entries).
  stack
  ;; One entry per PRE-MARK frame: (record first-children attr-counts
  ;; ns-decl-val ns-decl-p late-attr-val late-attr-p non-inh-val
  ;; non-inh-p last-child-buf last-child-off last-child-len
  ;; last-child-str) — the last four NIL when the frame had no
  ;; last-child at mark time (cdr = -1) or FRAME record itself IS
  ;; the last-child target column headers do not apply to.
  frames
  ;; One entry per ATTRIBUTE record of a pre-mark frame: (record name-id
  ;; buf off len str type-id) — the cells PB-ADD-ATTRIBUTE overwrites
  ;; when it replaces a same-named attribute IN PLACE (XSLT 3.0 §8.3's
  ;; rollback covers it; internal record of 2026-11-18 A: before, `<out a='1'><xsl:try>
  ;; <xsl:attribute name='a'>2</…>…error…' kept a record pointing into
  ;; the truncated buffer, and the catch's text served as its value).
  attributes
  last-was-text)

(defun pb-checkpoint (builder)
  "Mark BUILDER's DOCUMENT for a later PB-ROLLBACK. O(stack depth) —
   see the section comment for why that bound is exact, not a
   heuristic."
  (let* ((doc (pb-document builder)))
    (make-pb-checkpoint
      :record-count (pd-record-count doc)
      :buffer0-fill (fill-pointer (aref (pd-buffers doc) 0))
      :stack (mapcar (lambda (frame) (cons (car frame) (cdr frame)))
                     (pb-stack builder))
      :last-was-text (pb-last-was-text builder)
      :attributes
      (let ((ids (pd-type-ids doc)))
        (loop for (r) in (pb-stack builder)
              when (= (aref (pd-kinds doc) r) 1)
                nconc (loop for a in (nconc (loop for a from (1+ r)
                                                  to (+ r (aref (pd-attr-counts doc) r))
                                                  collect a)
                                            (copy-list (gethash r (pd-late-attributes doc))))
                            collect (list a (aref (pd-name-ids doc) a)
                                          (aref (pd-content-buffers doc) a)
                                          (aref (pd-content-offs doc) a)
                                          (aref (pd-content-lens doc) a)
                                          (aref (pd-content-strings doc) a)
                                          (if (and ids (< a (length ids))) (aref ids a) 0)))))
      :frames
      (mapcar
        (lambda (frame)
          (let* ((r (car frame))
                 (last-child (cdr frame))
                 (has-last-child (/= last-child -1)))
            (list r last-child
                  (aref (pd-first-children doc) r)
                  (aref (pd-attr-counts doc) r)
                  (multiple-value-list (gethash r (pd-ns-declarations doc)))
                  (multiple-value-list (gethash r (pd-late-attributes doc)))
                  (multiple-value-list (gethash r (pd-non-inheriting doc)))
                  ;; NEXT-SIBLINGS[last-child] — the cell PB-APPEND-
                  ;; CHILD writes when a sibling is appended after a
                  ;; PRE-mark last-child. The first cut DROPPED this
                  ;; despite the scope's enumeration naming it, and
                  ;; every behavioural pin passed anyway: any later
                  ;; append at the same level overwrites the dangling
                  ;; index before a reader walks the chain. The
                  ;; differential column-state check caught it on its
                  ;; first run — and the behavioural face is real:
                  ;; `<out>PRE<xsl:try><a/>…error…<xsl:catch/>` served
                  ;; the rolled-back `<a/>` back out of the truncated
                  ;; region through the stale index (records past the
                  ;; fill pointer keep their bytes).
                  (and has-last-child (aref (pd-next-siblings doc) last-child))
                  (and has-last-child (aref (pd-content-buffers doc) last-child))
                  (and has-last-child (aref (pd-content-offs doc) last-child))
                  (and has-last-child (aref (pd-content-lens doc) last-child))
                  (and has-last-child (aref (pd-content-strings doc) last-child)))))
        (pb-stack builder)))))

(defun pb-rollback (builder checkpoint)
  "Undo every event BUILDER accepted since the matching PB-CHECKPOINT
   — write back the cells CHECKPOINT saved, then set every column's and
   the fresh buffer's fill pointer back to the mark."
  (let* ((doc (pb-document builder))
         (mark (pb-checkpoint-record-count checkpoint)))
    (dolist (entry (pb-checkpoint-frames checkpoint))
      (destructuring-bind (r last-child fc ac ns-decl late-attr non-inh
                           lc-next lc-buf lc-off lc-len lc-str) entry
        (setf (aref (pd-first-children doc) r) fc
              (aref (pd-attr-counts doc) r) ac)
        (destructuring-bind (val foundp) ns-decl
          (if foundp
              (setf (gethash r (pd-ensure-ns-declarations doc)) val)
              (remhash r (pd-ns-declarations doc))))
        (destructuring-bind (val foundp) late-attr
          (if foundp
              (setf (gethash r (pd-ensure-late-attributes doc)) val)
              (remhash r (pd-late-attributes doc))))
        (destructuring-bind (val foundp) non-inh
          (if foundp
              (setf (gethash r (pd-ensure-non-inheriting doc)) val)
              (remhash r (pd-non-inheriting doc))))
        (when (/= last-child -1)
          (setf (aref (pd-next-siblings doc) last-child) lc-next
                (aref (pd-content-buffers doc) last-child) lc-buf
                (aref (pd-content-offs doc) last-child) lc-off
                (aref (pd-content-lens doc) last-child) lc-len
                (aref (pd-content-strings doc) last-child) lc-str))))
    ;; The pre-mark attributes an in-place replace rewrote (PB-ADD-
    ;; ATTRIBUTE): name, value, and the annotation a caller stamped.
    (let ((ids (pd-type-ids doc)))
      (dolist (entry (pb-checkpoint-attributes checkpoint))
        (destructuring-bind (a name-id buf off len str type-id) entry
          (setf (aref (pd-name-ids doc) a) name-id
                (aref (pd-content-buffers doc) a) buf
                (aref (pd-content-offs doc) a) off
                (aref (pd-content-lens doc) a) len
                (aref (pd-content-strings doc) a) str)
          (when (and ids (< a (length ids)))
            (setf (aref ids a) type-id)))))
    ;; Truncate every record-parallel column — PD-ADD-RECORD always
    ;; grows them in lockstep, so one fill-pointer set-back per
    ;; column is exact, not approximate.
    (dolist (v (list (pd-kinds doc) (pd-parents doc) (pd-next-siblings doc)
                     (pd-first-children doc) (pd-attr-counts doc)
                     (pd-name-ids doc) (pd-content-buffers doc)
                     (pd-content-offs doc) (pd-content-lens doc)
                     (pd-run-ends doc) (pd-wrappers doc)
                     (pd-content-strings doc)))
      (setf (fill-pointer v) mark))
    ;; TYPE-IDS is lazily allocated (NIL until a validator first
    ;; annotates) and grows to the record count AT ANNOTATION TIME on
    ;; demand (ANNOTATE-PIECE-NODE) — its own fill-pointer can already
    ;; be <= MARK (nothing to truncate; leaving it alone is exactly
    ;; correct, a strict subset of records already excluded) or > MARK
    ;; (an annotation landed after the checkpoint, or grew the column
    ;; for pre-mark records too — truncate so a rolled-back annotation
    ;; cannot leak into whatever record next reuses this index).
    ;; Never attempt to GROW it here: SETF FILL-POINTER past an
    ;; adjustable array's TOTAL-SIZE signals an error.
    (let ((ids (pd-type-ids doc)))
      (when (and ids (> (fill-pointer ids) mark))
        (setf (fill-pointer ids) mark)))
    ;; a rolled-back raw-text or cdata-text record's mark must not reach
    ;; whatever text record next reuses its index (PB-APPEND-RAW-TEXT,
    ;; PB-APPEND-CDATA-TEXT)
    (flet ((drop-marks (marks)
             (when (plusp (hash-table-count marks))
               (maphash (lambda (r v) (declare (ignore v)) (when (>= r mark) (remhash r marks))) marks))))
      (drop-marks (pd-raw-text doc))
      (drop-marks (pd-cdata-text doc)))
    (setf (fill-pointer (aref (pd-buffers doc) 0))
          (pb-checkpoint-buffer0-fill checkpoint))
    (setf (pb-stack builder)
          (mapcar (lambda (frame) (cons (car frame) (cdr frame)))
                  (pb-checkpoint-stack checkpoint))
          (pb-last-was-text builder) (pb-checkpoint-last-was-text checkpoint))))

(defun pb-append-child (builder record)
  (let* ((doc (pb-document builder))
         (top (first (pb-stack builder))))
    (if (= (cdr top) -1)
        (setf (aref (pd-first-children doc) (car top)) record)
        (setf (aref (pd-next-siblings doc) (cdr top)) record))
    (setf (cdr top) record)))

(defun pb-start-element (builder prefix local uri)
  (let* ((doc (pb-document builder))
         (record (pd-add-record doc 1 :parent (pb-current builder)
                                      :name-id (pd-intern-name doc prefix
                                                               local uri))))
    (pb-append-child builder record)
    ;; Open until PB-END-ELEMENT: its run grows with the log (PD-RUN-END).
    (setf (aref (pd-run-ends doc) record) +open-run+)
    (push (cons record -1) (pb-stack builder))
    (setf (pb-last-was-text builder) nil)
    record))

(defun pb-end-element (builder)
  (assert (rest (pb-stack builder)) ()
          "pb-end-element without a matching pb-start-element")
  ;; The element's run ends where the next record will start — every
  ;; record appended between its start and now is inside it.
  (let ((doc (pb-document builder)))
    (setf (aref (pd-run-ends doc) (car (first (pb-stack builder))))
          (pd-record-count doc)))
  ;; The element is complete: its attributes' names get their namespace
  ;; nodes (XSLT 3.0 §5.7.3). PB-CURRENT is still this element here.
  (%pb-fixup-attribute-namespaces builder (car (first (pb-stack builder))))
  (pop (pb-stack builder))
  (setf (pb-last-was-text builder) nil))

(defun %pb-rename-open-element (doc record name)
  "Give element RECORD (whose qname is NAME, (prefix local uri)) the
   first PREFIX_n (n = 1, 2, …) that RECORD binds to nothing or to its
   own URI — namespace fixup's rename, as %PB-FIXUP-ATTRIBUTE spells it."
  (destructuring-bind (prefix local uri) name
    (let ((p (loop for n from 1
                   for p = (format nil "~a_~d" prefix n)
                   for bp = (cdr (assoc p (gethash record (pd-ns-declarations doc))
                                        :test #'string=))
                   when (or (null bp) (string= bp uri)) return p)))
      (setf (aref (pd-name-ids doc) record) (pd-intern-name doc p local uri)))))

(defun pb-declare-namespace (builder prefix uri &key (errorp t))
  "Declare PREFIX→URI on the open element. LAST wins for a repeated
   prefix with the same intent; a CONFLICTING redeclaration signals —
   the same rule STP enforces (XTDE0430), reported by the caller.
   Returns T on success, NIL on conflict when ERRORP is NIL."
  (let* ((doc (pb-document builder))
         (record (pb-current builder))
         (prefix (or prefix ""))
         (uri (or uri ""))
         (name (aref (pd-qnames doc) (aref (pd-name-ids doc) record)))
         (declared (gethash record (pd-ns-declarations doc)))
         (existing (assoc prefix declared :test #'string=)))
    (cond
      ;; Contradicting an earlier DECLARATION — a namespace node already
      ;; on the element: the tree builder rejects it (XTDE0430, the
      ;; caller's code; XSLT30TS namespace-2618).
      ((and existing (not (string= (cdr existing) uri)))
       (if errorp
           (error "namespace ~S conflicts with a declaration on the element"
                  prefix)
           nil))
      (existing t)
      ;; Contradicting only the binding the element's own NAME implies —
      ;; no namespace node holds it (the prefix excluded from a literal
      ;; result element, an xsl:element's computed name): namespace
      ;; fixup (XSLT 3.0 §5.7.3, the §11.7 conflicting-prefixes example)
      ;; RENAMES the element, taking the first PREFIX_n free or bound to
      ;; its URI as attribute fixup does, and the namespace node stands
      ;; (namespace-2614/2615, namespace-alias-1903; until 2026-10-05
      ;; every one was XTDE0430). The default namespace is not renamed.
      ((and name (plusp (length prefix)) (string= prefix (first name))
            (plusp (length (third name)))
            (not (string= uri (third name))))
       (%pb-rename-open-element doc record name)
       (setf (gethash record (pd-ensure-ns-declarations doc))
             (append (gethash record (pd-ns-declarations doc)) (list (cons prefix uri))))
       t)
      ;; APPEND, not NCONC: the recorded list may be a scope list
      ;; SHARED with the source scaffold (PB-DECLARE-NAMESPACES stores
      ;; it directly), and a destructive tail-splice there would
      ;; rewrite every element's scope in both documents.
      (t (setf (gethash record (pd-ensure-ns-declarations doc))
               (append declared (list (cons prefix uri))))
         t))))

(defvar *stylesheet-namespace-nodes* nil
  "Bound true where a STYLESHEET gives an element its namespaces: a list of
   bindings handed to the sink (XSLT::COPY-NAMESPACE-NODES) or a deep copy
   (XSLT::APPEND-COPY-OF). XSLT 3.0 §5.7.1 Constructing Complex Content speaks
   of namespace NODES, and an undeclared default, the pair (\"\" . \"\"), is
   none: it is not copied, and the element takes the default its new parent
   hands down, `unless that element or an intermediate element already has a
   namespace node with the same name (or absence of a name) or that descendant
   element or an intermediate element is in no namespace'. NIL is XQuery's rule,
   the opposite (XQuery 3.1 §3.9.1.3 Content): `the default namespace or absence
   of a default namespace is treated like any other namespace binding', so what
   an element lacks it lacks in its copy. Until internal record of 2026-12-04 every copy was
   XQuery's (XSLT30TS namespace-3002, -3003, -3004).")

(defun undeclaration-no-node-p (binding)
  "Is BINDING, (PREFIX . URI), the undeclared default where a stylesheet's
   namespace nodes are wanted, and so to be left out
   (*STYLESHEET-NAMESPACE-NODES*)?"
  (and *stylesheet-namespace-nodes*
       (zerop (length (cdr binding))) (zerop (length (car binding)))))

(defun pb-declare-namespaces (builder bindings &key (skip-prefix nil))
  "Declare every (prefix . uri) in BINDINGS on the open element, except
   the one for SKIP-PREFIX (the element's own, which its name already
   declares). Returns T; a conflict is impossible in the case that
   matters and reported the ordinary way otherwise.

   THE FAST PATH IS THE POINT. BINDINGS is normally a source node's
   in-scope list — for a scaffold, one SHARED object per source scope —
   and the open element has no declarations yet, so the whole set is
   recorded as one list in one hash write instead of thirty
   ASSOC-with-STRING= probes. The filtered list is memoised on the
   builder by (list, prefix) with EQ, so every element copied from the
   same scope with the same prefix records the SAME list object; that
   identity is what lets the serialiser recognise an already-emitted
   scope with one EQ instead of re-checking thirty bindings
   (%EMIT-BINDINGS). Measured 2026-08-18: this loop, one binding at a
   time, was 24% of an identity transform of the 3 MB benchmark document.

   When the element already carries declarations (an xsl:namespace ran
   first, or a second copy lands on it), fall back to declaring one by
   one — the conflict rules live there and are not duplicated here."
  (let* ((doc (pb-document builder))
         (record (pb-current builder))
         (skip (or skip-prefix ""))
         (declared (gethash record (pd-ns-declarations doc))))
    (cond
      ((null bindings) t)
      (declared
       (dolist (b bindings t)
         (unless (or (string= (or (car b) "") skip) (undeclaration-no-node-p b))
           (pb-declare-namespace builder (car b) (cdr b) :errorp nil))))
      (t
       (let ((filtered (%pb-scope-minus builder bindings skip)))
         (when filtered
           (setf (gethash record (pd-ensure-ns-declarations doc)) filtered))
         t)))))

(defun %pb-scope-minus (builder bindings skip-prefix)
  "BINDINGS minus the pair for SKIP-PREFIX — and minus an undeclared default
   where a stylesheet's namespace nodes are wanted (UNDECLARATION-NO-NODE-P) —
   memoised on the builder by (BINDINGS, prefix, which of the two rules) so a
   shared source scope yields ONE shared result list per prefix. Returns
   BINDINGS itself when nothing is left out."
  (let ((skip (or skip-prefix ""))
        (memo (pb-ns-memo builder)))
    (if (and memo (eq (car memo) bindings) (string= (cadr memo) skip)
             (eq (cdddr memo) *stylesheet-namespace-nodes*))
        (caddr memo)
        (flet ((left-out-p (b)
                 (or (string= (or (car b) "") skip)
                     ;; a namespace's URI is seldom empty: that asked first
                     (and (zerop (length (the string (cdr b)))) (undeclaration-no-node-p b)))))
          (let ((filtered (if (find-if #'left-out-p bindings)
                              (remove-if #'left-out-p bindings)
                              bindings)))
            (setf (pb-ns-memo builder) (list* bindings skip filtered *stylesheet-namespace-nodes*))
            filtered)))))

(defun %pb-bound-prefix (doc element prefix)
  "The namespace ELEMENT itself binds PREFIX to — by its own name, or a
   namespace declaration recorded on it — or NIL. Inherited bindings are
   not asked: an element may re-bind a prefix."
  (let ((name (aref (pd-qnames doc) (aref (pd-name-ids doc) element))))
    (or (and name (string= (first name) prefix) (plusp (length (third name)))
             (third name))
        (cdr (assoc prefix (gethash element (pd-ns-declarations doc)) :test #'string=)))))

(defun %pb-fixup-attribute (builder doc element attribute)
  "Namespace fixup for one ATTRIBUTE record of ELEMENT (see
   %PB-FIXUP-ATTRIBUTE-NAMESPACES): keep its prefix, or take the first
   PREFIX_n free or already bound to its URI; declare the binding unless
   it is already on ELEMENT — the copy path's attributes all are, and must
   not append to (and so unshare) a recorded scope list."
  (destructuring-bind (&optional prefix local uri)
      (aref (pd-qnames doc) (aref (pd-name-ids doc) attribute))
    (unless (or (zerop (length prefix)) (string= prefix "xml") (zerop (length uri))
                (equal (%pb-bound-prefix doc element prefix) uri))
      (let ((p (if (null (%pb-bound-prefix doc element prefix))
                   prefix
                   (loop for n from 1
                         for p = (format nil "~a_~d" prefix n)
                         for bp = (%pb-bound-prefix doc element p)
                         when (or (null bp) (string= bp uri)) return p))))
        (unless (equal (%pb-bound-prefix doc element p) uri)
          (pb-declare-namespace builder p uri :errorp nil))
        (unless (string= p prefix)
          (setf (aref (pd-name-ids doc) attribute) (pd-intern-name doc p local uri)))))))

(defun %pb-fixup-attribute-namespaces (builder element)
  "Namespace fixup (XSLT 3.0 §5.7.3) for the attributes of ELEMENT, now
   complete: each prefixed attribute in a namespace, in document order,
   keeps its prefix unless ELEMENT binds that prefix to a DIFFERENT
   namespace — by its own name, or a namespace node (xsl:namespace, a
   copied scope, or an earlier attribute's fixup) — and otherwise takes
   the first PREFIX_n (n = 1, 2, …) that is free or already bound to its
   URI (%PB-FIXUP-ATTRIBUTE); the binding it ends up with becomes one of
   ELEMENT's namespace nodes, in the TREE and not only in the
   serialisation (XSLT30TS attribute-0002 / -0601 ask the namespace axis,
   -1302 the attribute's name()).

   At the END, not as each attribute arrives: a namespace node takes
   precedence over a binding an attribute's name merely implies, so an
   xsl:namespace written AFTER a conflicting attribute renames the
   attribute rather than raising XTDE0430 (SaxonJ-HE 13.0, probe p45
   n02). The invented spelling is implementation-dependent; this one is
   also the Rust kernel's (Builder::end_element), so the tiers agree byte
   for byte. Until 2026-09-25 the engine kept the conflicting prefix and
   its serialiser wrote the declaration twice (p44 x01–x03, s04)."
  (let* ((doc (pb-document builder))
         (count (aref (pd-attr-counts doc) element)))
    (dolist (a (nconc (loop for a from (1+ element) to (+ element count) collect a)
                      (copy-list (gethash element (pd-late-attributes doc)))))
      (%pb-fixup-attribute builder doc element a))))

(defun pb-add-attribute (builder prefix local uri value)
  "Add an attribute to the open element, REPLACING one of the same
   (uri, local) as STP's add-attribute does. An attribute arriving
   after children rides the late-attribute side table. XSLT never sends
   one now: it asks SINK-CONTENT-STARTED-P first and raises XTDE0410
   (REFUSE-LATE-ATTRIBUTE, 2026-09-19) — the policy is the producer's.
   The table stays for producers whose rules differ, and so the
   differential still holds this builder to the tree's bytes."
  (let* ((doc (pb-document builder))
         (element (pb-current builder))
         (count (aref (pd-attr-counts doc) element))
         (candidates (nconc (loop for a from (1+ element) to (+ element count)
                                  collect a)
                            (copy-list (gethash element
                                                (pd-late-attributes doc)))))
         ;; (Namespace fixup for the NAME is PB-END-ELEMENT's: XSLT 3.0 §5.7.3's
         ;; namespace nodes take precedence, and an xsl:namespace may
         ;; still arrive after this attribute.)
         (name-id (pd-intern-name doc prefix local uri)))
    (flet ((same-name-p (record)
             (let ((existing (aref (pd-qnames doc)
                                   (aref (pd-name-ids doc) record))))
               (and existing
                    (string= (second existing) (or local ""))
                    (string= (third existing) (or uri ""))))))
      (let ((hit (find-if #'same-name-p candidates)))
        (multiple-value-bind (off len) (pd-append-fresh doc value)
          ;; Returns the RECORD written — replaced or appended — so a
          ;; caller can stamp it (an annotation carried by a copy, or
          ;; the type xsl:attribute validated against; 2026-09-04).
          (cond
            (hit
             ;; Replace in place — including the NAME, so a changed
             ;; prefix on the same (uri, local) serialises the way the
             ;; replacement wrote it.
             (setf (aref (pd-name-ids doc) hit) name-id
                   (aref (pd-content-buffers doc) hit) 0
                   (aref (pd-content-offs doc) hit) off
                   (aref (pd-content-lens doc) hit) len
                   (aref (pd-content-strings doc) hit) nil)
             hit)
            (t
             (let ((record (pd-add-record doc 2 :parent element
                                                :name-id name-id
                                                :content-off off
                                                :content-len len)))
               (if (= (aref (pd-first-children doc) element) -1)
                   (incf (aref (pd-attr-counts doc) element))
                   (setf (gethash element (pd-ensure-late-attributes doc))
                         (nconc (gethash element (pd-late-attributes doc))
                                (list record))))
               record))))))))

(defvar *copy-strips-annotations* nil
  "Bound true by a copy made under XSLT validation=\"strip\" — or under
   no validation attribute at all, which XSLT 3.0 §25.1 defines as the
   same thing (`if this is not specified, the effect is the same as
   specifying validation=\"strip\"'): `the new node and each of the
   contained nodes will have the type annotation xs:untyped if it is
   an element, or xs:untypedAtomic if it is an attribute. Any previous
   type annotation present on a contained element or attribute node
   … is also replaced'. PB-WALK-COPY then carries no annotation at
   all, so the copy's records answer the untyped defaults. NIL —
   preserve, or a validating copy that re-stamps — carries them.")

(defvar *construction-strips-annotations* nil
  "Bound true for the dynamic extent of a constructing instruction —
   a literal result element, xsl:element, xsl:document,
   xsl:result-document — whose own validation is strip: the absent
   attribute's default, or `strip' written out (XSLT 3.0 §25.1 @strip-written-out). Under
   it the CONTAINED nodes carry no annotation: xsl:attribute does not
   stamp the type it validated against, and a copy carries nothing.
   Saxon EE, 2026-09-04 (David's oXygen probe): `<e1><xsl:attribute
   name=\"id\" type=\"xs:ID\">' answers data(@id) instance of xs:ID
   FALSE, `<e1 xsl:validation=\"preserve\">' TRUE, `\"strip\"' FALSE —
   the parent's strip replaces the annotation its own child just made,
   exactly as XSLT 3.0 §25.1's @each-contained-node `each of the contained nodes' says. NIL
   under preserve, under a validated construction (whose validator
   stamps), and inside a temporary tree (XSLT 3.0 §9.4: an implicit
   document node is preserve). :XQUERY — XQuery's constructors under
   `declare construction strip' (XQuery 3.1 §3.9.1.3) — strips as T does
   and keeps no copy's is-id or is-idrefs, which XSLT's strip keeps
   (%PB-CARRY-ANNOTATION; internal record of 2026-11-21).")

(defun annotate-current-element (builder type-uri type-local)
  "Stamp the OPEN element's record with the type Q{TYPE-URI}TYPE-LOCAL
   — xsl:copy validation=\"preserve\"'s xs:anyType (XSLT 3.0 §25.1)."
  (annotate-piece-node (make-piece-node :document (pb-document builder)
                                        :index (pb-current builder))
                       type-uri type-local))

(defun pb-default-element-type (builder type-uri type-local)
  "Every element BUILDER's tree holds answers the type Q{TYPE-URI}TYPE-LOCAL
   unless its record carries a type of its own — the tree's ELEMENT-TYPE,
   written ONCE per tree where ANNOTATE-CURRENT-ELEMENT writes per element.
   XQuery's construction mode preserve (XQuery 3.1 §3.9.1.3: `if
   construction mode is preserve, the type-name property is xs:anyType').
   A copy into the tree keeps what its source answers (%PB-CARRY-ANNOTATION
   compares against this default)."
  (setf (pd-element-type (pb-document builder)) (cons type-uri type-local))
  builder)

(defun annotate-current-attribute (builder uri local type-uri type-local)
  "Stamp the attribute Q{URI}LOCAL of the OPEN element with the type
   Q{TYPE-URI}TYPE-LOCAL — the write port xsl:attribute needs after
   validating its value under type=/validation= (XDM 3.1 §6.3.2: the
   attribute's schema-type is what attribute(N, T) and dm:typed-value
   read). Finds the record by name among the element's attributes,
   early or late; a name not there is a no-op."
  (let* ((doc (pb-document builder))
         (element (pb-current builder))
         (count (aref (pd-attr-counts doc) element))
         (candidates (append (loop for a from (1+ element) to (+ element count)
                                   collect a)
                             (gethash element (pd-late-attributes doc)))))
    (dolist (record candidates)
      (let ((name (aref (pd-qnames doc) (aref (pd-name-ids doc) record))))
        (when (and name
                   (string= (second name) (or local ""))
                   (string= (third name) (or uri "")))
          (annotate-piece-node (make-piece-node :document doc :index record)
                               type-uri type-local)
          (return record))))))

(defun pb-append-text (builder string)
  "Append text, merging adjacent runs into ONE record (XSLT 3.0
   §5.7.1). A run
   that tails the fresh buffer extends in place; otherwise the
   combined bytes are re-appended and the slice moves."
  (when (and string (plusp (length string)))
    (let* ((doc (pb-document builder))
           (top (first (pb-stack builder))))
      (if (pb-last-was-text builder)
          (let ((previous (cdr top)))
            (multiple-value-bind (off len) (pd-append-fresh doc string)
              (if (and (zerop (aref (pd-content-buffers doc) previous))
                       (= (+ (aref (pd-content-offs doc) previous)
                             (aref (pd-content-lens doc) previous))
                          off))
                  (incf (aref (pd-content-lens doc) previous) len)
                  ;; The previous run's slice is elsewhere (a blit, or
                  ;; interleaved fresh bytes): materialise the combined
                  ;; run once and move the slice.
                  (let ((combined (concatenate 'string
                                               (pn-content (piece-node-at
                                                            doc previous))
                                               string)))
                    (multiple-value-bind (o l) (pd-append-fresh doc combined)
                      (setf (aref (pd-content-buffers doc) previous) 0
                            (aref (pd-content-offs doc) previous) o
                            (aref (pd-content-lens doc) previous) l))))
              (setf (aref (pd-content-strings doc) previous) nil)))
          (multiple-value-bind (off len) (pd-append-fresh doc string)
            (let ((record (pd-add-record doc 3 :parent (car top)
                                               :content-off off
                                               :content-len len)))
              (pb-append-child builder record)
              (setf (pb-last-was-text builder) t)))))))

(defun pb-append-raw-text (builder string)
  "Append STRING as a text record with the DISABLE-ESCAPING property (XSLT
   3.0 §26.2) — its own record, never merged with a neighbour either way,
   so the property belongs to exactly these characters. The serializer
   writes it unescaped (PD-RAW-TEXT)."
  (when (and string (plusp (length string)))
    (setf (pb-last-was-text builder) nil)
    (pb-append-text builder string)
    (let ((record (cdr (first (pb-stack builder)))))
      (setf (gethash record (pd-ensure-raw-text (pb-document builder))) t))
    ;; the next ordinary text starts a record of its own
    (setf (pb-last-was-text builder) nil)))

(defun pb-append-cdata-text (builder string)
  "Append STRING as a text record the serializer writes as a CDATA section
   (PD-CDATA-TEXT) — spec:xslt-40#generating-cdata “Generating CDATA Sections”: `The effect of setting cdata=\"yes\"
   (in cases where it has any effect at all) is as if the text node were
   wrapped in a containing element whose name is listed in the
   cdata-section-elements parameter'. Its own record, never merged with a
   neighbour either way, as PB-APPEND-RAW-TEXT's: `Unicode normalization
   does not operate across the boundary between a CDATA and a non-CDATA
   text node.' A deep copy does not carry the mark (PB-COPY-TEXT-OR-COMMENT):
   the request has effect only when `The text node is not used as input to
   the process of constructing a temporary tree.'"
  (when (and string (plusp (length string)))
    (setf (pb-last-was-text builder) nil)
    (pb-append-text builder string)
    (let ((record (cdr (first (pb-stack builder)))))
      (setf (gethash record (pd-ensure-cdata-text (pb-document builder))) t))
    (setf (pb-last-was-text builder) nil)))

(defun raw-text-node-p (node)
  "Is NODE a text record PB-APPEND-RAW-TEXT made — one carrying the
   DISABLE-ESCAPING property (XSLT 3.0 §26.2)? Only a piece node can be."
  (and (piece-node-p node)
       (let ((raw (pd-raw-text (pn-document node))))
         (and (plusp (hash-table-count raw))
              (gethash (pn-live-index node) raw)
              t))))

(defun pb-append-text-node (builder string)
  "PB-APPEND-TEXT for a SEQUENCE, not for content: a zero-length
   STRING still becomes a text record. `An xsl:text element may be
   empty, in which case the result of evaluating the instruction is a
   text node whose string value is the zero-length string' (XSLT 3.0
   §11.4.2); as an item of a sequence that node exists, is counted,
   and — XSLT 3.0 §5.7.1 joining `consecutive' strings at its step 3
   before removing zero-length text nodes at its step 6 — keeps the atomics
   either side of it apart when the sequence later forms content.
   PB-APPEND-TEXT's refusal is content's rule (step 6), right for a
   tree and wrong for the one-shot builder the sequence sink
   materialises a text event through: a typed variable holding
   `'|'`, `<xsl:text/>`, `''` counted 2 items and emitted `| `."
  (if (plusp (length string))
      (pb-append-text builder string)
      (let ((doc (pb-document builder))
            (top (first (pb-stack builder))))
        (multiple-value-bind (off len) (pd-append-fresh doc "")
          (pb-append-child builder
                           (pd-add-record doc 3 :parent (car top)
                                                :content-off off
                                                :content-len len))
          (setf (pb-last-was-text builder) t)))))

(defun pb-append-comment (builder string)
  (let ((doc (pb-document builder)))
    (multiple-value-bind (off len) (pd-append-fresh doc (or string ""))
      (pb-append-child builder
                       (pd-add-record doc 4 :parent (pb-current builder)
                                            :content-off off
                                            :content-len len))))
  (setf (pb-last-was-text builder) nil))

(defun pb-append-processing-instruction (builder target data)
  (let ((doc (pb-document builder)))
    (multiple-value-bind (off len) (pd-append-fresh doc (or data ""))
      (pb-append-child builder
                       (pd-add-record doc 5 :parent (pb-current builder)
                                            :name-id (pd-intern-name
                                                      doc nil target nil)
                                            :content-off off
                                            :content-len len))))
  (setf (pb-last-was-text builder) nil))

(defun pb-mark-non-inheriting (builder)
  "Record xsl:copy/@inherit-namespaces=\"no\" on the open element;
   applied to the STP element at materialisation."
  (setf (gethash (pb-current builder)
                 (pd-ensure-non-inheriting (pb-document builder)))
        t))

(defun %local-namespaces-mark ()
  "The mark of an element that keeps its own namespace nodes from its
   descendants, by whose rule the copy is made (PB-MARK-LOCAL-NAMESPACES)."
  (if *stylesheet-namespace-nodes* :withheld :local))

(defun pb-mark-local-namespaces (builder &optional (mark (%local-namespaces-mark)))
  "Record that the open element's OWN namespace nodes are not inherited
   by its descendants — what it inherited still passes through, unlike
   PB-MARK-NON-INHERITING's boundary, which withholds everything. The
   value :LOCAL or :WITHHELD in the same table (PD-NON-INHERITING; T is the
   boundary). Under :WITHHELD, the stylesheet's, a binding of the element's
   also STOPS an outer one of the same name, and an element in no namespace an
   outer default, which XSLT 3.0 §5.7.1 asks of `an intermediate element';
   XQuery 3.1 §3.9.1.3 has no such words, and its copies keep :LOCAL
   (%LOCAL-NAMESPACES-MARK; internal record of 2026-12-04).

   xsl:copy-of copy-namespaces=\"no\" (XSLT 3.0 §11.9.1): `none of the
   namespace nodes are copied: however, namespace nodes will still be
   created in the result tree as required by the namespace fixup
   process', and the attribute `affects all elements copied by this
   instruction'. A namespace node fixup creates on a copied element is
   that element's own; its copied children are not given it — while
   what is in scope where the copy lands still reaches them (XSLT30TS
   copy-1221 and copy-0614 are the two halves)."
  (let ((table (pd-ensure-non-inheriting (pb-document builder))))
    ;; a scope root that also keeps its own bindings to itself
    ;; (PB-MARK-COPY-NOT-INHERITING)
    (setf (gethash (pb-current builder) table)
          (if (member (gethash (pb-current builder) table) '(:root :local-root))
              :local-root
              mark))))

(defun %pb-mark-scope-root (doc index)
  "Make the element record INDEX of DOC a scope root in PD-NON-INHERITING:
   :ROOT, or :LOCAL-ROOT over a :LOCAL or T mark already there (both
   withhold its own bindings from its children, and a root keeps that).
   The one writer of the two root values (PB-MARK-COPY-NOT-INHERITING,
   %PB-COPY-INHERITED)."
  (let ((table (pd-ensure-non-inheriting doc)))
    (journaled-setf doc
                    (gethash index table)
                    (case (gethash index table)
                      ((nil :root) :root)
                      (t :local-root)))))

(defvar *copy-landing* nil
  "Where the copy being made lands, for each copied element whose original lacks
   a prefix its original parent has (%PB-MARK-COPY-BOUNDARY): NIL, no landing
   it inherits from — such an element is a scope root; :INHERIT, bound by
   XQuery's copies under copy-namespaces inherit (XQuery 3.1 §3.9.1.3 Content:
   `the copied node inherits all the in-scope namespaces of the constructed
   node, augmented and overridden by the in-scope namespaces of the original
   element that were preserved', of every one of the `copied nodes', below the
   top as at it); :PROPAGATE, bound by the Update Facility's insert under
   inherit (XQUF 3.0 §8.2.7 upd:propagateNamespace: the target's prefixes, not
   its default); and (MODE . DEPTH) once a copy has begun, DEPTH the builder's
   stack depth at the element it lands in (PB-APPEND-COPY). XSLT never binds
   it: XSLT 3.0 §5.7.1 stops a namespace node at `an intermediate element'
   that has one of that name, which the scope root is (internal record of 2026-12-04). internal record of 2026-12-05.")

(defun %pb-mark-copy-boundary (doc index depth)
  "Make the element record INDEX of DOC, a copied element at builder stack
   DEPTH that keeps its own bindings and not its copied parent's, the boundary
   its copy's landing asks (*COPY-LANDING*): under a landing at stack depth L,
   the distance DEPTH - L to it, which IN-SCOPE-NAMESPACE-BINDINGS walks past
   to the landing's scope (%SCOPE-PARENT); with no landing (none bound, or
   the element no deeper than it), a scope root
   (%PB-MARK-SCOPE-ROOT), as every such copy was until internal record of 2026-12-05. The one
   writer of the boundary, for the three ways a copy reaches it: the tree
   copy (%PB-COPY-INHERITED), the blit of an XML 1.1 undeclaration
   (%PB-BLIT-UNDECLARED), and an element XQuery builds in place as the copy
   of an enclosed expression's (XQUERY::PE-EMIT-CHILDREN)."
  (let ((landing *copy-landing*))
    (if (and (consp landing) (> depth (cdr landing)))
        (setf (gethash index (pd-ensure-non-inheriting doc)) (- depth (cdr landing)))
        (%pb-mark-scope-root doc index))))

(defun pb-mark-copy-not-inheriting (builder)
  "Record that the element just appended under the open element — a copy
   — inherits none of the open element's namespaces: a scope ROOT in
   PD-NON-INHERITING, whose own bindings count and nothing above it does.
   :ROOT; :LOCAL-ROOT when the copy was already :LOCAL (copy-namespaces
   no-preserve, PB-MARK-LOCAL-NAMESPACES) or a T boundary, since both
   already withhold its own bindings from its children.

   XQuery 3.1 §3.9.1.3 Content: `If copy-namespaces mode specifies
   no-inherit, the copied node does not inherit any in-scope namespaces
   from the constructed node.' The other two marks are about what an
   element hands DOWN; this one is about what a copy takes from UP, which
   is why it is a third value rather than either. Until 2026-10-08 there
   was no such boundary and every copy inherited (QT3 copynamespace-17)."
  (let ((copy (pb-last-appended-node builder)))
    (when (and copy (eq (node-type copy) :element))
      (%pb-mark-scope-root (pb-document builder) (pn-index copy)))))

(defun pb-landing (builder mode)
  "*COPY-LANDING*'s value for a copy landing in BUILDER's open element under
   MODE (:INHERIT or :PROPAGATE) — what a copy made outside PB-APPEND-COPY
   binds, XQuery's element built in place as a copy (internal record of 2026-12-05)."
  (cons mode (length (pb-stack builder))))

(defun pb-mark-copy-boundary (builder)
  "Record that the element just appended under the open element keeps its
   own bindings and not the open element's: the boundary of a copy landing
   where *COPY-LANDING* says (%PB-MARK-COPY-BOUNDARY), or with no landing a
   scope root, as PB-MARK-COPY-NOT-INHERITING makes it (internal record of 2026-12-05)."
  (let ((element (pb-last-appended-node builder)))
    (when (and element (eq (node-type element) :element))
      (%pb-mark-copy-boundary (pb-document builder) (pn-index element)
                              (1+ (length (pb-stack builder)))))))

;;; ------------------------------------------------------------------
;;; Copying subtrees in: the blit, and the generic walk

(defvar *copy-element-default-text* nil
  "NIL, or a function of a source ELEMENT answering the string a deep copy
   gives it as a TEXT node, its last child, in place of every text child it
   has — an element that takes a schema default or fixed value, or a valid
   element of simple content whose schema normalized value is not its text
   (XDM 3.1 §6.2.4 Construction from a PSVI, `plus an optional single Text
   Node whose string value is the [schema normalized value]'; internal record of 2026-12-05).
   XDM 3.1 §3.3.1.1: `where a fixed or
   default value for an element is defined in the schema, and the element
   takes this default value, a text node will be created to contain the
   value, even though there are no character information items
   representing the value in the PSVI. The position of this text node
   relative to any comment or processing instruction children is
   implementation-dependent.' Bound by XSLT::VALIDATE-DOCUMENT-APPLYING-
   DEFAULTS around a copy of what it validated (XQuery's validate, since
   2026-10-09; a source validated in place, L1b) — always WALKED
   (PB-WALK-COPY): PB-APPEND-COPY does not blit a scaffold element while
   this is bound, since the blit appends records the default has none of.")

(defun pb-append-copy (builder node &key (copy-namespaces t))
  "Copy NODE's subtree into the result. A SLICE-NODE element subtree
   is THE BLIT: its records are appended referencing the scaffold's
   own buffers, and no content byte is copied. Everything else walks
   the navigator generics, mirroring copy-element-to-stp's namespace
   behaviour so the two sinks' bytes agree.

   A landing mode a caller bound (*COPY-LANDING*) is made the open
   element's here, where the copy lands (internal record of 2026-12-05)."
  (when (keywordp *copy-landing*)
    (return-from pb-append-copy
      (let ((*copy-landing* (cons *copy-landing* (length (pb-stack builder)))))
        (pb-append-copy builder node :copy-namespaces copy-namespaces))))
  (ecase (node-type node)
    (:document
     (dolist (child (child-nodes node))
       (pb-append-copy builder child :copy-namespaces copy-namespaces)))
    (:attribute
     ;; The copied attribute keeps its annotation by the rule the
     ;; element walk applies to attributes (%PB-CARRY-ANNOTATION) —
     ;; a LONE attribute copy carried none, so `xsl:copy-of select=
     ;; "@a"' / the deep-copy rule into an as="attribute()" variable
     ;; lost xs:boolean (XSLT30TS match-263, 2026-09-06).
     (%pb-carry-annotation
      builder
      (pb-add-attribute builder
                        (piece-copy-prefix node) (local-name node)
                        (namespace-uri node) (string-value node))
      node))
    ((:text :comment)
     (pb-copy-text-or-comment builder node))
    (:processing-instruction
     (pb-append-processing-instruction builder (or (local-name node) "")
                                       (string-value node)))
    (:element
     ;; …walked, not blitted, while a validation's element defaults are
     ;; being inserted (*COPY-ELEMENT-DEFAULT-TEXT*): the blit appends a
     ;; scaffold's records, and the default has none (L1b, 2026-10-09)
     (if (and (slice-node-p node) (null *copy-element-default-text*))
         (pb-blit-checked builder node copy-namespaces)
         (pb-walk-copy builder node copy-namespaces nil)))
    (:namespace nil)))

(defun piece-copy-prefix (node)
  (let ((qname (qualified-name node)))
    (when (and (stringp qname) (plusp (length qname)))
      (let ((colon (position #\: qname)))
        (when colon (subseq qname 0 colon))))))

(defun %pd-record-default-type (doc record untyped)
  "What RECORD of DOC answers with no type id of its own: DOC's
   ELEMENT-TYPE for an element, when DOC has one; else UNTYPED, the
   unvalidated default of the record's kind."
  (or (and (pd-element-type doc) (= (aref (pd-kinds doc) record) 1)
           (pd-element-type doc))
      untyped))

(defun %pb-carry-annotation (builder record source)
  "The copy at RECORD takes SOURCE's type annotation — or the unvalidated
   default when the copy is made under strip (*COPY-STRIPS-ANNOTATIONS*,
   *CONSTRUCTION-STRIPS-ANNOTATIONS*) — and keeps its is-id / is-idrefs
   property either way (XSLT 3.0 §25.1), except under XQuery's strip
   (:XQUERY), which keeps neither (XQuery 3.1 §3.9.1.3). Something is WRITTEN only where
   that answer differs from what the record answers unwritten, its tree's
   default (%PD-RECORD-DEFAULT-TYPE): an untyped element copied into a
   tree whose elements default to xs:anyType (XQuery 3.1 §3.9.1.3, the
   preserved type-name of a copied node) takes +UNTYPED-ELEMENT-TYPE-ID+,
   and an xs:anyType element copied into such a tree takes nothing — the
   per-tree default is what keeps construction under preserve cheap
   (2026-10-08). Elements and attributes alike; one body so PB-WALK-COPY's
   two loops agree by construction."
  (when record
    (let* ((doc (pb-document builder))
           (ann (type-annotation source))
           (untyped (default-type-annotation source))
           (want (if (or *copy-strips-annotations* *construction-strips-annotations*)
                     untyped
                     ann))
           ;; the property XSLT's STRIP keeps (XSLT 3.0 §25.4: `The values of
           ;; the is-id and is-idrefs properties are unchanged'), asked of
           ;; SOURCE while it still has its annotation and typed value, so
           ;; a list or union type keeps it too (2026-10-11); a copy that
           ;; keeps the annotation needs no mark and asks nothing. XQuery's
           ;; strip (*CONSTRUCTION-STRIPS-ANNOTATIONS* :XQUERY) keeps none:
           ;; XQuery 3.1 §3.9.1.3, a copied element's `nilled, is-id, and
           ;; is-idrefs properties are set to false', an attribute's
           ;; `is-idrefs property is set to false' and its is-id true only
           ;; for xml:id, which is an ID by its name (internal record of 2026-11-21)
           (id-kind (and (equal want untyped)
                         (not (eq *construction-strips-annotations* :xquery))
                         (or (node-id-kind source) (annotation-id-kind ann source))))
           (default (%pd-record-default-type doc record untyped)))
      (cond
        ((not (equal want untyped))
         (unless (equal want default)
           (annotate-piece-node (make-piece-node :document doc :index record)
                                (car want) (cdr want))))
        (id-kind
         (mark-piece-node-id-kind (make-piece-node :document doc :index record) id-kind))
        ((not (equal untyped default))
         (mark-piece-node-untyped (make-piece-node :document doc :index record)))))))

(defun %pb-given-text (node)
  "The text *COPY-ELEMENT-DEFAULT-TEXT* gives the copy of the element NODE, or
   NIL — out of PB-WALK-COPY for the complexity ratchet."
  (and *copy-element-default-text* (funcall *copy-element-default-text* node)))

(defun %pb-insert-default-text (builder given)
  "GIVEN, the text *COPY-ELEMENT-DEFAULT-TEXT* gives the copy of an element, if
   any and not empty, appended — out of PB-WALK-COPY for the complexity ratchet."
  (when (plusp (length given)) (pb-append-text builder given)))

(defun %pb-copy-unless-given (builder child given)
  "CHILD, a text or comment node, copied — but not a text node of an element whose
   text the copy is GIVEN (*COPY-ELEMENT-DEFAULT-TEXT*): that text stands in place
   of all of them (internal record of 2026-12-05); nor, in that copy of a tree just validated, a
   whitespace text node the validation marked insignificant
   (EMPTIED-WHITESPACE-NODE-P): XDM 3.1 const-psvi-text empties it and
   const-infoset-text discards an empty text node, as the blit the copy is
   walked in place of drops it (PB-BLIT-TEXT). Out of PB-WALK-COPY for the
   complexity ratchet."
  (unless (and (eq (node-type child) :text)
               (or given
                   (and *copy-element-default-text* (emptied-whitespace-node-p child))))
    (pb-copy-text-or-comment builder child)))

(defun %pb-copy-inherited (builder in-scope inherited)
  "The scope PB-WALK-COPY may count on its open copy inheriting: INHERITED
   (the source parent's scope), unless the source element's IN-SCOPE lacks
   a prefixed binding INHERITED has. XML cannot undeclare a prefix, so the
   only faithful copy of such an element is a scope root that declares its
   whole scope (%PB-MARK-SCOPE-ROOT) — and then NIL is returned. The source
   is itself a copy made under XQuery's no-inherit (XQuery 3.1 §3.9.1.3,
   PB-MARK-COPY-NOT-INHERITING); copied again with its parent, it took the
   parent's prefixes back until 2026-10-08 (QT3 copynamespace-18). In a
   stylesheet's copy (*STYLESHEET-NAMESPACE-NODES*) each such prefix is
   recorded undeclared on it and no more: the element still inherits what
   else the copy's new parent hands down (XSLT 3.0 §5.7.1; internal record of 2026-12-04)."
  (let ((lacked (remove-if (lambda (binding)
                             (or (zerop (length (car binding)))
                                 (assoc (car binding) in-scope :test #'string=)))
                           inherited)))
    (cond ((null lacked) inherited)
          (*stylesheet-namespace-nodes*
           (dolist (binding lacked inherited)
             (pb-declare-namespace builder (car binding) "" :errorp nil)))
          ;; a scope root, or, where the copy lands under inherit, the
          ;; boundary that still takes the landing's (internal record of 2026-12-05)
          (t (%pb-mark-copy-boundary (pb-document builder) (pb-current builder)
                                     (length (pb-stack builder)))
             ;; …which takes the landing's default too, unless its source
             ;; parent's was one it had not: that absence it keeps (internal record of 2026-12-05);
             ;; and the Update Facility propagates no default (XQUF 3.0 §8.2.7)
             (when (and (consp *copy-landing*)
                        (not (assoc "" in-scope :test #'string=))
                        (or (eq (car *copy-landing*) :propagate)
                            (plusp (length (cdr (assoc "" inherited :test #'string=))))))
               (pb-declare-namespace builder "" "" :errorp nil))
             nil))))

(defun %pb-binding-inherited-p (binding inherited)
  "Has an element copied under one whose scope is INHERITED no need to declare
   BINDING, one of its own? It is the parent's; or, in a stylesheet's copy, it
   is an undeclared default with no default there to undo — at the copied node
   always, INHERITED being empty (UNDECLARATION-NO-NODE-P)."
  (let ((uri (cdr (assoc (car binding) inherited :test #'string=))))
    (or (equal uri (cdr binding))
        (and (undeclaration-no-node-p binding) (zerop (length uri))))))

(defun pb-walk-copy (builder node copy-namespaces inherited)
  "The generic deep copy — same shape as copy-element-to-stp: the top
   of a copy declares every in-scope binding except the element's own
   prefix; interior elements declare only what their parent's scope
   does not already carry.

   Since arc 3 (2026-08-21) an EXPLICIT type annotation on the source
   element rides the copy: xsl:*/@validation and @type validate a
   sub-built tree and blit it into the principal result through this
   very walk, and losing the PSVI in transit made the validated root
   answer `element(*, xs:untyped)` (validation-1601's exact
   assertion). Only a non-default annotation is carried — the untyped
   defaults are the ACCESSOR's answer for an absent column, not data
   to copy. Attribute annotations are NOT yet carried (PB-ADD-
   ATTRIBUTE may replace rather than append, so the created record
   is not in hand here) — recorded approximation."
  (%pb-carry-annotation builder
                        (pb-start-element builder (piece-copy-prefix node)
                                          (local-name node) (namespace-uri node))
                        node)
  (let ((prefix (or (piece-copy-prefix node) "")))
    (when copy-namespaces
      (let ((in-scope (in-scope-namespace-bindings node)))
        ;; A scaffold hands every element under one declaring ancestor
        ;; the SAME scope object, so an interior element whose scope is
        ;; EQ to its parent's has nothing its parent did not already
        ;; provide — the loop below would declare nothing.
        (unless (eq in-scope inherited)
          (setf inherited (%pb-copy-inherited builder in-scope inherited))
          (dolist (binding in-scope)
            (unless (or (equal (car binding) prefix)
                        (%pb-binding-inherited-p binding inherited))
              (pb-declare-namespace builder (car binding) (cdr binding)
                                    :errorp nil)))
          ;; A default the parent's scope has and this element's does
          ;; not: the deep copy keeps the element's own namespace nodes,
          ;; so the default must not reach it — the undeclaration. A
          ;; prefixed element only; an unprefixed one's own name decides
          ;; its default. Lost until 2026-10-05: a child of an
          ;; inherit-namespaces="no" element, copied out of a template's
          ;; as= sequence, took its parent's default back (namespace-0913).
          (let ((parent-default (cdr (assoc "" inherited :test #'string=))))
            (when (and (plusp (length prefix))
                       parent-default (plusp (length parent-default))
                       (not (assoc "" in-scope :test #'string=)))
              (pb-declare-namespace builder "" "" :errorp nil))))
        (setf inherited in-scope))))
  ;; copy-namespaces="no": what fixup creates on this copy is its own —
  ;; its copied children do not inherit it (PB-MARK-LOCAL-NAMESPACES).
  ;; Until 2026-10-06 a copied <a a:att>'s fixup a=… reached its copied
  ;; <aa> child (XSLT30TS copy-1221).
  (unless copy-namespaces
    (when (some (lambda (c) (eq (node-type c) :element)) (child-nodes node))
      (pb-mark-local-namespaces builder)))
  (dolist (attribute (attributes node))
    ;; The attribute's annotation rides the copy exactly as the
    ;; element's does above (validated attributes answered
    ;; attribute(*, xs:untypedAtomic) TRUE once blitted into the
    ;; principal, 2026-09-04) — PB-ADD-ATTRIBUTE now hands back the
    ;; record it wrote, replaced or appended.
    (%pb-carry-annotation builder
                          (pb-add-attribute builder (piece-copy-prefix attribute)
                                            (local-name attribute) (namespace-uri attribute)
                                            (string-value attribute))
                          attribute))
  ;; an element whose text validation gives (*COPY-ELEMENT-DEFAULT-TEXT*): a
  ;; schema default or fixed value, or its schema normalized value (internal record of 2026-12-05)
  (let ((given (%pb-given-text node)))
    (dolist (child (child-nodes node))
      (ecase (node-type child)
        (:element (pb-walk-copy builder child copy-namespaces inherited))
        ((:text :comment) (%pb-copy-unless-given builder child given))
        (:processing-instruction
         (pb-append-processing-instruction builder (or (local-name child) "")
                                           (string-value child)))
        ((:attribute :namespace :document) nil)))
    ;; …its one text node (XDM 3.1 §6.2.4 Construction from a PSVI), last,
    ;; after its comments and processing instructions, where a stream, which
    ;; learns at its end tag that it takes one, has it (internal record of 2026-12-04)
    (%pb-insert-default-text builder given))
  (pb-end-element builder))

(defun pb-blit-text (builder slice)
  "A text node from a scaffold: reference its buffer — unless a run is
   open, in which case the merge materialises the string once."
  ;; XDM 3.1 const-infoset-text: "an empty Text Node will be discarded
  ;; when its parent is constructed" — and a whitespace node PSVI
  ;; construction emptied is one, so its copy is no node at all; the
  ;; buffer still holds the whitespace, which came back here
  ;; (strip-space-007/008, 2026-10-05)
  (when (slice-node-insignificant-p slice)
    (return-from pb-blit-text nil))
  (if (pb-last-was-text builder)
      (pb-append-text builder (string-value slice))
      (let* ((doc (pb-document builder))
             (scaffold (sn-document slice))
             (i (sn-index slice)))
        (multiple-value-bind (source-id decoded-id)
            (pd-register-scaffold doc scaffold)
          (let ((record (pd-add-record
                         doc 3 :parent (pb-current builder)
                               :content-buffer (if (logbitp 0 (aref (sd-flagbits
                                                                     scaffold) i))
                                                   decoded-id source-id)
                               :content-off (aref (sd-content-offs scaffold) i)
                               :content-len (aref (sd-content-lens scaffold) i))))
            (pb-append-child builder record)
            (setf (pb-last-was-text builder) t))))))

;;; ------------------------------------------------------------------
;;; Buffer-sliced nodes from other backends (PLAY play/cdom-lossless,
;;; 2026-10-05): a text or comment node that can say WHICH BYTES OF
;;; WHICH BUFFER it is — a code DOM projected over its file — is copied
;;; the scaffold's way: the buffer is registered once and the record
;;; references it, so an identity transform over a source file copies
;;; no byte of it.

(defgeneric node-buffer-slice (node)
  (:documentation "(values KEY OCTETS START END) when NODE's string value is
   the UTF-8 bytes [START, END) of OCTETS, a buffer identified by KEY;
   NIL for a node that is not a slice of any buffer.")
  (:method ((node t)) nil))

(defun pd-register-buffer (doc key octets)
  "The buffer id for OCTETS under KEY, registering it on first use."
  (let ((known (gethash key (pd-registered doc))))
    (if known
        (car known)
        (let ((id (fill-pointer (pd-buffers doc))))
          (vector-push-extend octets (pd-buffers doc))
          (setf (gethash key (pd-ensure-registered doc)) (cons id id))
          id))))

(defun pb-blit-buffer-slice (builder node)
  "Append text or comment NODE as a record over its buffer slice
   (NODE-BUFFER-SLICE); NIL, appending nothing, when NODE is no slice. A
   text node that follows an open text run merges, which materialises
   the run once (as PB-BLIT-TEXT does)."
  (multiple-value-bind (key octets start end) (node-buffer-slice node)
    (when key
      (let ((kind (ecase (node-type node) (:text 3) (:comment 4)))
            (doc (pb-document builder)))
        (if (and (= kind 3) (pb-last-was-text builder))
            (pb-append-text builder (string-value node))
            (let ((record (pd-add-record doc kind :parent (pb-current builder)
                                                  :content-buffer (pd-register-buffer doc key octets)
                                                  :content-off start
                                                  :content-len (- end start))))
              (pb-append-child builder record)
              (setf (pb-last-was-text builder) (= kind 3)))))
      t)))

(defun pb-copy-text-or-comment (builder node)
  "Copy text or comment NODE the cheapest way its backend allows: a scaffold
   text node by its record (PB-BLIT-TEXT), a buffer slice by reference
   (PB-BLIT-BUFFER-SLICE), anything else by value. One door for both copy
   paths — PB-APPEND-COPY and PB-WALK-COPY's children — so the choice is
   made once (it took PB-WALK-COPY to cc 22 when written into each,
   2026-10-05)."
  (ecase (node-type node)
    (:text (cond ((slice-node-p node) (pb-blit-text builder node))
                 ;; the DISABLE-ESCAPING property rides a deep copy (XSLT
                 ;; 3.0 §26.2): an element an as= template built is copied
                 ;; into the final tree through here
                 ((raw-text-node-p node) (pb-append-raw-text builder (string-value node)))
                 ((pb-blit-buffer-slice builder node))
                 (t (pb-append-text builder (string-value node)))))
    (:comment (or (pb-blit-buffer-slice builder node)
                  (pb-append-comment builder (string-value node))))))

(defun piece-source-octets (node)
  "The bytes of NODE's text and comment records in document order, each
   written from its own slice — a source file's unchanged regions come
   back byte for byte from the buffer they were registered from. Returns
   (values OCTETS FRESH-BYTES SLICED-BYTES): how many came from the fresh
   buffer (text the transform computed) and how many from a registered
   one."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (fresh 0) (sliced 0))
    (labels ((walk (n)
               (case (node-type n)
                 ((:text :comment)
                  (let* ((doc (pn-document n)) (i (pn-live-index n))
                         (id (aref (pd-content-buffers doc) i))
                         (off (aref (pd-content-offs doc) i))
                         (len (aref (pd-content-lens doc) i))
                         (buffer (aref (pd-buffers doc) id)))
                    (if (zerop id) (incf fresh len) (incf sliced len))
                    (loop for k from off below (+ off len)
                          do (vector-push-extend (aref buffer k) out))))
                 ((:element :document) (mapc #'walk (child-nodes n))))))
      (walk node))
    (values (coerce out '(simple-array (unsigned-byte 8) (*))) fresh sliced)))

(defun %pb-blit-carry-annotation (builder scaffold kind record node)
  "PB-BLIT's per-record annotation carry: an element (KIND 1) or
   attribute (KIND 2) record takes NODE's annotation by
   %PB-CARRY-ANNOTATION's rule, and only when SCAFFOLD has an annotation
   column at all — a never-validated scaffold pays nothing — or, for an
   element, when the target tree's elements default to a type of their
   own (PD-ELEMENT-TYPE: an untyped element blitted into an XQuery
   preserve tree stays xs:untyped, XQuery 3.1 §3.9.1.3; 2026-10-08). Its
   own function so the blit's loop stays under the complexity ratchet."
  (let ((ids (sd-type-ids scaffold)))
    (when (or ids (and (= kind 1) (pd-element-type (pb-document builder))))
      (cond ((or (= kind 1) (= kind 2))
             (%pb-carry-annotation builder record node))
            ;; A whitespace text node PSVI construction emptied (XDM
            ;; 3.1 const-psvi-text: "the content of the Text Node is the
            ;; zero-length string") stays empty in its copy, under
            ;; strip as under preserve — it is not an annotation a copy
            ;; may drop, and a copy that dropped it brought the
            ;; whitespace back (XSLT30TS strip-space-007/008,
            ;; 2026-10-05).
            ((and (= kind 3)
                  (< (sn-index node) (length ids))
                  (= (aref ids (sn-index node)) +insignificant-whitespace-type-id+))
             (mark-piece-node-insignificant
              (piece-node-at (pb-document builder) record)))))))

(defun %pb-blit-namespaces-no (doc scaffold map start end copy-namespaces)
  "copy-namespaces=\"no\" for a blitted run [START, END) of SCAFFOLD,
   whose records MAP holds (nothing to do when COPY-NAMESPACES is true):
   each copied element keeps what fixup creates on it to itself — the
   tree copy's rule (PB-WALK-COPY, PB-MARK-LOCAL-NAMESPACES), one :LOCAL
   mark per element with children — and the fixup itself, a prefixed
   attribute's binding on the element that carries it, as the tree
   copy's PB-ADD-ATTRIBUTE does. Missing until 2026-10-06: a blitted
   <a a:att> had no `a' in scope (the serializer's own fixup hid it in
   the output). A function of its own so PB-BLIT stays under its
   complexity ceiling."
  (unless copy-namespaces
    (loop for i from start below end
          for record = (aref map (- i start))
          for kind = (aref (sd-kinds scaffold) i)
          do (cond
               ((and (= kind 1) (>= (sd-first-child scaffold i) 0))
                (setf (gethash record (pd-ensure-non-inheriting doc)) (%local-namespaces-mark)))
               ((= kind 2)
                (destructuring-bind (prefix local uri)
                    (aref (pd-qnames doc) (aref (pd-name-ids doc) record))
                  (declare (ignore local))
                  (when (and prefix (plusp (length prefix)) uri (plusp (length uri)))
                    (push-ns-declaration doc (aref (pd-parents doc) record)
                                         (cons prefix uri)))))))))

(defun %pb-blit-undeclared (doc scaffold start i record)
  "Under a copy's landing (*COPY-LANDING*), the copy RECORD of the scaffold's
   element I, an interior element of the run blitted from START, whose
   declarations undeclare a prefix (XML 1.1's xmlns:p=\"\"; Namespaces in XML
   1.1 §6.1), or NIL when it is no such element. Its source parent has the
   prefix and it has not; XQuery 3.1 §3.9.1.3 has its copy inherit the
   landing's in-scope namespaces under its own, and an undeclared prefix is
   no namespace node of its own (XDM 3.1 §5.7), so the landing's binding of
   it reaches the copy: the copy declares the whole of its source's scope and
   is the copy's boundary (%PB-MARK-COPY-BOUNDARY) instead of carrying the
   undeclaration, which would hide the landing's. internal record of 2026-12-05."
  (let ((declared (gethash i (sd-ns-declarations scaffold))))
    (when (and (consp *copy-landing*)
               (some (lambda (b) (and (plusp (length (car b))) (zerop (length (cdr b))))) declared))
      (let* ((node (scaffold-node scaffold i))
             (scope (in-scope-namespace-bindings node)))
        (dolist (binding scope)
          (unless (or (string= (car binding) "xml")
                      (equal (car binding) (or (piece-copy-prefix node) "")))
            (push-ns-declaration doc record binding)))
        ;; the Update Facility propagates no default (XQUF 3.0 §8.2.7)
        (when (and (eq (car *copy-landing*) :propagate) (not (assoc "" scope :test #'string=)))
          (push-ns-declaration doc record (cons "" "")))
        (%pb-mark-copy-boundary doc record
                                (+ (cdr *copy-landing*)
                                   (loop for p = i then (sd-parent scaffold p)
                                         until (= p start)
                                         count t)
                                   1))
        t))))

(defun %pb-blit-interior-declarations (doc scaffold start i record)
  "PB-BLIT's namespace carriage for the scaffold's interior element I, blitted
   from START as RECORD: its own declarations, minus any that merely repeat
   what is already in scope at its parent — the tree copy's assoc check does
   the same — or, an XML 1.1 undeclaration where the copy lands under
   inherit, the copy's boundary (%PB-BLIT-UNDECLARED). Out of PB-BLIT for the
   complexity ratchet (internal record of 2026-12-05)."
  (unless (%pb-blit-undeclared doc scaffold start i record)
    (dolist (binding (gethash i (sd-ns-declarations scaffold)))
      (let ((parent-binding
              (namespace-uri-for-prefix
               (scaffold-node scaffold (sd-parent scaffold i))
               (car binding))))
        (unless (equal parent-binding (cdr binding))
          (push-ns-declaration doc record binding))))))

(defun pb-blit (builder slice &key (copy-namespaces t))
  "The record-run blit for an element subtree from a scaffold: append
   the whole contiguous run, remap the structure links, reference the
   scaffold's buffers for every content slice. Namespace carriage
   mirrors the tree copy: the TOP declares the source's in-scope
   bindings (minus its own prefix); interior elements keep their own
   declarations, minus any that merely repeat what is already in
   scope at their parent."
  (let* ((doc (pb-document builder))
         (scaffold (sn-document slice))
         (start (sn-index slice))
         (end (sn-subtree-end slice)))
    (multiple-value-bind (source-id decoded-id)
        (pd-register-scaffold doc scaffold)
      (let ((map (make-array (- end start) :element-type 'record-index
                                           :initial-element -1)))
        ;; First pass: append records, remembering the index mapping.
        (loop for i from start below end
              for kind = (aref (sd-kinds scaffold) i)
              for node = (scaffold-node scaffold i)
              for record
                = (ecase kind
                    (1 (pd-add-record doc 1
                        :name-id (pd-intern-name
                                  doc (piece-copy-prefix node)
                                  (local-name node) (namespace-uri node))))
                    (2 (pd-add-record doc 2
                        :name-id (pd-intern-name
                                  doc (piece-copy-prefix node)
                                  (local-name node) (namespace-uri node))
                        :content-buffer (if (logbitp 0 (aref (sd-flagbits
                                                              scaffold) i))
                                            decoded-id source-id)
                        :content-off (aref (sd-content-offs scaffold) i)
                        :content-len (aref (sd-content-lens scaffold) i)))
                    ((3 4 5)
                     (pd-add-record doc kind
                        :name-id (if (= kind 5)
                                     (pd-intern-name doc nil
                                                     (local-name node) nil)
                                     0)
                        :content-buffer (if (logbitp 0 (aref (sd-flagbits
                                                              scaffold) i))
                                            decoded-id source-id)
                        :content-off (aref (sd-content-offs scaffold) i)
                        :content-len (aref (sd-content-lens scaffold) i))))
              do (when (= kind 1)
                   (setf (aref (pd-attr-counts doc) record)
                         (sd-attr-count scaffold i)))
                 (setf (aref map (- i start)) record)
                 ;; The type annotation travels with the record, by the
                 ;; SAME rule the tree copy applies (%PB-CARRY-ANNOTATION:
                 ;; carried unless the copy is made under strip, the
                 ;; is-id mark kept either way). Until 2026-09-06 the
                 ;; blit carried none, so a validated scaffold element
                 ;; deep-copied by the built-in deep-copy rule — XSLT
                 ;; 3.0 §6.7.2's `xsl:copy-of select="." validation=
                 ;; "preserve"' — or by an explicit copy-of validation=
                 ;; "preserve" arrived xs:untyped (XSLT30TS match-262/
                 ;; 263). Only a scaffold that HAS an annotation column
                 ;; pays the per-record read.
                 (%pb-blit-carry-annotation builder scaffold kind record node))
        ;; Second pass: rewrite the structure links inside the run.
        (loop for i from start below end
              for record = (aref map (- i start))
              do (flet ((remap (v) (if (and (>= v start) (< v end))
                                       (aref map (- v start))
                                       -1)))
                   (setf (aref (pd-parents doc) record)
                         (let ((p (sd-parent scaffold i)))
                           (if (and (>= p start) (< p end))
                               (aref map (- p start))
                               -1))
                         (aref (pd-next-siblings doc) record)
                         (remap (sd-next-sibling scaffold i))
                         (aref (pd-first-children doc) record)
                         (remap (sd-first-child scaffold i)))))
        ;; The blit knows every run's end because it just laid the whole
        ;; block down in pre-order (spec §4.1).
        (unless (zerop (- end start))
          (pd-fill-run-ends doc (aref map 0)
                            (+ (aref map 0) (- end start))))
        ;; Namespace carriage, matching the tree copy's shape.
        (when copy-namespaces
          ;; The top is a fresh record with no declarations, so the
          ;; source's (shared) scope list can be recorded whole, minus
          ;; the top's own prefix — same result as pushing each binding,
          ;; without the per-binding probe. Its list is memoised on the
          ;; builder exactly as PB-DECLARE-NAMESPACES does, so repeated
          ;; blits from one scope share one object.
          (let ((filtered (%pb-scope-minus builder
                                           (in-scope-namespace-bindings slice)
                                           (piece-copy-prefix slice))))
            (when filtered
              (setf (gethash (aref map 0) (pd-ensure-ns-declarations doc)) filtered)))
          (loop for i from (1+ start) below end
                when (= (aref (sd-kinds scaffold) i) 1)
                  do (%pb-blit-interior-declarations doc scaffold start i
                                                     (aref map (- i start)))))
        ;; copy-namespaces="no": each copied element keeps what fixup
        ;; creates on it to itself — the tree copy's rule (PB-WALK-COPY,
        ;; PB-MARK-LOCAL-NAMESPACES), one mark per element with children
        (%pb-blit-namespaces-no doc scaffold map start end copy-namespaces)
        ;; Wire the top of the run into the open element.
        (let ((top (aref map 0)))
          (setf (aref (pd-parents doc) top) (pb-current builder))
          (pb-append-child builder top))
        (setf (pb-last-was-text builder) nil)))))

(defun push-ns-declaration (doc record binding)
  (let ((declared (gethash record (pd-ns-declarations doc))))
    (unless (assoc (car binding) declared :test #'string=)
      ;; APPEND: DECLARED may be a scope list shared with a scaffold.
      (journaled-setf doc
                      (gethash record (pd-ensure-ns-declarations doc))
                      (append declared (list (cons (car binding) (cdr binding))))))))

;;; ------------------------------------------------------------------
;;; Materialisation — the piece document as an STP tree
;;;
;;; Historical: the CL serialiser WAS a SAX pipeline over STP (character
;;; maps, empty-element policy, doctype — serializer/), and the honest v1
;;; reused ALL of it: the finished pieces materialised into one STP
;;; document and serialisation proceeded exactly as tree mode's did.
;;; Since 2026-08-18 (3d4a336c7) a piece result is serialised by
;;; PIECE-TO-XML-OCTETS (piece-xml.lisp), with no STP; the
;;; materialisation is PIECE-MATERIALIZE-STP in the optional dom-stp
;;; system, an exit for a caller that wants an STP tree.
;;; The pipeline benefit — a navigator-readable result with no
;;; serialise/reparse between stages — needs no serialiser at all;
;;; a native SAX driver over the records is the recorded v2.

