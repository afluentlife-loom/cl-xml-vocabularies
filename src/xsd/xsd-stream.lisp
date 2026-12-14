;;;; xsd-stream.lisp — the XSD validator on fold taps and obligations
;;;;
;;;; Streamed validation step X on Layers T and V
;;;; (docs/backlog/streamed-validation.xhtml, "Step X on fold taps and
;;;; obligations", XT1, intel-xt, 2026-10-20; the DTD validator's pattern is
;;;; SW1's DTD-VALIDATING-TAP). The per-element frames of
;;;; instance-validator.lisp — %VFRAME-OPEN, %VFRAME-CHILD, %VFRAME-TEXT,
;;;; %VFRAME-CLOSE, which %DRIVE-TREE moves over a built tree — moved by a
;;;; fold tap instead, so one tap validates a stream (STREAM-ADD-FOLD-TAP)
;;;; or a tree (TREE-DRIVE-FOLD-TAP):
;;;;
;;;;   - the start tag settles the declaration, the governing type and the
;;;;     attributes, and steps the parent's content automaton — a child the
;;;;     model refuses fails at its own start tag;
;;;;   - each element's content model is a :CONTENT obligation, whose check
;;;;     is the frame's close;
;;;;   - a forward IDREF is a :DOCUMENT obligation, discharged early when its
;;;;     ID arrives, else judged at end-document;
;;;;   - identity constraints are a :SCOPE obligation whose check is
;;;;     XSD-TAP-SCOPE-CHECK, the seam step K (the x86-64 Linux machine) specialises.
;;;;
;;;; A validating stream annotates provisionally (XSLT 3.0 §2.12): each
;;;; element opened against a named governing type carries it from its start
;;;; tag, through *STREAM-PROVISIONAL-ANNOTATIONS*.

(in-package #:cl-xml-vocabularies/xsd)

;;; ------------------------------------------------------------------
;;; Provisional annotations
;;; ------------------------------------------------------------------

(defvar *stream-provisional-annotations*
  (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "Stream node or stream attribute → the (URI . LOCAL) type a validating
   stream gave it: XSLT 3.0 §2.12, a validator running in tandem presents
   element nodes with a provisional type annotation. An element's is its
   governing type, written at its start tag; an attribute's is written with
   its verdict. A stream node has no type column, so the table is the
   column; weak on the key, as *STREAM-SNAPSHOTS* is, so a finished
   stream's entries go with its nodes (2026-10-20, XT1).")

(defun stream-provisional-annotation (node)
  "NODE's provisional annotation (*STREAM-PROVISIONAL-ANNOTATIONS*), or NIL."
  (let ((table *stream-provisional-annotations*))
    (and (plusp (hash-table-count table))
         (values (gethash node table)))))

(defmethod nav:type-annotation ((n nav:stream-node))
  (or (stream-provisional-annotation n) (call-next-method)))

(defmethod nav:type-annotation ((n nav:stream-attribute))
  (or (stream-provisional-annotation n) (call-next-method)))

(defun %note-provisional-annotation (node type)
  "NODE given TYPE's name provisionally, when TYPE has one and NODE is a
   stream's."
  (let ((name (and type (xsd-type-qname type))))
    (when (and name (or (nav:stream-node-p node) (nav:stream-attribute-p node)))
      (setf (gethash node *stream-provisional-annotations*)
            (cons (qname-namespace name) (qname-local name))))))

;;; ------------------------------------------------------------------
;;; The tap
;;; ------------------------------------------------------------------

(defclass xsd-validating-tap (nav:obligation-validator)
  ((ctx :initarg :ctx :reader xvt-ctx
        :documentation "The VCTX the frames accumulate into, STREAMED.")
   (type :initarg :type :initform nil :reader xvt-type
         :documentation "The type the root is validated against (the
          xsl:*/@type seam), or NIL for declaration lookup.")
   (provisional :initarg :provisional :initform t :reader xvt-provisional
                :documentation "Whether elements are annotated at their start tag.")
   (unit :initform nil :accessor %xvt-unit
         :documentation "The obligation a complaint made now is found under.")
   (node :initform nil :accessor %xvt-node
         :documentation "The node a complaint made now is located at.")
   (idrefs-seen :initform '() :accessor %xvt-idrefs-seen
                :documentation "The IDREF records (the ID table's :IDREFS) already
                 looked at: the list as it stood, newest first.")
   (id-count :initform 0 :accessor %xvt-id-count
             :documentation "The ID table's count when last looked at.")
   (waiting :initform (make-hash-table :test 'equal) :reader %xvt-waiting
            :documentation "ID value → the :DOCUMENT obligations of the forward
             IDREFs waiting for it, newest first.")
   (found :initform '() :accessor %xvt-found
          :documentation "The Layer V violations reported, newest first: what an
           obligation's check found is the cells it added.")
   (constrained :initform (make-hash-table :test 'eq) :reader %xvt-constrained
                :documentation "Open element → its frame, for each whose declaration
                 has a value constraint and which is assessed and not nilled: empty
                 for nearly every schema, so an element's end asks its count alone
                 (%XVT-DEFAULT-TEXT; internal record of 2026-12-04).")
   (unjudged :initform '() :accessor xsd-tap-unjudged-scopes
             :documentation "The :SCOPE obligations XSD-TAP-SCOPE-CHECK's default
              method left unjudged, newest first."))
  (:documentation
   "VALIDATE-INSTANCE's frames on Layer T and Layer V
    (docs/backlog/streamed-validation.xhtml, XT1, 2026-10-20): a fold tap
    whose state for an assessed element is its :CONTENT obligation (DATA its
    VFRAME), :ROOT for the document node, NIL otherwise. Each complaint is
    also a Layer V VIOLATION, XTTE1510 or — document-level — XTTE1555, the
    codes XSLT's strict seam raises. One tap, two drivers: XSD-VALIDATE-STREAM
    and XSD-VALIDATE-TREE."))

(defgeneric xsd-tap-scope-check (tap obligation)
  (:documentation
   "A :SCOPE obligation is discharged — the close of an element whose
    declaration DECLARES identity constraints (OBLIGATION's DATA, the
    declaration), after its :CONTENT obligation: XSD 1.1 Part 1 §3.11.4's
    tables, which the tree checks in %VFRAME-CLOSE. Return the violations
    found (REPORT-VIOLATION). THE SEAM FOR STEP K (identity constraints over
    events, the x86-64 Linux machine's): its validator specialises this. The default judges
    nothing and records OBLIGATION in XSD-TAP-UNJUDGED-SCOPES, so a streamed
    verdict on such a document says it is partial.")
  (:method ((tap xsd-validating-tap) obligation)
    (push obligation (xsd-tap-unjudged-scopes tap))
    nil))

(defun make-xsd-validating-tap (vocabularies &key (mode :strict) type partial annotate
                                                  mark-insignificant-whitespace element-root
                                                  on-violation (provisional t)
                                                  (class 'xsd-ic-validating-tap))
  "An XSD-VALIDATING-TAP judging against VOCABULARIES as VALIDATE-INSTANCE
   does (MODE, TYPE, PARTIAL, ANNOTATE, MARK-INSIGNIFICANT-WHITESPACE). The
   root is a document node — an ID table kept — unless ELEMENT-ROOT, when
   the document element is assessed as an element node is (ASSESSMENT-ID-
   TABLE: none). ON-VIOLATION, if any, is called with each Layer V
   violation as it is made; it may signal, to stop the flow (XSLT 3.0
   §2.12). CLASS is XSD-VALIDATING-TAP or a subclass: by default
   XSD-IC-VALIDATING-TAP, which judges identity constraints too (step K,
   W2a 2026-10-20); the bare tap leaves them at its seam, unjudged. *SAFETY* is read here, on the caller's thread (SX5)."
  (let* (;; handed over: a keyref still pending is judged now (internal record of 2026-11-14)
         (vocabularies (judge-handed-over-keyrefs (vocabulary-import-closure vocabularies)))
         (tap nil)
         (ctx (%make-validation-context
               vocabularies mode
               (if provisional
                   (lambda (n u l)
                     ;; an attribute's type, with its verdict at the start
                     ;; tag; an element's was written at its start tag
                     ;; (%XVT-OPEN-OBLIGATIONS)
                     (when (nav:stream-attribute-p n)
                       (setf (gethash n *stream-provisional-annotations*) (cons u l)))
                     (when annotate (funcall annotate n u l)))
                   annotate)
               mark-insignificant-whitespace partial
               (and (not element-root) (make-hash-table :test 'equal))
               (nav:current-safety))))
    (note-annotating-vocabularies vocabularies)
    (setf tap (make-instance class :ctx ctx :type type :provisional provisional)
          (vctx-streamed ctx) t
          (vctx-on-violation ctx)
          (lambda (complaint document-p)
            (let ((v (nav:report-violation tap (if document-p "XTTE1555" "XTTE1510") complaint
                                           :node (%xvt-node tap) :obligation (%xvt-unit tap))))
              (push v (%xvt-found tap))
              (when on-violation (funcall on-violation v)))))
    tap))

(defun xsd-tap-result (tap)
  "VALIDATE-INSTANCE's four values for what TAP has judged."
  (values-list (%vctx-result (xvt-ctx tap))))

;;; ------------------------------------------------------------------
;;; Events
;;; ------------------------------------------------------------------

(defun %xvt-note-child (ctx frame kind)
  "FRAME's element has a child of KIND (:ELEMENT or :TEXT): what the tree
   driver reads from the tree. The first element child settles the value
   constraint (%FRAME-SETTLE-VALUE-CONSTRAINT)."
  (unless (member kind (vframe-kinds frame))
    (push kind (vframe-kinds frame)))
  (when (eq kind :element)
    (%frame-settle-value-constraint ctx frame)))

(defun %xvt-text (ctx frame node)
  "Text NODE under FRAME's element: kept when the close will read the text
   (simple content, or a value constraint to settle), then %VFRAME-TEXT."
  (%xvt-note-child ctx frame :text)
  (when (or (member (vframe-content frame) '(:simple :simple-type))
            (consp (vframe-fixed-mark frame)))
    (let ((text (nav:string-value node)))
      (setf (vframe-text frame)
            (if (vframe-text frame) (concatenate 'string (vframe-text frame) text) text))))
  (%vframe-text ctx frame node))

(defun %xvt-root-frame (tap ctx node)
  "The validation root NODE's frame: against the tap's TYPE, or by its
   declaration (%ROOT-FRAME) — VALIDATE-INSTANCE's %VALIDATE-NODE."
  (let ((path (format nil "/~a" (nav:local-name node))))
    (if (xvt-type tap)
        (%vframe-open ctx node (xvt-type tap) nil path nil)
        (%root-frame ctx node path t))))

(defun %xvt-scope-decl (frame)
  "The declaration whose identity constraints FRAME's element owes at its
   close — an assessed frame, neither dead nor nilled, as %VFRAME-CLOSE
   asks — or NIL. One test for the tap's :SCOPE obligation and step K's
   resolver (%XICT-RESOLVE; 2026-10-20, W2a)."
  (let ((decl (vframe-decl frame)))
    (and decl (element-decl-identity-constraints decl) (vframe-assessed frame)
         (not (member (vframe-kind frame) '(:dead :nilled)))
         decl)))

(defun %xvt-open-obligations (tap node frame)
  "FRAME, NODE's, is open: its :CONTENT obligation, NODE's state; its
   provisional annotation; and its :SCOPE obligation when its declaration
   declares identity constraints the close would check."
  (let ((content (nav:open-obligation tap :content node frame))
        (decl (%xvt-scope-decl frame)))
    ;; the governing type is settled at the start tag, so an element is
    ;; written here once (the frames' own annotation at the close names the
    ;; same type; XT3, 2026-10-20: writing both doubled the cost)
    (when (and (xvt-provisional tap) (member (vframe-kind frame) '(:validate :lax :nilled)))
      (%note-provisional-annotation node (vframe-type frame)))
    (when decl
      (nav:open-obligation tap :scope node decl))
    ;; a value constraint to settle, as %VFRAME-OPEN left it: an assessed
    ;; element that may take its default (%XVT-DEFAULT-TEXT)
    (when (consp (vframe-fixed-mark frame))
      (setf (gethash node (%xvt-constrained tap)) frame))
    content))

(defun %xvt-open-idrefs (tap ids node)
  "The IDREF records made since last looked at, oldest first: each whose ID
   has not been seen is a :DOCUMENT obligation on NODE."
  (let* ((all (gethash :idrefs ids))
         (new (ldiff all (%xvt-idrefs-seen tap))))
    (setf (%xvt-idrefs-seen tap) all)
    (dolist (record (reverse new))
      (unless (gethash (first record) ids)
        (push (nav:open-obligation tap :document node record)
              (gethash (first record) (%xvt-waiting tap)))))))

(defun %xvt-discharge-arrived (tap ids)
  "When the ID table has grown while IDREFs wait: each waiting ID now in it
   discharges its obligations early. O(waiting), and only then. NEWEST
   first: an early discharge finds nothing, so its order is free, and the
   newest is at the front of the open list (XT3, 2026-10-20: oldest first
   walked the list each time, 32,000 references to one later ID took 28 s)."
  (let ((count (hash-table-count ids)) (waiting (%xvt-waiting tap)))
    (when (and (/= count (%xvt-id-count tap)) (plusp (hash-table-count waiting)))
      (let ((arrived '()))
        (maphash (lambda (value obs) (declare (ignore obs))
                   (when (gethash value ids) (push value arrived)))
                 waiting)
        (dolist (value arrived)
          (let ((obs (gethash value waiting)))
            (remhash value waiting)
            (dolist (ob obs)
              (nav:discharge-obligation tap ob))))))
    (setf (%xvt-id-count tap) count)))

(defun %xvt-settle-ids (tap ctx node)
  "After NODE's start tag or close: the ID table's new IDREFs and IDs."
  (let ((ids (vctx-ids ctx)))
    (when ids
      (%xvt-open-idrefs tap ids node)
      (%xvt-discharge-arrived tap ids))))

(defun %xvt-element-frame (tap ctx node parent-state)
  "Element NODE's frame, or NIL when it is not assessed: a validation root
   under the document node (or the tree driver's element root), else its
   parent frame's child (%VFRAME-CHILD)."
  (cond ((or (eq parent-state :root) (= (nav:fold-tap-depth tap) 1))
         (%xvt-root-frame tap ctx node))
        ((nav:obligation-p parent-state)
         (let ((parent (nav:ob-data parent-state)))
           (%xvt-note-child ctx parent :element)
           (%vframe-child ctx parent node)))
        (t nil)))

(defmethod nav:tap-open ((tap xsd-validating-tap) node parent-state)
  ;; PARENT-STATE is the parent's :CONTENT obligation (or :ROOT, or NIL):
  ;; the unit a complaint at this node's start is made under
  (let ((ctx (xvt-ctx tap)))
    (setf (%xvt-unit tap) (and (nav:obligation-p parent-state) parent-state)
          (%xvt-node tap) node)
    (case (nav:node-type node)
      (:document :root)
      (:element
       (let ((frame (%xvt-element-frame tap ctx node parent-state)))
         (prog1 (and frame (%xvt-open-obligations tap node frame))
           (%xvt-settle-ids tap ctx node))))
      (:text
       (when (nav:obligation-p parent-state)
         (%xvt-text ctx (nav:ob-data parent-state) node))
       nil)
      (t nil))))

(defmethod nav:tap-stripped ((tap xsd-validating-tap) node parent-state)
  ;; a whitespace text node the stream drops — PSVI-emptied (XSD-TAP-ATTACH)
  ;; or xsl:strip-space's — is still a character child of the document the
  ;; frames judge, as TAP-OPEN's :TEXT arm judges a kept one: emptied, it is
  ;; marked as the tree marks it (W3c, 2026-10-21: dropped unseen, the XFD
  ;; :STREAM differential's marks parted on 39 calls)
  (when (nav:obligation-p parent-state)
    (setf (%xvt-unit tap) parent-state
          (%xvt-node tap) node)
    (%xvt-text (xvt-ctx tap) (nav:ob-data parent-state) node))
  nil)

(defmethod nav:tap-close ((tap xsd-validating-tap) node state)
  ;; the :CONTENT obligation is the close's judgement, discharged right
  ;; after this by OBLIGATION-VALIDATOR's :AROUND, then the :SCOPE one
  (declare (ignore node state))
  nil)

(defmethod nav:obligation-check ((tap xsd-validating-tap) ob)
  ;; :CONTENT — the frame's close, the frame back to the pool; :SCOPE — the
  ;; step K seam; :DOCUMENT — the IDREF's ID, not seen by the end
  (let ((ctx (xvt-ctx tap))
        (before (%xvt-found tap)))
    (setf (%xvt-unit tap) ob
          (%xvt-node tap) (nav:ob-scope ob))
    (ecase (nav:ob-kind ob)
      (:content
       (let ((frame (nav:ob-data ob)))
         (when (plusp (hash-table-count (%xvt-constrained tap)))
           (remhash (nav:ob-scope ob) (%xvt-constrained tap)))
         (%vframe-close ctx frame)
         (%vframe-release ctx frame)
         (setf (nav:ob-data ob) nil))
       (%xvt-settle-ids tap ctx (nav:ob-scope ob)))
      (:scope (xsd-tap-scope-check tap ob))
      (:document
       (%complain-unresolved-idref (vctx-ids ctx) (nav:ob-data ob) (vctx-complain-document-fn ctx))))
    (reverse (ldiff (%xvt-found tap) before))))

(defmethod nav:tap-end-document ((tap xsd-validating-tap) root-state)
  ;; the :DOCUMENT obligations left have been discharged by the :AROUND,
  ;; oldest first — %COMPLAIN-UNRESOLVED-IDREFS's order
  (declare (ignore root-state))
  (setf (%xvt-unit tap) nil
        (%xvt-node tap) nil)
  nil)

;;; ------------------------------------------------------------------
;;; The drivers
;;; ------------------------------------------------------------------

(defclass xsd-ic-validating-tap (xsd-validating-tap)
  ((ic :initform nil :accessor %xict-ic
       :documentation "The step K IC-VALIDATOR (ic-stream.lisp) this tap drives, event
        by event, just after its own events — inside a REGION only, NIL outside.")
   (region :initform nil :accessor %xict-region
           :documentation "The element whose subtree is the region: the outermost open one
            whose frame owes identity constraints. Nothing outside it bears on a
            constraint (a field and a node table lie in the declaring element's
            subtree), so a region has an IC-VALIDATOR of its own and the events
            outside it reach none (W2c, 2026-10-20: one driven over every event
            cost 5,921 instructions an event on a schema with no constraint).")
   (opened :initform nil :accessor %xict-opened
           :documentation "The state this tap's TAP-OPEN returned for the node being
            opened, while the IC-VALIDATOR opens it: what its RESOLVER reads.")
   (closed :initform nil :accessor %xict-closed
           :documentation "The element a :SCOPE check has already closed in the
            IC-VALIDATOR, so the close does not close it again."))
  (:documentation
   "Step K wired into step X's frames (docs/backlog/streamed-validation.xhtml,
    W2a, 2026-10-20): an XSD-VALIDATING-TAP that drives an IC-VALIDATOR from
    its own events, supplying its two seams from the frames — RESOLVER the
    frame's declaration and path (%XICT-RESOLVE), KEY IC-TYPED-KEY under the
    type the frames recorded (VCTX-STREAM-IC-TYPES). Its :SCOPE check closes
    the element in the IC-VALIDATOR and complains with what it found, after
    the element's content complaints, as %VFRAME-CLOSE does on the tree. The
    drivers' default class."))

(defun %xict-resolve (tap node)
  "Step K's RESOLVER, from the frame TAP has just opened for NODE: its
   declaration when it owes identity constraints (%XVT-SCOPE-DECL), and the
   frame's path, which the findings name NODE by; NIL otherwise."
  (let ((state (%xict-opened tap)))
    (when (and (nav:obligation-p state) (eq (nav:ob-scope state) node))
      (let* ((frame (nav:ob-data state))
             (decl (and frame (%xvt-scope-decl frame))))
        (and decl (values decl (vframe-path frame)))))))

(defun %xict-field-type (ctx types node)
  "The type a field NODE's key value is read under: what the frames recorded
   for it in TYPES (only for a valid value, as on the tree), else — a
   DEFAULTED attribute, which the frames never judged — its declaration's
   type by name (NAV:TYPE-ANNOTATION), else NIL. A provisionally annotated
   element shows its defaulted attributes (the schema-aware layer's
   materializer), and XSD 1.1 Part 1 has them in E.[attributes] of the
   post-schema-validation infoset: the W3C suite's idZ011_a is invalid by
   its defaulted duplicates (2026-10-20, W2a)."
  (or (gethash node types)
      (and (eq (nav:node-type node) :attribute)
           (not (nav:stream-attribute-p node))
           (let ((name (nav:type-annotation node)))
             (and (consp name)
                  (%find-type-anywhere (or (car name) "") (cdr name) (vctx-vocabularies ctx)))))))

(defmethod initialize-instance :after ((tap xsd-ic-validating-tap) &key)
  ;; the one types table the frames record into (VCTX-STREAM-IC-TYPES); the
  ;; IC-VALIDATOR is made per region (%XICT-BEGIN-REGION)
  (setf (vctx-stream-ic-types (xvt-ctx tap)) (make-hash-table :test 'eq)))

(defun %xict-begin-region (tap node)
  "NODE, an element whose frame owes identity constraints with no region
   open, begins one: an IC-VALIDATOR whose seams read TAP's frames —
   RESOLVER %XICT-RESOLVE, KEY IC-TYPED-KEY under %XICT-FIELD-TYPE."
  (let* ((ctx (xvt-ctx tap))
         (types (vctx-stream-ic-types ctx)))
    (setf (%xict-region tap) node
          (%xict-ic tap)
          (make-ic-validator (vctx-vocabularies ctx)
                             :resolver (lambda (node parent-decl)
                                         (declare (ignore parent-decl))
                                         (%xict-resolve tap node))
                             :key (lambda (string node)
                                    (ic-typed-key string (%xict-field-type ctx types node)))))))

(defun %xict-leave (tap node)
  "NODE closed in TAP's IC-VALIDATOR — its fields keyed, its scopes judged —
   then NODE and its attributes out of the types table, which so holds the
   open elements' attributes only: O(depth). Returns the IC-VALIDATOR's
   frame for NODE."
  (prog1 (nav::fold-tap-leave (%xict-ic tap) node)
    (let ((types (vctx-stream-ic-types (xvt-ctx tap))))
      (when (and (plusp (hash-table-count types)) (eq (nav:node-type node) :element))
        (remhash node types)
        (dolist (a (nav:attributes node))
          (remhash a types))))))

(defmethod nav:tap-open :around ((tap xsd-ic-validating-tap) node parent-state)
  ;; the frames first, then — inside a region, or at the element that
  ;; begins one — the IC-VALIDATOR, whose resolver reads the frame just
  ;; opened
  (declare (ignore parent-state))
  (let ((state (call-next-method)))
    (when (or (%xict-ic tap)
              (and (nav:obligation-p state) (eq (nav:ob-scope state) node)
                   (nav:ob-data state) (%xvt-scope-decl (nav:ob-data state))
                   (%xict-begin-region tap node)))
      (setf (%xict-opened tap) state)
      (nav::fold-tap-enter (%xict-ic tap) node)
      (setf (%xict-opened tap) nil))
    state))

(defmethod nav:tap-stripped :after ((tap xsd-ic-validating-tap) node parent-state)
  ;; a text the stream holds back from the body (%FRAME-HOLDS-TEXT-P; internal record of 2026-12-05)
  ;; is still the field's text, as TAP-OPEN :AROUND hands a kept one to the
  ;; IC-VALIDATOR: opened and closed there now, inside a region. Whitespace the
  ;; stream strips is handed to it no more than before.
  (when (and (%xict-ic tap) (nav:obligation-p parent-state) (nav:ob-data parent-state)
             (%frame-holds-text-p (nav:ob-data parent-state)))
    (nav::fold-tap-enter (%xict-ic tap) node)
    (%xict-leave tap node)))

(defmethod nav:tap-close :around ((tap xsd-ic-validating-tap) node state)
  ;; after the frames' close and its discharges (the element's type is
  ;; recorded): the IC-VALIDATOR's close, unless the :SCOPE check made it;
  ;; the region's own element ends the region
  (declare (ignore state))
  (multiple-value-prog1 (call-next-method)
    (when (%xict-ic tap)
      (if (eq (%xict-closed tap) node)
          (setf (%xict-closed tap) nil)
          (%xict-leave tap node))
      (when (eq (%xict-region tap) node)
        (setf (%xict-region tap) nil
              (%xict-ic tap) nil)))))

(defmethod xsd-tap-scope-check ((tap xsd-ic-validating-tap) ob)
  "Step K at the seam: the element closed in the IC-VALIDATOR now, after its
   :CONTENT obligation, and each finding of its scopes complained through the
   frames' COMPLAIN — the verdict's list and, by ON-VIOLATION, a Layer V
   violation under OB — in the IC-VALIDATOR's order, CHECK-IDENTITY-
   CONSTRAINTS's (XSD 1.1 Part 1 §3.11.4)."
  (let* ((node (nav:ob-scope ob))
         (frame (%xict-leave tap node))
         (complain (vctx-complain-fn (xvt-ctx tap))))
    (setf (%xict-closed tap) node)
    (dolist (scope (icf-scopes (nav::ff-state frame)))
      (dolist (v (ics-found scope))
        (funcall complain "~a" (nav:violation-message v))))
    nil))

(defun %xvt-empties-whitespace-p (tap parent)
  "Does PSVI construction empty PARENT's whitespace-only text children, by
   TAP's frame for it (%FRAME-EMPTIES-WHITESPACE-P)? PARENT's frame was
   opened at its start tag, before any child; an element TAP holds no
   frame for, or one not assessed, empties nothing."
  (let ((state (handler-case (nav:tap-before tap parent)
                 (nav:fold-tap-unreadable () nil))))
    (and (nav:obligation-p state)
         (nav:ob-data state)
         (%frame-empties-whitespace-p (nav:ob-data state)))))

(defun %xvt-top-frame (tap node)
  "TAP's frame for NODE when NODE is the innermost element TAP has open, read
   off the top of its stack as TAP-STRIPPED reads its parent's; else NIL: a
   text's parent at the text, an element at its end tag. internal record of 2026-12-05."
  (let* ((top (first (nav::fold-tap-stack tap)))
         (state (and top (eq (nav::ff-node top) node) (nav::ff-state top))))
    (and (nav:obligation-p state) (nav:ob-data state))))

(defun %xvt-holds-text-p (tap parent)
  "Does the stream hold back PARENT's text children, to give it its schema
   normalized value as one text node at its end tag (%FRAME-HOLDS-TEXT-P, by
   TAP's frame for it, the innermost open: %XVT-TOP-FRAME)? Asked at each text,
   answered once a frame. internal record of 2026-12-05."
  (let ((frame (%xvt-top-frame tap parent)))
    (and frame (%frame-holds-text-p frame))))

(defun %xvt-default-text (tap node)
  "The text the open element NODE takes, its end at hand, by TAP's frame for it,
   or NIL: the default or fixed value it takes (XSD 1.1 Part 1 §3.3.4.3 Element
   Locally Valid (Element) clause 5.1, ELEMENT-VALUE-CONSTRAINT-TAKEN, asked of
   the kinds its events showed), the judgement %VFRAME-CLOSE makes of it a moment
   later (internal record of 2026-12-04); else, for an element whose text the stream held (its
   frame, the innermost open, marked so: VFRAME-HELD), its [schema normalized
   value] (%FRAME-HELD-TEXT; internal record of 2026-12-05). Asked more than once of one end (a
   has-children probe asks first): it changes nothing."
  (or (and (plusp (hash-table-count (%xvt-constrained tap)))
           (let ((frame (gethash node (%xvt-constrained tap))))
             (and frame (element-value-constraint-taken (vframe-decl frame) (vframe-kinds frame)))))
      (let ((frame (%xvt-top-frame tap node)))
        (and frame (eq (vframe-held frame) t) (%frame-held-text frame)))))

(defun xsd-tap-attach (tap doc &key (empty (xvt-provisional tap)))
  "Add TAP to the stream document DOC (NAV:STREAM-ADD-FOLD-TAP) as a
   stripped tap — it judges the document as written, so each whitespace
   text node the stream drops still reaches its frames (NAV:TAP-STRIPPED) —
   and, when EMPTY (by default when it annotates provisionally: presents
   the PSVI, not only judges it), make the stream present the PSVI's values:
   it drops the whitespace PSVI construction empties, as the tree route
   discards it (NAV:STREAM-SET-EMPTY-DECISION; XDM 3.1 §6.7.4; W3c,
   2026-10-21), each valid attribute has its [schema normalized value] as
   its string before the element reaches the body (XDM 3.1 §6.3.4 Construction
   from a PSVI), and an element that takes its declaration's default or fixed
   value has it as its text (NAV:STREAM-SET-DEFAULT-TEXT; XDM 3.1 §6.2.4
   Construction from a PSVI; internal record of 2026-12-04), and an element of simple content whose
   type's facet can change its text has its [schema normalized value] as its one
   text node there, its text events held back (NAV:STREAM-SET-TEXT-HELD;
   internal record of 2026-12-05). A
   host that strips the annotations again but still reads the PSVI's
   children passes EMPTY T (input-type-annotations=\"strip\": the tree
   route discards the whitespace before it strips; W3d). Returns TAP."
  (nav:stream-add-fold-tap doc tap :stripped t)
  (when empty
    (nav:stream-set-empty-decision doc (lambda (parent) (%xvt-empties-whitespace-p tap parent)))
    (nav:stream-set-default-text doc (lambda (element) (%xvt-default-text tap element)))
    (nav:stream-set-text-held doc (lambda (parent) (%xvt-holds-text-p tap parent)))
    (setf (vctx-normalize (xvt-ctx tap))
          (lambda (attribute value)
            (when (nav:stream-attribute-p attribute)
              (setf (nav:sta-value attribute) value)))))
  tap)

(defun xsd-validate-stream (input vocabularies &rest keys
                            &key mode type partial annotate mark-insignificant-whitespace
                                 element-root on-violation provisional class)
  "INPUT (what OPEN-STREAM-DOCUMENT reads) validated against VOCABULARIES as
   it streams, by an XSD-VALIDATING-TAP on the stream driver: VALIDATE-
   INSTANCE's four values (MAKE-XSD-VALIDATING-TAP for KEYS), then the tap.
   The oracle is VALIDATE-INSTANCE-REFERENCE over the same document
   (tools/xsd-frames-differential.lisp, :STREAM)."
  (declare (ignore mode type partial annotate mark-insignificant-whitespace
                   element-root on-violation provisional class))
  (let ((tap (apply #'make-xsd-validating-tap vocabularies keys))
        (doc (nav:open-stream-document input)))
    (unwind-protect
         (progn (xsd-tap-attach tap doc)
                (nav:stream-skip doc)
                (multiple-value-call #'values (xsd-tap-result tap) tap))
      (nav:close-stream-document doc))))

(defun xsd-validate-tree (node vocabularies &rest keys
                          &key mode type partial annotate mark-insignificant-whitespace
                               on-violation provisional class)
  "NODE, a built document or element, validated by the same XSD-VALIDATING-
   TAP on the TREE driver: VALIDATE-INSTANCE's four values, then the tap.
   Layer T's one tap, two drivers — the stream driver is
   XSD-VALIDATE-STREAM; %DRIVE-TREE is the frames' own."
  (declare (ignore mode type partial annotate mark-insignificant-whitespace
                   on-violation provisional class))
  (let ((tap (apply #'make-xsd-validating-tap vocabularies
                    :element-root (eq (nav:node-type node) :element) keys)))
    (nav:tree-drive-fold-tap tap node)
    (multiple-value-call #'values (xsd-tap-result tap) tap)))
