;;;; dtd-stream.lisp — a document judged against its DTD as it is read
;;;;
;;;; STREAMED VALIDATION, STEP D (docs/backlog/streamed-validation.xhtml):
;;;; the validity constraints DTD-VALIDATE (dtd-validate.lisp) judges over
;;;; a finished tree, judged here event by event. XSLT 3.0 §2.12: "As soon
;;;; as a node is encountered that violates this assumption, the validator
;;;; should stop the flow of data to the transformer, so that the
;;;; transformer never sees invalid data." So each finding is made at the
;;;; EARLIEST event that settles it — a child its parent's content model
;;;; cannot take at that child's start-element (CA-STEP), an end the model
;;;; cannot accept at the end-element (CA-ACCEPTING-P) — and handed to the
;;;; validator's ON-VIOLATION, which may stop the flow by signalling.
;;;;
;;;; ONE CORE, TWO DRIVERS. The core (DSV-START-ELEMENT, DSV-CONTENT,
;;;; DSV-END-ELEMENT, DSV-END-DOCUMENT) knows names, attributes and text,
;;;; never a node. A stream tap (MAKE-DTD-VALIDATING-TAP) drives it from a
;;;; stream source's (PHASE NODE) taps; a scanner handler
;;;; (DTD-VALIDATING-HANDLER) drives it from the scan of a tree parse, so a
;;;; document is validated during its one parse (step D4).
;;;;
;;;; A frame per open element: its declaration, the automaton state, the
;;;; per-name child counts its children's locations are numbered by, and
;;;; whether an Element Valid finding has been made for it. What the
;;;; events cannot show — a CDATA section, a character or entity
;;;; reference, white space in element content, which the scanner does
;;;; not report at all — arrives as the element's MARKS at its end
;;;; (*DTD-MARK-HOOK*). IDs and IDREFs are kept by LOCATION, not by node,
;;;; so a frame is dropped when its element ends; the IDREFs are judged
;;;; when the document does.
;;;;
;;;; Not streamed: the Standalone Document Declaration (XML 1.0 §2.9),
;;;; which compares the document with a second reading of it
;;;; (%DTD-STANDALONE-FINDINGS) — a check after the scan, by design. The
;;;; validated streamed copy runs it after the end, and under the failure
;;;; modes :ALL-OR-NOTHING and :RESTARTS (at *safety* 2 and above until
;;;; step W0, 2026-10-20) holds a standalone='yes' document whole until it
;;;; passes (DTD-VALIDATED-STREAM-COPY, the standalone hold, afl-sm SM2).

(in-package #:cl-xml-vocabularies/dom)

(defstruct (dtd-stream-frame (:conc-name dsf-))
  "One open element: NAME, ENTRY its declaration (CONTENT . AUTOMATON) or
   NIL when undeclared, STATE the automaton state after the children so
   far, LOCATION its path, COUNTS (NAME . N) for its element children so
   far, FAILED once an Element Valid finding is made for it (one each, as
   the walk makes)."
  name entry state location (counts '()) failed)

(defstruct (dtd-stream-validator (:conc-name dsv-)
                                 (:constructor %make-dtd-stream-validator))
  "The state of one document's streamed DTD validation. MODEL is the
   DTD-MODEL the parse records into; READY NIL until the document element
   starts (the DOCTYPE, which precedes it, is then whole), :ON, or :OFF
   when there is nothing to judge against. ON-VIOLATION, if any, is called
   with each finding as it is made. FINISHED is T when MODEL is already
   FINISH-DTD-MODEL's (a tree parse's, PARSE-WITH-DTD-MODEL), which a
   second finish would reverse again."
  model ready declared attributes undeclared-seen finished
  (frames '())
  (ids (make-hash-table :test 'equal))
  (idrefs '())
  (violations '())
  on-violation)

(define-condition dtd-stream-invalid (error)
  ((violation :initarg :violation :reader dtd-stream-invalid-violation))
  (:report (lambda (c stream)
             (let ((v (dtd-stream-invalid-violation c)))
               (format stream "~a~@[ (at ~a)~]" (dv-message v) (dv-location v)))))
  (:documentation "A streamed DTD validator's first finding, signalled as
   it is made (STOP-AT-FIRST-VIOLATION): XSLT 3.0 §2.12, \"the validator
   should stop the flow of data to the transformer, so that the
   transformer never sees invalid data\"."))

(defun stop-at-first-violation (violation)
  "An ON-VIOLATION that stops the flow: signals DTD-STREAM-INVALID inside
   the event that made VIOLATION — for a child its parent cannot take, its
   start-element, before any consumer is handed the child."
  (error 'dtd-stream-invalid :violation violation))

(defun make-dtd-stream-validator (model &key on-violation finished)
  "A validator for the document whose parse records into MODEL — or, with
   FINISHED, whose parse has recorded MODEL and finished it."
  (%make-dtd-stream-validator :model model :on-violation on-violation :finished finished))

(defun dsv-findings (v)
  "V's findings so far, in the order they were made."
  (reverse (dsv-violations v)))

(defun %dsv-report (v constraint message location &optional (kind :validity) stand-in)
  (let ((finding (make-dtd-violation :constraint constraint :kind kind
                                     :message message :location location :stand-in stand-in)))
    (push finding (dsv-violations v))
    (let ((f (dsv-on-violation v)))
      (when f (funcall f finding)))
    finding))

(defun %dsv-prepare (v root-name)
  "At the document element's start: the DTD is whole. Its own findings,
   in DTD-VALIDATE's order — the declarations', then Root Element Type —
   or the one finding that there is nothing to judge against."
  (let ((model (dsv-model v)))
    (cond
      ((null (dm-root model))
       (setf (dsv-ready v) :off)
       (%dsv-report v "no-doctype" "the document has no document type declaration to validate against" nil))
      ((dm-unread model)
       (setf (dsv-ready v) :off)
       (%dsv-report v "unread" "part of the document's DTD could not be read, so it cannot be validated" nil))
      (t
       ;; a finished COPY: the parse goes on recording into MODEL itself
       ;; (its content marks, its undeclared entities)
       (let ((finished (if (dsv-finished v) model (finish-dtd-model (copy-dtd-model model)))))
         (multiple-value-bind (declared violations) (%dtd-declared-elements finished '())
           (multiple-value-bind (attributes violations) (%dtd-declared-attributes finished declared violations)
             (setf violations (%dtd-declaration-findings finished violations))
             (setf (dsv-declared v) declared
                   (dsv-attributes v) attributes
                   (dsv-undeclared-seen v) (length (dm-undeclared model))
                   (dsv-ready v) :on)
             (dolist (d (reverse violations))
               (%dsv-report v (dv-constraint d) (dv-message d) nil (dv-kind d)))
             ;; XML 1.0 §2.8, VC: Root Element Type
             (unless (equal (dm-root model) root-name)
               (%dsv-report v "vc-roottype"
                            (format nil "the document type declaration names ~a; the root element is ~a"
                                    (dm-root model) root-name)
                            (format nil "/~a[1]" root-name))))))))))

(defun %dsv-element-invalid (v frame fmt &rest args)
  "Element Valid (XML 1.0 §3) broken by FRAME's element: reported once."
  (unless (dsf-failed frame)
    (setf (dsf-failed frame) t)
    (%dsv-report v "elementvalid" (apply #'format nil fmt args) (dsf-location frame))))

(defun %dsv-child (v parent name)
  "Can PARENT's content take a child element NAME here? The earliest
   point an Element Valid finding about the parent is known — the
   child's start-element, before the child is anyone's."
  (let* ((entry (dsf-entry parent)) (content (car entry)))
    (cond
      ((or (null entry) (dsf-failed parent) (eq content :any)) nil)
      ((eq content :empty)
       (%dsv-element-invalid v parent "~a is declared EMPTY and has content" (dsf-name parent)))
      ((eq (first content) :mixed)
       (unless (member name (rest content) :test #'string=)
         (%dsv-element-invalid v parent "~a is not allowed in the mixed content of ~a" name (dsf-name parent))))
      (t
       (let ((next (ca-step (cdr entry) (dsf-state parent) name)))
         (if next
             (setf (dsf-state parent) next)
             (%dsv-element-invalid v parent "~a does not match the content model of ~a, ~a, where it occurs"
                                   name (dsf-name parent) (dtd-content-text content))))))))

(defun %dsv-attributes (v name attributes location)
  "Element NAME's ATTRIBUTES judged at its start: Attribute Value Type, ID,
   Entity Name, Fixed Attribute Default, Required Attribute
   (%DTD-ATTRIBUTE-FINDINGS, the walk's own). A finding of Attribute Value
   Type or Fixed Attribute Default about an attribute whose declaration
   supplies a default (#FIXED, or a value) carries that default, normalised
   as the type requires, as its STAND-IN: the value USE-VALUE writes (step
   W1, 2026-10-20; split out of DSV-START-ELEMENT then)."
  (let ((defs (gethash name (dsv-attributes v))))
    (flet ((bad (constraint fmt &rest args)
             (%dsv-report v constraint (format nil "~a: ~?" name fmt args) location)))
      (loop for (aname . value) in attributes
            for def = (find aname defs :key #'dad-name :test #'string=)
            do (if def
                   (flet ((bad-here (constraint fmt &rest args)
                            ;; the stand-in is computed only for a finding
                            ;; that can take one: no cost on a valid start
                            (%dsv-report v constraint (format nil "~a: ~?" name fmt args) location :validity
                                         (and (member constraint '("ValueType" "FixedAttr") :test #'string=)
                                              (member (dad-default def) '(:fixed :value))
                                              (cons aname (%dtd-normalize-default (dad-value def)
                                                                                  (not (eq (dad-type def) :cdata))
                                                                                  (dsv-model v)))))))
                     (dolist (tok (%dtd-attribute-findings aname value def (dsv-model v) (dsv-ids v) '() #'bad-here))
                       (push (cons tok location) (dsv-idrefs v))))
                   (bad "ValueType" "attribute ~a is not declared" aname)))
      (dolist (def defs)
        (when (and (eq (dad-default def) :required)
                   (not (assoc (dad-name def) attributes :test #'string=)))
          (bad "RequiredAttr" "no attribute ~a, which is #REQUIRED" (dad-name def)))))))

(defun dsv-start-element (v name attributes)
  "Element NAME (its qualified name) starts, with ATTRIBUTES ((QNAME .
   VALUE) ...) as XML 1.0 counts them: namespace declarations first, then
   the element's attributes, the defaulted ones among them."
  (unless (dsv-ready v) (%dsv-prepare v name))
  (when (eq (dsv-ready v) :on)
    (let* ((parent (first (dsv-frames v)))
           (k (if parent
                  (let ((cell (assoc name (dsf-counts parent) :test #'string=)))
                    (if cell (incf (cdr cell)) (progn (push (cons name 1) (dsf-counts parent)) 1)))
                  1))
           (location (format nil "~@[~a~]/~a[~d]" (and parent (dsf-location parent)) name k))
           (entry (gethash name (dsv-declared v)))
           (frame (make-dtd-stream-frame :name name :entry entry :location location
                                         :state (and entry (cdr entry) (ca-start-state (cdr entry))))))
      (when parent (%dsv-child v parent name))
      (push frame (dsv-frames v))
      ;; "An element is valid if there is a declaration matching
      ;; elementdecl where the Name matches the element type"
      (unless entry
        (setf (dsf-failed frame) t)
        (%dsv-report v "elementvalid" (format nil "element type ~a is not declared" name) location))
      ;; Attribute Value Type, ID, Entity Name, Fixed Attribute Default,
      ;; Required Attribute — %DTD-ATTRIBUTE-FINDINGS, the walk's own
      (%dsv-attributes v name attributes location))))

(defun dsv-content (v kind &optional text)
  "A content item of the innermost open element: KIND :TEXT (with its
   TEXT), :COMMENT or :PI."
  (when (eq (dsv-ready v) :on)
    (let* ((frame (first (dsv-frames v))) (entry (and frame (dsf-entry frame))) (content (car entry)))
      (when (and entry (not (dsf-failed frame)))
        (cond
          ;; "not even entity references, comments, PIs or white space"
          ((eq content :empty)
           (%dsv-element-invalid v frame "~a is declared EMPTY and has content" (dsf-name frame)))
          ((or (eq content :any) (eq (first content) :mixed)) nil)
          ((and (eq kind :text) (not (%dtd-whitespace-p text)))
           (%dsv-element-invalid v frame "~a has element content and holds character data" (dsf-name frame))))))))

(defun %dsv-entity-declared (v)
  "XML 1.0 §4.1, VC: Entity Declared: the general entities referenced in
   content and declared nowhere that V has not yet reported, reported now.
   Called at the end of an element whose content held such a reference (its
   :UNDECLARED-ENTITY mark: the event the finding belongs to) and at the end
   of the document for the rest. The model's list may already hold names
   the consumer has not reached — the producer scans ahead — and those are
   reported with it: a finding is never later than its reference's element."
  (let* ((undeclared (reverse (dm-undeclared (dsv-model v))))
         (new (nthcdr (dsv-undeclared-seen v) undeclared)))
    (setf (dsv-undeclared-seen v) (length undeclared))
    (dolist (name new)
      (%dsv-report v "vc-entdeclared"
                   (format nil "entity ~a is referenced and declared nowhere (XML 1.0 §4.1, VC: Entity Declared)" name)
                   nil))))

(defun dsv-end-element (v marks)
  "The innermost open element ends; MARKS is what its content held that
   the events do not show (%DTD-MODEL-MARK). Its content model must accept
   here. A reference to an entity declared nowhere (:UNDECLARED-ENTITY)
   is Entity Declared's, judged here, at the element that holds it
   (%DSV-ENTITY-DECLARED), not as content."
  (when (eq (dsv-ready v) :on)
    (when (member :undeclared-entity marks)
      (%dsv-entity-declared v)
      (setf marks (remove :undeclared-entity marks)))
    (let* ((frame (pop (dsv-frames v))) (entry (dsf-entry frame)) (content (car entry)))
      (when (and entry (not (dsf-failed frame)))
        (cond
          ((eq content :empty)
           (when marks (%dsv-element-invalid v frame "~a is declared EMPTY and has content" (dsf-name frame))))
          ((or (eq content :any) (eq (first content) :mixed)) nil)
          ;; "a CDATA section containing only white space or a reference to
          ;; an entity whose replacement text is character references
          ;; expanding to white space do not match the nonterminal S"
          ((intersection marks '(:cdata :reference))
           (%dsv-element-invalid v frame
                                 "~a has element content and holds ~:[a character reference~;a CDATA section~], which is not white space (S)"
                                 (dsf-name frame) (member :cdata marks)))
          ((not (ca-accepting-p (cdr entry) (dsf-state frame)))
           (%dsv-element-invalid v frame "the content of ~a ends before its content model ~a is satisfied"
                                 (dsf-name frame) (dtd-content-text content))))))))

(defun %dsv-idref-finding (v ref)
  "REF, (TOKEN . LOCATION), judged: XML 1.0 §3.3.1, VC: IDREF, \"each Name
   MUST match the value of an ID attribute on some element in the XML
   document\" — a finding when no ID TOKEN has been seen."
  (unless (gethash (car ref) (dsv-ids v))
    (%dsv-report v "idref" (format nil "IDREF ~a matches no ID in the document" (car ref)) (cdr ref))))

(defun dsv-end-document (v &key (idrefs t))
  "The document has ended: every IDREF token must name an ID
   (%DSV-IDREF-FINDING) — unless IDREFS is NIL, for a driver that has
   judged them already (DTD-VALIDATING-TAP's :DOCUMENT obligations) — and
   the general entities referenced in content and declared nowhere are
   reported (XML 1.0 §4.1, VC: Entity Declared). Returns the findings."
  (when (eq (dsv-ready v) :on)
    (when idrefs
      (dolist (ref (reverse (dsv-idrefs v)))
        (%dsv-idref-finding v ref)))
    (%dsv-entity-declared v))
  (unless (dsv-ready v)
    ;; no element at all: a document the scanner would refuse first
    (%dsv-prepare v nil))
  (dsv-findings v))

;;; ── Driver 1: a stream source's taps ───────────────────────────────

(defun %stn-dtd-attributes (n)
  "Stream element N's attributes as XML 1.0 counts them, in
   %DTD-ATTRIBUTE-VALUES' order: its own namespace declarations, then its
   attributes (defaulted ones among them, the scanner having supplied
   them)."
  (append
   (loop for (prefix . uri) in (stn-namespaces n)
         collect (cons (if (zerop (length prefix)) "xmlns" (concatenate 'string "xmlns:" prefix)) uri))
   (loop for (prefix local nil value) in (stn-raw-attributes n)
         collect (cons (if (zerop (length prefix)) local (concatenate 'string prefix ":" local)) value))))

(defun %stn-qualified-name (n)
  (let ((prefix (stn-prefix n)) (local (stn-local n)))
    (if (or (null prefix) (zerop (length prefix))) local (concatenate 'string prefix ":" local))))

(defclass dtd-validating-tap (obligation-validator)
  ((core :initarg :core :reader dvt-core
         :documentation "The DTD-STREAM-VALIDATOR the events drive.")
   (marks :initform nil :accessor %dvt-marks
          :documentation "(ELEMENT . MARKS) from the last TAP-MARKS, read by
           that element's :CONTENT obligation at its close.")
   (unit :initform nil :accessor %dvt-unit
         :documentation "The obligation a finding made now is found under.")
   (node :initform nil :accessor %dvt-node
         :documentation "The node a finding made now is located at.")
   (opening :initform nil :accessor dvt-opening
            :documentation "The node whose START is being judged now (inside
             TAP-OPEN), else NIL: a finding made while it is set is about a
             node none of whose bytes has flowed, so SKIP-NODE can drop it
             (step W1, 2026-10-20).")
   (waiting :initform (make-hash-table :test 'equal) :reader %dvt-waiting
            :documentation "ID token → the :DOCUMENT obligations of the
             forward IDREFs waiting for it."))
  (:documentation
   "The DTD validator on Layer T and Layer V (docs/backlog/streamed-
    validation.xhtml, step D on T and O, afl-sw 2026-10-19): a fold tap over
    the step D core, whose element content models are :CONTENT obligations
    and whose forward IDREFs are :DOCUMENT obligations, so PRISTINE-P
    answers for a DTD stream. One tap, two drivers: STREAM-ADD-FOLD-TAP
    (DTD-VALIDATE-STREAM) and TREE-DRIVE-FOLD-TAP (DTD-VALIDATE-TREE). Each
    core finding is also a Layer V VIOLATION, code FODC0007."))

(defun %dvt-finding-node (tap location)
  "The node a core finding at LOCATION is about: the open node with that
   path (a content-model finding names the PARENT of the child that made
   it), else the scope of the obligation being discharged when LOCATION is
   its path (a forward IDREF judged at the end), else NIL."
  (or (and location
           (let ((entry (find location (%validator-positions tap)
                              :key (lambda (e) (svref e 1)) :test #'equal)))
             (and entry (svref entry 0))))
      (let ((ob (%dvt-unit tap)))
        (and ob location (equal location (ob-path ob)) (ob-scope ob)))))

(defun make-dtd-validating-tap (v &optional (class 'dtd-validating-tap) initargs)
  "A DTD-VALIDATING-TAP — an instance of CLASS, a subclass, made with
   INITARGS too — driving core V. V's own ON-VIOLATION still sees
   each finding as it is made, after the tap has recorded it as a
   violation (REPORT-VIOLATION: FODC0007, spec:fn-40#func-doc “fn:doc”'s code for a
   document not valid against its DTD; the constraint leads the message)."
  (let* ((tap (apply #'make-instance class :core v initargs))
         (then (dsv-on-violation v)))
    (setf (dsv-on-violation v)
          (lambda (finding)
            (report-violation tap "FODC0007"
                              (format nil "~a: ~a" (dv-constraint finding) (dv-message finding))
                              :path (dv-location finding)
                              :node (if (dv-location finding)
                                        (%dvt-finding-node tap (dv-location finding))
                                        (%dvt-node tap))
                              :obligation (%dvt-unit tap))
            (when then (funcall then finding))))
    tap))

(defun %dvt-attributes (node)
  "Element NODE's attributes as XML 1.0 counts them, namespace declarations
   first: a stream node's from its event (%STN-DTD-ATTRIBUTES), a tree
   node's as the walk reads them (%DTD-ATTRIBUTE-VALUES)."
  (if (stream-node-p node) (%stn-dtd-attributes node) (%dtd-attribute-values node)))

(defun %dvt-discharge-ids (tap v name attributes)
  "Element NAME's ATTRIBUTES have been judged: each ID it declares that the
   core recorded discharges the forward IDREFs waiting for it, early (the
   obligation's check finds the ID and reports nothing)."
  (let ((waiting (%dvt-waiting tap)))
    (when (plusp (hash-table-count waiting))
      (dolist (def (gethash name (dsv-attributes v)))
        (when (eq (dad-type def) :id)
          (let* ((value (cdr (assoc (dad-name def) attributes :test #'string=)))
                 (obs (and value (gethash value (dsv-ids v)) (gethash value waiting))))
            (when obs
              (remhash value waiting)
              (dolist (ob (reverse obs))
                (discharge-obligation tap ob)))))))))

(defun %dvt-start (tap v node)
  "Element NODE starts: the core judges it, and once the DTD is ready NODE's
   content model opens as a :CONTENT obligation (its data the core's frame),
   each IDREF token naming an ID not yet seen as a :DOCUMENT obligation on
   NODE, in the order the core will judge them; then the IDs NODE declares
   discharge what waited for them. Returns the :CONTENT obligation, NODE's
   state."
  (let ((name (qualified-name node))
        (attributes (%dvt-attributes node))
        (before (dsv-idrefs v)))
    (dsv-start-element v name attributes)
    (when (eq (dsv-ready v) :on)
      (let ((content (open-obligation tap :content node (first (dsv-frames v)))))
        (dolist (ref (reverse (ldiff (dsv-idrefs v) before)))
          (unless (gethash (car ref) (dsv-ids v))
            (push (open-obligation tap :document node ref)
                  (gethash (car ref) (%dvt-waiting tap)))))
        (%dvt-discharge-ids tap v name attributes)
        content))))

(defmethod tap-open ((tap dtd-validating-tap) node parent-state)
  ;; PARENT-STATE is the parent's :CONTENT obligation (or NIL): the unit a
  ;; finding at this node's start is made under — a child the parent's
  ;; model cannot take, character data in element content. DVT-OPENING
  ;; names NODE while it is judged: nothing of it has flowed (step W1)
  (let ((v (dvt-core tap)))
    (setf (%dvt-unit tap) parent-state
          (%dvt-node tap) node
          (dvt-opening tap) node)
    (unwind-protect
         (case (node-type node)
           (:element (%dvt-start tap v node))
           (:text (dsv-content v :text (string-value node)) nil)
           (:comment (dsv-content v :comment) nil)
           (:processing-instruction (dsv-content v :pi) nil)
           (t nil))
      (setf (dvt-opening tap) nil))))

(defmethod tap-stripped ((tap dtd-validating-tap) node parent-state)
  ;; white space the strip decision dropped, which the document as written
  ;; holds (SD2a): judged as TAP-OPEN judges a text node, under the parent's
  ;; :CONTENT obligation, and opening nothing (afl-sm SM1, 2026-10-20)
  (setf (%dvt-unit tap) parent-state
        (%dvt-node tap) node)
  (dsv-content (dvt-core tap) :text (string-value node))
  nil)

(defmethod tap-marks ((tap dtd-validating-tap) node marks)
  (setf (%dvt-marks tap) (cons node marks)))

(defmethod tap-close ((tap dtd-validating-tap) node state)
  ;; the :CONTENT obligation is the close's judgement, discharged right
  ;; after this by OBLIGATION-VALIDATOR's :AROUND
  (declare (ignore node state))
  nil)

(defmethod obligation-check ((tap dtd-validating-tap) ob)
  ;; :CONTENT — the core's end-element, with the marks TAP-MARKS left for
  ;; this element; :DOCUMENT — the IDREF's ID, not seen by the end
  (let ((v (dvt-core tap))
        (before (%validator-violations tap)))
    (setf (%dvt-unit tap) ob
          (%dvt-node tap) (ob-scope ob))
    (ecase (ob-kind ob)
      (:content
       (let ((marks (%dvt-marks tap)))
         (setf (%dvt-marks tap) nil)
         (dsv-end-element v (and marks (eq (car marks) (ob-scope ob)) (cdr marks)))))
      (:document (%dsv-idref-finding v (ob-data ob))))
    (ldiff (%validator-violations tap) before)))

(defmethod tap-end-document ((tap dtd-validating-tap) root-state)
  ;; the :DOCUMENT obligations have been discharged by the :AROUND, oldest
  ;; first — the core's own order for its IDREFs — so the core judges what
  ;; is left: Entity Declared
  (declare (ignore root-state))
  (setf (%dvt-unit tap) nil
        (%dvt-node tap) nil)
  (dsv-end-document (dvt-core tap) :idrefs nil))

(defclass dtd-marking-producer (stream-producer)
  ((marks :initform '() :accessor dmp-marks))
  (:documentation "A stream producer whose element end events carry the
   element's content marks (in the event's TEXT), for a validating tap."))

(defmethod xml-start-element :before ((h dtd-marking-producer) prefix local uri namespaces attributes
                                      &optional symbol)
  (declare (ignore prefix local uri namespaces attributes symbol))
  (push '() (dmp-marks h)))

(defmethod xml-end-element ((h dtd-marking-producer) prefix local uri &optional symbol)
  (declare (ignore prefix local uri))
  (%sp-push h (%make-sev :end symbol nil nil nil nil nil (pop (dmp-marks h)))))

(defun %dmp-mark (h mark)
  "*DTD-MARK-HOOK*'s function in a marking producer's thread."
  (when (dmp-marks h) (pushnew mark (first (dmp-marks h)))))

(defun dtd-validate-stream (input &key location on-violation strip-decision
                                       (tap-class 'dtd-validating-tap) tap-initargs)
  "INPUT (what OPEN-STREAM-DOCUMENT reads) validated against its DTD as it
   streams, by a DTD-VALIDATING-TAP on the stream driver: (values FINDINGS
   TAP), the findings in the order they were made. LOCATION is the base
   its DTD's system identifiers resolve against. STRIP-DECISION is the
   stream's (xsl:strip-space): the tap is registered :STRIPPED, so it still
   judges the white space the decision drops (SD2a; TAP-STRIPPED, afl-sm
   SM1). The oracle is DTD-VALIDATE over the same document (step D3); the
   Standalone Document Declaration is not judged here (see the head of this
   file)."
  (let* ((model (make-dtd-model))
         (v (make-dtd-stream-validator model :on-violation on-violation))
         (tap (make-dtd-validating-tap v tap-class tap-initargs))
         (doc (open-stream-document input :base-uri location :dtd-model model
                                          :strip-decision strip-decision)))
    (unwind-protect
         (progn (stream-add-fold-tap doc tap :stripped t)
                (stream-skip doc)
                (values (dsv-findings v) tap))
      (close-stream-document doc))))

(defun dtd-validate-tree (document model &key on-violation (tap-class 'dtd-validating-tap) tap-initargs)
  "DOCUMENT, a tree PARSE-WITH-DTD-MODEL built with its finished MODEL,
   validated by the same DTD-VALIDATING-TAP on the TREE driver: (values
   FINDINGS TAP). The marks the tree no longer shows are MODEL's content
   marks by node index, what DTD-VALIDATE reads. No stripped events: the
   tree keeps its white space, so the tap opens every text node a strip
   decision would drop (afl-sm SM1). Layer T's one tap, two
   drivers — the stream driver is DTD-VALIDATE-STREAM."
  (let* ((v (make-dtd-stream-validator model :on-violation on-violation :finished t))
         (tap (make-dtd-validating-tap v tap-class tap-initargs))
         (marks (dm-content-marks model)))
    (tree-drive-fold-tap tap document
                         :marks (and marks
                                     (lambda (e)
                                       (and (slice-node-p e) (gethash (sn-index e) marks)))))
    (values (dsv-findings v) tap)))

(defstruct (copy-skip (:conc-name copy-skip-))
  "What a streamed copy is dropping (SKIP-NODE, step W1, 2026-10-20):
   TARGET the element to drop with its subtree, :LEAF for the next text,
   comment or PI, or NIL; DEPTH the dropped subtree's elements still open
   while it passes, so a finding made at DEPTH > 0 is about dropped content."
  (target nil) (depth 0))

(defun %copy-skip-takes (skip kind node)
  "Does SKIP drop this event (KIND, NODE as STREAM-COPY-DOCUMENT's EVENT
   has them)? Inside a dropped subtree every event is dropped, DEPTH
   following its elements; otherwise the event for TARGET starts a drop."
  (cond ((plusp (copy-skip-depth skip))
         (case kind
           (:start (incf (copy-skip-depth skip)))
           (:end (decf (copy-skip-depth skip))))
         t)
        ((null (copy-skip-target skip)) nil)
        ((and (eq kind :start) (eq node (copy-skip-target skip)))
         (setf (copy-skip-target skip) nil (copy-skip-depth skip) 1)
         t)
        ((and (eq (copy-skip-target skip) :leaf) (member kind '(:text :comment :pi)))
         (setf (copy-skip-target skip) nil)
         t)))

(defun %scd-start-tag (sink n attribute-value)
  "Stream element N's start tag into SINK: its name, its namespace
   declarations, its attributes, each attribute's value from
   ATTRIBUTE-VALUE (ELEMENT ATTRIBUTE) when given, else as written.
   STREAM-COPY-DOCUMENT's, split out at step W1 (2026-10-20)."
  (%sink-start-element sink (stn-uri n) (stn-local n) (or (stn-prefix n) ""))
  (loop for (prefix . uri) in (stn-namespaces n)
        do (%sink-namespace sink prefix uri))
  (dolist (a (attributes n))
    (%sink-attribute sink (or (sta-uri a) "") (sta-local a) (or (sta-prefix a) "")
                     (if attribute-value (funcall attribute-value n a) (sta-value a)))))

(defun stream-copy-document (doc sink &key before-start after-event skip attribute-value
                                           (after-end (constantly nil)))
  "An identity copy of the open stream document DOC into SINK, event by
   event as the cursor passes them (STREAM-MAP-CHILDREN for the document's
   children, STREAM-MAP-EVENTS under each element): the simplest streamed
   consumer that serializes. Every tap on DOC has judged an event before it
   reaches SINK — the taps fire as the event is pulled. BEFORE-START, if
   given, is called with each element before its start tag reaches SINK;
   AFTER-EVENT, if given, after each event's call. SKIP, a COPY-SKIP, drops
   its TARGET when the event for it arrives — an element with its subtree,
   or (TARGET :LEAF) the next text, comment or PI — and counts the dropped
   subtree's open elements in its DEPTH while it is passing; ATTRIBUTE-VALUE,
   if given, is called with (ELEMENT ATTRIBUTE) for the value to write
   (step W1, 2026-10-20: SKIP-NODE and USE-VALUE). AFTER-END, if given, is
   called after each element's end tag reaches SINK and before that
   event's AFTER-EVENT, with no argument — the end of the innermost
   element its BEFORE-START saw (internal record of 2026-10-29: the consumer's unit closes
   there). Returns SINK."
  (labels ((note () (when after-event (funcall after-event)))
           (start (n)
             (when before-start (funcall before-start n))
             (%scd-start-tag sink n attribute-value)
             (note))
           (end () (%sink-end-element sink) (funcall after-end) (note))
           (leaf (kind a b)
             (ecase kind
               (:text (%sink-text sink a))
               (:comment (%sink-comment sink a))
               (:pi (%sink-processing-instruction sink a b)))
             (note))
           (event (kind node a b)
             ;; NODE is the element for :START, the node for a document
             ;; child's leaf, else NIL
             (if (and skip (%copy-skip-takes skip kind node))
                 (note)
                 (case kind
                   (:start (start node))
                   (:end (end))
                   (t (leaf kind a b))))))
    (stream-map-children
     doc
     (lambda (c)
       (ecase (stn-kind c)
         (:element
          (event :start c nil nil)
          (stream-map-events c (lambda (kind &rest args)
                                 (if (eq kind :start)
                                     (event :start (first args) nil nil)
                                     (event kind nil (first args) (second args)))))
          (event :end nil nil nil))
         (:text (event :text c (string-value c) nil))
         (:comment (event :comment c (string-value c) nil))
         (:processing-instruction (event :pi c (local-name c) (string-value c))))))
    sink))

(define-condition streamed-validation-error (error)
  ((code :initform "FODC0007" :reader streamed-validation-error-code)
   (violations :initarg :violations :reader streamed-validation-error-violations)
   (policy :initarg :policy :reader streamed-validation-error-policy)
   (failure-mode :initarg :failure-mode :initform nil :reader streamed-validation-error-failure-mode)
   (accepted :initarg :accepted :reader streamed-validation-error-accepted))
  (:report (lambda (c stream)
             (let ((v (first (streamed-validation-error-violations c))))
               (format stream "err:FODC0007 — the document is not valid against its DTD: ~a~@[ (at ~a)~]~:[~; — the output that left is bad~]"
                       (and v (violation-message v)) (and v (violation-path v))
                       (and (member (streamed-validation-error-failure-mode c) '(:collect :route))
                            (plusp (streamed-validation-error-accepted c)))))))
  (:documentation "A streamed copy's document was not valid against its DTD
   (DTD-VALIDATED-STREAM-COPY): spec:fn-40#func-doc “fn:doc”'s FODC0007, with the
   VIOLATIONS (Layer V records), the FAILURE-MODE and hold POLICY it ran
   under, and the octets the sink had ACCEPTED (SINK-OUTPUT-POSITION).
   Under :COLLECT and :ROUTE that is all of them, so the output is marked
   bad; under :RESTARTS and :ALL-OR-NOTHING only what was pristine when the
   flow stopped (step W0, 2026-10-20: the output was marked bad by POLICY
   :STREAM, which :RESTARTS now answers with a stop)."))

(defun stream-unit-matcher (unit)
  "A predicate on an element node for the consumer's UNIT (internal record of 2026-10-29 Q-A,
   built by internal record of 2026-10-29): a function of the node, used as it is; or an
   expanded name, `Q{URI}LOCAL' or a bare LOCAL for no namespace, interned
   ONCE here (the external-API boundary, naming substrate B5) and compared
   by identity with each node's NAME (invariant I2: no name compared as
   text). A lexical QName with a prefix is refused: there are no bindings
   to resolve it against."
  (etypecase unit
    (function unit)
    (string
     (let* ((clark (and (> (length unit) 2) (string= "Q{" unit :end2 2)))
            (close (and clark (position #\} unit)))
            (local (if close (subseq unit (1+ close)) unit))
            (uri (if close (subseq unit 2 close) "")))
       (when (find #\: local)
         (error "stream unit ~s: a prefixed name has no bindings to resolve against; write Q{uri}local" unit))
       (let ((symbol (intern local (if (zerop (length uri))
                                       *no-namespace-package*
                                       (scaffold-namespace-package uri)))))
         (lambda (n) (eq (name n) symbol)))))))

(defstruct (stream-unit (:conc-name su-) (:constructor %make-stream-unit (matcher)))
  "The consumer's unit as a stream passes (internal record of 2026-10-29 Q-A: the CALLER
   declares it, beside the failure mode; built by internal record of 2026-10-29 S6): MATCHER,
   STREAM-UNIT-MATCHER's predicate; STACK, the elements open now, innermost
   first; OPEN, those of them that are units. A unit's hold is released at
   its end AND when pristine, never at one alone: STREAM-UNIT-OPEN-P keeps
   it while the unit is open, and the consumer's own pristine test keeps it
   after while an obligation still covers it. One owner for every door that
   takes a :UNIT (DTD-VALIDATED-STREAM-COPY, the XSLT doors)."
  matcher (stack '()) (open '()))

(defun make-stream-unit (unit)
  "A STREAM-UNIT for the caller's UNIT, or NIL when there is none: no unit
   is today's behaviour exactly."
  (and unit (%make-stream-unit (stream-unit-matcher unit))))

(defun stream-unit-start (unit node)
  "Element NODE has started: true when it opens one of UNIT's units, which
   is then open until its end (STREAM-UNIT-END)."
  (push node (su-stack unit))
  (when (funcall (su-matcher unit) node)
    (push node (su-open unit))
    t))

(defun stream-unit-end (unit)
  "The innermost open element has ended: if it is a unit, the unit closes."
  (let ((node (pop (su-stack unit))))
    (setf (su-open unit) (delete node (su-open unit) :test #'eq))))

(defun stream-unit-open-p (unit node)
  "Is NODE a unit of UNIT whose end has not passed? NIL when UNIT is NIL."
  (and unit (member node (su-open unit) :test #'eq) t))

(defun %dvsc-can-hold (sink failure-mode)
  "Refuse, before a byte is read, a FAILURE-MODE that may need a hold
   (:ALL-OR-NOTHING, and :RESTARTS for a forward IDREF or a standalone
   document) on a sink that can neither hold nor be discarded whole (Layer
   S: the caller's to refuse, never to stream silently). Asking
   SINK-CHECKPOINT is an action, so the probe's hold is closed again at once.
   Keyed by the failure mode since step W0 (2026-10-20); it was the hold
   policy, which *SAFETY* selected."
  (when (member failure-mode '(:all-or-nothing :restarts))
    (let ((probe (sink-checkpoint sink)))
      (cond (probe (sink-release sink probe))
            ((not (sink-reversible-p sink))
             (error "DTD-VALIDATED-STREAM-COPY: ~a cannot hold its output and cannot roll it back, so it cannot be validated under failure mode ~s"
                    sink failure-mode))))))

(defun %dvsc-opens-hold-p (tap node kinds)
  "Does NODE, just opened, carry an obligation of KINDS of its own — a unit
   whose late finding would judge bytes already handed on (a forward IDREF
   under :RESTARTS)?"
  (some (lambda (ob) (member (ob-kind ob) kinds))
        (gethash node (%validator-scopes tap))))

(defun %dvsc-standalone-p (doc)
  "Does the open stream document DOC say standalone='yes' in its XML
   declaration? Read from the octets the door prepared, before the first
   byte is copied: the question the standalone hold asks (afl-sm SM2)."
  (%declared-standalone-p (ss-octets (stn-source doc))))

(defun %dvsc-standalone-check (v input location)
  "The Standalone Document Declaration judged after the copy's end, for a
   document that says standalone='yes' and has a DTD (core V ready): XML 1.0
   §2.9's VC, which no event carries, so it is the post-check
   PARSE-VALIDATING-DTD runs (%DTD-STANDALONE-FINDINGS over a tree of INPUT,
   read again from INPUT, since the door's prepared octets have the DTD made
   internal). Each finding goes through V's ON-VIOLATION, as an event's would:
   under :HOLD it stops the copy before the hold is released (afl-sm SM2)."
  (when (eq (dsv-ready v) :on)
    (multiple-value-bind (tree model)
        (apply #'parse-with-dtd-model input (and location (list :location location)))
      (dolist (s (%dtd-standalone-findings tree model))
        (%dsv-report v (dv-constraint s) (dv-message s) nil)))))

(define-condition dtd-stream-cross-check-failure (error)
  ((at :initarg :at :reader dtd-stream-cross-check-at)
   (reference :initarg :reference :reader dtd-stream-cross-check-reference)
   (streamed :initarg :streamed :reader dtd-stream-cross-check-streamed))
  (:report (lambda (c s)
             (format s "internal error: DTD-VALIDATED-STREAM-COPY's findings and DTD-VALIDATE's ~
                        over a tree disagree, first at ~a: tree ~s, stream ~s"
                     (dtd-stream-cross-check-at c) (dtd-stream-cross-check-reference c)
                     (dtd-stream-cross-check-streamed c))))
  (:documentation "An engine-defined internal error, raised at *SAFETY* 3 by
   the streamed DTD copy's dual run (%DVSC-CROSS-CHECK, step W0): a defect in
   this engine's validator, never a validity verdict on the document. AT
   names the finding index where the two first part; REFERENCE and STREAMED
   are the tree's and the stream's findings there, (CONSTRAINT LOCATION
   MESSAGE), :ABSENT past a list's end."))

(defun dtd-node-path (node)
  "NODE's element path, each step numbered among its same-named siblings —
   `/r[1]/a[2]', the location a streamed DTD finding carries — or NIL for no
   node. The tree side of the streamed copy's dual run, and the DTD
   differential's (tools/dtd-stream-differential.lisp), which owned it until
   step W0 (2026-10-20). Each step's number counts the same-named elements
   among the preceding siblings MAP-PRECEDING-SIBLINGS walks back over
   (internal record of 2026-12-08, decision of 2026-12-08; until then those before the TAIL
   PARENT-IF-CHILD answers, the parent's whole child list: internal record of 2026-11-15,
   decision of 2026-11-15); the walk steps only through elements, each a child of an
   element parent, so no path moved."
  (when node
    (let ((steps '()))
      (loop for n = node then (parent-node n)
            while (and n (eq (node-type n) :element))
            do (let* ((name (qualified-name n))
                      (p (parent-node n))
                      (k (if (and p (eq (node-type p) :element))
                             (let ((k 1))
                               (map-preceding-siblings
                                (lambda (c)
                                  (when (and (eq (node-type c) :element)
                                             (string= (qualified-name c) name))
                                    (incf k)))
                                n)
                               k)
                             1)))
                 (push (format nil "/~a[~d]" name k) steps)))
      (format nil "~{~a~}" steps))))

(defun dtd-cross-check-difference (streamed reference stopped)
  "Where the streamed copy's findings STREAMED and the tree validator's
   REFERENCE (each a list of (CONSTRAINT LOCATION MESSAGE), in order) part:
   (WHERE TREE-ROW STREAM-ROW), a row past its list's end :ABSENT — or NIL
   when they agree. The stream judges the Standalone Document Declaration
   (`vc-check-rmd') after its events, so REFERENCE's findings of it are
   expected last; a STOPPED copy made only the findings up to its stop, so
   only that many of what is expected (at least one) are compared — one
   under W0's stop, more when W1's restarts answered some before it. Step
   W0's comparison, 2026-10-20, in VALIDATION-CROSS-CHECK-FAILURE's form (in
   order, not as sets)."
  (flet ((rmd-p (row) (equal (first row) "vc-check-rmd")))
    (let* ((expected (append (remove-if #'rmd-p reference) (remove-if-not #'rmd-p reference)))
           (expected (if stopped
                         (subseq expected 0 (min (length expected) (max 1 (length streamed))))
                         expected))
           (i (mismatch expected streamed :test #'equal)))
      (when i
        (flet ((at (list) (let ((tail (nthcdr i list))) (if tail (car tail) :absent))))
          (list (format nil "finding ~d" i) (at expected) (at streamed)))))))

(defun %dvsc-cross-check (v input location stopped)
  "The dual run at *SAFETY* 3 (step W0, 2026-10-20; a self-check, which is
   all *SAFETY* governs): INPUT read again as a tree (PARSE-WITH-DTD-MODEL)
   and judged by DTD-VALIDATE, its findings compared with the streamed
   validator V's by DTD-CROSS-CHECK-DIFFERENCE. A mismatch, or a tree reading
   that refuses, is DTD-STREAM-CROSS-CHECK-FAILURE."
  (flet ((rows (findings tree-p)
           (mapcar (lambda (f)
                     (list (dv-constraint f) (if tree-p (dtd-node-path (dv-node f)) (dv-location f))
                           (dv-message f)))
                   findings)))
    (let* ((streamed (rows (dsv-findings v) nil))
           (reference (handler-case
                          (multiple-value-bind (tree model)
                              (apply #'parse-with-dtd-model input (and location (list :location location)))
                            (rows (dtd-validate tree model) t))
                        (error (e) (list (list :refused (princ-to-string e))))))
           (difference (dtd-cross-check-difference streamed reference stopped)))
      (when difference
        (destructuring-bind (at ref new) difference
          (error 'dtd-stream-cross-check-failure :at at :reference ref :streamed new))))))

(defun %dvsc-verdict (tap sink holds &key input location stopped safety policy failure-mode handled)
  "The streamed copy's verdict, once its events (and any standalone
   post-check) are judged and the stream is closed: at SAFETY 3 the dual run
   first (%DVSC-CROSS-CHECK; STOPPED when the flow was stopped), so a defect
   is named before a verdict is; then, if TAP found a violation no restart
   HANDLED (step W1), the oldest of HOLDS still open is rolled back (taking
   every newer one with it) and STREAMED-VALIDATION-ERROR is raised, with
   the unhandled violations. Returns (values TAP HANDLED). Split out of
   DTD-VALIDATED-STREAM-COPY at step W0 (2026-10-20), where it had been the
   handler's FAIL."
  (when (>= safety 3)
    (%dvsc-cross-check (dvt-core tap) input location stopped))
  (let ((unhandled (remove-if (lambda (x) (member x handled :test #'eq)) (validator-violations tap))))
    (when unhandled
      (let ((oldest (car (last holds))))
        (when oldest (sink-rollback sink (cdr oldest))))
      (error 'streamed-validation-error :violations unhandled :policy policy
                                        :failure-mode failure-mode
                                        :accepted (sink-output-position sink))))
  (values tap handled))

(defstruct (restart-flow (:conc-name rf-))
  "A :RESTARTS copy's answers to its violations (step W1, 2026-10-20): TAP
   the DTD tap; SKIP the COPY-SKIP the copy drops through; HANDLED the
   Layer V records a restart other than STOP-FLOW answered, not raised at
   the end; REPLACEMENTS (ELEMENT ATTRIBUTE VALUE) for USE-VALUE; HANDLER,
   ROUTER, TRUSTED as the copy was given them."
  tap (skip (make-copy-skip)) (handled '()) (replacements '()) handler router trusted)

(defun %dvsc-respond (flow finding)
  "The tap's ON-VIOLATION under :RESTARTS: FINDING (the core's) and its
   Layer V record, just reported, signalled as a published condition
   (SIGNAL-STREAMED-VIOLATION) with the restarts FLOW's trust offers, and
   the pick carried out. A finding about content being dropped (inside the
   dropped subtree, or the node already marked to drop) is handled with it,
   unsignalled. SKIP-NODE is offered for a finding made at a node's own
   start (DVT-OPENING), about an element (it has a location); USE-VALUE when
   the finding has a STAND-IN. STOP-FLOW is W0's stop."
  (let* ((tap (rf-tap flow)) (skip (rf-skip flow))
         (record (first (%validator-violations tap)))
         (opening (dvt-opening tap)))
    (if (or (plusp (copy-skip-depth skip))
            (and opening (eq (copy-skip-target skip) opening)))
        (push record (rf-handled flow))
        (let* ((stand-in (dv-stand-in finding))
               (action (signal-streamed-violation
                        record
                        :offered (offered-streamed-restarts :trusted (rf-trusted flow)
                                                            :droppable (and opening (dv-location finding) t)
                                                            :stand-in-p (and stand-in t)
                                                            :router (rf-router flow))
                        :stand-in (cdr stand-in) :router (rf-router flow) :handler (rf-handler flow))))
          (case (if (consp action) (first action) action)
            (:stop-flow (error 'dtd-stream-invalid :violation finding))
            (:skip-node (setf (copy-skip-target skip) (if (eq (node-type opening) :element) opening :leaf)))
            (:use-value (push (list opening (car stand-in) (second action)) (rf-replacements flow))))
          (push record (rf-handled flow))))))

(defun %dvsc-attribute-value (flow)
  "STREAM-COPY-DOCUMENT's ATTRIBUTE-VALUE for FLOW: the USE-VALUE stand-in
   recorded for this element's attribute, else the value as written."
  (lambda (n a)
    (let ((r (and (rf-replacements flow)
                  (let ((qname (if (zerop (length (or (sta-prefix a) "")))
                                   (sta-local a)
                                   (concatenate 'string (sta-prefix a) ":" (sta-local a)))))
                    (find-if (lambda (x) (and (eq (first x) n) (string= (second x) qname)))
                             (rf-replacements flow))))))
      (if r (third r) (sta-value a)))))

(defun %dvsc-on-violation (flow stops)
  "The core's ON-VIOLATION for a copy: FLOW's %DVSC-RESPOND under :RESTARTS
   (the restarts, step W1), STOP-AT-FIRST-VIOLATION in another mode that
   STOPS, else NIL (collect). Split out of %DVSC-COPY, 2026-10-20."
  (cond (flow (lambda (f) (%dvsc-respond flow f)))
        (stops #'stop-at-first-violation)))

(defun %dvsc-hold-opener (tap sink kinds keep)
  "STREAM-COPY-DOCUMENT's BEFORE-START for a copy that holds by obligation:
   an element that opens an obligation of KINDS of its own (a forward
   IDREF) opens a hold on SINK before its start tag, handed to KEEP as
   (ELEMENT . TOKEN). Split out of the copy at step W1 (2026-10-20)."
  (lambda (n)
    (when (%dvsc-opens-hold-p tap n kinds)
      (let ((token (sink-checkpoint sink)))
        (when token (funcall keep (cons n token)))))))

(defun %dvsc-unit-hold-opener (tap sink kinds keep unit)
  "%DVSC-HOLD-OPENER's BEFORE-START, and with a STREAM-UNIT UNIT one more
   hold, handed to KEEP the same way, before the start tag of each element
   that opens a unit (internal record of 2026-10-29 Q-A, internal record of 2026-10-29 S6): step S's overlapping
   holds, a unit's beside an IDREF's. No UNIT, the opener as it was."
  (let ((opener (%dvsc-hold-opener tap sink kinds keep)))
    (if (null unit)
        opener
        (lambda (n)
          (funcall opener n)
          (when (stream-unit-start unit n)
            (let ((token (sink-checkpoint sink)))
              (when token (funcall keep (cons n token)))))))))

(defun %dvsc-releasable-p (tap hold kinds unit)
  "May HOLD, (NODE . TOKEN), be released now? Its NODE's subtree is
   PRISTINE-P under KINDS — and, when NODE is one of UNIT's units, the unit
   has ended (STREAM-UNIT-OPEN-P): at its end AND when pristine. A
   whole-document hold (NODE NIL) waits for the end."
  (and (car hold)
       (not (stream-unit-open-p unit (car hold)))
       (pristine-p tap (car hold) :kinds kinds)))

(defun %dvsc-unit-closer (unit)
  "STREAM-COPY-DOCUMENT's AFTER-END for a STREAM-UNIT UNIT (the unit
   closes at its end tag), or a no-op without one."
  (if unit
      (lambda () (stream-unit-end unit))
      (constantly nil)))

(defun %dvsc-events-judged (v tap sink holds &key standalone input location probe)
  "Every event of the copy is judged without a stop: a STANDALONE document's
   post-check first, before any hold is released (it may still stop the
   flow), then every one of HOLDS released, and PROBE told :END with no
   hold left. Split out of the copy at step W1 (2026-10-20); the caller
   forgets HOLDS."
  (when standalone
    (when probe (funcall probe :post-check tap sink holds))
    (%dvsc-standalone-check v input location))
  ;; the end of the document has been judged without a stop
  (dolist (h holds) (sink-release sink (cdr h)))
  (when probe (funcall probe :end tap sink '())))

(defun %dvsc-copy (input sink location failure-mode probe flow &optional unit)
  "DTD-VALIDATED-STREAM-COPY's body (split out at step W1, 2026-10-20):
   FLOW, a RESTART-FLOW under :RESTARTS, answers each violation through
   %DVSC-RESPOND and its restarts; otherwise a stopping mode stops at the
   first (STOP-AT-FIRST-VIOLATION). UNIT, a STREAM-UNIT or NIL: the
   consumer's unit, held where holds are (internal record of 2026-10-29 S6)."
  (let* ((policy (validation-hold-policy sink failure-mode))
         (stops (and (member failure-mode '(:all-or-nothing :restarts)) t))
         (safety (current-safety))
         (model (make-dtd-model))
         (v (make-dtd-stream-validator model :on-violation (%dvsc-on-violation flow stops)))
         (tap (make-dtd-validating-tap v))
         (kinds (if (eq failure-mode :all-or-nothing) '(:content :scope :document) '(:scope :document)))
         (holds '())
         (stopped nil))
    (when flow (setf (rf-tap flow) tap))
    (%dvsc-can-hold sink failure-mode)
    (flet ((release-pristine ()
             (setf holds (delete-if (lambda (h)
                                      (when (%dvsc-releasable-p tap h kinds unit)
                                        (sink-release sink (cdr h))
                                        t))
                                    holds))
             (when probe (funcall probe :event tap sink holds))))
      (let* ((doc (open-stream-document input :base-uri location :dtd-model model))
             (standalone (%dvsc-standalone-p doc))
             ;; under :ALL-OR-NOTHING the document's own model covers every
             ;; node, and a standalone document's post-check judges every
             ;; byte: one hold, before the first byte (NIL: released at the end)
             (whole (and stops (or (eq failure-mode :all-or-nothing) standalone))))
        (unwind-protect
             (handler-case
                 (progn
                   (stream-add-fold-tap doc tap :stripped t)
                   (when whole
                     (let ((token (sink-checkpoint sink)))
                       (when token (push (cons nil token) holds))))
                   (stream-copy-document
                    doc sink
                    :before-start (and stops (not whole)
                                       (%dvsc-unit-hold-opener tap sink kinds (lambda (h) (push h holds)) unit))
                    :after-event #'release-pristine
                    :after-end (%dvsc-unit-closer unit)
                    :skip (and flow (rf-skip flow))
                    :attribute-value (and flow (%dvsc-attribute-value flow)))
                   (%dvsc-events-judged v tap sink holds :standalone standalone :input input
                                                         :location location :probe probe)
                   (setf holds '()))
               ;; the flow stopped: the holds are discarded below
               (dtd-stream-invalid () (setf stopped t)))
          (close-stream-document doc)))
      (%dvsc-verdict tap sink holds :input input :location location :stopped stopped
                                    :safety safety :policy policy :failure-mode failure-mode
                                    :handled (and flow (rf-handled flow))))))

(defun %dvsc-untrusted (refusal handler)
  "A trust-external REFUSAL while a :RESTARTS copy reads, published (step
   W1, 2026-10-20) as its code's condition offering STOP-FLOW only —
   nothing stands in for a resource that was not read: an untrusted fetch
   STREAMED-VIOLATION-FODC0016, an unbased system identifier
   (SYSTEM-IDENTIFIER-UNBASED) STREAMED-VIOLATION-FODC0002, the code the
   refusal carries (EXTERNAL-RESOURCE-REFUSAL-CODE; internal record of 2026-11-24, decision of 2026-11-22:
   the unbased one was published as FODC0016). HANDLER sees it like any
   violation; once it is answered, the refusal itself goes on to its door
   (under the same code there), as before W1."
  (signal-streamed-violation (make-violation :code (external-resource-refusal-code refusal)
                                             :message (princ-to-string refusal))
                             :offered '(stop-flow) :handler handler))

(defun dtd-validated-stream-copy (input sink &key location (failure-mode :restarts) unit probe trusted
                                                 (handler (sink-violation-handler sink))
                                                 (router (sink-repair-router sink)))
  "INPUT (what OPEN-STREAM-DOCUMENT reads) copied into SINK as it streams
   (STREAM-COPY-DOCUMENT), judged against its DTD on the way by a
   DTD-VALIDATING-TAP ahead of the copy: step W's first piece, DTD only
   (docs/backlog/streamed-validation.xhtml). FAILURE-MODE is issue #30's
   failure dial, checked by VALIDATION-HOLD-POLICY (step W0, 2026-10-20:
   it was SAFETY, which now governs only the self-check below):

     :ALL-OR-NOTHING  the flow stops at the first violation, and the
                      document is held whole — one hold before the first
                      byte, every obligation kind counted — released once
                      its end is judged, discarded (SINK-ROLLBACK) on a stop;
     :RESTARTS        each violation is SIGNALLED, inside the event that
                      makes it and before that event's bytes, as a published
                      condition (STREAMED-VIOLATION-FODC0007) with restarts
                      (step W1): HANDLER (SINK-VIOLATION-HANDLER's by
                      default) picks among those offered — STOP-FLOW always,
                      SKIP-NODE when TRUSTED (and *STREAMED-TRUST*: trust only
                      tightens inward), USE-VALUE where a declared default
                      stands in, DEFER-TO-REPAIR when there is a ROUTER
                      (SINK-REPAIR-ROUTER's). With no handler, STOP-FLOW:
                      the flow stops there, on every sink. Only an element
                      with a :DOCUMENT obligation of its own (a forward IDREF)
                      opens a hold, before its start tag, released
                      (SINK-RELEASE) once PRISTINE-P under :DOCUMENT and
                      :SCOPE. A trust-external refusal while reading is
                      published too, as STREAMED-VIOLATION-FODC0016 offering
                      STOP-FLOW only, and then goes on to its door;
     :COLLECT, :ROUTE nothing held, the flow not stopped; every violation is
                      collected and raised after the last byte, the output
                      marked bad.

   The Standalone Document Declaration (XML 1.0 §2.9) is judged after the
   end, by %DVSC-STANDALONE-CHECK, for a document that says standalone='yes';
   under :ALL-OR-NOTHING and :RESTARTS such a document is held whole, so no
   byte of it leaves before that post-check passes (the standalone hold,
   afl-sm SM2).

   At CURRENT-SAFETY 3 and above (read once, on this, the caller's, thread)
   the copy's findings are also compared with DTD-VALIDATE's over a tree of
   INPUT (%DVSC-CROSS-CHECK) before any verdict is raised: a self-check,
   DTD-STREAM-CROSS-CHECK-FAILURE on a mismatch.

   UNIT, beside the failure mode, is the CONSUMER's unit (internal record of 2026-10-29 Q-A,
   decided by David 2026-10-29: the caller declares it; internal record of 2026-10-29 S6): an
   element name or a predicate (STREAM-UNIT-MATCHER). Under a mode that
   stops and holds by obligation (:RESTARTS), each unit's start opens a
   hold beside any IDREF's, released at the unit's end AND when pristine,
   so a stop never leaves part of a unit in a holding sink: it is rolled
   back with the oldest open hold. Held memory grows by at most the open
   units' bytes. No UNIT is today's behaviour exactly; under
   :ALL-OR-NOTHING the document is held whole already, and under :COLLECT
   and :ROUTE nothing is withheld (the output is reported bad after the
   last byte), so a unit changes nothing there. No sink changes.

   An unhandled violation is a STREAMED-VALIDATION-ERROR (FODC0007). Returns
   (values TAP HANDLED): the DTD VALIDATING TAP, and the Layer V records a
   restart other than STOP-FLOW answered. PROBE, if given, is called with
   (:EVENT TAP SINK HOLDS) after each event, with :POST-CHECK just before the
   standalone post-check (only when it runs), and with :END once the end is
   judged — the measurement's window. The caller finishes SINK."
  (let ((*streamed-trust* (and trusted *streamed-trust* t))
        (restarts (eq failure-mode :restarts)))
    (handler-bind ((external-resource-untrusted
                     (lambda (c) (when restarts (%dvsc-untrusted c handler)))))
      (%dvsc-copy input sink location failure-mode probe
                  (and restarts (make-restart-flow :trusted *streamed-trust* :handler handler :router router))
                  (make-stream-unit unit)))))

;;; ── Driver 2: the scan of a tree parse ─────────────────────────────

(defclass dtd-validating-handler ()
  ((validator :initarg :validator :reader dvh-validator)
   (marks :initform '() :accessor dvh-marks))
  (:documentation "A scanner handler (SCAFFOLD-PARSE's :HANDLER) that
   drives a validator during the parse that builds the tree."))

(defmethod xml-start-document ((h dtd-validating-handler)) nil)
(defmethod xml-end-document ((h dtd-validating-handler)) (dsv-end-document (dvh-validator h)))
(defmethod xml-start-element ((h dtd-validating-handler) prefix local uri namespaces attributes
                              &optional symbol)
  (declare (ignore uri symbol))
  (push '() (dvh-marks h))
  (dsv-start-element
   (dvh-validator h)
   (if (zerop (length prefix)) local (concatenate 'string prefix ":" local))
   (append
    (loop for (p . u) in namespaces
          collect (cons (if (zerop (length p)) "xmlns" (concatenate 'string "xmlns:" p)) u))
    (loop for (p l nil value) in attributes
          collect (cons (if (zerop (length p)) l (concatenate 'string p ":" l)) value)))))
(defmethod xml-end-element ((h dtd-validating-handler) prefix local uri &optional symbol)
  (declare (ignore prefix local uri symbol))
  (dsv-end-element (dvh-validator h) (pop (dvh-marks h))))
(defmethod xml-text ((h dtd-validating-handler) string) (dsv-content (dvh-validator h) :text string))
(defmethod xml-comment ((h dtd-validating-handler) string)
  (declare (ignore string))
  (dsv-content (dvh-validator h) :comment))
(defmethod xml-processing-instruction ((h dtd-validating-handler) target data)
  (declare (ignore target data))
  (dsv-content (dvh-validator h) :pi))

(defun %dvh-mark (h mark)
  (when (dvh-marks h) (pushnew mark (first (dvh-marks h)))))

(defun parse-validating-dtd (input &key location on-violation strip-whitespace-only-text (index-p t) symbols)
  "SCAFFOLD-PARSE INPUT once, judging it against its DTD during that parse:
   (values DOCUMENT FINDINGS MODEL). FINDINGS are the streamed validator's
   — Element Valid at the earliest event, IDREFs at the end — followed by
   the Standalone Document Declaration's, which compares the finished
   document with a second reading of it and so is judged after the scan
   (%DTD-STANDALONE-FINDINGS). The one parse step D4 gives fn:doc,
   fn:document and fn:parse-xml."
  (let* ((model (make-dtd-model))
         (v (make-dtd-stream-validator model :on-violation on-violation))
         (h (make-instance 'dtd-validating-handler :validator v))
         (doc (let ((*dtd-model* model)
                    (*dtd-mark-hook* (lambda (mark) (%dvh-mark h mark))))
                (scaffold-parse input :handler h :location location :index-p index-p :symbols symbols
                                      :strip-whitespace-only-text strip-whitespace-only-text))))
    (let ((finished (finish-dtd-model model)))
      (when (eq (dsv-ready v) :on)
        (dolist (s (%dtd-standalone-findings doc finished))
          (%dsv-report v (dv-constraint s) (dv-message s) nil)))
      (values doc (dsv-findings v) finished))))
