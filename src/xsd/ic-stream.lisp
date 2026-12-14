;;;; ic-stream.lisp — identity constraints checked as the document streams
;;;; (streamed validation step K)
;;;;
;;;; docs/backlog/streamed-validation.xhtml, Layer V, "Step K": xs:unique,
;;;; xs:key and xs:keyref (XSD 1.1 Part 1 §3.11.4) over EVENTS, as an
;;;; OBLIGATION-VALIDATOR (step O, src/dom/obligations.lisp) — so a fold tap,
;;;; driven by a stream source or by a walk of a built tree, the same calls in
;;;; the same order. The oracle is identity-constraints.lisp over a built tree
;;;; (tools/ic-stream-differential.lisp).
;;;;
;;;; THE PATHS are the walker's (PARSE-IC-STEPS, the restricted XPath of
;;;; XSD 1.1 Part 1 §3.11.6). They are matched by FRONTS over the open frames — the stream
;;;; walker's technique (src/xslt/streamed.lisp), not its code, which drives
;;;; the cursor through doors over XPath IR: a front is (OWNER STEPS INDEX
;;;; DESCENDANT); a child step matching the opening element arms the next
;;;; step for that element's children; a leading `.//' keeps its front armed
;;;; at every depth below; a final `@NameTest' is matched against the element
;;;; the front stands on, at its start.
;;;;
;;;; TWO SEAMS keep this independent of step X's content frames: RESOLVER, the
;;;; declaration that governs an element (DEFAULT-IC-RESOLVER until X), and
;;;; KEY, a field's key value from its string and node (the tree code's
;;;; untyped key, (:untyped STRING), until X supplies annotations). Step X's
;;;; XSD-IC-VALIDATING-TAP (xsd-stream.lisp, W2a 2026-10-20) supplies both
;;;; from its frames: the frame's declaration and path, and IC-TYPED-KEY
;;;; under the type the frames recorded.

(in-package #:cl-xml-vocabularies/xsd)

;;; ── The default declaration resolver ───────────────────────────────

(defun %ic-global-decl (vocabularies uri local)
  (loop for v in vocabularies
        for decl = (find-element (xsd-vocabulary-registry v) (make-qname (or uri "") local))
        when decl return decl))

(defun %ic-model-decl (type uri local)
  "The element declaration named Q{URI}LOCAL in TYPE's content model, or
   NIL — by name, which Element Declarations Consistent makes enough."
  (when (typep type 'xsd-complex-type)
    (labels ((walk (term)
               (typecase term
                 (xsd-particle (walk (particle-term term)))
                 (xsd-model-group (some #'walk (model-group-particles term)))
                 (xsd-element-decl
                  (let ((q (element-decl-qname term)))
                    (and (equal (or (qname-namespace q) "") (or uri ""))
                         (equal (qname-local q) local)
                         term))))))
      (walk (xsd-complex-type-content-model type)))))

(defun default-ic-resolver (vocabularies)
  "A declaration resolver over VOCABULARIES: the root's declaration among
   the global ones by name; a child's in its parent declaration's type's
   content model by name, else a global one by name (a wildcard's, a
   substitution group member's). Until step X's frames supply the governing
   declaration (docs/backlog/streamed-validation.xhtml, Step K). VOCABULARIES
   must be finalised (REQUIRE-FINALISED-VOCABULARIES)."
  (require-finalised-vocabularies vocabularies 'default-ic-resolver)
  (lambda (node parent-decl)
    (let ((uri (or (nav:namespace-uri node) "")) (local (nav:local-name node)))
      (or (and parent-decl (%ic-model-decl (element-decl-type parent-decl) uri local))
          (%ic-global-decl vocabularies uri local)))))

;;; ── The validator ──────────────────────────────────────────────────

(defstruct (ic-frame (:conc-name icf-))
  "One open element: DECL, its FRONTS (armed for its children), SCOPES (the
   constraints it declares, in opening order), TABLES ((NAME . KEYS) …, its
   own and its descendants' unique/key sequences, kept only for names an open
   ancestor-or-self keyref REFERS to), REFERRED (those names), TARGETS (the
   target records it is), CAPTURES (field captures it is the node of),
   PENDING ((STRING . ATTRIBUTE) value entries of its attributes, keyed at
   its close; 2026-10-20, W2a)."
  decl (fronts '()) (scopes '()) (tables '()) (referred '()) (targets '()) (captures '())
  (pending '()))

(defstruct (ic-scope (:conc-name ics-))
  "One constraint open on its declaring element: CONSTRAINT as the walker
   parsed it, PATH the element's, TARGETS the target records in document
   order (newest first while open), SEEN the target nodes (a selector union
   selects a node once), OBLIGATION its :scope obligation, FOUND the
   violations its discharge reports."
  constraint path (targets '()) (seen (make-hash-table :test 'eq)) obligation (found '()))

(defstruct (ic-target (:conc-name ict-))
  "A selected node of SCOPE: VALUES one list per field of the (STRING . KEY)
   entries its field nodes have given (KEY the KEY seam's, made when the
   value is complete; 2026-10-20, W2a: the strings alone until then),
   SEEN-NODES per field (a field union selects a node once)."
  scope values seen-nodes)

(defstruct (ic-capture (:conc-name icc-))
  "A field element NODE being read: TARGET, FIELD index, OUT its string so far."
  target field node (out (make-string-output-stream)))

(defclass ic-validator (cl-xml-vocabularies/dom:obligation-validator)
  ((resolver :initarg :resolver :reader icv-resolver)
   (key :initarg :key :initform (lambda (string node) (declare (ignore node)) (list :untyped string))
        :reader icv-key
        :documentation "A function of a field's STRING and its NODE, called once the value
         is complete: its key value (IC-TYPED-KEY's shape).")
   (captures :initform '() :accessor icv-captures
             :documentation "The open field-element captures, innermost first: every
              descendant text node is part of each one's string value."))
  (:documentation
   "xs:unique, xs:key and xs:keyref over events (step K): a :scope obligation
    per constraint at its declaring element; fronts match the selector and
    the fields; the discharge reports what XSD 1.1 Part 1 §3.11.4 finds, in
    CHECK-IDENTITY-CONSTRAINTS's order and words."))

(defun %ic-text-of (node)
  (if (typep node 'cl-xml-vocabularies/dom::stream-node)
      (cl-xml-vocabularies/dom::%stn-text-string node)
      (nav:string-value node)))

(defun %ic-front (owner steps)
  "A front for OWNER over the step list STEPS, at its first step."
  (if (equal (first steps) '(:descendant))
      (list owner (rest steps) 0 t)
      (list owner steps 0 nil)))

(defun %ic-hit (validator owner node)
  "NODE is what OWNER's path selects: a target of a scope, or a field node of
   a target."
  (etypecase owner
    (ic-scope
     (unless (gethash node (ics-seen owner))
       (setf (gethash node (ics-seen owner)) t)
       (let* ((fields (fourth (ics-constraint owner)))
              (target (make-ic-target :scope owner
                                      :values (make-list (length fields) :initial-element '())
                                      :seen-nodes (make-list (length fields) :initial-element '()))))
         (push target (ics-targets owner))
         target)))
    (cons
     ;; (TARGET . FIELD): an element field node, read until its end
     (destructuring-bind (target . field) owner
       (unless (member node (nth field (ict-seen-nodes target)) :test #'eq)
         (push node (nth field (ict-seen-nodes target)))
         (let ((capture (make-ic-capture :target target :field field :node node)))
           (push capture (icv-captures validator))
           capture))))))

(defun %ic-attribute-hits (frame owner step node)
  "A field's final attribute STEP at element NODE, FRAME its frame: each
   matching attribute's value is a field node of OWNER, (TARGET . FIELD),
   its entry keyed at NODE's close (FRAME's PENDING), when a nilled element's
   attributes have been judged too (2026-10-20, W2a)."
  (destructuring-bind (target . field) owner
    (dolist (a (nav:attributes node))
      (when (ic-step-matches-p step a)
        (let ((id (cons (nav:namespace-uri a) (nav:local-name a))))
          (unless (member id (nth field (ict-seen-nodes target)) :test #'equal)
            (push id (nth field (ict-seen-nodes target)))
            (let ((entry (cons (nav:string-value a) a)))
              (push entry (icf-pending frame))
              (push entry (nth field (ict-values target))))))))))

(defun %ic-arm (validator frame owner steps node)
  "Arm OWNER's path STEPS at NODE, whose children the first step reads: an
   empty path selects NODE itself; a first attribute step reads NODE's
   attributes now; otherwise a front on FRAME."
  (let ((front (%ic-front owner steps)))
    (destructuring-bind (own steps index descendant) front
      (declare (ignore own index))
      (cond ((null steps)
             ;; `.', or `.//' alone: NODE itself (and, under `.//', each
             ;; element below it, as the descendant front finds them)
             (%ic-select validator frame owner node)
             (when descendant (push front (icf-fronts frame))))
            ((eq (first (first steps)) :attr)
             (%ic-attribute-hits frame owner (first steps) node))
            (t (push front (icf-fronts frame)))))))

(defun %ic-select (validator frame owner node)
  "OWNER's path has selected NODE (FRAME its frame): a selector's target
   arms its fields at NODE; a field's element node is captured."
  (let ((hit (%ic-hit validator owner node)))
    (typecase hit
      (ic-target
       (push hit (icf-targets frame))
       (loop for alternatives in (fourth (ics-constraint owner))
             for field from 0
             do (dolist (steps alternatives)
                  (%ic-arm validator frame (cons hit field) steps node))))
      (ic-capture (push hit (icf-captures frame))))))

(defun %ic-advance (validator parent-frame frame node)
  "The fronts PARENT-FRAME armed, applied to NODE as it opens: a match of a
   child step advances (or, last, selects NODE); a descendant front at its
   first step stays armed."
  (dolist (front (and parent-frame (icf-fronts parent-frame)))
    (destructuring-bind (owner steps index descendant) front
      (when (and descendant (= index 0))
        (push front (icf-fronts frame))
        ;; `.//' alone, descendant-or-self: every element below is selected
        (when (null steps) (%ic-select validator frame owner node)))
      (let ((step (nth index steps)))
        (when (and step (eq (first step) :child) (ic-step-matches-p step node))
          (let ((next (1+ index)))
            (cond ((= next (length steps)) (%ic-select validator frame owner node))
                  ((eq (first (nth next steps)) :attr)
                   (%ic-attribute-hits frame owner (nth next steps) node))
                  (t (push (list owner steps next nil) (icf-fronts frame))))))))))

(defmethod cl-xml-vocabularies/dom:tap-open ((v ic-validator) node parent-state)
  (case (nav:node-type node)
    (:element
     ;; the resolver's second value, when it gives one, is the path the
     ;; element's findings name it by (step X's frames', W2a 2026-10-20)
     (multiple-value-bind (decl named)
         (funcall (icv-resolver v) node (and parent-state (icf-decl parent-state)))
       (let* ((constraints (and decl (ic-checked-constraints decl)))
              (path (or named (cl-xml-vocabularies/dom:validator-node-path v node)))
              (frame (make-ic-frame :decl decl
                                    :referred (append (loop for c in constraints
                                                            when (eq (first c) :keyref) collect (fifth c))
                                                      (and parent-state (icf-referred parent-state))))))
         (%ic-advance v parent-state frame node)
         ;; uniques and keys first, then keyrefs: a keyref to a key on this
         ;; same element reads that key's node table (CHECK-IDENTITY-CONSTRAINTS)
         (dolist (c (append (remove :keyref constraints :key #'first)
                            (remove :keyref constraints :key #'first :test-not #'eq)))
           (let ((scope (make-ic-scope :constraint c :path path)))
             (setf (ics-obligation scope) (cl-xml-vocabularies/dom:open-obligation v :scope node scope))
             (setf (icf-scopes frame) (append (icf-scopes frame) (list scope)))
             (dolist (steps (third c))
               (%ic-arm v frame scope steps node))))
         frame)))
    (:text
     (let ((text (%ic-text-of node)))
       (dolist (c (icv-captures v))
         (write-string text (icc-out c))))
     nil)
    (t nil)))

(defun %ic-close-target (target)
  "TARGET's key-sequence, now its subtree has passed: :MANY when a field
   selected more than one node (XSD 1.1 Part 1 §3.11.4 clause 3), :ABSENT when one selected
   none, else the fields' (STRING . KEY) entries."
  (let ((values (mapcar #'reverse (ict-values target))))
    (cond ((some (lambda (v) (rest v)) values) :many)
          ((some #'null values) :absent)
          (t (mapcar #'first values)))))

(defun %ic-scope-findings (v scope frame)
  "SCOPE's violations at its element's close, in CHECK-IDENTITY-CONSTRAINTS's
   order and words; a unique or key also leaves its node table in FRAME."
  (destructuring-bind (kind name selectors fields &optional refer namespace status) (ics-constraint scope)
    (declare (ignore selectors fields namespace status))
    (let ((path (ics-path scope)) (found '()) (sequences '()))
      (flet ((complain (fmt &rest args)
               (push (cl-xml-vocabularies/dom:report-violation
                      v kind (apply #'format nil fmt args) :obligation (ics-obligation scope))
                     found)))
        (dolist (target (reverse (ics-targets scope)))
          (let ((seq (ict-sequence target)))
            (case seq
              (:many (complain "~(~a: ~a~) ~a: a field selects more than one node" path kind name))
              (:absent (when (eq kind :key)
                         (complain "~a: key ~a: a selected element lacks a field" path name)))
              (t (push (cons (mapcar #'cdr seq) (mapcar #'car seq)) sequences)))))
        (setf sequences (nreverse sequences))
        (if (eq kind :keyref)
            (let ((table (cdr (assoc refer (icf-tables frame) :test #'equal))))
              (loop for (keys . strings) in sequences
                    unless (member keys table :test #'equal)
                      do (complain "~a: keyref ~a: ~{~s~^, ~} is no value of the key ~a"
                                   path name strings (cdr refer))))
            (let ((seen (make-hash-table :test 'equal)))
              (loop for (keys . strings) in sequences
                    do (if (gethash keys seen)
                           (complain "~a: ~(~a~) constraint ~a: duplicate value ~{~s~^, ~}"
                                     path kind name strings)
                           (setf (gethash keys seen) t)))
              (let ((qname (ic-qname (ics-constraint scope))))
                (when (member qname (icf-referred frame) :test #'equal)
                  (let ((cell (assoc qname (icf-tables frame) :test #'equal)))
                    (if cell
                        (setf (cdr cell) (append (cdr cell) (mapcar #'car sequences)))
                        (push (cons qname (mapcar #'car sequences)) (icf-tables frame)))))))))
      (setf (ics-found scope) (nreverse found)))))

(defmethod cl-xml-vocabularies/dom:tap-close ((v ic-validator) node state)
  (when (and state (eq (nav:node-type node) :element))
    ;; the field elements this element is: their string values are done
    (dolist (c (icf-captures state))
      (setf (icv-captures v) (remove c (icv-captures v)))
      (let ((string (get-output-stream-string (icc-out c))))
        (push (cons string (funcall (icv-key v) string (icc-node c)))
              (nth (icc-field c) (ict-values (icc-target c))))))
    ;; its attributes' field values: keyed now, after its own judgement
    (dolist (entry (icf-pending state))
      (setf (cdr entry) (funcall (icv-key v) (car entry) (cdr entry))))
    ;; the targets this element is: their key-sequences are fixed
    (dolist (target (icf-targets state))
      (setf (ict-values target) (list :sequence (%ic-close-target target))))
    ;; its own constraints, in opening order
    (dolist (scope (icf-scopes state))
      (%ic-scope-findings v scope state))
    ;; its node tables to the parent, for the names an open ancestor's
    ;; keyref refers to; dropped otherwise
    (let ((parent (second (cl-xml-vocabularies/dom::fold-tap-stack v))))
      (when parent
        (let ((parent-state (cl-xml-vocabularies/dom::ff-state parent)))
          (when (ic-frame-p parent-state)
            (loop for (name . keys) in (icf-tables state)
                  when (member name (icf-referred parent-state) :test #'equal)
                    do (let ((cell (assoc name (icf-tables parent-state) :test #'equal)))
                         (if cell
                             (setf (cdr cell) (append (cdr cell) keys))
                             (push (cons name keys) (icf-tables parent-state))))))))))
  state)

(defun ict-sequence (target)
  "TARGET's key-sequence as %IC-CLOSE-TARGET fixed it at the target's close."
  (let ((v (ict-values target)))
    (if (and (consp v) (eq (first v) :sequence)) (second v) (%ic-close-target target))))

(defmethod cl-xml-vocabularies/dom:obligation-check ((v ic-validator) obligation)
  "A scope's violations, found at its element's close (%IC-SCOPE-FINDINGS)."
  (ics-found (cl-xml-vocabularies/dom::ob-data obligation)))

;;; ── Entry points ───────────────────────────────────────────────────

(defun make-ic-validator (vocabularies &key resolver key)
  "An IC-VALIDATOR for documents governed by VOCABULARIES — handed over, so
   a keyref still pending on them is judged first (JUDGE-HANDED-OVER-
   KEYREFS; internal record of 2026-11-14, decision of 2026-11-09)."
  (judge-handed-over-keyrefs vocabularies)
  (apply #'make-instance 'ic-validator
         :resolver (or resolver (default-ic-resolver vocabularies))
         (and key (list :key key))))

(defun ic-check-tree (root vocabularies &key resolver key)
  "The tree driver: VOCABULARIES' identity constraints over the built tree
   under ROOT. Returns the violations (DOM:VIOLATION), in the order reported."
  (let ((v (make-ic-validator vocabularies :resolver resolver :key key)))
    (cl-xml-vocabularies/dom:tree-drive-fold-tap v root)
    (cl-xml-vocabularies/dom:validator-violations v)))

(defun ic-check-stream (input vocabularies &key resolver key)
  "The stream driver: VOCABULARIES' identity constraints over INPUT (what
   DOM:OPEN-STREAM-DOCUMENT reads) as it streams. Returns the violations."
  (let* ((v (make-ic-validator vocabularies :resolver resolver :key key))
         (doc (cl-xml-vocabularies/dom:open-stream-document input)))
    (unwind-protect
         (progn (cl-xml-vocabularies/dom:stream-add-fold-tap doc v)
                (cl-xml-vocabularies/dom:stream-skip doc)
                (cl-xml-vocabularies/dom:validator-violations v))
      (cl-xml-vocabularies/dom:close-stream-document doc))))
