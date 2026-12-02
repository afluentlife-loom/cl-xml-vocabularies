;;;; obligations.lisp — the obligation stack and PRISTINE-P, a library over
;;;; fold taps that streamed validators use: Layer V of
;;;; docs/backlog/streamed-validation.xhtml (step O, afl-st, 2026-10-19).
;;;;
;;;; Validity is a set of PENDING OBLIGATIONS. A unit's start opens them and
;;;; its end discharges them: a content model at its element's close
;;;; (:CONTENT), an identity-constraint table at its scoping element's close
;;;; (:SCOPE), IDs and IDREFs at the end of the document (:DOCUMENT). A node is
;;;; PRISTINE when no open obligation's scope covers it — what a sink that
;;;; cannot roll back waits for before it lets the node go (step S).
;;;;
;;;; This file is the mechanism only: an OBLIGATION-VALIDATOR is a FOLD-TAP
;;;; (stream-source.lisp) whose subclass decides what to open and what a
;;;; discharge finds (OBLIGATION-CHECK); the library keeps the stack,
;;;; discharges at the matching close, pins what the open obligations cover,
;;;; locates violations, and answers PRISTINE-P. The DTD and XSD validators
;;;; that use it are steps D and X.

(in-package #:cl-xml-vocabularies/dom)

(defstruct (obligation (:conc-name ob-) (:print-object print-obligation))
  "One pending obligation: KIND :CONTENT, :SCOPE or :DOCUMENT; SCOPE the node
   whose subtree it covers; DATA the validator's own; STATE :OPEN or
   :DISCHARGED; PATH SCOPE's location, taken at the open; PINS the nodes it
   holds (SCOPE first); OUTCOME what OBLIGATION-CHECK returned at the
   discharge."
  kind scope data (state :open) path (pins '()) outcome)

(defun print-obligation (ob stream)
  (print-unreadable-object (ob stream :type t)
    (format stream "~(~A~) ~A ~(~A~)" (ob-kind ob) (ob-path ob) (ob-state ob))))

(defstruct (violation (:conc-name violation-))
  "A validity violation (docs/backlog/streamed-validation.xhtml, Layer V):
   CODE, the code the whole-document validator raises for it; MESSAGE; PATH,
   `/doc[1]/seq[1]/z[1]'; NODE, only when the node was pinned at the report;
   UNIT, (KIND SCOPE-PATH) of the obligation it was found under."
  code message path node unit)

(defclass obligation-validator (fold-tap)
  ((open :initform '() :accessor validator-open-obligations
         :documentation "The open obligations, newest first.")
   (scopes :initform (make-hash-table :test 'eq) :reader %validator-scopes
           :documentation "Scope node → its open obligations, oldest first:
            PRISTINE-P's index. An entry goes when its last obligation does.")
   (violations :initform '() :accessor %validator-violations
               :documentation "Violations reported, newest first.")
   (positions :initform '() :accessor %validator-positions
              :documentation "One #(NODE PATH COUNTS) per open node, innermost
               first: PATH its location, COUNTS its children's step names →
               how many so far, for the next child's position."))
  (:default-initargs :retain :pinned)
  (:documentation
   "A fold tap that validates through obligations (OPEN-OBLIGATION,
    OBLIGATION-CHECK, REPORT-VIOLATION, PRISTINE-P). Subclass it, specialise
    TAP-OPEN / TAP-CLOSE to open obligations and report what is known at once
    (a content model fails at the offending child's start), and
    OBLIGATION-CHECK for what is known only at the discharge. Its frames are
    dropped at close unless an open obligation pins them (:RETAIN :PINNED)."))

(defun %validator-step (node)
  "NODE's step name in a location path, or NIL for the document node."
  (case (node-type node)
    (:document nil)
    (:element (qualified-name node))
    (:text "text()")
    (:comment "comment()")
    (:processing-instruction "processing-instruction()")
    (t (string-downcase (symbol-name (node-type node))))))

(defun %validator-child-path (parent-entry node)
  "NODE's path under PARENT-ENTRY (NIL at the root): the parent's path, then
   NODE's step and its position among the parent's children of that step."
  (let ((step (%validator-step node)))
    (cond ((null step) "")
          ((null parent-entry) (format nil "/~A[1]" step))
          (t (let* ((counts (svref parent-entry 2))
                    (cell (assoc step counts :test #'string=)))
               (if cell
                   (incf (cdr cell))
                   (setf (svref parent-entry 2) (acons step 1 counts)))
               (format nil "~A/~A[~D]" (svref parent-entry 1) step (if cell (cdr cell) 1)))))))

(defmethod tap-open :around ((validator obligation-validator) node parent-state)
  (declare (ignore parent-state))
  (let* ((parent (first (%validator-positions validator)))
         (entry (vector node (%validator-child-path parent node) '()))
         (done nil))
    (push entry (%validator-positions validator))
    (unwind-protect
         (multiple-value-prog1 (call-next-method)
           (setf done t))
      (unless done
        (pop (%validator-positions validator))))))

(defmethod tap-close :around ((validator obligation-validator) node state)
  (declare (ignore state))
  (multiple-value-prog1 (call-next-method)
    ;; :CONTENT and :SCOPE end at their scope's close, in the order opened;
    ;; :DOCUMENT obligations on NODE stay open, and keep NODE pinned
    (dolist (ob (gethash node (%validator-scopes validator)))
      (unless (eq (ob-kind ob) :document)
        (discharge-obligation validator ob)))
    (pop (%validator-positions validator))))

(defmethod tap-end-document :around ((validator obligation-validator) root-state)
  (declare (ignore root-state))
  ;; oldest first, the order they were opened in; the list is taken off the
  ;; validator first, as every one of them is discharged now — each
  ;; discharge's DELETE then walks nothing, where the oldest, at the list's
  ;; tail, made the end O(open²) (XT3, 2026-10-20)
  (let ((open (reverse (validator-open-obligations validator))))
    (setf (validator-open-obligations validator) '())
    (dolist (ob open)
      (discharge-obligation validator ob)))
  (call-next-method))

(defun validator-node-path (validator node)
  "NODE's location while it is open in VALIDATOR, or NIL."
  (let ((entry (find node (%validator-positions validator)
                     :key (lambda (e) (svref e 0)) :test #'eq)))
    (and entry (svref entry 1))))

(defun open-obligation (validator kind scope data)
  "Open an obligation of KIND (:CONTENT, :SCOPE or :DOCUMENT) covering SCOPE
   (an open node) and its descendants, carrying DATA. SCOPE's frame is pinned
   until the discharge. Returns the OBLIGATION."
  (check-type kind (member :content :scope :document))
  (tap-pin validator scope)
  (let ((ob (make-obligation :kind kind :scope scope :data data
                             :path (validator-node-path validator scope)
                             :pins (list scope))))
    (push ob (validator-open-obligations validator))
    (setf (gethash scope (%validator-scopes validator))
          (append (gethash scope (%validator-scopes validator)) (list ob)))
    ob))

(defgeneric obligation-check (validator obligation)
  (:documentation
   "OBLIGATION is being discharged: report what it finds (REPORT-VIOLATION,
    with :OBLIGATION) and return those violations; NIL is satisfied.")
  (:method ((validator obligation-validator) obligation)
    (declare (ignore obligation))
    nil))

(defun obligation-pin (validator obligation node)
  "Pin NODE (it must have a frame) for as long as OBLIGATION is open: a node
   the obligation covers that a later report must still be able to name."
  (tap-pin validator node)
  (push node (ob-pins obligation))
  node)

(defun %delete-once (item list)
  "LIST without its first ITEM (EQ), destructively, walking only as far as
   ITEM. Not DELETE :COUNT 1, which SBCL runs over the whole list
   (measured 2026-10-20, XT3: 0.23 ms a call on 100,000 cells with ITEM
   first)."
  (if (eq (car list) item)
      (cdr list)
      (loop for cell on list
            when (eq (cadr cell) item)
              do (setf (cdr cell) (cddr cell))
                 (return list)
            finally (return list))))

(defun discharge-obligation (validator obligation)
  "Discharge OBLIGATION now: OBLIGATION-CHECK decides, the obligation leaves
   the stack and PRISTINE-P's index, and every pin it holds is released. The
   library calls this at the matching close; a validator calls it earlier
   when the obligation is met sooner (a forward IDREF whose ID has arrived).
   A second discharge does nothing. Returns the check's violations."
  (when (eq (ob-state obligation) :open)
    (let ((found (obligation-check validator obligation))
          (scopes (%validator-scopes validator))
          (scope (ob-scope obligation)))
      (setf (ob-state obligation) :discharged
            (ob-outcome obligation) (or found :satisfied)
            ;; walked only as far as OBLIGATION (%DELETE-ONCE): a close
            ;; discharges the newest, near the front. REMOVE copied the
            ;; whole list, O(open) at EVERY close while forward IDREFs
            ;; wait — 32,000 rows each naming a later ID took 28 s (XT3,
            ;; 2026-10-20)
            (validator-open-obligations validator)
            (%delete-once obligation (validator-open-obligations validator)))
      (let ((left (remove obligation (gethash scope scopes))))
        (if left
            (setf (gethash scope scopes) left)
            (remhash scope scopes)))
      (dolist (node (ob-pins obligation))
        (tap-unpin validator node))
      found)))

(defun %validator-pinned-p (validator node)
  (let ((frame (%fold-frame-of validator node)))
    (and frame (plusp (ff-pins frame)))))

(defun report-violation (validator code message &key node obligation path)
  "Record a violation of CODE with MESSAGE, located at NODE: PATH when given,
   else NODE's while it is open, else OBLIGATION's scope's. NODE is kept only
   when it is pinned now; UNIT is OBLIGATION's kind and scope path. Returns
   the VIOLATION."
  (let ((v (make-violation
            :code code :message message
            :path (or path
                      (and node (validator-node-path validator node))
                      (and obligation (ob-path obligation)))
            :node (and node (%validator-pinned-p validator node) node)
            :unit (and obligation (list (ob-kind obligation) (ob-path obligation))))))
    (push v (%validator-violations validator))
    v))

(defun validator-violations (validator)
  "The violations VALIDATOR has reported, in the order reported."
  (reverse (%validator-violations validator)))

(defun pristine-p (validator node &key kinds)
  "True when no open obligation of VALIDATOR covers NODE: none is scoped on
   NODE or any of its ancestors. O(depth). KINDS, when given, counts only
   obligations of those kinds — what a sink holds for at a level whose
   other kinds are answered by stopping the flow (safety 2 holds for
   :DOCUMENT and :SCOPE, not :CONTENT: docs/backlog/streamed-validation.xhtml,
   step W's first piece)."
  (let ((scopes (%validator-scopes validator)))
    (or (zerop (hash-table-count scopes))
        (loop for a = node then (parent-node a)
              while a
              never (let ((obs (gethash a scopes)))
                      (if kinds
                          (some (lambda (ob) (member (ob-kind ob) kinds)) obs)
                          obs))))))
