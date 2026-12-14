;;;; change.lisp — one edit of a piece document, applied now, and the record
;;;; of what it changed (internal record of 2026-12-03, decision of 2026-12-03).
;;;;
;;;; THE SHARED LAYER over mutation.lisp's PD- edits. Two editors stand on it:
;;;; the XQuery Update Facility, which collects primitives, checks them and
;;;; applies the list in its order (src/xquery-update/pul.lisp), and XForms,
;;;; whose actions apply each edit at once. The eleven kinds are XQUF 3.0
;;;; §8.1's update primitives but upd:put, which changes no tree.
;;;;
;;;; WHAT IS HERE is the tree edit and nothing of either editor's rules. Two
;;;; things the two specifications answer differently reach the edit itself,
;;;; and the caller says which:
;;;;   MERGE     adjacent text merged and an empty text node dropped by this
;;;;             edit (XForms 1.1 §10.2 and §10.3, one edit at a time), or both
;;;;             left for the caller to do once its set of edits is done
;;;;             (an update list, XQUF 3.0 §8.2.3, PD-NORMALISE-TEXT; the
;;;;             nodes of one delete, XForms 1.1 §10.4, and several clones
;;;;             of one insert, XForms 1.1 §10.3,
;;;;             MERGE-CHANGED-TEXT). Who puts it off merges by
;;;;             MERGE-TEXT-UNDER, so a *CHANGE-RECORDER* hears of it;
;;;;   EXISTING  an attribute of the inserted one's name already there:
;;;;             :UPDATE it in place (XForms 1.1 §10.3), or :KEEP both, the
;;;;             end state being the caller's to judge (XQUF 3.0 §8.2.3).
;;;; Everything else is above: types, untyping and revalidation marks,
;;;; namespace isolation, compatibility, order, atomicity; readonly nodes,
;;;; locations, flags and events. The census that placed each is
;;;; internal record of 2026-12-03.

(in-package #:cl-xml-vocabularies/dom)

(defclass change ()
  ((kind :initarg :kind :reader change-kind
         :documentation "The edit's kind, APPLY-CHANGE's.")
   (target :initarg :target :reader change-target
           :documentation "The node the edit was asked of.")
   (parent :initarg :parent :initform nil :reader change-parent
           :documentation "The node whose children or attributes changed; of a replaced value or a new name, the target's parent, NIL for none.")
   (inserted :initarg :inserted :initform '() :reader change-inserted
             :documentation "The nodes the edit put in the tree, in order: copies of its content, each text node as the node that holds its text once merged. An attribute updated in place is itself.")
   (removed :initarg :removed :initform '() :reader change-removed
            :documentation "The nodes the edit took from the tree. A removed attribute's handle is retired (STALE-NODE); a removed child's still reads.")
   (old-value :initarg :old-value :initform nil :reader change-old-value
              :documentation "The string a replaced value had; a renamed node's (PREFIX LOCAL URI); for inserted attributes, one for one, the string of each updated in place, NIL for a new one.")
   (new-value :initarg :new-value :initform nil :reader change-new-value
              :documentation "The string or (PREFIX LOCAL URI) written."))
  (:documentation
   "What one edit changed, APPLY-CHANGE's answer: enough for an editor to do
    what its own rules ask next (a type removed from the parent, an event, an
    entry of a change feed) without reading the tree again."))

(defun node-name-parts (node)
  "(PREFIX LOCAL URI) of NODE, each a string, \"\" for none."
  (let* ((qname (or (qualified-name node) ""))
         (colon (position #\: qname)))
    (list (if colon (subseq qname 0 colon) "")
          (or (local-name node) "")
          (or (namespace-uri node) ""))))

(defun %insert-beside (kind target content parent merge)
  "CONTENT copied in before or after TARGET, a child of PARENT."
  (make-instance 'change :kind kind :target target :parent parent
                         :inserted (if (eq kind :insert-before)
                                       (pd-insert-before target content merge)
                                       (pd-insert-after target content merge))))

(defun %insert-into (kind target content merge)
  "CONTENT copied in as TARGET's first children, or its last (XQUF 3.0 §8.1.3
   upd:insertInto: `in implementation-dependent positions, preserving their
   relative order' — the last here)."
  (let ((first (and (eq kind :insert-into-as-first) (first (child-nodes target)))))
    (make-instance 'change :kind kind :target target :parent target
                           :inserted (if first
                                         (pd-insert-before first content merge)
                                         (pd-append-child target content merge)))))

(defun %write-attributes (element content existing)
  "A copy of each of CONTENT on ELEMENT, by name and string: the attributes,
   and the strings of those that were there and were updated (EXISTING
   :UPDATE), NIL for each new one. One updated in place is one of the nodes
   ELEMENT had, so its identity tells it, and no name is compared here."
  (loop for a in content
        for (prefix local uri) = (node-name-parts a)
        for before = (and (eq existing :update)
                          (mapcar (lambda (b) (cons b (string-value b))) (attributes element)))
        for node = (funcall (ecase existing
                              (:update #'pd-set-attribute)
                              (:keep #'pd-add-attribute))
                            element (and (plusp (length prefix)) prefix) local uri (string-value a))
        collect node into written
        collect (cdr (assoc node before)) into old-values
        finally (return (values written old-values))))

(defun %insert-attributes (kind target content existing)
  (multiple-value-bind (written old-values) (%write-attributes target content existing)
    (make-instance 'change :kind kind :target target :parent target
                           :inserted written :old-value old-values)))

(defun %delete-change (kind target parent merge)
  "TARGET taken from PARENT; NIL when it is in no tree (XQUF 3.0 §8.1.7: `If
   $target has no parent, the XDM instance is unchanged')."
  (when parent
    (let ((there (or (eq (node-type target) :attribute) (parent-node target))))
      (if (eq (node-type target) :attribute)
          (pd-remove-attribute parent target)
          (pd-delete-node target merge))
      (when there
        (make-instance 'change :kind kind :target target :parent parent :removed (list target))))))

(defun %replace-node (kind target content parent merge existing)
  "TARGET, a child or an attribute of PARENT, replaced by copies of CONTENT;
   NIL when it has no parent."
  (when parent
    (make-instance 'change :kind kind :target target :parent parent :removed (list target)
                           :inserted (if (eq (node-type target) :attribute)
                                         (progn (pd-remove-attribute parent target)
                                                (values (%write-attributes parent content existing)))
                                         (pd-replace-children parent :from target :to target :with content
                                                                     :normalise merge)))))

(defun %replace-value (kind target value parent merge)
  "TARGET's own string — an attribute's, a text node's, a comment's, a
   processing instruction's — is VALUE. A text node given \"\" leaves its
   parent at once under MERGE, and is the node removed; without it the node
   stays, empty, until the caller merges (PD-SET-CONTENT)."
  (let ((old (string-value target))
        (emptied (and merge parent (eq (node-type target) :text) (zerop (length value)))))
    (pd-set-content target value merge)
    (make-instance 'change :kind kind :target target :parent parent
                           :removed (and emptied (list target))
                           :old-value old :new-value value)))

(defun %replace-content (kind target content merge)
  "Copies of CONTENT are TARGET's children, and nothing else is."
  (let ((removed (child-nodes target)))
    (make-instance 'change :kind kind :target target :parent target :removed removed
                           :inserted (pd-replace-children target :with content :normalise merge))))

(defun %rename-change (kind target name parent)
  "TARGET is named NAME, (PREFIX LOCAL URI) (PD-RENAME)."
  (let ((old (node-name-parts target)))
    (destructuring-bind (prefix local uri) name
      (pd-rename target prefix local uri))
    (make-instance 'change :kind kind :target target :parent parent :old-value old :new-value name)))

;;; ------------------------------------------------------------------
;;; Who is told (internal record of 2026-12-04, decision of 2026-12-04)
;;;
;;; An edit's address is good until the edit: a removed child's position, a
;;; removed attribute's name and the tree every later address counts in are gone
;;; after it. So what tells edits to another process is asked BEFORE each, here,
;;; where every editor's edits are made, and not by each editor.

(defclass change-recorder ()
  ((before :initarg :before :reader recorder-before
           :documentation "A function of an edit's KIND and TARGET and the keywords :CONTENT, :VALUE and :MERGE, called before it is made; its answer NIL, for an edit it does not tell, or a function of the edit's CHANGE, called right after it.")
   (told :initform '() :accessor recorder-told
         :documentation "What those functions answered, newest first."))
  (:documentation
   "Told each edit the layer makes while it is *CHANGE-RECORDER*: APPLY-CHANGE's
    kinds, and what an editor does beside an edit, under kinds of their own,
    TARGET the node each is made of: :MERGE-TEXT, its children's text merged, left
    unmerged by their edits (MERGE-TEXT-UNDER); :DECLARE-NAMESPACE, VALUE (PREFIX
    URI) declared on it (DECLARE-NAMESPACE); :ISOLATE-NAMESPACES, the scope it has
    kept from what it is under (ISOLATE-NAMESPACES)."))

(defvar *change-recorder* nil
  "The CHANGE-RECORDER told the edits made in this extent, or NIL: no one, and
   an edit then costs this variable's reading more.")

(defun told-changes ()
  "What the recorder in force has been told, to be put back by (SETF
   TOLD-CHANGES) when the edits since are undone (PD-RESTORE)."
  (and *change-recorder* (recorder-told *change-recorder*)))

(defun (setf told-changes) (told)
  (when *change-recorder* (setf (recorder-told *change-recorder*) told)))

(defun tell-change (edit kind target &rest arguments)
  "EDIT's answer, a CHANGE or NIL, EDIT a function that makes the edit KIND,
   TARGET and ARGUMENTS describe: the recorder in force asked before it, and
   told after it when it answered one."
  (let* ((recorder *change-recorder*)
         (after (apply (recorder-before recorder) kind target arguments))
         (change (funcall edit)))
    (when (and after change) (push (funcall after change) (recorder-told recorder)))
    change))

(defun unmerged-text-p (parent)
  "Has PARENT a text child that is empty or beside another?"
  (loop for (node next) on (child-nodes parent)
        thereis (and (eq (node-type node) :text)
                     (or (and next (eq (node-type next) :text))
                         (string= (string-value node) "")))))

(defun merge-text-under (parent)
  "PD-NORMALISE-TEXT of PARENT, the merge its children's edits put off
   (APPLY-CHANGE's MERGE NIL), told to the recorder in force when there is text
   to merge: the addresses of later edits count the nodes it leaves. Its
   values."
  (if (and *change-recorder* (unmerged-text-p parent))
      (let ((holder nil))
        (tell-change (lambda ()
                       (setf holder (nth-value 1 (pd-normalise-text parent)))
                       (make-instance 'change :kind :merge-text :target parent :parent parent))
                     :merge-text parent)
        (values parent holder))
      (pd-normalise-text parent)))

(defun declare-namespace (element prefix uri)
  "PREFIX bound to URI by a declaration on ELEMENT itself, unless it carries one
   for PREFIX (PUSH-NS-DECLARATION, first wins): what an editor's rules ask
   beside an edit, told to the recorder in force as an edit is."
  (flet ((declare-it ()
           (push-ns-declaration (pn-document element) (pn-live-index element) (cons prefix uri))
           (make-instance 'change :kind :declare-namespace :target element :parent element
                                  :new-value (list prefix uri))))
    (if *change-recorder*
        (tell-change #'declare-it :declare-namespace element :value (list prefix uri))
        (declare-it))
    element))

(defun bind-namespace (element prefix uri)
  "PREFIX resolves to URI at ELEMENT: declared on it (DECLARE-NAMESPACE) when it
   does not already, as a rename has it (%PD-BIND-NAMESPACE)."
  (%pd-bind-namespace (pn-document element) element prefix uri #'declare-namespace))

(defun isolate-namespaces (element bindings)
  "PD-ISOLATE-NAMESPACE-SCOPE of ELEMENT, told to the recorder in force."
  (if *change-recorder*
      (tell-change (lambda ()
                     (pd-isolate-namespace-scope element bindings)
                     (make-instance 'change :kind :isolate-namespaces :target element :parent element))
                   :isolate-namespaces element)
      (pd-isolate-namespace-scope element bindings)))

(defun apply-change (kind target &key content value (parent (parent-node target))
                                   (merge t) (existing :update))
  "Make one edit of TARGET's piece document NOW and answer its CHANGE, or NIL
   when TARGET was in no tree to take it from. KIND is an update primitive of
   XQUF 3.0 §8.1: :INSERT-BEFORE, :INSERT-AFTER, :INSERT-INTO,
   :INSERT-INTO-AS-FIRST, :INSERT-INTO-AS-LAST and :INSERT-ATTRIBUTES put
   copies of CONTENT, a list of nodes, in the tree; :REPLACE-NODE and
   :REPLACE-ELEMENT-CONTENT put them in place of TARGET and of its children;
   :DELETE takes TARGET out; :REPLACE-VALUE writes VALUE, a string, and
   :RENAME VALUE, (PREFIX LOCAL URI). PARENT is TARGET's: an editor that
   applies a list gives the one TARGET had before the list's first edit.
   MERGE and EXISTING are the file's head's. Every edit is one of
   mutation.lisp's, which refuses it inside a read extent
   (EDIT-INSIDE-READ-EXTENT) and on a retired handle (STALE-NODE). The
   constraints on what may be whose content are the caller's. A
   *CHANGE-RECORDER* in force is asked before the edit and told after it. An
   open edit set (WITH-EDIT-SET) keeps the CHANGE among its records."
  (flet ((edit ()
           (ecase kind
             ((:insert-before :insert-after) (%insert-beside kind target content parent merge))
             ((:insert-into :insert-into-as-first :insert-into-as-last) (%insert-into kind target content merge))
             (:insert-attributes (%insert-attributes kind target content existing))
             (:delete (%delete-change kind target parent merge))
             (:replace-node (%replace-node kind target content parent merge existing))
             (:replace-value (%replace-value kind target value parent merge))
             (:replace-element-content (%replace-content kind target content merge))
             (:rename (%rename-change kind target value parent)))))
    (let ((change (if *change-recorder*
                      (tell-change #'edit kind target :content content :value value :merge merge)
                      (edit))))
      ;; one of the open edit set's change records (WITH-EDIT-SET, internal record of 2026-12-05)
      (when (and change *edit-set*)
        (push change (edit-set-changes *edit-set*)))
      change)))

(defun merge-changed-text (changes)
  "The merge each of CHANGES put off (APPLY-CHANGE's MERGE NIL), made once the
   last of the set is done: adjacent text under each parent they changed is
   one node, and an empty text node is dropped (MERGE-TEXT-UNDER). Each
   change's inserted nodes are then those that hold their text, as a merge at
   the edit itself leaves them (internal record of 2026-12-04). NILs among CHANGES, edits of nodes
   in no tree, are passed over."
  (let ((changes (remove-if-not (lambda (change) (and change (change-parent change))) changes)))
    (dolist (parent (remove-duplicates (mapcar #'change-parent changes)))
      (let ((holder (nth-value 1 (merge-text-under parent))))
        (dolist (change changes)
          (when (and (eq parent (change-parent change)) (change-inserted change))
            (setf (slot-value change 'inserted)
                  (remove-duplicates (remove nil (mapcar holder (change-inserted change))) :from-end t))))))))
