;;;; live.lisp — which includes an edit touched, from the change records of
;;;; the edit (internal record of 2026-12-04, decision of 2026-12-03; the records are internal record of 2026-12-03's,
;;;; src/dom/change.lisp).
;;;;
;;;; An include names a FRAGMENT: the nodes its pointer identifies in the
;;;; document its href names; with no pointer the document's top-level items,
;;;; the root element and the comments and processing instructions beside it
;;;; (TOP-LEVEL-ITEMS, XInclude 1.0 §4.2.1; internal record of 2026-12-06). A WATCHED-INCLUDE keeps those nodes, not their
;;;; text. After a set of edits of that document its fragment is TOUCHED when
;;;; one of four things holds (INCLUDE-TOUCHED-P):
;;;;   :INSIDE    an edit was inside a node it identified;
;;;;   :NODES     the pointer identifies other nodes now — a sibling put before an
;;;;              element() step, an ID moved, an xpointer() predicate that
;;;;              answers otherwise;
;;;;   :SCOPE     the namespaces in scope round it differ, or the string of a text
;;;;              node it identifies: an edit beside it or of an ancestor;
;;;;   :DOCUMENT  an edit changed the document node's own children — a comment
;;;;              or processing instruction beside the root element — and its
;;;;              nodes are the root element or in it: told as a root replacement
;;;;              is, to be fetched (decision of 2026-12-04, internal record of 2026-12-05).
;;;; Containment alone, the first, missed one change in five of the corpus of
;;;; internal record of 2026-12-04; the first three missed none
;;;; there; the fourth is internal record of 2026-12-05's (an XForms insert beside the root element,
;;;; told nothing before it).
;;;;
;;;; WHEN THE POINTER IS ASKED AGAIN. An xpointer() pointer always: any edit may
;;;; change what an expression answers. A shorthand or element() pointer, or no
;;;; pointer, only when an edit of the set could move an ID or a position, which
;;;; writing a string into a node that is no ID cannot (CHANGE-EFFECT).
;;;;
;;;; WHAT IS NOT DECIDED. A fragment is touched when an edit was inside it even
;;;; if the edits together leave it as it was, or when other nodes replaced its
;;;; own with the same text: telling these from a change is comparing the text,
;;;; which nothing here keeps. And an xpointer() expression that reads another
;;;; document (fn:doc) is asked again at edits of its own document only.

(in-package #:cl-xml-vocabularies/xinclude)

(defclass watched-include ()
  ((href :initarg :href :reader watched-href)
   (pointer :initarg :pointer :reader watched-pointer
            :documentation "The pointer as the include writes it, or NIL.")
   (parsed :initarg :parsed :reader watched-parsed
           :documentation "XPOINTER:PARSE-POINTER's answer; :WHOLE with no
   pointer, :MALFORMED for one that does not parse, which identifies nothing.")
   (nodes :initform '() :accessor watched-nodes
          :documentation "The items the pointer identified when last asked.")
   (elements-p :initform nil :accessor watched-elements-p
               :documentation "Were they all elements, when asked? An edit
   since may have retired a node's handle, so it is not asked again.")
   (surroundings :initform '() :accessor watched-surroundings
                 :documentation "NODE-SURROUNDINGS of each of NODES."))
  (:documentation "One include's address and the nodes it identifies."))

(defun evaluated-pointer-p (parsed)
  "Has PARSED an xpointer() part, whose expression any edit may change the
   answer of? The others find an ID or count elements."
  (and (consp parsed) (eq (first parsed) :scheme-based)
       (some (lambda (part) (equal (xpointer:pointer-scheme part) '(nil . "xpointer")))
             (second parsed))))

(defun top-level-items (document)
  "What an include with no pointer includes of DOCUMENT: its children but a
   document type declaration — the root element and the comments and processing
   instructions beside it. XInclude 1.0 §4.2: \"The document information item of
   the acquired infoset serves as the inclusion target unless the xpointer
   attribute is present and identifies a subresource\"; XInclude 1.0 §4.2.1: \"the
   set of top-level included items is the children of the acquired infoset's
   document information item, except for the document type declaration
   information item child, if one exists\" (decision of 2026-12-05, internal record of 2026-12-06). The
   fragment endpoint answers these, and a live include with no pointer watches
   them. Until internal record of 2026-12-06 both took the document element alone."
  (remove-if-not (lambda (n) (member (dom:node-type n) '(:element :text :comment :processing-instruction)))
                 (dom:child-nodes document)))

(defun identified-nodes (parsed document)
  "The items PARSED (WATCHED-PARSED) identifies in DOCUMENT, a list; none for a
   pointer in error (XPointer Framework §3.3 @no-part-identifies, or an
   expression that fails), as the fragment endpoint answers no fragment."
  (case parsed
    (:whole (top-level-items document))
    (:malformed '())
    (t (handler-case
           (handler-bind ((warning #'muffle-warning)) ; a scheme it does not know, at every edit
             (let ((found (xpointer:resolve-pointer parsed document)))
               (if (listp found) found (list found))))
         (xpointer:xpointer-error () '())))))

(defun implied-bindings (element scope)
  "(PREFIX . URI) for each prefix an attribute of ELEMENT or of an ancestor
   alone gives a namespace, SCOPE having it not. An edited document derives an
   element's own binding from its name and no binding from an attribute's
   (DOM:APPLY-CHANGE leaves those to its caller); its file declares both, so
   they are in scope below in what the fragment endpoint reads."
  (let ((implied '()))
    (loop for node = element then (dom:parent-node node)
          while (and node (eq (dom:node-type node) :element))
          do (dolist (attribute (dom:attributes node))
               (let ((prefix (node-prefix attribute)) (uri (dom:namespace-uri attribute)))
                 (unless (or (null prefix) (string= prefix "xml")
                             (equal uri (cdr (assoc prefix scope :test #'equal)))
                             (assoc prefix implied :test #'equal))
                   (push (cons prefix uri) implied)))))
    implied))

(defun node-surroundings (item)
  "What of ITEM, identified by a pointer, can change with no edit inside it:
   of an element the namespaces its parent has in scope, which its own text
   then declares; of any other node but a document its string, since an edit
   beside a text node may merge into it."
  (cond ((not (dom:node-p item)) nil)
        ((eq (dom:node-type item) :document) nil)
        ((eq (dom:node-type item) :element)
         (let ((parent (dom:parent-node item)))
           (when (and parent (eq (dom:node-type parent) :element))
             (let ((scope (dom:in-scope-namespace-bindings parent)))
               (sort (append (implied-bindings parent scope) (copy-list scope))
                     #'string< :key #'car)))))
        (t (dom:string-value item))))

(defun keep-nodes (watched nodes surroundings)
  "NODES, what WATCHED's pointer identifies now, kept in it."
  (setf (watched-elements-p watched)
        (every (lambda (n) (and (dom:node-p n) (eq (dom:node-type n) :element))) nodes)
        (watched-surroundings watched) surroundings
        (watched-nodes watched) nodes))

(defun rewatch (watched document)
  "WATCHED's pointer asked of DOCUMENT, and its nodes kept: the answer."
  (let ((nodes (identified-nodes (watched-parsed watched) document)))
    (keep-nodes watched nodes (mapcar #'node-surroundings nodes))))

(defun watch-address (href pointer document)
  "A WATCHED-INCLUDE of HREF and POINTER (NIL for none), its nodes as DOCUMENT,
   which HREF names, has them now."
  (let ((watched (make-instance 'watched-include
                                :href href :pointer pointer
                                :parsed (if pointer
                                            (handler-case (xpointer:parse-pointer pointer)
                                              (xpointer:xpointer-error () :malformed))
                                            :whole))))
    (rewatch watched document)
    watched))

(defun id-attribute-p (attribute)
  "Could ATTRIBUTE be an ID a pointer finds: xml:id, or the attribute a host
   language names (XPOINTER:*HOST-LANGUAGE-ID-RULE*)? By local name alone."
  (let ((local (dom:local-name attribute)))
    (or (equal local "id")
        (rassoc local xpointer:*host-language-id-rule* :test #'equal))))

(defun change-effect (change)
  "(LOCUS . MOVES-P) of CHANGE, a DOM:CHANGE, asked right after its edit, while
   its nodes are still there to ask. LOCUS is the node whose subtree holds all
   it changed: a renamed element itself, else the node whose children or
   attributes changed. MOVES-P says it could move an ID, a position or a
   namespace: every edit but a string written into a node that is no ID."
  (let* ((kind (dom:change-kind change))
         (target (dom:change-target change))
         (parent (dom:change-parent change)))
    (case kind
      (:rename (cons (if (eq (dom:node-type target) :attribute) parent target) t))
      (:replace-value (cons parent (and (eq (dom:node-type target) :attribute)
                                        (id-attribute-p target)
                                        t)))
      (t (cons parent t)))))

(defun inside-any-p (node nodes)
  "Is NODE one of NODES, or under one?"
  (loop for n = node then (dom:parent-node n)
        while n thereis (member n nodes :test #'eq)))

(defun document-children-edited-p (nodes document effects)
  "Did an edit of EFFECTS (CHANGE-EFFECT of each) change DOCUMENT's own children —
   a comment or processing instruction put beside the root element, or taken from
   there — while NODES, what a pointer identifies, are the root element or in it?
   Such a set is told as a root replacement is, each of those includes fetched
   again (decision of 2026-12-04, internal record of 2026-12-05): the include of the whole document is the
   document's children (XInclude 1.0 §4.2.1: \"the set of top-level included
   items is the children of the acquired infoset's document information item\"),
   and the same nodes, in the same scope, with no edit inside them, said nothing
   of it. An edit OF such a child is one too: a processing instruction beside the
   root element renamed, whose locus is itself (CHANGE-EFFECT; decision of 2026-12-05,
   internal record of 2026-12-06: until then told to no include of the root element)."
  (let ((element (document-element document)))
    (and element
         (some (lambda (effect)
                 (let ((locus (car effect)))
                   (or (eq (dom:node-type locus) :document)
                       (and (not (eq (dom:node-type locus) :element))
                            (let ((parent (dom:parent-node locus)))
                              (and parent (eq (dom:node-type parent) :document)))))))
               effects)
         (some (lambda (n) (and (dom:node-p n) (inside-any-p n (list element)))) nodes))))

(defun include-touched-p (watched document effects)
  "How a set of edits of DOCUMENT, its EFFECTS (CHANGE-EFFECT of each), touched
   WATCHED's fragment: :NODES, :SCOPE, :DOCUMENT or :INSIDE (the file's head),
   the first that holds, or NIL. WATCHED then keeps the nodes as they are now.
   :INSIDE alone means the fragment is the same nodes in the same scope, and the
   document's children beside its root element as they were, so the edits inside
   it are all that changed (EDIT-PLACES).

   Asked once, at the end of the set. An edit inside a node that a later edit
   of the set took out is found by that later one, whose LOCUS is the node it
   was taken from, and so on up to the fragment or to its own node gone, which
   is :NODES."
  (let* ((was (watched-nodes watched))
         (moved (and effects
                     (or (evaluated-pointer-p (watched-parsed watched))
                         (some #'cdr effects))))
         (nodes (if moved (identified-nodes (watched-parsed watched) document) was))
         (surroundings (if moved (mapcar #'node-surroundings nodes) (watched-surroundings watched)))
         (how (cond ((not (equal nodes was)) :nodes)
                    ((not (equal surroundings (watched-surroundings watched))) :scope)
                    ((document-children-edited-p nodes document effects) :document)
                    ((some (lambda (effect) (inside-any-p (car effect) was)) effects) :inside))))
    (when moved (keep-nodes watched nodes surroundings))
    how))

(defun edit-places (watched kind target)
  "Where in WATCHED's fragment an edit of KIND (DOM:CHANGE-RECORDER's) of TARGET
   is, asked BEFORE the edit: a list of paths, one for each node the pointer
   identified that holds all the edit changes, outermost last — a pointer may
   identify a node and one under it, and the fragment then has that text twice.
   A path is the positions, from 0, of TARGET — of its owner element for an
   attribute — among every kind of child: first which of the fragment's nodes,
   then down from it. NIL when the edit is outside the fragment, and when the
   fragment holds a node that is no element, whose position among the
   fragment's children its text may not keep."
  (let* ((nodes (watched-nodes watched))
         (attribute (eq (dom:node-type target) :attribute))
         (addressed (if attribute (dom:parent-node target) target))
         (whole-target (or attribute
                           (member kind '(:insert-into :insert-into-as-first :insert-into-as-last
                                          :insert-attributes :replace-element-content :rename
                                          :merge-text :declare-namespace :isolate-namespaces)))))
    (when (watched-elements-p watched)
      (let ((down '()) (places '()))
        (loop for node = addressed then parent
              for parent = (and node (dom:parent-node node))
              while node
              do (let ((which (position node nodes :test #'eq)))
                   (when (and which (or down whole-target))
                     (push (cons which down) places)))
                 (when parent
                   (push (position node (dom:child-nodes parent) :test #'eq) down)))
        (nreverse places)))))

(defun include-addresses (document)
  "(HREF . POINTER) of each xi:include of DOCUMENT that names a resource, in
   document order, each address once: what REWRITE-TO-HTMX's stubs of DOCUMENT
   ask for. An include inside another's xi:fallback is not one of them."
  (remove-duplicates
   (loop for include in (skeleton-includes document)
         for (href pointer) = (multiple-value-list (include-address include))
         when (non-empty href) collect (cons href pointer))
   :test #'equal :from-end t))
