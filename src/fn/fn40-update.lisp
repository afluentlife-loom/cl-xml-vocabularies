;;;; fn40-update.lisp — fn:update, new in the F&O 4.0 draft of 28 October
;;;; 2026 (spec:fn-40#func-update “fn:update”, Issue 2873 PR 2881; internal record of 2026-11-04 S3),
;;;; on its $actions map since the draft of 11 November 2026 (internal record of 2026-11-15 S2).
;;;;
;;;; `Returns a copy of a tree in which selected nodes have been changed,
;;;; renamed, replaced, or deleted, or in which nodes have been inserted next
;;;; to them.' The origin node is $value if it is a node, else
;;;; fn:jtree($value); the selected nodes are ONE call of $select on it;
;;;; every node of the origin tree is PROCESSED, its attributes and children
;;;; first, giving a node C with no parent, and a selected node's place is
;;;; taken by what the ACTIONS make of C: `the sequence of nodes supplied by
;;;; before, followed by the nodes supplied by replace if that action is
;;;; present, or otherwise by C with the changes of value and rename,
;;;; followed by the nodes supplied by after.' An action's value is called
;;;; with C when it is a single function item that is neither a map nor an
;;;; array (%UPDATE-ACTION). Until internal record of 2026-11-15 the third parameter was the 28
;;;; October draft's (spec:fn-40@2026-10-28#func-update “fn:update”)
;;;; `$replacement as item()* := ()', whose map was a replacement item.
;;;;
;;;; TWO HALVES, one per node model. XNodes are copied through the piece
;;;; builder (the sink protocol, src/dom/sink.lisp): a node with no selected
;;;; node at or below it is SINK-COPY'd whole, keeping its type annotation
;;;; (`An XNode retains the type annotation of the node that it was
;;;; constructed from if neither that node nor any of its attributes or
;;;; descendants is a selected node'); one with a selected descendant is
;;;; constructed afresh, untyped; and only a SELECTED node is built as a
;;;; parentless C, because only there does anything need it as a node.
;;;; JNodes are rebuilt as VALUES: a processed JNode is the (KEY . VALUE)
;;;; pairs it contributes to its parent, and a parent's jvalue is rebuilt
;;;; from its children's pairs — a map of them, an array of their values.
;;;; A selected JNode's C is a parentless JNode keeping its jkey.

(in-package #:cl-xml-vocabularies/fn)

(defun %update-refuse (code fmt &rest args)
  "fn:update's dynamic error CODE (FOUP0003 or FOUP0004), FMT and ARGS the
   message after the function's name."
  (error "err:~a — fn:update: ~?" code fmt args))

(defun %update-selection (origin selected)
  "(values SEL ABOVE): EQ tables of the SELECTED nodes and of every node
   with a selected node below it. ONE walk DOWN from ORIGIN by attribute
   and child steps — an XNode's attributes and children, a JNode's
   j-children — finds each selected node, and a selected node the walk
   does not reach is FOUP0003: `A dynamic error is raised [err:FOUP0003] if
   a selected node cannot be reached from the origin node by one or more
   attribute and child steps. This excludes the origin node itself,
   namespace nodes, and the JNodes that the item axis returns for a Leaf
   JNodeDM: they have a parent, but are not children of it.' Down, not up
   from each selected node: the walk to a root has one owner (fn:root,
   the dynamism census's ROOT), and only the steps the rule names are
   taken."
  (let ((wanted (make-hash-table :test #'eq))
        (sel (make-hash-table :test #'eq))
        (above (make-hash-table :test #'eq)))
    (dolist (s selected)
      (setf (gethash s wanted) t))
    (labels ((walk (node)
               ;; true when NODE is selected or has a selected node below it
               (let ((below nil))
                 (when (eq (cl-xml-vocabularies/dom:node-type node) :element)
                   (dolist (a (cl-xml-vocabularies/dom:attributes node))
                     (when (walk a) (setf below t))))
                 (dolist (c (cl-xml-vocabularies/dom:child-nodes node))
                   (when (walk c) (setf below t)))
                 (when below (setf (gethash node above) t))
                 (when (gethash node wanted)
                   (remhash node wanted)
                   (setf (gethash node sel) t))
                 (or below (gethash node sel)))))
      (let ((origin-wanted (gethash origin wanted)))
        (remhash origin wanted)
        (walk origin)
        (remhash origin sel)
        (when origin-wanted (setf (gethash origin wanted) t))))
    (maphash (lambda (s v)
               (declare (ignore v))
               (%update-refuse "FOUP0003" "the selected node ~s cannot be reached from the origin node by attribute and child steps" s))
             wanted)
    (values sel above)))

(defun %update-action-name (key)
  "The action KEY of an $actions map names, as a string, or NIL: one of
   the strings spec:fn-40#func-update “fn:update”'s $actions type
   enumerates, `$actions as map(enum('value', 'rename', 'replace',
   'before', 'after'), item()*) := { 'replace': () }'. A key that is an
   xs:string or xs:untypedAtomic is compared by its string value (an
   untyped key is cast to the enumeration type by coercion); any other key
   is no member."
  (and (or (stringp key)
           (and (xt:typed-value-p key)
                (eq (cl-xml-vocabularies/types:xpath-type-of key) :untypedatomic)))
       (find (to-xpath-string key) '("value" "rename" "replace" "before" "after")
             :test #'string=)))

(defun %update-actions (actions actions-p)
  "$actions as an alist (NAME . VALUE), NAME an %UPDATE-ACTION-NAME, for a
   call that supplied ACTIONS (ACTIONS-P), else the default `{ 'replace':
   () }': `The default value of $actions deletes the selected nodes.' The
   argument is coerced to its declared type, so one that is not a single
   map, or a key the enumeration does not have, is XPTY0004 (qt4tests
   fn-update-action-010, -043). Checked before any node is selected: `A
   dynamic error is raised [err:FOUP0004] … $actions contains replace
   together with value or rename' whatever $select returns
   (fn-update-action-044)."
  (if (not actions-p)
      (list (cons "replace" nil))
      (let ((items (%items-of actions))
            (alist '()))
        (unless (and items (null (cdr items)) (xm:xdm-map-p (car items)))
          (coded-error "err:XPTY0004 — fn:update: $actions is map(enum('value', 'rename', 'replace', 'before', 'after'), item()*), got ~d item~:p"
                 (length items)))
        (xm:do-map (k v (car items))
          (let ((name (%update-action-name k)))
            (unless name
              (coded-error "err:XPTY0004 — fn:update: the key ~s of $actions is not one of 'value', 'rename', 'replace', 'before', 'after'"
                     k))
            (push (cons name v) alist)))
        (when (and (assoc "replace" alist :test #'string=)
                   (or (assoc "value" alist :test #'string=)
                       (assoc "rename" alist :test #'string=)))
          (%update-refuse "FOUP0004" "$actions contains replace together with ~:[rename~;value~]"
                          (assoc "value" alist :test #'string=)))
        alist)))

(defun %update-action (actions name c)
  "(values ITEMS PRESENT-P): the value of the action NAME of ACTIONS for
   the constructed node C, as a list of items. `If the value of an action
   is a single function item that is neither a map nor an array, it is
   coerced to the type fn(node()) as item()* and called with C as its
   argument, and the result of that call is used instead.'"
  (let ((entry (assoc name actions :test #'string=)))
    (if (null entry)
        (values nil nil)
        (let ((items (%items-of (cdr entry))))
          (values (if (and items (null (cdr items))
                           (or (xpath-function-item-p (car items)) (functionp (car items)))
                           (null (%update-container-kind (car items))))
                      (%items-of (funcall (coerce-to-xpath-callback (car items) 1) c))
                      items)
                  t)))))

(defvar *update-attribute-names* nil
  "A cell holding the (URI . LOCAL) of every attribute written so far to
   the element being constructed: FOUP0004 when `The result would contain
   two attributes of the same element with the same name, or two entries
   of the same map with the same key.'")

(defun %update-name (node)
  "(values URI LOCAL PREFIX) of the named XNode NODE, PREFIX NIL for none."
  (let* ((q (cl-xml-vocabularies/dom:qualified-name node))
         (colon (and q (position #\: q))))
    (values (or (cl-xml-vocabularies/dom:namespace-uri node) "")
            (cl-xml-vocabularies/dom:local-name node)
            (and colon (subseq q 0 colon)))))

(defun %update-note-attribute (uri local)
  "Record the attribute {URI}LOCAL on the element being constructed, or
   FOUP0004 when it already has one of that name."
  (when *update-attribute-names*
    (let ((key (cons uri local)))
      (when (member key (car *update-attribute-names*) :test #'equal)
        (%update-refuse "FOUP0004" "the element would have two attributes named Q{~a}~a" uri local))
      (push key (car *update-attribute-names*)))))

(defun %update-copy (node)
  "Copy NODE, an XNode the substitution or the origin tree supplies, into
   the element or document being built: an attribute is noted
   (%UPDATE-NOTE-ATTRIBUTE) before it is copied."
  (when (eq (cl-xml-vocabularies/dom:node-type node) :attribute)
    (multiple-value-bind (uri local) (%update-name node)
      (%update-note-attribute uri local)))
  (cl-xml-vocabularies/dom:sink-copy node))

(defun %update-keep-default (c)
  "Under an element a rename gave a new default namespace, keep on the node
   just written for its child C — when it is C's element, by name — the
   default C had: F&O 4.0 fn:update gives the renamed element `a binding for
   the prefix and the namespace URI of its new name' and its children, the
   nodes that take their place, none, while the piece builder derives a
   child's scope from its parent (DOM::PD-KEEP-DEFAULT-NAMESPACE; internal record of 2026-11-30,
   QT4 fn-update-xquf-namespace-errors-q16). A child an action renamed or
   replaced, or followed by nodes an after action supplies, is not the last
   node written under its own name, and is left as written."
  (when (eq (cl-xml-vocabularies/dom:node-type c) :element)
    (let* ((pb (cl-xml-vocabularies/dom:open-piece-builder cl-xml-vocabularies/dom:*sink*))
           (written (and pb (cl-xml-vocabularies/dom:pb-last-appended-node pb))))
      (when (and written
                 (eq (cl-xml-vocabularies/dom:node-type written) :element)
                 (equal (cl-xml-vocabularies/dom:local-name written) (cl-xml-vocabularies/dom:local-name c))
                 (equal (cl-xml-vocabularies/dom:namespace-uri written) (cl-xml-vocabularies/dom:namespace-uri c)))
        (cl-xml-vocabularies/dom::pd-keep-default-namespace
         written (or (cl-xml-vocabularies/dom:namespace-uri-for-prefix c "") ""))))))

(defun %update-emit-children (node sel above actions name)
  "Write the nodes that take the place of NODE's children (%UPDATE-EMIT), the
   element NAME — (URI LOCAL PREFIX), or NIL — renames it to open: when the
   rename gives it a default namespace it did not have, each child element
   keeps its own (%UPDATE-KEEP-DEFAULT; internal record of 2026-11-30). Its own function so
   %UPDATE-CONSTRUCT-ELEMENT stays under the CC ratchet's band."
  (let ((new-default (and name (zerop (length (or (third name) "")))
                          (plusp (length (first name)))
                          (not (equal (first name)
                                      (or (cl-xml-vocabularies/dom:namespace-uri-for-prefix node "") ""))))))
    (dolist (c (cl-xml-vocabularies/dom:child-nodes node))
      (%update-emit c sel above actions :child)
      (when new-default (%update-keep-default c)))))

(defun %update-construct-element (node sel above actions text-p text name)
  "%UPDATE-CONSTRUCT's element: NODE's name and in-scope namespaces, its
   attributes processed, and its children processed — or, with TEXT-P, the
   one text node TEXT in their place (`The resulting string replaces the
   children of an element with a single text node, and its attributes are
   retained'). With NAME, a list (URI LOCAL PREFIX), the element is
   renamed: `its in-scope namespaces get a binding for the prefix and the
   namespace URI of its new name, which replaces an existing binding of
   that prefix; if the new name has neither a prefix nor a namespace URI,
   the binding for the default namespace is removed. An attribute whose
   name uses a replaced binding is renamed with a different,
   implementation-dependent prefix' — the piece builder's attribute fixup
   at the element's end (%PB-FIXUP-ATTRIBUTE-NAMESPACES)."
  (multiple-value-bind (uri local prefix) (if name (values-list name) (%update-name node))
    (let ((bindings (cl-xml-vocabularies/dom:in-scope-namespace-bindings node)))
      (cl-xml-vocabularies/dom:sink-start-element uri local prefix)
      (if name
          (progn
            (cl-xml-vocabularies/dom:sink-namespaces bindings :skip-prefix (or prefix ""))
            (when (and (null prefix) (zerop (length uri))
                       (find-if (lambda (b) (and (zerop (length (or (car b) "")))
                                                 (plusp (length (or (cdr b) "")))))
                                bindings))
              (cl-xml-vocabularies/dom:sink-namespace "" "")))
          (cl-xml-vocabularies/dom:sink-namespaces bindings)))
    (let ((*update-attribute-names* (list nil)))
      (dolist (a (cl-xml-vocabularies/dom:attributes node))
        (%update-emit a sel above actions :attribute))
      (if text-p
          (when (plusp (length text)) (cl-xml-vocabularies/dom:sink-text text))
          (%update-emit-children node sel above actions name)))
    (cl-xml-vocabularies/dom:sink-end-element)))

(defun %update-checked-content (kind s)
  "S as the content of a constructed comment or processing instruction
   (KIND), or FOUP0004 when `The value of value does not satisfy the
   constraints that the data model places on the content of a comment or a
   processing instruction' — no `--' and no final `-' in a comment, no
   `?>' in a PI."
  (when (if (eq kind :comment)
            (or (search "--" s) (and (plusp (length s)) (char= (char s (1- (length s))) #\-)))
            (search "?>" s))
    (%update-refuse "FOUP0004" "~s cannot be the content of a ~(~a~)" s kind))
  s)

(defun %update-construct (node sel above actions &key (text nil text-p) name)
  "Write the node constructed from the XNode NODE to the current sink: its
   own kind and name, its attributes and children each PROCESSED
   (%UPDATE-EMIT), untyped. `XNodes. C is a copy of N whose attributes and
   children are the nodes that take their place.' With TEXT, the string a
   value action gives (%UPDATE-VALUE-STRING): `The resulting string
   replaces the children of an element with a single text node, and its
   attributes are retained; for an attribute, text node, comment, or
   processing instruction, it replaces the string value.' With NAME, the
   (URI LOCAL PREFIX) a rename action gives (%UPDATE-NEW-NAME): `The value
   of rename becomes the name of an element, an attribute, or a processing
   instruction.' An attribute that is named xml:id after the update `is
   subject to xml:id processing in the same way' as in a computed
   attribute constructor: its value whitespace-normalized."
  (let ((text (cond (text-p text)
                    ((member (cl-xml-vocabularies/dom:node-type node) '(:element :document)) nil)
                    (t (cl-xml-vocabularies/dom:string-value node)))))
    (ecase (cl-xml-vocabularies/dom:node-type node)
      (:element (%update-construct-element node sel above actions text-p text name))
      (:attribute
       (multiple-value-bind (uri local prefix) (if name (values-list name) (%update-name node))
         (%update-note-attribute uri local)
         (cl-xml-vocabularies/dom:sink-attribute
          uri local prefix
          (if (and (or name text-p) (string= uri "http://www.w3.org/XML/1998/namespace") (string= local "id"))
              (%update-normalized text)
              text))))
      (:text
       (when (plusp (length text)) (cl-xml-vocabularies/dom:sink-text text)))
      (:comment
       (cl-xml-vocabularies/dom:sink-comment (%update-checked-content :comment text)))
      (:processing-instruction
       (cl-xml-vocabularies/dom:sink-processing-instruction
        (if name (second name) (cl-xml-vocabularies/dom:local-name node))
        (%update-checked-content :processing-instruction text)))
      (:document
       (if text-p
           (when (plusp (length text)) (cl-xml-vocabularies/dom:sink-text text))
           (dolist (c (cl-xml-vocabularies/dom:child-nodes node))
             (%update-emit c sel above actions :child)))))))

(defun %update-detached (thunk &key attribute document)
  "The node THUNK writes into a fresh piece builder, with no parent (`C
   has no parent, so no navigation from it leads back to the tree of N'):
   the builder's document itself for DOCUMENT, else its one top-level
   child, or its attribute for ATTRIBUTE — XQUERY::BUILD-DETACHED's idiom."
  (let ((builder (cl-xml-vocabularies/dom:make-piece-builder)))
    ;; a parentless node is no attribute of the element being built
    (let ((cl-xml-vocabularies/dom:*sink* builder)
          (*update-attribute-names* nil))
      (funcall thunk))
    (let ((root (cl-xml-vocabularies/dom:piece-builder-root builder)))
      (if document
          root
          (progn
            (setf (cl-xml-vocabularies/dom:pd-detached-top-p (cl-xml-vocabularies/dom:pb-document builder)) t)
            (first (if attribute
                       (cl-xml-vocabularies/dom:attributes root)
                       (cl-xml-vocabularies/dom:child-nodes root))))))))

(defun %update-emit (node sel above actions position)
  "Write what the XNode NODE, at POSITION (:attribute or :child of the
   element being built), PROCESSES to: a copy of it, keeping its type
   annotation, when no selected node is at or below it; the node
   constructed from it (%UPDATE-CONSTRUCT) when one is below it; and when
   it is selected, what the actions make of the parentless C constructed
   from it (%UPDATE-EMIT-ACTIONS)."
  (cond ((gethash node sel)
         (let ((c (%update-detached
                   (lambda () (%update-construct node sel above actions))
                   :attribute (eq position :attribute))))
           (%update-emit-actions c actions position)))
        ((gethash node above) (%update-construct node sel above actions))
        (t (%update-copy node))))

(defun %update-emit-actions (c actions position)
  "Write what the ACTIONS make of C, the node constructed from a selected
   XNode at POSITION: `The result is the sequence of nodes supplied by
   before, followed by the nodes supplied by replace if that action is
   present, or otherwise by C with the changes of value and rename,
   followed by the nodes supplied by after.' Every action is evaluated
   (%UPDATE-ACTION) before anything is written, each with C."
  (multiple-value-bind (replace replace-p) (%update-action actions "replace" c)
    (multiple-value-bind (value value-p) (%update-action actions "value" c)
      (multiple-value-bind (rename rename-p) (%update-action actions "rename" c)
        (let ((before (%update-action actions "before" c))
              (after (%update-action actions "after" c))
              (name (and rename-p (%update-new-name c rename)))
              (text (and value-p (%update-value-string value))))
          (%update-emit-supplied c before position)
          (cond (replace-p (%update-emit-supplied c replace position))
                ((or value-p rename-p)
                 (let ((none (make-hash-table :test #'eq)))
                   (if value-p
                       (%update-construct c none none nil :text text :name name)
                       (%update-construct c none none nil :name name))))
                (t (%update-copy c)))
          (%update-emit-supplied c after position))))))

(defun %update-emit-supplied (c items position)
  "Write the nodes the value ITEMS of a replace, before or after action
   supplies for the selected XNode whose constructed node is C, at
   POSITION. `A value supplies nodes as follows: a document node or a root
   JNode supplies copies of its children, a map or an array the children
   of the root JNode that fn:jtree returns for it, and any other node a
   copy of itself.' FOUP0004 when `The value of replace, before, or after
   contains an item that is neither a node, a map, nor an array, or a
   supplied node cannot appear at the position of the selected node. For
   XNodes, the nodes supplied for an attribute must be attributes, and
   those supplied for a child of an element or document node must be
   XNodes that are neither attributes nor namespace nodes' — so a JNode, a
   map and an array (whose supplied nodes are JNodes) are refused here."
  (labels ((place (n)
             (let ((kind (cl-xml-vocabularies/dom:node-type n)))
               (cond ((eq kind :jnode)
                      (%update-refuse "FOUP0004" "a JNode cannot appear at the position of the XNode ~s" c))
                     ((eq kind :document)
                      (dolist (child (cl-xml-vocabularies/dom:child-nodes n)) (place child)))
                     ((eq kind :namespace)
                      (%update-refuse "FOUP0004" "a namespace node cannot appear at the position of ~s" c))
                     ((eq (eq kind :attribute) (eq position :attribute))
                      (%update-copy n))
                     (t (%update-refuse "FOUP0004" "~:[an attribute~;a node that is not an attribute~] cannot appear at the position of ~:[a child~;an attribute~]"
                                        (eq position :attribute) (eq position :attribute)))))))
    (dolist (j items)
      (cond ((cl-xml-vocabularies/dom:gnode-p j) (place j))
            ((%update-container-kind j)
             (%update-refuse "FOUP0004" "a ~(~a~) supplies JNodes, which cannot appear at the position of the XNode ~s"
                             (%update-container-kind j) c))
            (t (%update-refuse "FOUP0004" "~s is neither a node, a map, nor an array" j))))))

(defun %update-value-string (items)
  "The string a value action's ITEMS give an XNode: `The value of value
   is atomized, and the string values of the resulting atomic items are
   joined with a single space as separator.' A map or a function item is
   FOTY0013 by atomization (qt4tests fn-update-action-062); an array
   atomizes to its members (fn-update-action-019)."
  (fn:|string-join| (loop for i in items nconc (%splice-atomized (fn:|data| i))) " "))

(defun %update-normalized (s)
  "S whitespace-normalized, as xml:id processing leaves an attribute named
   xml:id (spec:fn-40#func-update “fn:update”: `an attribute that is named
   xml:id after the update is subject to xml:id processing in the same
   way' as in a computed attribute constructor): leading and trailing
   spaces, tabs, carriage returns and line feeds removed, each run inside
   it one space (qt4tests fn-update-action-067, -068)."
  (let ((ws '(#\Space #\Tab #\Return #\Newline)))
    (with-output-to-string (out)
      (let ((pending nil) (started nil))
        (loop for ch across s
              do (if (member ch ws)
                     (setf pending started)
                     (progn (when pending (write-char #\Space out))
                            (setf pending nil started t)
                            (write-char ch out))))))))

(defun %update-new-name (c items)
  "(URI LOCAL PREFIX) of the name a rename action's ITEMS give the
   constructed XNode C, PREFIX NIL for none. FOUP0004 when `A node is
   renamed that is neither an element, an attribute, a processing
   instruction, nor a child of a Map JNode, or the new name is invalid:
   the name of an element or an attribute is subject to the same rules as
   in computed constructors …, and the name of a processing instruction
   must have no namespace URI, and a local name other than xml in any
   combination of upper and lower case' — the computed constructors' rules
   being that no name has the prefix xmlns or the xmlns namespace, the
   prefix xml goes with the XML namespace and nothing else does, and no
   attribute is named xmlns. A type error when `the value of rename is not
   a single xs:QName for an XNode': the draft's error reference prints as
   `[ERROR errorref TY0004 NOT FOUND]', and the qt4tests cases expect
   XPTY0004 (fn-update-action-034, -045, -046). An attribute name with a
   namespace and no prefix takes one, `as in a computed attribute
   constructor' (fn-update-action-027), which namespace fixup renames if
   the element binds it otherwise."
  (let ((kind (cl-xml-vocabularies/dom:node-type c))
        (xml "http://www.w3.org/XML/1998/namespace")
        (xmlns "http://www.w3.org/2000/xmlns/"))
    (unless (member kind '(:element :attribute :processing-instruction))
      (%update-refuse "FOUP0004" "a ~(~a~) node cannot be renamed" kind))
    (unless (and items (null (cdr items)) (xpath-qname-p (car items)))
      (coded-error "err:XPTY0004 — fn:update: the value of rename for an XNode must be a single xs:QName, got ~s" items))
    (let* ((q (car items))
           (uri (or (xpath-qname-namespace q) ""))
           (local (xpath-qname-local-name q))
           (prefix (let ((p (xpath-qname-prefix q))) (and p (plusp (length p)) p))))
      (when (if (eq kind :processing-instruction)
                (or (plusp (length uri)) (string-equal local "xml"))
                (or (equal prefix "xmlns") (string= uri xmlns)
                    (not (eq (equal prefix "xml") (string= uri xml)))
                    (and (eq kind :attribute) (null prefix) (zerop (length uri)) (string= local "xmlns"))))
        (%update-refuse "FOUP0004" "~a is not a valid name for a renamed ~(~a~)" (to-xpath-string q) kind))
      (list uri local (or prefix (and (eq kind :attribute) (plusp (length uri)) "ns"))))))

(defun %update-detached-jnode (value key)
  "A JNode with jvalue VALUE and jkey KEY and no jparent: a processed C.
   `A JNode C retains the ·jkey· property of N' and `C has no ·jparent·'.
   fn:jtree's fresh root (the one root constructor's one caller, J1c),
   given the key."
  (let ((j (fn:|jtree| value)))
    (setf (cl-xml-vocabularies/dom::jnode-key j) key)
    j))

(defun %update-container-kind (item)
  "The JNode kind ITEM makes a parent: :map, :array, or NIL for a leaf."
  (cond ((xm:xdm-map-p item) :map)
        ((and (vectorp item) (not (stringp item))) :array)
        (t nil)))

(defun %update-jnode-kind (j)
  "The kind of the JNode J, from its jvalue (spec:xdm-40#id-JNodes “JNodes”:
   \"JNodes can be classified as one of four kinds, based on the ·jvalue·
   property\"): :sequence for two or more items (a Sequence JNode), else
   :map, :array, or NIL for a Leaf JNode (%UPDATE-CONTAINER-KIND of the one
   item, or of none)."
  (let* ((value (cl-xml-vocabularies/dom::jnode-value j))
         (items (if (listp value) value (list value))))
    (if (cdr items)
        :sequence
        (%update-container-kind (first items)))))

(defun %update-parent-kind (j)
  "The kind (%UPDATE-JNODE-KIND) of J's jparent — :map, :array or :sequence,
   the kinds spec:fn-40#func-update “fn:update”'s position rules name
   (%UPDATE-SUPPLIED-PAIRS). NIL for a root, and NIL for a JNode that has
   a parent but is not one of its children — the item axis's J (\"G is the
   parent of J, but J is not a child of G\", spec:xpath-40#axes “Axes”),
   which so fills no Map or Array position: `the nodes supplied for a
   child of a Map JNode must be children of a Map JNode, and those
   supplied for a child of an Array JNode must be children of an Array
   JNode' (FOUP0004). Until internal record of 2026-11-15 J took G's kind, and was accepted as
   an entry or member wherever G's kind matched.
   The parent is NAV:PARENT-IF-CHILD's, the one asker (internal record of 2026-11-15, decision
   470)."
  (let ((parent (cl-xml-vocabularies/dom:parent-if-child j)))
    (and parent (%update-jnode-kind parent))))

(defun %update-jvalue (node sel above actions)
  "The jvalue of the JNode constructed from NODE: NODE's own when no
   selected node is below it, else rebuilt from its j-children's
   contributions (%UPDATE-JNODE-PAIRS) by NODE's kind (%UPDATE-JNODE-KIND):
   `Its ·jvalue· property is rebuilt from the nodes that take the place of
   the children of N, in the order of those nodes: a map of their keys and
   values if N is a Map JNode, an array of their values if it is an Array
   JNode, and the sequence of their values if it is a Sequence JNode. A
   Leaf JNode has no children and retains the ·jvalue· property of N.' A
   map gets each key once (`two entries of the same map with the same key'
   is FOUP0004); a sequence `reduced to a single item, or to none, is the
   value of a Leaf JNode', which is what the engine's sequence of one item
   or none already is."
  (let ((value (cl-xml-vocabularies/dom::jnode-value node)))
    (if (not (gethash node above))
        value
        (let ((pairs (loop for c in (cl-xml-vocabularies/dom:child-nodes node)
                           append (%update-jnode-pairs c sel above actions))))
          (case (%update-jnode-kind node)
            (:map
             (let ((m (xm:map-from-pairs nil)))
               (loop for (k . v) in pairs
                     do (when (xm:map-has-key-p m k)
                          (%update-refuse "FOUP0004" "the map would have two entries with the key ~s" k))
                        (setf m (xm:map-with m k v)))
               m))
            (:array (coerce (mapcar #'cdr pairs) 'simple-vector))
            (:sequence
             (let ((items (loop for pair in pairs append (%items-of (cdr pair)))))
               (if (cdr items) items (car items))))
            (t value))))))

(defun %update-jnode-pairs (node sel above actions)
  "The (KEY . VALUE) children the processed JNode NODE contributes to its
   jparent's rebuilt jvalue: its own jkey with its jvalue (%UPDATE-JVALUE)
   when it is not selected; when it is, what the ACTIONS make of the
   parentless C constructed from it — `the sequence of nodes supplied by
   before, followed by the nodes supplied by replace if that action is
   present, or otherwise by C with the changes of value and rename,
   followed by the nodes supplied by after' (%UPDATE-SUPPLIED-PAIRS for
   the supplied ones). `The value of value becomes the ·jvalue· property
   of C, including a map, an array, or a function item. The value of
   rename becomes its ·jkey· property' (%UPDATE-NEW-KEY)."
  (let ((value (%update-jvalue node sel above actions))
        (key (cl-xml-vocabularies/dom::jnode-key node)))
    (if (not (gethash node sel))
        (list (cons key value))
        (let* ((kind (%update-parent-kind node))
               (c (%update-detached-jnode value key)))
          (multiple-value-bind (replace replace-p) (%update-action actions "replace" c)
            (multiple-value-bind (new-value value-p) (%update-action actions "value" c)
              (multiple-value-bind (rename rename-p) (%update-action actions "rename" c)
                (let ((before (%update-action actions "before" c))
                      (after (%update-action actions "after" c)))
                  (append (%update-supplied-pairs before kind)
                          (if replace-p
                              (%update-supplied-pairs replace kind)
                              (list (cons (if rename-p (%update-new-key kind rename) key)
                                          (if value-p
                                              (if (cdr new-value) new-value (car new-value))
                                              value))))
                          (%update-supplied-pairs after kind))))))))))

(defun %update-new-key (kind items)
  "The jkey a rename action's ITEMS give a selected JNode whose parent is
   of KIND. FOUP0004 when `A node is renamed that is neither an element,
   an attribute, a processing instruction, nor a child of a Map JNode'
   (an Array or Sequence JNode's child: qt4tests fn-update-action-016,
   -017); a type error when the value is `not a single atomic item for a
   JNode' — XPTY0004, as the cases expect (fn-update-action-018, -045,
   -046; the draft's reference prints `[ERROR errorref TY0004 NOT
   FOUND]')."
  (unless (eq kind :map)
    (%update-refuse "FOUP0004" "a child of a~:[ ~(~a~)~;~*~] JNode cannot be renamed: only a child of a Map JNode can"
                    (null kind) kind))
  (let ((k (car items)))
    (unless (and items (null (cdr items))
                 (not (cl-xml-vocabularies/dom:gnode-p k))
                 (null (%update-container-kind k))
                 (not (xpath-function-item-p k)) (not (functionp k)))
      (coded-error "err:XPTY0004 — fn:update: the value of rename for a JNode must be a single atomic item, got ~s" items))
    k))

(defun %update-supplied-pairs (items kind)
  "The (KEY . VALUE) pairs the value ITEMS of a replace, before or after
   action supplies at the position of a selected JNode whose parent is of
   KIND (:map, :array or :sequence). `A value supplies nodes as follows: a
   document node or a root JNode supplies copies of its children, a map or
   an array the children of the root JNode that fn:jtree returns for it,
   and any other node a copy of itself.' FOUP0004 for an item that is
   neither a node, a map, nor an array, and when `a supplied node cannot
   appear at the position of the selected node. … For JNodes, the nodes
   supplied for a child of a Map JNode must be children of a Map JNode,
   and those supplied for a child of an Array JNode must be children of an
   Array JNode, and those supplied for a child of a Sequence JNode must not
   be children of a Map JNode. A JNode with no parent, such as the result
   of another call of this function, is accepted in either position; its
   ·jkey· is used where the position requires one.' So a map supplies its
   entries at a Map position only, an array its members at an Array or a
   Sequence position, and an XNode no JNode position. A JNode with a parent
   that is no child of it (the item axis's J: %UPDATE-PARENT-KIND is NIL)
   is no child of a Map JNode, so a Sequence position takes it (decision
   262) and a Map or an Array position refuses it (internal record of 2026-11-15)."
  (let ((out '()))
    (labels ((child-pair (j)
               (let ((jk (%update-parent-kind j)))
                 (cond ((null (cl-xml-vocabularies/dom:parent-node j))
                        (if (cl-xml-vocabularies/dom::jnode-key j)
                            (push (cons (cl-xml-vocabularies/dom::jnode-key j)
                                        (cl-xml-vocabularies/dom::jnode-value j))
                                  out)
                            ;; a root JNode supplies its children
                            (dolist (child (cl-xml-vocabularies/dom:child-nodes j))
                              (child-pair child))))
                       ((if (eq kind :sequence) (not (eq jk :map)) (eq jk kind))
                        (push (cons (cl-xml-vocabularies/dom::jnode-key j)
                                    (cl-xml-vocabularies/dom::jnode-value j))
                              out))
                       (t (%update-refuse "FOUP0004" "~:[a JNode that is not a child of its parent~;~:*a child of a ~(~a~) JNode~] cannot appear at the position of a child of a ~(~a~) JNode"
                                          jk kind))))))
      (dolist (j items)
        (let ((container (%update-container-kind j)))
          (cond ((cl-xml-vocabularies/dom:gnode-p j)
                 (if (eq (cl-xml-vocabularies/dom:node-type j) :jnode)
                     (child-pair j)
                     (%update-refuse "FOUP0004" "an XNode cannot appear at the position of a child of a ~(~a~) JNode" kind)))
                ((and (eq container :map) (eq kind :map))
                 (xm:do-map (k v j) (push (cons k v) out)))
                ((and (eq container :array) (member kind '(:array :sequence)))
                 (loop for m across j for i from 1 do (push (cons i m) out)))
                (container
                 (%update-refuse "FOUP0004" "a~:[n array~; map~] supplies children of a~:[n Array~; Map~] JNode, which cannot appear at the position of a child of a ~(~a~) JNode"
                                 (eq container :map) (eq container :map) kind))
                (t (%update-refuse "FOUP0004" "~s is neither a node, a map, nor an array" j)))))
      (nreverse out))))

(defun fn:|update| (value select &optional (actions nil actions-p))
  "fn:update($value as (node() | map(*) | array(*)), $select as fn($node as
   node()) as node()*, $actions as map(enum('value', 'rename', 'replace',
   'before', 'after'), item()*) := { 'replace': () }) as (node() | map(*) |
   array(*))  (spec:fn-40#func-update “fn:update”, the draft of 11 November
   2026; the file header says how)

   `The origin node is $value if it is a node, and the result of calling
   fn:jtree($value) otherwise. The selected nodes are the nodes returned by
   a single call of $select with the origin node as its argument. The
   origin node is processed, giving a node R. The origin node is never a
   selected node. If $value is a node, the result is R; otherwise it is the
   ·jvalue· property of R, a map or an array of the same kind.' A selected
   origin is FOUP0003 (%UPDATE-SELECTION): one or more steps reach none.
   $actions is read once, before the selection (%UPDATE-ACTIONS); absent,
   the default `{ 'replace': () }' deletes the selected nodes."
  (let* ((actions (%update-actions actions actions-p))
         (v (let ((items (%items-of value)))
              (unless (and items (null (cdr items)))
                (coded-error "err:XPTY0004 — fn:update: $value is (node() | map(*) | array(*)), got ~d items"
                       (length items)))
              (car items)))
         (node-p (cl-xml-vocabularies/dom:gnode-p v)))
    (unless (or node-p (%update-container-kind v))
      (coded-error "err:XPTY0004 — fn:update: $value is (node() | map(*) | array(*)), got ~s" v))
    (let* ((origin (if node-p v (fn:|jtree| v)))
           (kind (cl-xml-vocabularies/dom:node-type origin))
           (selected (%items-of (funcall (coerce-to-xpath-callback select 1) origin))))
      (multiple-value-bind (sel above) (%update-selection origin selected)
        (cond ((not node-p) (%update-jvalue origin sel above actions))
              ((eq kind :jnode)
               (%update-detached-jnode (%update-jvalue origin sel above actions)
                                       (cl-xml-vocabularies/dom::jnode-key origin)))
              (t
               (%update-detached
                (lambda () (%update-emit origin sel above actions
                                         (if (eq kind :attribute) :attribute :child)))
                :attribute (eq kind :attribute)
                :document (eq kind :document))))))))
