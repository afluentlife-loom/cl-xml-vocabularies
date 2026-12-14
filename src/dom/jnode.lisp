;;;; jnode.lisp — JNodes: XDM 4.0 trees of maps and arrays, as a
;;;; navigator backend that is NOT an XNode.
;;;;
;;;; spec:xdm-40#id-JNodes “JNodes”: "A JNode is a kind of item used to represent a
;;;; value within the context of a tree of maps and arrays. A root JNode
;;;; represents a map or array; a non-root JNode represents a member of an
;;;; array or an entry in a map." The design is docs/backlog/jnodes.xhtml
;;;; (design (B), David 2026-10-14: "yes to the JNode recommendations").
;;;;
;;;; THE SEAM IS GNODE-P. A JNode answers NIL to NODE-P — the 167 doors
;;;; that ask NODE-P go on treating what they admit as an XNode, and none
;;;; of them is re-judged. The doors XPath 4.0 widens from "node" to
;;;; "GNode" ask GNODE-P instead, and that is the ONLY way a JNode enters
;;;; one (test/xqueryx-tests.lisp, TEST-XQUERY-READER-J1B-GNODE-DOORS, goes
;;;; red if a second appears). Design (A) — a JNode that IS a node-p node — stays a
;;;; local change: a NODE-P method below answering T, and GNODE-P
;;;; collapsing into NODE-P.
;;;;
;;;; A NEW defstruct (2026-10-14), not a slot change to an existing one: no
;;;; warm image holds an old layout of it. internal record of 2026-11-11 (2026-11-11) removed
;;;; its POSITION slot — a slot change: an image that loaded the old layout
;;;; is restarted, never continued.
;;;;
;;;; WHAT IS HERE: the struct, its one root constructor (MAKE-JTREE, whose
;;;; only caller is fn:jtree), the j-children accessor, and the navigator
;;;; generics section 2.1 of docs/backlog/jnodes.xhtml lists that need nothing above
;;;; this layer — parent-node, child-nodes, node-type, node-order-key,
;;;; tree-creation-order. The other two of that table's seven,
;;;; string-value and typed-value-of, need fn:string's and fn:data's own
;;;; rules, so they are methods in the fn layer (src/fn/fn40.lisp).

(in-package #:cl-xml-vocabularies/dom)

(defstruct (jnode (:constructor %make-jnode (value parent key root tree order width))
                  (:copier nil)
                  (:predicate jnode-p))
  "One JNode (spec:xdm-40#id-JNodes “JNodes”: \"The properties of a JNode are
   as follows: ·jparent· … ·jvalue· … ·jkey·\"): VALUE is its jvalue (any
   sequence, held as the engine holds a sequence — NIL, one item, or a
   list); PARENT and KEY its jparent and jkey, both NIL at a root. No
   position: the 15 September draft's ·jposition· is gone, and a jvalue of
   two or more items is a Sequence JNode whose children carry the
   position as their jkey (%J-CHILDREN; internal record of 2026-11-11).
   ROOT names its tree and TREE is that tree's creation order, both
   fixed at the root's construction. ORDER and WIDTH place it in
   document order: the node's key and the extent its descendants'
   keys fall in (NODE-ORDER-KEY). CHILDREN is the j-children, :UNSET
   until first asked and then kept — the zipper spec:xdm-40#id-JNodes “JNodes”'s
   implementation note describes, and what makes EQ the identity it
   defines: one child per jkey of one jparent. ITEM is the one JNode the
   item axis selects from a node whose jvalue is a singleton, :UNSET
   until first asked and then kept the same way (J-ITEM-AXIS, internal record of 2026-11-12)."
  value parent key root
  (tree 0 :type fixnum)
  (order 0 :type rational)
  (width 1 :type rational)
  (children :unset)
  (item :unset))

(defmethod print-object ((j jnode) stream)
  ;; never the slots: PARENT and CHILDREN make every JNode circular
  (print-unreadable-object (j stream :type t :identity t)
    (if (jnode-parent j)
        (format stream "~S" (jnode-key j))
        (write-string "root" stream))))

(declaim (inline gnode-p))

(defun gnode-p (thing &optional xnode-asked)
  "Is THING a GNode — an XNode or a JNode (spec:xdm-40#generic-nodes “Generic Nodes (GNodes)” Generic Nodes)?

   THE SEAM of the JNode design (docs/backlog/jnodes.xhtml, section 2): a JNode
   answers NIL to NODE-P, and every door XPath 4.0 widens from \"node\" to
   \"GNode\" — atomization, the effective boolean value, fn:string,
   fn:data, adaptive serialization — asks this instead. NODE-P is asked
   first, so an XNode pays nothing but the call; only an item that is not
   an XNode pays the struct-type test. Under design (A) this collapses
   into NODE-P.

   XNODE-ASKED is for a door whose own NODE-P arm has just answered NIL
   for THING: NODE-P is not asked twice, and only the struct test runs.
   Measured 2026-10-14 (J1d): without it the arithmetic door asked the
   generic NODE-P a second time for every NUMBER operand, and the
   perf-ratchet's var-for / var-let-for / xslt-vars / xslt-params rows read
   ~10% over base on this machine. Under design (A) a JNode answers NODE-P,
   is taken by that arm, and never reaches the second ask.

   A door whose question is only \"is THING a JNode\" — XPath 4.0's \"If N
   is a JNode\", the selector interpretation (EVAL::%SELECTOR-ORIGIN-P) —
   passes T as well: the struct test is that question's answer under
   design (B) and (A) alike, and an XNode then pays no NODE-P dispatch
   (2026-10-15, J3c)."
  (if xnode-asked
      (jnode-p thing)
      (or (item-node-p thing) (jnode-p thing))))

(defun make-jtree (value &optional key)
  "A FRESH root JNode whose jvalue is VALUE (spec:fn-40#func-jtree “fn:jtree”: \"it
   returns a root JNode whose ·jvalue· property is $input, and whose
   ·jparent· and ·jkey· properties are absent\"). The draft allows
   two calls with equal input to return one JNode; this engine never
   reuses (David, 2026-10-14), so a root's identity is its construction
   and its tree's creation order is a new value of the counter every
   engine tree takes its order from.

   KEY is the jkey of xsl:copy's parentless copy of a keyed JNode
   (spec:xslt-40@2026-10-28#id-shallow-copy-jnode “Shallow Copy: JNodes”:
   `The jparent property of J1 is absent. The jkey property of J1 is the
   same as the jkey property of J0'; internal record of 2026-11-06), the one root that has
   one. fn:jtree passes none."
  (let ((root (%make-jnode value nil key nil
                           (incf *document-creation-counter*) 0 1)))
    (setf (jnode-root root) root)
    root))

(defun jnode-root-p (j)
  "Is the JNode J a root (no jparent)?"
  (null (jnode-parent j)))

(defun %jnode-array-p (item)
  "An XDM array, as the engine holds one (a vector that is not a string)."
  (and (vectorp item) (not (stringp item))))

(defun jtree-container-p (item)
  "Is ITEM a map or an array — an item that has j-children when it is a
   jvalue (%J-CHILDREN), and the item spec:fn-40#func-jtree “fn:jtree” says a path
   wraps implicitly: \"if the left-hand operand of the / operator is a map
   or array, then the supplied map or array is implicitly wrapped in a
   root JNode\". The test only: the wrapping, and the generation it is
   gated on, belong to the evaluator's door (EVAL::IMPLICIT-JTREE).
   Added 2026-10-15 (J3a)."
  (or (%jnode-array-p item) (cl-xml-vocabularies/xdm-map:xdm-map-p item)))

(defun %jvalue-items (value)
  "The items of the jvalue VALUE, as a list: the kind of a JNode is the
   count of these (spec:xdm-40#id-JNodes “JNodes”: \"JNodes can be
   classified as one of four kinds, based on the ·jvalue· property\").
   The engine holds a sequence as NIL, one item, a list — or a lazy range
   or sequence, which an array member or map entry such as `10 to 20'
   keeps as it was built. Until internal record of 2026-11-12 a range was read as ONE item, so
   that member was a Leaf: no children, where spec:xpath-40#id-selectors-for-JNodes
   “Selectors for JNodes” says of `[(), 1, 5, 10 to 20]' that \"the items
   within the sequence 10 to 20 can be obtained using the child axis\".
   An array is an item here, never its members (SEQ:MATERIALIZE would
   splat it)."
  (cond ((listp value) value)
        ((or (cl-xml-vocabularies/sequences:xpath-range-p value)
             (cl-xml-vocabularies/sequences:xpath-lazy-seq-p value))
         (cl-xml-vocabularies/sequences:materialize value))
        (t (list value))))

(defun %j-children (parent)
  "spec:xdm-40#id-JNodes “JNodes”'s dm:j-children of PARENT, built by its kind
   — the kind its jvalue gives (\"JNodes can be classified as one of four
   kinds, based on the ·jvalue· property\"):
     - a Sequence JNode (\"whose ·jvalue· is a sequence containing two or
       more items\"): \"one child JNode for each item J in the sequence
       (retaining order), with … ·jvalue·: J ·jkey·: the 1-based position of
       J within P\" — a map or array item is the child's own value, its
       members or entries one level further down;
     - an Array JNode: one child per member, jkey the 1-based index;
     - a Map JNode: one child per entry, jkey the key, in the map's entry
       order (spec:xpath-40#id-document-order “Document Order”: \"The children of
       a JNode that wraps a map follow the ordering of the entries in the
       map\");
     - a Leaf JNode: none.
   So no two children of one parent share a jkey, and EQ is the tracked
   identity (\"their ·jparent·s are identical and their ·jkey· properties
   are equal\"). Each child's ORDER/WIDTH is the next slice of PARENT's
   extent, so a preorder key needs no walk."
  (let* ((items (%jvalue-items (jnode-value parent)))
         (item (first items))
         (specs '()))
    (cond ((cdr items)
           (loop for j in items
                 for index from 1
                 do (push (list index j) specs)))
          ((%jnode-array-p item)
           (loop for member across item
                 for index from 1
                 do (push (list index member) specs)))
          ((cl-xml-vocabularies/xdm-map:xdm-map-p item)
           (cl-xml-vocabularies/xdm-map:do-map (key v item)
             (push (list key v) specs))))
    (let* ((n (length specs))
           (step (/ (jnode-width parent) (1+ n)))
           (k n))
      ;; SPECS is reversed: the last child takes the last slice
      (let ((children '()))
        (dolist (spec specs children)
          (destructuring-bind (key v) spec
            (push (%make-jnode v parent key (jnode-root parent) (jnode-tree parent)
                               (+ (jnode-order parent) (* step k)) step)
                  children)
            (decf k)))))))

(defmethod child-nodes ((j jnode))
  "spec:xpath-40#axes “Axes”: \"If the origin is a JNode, these are the
   JNodes returned by the j-children accessor\" — built on the first ask
   and kept, so every later route returns the same objects."
  (let ((c (jnode-children j)))
    (if (eq c :unset)
        (setf (jnode-children j) (%j-children j))
        c)))

(defun j-item-axis (origin)
  "The item axis from the JNode ORIGIN, spec:xpath-40#axes “Axes”: \"for an
   origin node G: If G is a Sequence JNode (that is, a JNode whose ·jvalue·
   is a sequence of two or more items) it selects the same JNodes as the
   child axis. If G is a Leaf JNode whose ·jvalue· is the empty sequence it
   returns the empty sequence. In all other cases (that is, when the
   ·jvalue· of G is a singleton) it selects a JNode J whose properties are
   as follows. ·jkey· = 1 ·jvalue· = jvalue(G) ·jparent· = G Note that G is
   the parent of J, but J is not a child of G.\"
   J is made on the first ask and kept in ORIGIN's ITEM slot, so every
   route returns the same object, as CHILD-NODES does for children. It
   takes the first half of the slice %J-CHILDREN leaves before ORIGIN's
   first child, so it follows ORIGIN in document order and precedes
   ORIGIN's children (it is not one of them); its own descendants fall in
   that half. An XNode origin is the caller's refusal (EVAL::TRAVERSE-AXIS:
   \"If the item axis is applied to an XNode, a type error [err:XPTY0004]
   is raised\")."
  (let ((items (%jvalue-items (jnode-value origin))))
    (cond ((null items) '())
          ((cdr items) (child-nodes origin))
          (t (when (eq (jnode-item origin) :unset)
               (let* ((n (length (child-nodes origin)))
                      (half (/ (jnode-width origin) (1+ n) 2)))
                 (setf (jnode-item origin)
                       (%make-jnode (first items) origin 1 (jnode-root origin)
                                    (jnode-tree origin)
                                    (+ (jnode-order origin) half) half))))
             (list (jnode-item origin))))))

(defmethod parent-node ((j jnode))
  "spec:xpath-40#axes “Axes”: \"If the origin is a JNode, this is the value
   of the jparent property of the origin\"."
  (jnode-parent j))

(defmethod node-type ((j jnode))
  "A fourth answer beside the XNode kinds. The axis functions ask only
   whether a kind is :attribute, :namespace or :document, so :JNODE
   leaves them correct (docs/backlog/jnodes.xhtml, section 2.1)."
  :jnode)

(defmethod node-order-key ((j jnode))
  "(values ROOT ORDER): the tree's root, and a rational that orders the
   JNodes of one tree in document order — spec:xdm-40#generic-nodes “Generic Nodes (GNodes)”: \"The root JNode
   precedes any other JNode\", siblings in j-children order. Each node
   owns the extent [ORDER, ORDER+WIDTH) and its children split the part
   above ORDER, so a parent precedes its descendants and a subtree
   precedes its following sibling, compared with < as the generic's
   callers do."
  (values (jnode-root j) (jnode-order j)))

(defmethod tree-creation-order ((j jnode))
  "The creation order of J's tree, fixed when its root was built
   (MAKE-JTREE): spec:xdm-40#generic-nodes “Generic Nodes (GNodes)”, \"If any GNode in a given GTree T1 precedes
   any node in a different tree T2, then all GNodes in T1 are before all
   GNodes in T2\"."
  (jnode-tree j))
