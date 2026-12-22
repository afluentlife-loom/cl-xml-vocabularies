;;;; context.lisp — XPath context functions: position, last, current,
;;;; data, string, name, local-name, document, key, generate-id, etc.
;;;;
;;;; The runtime struct and focus accessor macros (xpath-runtime,
;;;; focus-item, focus-present-p, with-xpath-context) live in
;;;; runtime.lisp, which the fn module loads first.

(in-package #:cl-xml-vocabularies/fn)

;;; ===================================================================
;;; 0-arg context functions
;;; ===================================================================

(defun fn:|position| ()
  "fn:position() => xs:integer. Raises err:XPDY0002 when the focus
   is absent (F&O 3.1 §15.1). ENSURE-FOCUS is the shared guard —
   its call is non-tail so the stack still shows fn:|position| for the
   error message."
  (ensure-focus)
  (xpath-runtime-context-position *xpath-runtime*))

(defun fn:|last| ()
  "fn:last() => xs:integer. Raises err:XPDY0002 when the focus is
   absent (F&O 3.1 §14.4.2), via the shared ENSURE-FOCUS guard."
  (ensure-focus)
  (let ((size (xpath-runtime-context-size *xpath-runtime*)))
    ;; A STREAMED sequence has no size until it ends: the streamed doors
    ;; (src/xslt/streamed.lisp) install -1, and XSLT 3.0 §19.8.9 makes
    ;; fn:last() free-ranging there, so the streamability analysis
    ;; refuses any stylesheet that could reach this. Reaching it is a
    ;; defect in the analysis or a door, named rather than -1 returned.
    (when (and (integerp size) (minusp size))
      (error "fn:last() asked of a streamed sequence whose size is not yet ~
              known — XSLT 3.0 §19.8.9 classifies it free-ranging, so the ~
              streamability analysis should have refused this stylesheet"))
    size))

(defun fn:|current| ()
  "fn:current() => item() — the XSLT current item. Pinned to the
   enclosing template/for-each focus even inside predicates, unlike
   `.` which tracks the predicate's own focus. Falls back to the
   focus item so bare-XPath callers don't error. If even that is
   absent — a stylesheet function's body, a global with no context
   item — it is err:XTDE1360 (XSLT 3.0 §20.4.1), not the empty
   sequence (error-1360a; found by the Rust tier's step 39).

   In an XPath or XQuery host (*FIXED-CURRENT-VALUE-P*), by OUR READING
   of the Editor's Draft of 15 September 2026, which the current drafts
   do not carry (EVAL::INITIAL-CURRENT-VALUE; internal record of 2026-10-31),
   spec:fn-40@2026-09-15#func-current (cites) “In XPath and XQuery, the current value is the context value with which evaluation of the expression or query was initiated”:
   the value the evaluation was initiated with, which the host put in
   the runtime — never the focus a path or predicate made — and
   err:XPDY0002 when it is absent (2026-10-15)."
  (or (xpath-runtime-xslt-current-node *xpath-runtime*)
      (and *fixed-current-value-p*
           (error "err:XPDY0002 — fn:current() is evaluated when the current value is absent"))
      (and (focus-present-p) (focus-item))
      (error "err:XTDE1360 — fn:current() is evaluated when the context ~
              item is absent")))

(defun fn:|current-group| ()
  "fn:current-group() => item()* — XSLT 3.0 §14.2.1
   @func-current-group. The items of the group the enclosing
   xsl:for-each-group is processing. XTDE1061 when the current group is
   ABSENT: outside xsl:for-each-group, or inside a function it called
   (a group is never empty, so NIL is absent). Until 2026-09-28 absence
   answered the empty sequence — XSLT 2.0's rule (for-each-group-055,
   -081b)."
  (or (xpath-runtime-current-group *xpath-runtime*)
      (error "err:XTDE1061 — fn:current-group is called when the current group is absent")))

(defconstant +empty-grouping-key+ :empty-grouping-key
  "The current grouping key when it is PRESENT and the empty sequence
   (a composite key of no values), as distinct from NIL, absent.")

(defun fn:|current-grouping-key| ()
  "fn:current-grouping-key() => xs:anyAtomicType* — XSLT 3.0 §14.2.2
   @func-current-grouping-key. The key of the current group under
   group-by / group-adjacent. XTDE1071 when the key is ABSENT: outside
   xsl:for-each-group, under group-starting-with / group-ending-with,
   or inside a function it called. An empty composite key is bound as
   +EMPTY-GROUPING-KEY+."
  (let ((k (xpath-runtime-current-grouping-key *xpath-runtime*)))
    (cond ((null k)
           (error "err:XTDE1071 — fn:current-grouping-key is called when the current grouping key is absent"))
          ((eq k +empty-grouping-key+) nil)
          (t k))))

(defstruct (merge-state (:constructor make-merge-state (names group key)))
  "The current merge (XSLT 3.0 §15.6) while an xsl:merge-action runs:
   NAMES, the merge sources' names in document order; GROUP, the current
   merge group as (name . items) pairs in that order; KEY, the current
   merge key (a list of atomic values). Held in the runtime's
   CURRENT-MERGE slot; NIL there means absent."
  names group key)

(defun fn:|current-merge-group| (&optional (source nil source-p))
  "fn:current-merge-group($source?) as item()* — XSLT 3.0 §15.6.1
   @func-current-merge-group. With no argument, every item of the
   current merge group, ordered by merge source (document order of the
   xsl:merge-source elements), then input sequence, then position; with
   $source, the items the merge source of that NAME contributed.
   XTDE3480 when the current merge group is absent (outside an
   xsl:merge-action, or inside a template or function it invoked);
   XTDE3490 when $source names no merge source of this xsl:merge."
  (let ((m (xpath-runtime-current-merge *xpath-runtime*)))
    (unless m
      (error "err:XTDE3480 — fn:current-merge-group is called when the current merge group is absent"))
    (if source-p
        (let* ((name (let ((s (if (consp source) (car source) source)))
                       (and s (princ-to-string (xt:unwrap s)))))
               (cell (and name (assoc name (merge-state-group m) :test #'string=))))
          (unless (and name (member name (merge-state-names m) :test #'string=))
            (error "err:XTDE3490 — fn:current-merge-group: ~s is not the name of a merge source of this xsl:merge"
                   name))
          (cdr cell))
        (loop for (nil . items) in (merge-state-group m) append items))))

(defun fn:|current-merge-key| ()
  "fn:current-merge-key() as xs:anyAtomicType* — XSLT 3.0 §15.6.2
   @func-current-merge-key: the composite merge key the current merge
   group shares (the first item's, untypedAtomic cast to xs:string).
   XTDE3510 when the current merge key is absent."
  (let ((m (xpath-runtime-current-merge *xpath-runtime*)))
    (unless m
      (error "err:XTDE3510 — fn:current-merge-key is called when the current merge key is absent"))
    (let ((k (merge-state-key m)))
      (if (and (consp k) (null (cdr k))) (car k) k))))

(defun %node-prefix (node)
  "The prefix of NODE's qualified name, or NIL when unprefixed."
  (let* ((q (cl-xml-vocabularies/dom:qualified-name node))
         (i (and (stringp q) (position #\: q))))
    (and i (subseq q 0 i))))

(defun %snapshot-open-ancestor (a)
  "Open the copy of ancestor element A on the current sink: its name,
   its in-scope namespace bindings, its attributes — and no children
   (XSLT 3.0 §18.4: \"copies of the attributes, namespaces ... of the
   corresponding ancestor\"). The bindings are A's as its tree has them,
   an undeclared default with them, which stops its own ancestor's: the
   copy has what A has and lacks what A lacks. The one A's name makes is
   left out by its prefix, given even when that is \"\" — no :SKIP-PREFIX
   reads as the default's, and until internal record of 2026-12-04 a prefixed ancestor lost
   its default namespace."
  (cl-xml-vocabularies/dom:sink-start-element
   (cl-xml-vocabularies/dom:namespace-uri a)
   (cl-xml-vocabularies/dom:local-name a)
   (%node-prefix a))
  (cl-xml-vocabularies/dom:sink-namespaces
   (cl-xml-vocabularies/dom:in-scope-namespace-bindings a)
   :skip-prefix (or (%node-prefix a) ""))
  (dolist (att (cl-xml-vocabularies/dom:axis-attribute a))
    (cl-xml-vocabularies/dom:sink-attribute
     (cl-xml-vocabularies/dom:namespace-uri att)
     (cl-xml-vocabularies/dom:local-name att)
     (%node-prefix att)
     (cl-xml-vocabularies/dom:string-value att))))

(defvar *snapshot-origins*
  (host:make-hash-table* :test 'eq :weakness :key)
  "Copy → origin, for every node a snapshot creates: the spine copies
   and the copied subtree, one-to-one. XSLT 3.0 §18.4 takes the snapshot \"with
   copy-accumulators set to yes\" and gives each ancestor copy \"copies
   of the ... accumulator values of the corresponding ancestor of N\";
   this processor keeps accumulator values on the ORIGINAL tree's
   nodes, so a copy answers accumulator-before/after by resolving to
   its origin (%ACCUMULATOR-VALUE). Weak on the copy, so a discarded
   snapshot takes its entries with it. Measured 2026-09-03: without
   it, XSLT30TS accumulator-067 — snapshot(b), then
   accumulator-before on the snapshot — answered 2, the value over the
   copy's own three-node tree, where the origin's is 3.")

(defun %snapshot-record-origins (copy origin)
  "Pair COPY with ORIGIN and their subtrees in lockstep — children in
   order, attributes by expanded name — into *SNAPSHOT-ORIGINS*."
  (setf (gethash copy *snapshot-origins*) origin)
  (when (member (cl-xml-vocabularies/dom:node-type copy) '(:element :document))
    (when (eq (cl-xml-vocabularies/dom:node-type copy) :element)
      (dolist (ca (cl-xml-vocabularies/dom:axis-attribute copy))
        (let ((oa (find-if (lambda (oa)
                             (and (equal (cl-xml-vocabularies/dom:local-name oa)
                                         (cl-xml-vocabularies/dom:local-name ca))
                                  (equal (or (cl-xml-vocabularies/dom:namespace-uri oa) "")
                                         (or (cl-xml-vocabularies/dom:namespace-uri ca) ""))))
                           (cl-xml-vocabularies/dom:axis-attribute origin))))
          (when oa (setf (gethash ca *snapshot-origins*) oa)))))
    (loop for cc in (cl-xml-vocabularies/dom:child-nodes copy)
          for oc in (cl-xml-vocabularies/dom:child-nodes origin)
          do (%snapshot-record-origins cc oc))))

(defun snapshot-origin (node)
  "The node NODE is a snapshot copy of, or NODE itself."
  (gethash node *snapshot-origins* node))

(defun %snapshot-copy-origin (node)
  "The deep copy of N itself on the current sink — \"as produced by the
   xsl:copy-of instruction with copy-namespaces set to yes\" — \"and
   validation set to preserve\": the copy keeps N's annotations whatever
   strip a caller has in force. Inherited until 2026-10-05, so a
   streamable xsl:merge-source's validated items (snapshots, XSLT 3.0 §15.4)
   arrived xs:untyped and failed schema-element(ITEM) (XSLT30TS
   merge-049/051)."
  (let ((cl-xml-vocabularies/dom::*copy-strips-annotations* nil)
        (cl-xml-vocabularies/dom:*construction-strips-annotations* nil))
    (cl-xml-vocabularies/dom:sink-copy node :copy-namespaces t)))

(defun %namespace-node-copy (node)
  "The copy of NODE when NODE is a namespace node — a NEW parentless
   namespace node of the same name and string value — else NIL. The one
   owner of that construction for xsl:copy-of, fn:copy-of and fn:snapshot:
   spec:xslt-30#copy-of (implements) “If the item is an attribute or
   namespace node, or a text node, a comment, or a processing instruction,
   the same rules apply as with xsl:copy”, and spec:xslt-30#shallow-copy
   (implements) “the xsl:copy instruction returns a new node that is a
   copy of the context node. The new node will have the same node kind,
   name, and string value as the context node.” Until internal record of 2026-12-08 (decision
   1746) xsl:copy-of into a sequence and fn:copy-of answered the original
   namespace node, its parent still its element."
  (when (eq (cl-xml-vocabularies/dom:node-type node) :namespace)
    (cl-xml-vocabularies/dom:make-namespace-node
     (or (cl-xml-vocabularies/dom:local-name node) "")
     (cl-xml-vocabularies/dom:string-value node)
     nil)))

(defun %free-namespace-snapshot (node)
  "The snapshot of NODE when NODE is a PARENTLESS namespace node — a
   free-standing namespace node of the same name and value, as
   xsl:namespace and XQuery's computed constructor make one; it has
   nowhere in a tree to be copied to — else NIL. The copy is
   %NAMESPACE-NODE-COPY's."
  (when (null (cl-xml-vocabularies/dom:parent-node node))
    (%namespace-node-copy node)))

(defun %snapshot-detach-unless-document (builder top)
  "Mark BUILDER's tree detached-top when TOP, the snapshotted node's
   topmost ancestor (or the node itself), is no DOCUMENT: \"for every
   ancestor of N, the copy also has a corresponding ancestor\", and no
   other, so the builder's root record is a container, not a parent —
   the flag MAKE-DETACHED-ATTRIBUTE sets. Until 2026-10-06 the copy of a
   parentless <e/> had a document parent its original lacked, so root()
   differed (XSLT30TS snapshot-0103/0103a, against the REC's own sample
   implementation)."
  (unless (eq (cl-xml-vocabularies/dom:node-type top) :document)
    (setf (cl-xml-vocabularies/dom:pd-detached-top-p
           (cl-xml-vocabularies/dom:pb-document builder))
          t)))

(defun %snapshot-node (node)
  "XSLT 3.0 §18.4 @definition-verbatim, the definition, verbatim:

     \"A snapshot of a node N is a deep copy of N, as produced by the
      xsl:copy-of instruction with copy-namespaces set to yes,
      copy-accumulators set to yes, and validation set to preserve,
      with the additional property that for every ancestor of N, the
      copy also has a corresponding ancestor whose name, node-kind,
      and base URI are the same as the corresponding ancestor of N,
      and that has copies of the attributes, namespaces and
      accumulator values of the corresponding ancestor of N. But the
      ancestor has a type annotation of xs:anyType, has the properties
      nilled, is-id, and is-idref set to false, and has no children
      other than the child that is a copy of N or one of its
      ancestors.\"

   Built on the navigator's sink protocol into a piece builder — the
   same substrate an XSLT temporary tree uses — from the root down:
   each element ancestor is opened with its attributes and its
   in-scope namespace bindings, then N is deep-copied, then the
   ancestors are closed. The copy of N is found by descending the new
   tree by node kind: the one element child per ancestor level, then
   the attribute of N's name or the one child. Accumulator values are
   not copied (this processor does not carry them on nodes).

   Until 2026-09-03 this function was the identity — the argument
   returned unchanged, with a docstring naming the lost identity of
   the copy as the one thing not reproduced. Measured cold, identity
   was the least of it: the ancestor copies had every sibling, so
   XSLT30TS sf-snapshot-0101c saw eight children where the REC's
   `no children other than' allows one, and 0102 could never equal the
   REC's own reference implementation."
  (let ((free (%free-namespace-snapshot node)))
    (when free (return-from %snapshot-node free)))
  (let* ((dom-node-type (cl-xml-vocabularies/dom:node-type node))
         (builder (cl-xml-vocabularies/dom:make-piece-builder))
         (ancestors (reverse (loop for a = (cl-xml-vocabularies/dom:parent-node node)
                                     then (cl-xml-vocabularies/dom:parent-node a)
                                   while a collect a)))
         (element-ancestors (remove-if-not
                             (lambda (a) (eq (cl-xml-vocabularies/dom:node-type a) :element))
                             ancestors)))
    (%snapshot-detach-unless-document builder (or (first ancestors) node))
    (let ((cl-xml-vocabularies/dom:*sink* builder))
      (dolist (a element-ancestors)
        (%snapshot-open-ancestor a))
      (%snapshot-copy-origin node)
      (dolist (a element-ancestors)
        (declare (ignore a))
        (cl-xml-vocabularies/dom:sink-end-element)))
    ;; the corresponding node in the new tree
    ;; The new tree's document is a copy of NODE's: it has NODE's
    ;; document's unparsed entities (XSLT30TS sf-unparsed-entity-03/04).
    (cl-xml-vocabularies/dom:carry-unparsed-entities
     node (cl-xml-vocabularies/dom:piece-builder-root builder))
    (let ((cursor (cl-xml-vocabularies/dom:piece-builder-root builder)))
      (dolist (a element-ancestors)
        (declare (ignore a))
        (setf cursor (find :element (cl-xml-vocabularies/dom:child-nodes cursor)
                           :key #'cl-xml-vocabularies/dom:node-type)))
      ;; the spine copies map to their origins, N's copy (with its
      ;; subtree) to N — XSLT 3.0 §18.4's @copy-accumulators-yes copy-accumulators=yes
      (loop for c = (cl-xml-vocabularies/dom:piece-builder-root builder)
              then (find :element (cl-xml-vocabularies/dom:child-nodes c)
                         :key #'cl-xml-vocabularies/dom:node-type)
            for o in (cons nil element-ancestors)
            when o do (setf (gethash c *snapshot-origins*) o))
      (let ((copy (case dom-node-type
                    (:document cursor)
                    (:attribute
                     (find-if (lambda (att)
                                (and (equal (cl-xml-vocabularies/dom:local-name att)
                                            (cl-xml-vocabularies/dom:local-name node))
                                     (equal (or (cl-xml-vocabularies/dom:namespace-uri att) "")
                                            (or (cl-xml-vocabularies/dom:namespace-uri node) ""))))
                              (cl-xml-vocabularies/dom:axis-attribute cursor)))
                    ;; A namespace node's copy is its parent copy's
                    ;; namespace node of the same prefix — never a child,
                    ;; which is where the arm below looked; snapshot() of
                    ;; one answered nothing (sf-snapshot-0101f).
                    (:namespace
                     (find (cl-xml-vocabularies/dom:local-name node)
                           (cl-xml-vocabularies/dom:axis-namespace cursor)
                           :key #'cl-xml-vocabularies/dom:local-name :test #'equal))
                    (t (let ((kids (cl-xml-vocabularies/dom:child-nodes cursor)))
                         (or (find dom-node-type kids :key #'cl-xml-vocabularies/dom:node-type)
                             (first kids)))))))
        (when copy (%snapshot-record-origins copy node))
        copy))))

(defun %snapshot-node-without-accumulators (node)
  "The snapshot a capturing accumulator rule sees: spec:xslt-40#capturing-accumulators “Capturing Accumulators”, `The
   snapshot copy is made following the rules of the snapshot function, with
   one exception: no accumulator values are copied into the snapshot tree'.
   %SNAPSHOT-NODE's copies are paired with their origins in a table of
   their own, which nothing reads, so in *SNAPSHOT-ORIGINS* they have no
   origin and carry no accumulator values. X47c."
  (let ((*snapshot-origins* (make-hash-table :test 'eq)))
    (%snapshot-node node)))

(defun fn:|snapshot| (&optional (arg nil arg-p))
  "fn:snapshot($input as item()*) => item()*  (XSLT 3.0 §18.4)

   \"snapshot($input) is equivalent to $input ! internal:snapshot-item(.)\";
   the zero-argument form takes the context item. An atomic value or
   function item \"returns that item unchanged\"; a node returns
   %SNAPSHOT-NODE, a new tree holding the deep copy of the node under
   copies of its ancestors that have no other children."
  (flet ((snap (item)
           (if (cl-xml-vocabularies/dom:node-p item)
               (%snapshot-node item)
               item)))
    (cond
      ((not arg-p) (let ((item (and (focus-present-p) (focus-item))))
                     (if item (list (snap item)) nil)))
      ((null arg) nil)
      ((listp arg) (mapcar #'snap arg))
      (t (snap arg)))))

(defun %copy-of-node (node)
  "XSLT 3.0 §18.3's internal:copy-item for a node: \"a deep copy ... as
   produced by the xsl:copy-of instruction with copy-namespaces set to
   yes, copy-accumulators set to yes\". Built like a snapshot's origin
   step but with no ancestor spine: the piece builder's document IS the
   copy of a document node, and its one child the copy of anything
   else. The copy → origin pairing (*SNAPSHOT-ORIGINS*) is what makes
   copy-accumulators=yes true here — the accumulator door resolves the
   copy to its origin."
  ;; A namespace node is never a builder's child, so the copy below would
  ;; answer the original; XSLT 3.0 §18.3 refuses that (internal record of 2026-12-08, decision
  ;; 1746). Its copy is %NAMESPACE-NODE-COPY's, paired with its origin.
  (let ((copy (%namespace-node-copy node)))
    (when copy
      (%snapshot-record-origins copy node)
      (return-from %copy-of-node copy)))
  (let ((builder (cl-xml-vocabularies/dom:make-piece-builder)))
    (let ((cl-xml-vocabularies/dom:*sink* builder))
      (cl-xml-vocabularies/dom:sink-copy node :copy-namespaces t))
    ;; A ZERO-LENGTH text node gets a record too. The copy above is content,
    ;; whose rule drops an empty text node, so the builder held nothing and
    ;; (OR COPY NODE) below answered the source itself — where XSLT 3.0
    ;; §18.3 fn:copy-of says `Returning the original node, however, is not
    ;; allowed, except as an optimization when the processor can determine
    ;; that this is equivalent' (an `is' comparison tells them apart).
    ;; PB-APPEND-TEXT-NODE is the sequence's rule: an empty xsl:text is `a
    ;; text node whose string value is the zero-length string' (XSLT 3.0
    ;; §11.4.2). internal record of 2026-12-06 (decision of 2026-12-06; internal record of 2026-12-05's F2).
    (when (and (eq (cl-xml-vocabularies/dom:node-type node) :text)
               (zerop (length (cl-xml-vocabularies/dom:string-value node))))
      (cl-xml-vocabularies/dom:pb-append-text-node builder ""))
    ;; The copy of anything but a document node is PARENTLESS: "a deep
    ;; copy", with no document above it (XSLT 3.0 §18.3; SaxonJ-HE 13.0:
    ;; `count(copy-of(//e[1])/..)' is 0). The builder's document is marked
    ;; detached-top, as the sequence sink and MAKE-DETACHED-ATTRIBUTE mark
    ;; theirs; until 2026-09-25 each copy's parent was that document
    ;; (found by the Rust tier's step 39, p41 cpy06).
    (unless (eq (cl-xml-vocabularies/dom:node-type node) :document)
      (setf (cl-xml-vocabularies/dom:pd-detached-top-p
             (cl-xml-vocabularies/dom:pb-document builder))
            t))
    (let* ((root (cl-xml-vocabularies/dom:piece-builder-root builder))
           (copy (case (cl-xml-vocabularies/dom:node-type node)
                   (:document root)
                   (:attribute (first (cl-xml-vocabularies/dom:axis-attribute root)))
                   (t (first (cl-xml-vocabularies/dom:child-nodes root))))))
      (when copy (%snapshot-record-origins copy node))
      (or copy node))))

(defun namespace-sensitive-node-p (node)
  "Does NODE have namespace-sensitive content — XSLT 3.0 §11.9.1: \"A
   node has namespace-sensitive content if its typed value contains an
   item of type xs:QName or xs:NOTATION or a type derived therefrom\"?
   Only an element or attribute can; an untyped one atomizes to
   xs:untypedAtomic and cannot."
  (and (member (cl-xml-vocabularies/dom:node-type node) '(:element :attribute))
       (some (lambda (v)
               (or (typep (xt:unwrap v) 'xpath-qname)
                   (and (xt:typed-value-p v)
                        (ignore-errors (xt:xpath-subtype-p (xt:tv-type v) :notation)))))
             (let ((a (ignore-errors (fn:|data| node))))
               (if (listp a) a (list a))))))

(defun refuse-namespace-sensitive-copy (node copy-namespaces-p
                                        &key (code "XTTE0950")
                                             (rule "with validation=\"preserve\"")
                                             (no-copy-namespaces "under copy-namespaces=\"no\""))
  "XTTE0950 for a validation=\"preserve\" copy of NODE that would lose the
   namespace context its typed value depends on — XSLT 3.0 §11.9.1: \"It
   is a type error to use the xsl:copy or xsl:copy-of instruction to copy
   a node that has namespace-sensitive content if the copy-namespaces
   attribute has the value no and its explicit or implicit validation
   attribute has the value preserve. It is also a type error if either of
   these instructions (with validation=\\\"preserve\\\") is used to copy an
   attribute having namespace-sensitive content, unless the parent
   element is also copied.\" An attribute selected on its own is copied
   without its parent; under copy-namespaces=\"no\" the element, its
   attributes and its descendants are the nodes copied. ONE judgment for
   both doors: xsl:copy-of's preserve path (EXEC-COPY-OF) and fn:copy-of,
   whose REC definition is an xsl:copy-of with validation=\"preserve\"
   (XSLT30TS error-0950a/b, copy-of-009; 2026-10-05).

   XQuery's door too since 2026-10-09 (R2), with CODE XQTY0086, RULE the
   construction mode and NO-COPY-NAMESPACES the no-preserve mode: XQuery
   3.1 §3.9.1.3 Content states the same two cases — `An element node is
   copied, and the typed value of the element node or one of its
   attributes is namespace-sensitive, and construction mode is preserve,
   and copy-namespaces mode is no-preserve. An attribute node is copied but
   its parent element node is not copied, and the typed value of the
   copied attribute node is namespace-sensitive, and construction mode is
   preserve.' (XQ::PE-ADD-CONTENT)."
  (flet ((refuse (n why)
           (error "~a — a namespace-sensitive ~(~a~) ~a cannot be copied ~a ~a"
                  code (cl-xml-vocabularies/dom:node-type n)
                  (cl-xml-vocabularies/dom:local-name n) rule why)))
    (case (cl-xml-vocabularies/dom:node-type node)
      (:attribute
       (when (namespace-sensitive-node-p node)
         (refuse node "without its parent element")))
      (:element
       (unless copy-namespaces-p
         (labels ((walk (e)
                    (when (namespace-sensitive-node-p e)
                      (refuse e no-copy-namespaces))
                    (dolist (a (cl-xml-vocabularies/dom:attributes e))
                      (when (namespace-sensitive-node-p a)
                        (refuse a no-copy-namespaces)))
                    (dolist (c (cl-xml-vocabularies/dom:child-nodes e))
                      (when (eq (cl-xml-vocabularies/dom:node-type c) :element) (walk c)))))
           (walk node)))))))

(defun fn:|copy-of| (&optional (arg nil arg-p))
  "fn:copy-of($input as item()*) => item()*  (XSLT 3.0 §18.3)

   \"copy-of($input) is equivalent to $input ! internal:copy-item(.)\";
   the zero-argument form copies the context item. An atomic value or
   function item is returned unchanged; a node is %COPY-OF-NODE."
  (flet ((copy (item)
           (cond ((cl-xml-vocabularies/dom:node-p item)
                  ;; internal:copy-item is xsl:copy-of with
                  ;; validation="preserve", copy-namespaces="yes": XTTE0950
                  ;; for a namespace-sensitive attribute copied alone
                  (refuse-namespace-sensitive-copy item t)
                  (%copy-of-node item))
                 (t item))))
    (cond
      ;; The zero-argument form reads the context item, so an absent
      ;; focus is err:XPDY0002 (copy-of-012; found by the Rust tier's
      ;; step 39), via the shared ENSURE-FOCUS guard.
      ((not arg-p) (ensure-focus)
                   (list (copy (focus-item))))
      ((null arg) nil)
      ((listp arg) (mapcar #'copy arg))
      (t (copy arg)))))

(defvar *accumulator-hook* nil
  "Bound by the XSLT transform to (lambda (name phase node) value).
   The accumulator machinery is XSLT's (XSLT 3.0 §18.2) and lives beside the
   stylesheet; these functions are only its XPath door — the same
   arrangement current-group uses via the runtime struct.")

(defun %accumulator-value (name phase)
  ;; an xs:QName by its expanded name (%XSLT-NAME-ARGUMENT, PR 925)
  (setf name (%xslt-name-argument name (if (eq phase :before)
                                           "fn:accumulator-before"
                                           "fn:accumulator-after")))
  (unless *accumulator-hook*
    (error "XTDE3350 — ~a('~a'): no accumulator context (not in an ~
            XSLT transformation)"
           (if (eq phase :before) "accumulator-before" "accumulator-after")
           name))
  ;; XTDE3350, verbatim: "It is a dynamic error to call the
  ;; accumulator-before or accumulator-after function when there is
  ;; no context item." — the door's own code, not the general
  ;; XPDY0002 the focus accessor would raise.
  (unless (focus-present-p)
    (error "XTDE3350 — ~a('~a'): there is no context item"
           (if (eq phase :before) "accumulator-before" "accumulator-after")
           name))
  (let ((item (focus-item-required)))
    ;; XTTE3360: a type error to call either function when the
    ;; context item is not a node, or is an attribute/namespace node.
    ;; Unguarded, a non-node context item (error-3360a's `1 to 10`
    ;; loop is the corpus case) reached *ACCUMULATOR-HOOK*'s node-keyed
    ;; lookup and surfaced as a raw CLOS "no applicable method"
    ;; instead — found via error-3360a/b.
    (unless (and (cl-xml-vocabularies/dom:node-p item)
                 (not (member (cl-xml-vocabularies/dom:node-type item)
                              '(:attribute :namespace))))
      (error "XTTE3360 — ~a('~a'): the context item is not a node ~
              (or is an attribute/namespace node)"
             (if (eq phase :before) "accumulator-before" "accumulator-after")
             name))
    ;; a snapshot copy answers with its origin's values (XSLT 3.0 §18.4,
    ;; copy-accumulators=yes) — see *SNAPSHOT-ORIGINS*
    (funcall *accumulator-hook* name phase (snapshot-origin item))))

(defun fn:|accumulator-before| (name)
  "fn:accumulator-before($name as xs:string) => item()* — the
   accumulator's value at the context node, start-phase rule applied."
  (%accumulator-value name :before))

(defun fn:|accumulator-after| (name)
  "fn:accumulator-after($name as xs:string) => item()* — the value
   after the context node's subtree, end-phase rule applied."
  (%accumulator-value name :after))

(defun fn:|regex-group| (n)
  "fn:regex-group($group-number as xs:integer) => xs:string
   Within an xsl:matching-substring body, returns the substring
   captured by the N-th group (0 = whole match). Outside
   xsl:analyze-string, returns the empty string."
  (let* ((rt *xpath-runtime*)
         (input (xpath-runtime-regex-input rt))
         (m (xpath-runtime-regex-match rt)))
    (cond
      ((or (null input) (null m)) "")
      ;; "The number is negative" is one of XSLT 3.0 §17.2's reasons for
      ;; the zero-length string; it reached AREF and failed there.
      ((minusp n) "")
      ((zerop n)
       (subseq input
               (heddle:match-result-start m)
               (heddle:match-result-end m)))
      (t (let ((groups (heddle:match-result-groups m)))
           (cond
             ((>= n (length groups)) "")
             (t (let ((g (aref groups n)))
                  (cond
                    ((and g (car g) (cdr g))
                     (subseq input (car g) (cdr g)))
                    (t ""))))))))))

;;; ===================================================================
;;; Identity / id generation (M7 stubs, conformant for most uses)
;;; ===================================================================

(defvar *generate-id-documents* nil
  "fn:generate-id's registry: an EQ table from a NODE to the integer
   that numbers it within one execution, with the counter itself under
   the key :COUNT.

   Bound by the two entry points that define an execution —
   EVAL-IR-WITH-ENVIRONMENT and XSLT's CALL-WITH-TRANSFORM-SCOPE — the
   same extent NAV:*DOCUMENT-ORDER-INDEX* and FN::*DOCUMENTS-BY-URI*
   have, and for the same reason: F&O requires one id per node per
   EXECUTION, and an execution is what those two establish. The XPath
   binding is `(or existing (fresh))' so a transform's expressions all
   share the transform's registry; if each expression made its own, a
   node reachable from two expressions that numbered their documents in
   a different order would get two ids.")

(defun %generate-id-number (node)
  "NODE's number within this execution, assigned on first sight.

   ONE counter for every node, whatever tree it is in, so two distinct
   nodes can never share a number — the property F&O §14.5.4 states as
   `fn:generate-id($N) eq fn:generate-id($M)' exactly when the two are
   the same node.

   The first cut numbered the node's TREE and then took its
   DOCUMENT-ORDER POSITION, which reads better (`id1n7') and COLLIDES:
   a node the order index cannot reach has no position, the fallback was
   0, and every such node in one tree got the same id. XSLT30TS
   si-coco-014 caught it within the hour — it keys an xsl:map by
   generate-id and got XTDE3365, two entries with one key. An id that is
   pretty and wrong is worse than the address-derived one it replaced.

   A fresh table when no execution scope bound one (a direct call, not
   one through EVALUATE-XPATH): same node, same id still holds for that
   call, which is all a caller with no execution can ask for. FRESH FOR
   THAT CALL, and never stored: until 2026-10-11 it was SETF'd into
   *GENERATE-ID-DOCUMENTS*, the global value, where it outlived the call
   and became every later execution's registry — the entry points bind
   `(or existing fresh)', and found it existing.

   The table RETAINS every node it has answered for, for the extent of
   the execution. The addresses it replaced retained nothing; this is
   the cost of an id that does not move."
  (let ((table (or *generate-id-documents* (make-hash-table :test 'eq))))
    (or (gethash node table)
        (setf (gethash node table) (incf (gethash :count table 0))))))

(defun fn:|generate-id| (&optional (node nil node-p))
  "fn:generate-id($arg as node()?) => xs:string

   `id<n>': the node's number within this execution, assigned in the
   order the ids are ASKED FOR. An NCName, as the return type requires.
   See %GENERATE-ID-NUMBER for why this is not the document-order
   position, which collides.

   DERIVED FROM THE DATA, not from the address. It was
   `(format nil \"id~X\" (sxhash n))', which satisfies what F&O asks —
   ids distinct per node and stable within an execution — and is
   nondeterministic ACROSS executions, which F&O permits and this
   project cannot afford: the Swift survey's export records the
   engine's output per case, so four of its cases changed on every
   emit and no two exports could be diffed without allowing for them
   (measured 2026-09-13, backlog_export_nondeterminism). Stability
   across executions is not conformance, it is reproducibility of the
   artefacts built from this engine.

   Assignment ORDER is deterministic for the same input and the same
   stylesheet, which is what reproducibility needs; the ids carry no
   claim about document order, and nothing in §14.5.4 asks them to.

   AN EXPLICIT EMPTY SEQUENCE is a zero-length string, and is not the
   same request as NO argument: `generate-id(())' is \"\" while
   `generate-id()' is the id of the context item. The NODE-P idiom
   (FN:|SNAPSHOT| and FN:|COPY-OF| next door use it) is what tells the
   two apart; without it `generate-id(())' answered for the focus."
  (let ((n (cond
             (node node)
             (node-p nil)
             ((focus-present-p) (focus-item))
             (t nil))))
    (cond
      ((null n) "")
      ;; a JNode after the XNode (J5, 2026-10-15): spec:fn-40#func-generate-id “fn:generate-id”, `a
      ;; string that uniquely identifies a given GNode' — `if and only if
      ;; ($M is $N)', and a JNode's identity is EQ (src/dom/jnode.lisp)
      ((cl-xml-vocabularies/dom:gnode-p n)
       (format nil "id~d" (%generate-id-number n)))
      (t ""))))

(defparameter +xml-namespace-uri+
  "http://www.w3.org/XML/1998/namespace"
  "The xml: namespace URI per the XML 1.0 Namespaces spec.
   Used to identify xml:lang and xml:space attributes.")

(defun %inherited-xml-attribute (node local)
  "The value of the xml:LOCAL attribute in effect at NODE — on NODE itself,
   or failing that on the nearest ancestor that has one — or NIL. XML 1.0
   §2.12 (xml:lang) and XML 1.0 §2.10 (xml:space) both inherit this way, `unless
   overridden with another instance of' the attribute. Split out of
   %EFFECTIVE-XML-LANG 2026-10-12 (afl-fl C4) so xml:space asks the same
   walk (%XML-SPACE-PRESERVED-P)."
  (loop for n = node then (cl-xml-vocabularies/dom:parent-node n)
        while n
        for attrs = (cl-xml-vocabularies/dom:attributes n)
        for found = (find-if
                     (lambda (a)
                       (and (equal (cl-xml-vocabularies/dom:local-name a) local)
                            (equal (cl-xml-vocabularies/dom:namespace-uri a)
                                   +xml-namespace-uri+)))
                     attrs)
        when found return (cl-xml-vocabularies/dom:string-value found)))

(defun %effective-xml-lang (node)
  "Return the xml:lang value in effect at NODE per XML 1.0 §2.12 —
   the value of an xml:lang attribute on NODE itself, or, failing
   that, the value on the nearest ancestor that has one. Returns
   NIL when no ancestor declares xml:lang."
  (%inherited-xml-attribute node "lang"))

(defun %lang-caseless-equal (a b)
  "Are A and B equal by F&O 3.1 §13.4 fn:lang's comparison, `a caseless
   default match as specified in section 3.13 of [The Unicode Standard]':
   their full case foldings (CaseFolding.txt, statuses C and F, at the owned
   Unicode version: TEXT:OWNED-CASEFOLD) are equal. So xml:lang \"ß\" matches
   \"ss\", σ matches ς and U+212A KELVIN SIGN matches k, and \"İ\" (folding to
   i + U+0307) does not match \"i\". Until internal record of 2026-12-12 this compared
   CHAR-DOWNCASE character by character, lengths equal (%ASCII-STRING-EQUAL),
   which said no to all of the first three; on ASCII, where folding is
   lowercasing, the two agree."
  (and a b (string= (text:owned-casefold a) (text:owned-casefold b))))

(defun %lang-hyphen-prefix-p (lang test)
  "Is TEST equal, by %LANG-CASELESS-EQUAL, to a prefix of LANG that ends
   immediately before a hyphen? F&O 3.1 §13.4 fn:lang: true when `$testlang
   is equal to some substring of the string-value of the relevant xml:lang
   attribute that starts at the start of the string-value and ends
   immediately before a hyphen'. SOME such substring: for
   xml:lang=\"de-DE-1996\" both `de' and `de-DE' match. Until 2026-10-08
   only the prefix before the FIRST hyphen was compared, so
   lang(\"de-DE\") over \"de-DE-1996\" was false (QT3 fn-lang-24, -25). Each
   prefix is cut at its hyphen BEFORE it is folded: a folding can change the
   length (ß is ss), so TEST's length does not say where to cut (internal record of 2026-12-12;
   xml:lang=\"ss-AT\" matches lang(\"ß\"))."
  (loop for hyphen = (position #\- lang) then (position #\- lang :start (1+ hyphen))
        while hyphen
        thereis (%lang-caseless-equal (subseq lang 0 hyphen) test)))

(defun fn:|lang| (testlang &optional (node (focus-item-required)))
  "fn:lang($testlang as xs:string?, $node as node()?) => xs:boolean

   F&O 3.1 §13.4. Returns true iff the language of NODE — as defined by
   the xml:lang attribute on NODE or its nearest ancestor — matches
   TESTLANG either exactly or as a prefix terminated by `-` (per
   the XML 1.0 §2.12 matching rule). Comparison is the caseless default
   match, full case folding (%LANG-CASELESS-EQUAL; internal record of 2026-12-12).

   The 1-arg form uses the context node. Returns false when:
   - NODE has no xml:lang in its ancestor chain,
   - TESTLANG is the empty sequence (treated as zero-length string,
     which can never match a non-empty xml:lang value),
   - NODE is the empty sequence."
  (let* ((n (%node-arg node))
         (xml-lang (and n (cl-xml-vocabularies/dom:node-p n)
                        (%effective-xml-lang n)))
         (test (cond ((null testlang) "")
                     ((stringp testlang) testlang)
                     (t (princ-to-string testlang)))))
    (cond
      ((null xml-lang) (xt:xpath-bool nil))
      ((or (%lang-caseless-equal xml-lang test)
           (%lang-hyphen-prefix-p xml-lang test))
       (xt:xpath-bool t))
      (t (xt:xpath-bool nil)))))

(defun %tokenize-whitespace (s)
  "Split S on XML whitespace (space, tab, CR, LF). Returns a list of
   non-empty tokens. Used by fn:id and fn:idref to fan a multi-token
   IDREFS-style argument into individual lookups."
  (let ((tokens nil)
        (start nil)
        (n (length s)))
    (loop for i from 0 below n
          for c = (char s i)
          do (cond
               ((member c '(#\Space #\Tab #\Newline #\Return) :test #'char=)
                (when start
                  (push (subseq s start i) tokens)
                  (setf start nil)))
               (t (unless start (setf start i)))))
    (when start (push (subseq s start) tokens))
    (nreverse tokens)))

(defvar *attribute-id-kind-fn* nil
  "Function (ATTRIBUTE-NODE) -> :ID, :IDREF, or NIL — does this
   attribute's SCHEMA type annotation say xs:ID or xs:IDREF(S) (by
   derivation, not just literal identity)? Set by the EVAL layer
   (schema-aware arc 8): this file has no access to the XSD type
   registry or *IN-SCOPE-SCHEMA-VOCABULARIES*, same reason DOM's
   *ANNOTATION-VALUE-PARSER* is a hook rather than a direct call.

   NIL means no schema-aware evaluator has loaded yet: fn:id/fn:idref
   then see only xml:id and the host-language rule, exactly as before
   this hook existed — permissive, not a regression for callers that
   never validate anything.")

(defun %schema-id-attribute-values (element)
  "Every attribute of ELEMENT whose schema type annotation is xs:ID
   (or derives from it), as a list of string values — the source
   %ELEMENT-ID-VALUES adds to xml:id/host-language. Each as its typed
   value, which fn:id compares (F&O 3.1 §14.5.1): xs:ID collapses white
   space. Until internal record of 2026-12-04 it was the string, so an xs:ID attribute
   ` a ' was not the ID a, as %ELEMENT-IS-ID-VALUE has it of an element."
  (when *attribute-id-kind-fn*
    (loop for attr in (cl-xml-vocabularies/dom:attributes element)
          when (eq (funcall *attribute-id-kind-fn* attr) :id)
            collect (fn:|normalize-space| (cl-xml-vocabularies/dom:string-value attr)))))

(defparameter *host-language-id-rule*
  '(("http://www.w3.org/1999/xhtml" . "id"))
  "Alist of (element-namespace-URI . id-attribute-local-name) used by
   fn:id when DTD/schema type info is unavailable. An element in a
   listed namespace contributes its named attribute as an ID source.
   xml:id is honoured independently — always — per the XML 1.1 ID Rec.")

(defun %host-language-id-value (element)
  "If ELEMENT's namespace is registered in *host-language-id-rule*,
   return the value of its host-language ID attribute (e.g. @id for
   XHTML elements), else NIL. Only attributes in no namespace or the
   element's own namespace are considered, matching XHTML practice."
  (let* ((ns (cl-xml-vocabularies/dom:namespace-uri element))
         (rule (cdr (assoc ns *host-language-id-rule* :test #'equal))))
    (when rule
      (loop for attr in (cl-xml-vocabularies/dom:attributes element)
            for a-ns = (or (cl-xml-vocabularies/dom:namespace-uri attr) "")
            when (and (equal (cl-xml-vocabularies/dom:local-name attr) rule)
                      (or (equal a-ns "") (equal a-ns ns)))
              return (cl-xml-vocabularies/dom:string-value attr)))))

(defun %xml-id-value (element)
  "Return the value of the xml:id attribute on ELEMENT, or NIL.
   xml:id (the XML 1.1 ID Recommendation, applicable to 1.0 too) is
   the spec-blessed ID source available without DTD or schema
   support. Companion: %HOST-LANGUAGE-ID-VALUE.

   The value as an ID — whitespace-NORMALIZED, as the xml:id
   Recommendation has its processor do before the attribute is an ID
   (its value is then an xs:ID): `xml:id=\"id3 \"' is the ID id3, which
   id(' id3') finds (XSLT30TS key-076, 2026-10-05). The ATTRIBUTE is
   still copied verbatim (spec-rules :xslt30-xml-id-normalization);
   only the ID it declares is normalized."
  (loop for attr in (cl-xml-vocabularies/dom:attributes element)
        when (and (equal (cl-xml-vocabularies/dom:local-name attr) "id")
                  (equal (cl-xml-vocabularies/dom:namespace-uri attr)
                         +xml-namespace-uri+))
          return (fn:|normalize-space| (cl-xml-vocabularies/dom:string-value attr))))

(defun %element-id-values (element)
  "Return the list of all ID values ELEMENT contributes: xml:id (when
   present), the host-language ID if the element's namespace has a
   registered rule, plus any SCHEMA-typed xs:ID attribute (schema-
   aware arc 8, 2026-09) — the source fn:id had no awareness of
   before this: only xml:id and the hard-coded XHTML rule, per this
   function's own prior docstring (\"Without DTD or schema
   awareness...\"). Order: xml:id first, then host-language, then
   schema-typed."
  (let ((acc nil))
    (let ((xid (%xml-id-value element))) (when xid (push xid acc)))
    (let ((hid (%host-language-id-value element))) (when hid (push hid acc)))
    (dolist (sid (%schema-id-attribute-values element)) (push sid acc))
    (nreverse acc)))

;;; %document-root-of removed 2026-06-12 — provenance is the model-
;;; owned cl-xml-vocabularies/dom:root (navigator.lisp).

(defun %collect-elements (root)
  "Return a list of all element descendants of ROOT, in document
   order, including ROOT itself if it is an element."
  (let ((acc nil))
    (labels ((walk (n)
               (when (and n (eq (cl-xml-vocabularies/dom:node-type n) :element))
                 (push n acc))
               (dolist (c (cl-xml-vocabularies/dom:child-nodes n))
                 (walk c))))
      (walk root))
    (nreverse acc)))

(defun %xml-id-attribute-p (node)
  "Is NODE an attribute named xml:id? Such an attribute is an ID by its
   name, whatever made it — a parse, a constructor, a copy, a rename:
   spec:xdm-31#const-infoset-attribute (implements) “The is-id property
   is always true for attributes named xml:id.” The is-id judgment
   (%NODE-ID-KIND, the evaluator's *ATTRIBUTE-ID-KIND-FN*) asks it before
   any mark or annotation, so the property is true from the parse on and
   no observation writes it (internal record of 2026-11-22, decision of 2026-11-22: until then it was
   false wherever no schema or DTD had marked it, while fn:id found the
   element by the name, %XML-ID-VALUE)."
  (and (eq (cl-xml-vocabularies/dom:node-type node) :attribute)
       (equal (cl-xml-vocabularies/dom:local-name node) "id")
       (equal (cl-xml-vocabularies/dom:namespace-uri node) +xml-namespace-uri+)))

(defun %node-id-kind (node)
  "NODE's ID kind, an element's or an attribute's: :ID when its is-id
   property is true (XDM 3.1 §5.5), :IDREF when its is-idrefs property is
   (XDM 3.1 §5.6), NIL otherwise. Asked of the evaluator's *ATTRIBUTE-ID-KIND-FN*,
   which answers for any annotated node — the mark a strip leaves
   (NODE-ID-KIND), the annotation, a list or union type's typed value;
   without the evaluator, the mark and the annotation. The one reading of
   the two properties: %ELEMENT-IS-ID-VALUE asks it, and so does
   fn:deep-equal's id-property and idrefs-property, which until 2026-10-08
   were read and not applied (internal record of 2026-10-26 S4, QT4 deep-equal-40-id-property-001).
   An attribute named xml:id is :ID first, with or without the evaluator
   (%XML-ID-ATTRIBUTE-P, internal record of 2026-11-22)."
  (cond ((%xml-id-attribute-p node) :id)
        (*attribute-id-kind-fn* (funcall *attribute-id-kind-fn* node))
        (t (or (cl-xml-vocabularies/dom:node-id-kind node)
               (cl-xml-vocabularies/dom:annotation-id-kind
                (cl-xml-vocabularies/dom:type-annotation node))))))

(defun %element-is-id-value (element)
  "ELEMENT's own ID value when its is-id property is true — XDM 3.1
   §5.5, which a schema-validated element carries as a type annotation
   of xs:ID or a type derived from it, or as a typed value of exactly one
   xs:ID under a list or union type (XDM 3.1 §6.2.4) — as its
   whitespace-collapsed string value; NIL otherwise, including for every
   element no schema ever validated."
  ;; Asked of the evaluator's *ATTRIBUTE-ID-KIND-FN*, which answers for any
  ;; annotated node — the MARK a strip leaves behind (NODE-ID-KIND, XSLT
  ;; 3.0 §25.1), the annotation, then a list or union type's typed value —
  ;; as %ELEMENT-IS-IDREFS-P asks it. Until 2026-10-10 this read the mark
  ;; and the annotation's base chain alone, so an element typed as a list
  ;; of xs:ID or a union with one was never is-id (QT3
  ;; fn-element-with-id-4, -5; validateexpr-27). Without the evaluator, the mark and the
  ;; annotation, as before — the reading %NODE-ID-KIND owns.
  (when (eq (%node-id-kind element) :id)
    (let ((tokens (%tokenize-whitespace
                   (cl-xml-vocabularies/dom:string-value element))))
      (and tokens (format nil "~{~a~^ ~}" tokens)))))

(defun %id-argument-strings (id-strings)
  "fn:id / fn:idref / fn:element-with-id's `$arg as xs:string*' as a
   list of STRINGS, whatever shape the evaluator handed over: a string,
   a list, a NODE (its string value), or a TYPED atomic — an xs:ID or
   xs:IDREF value atomized from a validated attribute, which is an
   xs:string by derivation (F&O 3.1 §14.5.1: `$arg' is xs:string*, and
   subtype substitution admits it). Until 2026-09-06 a typed value was
   PRINC'd as the wrapper object and never matched a token:
   `idref(@id)' over a strictly validated document answered nothing
   while `idref(string(@id))' found the participants (XSLT30TS
   validation-1501)."
  (loop for item in (cond ((null id-strings) nil)
                          ((listp id-strings) id-strings)
                          (t (list id-strings)))
        collect (cond ((stringp item) item)
                      ((xt:typed-value-p item)
                       (let ((v (xt:tv-value item)))
                         (if (stringp v) v (princ-to-string v))))
                      ((cl-xml-vocabularies/dom:node-p item)
                       (cl-xml-vocabularies/dom:string-value item))
                      (t (princ-to-string item)))))

(defun %id-search-root (node)
  "The root of the tree fn:id, fn:element-with-id and fn:idref search,
   from NODE (their $node, or the context item): NIL for no node, and
   F&O 3.1 §14.5.1's refusal otherwise — `A dynamic error is raised
   [err:FODC0001] if $node, or the context item if the second argument is
   absent, is a node in a tree whose root is not a document node.' Until
   2026-10-09 such a tree was searched (or answered empty) instead (QT3
   K2-SeqIDFunc-4..8, fn-id-4, fn-idref-4)."
  (let* ((n (%node-arg node))
         (root (and n (cl-xml-vocabularies/dom:root n))))
    (when (and root (not (eq (cl-xml-vocabularies/dom:node-type root) :document)))
      (error "err:FODC0001 — the tree searched for IDs has a root that is not a document node"))
    root))

(defun %elements-with-id-value (id-strings node id-values-of)
  "The body fn:id and fn:element-with-id share: every element of NODE's
   tree, in document order without duplicates, for which ID-VALUES-OF
   (element -> list of ID strings) yields a value among the tokens of
   ID-STRINGS. The two functions differ ONLY in which values an element
   is credited with — its own attributes and self for fn:id, its
   attributes and its is-id CHILDREN for fn:element-with-id (F&O 3.1
   §14.5.1 / §14.5.2) — so that is the one argument. Empty input or no
   root: the empty sequence.

   A token is a candidate only when it is an NCName — F&O 3.1 §14.5.1:
   \"If any of the tokens is not a lexically valid IDREF (that is, if it
   is not lexically an xs:NCName), it is ignored.\" Until 2026-10-08 every
   token was a candidate, so id('789x') found an element whose xml:id
   was the (invalid) `789x' (QT3 fn-id-25)."
  (let* ((root (%id-search-root node))
         (tokens (loop for s in (%id-argument-strings id-strings)
                       append (remove-if-not #'%ncname-p (%tokenize-whitespace s)))))
    (cond
      ((or (null root) (null tokens)) nil)
      (t
       (let ((seen (make-hash-table :test 'eq))
             (result nil))
         (dolist (elem (%collect-elements root))
           (let ((ids (funcall id-values-of elem)))
             (when (and ids
                        (loop for id in ids
                              thereis (member id tokens :test #'equal))
                        (not (gethash elem seen)))
               (setf (gethash elem seen) t)
               (push elem result))))
         (nreverse result))))))

(defun fn:|id| (id-strings &optional (node (focus-item-required)))
  "fn:id($arg as xs:string*, $node as node()?) => element()*

   F&O 3.1 §14.6.2. Returns the elements in NODE's containing document
   whose ID-typed attribute matches any of the IDREFS-style tokens
   in the input strings. Result is the deduplicated set in
   document order.

   Without DTD or schema awareness, two ID sources are honoured:
     - xml:id (XML 1.1 ID Rec, applicable to 1.0 too) — always.
     - Host-language ID attribute (XHTML's @id, etc.) — for any
       element whose namespace appears in *HOST-LANGUAGE-ID-RULE*.

   With schema awareness (arc 8, and the typed-patterns arc of
   2026-09-06) two more: an attribute whose type annotation is xs:ID,
   and — F&O 3.1 §14.5.1's first condition, verbatim — \"The is-id
   property … of the element node is true, and the typed value of the
   element node is equal to V\": the element's OWN value when its
   annotation is xs:ID. That is the case fn:element-with-id answers
   with the parent instead (see it).

   Tests that depend on DTD-typed IDs are marked unsupported in
   the harness and skip rather than reach this code path.

   Empty input returns the empty sequence; missing context node
   raises XPDY0002."
  (%elements-with-id-value id-strings node
                           (lambda (elem)
                             (let ((own (%element-is-id-value elem)))
                               (if own
                                   (cons own (%element-id-values elem))
                                   (%element-id-values elem))))))

(defun %element-is-idrefs-p (element)
  "Is ELEMENT's is-idrefs property true (XDM 3.1 §5.6)? An element
   acquires it \"by being validated against the schema type xs:IDREF or
   xs:IDREFS\" (F&O 3.1 §14.5.3's note) — asked of the evaluator's
   *ATTRIBUTE-ID-KIND-FN*, which answers for any annotated node: the
   mark a strip leaves, then the annotation, then — for a list or union
   type — the typed value itself. Until 2026-10-10 the element asked the
   annotation alone, so one typed as a list of IDREFs or a union with
   one was never is-idrefs (QT3 fn-idref-32, -33)."
  (and *attribute-id-kind-fn*
       (eq (funcall *attribute-id-kind-fn* element) :idref)))

(defun %idref-value-matches-p (node tokens)
  "Does NODE's IDREF value equal one of TOKENS — F&O 3.1 §14.5.3:
   \"fn:tokenize(fn:normalize-space(fn:string($N)), ' ') contains a string
   that is equal to V\"?"
  (loop for tok in (%tokenize-whitespace (cl-xml-vocabularies/dom:string-value node))
        thereis (member tok tokens :test #'equal)))

(defun fn:|idref| (id-strings &optional (node (focus-item-required)))
  "fn:idref($arg as xs:string*, $node as node()?) => node()*

   F&O 3.1 §14.6.3. Returns, in document order, the ATTRIBUTE nodes in NODE's
   containing document whose schema type annotation is xs:IDREF or
   xs:IDREFS (by derivation) and whose tokenized value matches ANY of
   the input tokens.

   Schema-aware arc 8 (2026-09): before this, no type information was
   ever available (this engine had no DTD-IDREF recognition either),
   so the function always answered the empty sequence — the spec-
   permitted behaviour for documents without type info, per this
   function's own prior docstring, and still exactly what it answers
   when *ATTRIBUTE-ID-KIND-FN* is unset (no schema-aware evaluator
   loaded) or the containing document was never schema-validated.

   Empty input or missing root returns the empty sequence; missing
   context node raises XPDY0002 via FOCUS-ITEM-REQUIRED, matching
   fn:id's own default-argument behaviour."
  ;; The CANDIDATES are not tokens. F&O 3.1 §14.5.3: \"Each xs:string in
  ;; $arg is parsed as if it were lexically of type xs:ID … If any of the
  ;; strings in $arg is not a lexically-valid xs:ID (that is, if it is not
  ;; lexically an xs:NCName), it is ignored.\" So `idref('a b')' matches
  ;; NOTHING — it is fn:id that treats its strings as IDREFS and splits
  ;; them — and neither does `idref(' a ')': LEXICALLY an NCName, not
  ;; after whitespace processing (SaxonJ-HE 13.0: 0 for both). This split
  ;; its argument, invisibly until DTD-declared IDREFS were recognised
  ;; (2026-09-24): XSLT30TS id-041, \"it shouldn't tokenize like fn:id()
  ;; does\".
  (let* ((root (%id-search-root node))
         (tokens (loop for s in (%id-argument-strings id-strings)
                       when (xname:ncname-p s)
                         collect s)))
    (cond
      ((or (null root) (null tokens) (null *attribute-id-kind-fn*)) nil)
      ;; "every ELEMENT or attribute node $N" (F&O 3.1 §14.5.3): an
      ;; element whose own type is xs:IDREF(S) is returned itself, ahead of
      ;; its attributes in document order. Only attributes were looked at
      ;; until 2026-10-08 (QT3 fo-test-fn-idref-001/002: `xsi:type=
      ;; "xs:IDREF"' on a validated <manager>).
      (t
       (loop for elem in (%collect-elements root)
             when (and (%element-is-idrefs-p elem) (%idref-value-matches-p elem tokens))
               collect elem
             append (loop for attr in (cl-xml-vocabularies/dom:attributes elem)
                          when (and (eq (funcall *attribute-id-kind-fn* attr) :idref)
                                    (%idref-value-matches-p attr tokens))
                            collect attr))))))

(defun fn:|trace| (value &optional (label ""))
  "fn:trace($value, $label?) — emit to *trace-output* and return
   VALUE unchanged."
  (format *trace-output* "~&[trace~@[ ~A~]] ~S~%" label value)
  value)

(defun fn:|in-scope-prefixes| (&optional element)
  "fn:in-scope-prefixes($e) => xs:string*.

   `xml` plus every prefix in scope, INHERITED from ancestors. The
   previous implementation scanned for `xmlns:*` attributes on the
   element itself; cxml-stp does not represent namespace declarations
   as attributes, so it found none and answered `xml` for everything.
   It was marked a stub and the marking outlived the reading of it."
  (let ((el (cond
              (element element)
              ((focus-present-p) (focus-item))
              (t nil))))
    ;; The derived XDM scope (namespace-reflection-2026-08), not the
    ;; raw resolution alist: an xmlns="" undeclaration is the
    ;; +NO-NAMESPACE+ VALUE there — bound to none, hence not listed —
    ;; where the raw ("" . "") entry surfaced as a spurious ""
    ;; prefix (XDM §6.2 removes the inherited default from XDM's
    ;; view). xml arrives from the derived scope; no special case.
    (if (and el (cl-xml-vocabularies/dom:node-p el))
        (loop for (psym . value)
                in (cl-xml-vocabularies/dom:xdm-namespace-bindings el)
              when (stringp value)
                collect (symbol-name psym))
        (list "xml"))))

;;; ===================================================================
;;; fn:key (XSLT 2.0 §16) — indexed lookup against an xsl:key declaration
;;; ===================================================================

(define-condition circular-key-error (error)
  ((key-name :initarg :key-name :reader circular-key-error-key-name))
  (:report (lambda (c stream)
             (format stream "XTDE0640: circular key definition — key ~S ~
                             references key() directly or indirectly in ~
                             its match or use expression"
                     (circular-key-error-key-name c))))
  (:documentation
   "XSLT §16 XTDE0640 — non-recoverable dynamic error. A DISTINCT
    condition class so pattern matching's catch-all (a pattern that
    can't be decided doesn't match) can re-raise THIS one instead of
    masking it into an empty result."))

(defvar *keys-in-flight* nil
  "(name . doc-root) conses for key indexes currently being BUILT.
   fn:key re-entering for a key already in flight means the key's
   match or use expression references key() circularly, directly or
   via pattern matching during the index walk — XSLT §16 XTDE0640, a
   non-recoverable dynamic error. Without this guard the recursion is
   infinite (the index is cached only AFTER the build returns, so the
   re-entrant call rebuilds forever; control-stack exhaustion crashed
   the 2026-08-05 full XSLT30TS sweep, gap 14).")

(defun %xslt-name-argument (name fname)
  "NAME, the first argument of an XSLT function that names a component, as
   the string the function resolves: an xs:QName becomes the EQName
   Q{uri}local of its EXPANDED name under the 4.0 language version, and is
   XPTY0004 below it; any other value is returned unchanged. THE ONE OWNER
   of XSLT 4.0's PR 925 (`The first argument can be supplied as a value of
   type QName (perhaps as a QName literal in the form #my:name)', in the
   changes of spec:xslt-40#func-accumulator-before “fn:accumulator-before”, spec:xslt-40#func-accumulator-after “fn:accumulator-after”
   fn:accumulator-after, spec:xslt-40#func-key “fn:key”, spec:xslt-40#func-system-property “fn:system-property”
   fn:system-property, spec:xslt-40#func-function-available “fn:function-available”,
   spec:xslt-40#func-type-available “fn:type-available” and spec:xslt-40#func-element-available “fn:element-available”),
   asked by %KEY-NAME-LEXICAL, %STATIC-QNAME-PARTS
   and %ACCUMULATOR-VALUE. Under XSLT 3.0 each signature's first argument
   is xs:string, which a QName is not promoted to: XPTY0004.

   Until 2026-10-22 (afl-q4c Q3a) only fn:key read the expanded name
   (X2c): the four availability and property functions read a QName's
   LEXICAL form, so one with no prefix — QName($uri, 'version') — lost its
   namespace and answered empty or false (a QName literal kept its prefix
   and worked), and fn:accumulator-before / -after reached a string
   function with the QName and failed as a Lisp type error (XSLT 4.0 corpus
   accumulator-101)."
  (let ((q (xt:unwrap name)))
    (cond ((not (xpath-qname-p q)) name)
          ((eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
           (format nil "Q{~a}~a" (or (xpath-qname-namespace q) "") (xpath-qname-local-name q)))
          (t (coded-error "XPTY0004 — ~a: the name is an xs:QName; XSLT 3.0's ~a takes xs:string"
                    fname fname)))))

(defun %key-name-lexical (name)
  "fn:key's $key-name as the lexical EQName FN:|key| resolves.
   spec:xslt-40#func-key “fn:key”: `$key-name as (xs:string | xs:QName)' — `The value of
   the argument must be either an xs:QName, or a string containing an
   EQName' — so under the 4.0 language version an xs:QName (a QName
   literal, #my:name) is spelt Q{uri}local; under 3.1 the signature is
   XSLT 3.0's xs:string and a QName is XPTY0004 (until 2026-10-14 it
   reached RESOLVE-LEXICAL-QNAME and failed there as a Lisp type error).
   X2c, 2026-10-14; through %XSLT-NAME-ARGUMENT, the owner the other six
   PR 925 functions share, since 2026-10-22."
  (%xslt-name-argument name "fn:key"))

;;; The xsl:key protocol (internal record of 2026-12-04, decision of 2026-12-04). fn:key, fn:map-for-key
;;; and the index they share read xsl:key declarations and the stylesheet that
;;; holds them, which the XSLT layer defines and which loads after this one.
;;; These generic functions are what this layer asks; the XSLT layer's methods
;;; (src/xslt/instructions.lisp, after EVALUATE-KEY-BODY) answer for its
;;; XSLT-KEY and XSLT-STYLESHEET. Until internal record of 2026-12-04 every question was a
;;; FIND-SYMBOL of an XSLT or evaluator name, eleven in BUILD-KEY-INDEX alone.
(defgeneric key-declaration-name (decl)
  (:documentation "The xsl:key declaration DECL's name, resolved to `Q{uri}local' (XSLT 3.0 §20.2.1)."))

(defgeneric key-declaration-composite-p (decl)
  (:documentation "True when DECL is declared composite=\"yes\" (XSLT 3.0 §20.2.1)."))

(defgeneric key-declaration-backwards-p (decl)
  (:documentation "True when DECL's key values compare as strings, in backwards-compatible mode (XSLT 3.0 §20.2.2)."))

(defgeneric key-declaration-collation (decl)
  (:documentation "The collation URI DECL compares its values with, or NIL for the default (XSLT 3.0 §20.2.1)."))

(defgeneric key-declaration-matches-p (decl node env)
  (:documentation "Does DECL's match pattern match NODE, its predicates evaluated in ENV (KEY-MATCH-ENVIRONMENT's)?"))

(defgeneric key-declaration-namespace-nodes-p (decl)
  (:documentation "Could DECL's match pattern match a namespace node? True when its innermost step is not a plain element or attribute name test."))

(defgeneric key-declaration-value (decl node stylesheet)
  (:documentation "DECL's key specifier evaluated with NODE as the context item and the transform's global variables in scope: its use expression, or its sequence constructor run through the XSLT layer (XSLT 3.0 §20.2.1)."))

(defgeneric key-match-environment (stylesheet)
  (:documentation "The environment STYLESHEET's key match patterns are evaluated in: the transform's global variables, so a predicate may name one (XSLT30TS key-061)."))

(defgeneric stylesheet-key-declarations (stylesheet)
  (:documentation "Every xsl:key declaration of STYLESHEET, in declaration order."))

(defvar *node-atomizer* nil
  "The evaluator's ATOMIZE, which loads after this layer: the symbol, so a
   wrapper encapsulating it is seen. Set by src/eval/eval.lisp when it loads;
   a key value that is a node keys by its atomized value (XSLT 3.0 §20.2.2).
   NIL in an image of this layer alone, where STRINGIFY-KEY-VALUE takes the
   node's string value. Until internal record of 2026-12-04 looked up by name at each call.")

(defun %key-index (name source who &optional top-required top-kinds)
  "(values INDEX NAME DOC-ROOT): the index of the xsl:key named NAME over
   the tree searched, built on first use per (name, document, package) —
   THE ONE DOOR fn:key and fn:map-for-key reach a key's index through
   (X47b, 2026-10-17; out of FN:|key|). NAME comes back resolved; WHO names
   the function in the errors.

   NAME is resolved to `Q{uri}local' first: the key table is built by
   COMPILE-KEY-DECLARATION through RESOLVE-COMPONENT-NAME, which spells an
   unprefixed name `Q{}local', and a key reference crosses from XPath into
   that table only here. The tree searched is the one containing SOURCE ($top),
   else the CONTEXT NODE — XSLT 3.0 §20.2.2 @tree-containing-top: `[ERR
   XTDE1270] It is a dynamic error ... if there is no context node, or if the
   root of the tree containing the context node is not a document node'
   (XSLT30TS error-1270a). The cache is per PACKAGE as well as per name and
   document: two packages may each declare a key `k' over the same document
   with different definitions (use-package-102).

   A SOURCE of more than one item is XPTY0004 before any of that (internal record of 2026-11-16,
   decision of 2026-11-15): XSLT 3.0 §20.2.2's signature is `$top as node()', so a
   sequence of two nodes fails the function conversion rules on its
   cardinality, as SaxonC-HE 12.9 refuses it (`A sequence of more than one
   item is not allowed as the third argument'). It was XTDE1270 `there is no
   context node', the anchor test reading a sequence as no node. XTDE1270
   stays for one node whose root is not a document node.

   So is the empty sequence where TOP-REQUIRED — fn:key's $top was supplied
   (internal record of 2026-11-16, decision of 2026-11-16): `node()' admits no empty sequence (XSLT 4.0's
   fn:key `$top as node() := /' alike), where it answered from the context
   node; fn:map-for-key's `(document-node() | element())? := /' does, and
   its () is the default (`If the argument is omitted or empty, the
   selected subtree is the document containing the context node'). And so
   is one item that is not a node, for both: it was XTDE1270 `there is no
   context node'.

   And so is one node whose kind is not among TOP-KINDS, when the caller
   names them (internal record of 2026-11-17, decision of 2026-11-17): fn:map-for-key's `(document-node()
   | element())?' admits a document node and an element only, so an
   attribute, a text node, a comment, a processing instruction or a
   namespace node is XPTY0004 by the signature, where it answered the empty
   map (no node of the index has it as an ancestor-or-self). fn:key's
   `node()' names none."
  (when (and (consp source) (cdr source))
    (coded-error "XPTY0004 — ~a: the tree argument is a sequence of ~d items; its type is node()"
           who (length source)))
  (when (and top-required (null source))
    (coded-error "XPTY0004 — ~a: the tree argument is the empty sequence; its type is node()" who))
  (when (and source (not (cl-xml-vocabularies/dom:node-p source)))
    (coded-error "XPTY0004 — ~a: the tree argument ~s is not a node" who source))
  (when (and source top-kinds
             (not (member (cl-xml-vocabularies/dom:node-type source) top-kinds)))
    (coded-error "XPTY0004 — ~a: the tree argument is a ~(~a~) node; its type is (document-node() | element())?"
           who (cl-xml-vocabularies/dom:node-type source)))
  (let* ((rt *xpath-runtime*)
         (name (cl-xml-vocabularies/eqname:name-symbol
                (cl-xml-vocabularies/dom:resolve-lexical-qname (%key-name-lexical name))))
         (doc-root (let ((anchor (cond (source source)
                                       ((focus-present-p) (focus-item)))))
                     (unless (cl-xml-vocabularies/dom:node-p anchor)
                       (error "XTDE1270 — ~a: there is no context node" who))
                     (let ((r (cl-xml-vocabularies/dom:root anchor)))
                       (unless (eq (cl-xml-vocabularies/dom:node-type r) :document)
                         (error "XTDE1270 — ~a: the tree searched is not rooted at a document node" who))
                       r)))
         (cache (xpath-runtime-xslt-key-cache rt))
         (cache-key (list name doc-root (xpath-runtime-xslt-stylesheet rt))))
    (values (or (gethash cache-key cache)
                (progn
                  (when (member cache-key *keys-in-flight* :test #'equal)
                    (error 'circular-key-error :key-name name))
                  (setf (gethash cache-key cache)
                        (let ((*keys-in-flight* (cons cache-key *keys-in-flight*)))
                          (build-key-index name doc-root)))))
            name
            doc-root)))

(defun fn:|key| (name value &optional (source nil top-supplied))
  "fn:key($name as xs:string, $value as xs:anyAtomicType*,
          $top as node()?) => node()*

   Look up nodes in the current document's index for the named key.
   Builds the index on first call per (name, document). SOURCE, if
   supplied, locates the document to search; otherwise defaults to
   the transform's source document.

   NAME is resolved to `Q{uri}local` before anything else here — the
   cache key and the match against each xsl:key's own (equally
   resolved, see COMPILE-KEY-DECLARATION) name both need the XSLT 3.0 §5.1.1
   identity, not whatever prefix the calling XPath expression
   happened to spell it with."
  (let ((rt *xpath-runtime*))
    (unless (xpath-runtime-xslt-stylesheet rt)
      (error "fn:key called outside an XSLT transform"))
    ;; the key's index, by the one door fn:map-for-key shares (%KEY-INDEX)
    ;; a supplied $top of () is XPTY0004 there, an absent one the context
    ;; node's tree: the call passes () as an argument (internal record of 2026-11-16)
    (multiple-value-bind (index name) (%key-index name source "fn:key" top-supplied)
      (let ((values (cond
                      ((null value) nil)
                      ((listp value) value)
                      (t (list value))))
            (decl (find name
                        (stylesheet-key-declarations (xpath-runtime-xslt-stylesheet rt))
                        :key #'key-declaration-name
                        :test #'equal)))
        ;; The lookup value hashes under the key's collation exactly
        ;; as the index did (CALL-WITH-KEY-COLLATION, both sides).
        ;; The result is a set of NODES, so it is in document order
        ;; without duplicates (XSLT 3.0 §20.2.2 @no-duplicates), whatever the order of
        ;; the lookup values — until 2026-09-18 `key('id', ('2','1'))`
        ;; answered in VALUE order (q p s where SaxonJ-HE 13.0 gives p q
        ;; s), and a node two values reach appeared twice.
        (let ((found (cl-xml-vocabularies/dom:sort-into-document-order
                      (call-with-key-collation decl
                        (lambda ()
                          (loop for key-str in (%key-hash-keys decl values)
                                append (reverse (gethash key-str index))))))))
          ;; XSLT 3.0 §20.2.2 @selected-subtree: with $top, the SELECTED SUBTREE is the nodes that
          ;; have $top as an ancestor-or-self — the index is still the
          ;; document's, the answer is not. Until 2026-09-18 the whole tree
          ;; of $top answered (`key('id','1', /r/g[2])` found the g[1] node
          ;; too; SaxonJ-HE 13.0 finds only g[2]'s).
          (if source
              (remove-if-not (lambda (n) (cl-xml-vocabularies/dom:ancestor-or-self-p n source))
                             found)
              found))))))

(defvar *key-index-representatives* (host:make-hash-table* :test 'eq :weakness :key)
  "Each key index (BUILD-KEY-INDEX's hash table) to its REPRESENTATIVES:
   index key → one atomic item it was made from, for fn:map-for-key, whose
   map is keyed by atomic items where the index is keyed by their
   normalised forms (STRINGIFY-KEY-VALUE). spec:xslt-40#func-map-for-key “fn:map-for-key”: `it is
   implementation-dependent which of them is chosen; and the one that is
   chosen need not necessarily be a value that originated from evaluation
   of the use expression'. Weak on the index: it lives as long as the
   key cache does. X47b, 2026-10-17. Defined ahead of fn:map-for-key, its
   first reader in file order: after it, a cold compile reads the
   reference as an undefined variable (2026-10-18).")

(defun fn:|map-for-key| (key-name &optional top)
  "fn:map-for-key($key-name as (xs:string | xs:QName), $top as
   (document-node() | element())? := /) as map(xs:anyAtomicType, node()*)
   — spec:xslt-40#func-map-for-key “fn:map-for-key”, new in 4.0: `The effect of the function is to return
   a map $M such that map:get($M, $key) returns the same result as
   key($key-name, $key, $top)'. So it reads the key's own index, by the one
   door fn:key reads it through (%KEY-INDEX), and `The returned map contains
   one entry (K, V) for every distinct atomic item K such that the result of
   key($key-name, K, $top) is not empty': an index key whose nodes, kept to
   the selected subtree (`the set of nodes that have $top as an
   ancestor-or-self node') and in document order, are not empty, keyed by
   the atomic item it was made from (*KEY-INDEX-REPRESENTATIVES*).

   `[ERR XTDE1262] It is a dynamic error if the key identified in a call to
   the function map-for-key is unsuitable because it uses a collation other
   than the Unicode Codepoint Collation, or because it is defined with
   composite=yes.' An unknown key is XTDE1260 and a tree not rooted at a
   document node XTDE1270, as for fn:key. X47b, 2026-10-17."
  (let ((rt *xpath-runtime*)
        (top (if (and (consp top) (null (cdr top))) (car top) top)))
    (unless (xpath-runtime-xslt-stylesheet rt)
      (error "fn:map-for-key called outside an XSLT transform"))
    (multiple-value-bind (index name) (%key-index key-name top "fn:map-for-key" nil '(:document :element))
      (let* ((decl (find name
                         (stylesheet-key-declarations (xpath-runtime-xslt-stylesheet rt))
                         :key #'key-declaration-name
                         :test #'equal))
             (collation (key-declaration-collation decl)))
        (when (key-declaration-composite-p decl)
          (error "err:XTDE1262 — fn:map-for-key: the key ~a is defined with composite=yes" name))
        (when (and collation
                   (string/= collation "http://www.w3.org/2005/xpath-functions/collation/codepoint"))
          (error "err:XTDE1262 — fn:map-for-key: the key ~a uses the collation ~a, not the Unicode Codepoint Collation"
                 name collation))
        (let ((reps (gethash index *key-index-representatives*))
              (builder (xm:make-map-builder)))
          (maphash (lambda (k nodes)
                     (let ((rep (and reps (gethash k reps)))
                           (kept (if top
                                     (remove-if-not (lambda (n) (cl-xml-vocabularies/dom:ancestor-or-self-p n top))
                                                    nodes)
                                     nodes)))
                       (when (and rep kept)
                         ;; a sequence as the engine holds one: the one node, or the list
                         (let ((v (cl-xml-vocabularies/dom:sort-into-document-order kept)))
                           (xm:map-builder-put builder rep (if (null (cdr v)) (car v) v))))))
                   index)
          (xm:map-builder-finish builder))))))

(defgeneric apply-templates-in-context (context select options)
  (:documentation
   "fn:apply-templates' work, run in CONTEXT, the current transform context
    (*XSLT-CURRENT-CONTEXT*): the XSLT layer, which loads after this one,
    defines the method for its TRANSFORM-CONTEXT (internal record of 2026-12-04, decision of 2026-12-04;
    until then XSLT::%FN-APPLY-TEMPLATES was looked up by name)."))

(defun fn:|apply-templates| (select &optional options)
  "fn:apply-templates($select as item()*, $options as map(*)? := {}) as
   item()* — spec:xslt-40#func-apply-templates “fn:apply-templates”, new in 4.0: `The function call
   apply-templates(X), used within an XPath expression, returns the same
   result as the instruction <xsl:apply-templates select=\"X\"/>', its
   OPTIONS supplying params, tunnel-params and the mode. The XSLT side
   (its method of APPLY-TEMPLATES-IN-CONTEXT) runs it in the CURRENT transform
   context, *XSLT-CURRENT-CONTEXT*, which EVAL-XPATH-IN-CONTEXT binds. X51a,
   2026-10-19."
  (unless *xslt-current-context*
    (error "fn:apply-templates called outside an XSLT transform"))
  (apply-templates-in-context *xslt-current-context* select options))

(defun canonical-key-numeric-value (v)
  "V unwrapped to a plain Lisp NUMBER if it is one under any of this
   engine's numeric representations, else NIL.

   Three representations reach here for what XPath calls the SAME
   xs:decimal/double/integer value: a raw Lisp number (NUMBERP true
   already), an XT:TYPED-VALUE wrapping one (a variable typed via
   `as=`), or an XN:XPATH-DECIMAL (the parser's own representation of
   a decimal LITERAL — `3.0` in source text, distinct from a raw Lisp
   number because decimal arithmetic needs exact base-10 semantics a
   float or ratio does not give it). Mirrors the exact unwrap order
   EVAL.LISP's PREDICATE-NUMERIC-VALUE already uses for the same
   reason, one caller over."
  (cond
    ((numberp v) v)
    ((xt:typed-value-p v) (canonical-key-numeric-value (xt:tv-value v)))
    ((xn:xpath-decimal-p v) (xn:xpath-decimal-value v))
    (t nil)))

(defun %key-number (x)
  "X, a number as CK:COMPARE-OPERANDS answers it, as an EQUAL-hashable exact
   value: a rational (-0 is 0), or :+INF / :-INF."
  (let ((x (xt:unwrap x)))
    (cond ((xn:xpath-decimal-p x) (xn:xpath-decimal-value x))
          ((keywordp x) x)
          ;; an infinity is the one float past the largest double (NaN
          ;; never reaches here: KEY-VALUE-HASH-KEYS keys it first)
          ((and (floatp x) (> (abs x) most-positive-double-float)) (if (plusp x) :+inf :-inf))
          ((floatp x) (rational x))
          (t x))))

(defun %numeric-key-class (num v)
  "The B.2 promotion class of the number NUM (V, the value it was unwrapped
   from, for an infinity keyword's type): :FLOAT, :DOUBLE or :DECIMAL (an
   xs:integer is an xs:decimal here, as B.2 compares them exactly)."
  (typecase num
    (single-float :float)
    (double-float :double)
    (keyword (if (cl-xml-vocabularies/types:xpath-subtype-p (xt:xpath-type-of v) :float) :float :double))
    (t :decimal)))

(defun stringify-key-value (v)
  "V normalised to a value FN:|key|'s hash table can compare by
   EQUAL — V's ONE key, for every value but a number, whose keys are
   KEY-VALUE-HASH-KEYS's (more than one: `eq' on numbers is not transitive).

   Numbers keyed as a TAGGED cons of their double rounding from 2026-08-19
   until 2026-12-15, when that rounding, compared exactly, was found
   disagreeing with `eq' both ways. Before that they went through PRINC,
   the first defect: an integer LOOKUP argument printed as the digit 1
   alone, a `number(...)`-typed INDEX value as 1.0d0, an xs:decimal
   LITERAL as its struct's print-object — three spellings of one
   number, none equal to either of the others, so every numeric
   xsl:key lookup found nothing. Found via the Swift/Saxon/CL
   differential, 2026-08-19 (key-003/004): `key('mykey', 1)`,
   `key('mykey', 3.0)`, `key('mykey', 1+1)`, `key('mykey', 3.7)`
   against use=number(q) all returned empty.

   A CONS never collides with a genuine string key: EQUAL on
   different types is immediately NIL, so this cannot merge a string
   `xsl:key` value with a numeric one that happens to look alike."
  ;; A NODE keys by its ATOMIZED value (XSLT 3.0 §20.2 @node-keys-by-atomized-value: the use
  ;; expression's value is atomized and compared with eq) — the typed
  ;; value, reached through EVAL's ATOMIZE, installed as *NODE-ATOMIZER* (this package sits
  ;; below EVAL), so a validated xs:NOTATION attribute keys by
  ;; namespace name and local part and `key('k', $notation)' finds
  ;; `first:mp3' for `one:mp3' bound to one namespace (XSLT30TS
  ;; notation-0305; until 2026-09-05 nodes keyed by STRING-VALUE and a
  ;; typed qualified name printed as its struct).
  (let* ((v (if (and v (cl-xml-vocabularies/dom:node-p v))
                (if *node-atomizer*
                    (funcall *node-atomizer* v)
                    (cl-xml-vocabularies/dom:string-value v))
                v))
         (num (canonical-key-numeric-value v)))
    (cond
      ;; a number has more than one key: KEY-VALUE-HASH-KEYS, which also
      ;; gives NaN its fresh one; asked here, a number keys as its exact
      ;; value (the backwards-compatible and composite callers ask
      ;; KEY-VALUE-HASH-KEYS too, so none reaches this arm but by mistake)
      (num (list :num (%key-number num)))
      ;; Strings and nodes (their string values) hash through the
      ;; COLLATION KEY of the collation in force — the xsl:key's own
      ;; (XSLT 3.0 §20.2 @shared-by-index-and-lookup), bound by BUILD-KEY-INDEX and FN:|key| alike,
      ;; so `key('k','a')` under a case-blind key finds `A' too
      ;; (collations-0105..0107, 2026-09-02).
      ;; a typed value keys by what it wraps: an xs:untypedAtomic by
      ;; its string, a qualified name by its parts
      ((xt:typed-value-p v) (stringify-key-value (xt:tv-value v)))
      ((stringp v) (cl-xml-vocabularies/collation:collation-key-string v))
      ((cl-xml-vocabularies/dom:node-p v)
       (cl-xml-vocabularies/collation:collation-key-string
        (cl-xml-vocabularies/dom:string-value v)))
      ;; Every other value: its ONE bucket from GROUPING-KEY-BUCKETS, the
      ;; owner xsl:for-each-group and XQuery's group by key with, exact for
      ;; everything that is not a number — an instant by its type and its
      ;; place on the timeline under the implicit timezone (key-069, and
      ;; xs:gYear('2015') against xs:gYear('2015Z') under an implicit Z), a
      ;; duration by months and seconds, a QName by its expanded name, a
      ;; boolean and a binary TAGGED. Until internal record of 2026-12-18 the last arm here was
      ;; PRINC-TO-STRING, which put a boolean and a binary in the STRING key
      ;; space — a string keys as its collation key, also a string — so
      ;; key('k', 'TRUE') found a node keyed by xs:boolean true, and
      ;; key('k', '#S(HEX-BINARY :OCTETS #(255))') one keyed by
      ;; xs:hexBinary('ff'): `under the rules of the eq operator'
      ;; (spec:xslt-30#func-key “fn:key”), and true eq 'TRUE' is not equal.
      ;; A cons never collides with a string key.
      (t (first (grouping-key-buckets v))))))

(defun %atomic-equal-key (v)
  "Under XSLT 4.0, the ONE index key of the atomized key value V when V is
   not a string, an xs:untypedAtomic or an xs:anyURI; else NIL.
   spec:xslt-40#func-key “fn:key”: `If both K1 and K2 are of type xs:string,
   xs:untypedAtomic, or xs:anyURI, then they are deemed equal if compare(K1,
   K2, $collation) returns zero ... Otherwise, they are deemed equal if
   atomic-equal(K1, K2) returns true' — so a number is found only by a number
   exactly equal to it (a decimal and a double no longer meet at the
   double's rounding), NaN by NaN, and a date or time with a timezone never
   by one without (`The implicit timezone is no longer used'). The key is
   op:same-key's canonical form, the one fn:atomic-equal and every map key
   use (XM:*MAP-KEY-CANONICAL*), so the three cannot drift apart. A string
   keeps STRINGIFY-KEY-VALUE's collation key, as the rule says; under 3.1
   every value keys as KEY-VALUE-HASH-KEYS says. David, 2026-12-15:
   key() follows the draft; xslt40-test key-004, which expects the 3.1
   reading, is booked corpus against draft."
  (let ((u (xt:unwrap v)))
    (when (and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
               u (atom u) (not (stringp u)) (not (cl-xml-vocabularies/dom:node-p u)))
      (list :same-key (funcall xm:*map-key-canonical* v)))))

(defun key-value-hash-keys (v role)
  "The index keys of the atomic key value V (a node: its atomized value) for
   ROLE — :INDEX for a value of an xsl:key's key specifier, :LOOKUP for a value
   requested of fn:key. A requested value finds an indexed one exactly when
   the two share a key, and they share one exactly when `eq' says they are
   equal: XSLT 3.0 §20.2.2 fn:key, `equal to one of these requested key
   values, under the rules appropriate to the XPath eq operator for the two
   values in question'.

   A NUMBER cannot have ONE such key, because `eq' on numbers is not
   transitive under 3.1's promotion (xs:float('0.1') eq 0.1 and 0.1 eq
   0.1e0, while xs:float('0.1') ne 0.1e0 — XSLT 3.0 §14.5 names the same
   thing for grouping). It has one key per pair of B.2 classes (decimal,
   float, double): an indexed value W of class U keys (T U W') for each class
   T, a requested value V of class T keys (T U V') for each class U, where W'
   and V' are the two values as CK:COMPARE-OPERANDS — the promotion `eq'
   itself asks (EVAL::PROMOTE-NUMERIC-PAIR, FN:XPATH-VALUES-EQUAL) — puts
   them against a value of the other class. So V and W share the key (T U
   ...) exactly when eq, promoting the pair to the wider of T and U, finds
   them equal. Under XSLT 4.0 a value that is not a string has ONE key
   instead, atomic-equal's (%ATOMIC-EQUAL-KEY): exact numeric equality is
   transitive. A value past a class's range keys INF there, as eq
   promotes it (the decimal-to-INF edge is eq's, decided in
   CK:COMPARE-OPERANDS).
   Under eq NaN equals nothing: a fresh key per call (under 4.0 it took
   atomic-equal's key above).

   Every other value has one key, STRINGIFY-KEY-VALUE's.

   Until 2026-12-15 a number keyed as its double rounding compared exactly:
   -0 and xs:float('0.1') were not found by 0 and 0.1 (`eq' says equal),
   and 9007199254740993 was found by 9007199254740992 (`eq' says not)."
  (let* ((v (if (and v (cl-xml-vocabularies/dom:node-p v))
                (if *node-atomizer*
                    (funcall *node-atomizer* v)
                    (cl-xml-vocabularies/dom:string-value v))
                v))
         (num (or (canonical-key-numeric-value v)
                  (car (member (xt:unwrap v) '(:+inf :-inf)))))
         (same-key (%atomic-equal-key v)))
    (cond
      ;; XSLT 4.0: one key, atomic-equal's, for every value but a string
      (same-key (list same-key))
      ;; NaN equals NOTHING under `eq' (XSLT 3.0 §20.2.2), itself
      ;; included — a fresh key per call, which EQUAL never matches.
      ;; Until 2026-09-18 NaN found every NaN-valued node (XSLT30TS key-070
      ;; expects none).
      ((or (and num (cl-xml-vocabularies/xnum:nan-p num))
           (and (null num) (cl-xml-vocabularies/xnum:nan-p (xt:unwrap v))))
       (list (list :nan (gensym))))
      ((null num) (list (stringify-key-value v)))
      ;; 3.1's promotion, bound here: a 4.0 number took the arm above
      (t (let ((class (%numeric-key-class num v))
               (cl-xml-vocabularies/coercion-kernel:*language-version* :3.1))
           (loop for (other exemplar) in '((:decimal 0) (:float 0.0f0) (:double 0.0d0))
                 for promoted = (%key-number
                                 (cl-xml-vocabularies/coercion-kernel:compare-operands num exemplar))
                 collect (if (eq role :index)
                             (list :num other class promoted)
                             (list :num class other promoted))))))))

(defun call-with-key-collation (key thunk)
  "Run THUNK under the collation an xsl:key declaration KEY compares
   its values with (its COLLATION slot, resolved; codepoint when NIL).
   Used by BUILD-KEY-INDEX while indexing and by FN:|key| while looking
   up, so both sides of the index hash the same way. Every xsl:key of
   one name shares one effective collation — CHECK-KEY-COLLATIONS
   (compiler.lisp, XTSE1220) refuses the alternative at compile time —
   so consulting the first declaration is consulting them all."
  (let* ((uri (and key (key-declaration-collation key)))
         (cl-xml-vocabularies/collation:*default-collation*
           (if uri
               (cl-xml-vocabularies/collation:resolve-collation uri)
               cl-xml-vocabularies/collation:*default-collation*)))
    (funcall thunk)))

;;; document-root-of removed 2026-06-12 — this was the double-call-on-
;;; NIL variant that broke fn:key on parameter documents; provenance is
;;; now the model-owned cl-xml-vocabularies/dom:root.

(defun %valid-key-name-p (name)
  "A key name is an EQName, and its prefix must be in scope.

   `Q{uri}local` checked BEFORE any colon logic — as elsewhere in this
   codebase (PARSE-SPACE-TOKEN's own comment names the same
   trap) — because the URI routinely contains its own colon
   (`Q{http://...}local`), which the colon-split below would
   otherwise mistake for the prefix separator and reject as an
   invalid NCName. FN:|KEY| now feeds this an ALREADY-RESOLVED name
   (NAV:RESOLVE-LEXICAL-QNAME, called before BUILD-KEY-INDEX) for
   every prefixed key — without this reordering every one of them
   failed this check, not just the ones actually testing the Q{}
   spelling directly."
  ;; A SYMBOL is a resolved name by construction (phase B: the
  ;; component tables are keyed by identity, and FN:|KEY| interns
  ;; before it asks). There is nothing left to validate — the
  ;; lexical checks below are about TEXT that has not been resolved
  ;; yet, and running them on a symbol's name rejected every key.
  (when (symbolp name) (return-from %valid-key-name-p (and name t)))
  (and (stringp name) (plusp (length name))
       (or (and (> (length name) 2) (string= "Q{" name :end2 2))
           (let ((colon (position #\: name)))
             (if colon
                 (and (%ncname-p (subseq name 0 colon))
                      (%ncname-p (subseq name (1+ colon)))
                      (%resolve-static-prefix (subseq name 0 colon))
                      t)
                 (%ncname-p name))))))

(defun %key-hash-keys (decl items &optional (role :lookup))
  "The index keys ITEMS (a key specifier's value, ROLE :INDEX, or key()'s
   $key-value, ROLE :LOOKUP) stand for under the xsl:key DECL: each item's
   keys, KEY-VALUE-HASH-KEYS (one for most values, one per pair of numeric
   classes for a number) — or, when DECL is composite=\"yes\", keys for the
   whole sequence, (:COMPOSITE k1 k2 ...), one per choice of a key for each
   item. XSLT 3.0 §20.2.2: under a composite key a node is selected when its
   key value and the requested one are equal item by item, the same length —
   so `key('k', tokenize('Hot July brings cooling showers'))' finds the verse
   whose first line tokenizes to exactly that (key-096), not every verse that
   holds one of the words."
  (let ((items (cond ((null items) nil)
                     ((listp items) items)
                     (t (list items)))))
    (cond
      ((and decl (key-declaration-composite-p decl))
       (mapcar (lambda (ks) (cons :composite ks))
               (reduce (lambda (item tails)
                         (loop for k in (key-value-hash-keys item role)
                               nconc (mapcar (lambda (tail) (cons k tail)) tails)))
                       items :from-end t :initial-value (list nil))))
      ;; XSLT 3.0 §20.2.2 backwards-compatible mode: "converted after
      ;; atomization to a sequence of strings, by applying a cast to each
      ;; item … The values are then compared as strings" — so key('k',
      ;; 1.0) finds <item>1</item> (XSLT30TS backwards-038). The flag is
      ;; the key NAME's, every declaration given it by the compiler's
      ;; PROPAGATE-KEY-BACKWARDS (backwards-039/043, mixed modes).
      ((and decl (key-declaration-backwards-p decl))
       (mapcar (lambda (item) (stringify-key-value (fn:|string| item))) items))
      (t (loop for item in items append (key-value-hash-keys item role))))))

(defun %index-key-values (idx decl val node)
  "Index NODE in IDX under the key values VAL of the xsl:key DECL — under
   each index key of each value (%KEY-HASH-KEYS, ROLE :INDEX) — and note,
   the first time a value's FIRST index key is seen, the atomic item it
   stands for (*KEY-INDEX-REPRESENTATIVES*): the value atomized, or its
   string under backwards-compatible mode (`the keys will all be strings').
   A composite key has no single-item representative, and under eq NaN
   equals nothing (XSLT 3.0 §20.2.2), so neither is noted; under XSLT 4.0 a
   NaN key is atomic-equal's, NaN finding NaN, and is noted as any other. Only a number has more than one
   key, and only under 3.1, where fn:map-for-key is not. Out of
   BUILD-KEY-INDEX."
  (let* ((reps (or (gethash idx *key-index-representatives*)
                   (setf (gethash idx *key-index-representatives*) (make-hash-table :test 'equal))))
         (composite (key-declaration-composite-p decl))
         (backwards (key-declaration-backwards-p decl))
         (items (cond ((null val) nil) ((listp val) val) (t (list val)))))
    (if composite
        (dolist (k (%key-hash-keys decl val :index))
          (push node (gethash k idx)))
        (dolist (item items)
          (let ((keys (%key-hash-keys decl (list item) :index)))
            (dolist (k keys)
              (push node (gethash k idx)))
            (let ((k (first keys)))
              (unless (or (and (consp k) (eq (car k) :nan)) (nth-value 1 (gethash k reps)))
                (setf (gethash k reps)
                      (let ((atomic (if (cl-xml-vocabularies/dom:node-p item)
                                        (let ((a (funcall *node-atomizer* item)))
                                          (if (consp a) (first a) a))
                                        item)))
                        (if backwards (fn:|string| atomic) atomic))))))))))

(defun build-key-index (name doc-root)
  "Build the (key-value → nodes) map for key NAME over DOC-ROOT.
   Walks every node in the document; evaluates each xsl:key's USE
   expression on matching nodes and populates the index. Asks the xsl:key
   protocol declared above (KEY-DECLARATION-MATCHES-P, KEY-DECLARATION-VALUE
   …), which the XSLT layer, loaded after this one, answers: until internal record of 2026-12-04
   it looked eleven XSLT and evaluator names up at call time."
  (unless (%valid-key-name-p name)
    (error "err:XTDE1260 — ~s is not a valid key name, or its prefix is ~
            not in scope" name))
  (let* ((stylesheet (xpath-runtime-xslt-stylesheet *xpath-runtime*))
         (idx (make-hash-table :test 'equal))
         (keys-by-name
           (remove-if-not
             (lambda (k) (equal (key-declaration-name k) name))
             (stylesheet-key-declarations stylesheet))))
    (unless keys-by-name
      ;; XTDE1260: naming a key that no xsl:key declares is an ERROR,
      ;; not an empty result. Returning the empty index made
      ;; `key('nosuch', 'x')` answer "no matching nodes", which is the
      ;; same answer a correctly-named key with no matches gives — so
      ;; a typo in a key name was indistinguishable from a document
      ;; that happened not to contain the node, forever.
      (error "err:XTDE1260 — no xsl:key declaration named ~s is in scope"
             name))
    (let ((pattern-env (key-match-environment stylesheet)))
      (call-with-key-collation (first keys-by-name)
       (lambda ()
      ;; The FOCUS of the match pattern and the use expression is the node
      ;; being indexed (XSLT 3.0 §20.2.1 @use-evaluated-with-node: evaluated with the node as the
      ;; context item). The environment's context item says so to path
      ;; steps, but the zero-argument fns — name(), local-name(), string()
      ;; — read the RUNTIME focus, which was still the CALLER's:
      ;; `use="name()"' indexed every node under the name of whatever key()
      ;; was called from (XSLT30TS bug-4501: "" from `/'; SaxonJ-HE 13.0
      ;; finds both Points; found by the Rust tier's ratchet, 2026-09-19).
      ;; One copy of the runtime for the walk; its item set per node.
      (with-xpath-context (:context-item doc-root :context-position 1 :context-size 1)
      (walk-all-nodes
        doc-root
        (lambda (node)
          (setf (xpath-runtime-context-item *xpath-runtime*) node
                ;; ... and the CURRENT item: fn:current `returns the item
                ;; that was the context item at the point where the
                ;; expression was invoked from the XSLT stylesheet' (XSLT 3.0 §20.4.1)
                ;; — the indexed node, not key()'s caller (XSLT30TS key-058:
                ;; `current()/@ref' in a use predicate keyed every target
                ;; under the caller's namespace)
                (xpath-runtime-xslt-current-node *xpath-runtime*) node)
          (dolist (key keys-by-name)
            ;; The MATCH pattern's predicates see the stylesheet's globals
            ;; too — the same environment the use expression gets below.
            ;; Until 2026-09-18 it got none, so `match="a[@code=$p]"` with
            ;; a global $p raised XPST0008 (XSLT30TS key-061 expects 50).
            (when (key-declaration-matches-p key node pattern-env)
              ;; A key's `use` expression is evaluated HERE, while the index
              ;; is built — not from inside the template that called key().
              ;; So nothing carries the stylesheet's globals in, and a `use'
              ;; referencing a global xsl:param raised `unbound variable'.
              ;; Third place this class has appeared: xsl:function bodies
              ;; (which *xslt-global-vars* was created for), key PATTERNS,
              ;; and now key INDEX construction. Each is a context evaluated
              ;; away from its caller, and each had to be given the globals
              ;; separately: KEY-DECLARATION-VALUE gives them, and runs a key
              ;; specifier that is a SEQUENCE CONSTRUCTOR (XSLT 3.0 §20.2.1
              ;; @through-xslt-layer) through the XSLT layer's own evaluator.
              (%index-key-values idx key (key-declaration-value key node stylesheet) node))))
        ;; namespace nodes only when a key's pattern could match one: a
        ;; pattern whose innermost step is not a plain element/attribute
        ;; name test (KEY-DECLARATION-NAMESPACE-NODES-P)
        :namespaces (some #'key-declaration-namespace-nodes-p keys-by-name)))))
      idx)))

(defun walk-all-nodes (root fn &key namespaces)
  "Depth-first walk over ROOT, including attributes. Attributes first
   per element so `<xsl:key match='@id'.../>` picks them up — and, with
   NAMESPACES, each element's namespace nodes too: in XSLT 3.0 a pattern
   can match a namespace node (`match=\"namespace-node()\"'), so a key
   whose pattern can must see them (XSLT30TS key-087/090). Opt-in: an
   element's namespace nodes are made on request, and only a key whose
   pattern is not a plain element/attribute name test can match one."
  (funcall fn root)
  (when (cl-xml-vocabularies/dom:node-p root)
    (dolist (a (cl-xml-vocabularies/dom:attributes root))
      (funcall fn a))
    (when (and namespaces (eq (cl-xml-vocabularies/dom:node-type root) :element))
      (dolist (n (cl-xml-vocabularies/dom:axis-namespace root))
        (funcall fn n)))
    (dolist (c (cl-xml-vocabularies/dom:child-nodes root))
      (walk-all-nodes c fn :namespaces namespaces))))

;;; ===================================================================
;;; fn:document — parse an external XML document
;;; ===================================================================

(defun %uri-argument (u)
  "U as a URI string, for the functions that take one.

   An xs:anyURI IS the type these functions are declared to take, and
   it arrives as a TYPED VALUE wrapping the string — so a bare STRINGP
   test rejects the most correct thing a caller can pass.
   `document(xs:anyURI('a.xml'))` failed with `is not a URI` naming a
   value that is exactly a URI. A node contributes its string value,
   which is the atomization these functions perform on the way in.

   The same shape twice in one function, once per branch, is what let
   it hide: the singleton path and the sequence path each grew their
   own copy of the test.

   Anything else is err:XPTY0004 (internal record of 2026-12-08, decision of 2026-12-08; until then an
   uncoded `is not a URI'): spec:xslt-30#func-document “fn:document”: `If
   $uri-sequence (after atomizing any nodes) contains an item other than an
   atomic value of type xs:string, xs:anyURI, or xs:untypedAtomic then a type
   error is raised [ERR XPTY0004]', and spec:xslt-40#func-document
   “fn:document” the same with `an atomic item of type'. An xs:untypedAtomic
   and an xs:anyURI unwrap to their string here, so the strings this admits
   are exactly those three types' values."
  (let ((v (xt:unwrap u)))
    (cond
      ((stringp v) v)
      ((cl-xml-vocabularies/dom:node-p v)
       (cl-xml-vocabularies/dom:string-value v))
      (t (error "err:XPTY0004 — fn:document: an item of $uri-sequence must be an ~
                 xs:string, xs:anyURI or xs:untypedAtomic (or a node), not ~S" u)))))

(defun %document-fragment (doc fragment)
  "What FRAGMENT, the fragment identifier of a URI given to fn:document,
   selects in DOC: DOC itself when there is none (NIL) or it is empty,
   else a list of nodes. XSLT 3.0 §20.1 reads a fragment \"according to
   the rules for the media type\", and for XML (RFC 7303 §5) a bare name
   is an XPointer SHORTHAND POINTER: the element whose ID it is — found
   the way fn:id finds one, so an ID declared by the DTD, by xml:id or by
   a schema all count. An ID nothing carries selects nothing.

   Every other form — `element(…)', `xpointer(…)', a name that is not an
   NCName — is [ERR XTDE1160]: \"a dynamic error if … the fragment
   identifier does not conform to the rules for fragment identifiers for
   that media type\", and the set recognised is implementation-defined.
   SaxonJ-HE 13.0 draws the line in the same place, and says
   \"is not a valid NCName\" for each."
  (cond ((or (null doc) (null fragment) (zerop (length fragment))) doc)
        ((not (%ncname-p fragment))
         (error "err:XTDE1160 — fn:document: the fragment identifier ~s is not a shorthand ~
                 pointer (an NCName), the only kind recognised"
                fragment))
        (t (let ((found (fn:|id| fragment doc)))
             (if (listp found) found (list found))))))

(defun %document-retrieve (u)
  "The document fn:document retrieves for the URI U, its fragment identifier
   already removed: FN:|doc|'s own read of it (%DOC-OF). XSLT 3.0 §20.1
   fn:document: `Any fragment identifier that is present in the URI reference is
   removed, and the resulting absolute URI is cast to a string and then passed to
   the docFO30 function defined in [Functions and Operators 3.0]. This returns a
   document node.' So doc($u) is document($u), and the document is the one fn:doc's
   policy gives — validated under the stylesheet's imported schemas
   (*SOURCED-DOCUMENT-VALIDATOR*), preprocessed, its URI recorded. Until internal record of 2026-12-06
   this function read through a path of its own: the same parse pool, but filed in
   the execution-scope cache under the file's truename where fn:doc filed it under
   the URI as written, so a file: URI was two documents, and fn:document's, never
   handed to the validator, untyped beside fn:doc's typed one (internal record of 2026-12-06 F2).
   fn:doc now files a local file under its truename (%DOC-IDENTITY-KEY), which is
   what made 'doc02.xml' from a string and the absolute URI a node's base resolved
   it to one document here (XSLT30TS document-0203, 2026-09-25).

   The EMPTY reference is the static base URI resolved (RFC 3986 §5.2.2:
   an empty reference IS its base) — the stylesheet module itself, the
   ordinary case, unless an xml:base stamped another base on the
   expression (`(:static-base-uri URI ir)', a STRING in the runtime's
   slot where the module base is a pathname): `document('')' under
   xml:base=\"baseuri023.xml\" is that file (XSLT30TS base-uri-050). The
   stylesheet module is no document fn:doc retrieves: RESOLVE-AND-PARSE-
   DOCUMENT answers it, as before."
  (let ((stamped (and *xpath-runtime* (xpath-runtime-xslt-base-uri *xpath-runtime*))))
    (when (and (zerop (length u)) (stringp stamped))
      (return-from %document-retrieve (%document-retrieve stamped))))
  ;; a URI this transformation has written is XTDE1500 (XSLT 3.0 §25.2):
  ;; internal record of 2026-11-30
  (refuse-read-of-written-resource u "fn:document")
  (if (zerop (length u))
      (let ((key (documents-by-uri-key u)))
        (or (and *documents-by-uri* (gethash key *documents-by-uri*))
            (let ((doc (preprocess-source-document (resolve-and-parse-document u))))
              (when (and doc *documents-by-uri*)
                (setf (gethash key *documents-by-uri*) doc))
              doc)))
      (%doc-of u)))

(defvar *document-validation-hook* nil
  "Bound by the XSLT transform to (lambda (doc xsd-validation) doc'): DOC as
   fn:document's xsd-validation option asks — \"strict\", \"lax\" or
   \"type Q{uri}local\". spec:xslt-40#func-document “fn:document”: `The effect of requesting
   validation is the same as invoking the document function without
   validation, and then applying the instruction xsl:copy-of to the result,
   with corresponding validation and type options'; that copy and its
   validation are the XSLT layer's (%VALIDATED-SOURCE-DOCUMENT), the
   arrangement *ACCUMULATOR-HOOK* has (X42b, 2026-10-17).")

(defvar *xsd-validation-hook* nil
  "Installed by the XQuery layer (XQ::PARSED-DOCUMENT-XSD-VALIDATED, beside
   the validate expression it reuses): (lambda (doc xsd-validation
   use-xsi-schema-location function) doc') — DOC as fn:doc's and
   fn:parse-xml's xsd-validation option asks, \"strict\", \"lax\" or
   \"type EQName\". spec:fn-40#func-doc “fn:doc”: `The effect of requesting validation is
   the same as invoking the doc function without validation, and then
   applying an XQuery validate expression to the result, with corresponding
   options.' NIL without that layer, and the option is then err:FODC0013
   (%XML-PARSE-UNSUPPORTED). Item 03, 2026-10-20.")

(defvar *xinclude-hook* nil
  "Installed by the XInclude system (XINCLUDE::EXPAND-FOR-FN-OPTION, the
   F&O facade over internal record of 2026-11-25's core): (lambda (doc base-uri function) doc')
   — DOC with its xi:include elements expanded, BASE-URI what its hrefs
   resolve against, FUNCTION naming the door in its errors. The xinclude
   option of fn:doc, fn:doc-available, fn:parse-xml and XSLT's fn:document
   calls it (%EXPAND-XINCLUDE). spec:fn-40#func-parse-xml “fn:parse-xml”:
   `Any xi:include elements are expanded. If there are xi:include elements
   and no XInclude processor is available then a dynamic error is raised'
   — NIL without that system, and the option is then err:FODC0013
   (%REFUSE-UNEXPANDED-XINCLUDE); fn:system-properties' supports-xinclude
   answers whether it is installed (internal record of 2026-11-26, decision of 2026-11-25).")

(defun %document-node-base (node u base-node)
  "The base URI fn:document resolves the reference U against when NODE
   supplies it — $base-node when one was given (BASE-NODE), else the
   node U was read from — or NIL when no node does (the static base
   then applies). XSLT 3.0 §20.1 [ERR XTDE1162]: \"When a URI reference
   is a relative reference, it is a dynamic error if no base URI is
   available to resolve the relative reference. This can arise for
   example when the URI is contained in a node that has no base URI
   (for example a parentless text node), or when the second argument to
   the function is a node that has no base URI\". Both fell back to the
   stylesheet's static base until 2026-10-05 (XSLT30TS error-1162a/b)."
  (let ((base (and node (xt:unwrap (fn:|base-uri| node)))))
    (when (and node (null base) (null (parse-uri-scheme u)))
      (error "err:XTDE1162 — fn:document: the relative reference ~s has no ~
              base URI to resolve against: ~:[the node it was read from~;~
              the $base-node argument~] has none"
             u base-node))
    base))

(defvar *document-failures-ignored* nil
  "Whether fn:document recovers from a failed retrieval by ignoring it.
   spec:xslt-30#func-document “fn:document”: `If an error occurs during
   evaluation of the doc function, the processor may either signal this
   error in the normal way, or may recover by ignoring the failure, in
   which case the failing URI will not contribute any nodes to the result
   of the document function.' NIL, the default, signals; a host binds it
   true to choose the recovery — the XSLT 3.0 test driver does for a case
   declaring <ignore_doc_failure/> (internal record of 2026-11-09 S2). Only the retrieval is
   recovered: the fragment identifier's error (XTDE1160) and a relative
   reference with no base (XTDE1162) are the document function's own.")

(defvar *document-empty-base-resolves-nothing* nil
  "Whether fn:document given an EMPTY second argument answers no nodes, as
   a 1.0 host answers it — XSLT 1.0 §12.1: `the URI reference is resolved
   relative to the base URI of the node in the second argument node-set
   that is first in document order', so an empty node-set has no base and
   resolves no URI (libxslt: count(document('', /foo)) is 0 when the
   source has no foo; WPT df-invalid-base). NIL, the default, keeps this
   engine's reading, which drops the empty argument and resolves against
   the stylesheet's base at every version (internal record of 2026-11-29 S1: 1, where XSLT 3.0
   §20.1's $base-node as node() would make it a type error); the browser
   profile (XSLT:+HOST-PROFILES+' :browser, decision of 2026-11-29) binds it
   true.")

(defun %document-retrieval (thunk)
  "THUNK's document — the doc function's evaluation for one URI — or, when
   *DOCUMENT-FAILURES-IGNORED* and THUNK signals, NIL: no nodes."
  (if *document-failures-ignored*
      (handler-case (funcall thunk)
        (error () nil))
      (funcall thunk)))

(defun %document-read-without-policy (thunk)
  "THUNK's reads made with no sourced-document validation: a call of fn:doc,
   fn:document (or fn:doc-available, fn:parse-xml) that supplied an options map
   (%WITH-OPTIONS-READ-POLICY). Its xsd-validation option governs validation, and its
   absence is skip: spec:fn-40#func-doc “fn:doc”, of xsd-validation, `The effect of
   requesting validation is the same as invoking the doc function without
   validation, and then applying an XQuery validate expression to the result',
   `Default: \"skip\"', `skip No XSD validation takes place' — fn:document's table is
   fn:doc's (spec:xslt-40#func-document “fn:document”, `Default: skip'). So CL's own lax
   policy under the imported schemas (*SOURCED-DOCUMENT-VALIDATOR*) is not applied, as
   it is not to an instruction read that asks none (XSLT::%INSTRUCTION-READ-DOCUMENT):
   filed under a scope of its own and parsed afresh, since that validation annotates the
   parse it is handed where it stands. Until internal record of 2026-12-06 fn:document never met the
   validator at all (internal record of 2026-12-06 F2); routed through fn:doc's read, it met it here too,
   and XSLT40 document-4063 (`{'xsd-validation':'skip'}') counted typed books. Until
   internal record of 2026-12-07 only fn:document's read was bound here: fn:doc with options kept the lax
   policy, and fn:document's strip-space 'none' re-read escaped it."
  (let ((outer *source-document-scope*))
    (let ((*sourced-document-validator* nil)
          (*retrieved-documents* (make-hash-table :test 'equal))
          (*source-document-scope* (lambda () (list :unvalidated (and outer (funcall outer))))))
      (funcall thunk))))

(defun %options-map-supplied-p (opts)
  "Whether the call whose options OPTS are (%XML-PARSE-OPTIONS' plist) supplied an options
   map — any map, the empty one included: OPTS is NIL exactly when it did not (fn:doc's,
   fn:doc-available's and fn:parse-xml's $options absent or (), fn:document's second argument
   absent or a node). The one test of decision of 2026-12-07 (internal record of 2026-12-06 question 1, internal record of 2026-12-07):
   spec:fn-40#func-doc “fn:doc” gives xsd-validation `Default: \"skip\"', and its change note,
   `An implementation may provide configuration options designed to retain
   backwards-compatible behavior when no explicit options are supplied', is what keeps the
   imported schemas' lax policy (decisions of 2026-12-06 and 2026-12-06) for a call with none."
  (and opts t))

(defun %with-options-read-policy (opts fetch)
  "FETCH, a document read with the options OPTS, under the validation policy they give
   it: with an options map supplied (%OPTIONS-MAP-SUPPLIED-P), no sourced-document
   validation (%DOCUMENT-READ-WITHOUT-POLICY), the option's own xsd-validation alone
   deciding (internal record of 2026-12-07); with none, the policy in force (*SOURCED-DOCUMENT-VALIDATOR*).
   Called by FN::%WITH-EXTERNAL-TRUST, the door fn:doc, fn:document, fn:doc-available and
   fn:parse-xml all pass with their options, so every read the call makes — fn:doc's
   nested read, strip-space 'none''s re-read (%APPLY-DOC-OPTIONS), an xi:include's — is
   inside it, and fn:doc($u, $map) and fn:document($u, $map) meet one rule (internal record of 2026-12-07).
   fn:parse-xml never meets the policy (it does not pass RECORD-DOCUMENT-URI); for
   fn:doc-available the answer cannot change, lax never failing a read."
  (if (%options-map-supplied-p opts)
      (%document-read-without-policy fetch)
      (funcall fetch)))

(defun %document-item (item base-node option-base opts)
  "The document (or the fragment of it) fn:document answers for one ITEM
   of $uri-sequence: its URI resolved against BASE-NODE's base (the node
   second argument), else the node ITEM itself is, else OPTION-BASE (the
   base-uri option), else the static base — spec:xslt-40#func-document “fn:document” — the fragment
   identifier removed and then selected (%DOCUMENT-FRAGMENT), and the
   document shaped by its options map OPTS (%DOCUMENT-WITH-OPTIONS). The
   empty reference from a node is that node's own document. Split out of
   FN:|DOCUMENT| by the CC ratchet (X42b, 2026-10-17)."
  (let* ((node (or base-node
                   (and (cl-xml-vocabularies/dom:node-p (xt:unwrap item))
                        (xt:unwrap item))))
         (whole (%uri-argument item))
         (hash (position #\# whole))
         (u (if hash (subseq whole 0 hash) whole))
         (node-base (or (%document-node-base node u base-node) option-base)))
    (%document-fragment
     (if (and node node-base (zerop (length u)))
         (fn:|root| node)
         (let ((target (if node-base (xt:unwrap (fn:|resolve-uri| u node-base)) u)))
           (%document-retrieval
            (lambda ()
              ;; with an options map, read under FN:|DOCUMENT|'s
              ;; %WITH-EXTERNAL-TRUST, which gives the read its policy
              ;; (%WITH-OPTIONS-READ-POLICY: none, internal record of 2026-12-07)
              (if opts
                  (%document-with-options (if (getf opts :dtd-validation)
                                              (%with-dtd-validation target "fn:document"
                                                                    (lambda () (%document-retrieve target))
                                                                    :document)
                                              (%document-retrieve target))
                                          target opts)
                  (%document-retrieve target))))))
     (and hash (subseq whole (1+ hash))))))

(defun fn:|document| (uri &optional (base nil base-supplied-p))
  ;; node-safe: takes a URI/string argument; the node
  ;; protocol appears only to PRODUCE or to accept a node as a
  ;; convenience whose atomization is the same string.
  "fn:document($uri-sequence, $base-node?) => node()*

   M7 subset: accept a single URI string (or one cast from a node)
   and retrieve it as fn:doc does (%DOCUMENT-RETRIEVE). Relative URIs
   resolve against the runtime's xslt-base-uri. Missing files raise FODC0002.

   Per XSLT 1.0/2.0 §12.1, document('') refers to the principal
   stylesheet module — i.e. the stylesheet's own source document.
   We resolve it via the xpath-runtime's xslt-stylesheet pointer
   (populated at compile time with the parsed stylesheet root)."
  ;; the second argument's type, at the level in force (internal record of 2026-12-08,
  ;; decision of 2026-12-07): refused before any URI is read, and before an options
  ;; map is (a map is a 4.0 region's only: internal record of 2026-12-08, decision of 2026-12-08)
  (when base-supplied-p
    (%document-second-argument base))
  (let* ((items (cond ((null uri) nil)
                      ;; an empty base node-set resolves no URI, for a 1.0
                      ;; host (*DOCUMENT-EMPTY-BASE-RESOLVES-NOTHING*)
                      ((and base-supplied-p (null base) *document-empty-base-resolves-nothing*) nil)
                      ((listp uri) uri)
                      (t (list uri))))
         ;; $base-node: XSLT 3.0 §20.1 "relative URI references are resolved
         ;; against the base URI of this node" — for EVERY item, in
         ;; place of each node's own. Ignored until 2026-09-24, so
         ;; XSLT30TS id-001's `document('#b', /)' read the STYLESHEET
         ;; (the empty reference's default) instead of the source.
         (second-arg (xt:unwrap (if (consp base) (car base) base)))
         (base-node (and second-arg (cl-xml-vocabularies/dom:node-p second-arg) second-arg))
         ;; spec:xslt-40#func-document “fn:document”: `The second argument, if present, may be either
         ;; a node, or an options map' — fn:doc's options with base-uri
         ;; and schema, read by their one reader (X42b, 2026-10-17)
         (opts (and (xm:xdm-map-p second-arg)
                    (%xml-parse-options second-arg "fn:document" :xslt-document t)))
         (option-base (getf opts :base-uri)))
    (when (getf opts :unsupported)
      (error "err:FODC0013 — fn:document: ~a" (getf opts :unsupported)))
    ;; PREPROCESSED like every other source tree (XSLT 3.0 §4.4 lists
    ;; `document' by name). This function resolves directly rather than
    ;; through FN:|DOC|, so it needs the call of its own; FN:|DOC| does
    ;; it on entry to the execution-scope cache.
    ;;
    ;; A URI found IN A NODE resolves "against the base URI of the node
    ;; that contained it" (XSLT 3.0 §20.1), not the stylesheet's: until
    ;; 2026-09-23 every URI went to the static base, so XSLT30TS
    ;; resolve-uri-011 — a filename read out of a document two
    ;; directories down — raised FODC0002 where the catalogue and
    ;; SaxonJ-HE 13.0 find the file (found by the Rust tier, which was
    ;; right first). The EMPTY reference from a node is that node's own
    ;; document: resolving "" answers the base URI itself (RFC 3986
    ;; §5.2), and the same URI is the same document (F&O 3.1 §9.1.1) —
    ;; document-1102's `<a/>' answered 0 bodies here only because the
    ;; stylesheet it wrongly read has none either.
    ;;
    ;; A FRAGMENT IDENTIFIER is removed before the document is fetched —
    ;; XSLT 3.0 §20.1: "Any fragment identifier that is present in the URI
    ;; reference is removed" — so `doc15.xml#frag1' and `…#frag2' are ONE
    ;; document (XSLT30TS document-1503); until 2026-09-24 the whole
    ;; reference went to the file system and failed FODC0002. The
    ;; fragment then selects within it (%DOCUMENT-FRAGMENT).
    ;; Read under trust-external (%WITH-EXTERNAL-TRUST, 2026-10-20): XSLT
    ;; 4.0 spec:xslt-40#func-document “fn:document”'s option, `false by default', so an absent one is false
    ;; under 4.0 and a needed external resource is err:FODC0016 — under
    ;; 3.1 fn:doc's err:FODC0002, the resource that cannot be retrieved
    ;; (EXTERNAL-REFUSAL-CODE; internal record of 2026-12-01)
    (let ((docs (%with-external-trust
                 opts "fn:document"
                 (lambda ()
                   (mapcar (lambda (item) (%document-item item base-node option-base opts))
                           items))
                 :code-30 "FODC0002")))
      ;; XSLT 3.0 §20.1: "The sequence of nodes returned by the function
      ;; is in document order, with no duplicates." The same URI twice
      ;; is the same document node (%DOCUMENT-RETRIEVE's cache), once
      ;; (XSLT30TS document-0115, `doc02.xml' named both literally and
      ;; through $ea).
      (setf docs (cl-xml-vocabularies/dom:sort-into-document-order
                  (loop for d in docs
                        if (listp d) append d
                        else collect d)))
      (cond
        ((null docs) nil)
        ((null (cdr docs)) (car docs))
        (t docs)))))

(defvar *static-stylesheet-document* nil
  "The stylesheet's own parsed document DURING the XSLT static pass.

   Bound by compile-stylesheet around the use-when / shadow-attribute
   pass. That pass evaluates real XPath before any xslt-stylesheet
   struct exists, so the ordinary route to the stylesheet document
   (the runtime's compiled-stylesheet pointer) is necessarily empty
   there. This is the same document, made reachable early.")

(defgeneric stylesheet-document (stylesheet)
  (:documentation
   "STYLESHEET's own parsed document, or NIL: the XSLT layer, which loads
    after this one, defines the method for its XSLT-STYLESHEET (internal record of 2026-12-04,
    decision of 2026-12-04; until then its accessor was looked up by name).")
  (:method ((stylesheet t)) nil))

(defun stylesheet-source-document ()
  "Return the parsed stylesheet document from the xpath-runtime, or
   NIL if none is available. Thin reflective accessor used by
   fn:document('') and, via RESOLVE-AND-PARSE-DOCUMENT, by fn:doc('').
   The stylesheet answers through STYLESHEET-DOCUMENT, declared above and
   given its method by the xslt layer, which loads after this one.

   *STATIC-STYLESHEET-DOCUMENT* is consulted FIRST because the static
   pass — use-when and shadow attributes — runs inside
   compile-stylesheet, BEFORE the xslt-stylesheet struct this would
   otherwise read from has been built. Without it a shadow attribute
   containing doc('') saw an empty sequence and produced \"\", and
   because the empty string is a perfectly good AVT result the wrong
   value was applied silently (XSLT30TS package-version-011)."
  (or *static-stylesheet-document*
      (let* ((rt *xpath-runtime*)
             (ss (and rt (xpath-runtime-xslt-stylesheet rt))))
        (and ss (stylesheet-document ss)))))

(defun %unparsed-entity (entity-name node code function)
  "The (NAME SYSTEM PUBLIC) entry of ENTITY-NAME among the unparsed
   entities of NODE's document, or NIL — XSLT 3.0 §20.4.2/§20.4.3 over
   the XDM accessors dm:unparsed-entity-system-id / -public-id. NODE must
   be a node (XPTY0004) in a tree whose root is a DOCUMENT node (CODE,
   XTDE1370 or XTDE1380 by FUNCTION)."
  (let ((n (xt:unwrap node)))
    ;; An ABSENT context item (the one-argument form with no focus) is
    ;; the same error as a non-document root: XSLT 3.0 §20.4.2 allows XPDY0002
    ;; there (\"may be raised\"), and SaxonJ-HE 13.0 and the catalogue
    ;; (XSLT30TS error-1370a / error-1380a) answer the specific code.
    (when (eq n :absent)
      (error "err:~a — fn:~a: there is no context node" code function))
    (unless (cl-xml-vocabularies/dom:node-p n)
      (coded-error "err:XPTY0004 — fn:~a: the context item or $doc is not a node" function))
    (let ((root (cl-xml-vocabularies/dom:root n)))
      (unless (and root (eq (cl-xml-vocabularies/dom:node-type root) :document))
        (error "err:~a — fn:~a: the node is in a tree whose root is not a document node"
               code function))
      (find (to-xpath-string entity-name)
            (cl-xml-vocabularies/dom:unparsed-entities root)
            :key #'first :test #'string=))))

(defun fn:|unparsed-entity-uri| (entity-name &optional (node (if (focus-present-p) (focus-item) :absent)))
  "fn:unparsed-entity-uri($entity-name as xs:string, $doc as node()?) =>
   xs:anyURI (XSLT 3.0 §20.4.2): the SYSTEM identifier of the unparsed
   entity ENTITY-NAME in NODE's document — absolute, resolved when the DTD
   was read — or the zero-length xs:anyURI when there is none. The
   one-argument form takes the context item. Until 2026-09-24 neither the
   function nor unparsed entities existed here: XPST0017, and a DTD
   declaring one was refused by the parser."
  (xt:make-typed-value
   :type :anyuri
   :value (or (second (%unparsed-entity entity-name node "XTDE1370" "unparsed-entity-uri")) "")))

(defun fn:|unparsed-entity-public-id| (entity-name &optional (node (if (focus-present-p) (focus-item) :absent)))
  "fn:unparsed-entity-public-id($entity-name as xs:string, $doc as
   node()?) => xs:string (XSLT 3.0 §20.4.3): the PUBLIC identifier of the
   unparsed entity ENTITY-NAME in NODE's document, or the zero-length
   string when there is no such entity or it has none."
  (or (third (%unparsed-entity entity-name node "XTDE1380" "unparsed-entity-public-id")) ""))

(defun %document-path (uri)
  "The file-system path the non-empty URI names: merged against the
   runtime's xslt-base-uri when it is relative, else read as it stands —
   once DOM:*TRUST-LOCAL-FILES* admits it (REFUSE-UNTRUSTED-FILE: FODC0016
   otherwise, before the file is probed; internal record of 2026-11-09). Every caller is about
   to touch the path: RESOLVE-AND-PARSE-DOCUMENT, fn:document's cache key,
   dtd-validation's re-parse. A file: URI or a network-path reference
   (//host/…) is read only when its authority names this machine
   (LOCAL-FILE-URI-PATH: FODC0002 otherwise, fn:doc's code for a resource
   that cannot be retrieved); until then //host/p was read as the local
   /host/p."
  (refuse-untrusted-file
   (if (or (and (>= (length uri) 5) (string-equal "file:" uri :end2 5))
           (network-path-reference-p uri))
       (local-file-uri-path uri "FODC0002" "document retrieval (fn:doc, fn:document)")
       (refuse-network-path
        (let ((base (static-base-local-path)))
          (if (and base
                   (not (search ":" uri))
                   (not (char= (char uri 0) #\/)))
              (merge-pathnames uri base)
              (pathname uri)))
        "FODC0002" "document retrieval (fn:doc, fn:document)"))
   "document retrieval (fn:doc, fn:document)"))

(defun %refuse-unread-scheme (uri)
  "FODC0002 for a URI with a scheme other than file: that no resolver
   answered — F&O 3.1 §14.6.1: \"a dynamic error is raised [err:FODC0002]\"
   when the resource cannot be retrieved. Said as what happened: this
   processor reads files, and what a registered resolver or scheme handler
   answers; it does not fetch http:, https: or any other scheme itself.
   Until 2026-10-06 such a URI fell through to the file path and the
   message showed it as one — `resolved to https:/www.…', one slash lost
   to pathname parsing (XSLT30TS evaluate-048, error-1160a). A one-letter
   prefix is a drive letter, not a scheme."
  (let ((scheme (parse-uri-scheme uri)))
    (when (and scheme (> (length scheme) 1) (string/= scheme "file"))
      (if (find-uri-scheme-handler scheme)
          (error "err:FODC0002 — cannot retrieve ~S: the ~A: scheme handler found nothing there"
                 uri scheme)
          (error "err:FODC0002 — cannot retrieve ~S: ~A: URIs are not retrieved here (files, and what a registered resolver or scheme handler answers, are)"
                 uri scheme)))))

(defun %resolver-document (uri)
  "The document the runtime's :DOCUMENT-RESOLVER answers for URI, or NIL
   when there is none or it declines — the FIRST source
   RESOLVE-AND-PARSE-DOCUMENT reads URI from. One function for that fetch
   and for the dtd-validation door (%DTD-RESOURCE-HOW), so the door asks
   the resolver what, and when, the fetch asks it: until internal record of 2026-12-01 the door
   read an existing file first, and a URI a resolver and a file both
   answered was judged as the file and returned from the resolver
   (decision of 2026-11-29). THE DOOR (internal record of 2026-11-19, decision of 2026-11-19): a foreign document
   the resolver answers is admitted — one piece copy a document — and the
   caller gets its own nodes back at the exits (ORIGIN-VALUE)."
  (let ((resolver (and *xpath-runtime* (xpath-runtime-document-resolver *xpath-runtime*))))
    (and resolver (cl-xml-vocabularies/dom:admit-value (funcall resolver uri)))))

(defun resolve-and-parse-document (uri)
  "Resolve URI against the runtime's xslt-base-uri (if relative) and
   parse as XML. Returns a document node — the scaffold reader's, or
   whatever navigator-backed node the resolver answers.

   Empty URI is the XSLT 1.0/2.0 §12.1 self-reference idiom and
   returns the parsed stylesheet document. Returns NIL when no
   stylesheet is available — matches Saxon's behaviour for the
   degenerate case of fn:document('') called outside an xslt
   transform context.

   Resolution order:

     1. Empty URI → stylesheet self-reference (always first).
     2. Runtime's :DOCUMENT-RESOLVER, if bound. The hook is a
        function (URI → document node or NIL); a NIL return falls
        through to step 3. This is how cl-archive-xpath plugs
        in-memory archive parts under doc() without touching the
        filesystem. A foreign document it answers (cxml-stp's, say)
        is admitted (NAV:ADMIT-VALUE): the evaluator holds the copy,
        and the caller receives its own nodes back (NAV:ORIGIN-VALUE).
     3. Default file-system resolution: merge against the
        xslt-base-uri and parse with the scaffold reader
        (PARSE-FILE-WITH-BASE-URI)."
  (cond
    ((or (null uri) (zerop (length uri)))
     (stylesheet-source-document))
    ;; The same URI answers with the SAME document node for the rest of
    ;; this transformation (F&O 3.1 §9.1.1's determinism) — see
    ;; *RETRIEVED-DOCUMENTS*.
    ;; Keyed as fn:doc's cache is (%DOC-CACHE-KEY): a relative URI by
    ;; the path it resolves to, so two modules' `data.xml' stay two.
    ((and *retrieved-documents* (gethash (%doc-cache-key uri) *retrieved-documents*)))
    (t
     ;; the resolver first, asked as the dtd-validation door asks it
     ;; (%RESOLVER-DOCUMENT, internal record of 2026-12-01)
     (let ((from-resolver (%resolver-document uri)))
       (when from-resolver
         (when *retrieved-documents*
           (setf (gethash (%doc-cache-key uri) *retrieved-documents*) from-resolver))
         (return-from resolve-and-parse-document from-resolver)))
     (%refuse-unread-scheme uri)
     (let ((path (%document-path uri)))
       (unless (probe-file path)
         ;; F&O 3.1 §9.1.1: "a dynamic error is raised [err:FODC0002]"
         ;; when the identified resource cannot be retrieved.
         ;; error-FODC0002a's `document('note.xml')` on a genuinely
         ;; absent file is the corpus case; this site had no code at
         ;; all, only a message.
         ;; Not `fn:document:' — fn:doc reaches this door too.
         (error "err:FODC0002 — cannot open ~S (resolved to ~A)"
                uri path))
       (let ((parsed (cl-xml-vocabularies/dom:parse-file-with-base-uri path)))
         (when *retrieved-documents*
           (setf (gethash (%doc-cache-key uri) *retrieved-documents*) parsed))
         parsed)))))

;;; ===================================================================
;;; Atomization + node metadata
;;; ===================================================================

(defun untyped-node-atomic (node s)
  "The typed value of NODE, an unannotated node whose content is the
   string S: xs:untypedAtomic for an element, attribute, text or document
   node, but xs:STRING — S itself — for a comment, a processing
   instruction or a namespace node. XDM 3.1 §6.5.2 and XDM 3.1 §6.6.2: a
   PI's and a comment's typed-value accessor \"Returns the value of the
   content property as a xs:string\"; XDM 3.1 §6.4.2: a namespace node's
   \"the value of the uri property as an xs:string\". Until 2026-09-29 every kind was
   untypedAtomic, so `data(//comment()) instance of xs:string' was false
   (XSLT30TS accessor-026).

   The one rule behind both node → atomic doors, FN:|data| and ATOMIZE."
  (if (member (cl-xml-vocabularies/dom:node-type node)
              '(:comment :processing-instruction :namespace))
      s
      (xt:make-typed-value :type :untypedatomic :value s)))

(defun %data-of-array (array)
  "FN:|data| of ARRAY: its members atomized member-wise, recursively, the
   results concatenated (XPath 3.1 §2.4.2 Atomization). The pending items
   are a stack on the heap — an array's members, a carrier's items, pushed
   so they are atomized in order — and only what is neither an array nor
   a carrier goes to FN:|data| itself: until internal record of 2026-11-28 (decision of 2026-11-27) the
   arm called FN:|data| a member, a frame a level, and 21,172 nested
   arrays ended the image."
  (let* ((head (list nil)) (tail head)
         (pending (coerce array 'list)))
    (loop while pending
          do (let ((x (pop pending)))
               (cond ((and (vectorp x) (not (stringp x)))
                      (setf pending (nconc (coerce x 'list) pending)))
                     ((and x (not (stringp x)) (not (numberp x))
                           (not (cl-xml-vocabularies/dom:node-p x))
                           (not (xm:xdm-map-p x))
                           (not (cl-xml-vocabularies/fn::xpath-function-item-p x))
                           (seq:sequence-carrier-p x))
                      (setf pending (append (seq:materialize x) pending)))
                     (t (let ((piece (%splice-atomized (fn:|data| x))))
                          (when piece
                            (setf (cdr tail) piece
                                  tail (last piece))))))))
    (cdr head)))

(defun fn:|data| (&optional (item (focus-item-required)))
  "fn:data($arg?) => xs:anyAtomicType*
   Atomizes nodes to their string value. 0-arg form is fn:data(.)
   (XPath 3.1) — context default in the signature per the
   focus-item-required convention (err:XPDY0002 when absent)."
  (cond
    ((null item) nil)
    ((stringp item) item)
    ((numberp item) item)
    ((cl-xml-vocabularies/dom:node-p item)
     ;; The SECOND node→atomic path. ATOMIZE's docstring calls itself
     ;; "the single point where node → atomic conversion happens";
     ;; this is not it, and the code graph counts 53 callers of
     ;; string-value against 5 of atomize. Schema-aware slice 4 makes
     ;; it at least AGREE with atomize: typed-value-of first, so an
     ;; annotated node's typed value survives fn:data; the bare-string
     ;; default wraps as untypedAtomic exactly as before.
     (let ((v (cl-xml-vocabularies/dom:typed-value-of item)))
       (cond
         ;; A nilled, validated node's typed value is the empty
         ;; sequence (XDM §5.14) — NIL here, which the CONSP branch
         ;; below must SPLICE OUT of a surrounding sequence rather
         ;; than leave as a literal NIL list element, hence the
         ;; WHEN-COLLECT there rather than a plain MAPCAR.
         ((eq v :empty-typed-value) nil)
         ((stringp v) (untyped-node-atomic item v))
         (t v))))
    ;; ARRAYS atomize member-wise, recursively, and the members'
    ;; results CONCATENATE (XPath 3.1 §2.4.2 atomization; F&O fn:data).
    ;; `data([[1,2],[3,4],[]])` is 1,2,3,4 — QT3 fn/data.xml fn-data-2
    ;; through fn-data-6, all of which this function returned the ARRAY
    ;; for until 2026-08-27, because it had no array arm at all and
    ;; they fell to the `(t item)` default.
    ;;
    ;; The rule already existed one file over: ATOMIZE-TO-SEQUENCE in
    ;; fn/sequences.lisp flattens arrays for the aggregate functions
    ;; (fn:sum, fn:avg, fn:min, fn:max). Two atomizers, one of which
    ;; knew about arrays — the door shape this file's own docstring
    ;; warns about two paragraphs up ("the SECOND node→atomic path").
    ;; They are not merged here because they answer different
    ;; questions: this one does node→typed-value and raises FOTY0013,
    ;; that one is a pure sequence flattener over already-atomic input.
    ((and (vectorp item) (not (stringp item)))
     (%data-of-array item))
    ;; MAPS and other function items are not atomizable — err:FOTY0013.
    ;; An array IS a function item in 3.1 and is handled above, first,
    ;; because atomization gives it its own rule. QT3 fn-data-7
    ;; (`data([[1,2],[3,4],[5,6],[map{1:2}]])`) is the case that pins
    ;; the ordering: the arrays flatten, the map inside one of them
    ;; still raises.
    ((xm:xdm-map-p item)
     (error "err:FOTY0013 — cannot atomize a map"))
    ((cl-xml-vocabularies/fn::xpath-function-item-p item)
     (error "err:FOTY0013 — cannot atomize a function item"))
    ;; A sequence in any carrier (SEQ:SEQUENCE-CARRIER-P) — an array's
    ;; member `[1 to 3]' is a range, returned whole as one "atomic" until
    ;; 2026-10-08, so count(data([1 to 3])) was 1.
    ((seq:sequence-carrier-p item)
     (loop for i in (seq:materialize item) nconc (%splice-atomized (fn:|data| i))))
    ;; A GNODE that is not an XNode — a JNode (spec:fn-40#func-data “fn:data”:
    ;; "If the item is a JNode, the atomized value of its jvalue
    ;; property is appended to the result sequence"). Its TYPED-VALUE-OF
    ;; is that atomized value already (src/fn/fn40.lisp). Last, after
    ;; every common case: NAV:GNODE-P is the JNode design's one door
    ;; (src/dom/jnode.lisp), and a 3.1 run never holds a JNode.
    ((cl-xml-vocabularies/dom:gnode-p item t) (cl-xml-vocabularies/dom:typed-value-of item))
    (t item)))

(defun %splice-atomized (v)
  "One item's atomization result as a LIST, ready to concatenate.
   NIL splices out (the empty sequence — a nilled node's typed value,
   or an empty array); a list splices in (an array's members, or a
   multi-valued typed value); anything else is one item.

   Sequence concatenation, spelled once: the CONSP arm used to
   `when v collect v`, which dropped NIL correctly but NESTED a
   member that atomized to several items."
  (cond ((null v) nil)
        ((listp v) (copy-list v))
        (t (list v))))

;;; Note: name/local-name/namespace-uri/node-name default their argument
;;; to the context item (XPath 2.0 F&O §2.3). When called with no arg
;;; AND no focus, that's err:XPDY0002. The earlier implementation
;;; silently returned "" for the no-arg case, which made e.g.
;;; `group-by="local-name()"` evaluate to "" for every item and
;;; collapsed every for-each-group into a single bucket.
;;;
;;; Second trap: XPath path expressions produce sequences (CL lists)
;;; even for singletons, so `local-name(..)` arrives as a one-element
;;; list rather than a bare node. Unwrap via %node-arg.
;;;
;;; Binding convention: the context default lives in the LAMBDA LIST
;;; (`&optional (node (focus-item-required))`), not in a body branch
;;; gated by node-supplied-p. CL evaluates an &optional default only
;;; when the argument is omitted, so an explicit () still arrives as
;;; NIL and yields "" — identical semantics, minus the supplied-p flag.
;;; The payoff is literacy: the focus dependency is visible in the
;;; signature (and to cg:), instead of hidden in the body. This is the
;;; surface layer; the DOM accessors it delegates to take their node
;;; explicitly. The XPDY0002 label is recovered from the call stack by
;;; ensure-focus (runtime.lisp) — no per-function label is passed, so
;;; it can't drift. (See narrative/code-topic-context-2026-07.)

(defun %node-arg (v)
  "Coerce an XPath result (singleton list, bare node, or empty) to a
   bare node or NIL. Anything else (non-node value, non-singleton
   sequence) is passed through — callers decide what to do."
  (cond
    ((null v) nil)
    ((and (consp v) (null (cdr v))) (car v))
    (t v)))

(defmacro define-node-string-accessor (fn-sym accessor)
  "Define FN-SYM (a fn: node string-accessor) as a context-defaulting
   surface function: $arg defaults to the context item (err:XPDY0002
   via focus-item-required if the focus is absent), a singleton path
   result is unwrapped via %node-arg, and the result is (ACCESSOR node)
   or the empty string.

   Prescribed, not decorative: name / local-name / namespace-uri are
   three identical bodies differing only by name and accessor — the
   definition-shaped repetition a defining macro exists for. THIN: it
   removes the boilerplate; focus-item-required, %node-arg and the dom:
   accessor (all functions) do the work. See the @macro block below and
   the macro deep-dive in narrative/code-topic-context-2026-07."
  `(defun ,fn-sym (&optional (node (focus-item-required)))
     ,(format nil "fn:~A($arg as node()?). $arg defaults to the context ~
                   item (err:XPDY0002 when the focus is absent); an ~
                   absent or non-node $arg yields the empty string."
              (symbol-name fn-sym))
     (let ((n (%node-arg node)))
       (if (and n (cl-xml-vocabularies/dom:node-p n))
           (or (,accessor n) "")
           ""))))

#|@macro define-node-string-accessor
  why       leverage: emits the identical name/local-name/namespace-uri
            defun from a 1-line spec (codegen — a function can't emit a
            defun). The label-drift correctness win moved DOWN into
            ensure-focus (the label is now stack-recovered), so this
            macro is leverage-only: it earns its keep on de-duping 3×
            6-line bodies, and would be borderline below ~3 edges.
  sites     2 — fn:|name| fn:|local-name| (fn:|namespace-uri| left
            2026-09-25: it returns xs:anyURI, not a string)
            (cg can't see macro sites — logged gap; count by grep)
  thin-over focus-item-required · %node-arg · dom:* — all functions
  verdict   KEEP (leverage). Weaker than when it also enforced the label
            invariant — revisit if the family shrinks.
|#

(define-node-string-accessor fn:|name|          cl-xml-vocabularies/dom:qualified-name)
(define-node-string-accessor fn:|local-name|    cl-xml-vocabularies/dom:local-name)
(defun fn:|namespace-uri| (&optional (node (focus-item-required)))
  "fn:namespace-uri($arg as node()?) => xs:anyURI. $arg defaults to the
   context item (err:XPDY0002 when the focus is absent); an absent or
   non-node $arg, or a node with no namespace, yields the zero-length
   xs:anyURI.

   Its own definition, out of DEFINE-NODE-STRING-ACCESSOR, because the
   type differs: F&O 3.1 §13.3 returns xs:ANYURI, where fn:name and
   fn:local-name return xs:string. Until 2026-09-25 it came from the
   macro as a string, and `namespace-uri(.) instance of xs:anyURI' was
   false (SaxonJ-HE 13.0: true; found by the Rust tier's step 39, p41
   nsu06). Tagged as FN:|base-uri| tags its answer; xt:unwrap strips it
   for every caller that only wants the string."
  (let ((n (%node-arg node)))
    (xt:make-typed-value
     :type :anyuri
     :value (if (and n (cl-xml-vocabularies/dom:node-p n))
                (or (cl-xml-vocabularies/dom:namespace-uri n) "")
                ""))))

(defun fn:|node-name| (&optional (node (focus-item-required)))
  "fn:node-name($arg as node()?) => xs:QName?. Defaults to context item.

   Returns the expanded-QName (namespace URI + local name) of NODE,
   or the empty sequence when NODE is absent or has no name
   (document nodes, text nodes, comment nodes).

   Per XDM §5.10 (dm:node-name): element and attribute nodes have expanded-QNames;
   processing-instructions have local-name only (namespace URI is '');
   everything else returns empty."
  (let ((node (%node-arg node)))
    (cond
      ((null node) nil)
      ((not (cl-xml-vocabularies/dom:node-p node)) nil)
      (t
       (let ((kind (cl-xml-vocabularies/dom:node-type node)))
       (case kind
         ;; The QName carries the node's PREFIX too — part of its
         ;; lexical form, not its identity (XDM 3.1 §3.3.3), so
         ;; string(node-name(x:q)) is `x:q'. Until 2026-09-25 it was built
         ;; without one and answered `q' (SaxonJ-HE 13.0: `x:q'; found by
         ;; the Rust tier's step 39, p41 qn01).
         ((:element :attribute)
          (let* ((qn (cl-xml-vocabularies/dom:qualified-name node))
                 (colon (and (stringp qn) (position #\: qn))))
            (make-xpath-qname
              (or (cl-xml-vocabularies/dom:namespace-uri node) "")
              (or (cl-xml-vocabularies/dom:local-name node) "")
              (if colon (subseq qn 0 colon) ""))))
         (:processing-instruction
          (make-xpath-qname "" (or (cl-xml-vocabularies/dom:local-name node)
                                    "")))
         ;; XDM 3.1 §6.4.2, dm:node-name of a namespace node: `If the prefix
         ;; is not empty, returns an xs:QName with the value of the prefix
         ;; property in the local-name and an empty namespace name,
         ;; otherwise returns the empty sequence.' Empty for every
         ;; namespace node until 2026-10-06 (XSLT30TS accessor-001/003).
         (:namespace
          (let ((prefix (cl-xml-vocabularies/dom:local-name node)))
            (and prefix (plusp (length prefix)) (make-xpath-qname "" prefix))))
         (t nil)))))))

(defun %in-scope-namespace-uri (prefix element)
  "The namespace URI, a STRING, bound to PREFIX in the in-scope namespaces
   of ELEMENT — an empty or absent prefix meaning the default namespace —
   or NIL when no binding exists. FN:|NAMESPACE-URI-FOR-PREFIX|'s answer
   before it is typed, and FN:|RESOLVE-QNAME|'s lookup.

   The other half of fn:in-scope-prefixes, and it carried the same
   defect for the same reason: it walked the ancestor chain looking for
   `xmlns[:prefix]` ATTRIBUTES, which cxml-stp does not represent as
   attributes at all, so every call answered the empty sequence. Both
   now read the one navigator accessor, so the two functions cannot
   disagree about what is in scope."
  (cond
    ((null element) nil)
    ((not (cl-xml-vocabularies/dom:node-p element)) nil)
    (t
     ;; The derived XDM scope (namespace-reflection-2026-08): xml is
     ;; already in it (no special case), and the xmlns=""
     ;; undeclaration is the +NO-NAMESPACE+ value — for which this
     ;; function must answer the EMPTY SEQUENCE, a distinction the
     ;; raw alist could not represent (its ("" . "") entry made this
     ;; function answer the empty STRING, indistinguishable from a
     ;; real binding to "").
     (let* ((psym (cl-xml-vocabularies/dom:xmlns-prefix-symbol
                   (or prefix "")))
            (entry (assoc psym
                          (cl-xml-vocabularies/dom:xdm-namespace-bindings
                           element)
                          :test #'eq)))
       (and entry (stringp (cdr entry)) (cdr entry))))))

(defun fn:|namespace-uri-for-prefix| (prefix element)
  "fn:namespace-uri-for-prefix($prefix, $element) => xs:anyURI? — F&O 3.1
   §10.2.5: the URI %IN-SCOPE-NAMESPACE-URI finds, as the xs:anyURI the
   signature declares. Until 2026-10-08 it was a plain xs:string, so a map
   of these values was no map(xs:string, xs:anyURI) — map members get no
   function conversion (QT3 analyzeString-028).

   PREFIX is the converted argument (internal record of 2026-11-09 S2): an xs:string under 3.1,
   and under 4.0 an xs:NCName or the enum('') string, its declared type
   (xs:NCName | enum(''))? read at the door — so it is unwrapped here."
  ;; below 4.0 a prefix is an xs:string, and one with whitespace at an edge is
  ;; no prefix in scope: it is answered as the trimmed one is, or "" (internal record of 2026-12-03)
  (let ((text (and prefix (xt:unwrap prefix))))
    (when (and (stringp text) (string/= text (string-trim '(#\Space #\Tab #\Newline #\Return) text)))
      (cl-xml-vocabularies/dom:note-conformance :prefix-with-whitespace)))
  (let ((uri (%in-scope-namespace-uri (and prefix (xt:unwrap prefix)) element)))
    (and uri (xt:make-typed-value :type :anyuri :value uri))))

(defun fn:|resolve-QName| (qname-string element)
  "fn:resolve-QName($qname-string, $element) => xs:QName?

   Parse QNAME-STRING (optionally `prefix:local` or bare `local`) and
   resolve its prefix against ELEMENT's in-scope namespaces, returning
   an XPATH-QNAME value. Empty input → empty sequence.

   F&O 3.1 §10.1.1's two error conditions, neither of which this
   enforced until 2026-09-13 (found from the Swift port, which raises
   both — narrative/cl-fn-deviations-2026-09.md):

   * FOCA0002 when the string is not the lexical form of a QName.
   * FONS0004 when the PREFIX has no binding on ELEMENT. An UNPREFIXED
     name is a different case: it takes the default namespace, and
     `absent' when the element declares none. Returning no-namespace for
     an unbound PREFIX — which is what the old `(or … \"\")' did — turns
     a stylesheet's typo into a name in no namespace."
  (cond
    ((null qname-string) nil)
    ((equal qname-string "") nil)
    (t
     (let* ((s (if (stringp qname-string) qname-string
                   (princ-to-string qname-string)))
            (colon (position #\: s))
            (prefix (if colon (subseq s 0 colon) ""))
            (local  (if colon (subseq s (1+ colon)) s))
            (bound (%in-scope-namespace-uri prefix element)))
       (unless (and (%ncname-p local)
                    (or (zerop (length prefix)) (%ncname-p prefix)))
         (error "FOCA0002: fn:resolve-QName: ~S is not a valid lexical QName" s))
       (when (and (plusp (length prefix)) (null bound))
         (error "err:FONS0004 — fn:resolve-QName: no namespace is bound to the ~
                 prefix ~S on this element"
                prefix))
       (make-xpath-qname (or bound "") local prefix)))))

;;; ===================================================================
;;; QName constructor + accessors
;;; ===================================================================

(defparameter +xqt-errors-uri+ "http://www.w3.org/2005/xqt-errors"
  "Namespace of every W3C-defined error code.")

(defstruct (xpath-qname
             (:constructor make-xpath-qname (namespace local-name &optional prefix)))
  "XPath QName. An XDM QName is a TRIPLE — prefix, namespace URI,
   local part — not a pair. The prefix was missing here, so it was
   discarded at construction and `xs:QName('fn:local-name') cast as
   xs:string` returned \"local-name\": the lexical form of a QName
   includes its prefix.

   The prefix carries no identity: two QNames are equal when their
   namespace and local part match, whatever prefixes they were
   written with. It exists solely so a QName can be serialized back
   to the lexical form it came from."
  (namespace "" :type string)
  (local-name "" :type string)
  (prefix "" :type string))

(define-condition xpath-user-error (error)
  ((code :initarg :code :initform nil :reader xpath-user-error-code
         :documentation
         "The XPATH-QNAME naming this error, or NIL for FOER0000.
          A QName, not a string: fn:error's $code argument is an
          xs:QName and may name an error in ANY namespace, so
          flattening it to `prefix:local` would lose the only half
          that decides whether a catch clause written with a URI
          matches.")
   (description :initarg :description :initform nil
                :reader xpath-user-error-description)
   (value :initarg :value :initform nil :reader xpath-user-error-value
          :documentation "fn:error's $error-object, for $err:value."))
  (:report (lambda (c s)
             ;; The report leads with the bracketed code so that the
             ;; scrape channel in xslt:error-code-qname finds it even
             ;; if this condition class is ever caught somewhere that
             ;; does not know the typed reader.
             (format s "[~A] ~A"
                     (let ((q (xpath-user-error-code c)))
                       (if q (qname-lexical-form q) "err:FOER0000"))
                     (or (xpath-user-error-description c) "fn:error called"))))
  (:documentation
   "An error raised by fn:error — the one error whose identity comes
    from the QUERY rather than from the engine.

    It is a condition of its own rather than an xpath-evaluation-error
    because src/fn loads before src/eval, so the typed condition
    family is not visible here. Consumers read it through
    xslt:error-code-qname, which knows this channel."))

(defun qname-lexical-form (qname)
  "QNAME written the way a query would write it: `prefix:local`, or
   the bare local part when there is no prefix."
  (let* ((qname (xt:unwrap qname))
         (p (xpath-qname-prefix qname))
        (l (xpath-qname-local-name qname)))
    (if (and p (plusp (length p)))
        (concatenate 'string p ":" l)
        l)))

(defun fn:|error| (&optional code description object)
  "fn:error($code as xs:QName?, $description?, $error-object?) => none

   F&O 3.1 §fn:error: the raised error is IDENTIFIED BY $code. This
   used to discard $code entirely and raise a bare `FOER0000:` string
   error, so every `fn:error(xs:QName('err:…'))` in the QT3 corpus
   reported FOER0000 whatever code it asked for, and a catch clause
   naming the real code could not select for it. (The codes the
   corpus invents for this are deliberately not spelled out here:
   the spec-code drift guard reads any four-letters-four-digits token
   in src/ as a raise site, and prose about someone else's code is
   not one.) An absent or empty $code is FOER0000 —
   that part was right, and is now the only case that yields it.

   $code IS xs:QName?, not a string, in EVERY signature F&O declares
   — no overload takes a bare string. A plain string reaching this
   position (error-XPTY0004a's `error('application error - p=2')` is
   the corpus case) is a straightforward argument type mismatch,
   XPTY0004, not a value this function gets to interpret. QName is
   also excluded from the untypedAtomic promotion the function
   conversion rules otherwise grant most target types — casting a
   string to xs:QName needs in-scope namespaces that vary by call
   site, so there is no 'maybe it was untypedAtomic' escape hatch
   to check for here; a string is wrong regardless of how it arrived.
   Until 2026-08-19 this quietly synthesized a QName from the string
   instead ('keep the identity rather than dropping it on the
   floor') — a real fix for a genuine problem (a TYPED xs:QName
   arriving here and being ignored) that overshot into accepting
   what should have been refused."
  (let ((code (xt:unwrap code)))
    (when (and code (stringp code))
      (coded-error "err:XPTY0004 — fn:error(): $code ~S is an xs:string, ~
              not an xs:QName" code))
    (error 'xpath-user-error
           :code code
           :description description
           :value object)))

(defun fn:|QName| (namespace local-name)
  "fn:QName($paramURI as xs:string?, $paramQName as xs:string) => xs:QName

   The second argument is a LEXICAL QName — `prefix:local` or a bare
   `local` — not the local part. It was stored whole, so
   `fn:QName('…xqt-errors', 'err:SOMECODE')` built a QName whose local
   part was the whole string `err:SOMECODE` and whose prefix was empty:
   `local-name-from-QName` on it returned the prefix too, and any
   comparison by local part silently failed. The lexical form still
   round-trips, which is why it went unnoticed — only the accessors
   disagreed.

   FOCA0002 covers both malformed input and the one combination the
   spec singles out: a prefix with no namespace to bind it to.

   `not a valid lexical QName' means what XML Names means: at most ONE
   colon, and each part an NCName. Until 2026-09-13 only an EMPTY local
   part was refused, so `fn:QName('urn:p', 'p:b:c')' built a name whose
   local part was `b:c' — a local part that cannot be serialised back and
   that no comparison by local name can match. Found from the Swift port,
   which refuses it (narrative/cl-fn-deviations-2026-09.md)."
  (let* ((s (princ-to-string local-name))
         (colon (position #\: s))
         (prefix (if colon (subseq s 0 colon) ""))
         (local (if colon (subseq s (1+ colon)) s))
         (uri (or namespace "")))
    (when (and (plusp (length prefix)) (zerop (length uri)))
      (error "FOCA0002: fn:QName: ~S has a prefix but no namespace URI" s))
    ;; a colon makes a prefix, and an empty one is not an NCName: until
    ;; 2026-10-08 `:person' read as the unprefixed `person' (QT3
    ;; ExpandedQNameConstructFunc011)
    (unless (and (%ncname-p local)
                 (or (null colon) (%ncname-p prefix)))
      (error "FOCA0002: fn:QName: ~S is not a valid lexical QName" s))
    (make-xpath-qname uri local prefix)))

(defun fn:|local-name-from-QName| (qname)
  "fn:local-name-from-QName($arg as xs:QName?) => xs:NCName?"
  ;; a value of a type derived from xs:QName / xs:NOTATION arrives
  ;; wrapped (its schema type rides on the box); look through it
  ;; The declared result type is xs:NCName, and `instance of xs:NCName'
  ;; asks it: a bare string answered false (XSLT30TS namespace-2619,
  ;; 2026-10-05).
  (when qname
    (xt:make-typed-value :type :ncname
                         :value (xpath-qname-local-name (xt:unwrap qname)))))

(defun fn:|namespace-uri-from-QName| (qname)
  "fn:namespace-uri-from-QName($arg as xs:QName?) => xs:anyURI?"
  ;; xs:anyURI, as declared — the zero-length one for no namespace
  ;; (the QName accessors' result types, 2026-10-05)
  (when qname
    (xt:make-typed-value :type :anyuri
                         :value (or (xpath-qname-namespace (xt:unwrap qname)) ""))))

(defun fn:|prefix-from-QName| (qname)
  "fn:prefix-from-QName($arg as xs:QName?) => xs:NCName?

   Returns the empty sequence when the QName has no prefix. Could not
   exist before the struct carried one; it is the third accessor of
   the XDM triple and was the only one missing."
  (when qname
    (let ((p (xpath-qname-prefix (xt:unwrap qname))))
      ;; xs:NCName, as local-name-from-QName's
      (when (plusp (length p)) (xt:make-typed-value :type :ncname :value p)))))

;;; ===================================================================
;;; Node accessors + environment — gap-28 absent-function track
;;; (2026-08-07). Conventions for the :node family were ALREADY in
;;; the *fn-arg-conventions* table and signature manifest — the
;;; entries predated the implementations.
;;; ===================================================================

(defun fn:|root| (&optional (n (focus-item-required)))
  "fn:root($arg as node()?) => node()?  Topmost ancestor-or-self.
   Derived through the membrane's AXIS-ANCESTOR, not a parent-walk
   here — the m1 derivation-clone gate holds the parent-fixpoint
   concept to exactly one home (it caught the first draft of this
   very function).

   A JNode too (J5, 2026-10-15): spec:fn-40#func-root “fn:root”, `The function
   can be applied both to XNodes and to JNodes', and `returns the value of
   the expression $node/ancestor-or-self::node()[last()]' — the ancestor
   axis serves a JNode through its jparent (src/dom/jnode.lisp), so the
   body is the same and only the door widens, to NAV:GNODE-P. A 3.1 run
   holds no JNode."
  (when n
    (unless (cl-xml-vocabularies/dom:gnode-p n)
      (coded-error "err:XPTY0004 — fn:root: argument is not a node: ~s" n))
    (let ((ancestors (cl-xml-vocabularies/dom:axis-ancestor n)))
      (if ancestors (car (last ancestors)) n))))

(defun fn:|has-children| (&optional (n (focus-item-required)))
  "fn:has-children($node as node()?) => xs:boolean. A STREAMED node's
   children are not a list anyone may ask for (XSLT 3.0 §19.8.9 makes
   this function inspection): it answers by peeking at its next event,
   and stays open for the door that reads them (sf-has-children-001).

   A JNode after the XNode arms (J5, 2026-10-15): spec:fn-40#func-has-children “fn:has-children”
   fn:has-children, `Generalized to work with JNodes as well as XNodes',
   is `fn:exists($node/child::node())' — a JNode's children are its
   j-children (NAV:CHILD-NODES on the JNode struct), so a root over [] has
   none and one over [23] has one. A 3.1 run holds no JNode."
  (cond ((null n) :false)
        ((not (cl-xml-vocabularies/dom:node-p n))
         (if (and (cl-xml-vocabularies/dom:gnode-p n t)
                  (consp (cl-xml-vocabularies/dom:child-nodes n)))
             :true
             :false))
        ((cl-xml-vocabularies/dom:stream-node-p n)
         (if (cl-xml-vocabularies/dom:stream-has-children-p n) :true :false))
        ((consp (cl-xml-vocabularies/dom:child-nodes n)) :true)
        (t :false)))

(defun fn:|nilled| (&optional (n (focus-item-required)))
  "fn:nilled($arg as node()?) => xs:boolean?  Empty for non-elements;
   for elements, TRUE iff the element was VALIDATED (its annotation
   is not the untyped default — arc 3 is when input documents started
   carrying annotations at all, via the sourced-document validator)
   and carries xsi:nil='true'. Approximation recorded: XDM's nilled
   property also requires the declaration to be NILLABLE, which the
   validator enforces as a violation at validation time rather than
   this accessor re-deriving it — an xsi:nil that survived lax
   validation on an annotated element is treated as genuinely nilled."
  (when (and n (cl-xml-vocabularies/dom:node-p n)
             (eq (cl-xml-vocabularies/dom:node-type n) :element))
    (let* (;; Both halves come from the dom layer's ONE definition of
           ;; each: VALIDATED-ANNOTATION-P (present, not the untyped
           ;; sentinel, not the xs:anyType a preserve construction
           ;; stamps — XSLT 3.0 §25.4.1.1 sets nilled false on those;
           ;; XSLT30TS validation-1204) and NODE-XSI-NIL-P. An
           ;; unvalidated element has no nilled property to report,
           ;; however its xsi:nil reads, which is why fn:nilled is not
           ;; simply the structural predicate.
           (validated-p (cl-xml-vocabularies/dom:validated-annotation-p n))
           (nilled-p (cl-xml-vocabularies/dom:node-xsi-nil-p n)))
      (if (and validated-p nilled-p) :true :false))))

(defun %escape-uri-reference (ref)
  "REF, an xml:base value (an IRI reference), with every character a URI
   reference may not hold literally percent-encoded as UTF-8 — a space,
   a non-ASCII letter — and every existing escape, `?' and `#' left as
   they are (XML Base: an IRI reference is escaped before it is
   resolved). REF itself when nothing needs it."
  (if (every (lambda (c) (or (%uri-path-char-p c) (find c "%?#"))) ref)
      ref
      (with-output-to-string (o)
        (loop for c across ref
              do (if (or (%uri-path-char-p c) (find c "%?#"))
                     (write-char c o)
                     (loop for b across (babel:string-to-octets (string c) :encoding :utf-8)
                           do (format o "%~2,'0X" b)))))))

(defun %effective-base-uri (node)
  "NODE's base URI per XDM section 5.2: NODE's own xml:base attribute
   if it has one -- absolute as-is, relative resolved against the
   PARENT's effective base URI, recursively -- else the parent's
   effective base URI, else, at the document root, the document's own
   recorded URI.

   NAV:BASE-URI stays the simple document-level primitive it already
   was: PARSE-FILE-WITH-BASE-URI and xsl:include resolution depend on
   exactly that value, not on this walk, so its contract is
   unchanged. This layers the full XDM algorithm on top, here in
   SRC/FN where a URI-merge dependency (PURI, already used by
   FN:|resolve-uri|) is acceptable -- SRC/DOM stays dependency-free,
   which is why this does not live as a second NAV:BASE-URI method.

   Until 2026-08-19 NAV:BASE-URI was the ENTIRE implementation
   fn:base-uri called: one method, answering only from the
   whole-document table, never reading an xml:base ATTRIBUTE at all —
   so an element that overrode its base URI directly (the ordinary
   case XDM's algorithm exists for) was indistinguishable from one
   that never had a base URI to begin with. Found via the
   Swift/Saxon/CL differential: base-uri-027 (a deep copy carrying its
   SOURCE's xml:base) and resolve-uri-020 (base-uri() on the element
   that declares xml:base directly) both returned empty."
  ;; NAV:AXIS-ANCESTOR-OR-SELF, not hand-rolled PARENT-NODE recursion
  ;; — the M1 membrane guard (derivation-clones) flagged the first
  ;; draft here for exactly the same reason it flagged an earlier
  ;; draft of ELEMENT-IN-SCOPE-DEFAULT-NAMESPACE this same day: a
  ;; PARENT-NODE fixpoint reconstructs ROOT's shape at a new call
  ;; site. Reused the fold here too: outermost first (REVERSE, since
  ;; the axis itself is nearest-first), seeded with NAV:BASE-URI's
  ;; document-level answer, each ancestor's own xml:base — if it has
  ;; one — replacing or resolving against everything accumulated so
  ;; far. Same result as the recursive definition, expressed over the
  ;; canonical primitive instead of reconstructing it.
  (when (cl-xml-vocabularies/dom:node-p node)
    (let ((base (cl-xml-vocabularies/dom:base-uri node)))
      (dolist (n (reverse (cl-xml-vocabularies/dom:axis-ancestor-or-self node)))
        ;; A node an EXTERNAL ENTITY began takes that entity's URI as
        ;; its base (XDM 3.1 §5.2), as though it carried an absolute
        ;; xml:base; its own xml:base then resolves against it
        ;; (XSLT30TS base-uri-051: `dir/data.xml', then
        ;; `dir/dir2/data.xml').
        (let ((entity-base (cl-xml-vocabularies/dom:entity-base-uri n)))
          (when entity-base (setf base entity-base)))
        (let ((xml-base
                (find-if (lambda (a)
                           (and (equal (cl-xml-vocabularies/dom:local-name a) "base")
                                (equal (cl-xml-vocabularies/dom:namespace-uri a)
                                       +xml-namespace-uri+)))
                         (cl-xml-vocabularies/dom:attributes n))))
          (when xml-base
            (let ((v (cl-xml-vocabularies/dom:string-value xml-base)))
              (setf base
                    (cond
                      ((zerop (length v)) base)
                      ((null base) v)
                      ;; The merge is in URI SPACE on both sides: the
                      ;; base as XDM renders it (a stored raw path, `…/sp
                      ;; ace/x.xml', becomes its file: URI), and the
                      ;; xml:base escaped where it holds what a URI may
                      ;; not (XML Base: the value is an IRI reference,
                      ;; escaped before it is resolved). Until
                      ;; 2026-10-07 the raw path was the merge base: a
                      ;; relative `sp%20ace/' joined it as a raw-looking
                      ;; path XDM-URI then escaped AGAIN (`sp%2520ace'),
                      ;; and a base with a space would not parse at all,
                      ;; so the xml:base came back unresolved.
                      (t (handler-case
                             (let ((parsed (puri:parse-uri (%escape-uri-reference v))))
                               (if (puri:uri-scheme parsed)
                                   v
                                   (princ-to-string
                                     (puri:merge-uris parsed (puri:parse-uri (xdm-uri base))))))
                           (puri:uri-parse-error () v)))))))))
      base)))

(defun fn:|base-uri| (&optional (n (focus-item-required)))
  "fn:base-uri($arg as node()?) => xs:anyURI?

   Through the navigator's BASE-URI, which every backend answers —
   STP from its own slot, the scaffold and piece documents from the
   origin recorded at parse time. Until 2026-08-19 this tested
   `(typep n 'cxml-stp:node)` and answered EMPTY for every other
   backend, so a document the scaffold parsed had no base URI as far
   as XPath could tell. That, and the STP-only parse it implied, is
   why fn/base-uri sits at 35 QT3 failures.

   TAGGED xs:anyURI, not returned as a bare string. The function's
   own signature comment already said xs:anyURI?; nothing enforced
   it. XSLT30TS base-uri-022/027 assert `base-uri(...) instance of
   xs:anyURI?` and a deep-copy scenario that both depend on the
   result actually carrying that tag — found via the Swift/Saxon/CL
   differential, 2026-08-19. xt:unwrap already strips this
   transparently for every caller that only wants the string."
  ;; a namespace node has none — XDM 3.1 §6.4.2: `dm:base-uri Returns the
  ;; empty sequence.' It answered its parent's until 2026-10-06 (XSLT30TS
  ;; accessor-006/027/028, base-uri-023).
  (when (and n (cl-xml-vocabularies/dom:node-p n)
             (not (eq (cl-xml-vocabularies/dom:node-type n) :namespace)))
    (let ((u (%effective-base-uri n)))
      (when (and u (plusp (length (if (pathnamep u) (namestring u) u))))
        (xt:make-typed-value :type :anyuri :value (xdm-uri u))))))

(defun fn:|document-uri| (&optional (n (focus-item-required)))
  "fn:document-uri($arg as node()?) => xs:anyURI?  Only document
   nodes have one.

   *DOCUMENT-URIS* stores a bare string (the URI fn:doc fetched it
   from) — tagged here rather than at every RECORD-DOCUMENT-URI call
   site, so this function has one return shape regardless of which
   branch answers. Same class of gap as FN:|base-uri|'s, found while
   fixing it: this function's own signature already promised
   xs:anyURI?.

   The BASE-URI fallback is for a genuinely PARSED document (the
   source, the stylesheet) that has an effective base URI but was
   never itself fetched via fn:doc, hence no *DOCUMENT-URIS* entry —
   document-uri and base-uri happen to coincide for those. They do
   NOT coincide for a temporary tree: per XDM §5.3 a constructed
   document's document-uri is always ABSENT, however good its base
   URI (XDM §5.2) is, since it was never retrieved from anywhere.
   NAV:CONSTRUCTED-DOCUMENT-P is what tells the two cases apart —
   without this check, EVALUATE-RTF stamping a temporary tree's base
   URI (2026-08-19) made every RTF's document-uri wrongly non-empty
   too (caught by accessor-007)."
  (when (and n (cl-xml-vocabularies/dom:node-p n)
             (eq (cl-xml-vocabularies/dom:node-type n) :document))
    (let ((u (gethash n *document-uris*)))
      (cond
        (u (xt:make-typed-value :type :anyuri :value (xdm-uri u)))
        ((cl-xml-vocabularies/dom:constructed-document-p n) nil)
        (t (fn:|base-uri| n))))))

(defun %path-like-p (a b)
  "Are A and B siblings fn:path counts a position among — the same kind
   and, for an element or a processing instruction, the same name?"
  (and (eq (cl-xml-vocabularies/dom:node-type a) (cl-xml-vocabularies/dom:node-type b))
       (or (not (member (cl-xml-vocabularies/dom:node-type a) '(:element :processing-instruction)))
           (and (equal (cl-xml-vocabularies/dom:local-name a) (cl-xml-vocabularies/dom:local-name b))
                (equal (or (cl-xml-vocabularies/dom:namespace-uri a) "")
                       (or (cl-xml-vocabularies/dom:namespace-uri b) ""))))))

(defun %path-position (node)
  "NODE's 1-based position among its preceding %PATH-LIKE-P siblings: 1 +
   the like siblings NAV:MAP-PRECEDING-SIBLINGS walks back over (internal record of 2026-12-08,
   decision of 2026-12-08), and 1 for a node that is no child of its parent. Only
   %PATH-INDEX asks it, for an element, a text, a comment or a processing
   instruction, each a child when it has a parent: an attribute, a
   namespace node and a JNode — the item axis's J among them — write no
   position (%PATH-STEP), so no answer moved. Until internal record of 2026-11-15 it asked
   POSITION among the parent's children itself, 0 when absent; until
   internal record of 2026-12-08 it counted the children before the TAIL NAV:PARENT-IF-CHILD
   answers, the parent's whole child list built for every step of every
   path (31 µs from the FIRST of 10,000 children, internal record of 2026-12-08/s1-cells.txt).
   A scaffold element's like siblings are those with its expanded name,
   counted on the columns (DOM:SLICE-SAME-NAME-COUNT-BEFORE)."
  (if (and (cl-xml-vocabularies/dom:slice-node-p node)
           (eq (cl-xml-vocabularies/dom:node-type node) :element))
      (1+ (cl-xml-vocabularies/dom:slice-same-name-count-before node :siblings t))
      (let ((k 1))
        (cl-xml-vocabularies/dom:map-preceding-siblings
         (lambda (c) (when (%path-like-p c node) (incf k)))
         node)
        k)))

(defun %path-options (options)
  "spec:fn-40#func-path “fn:path”'s $options read into a plist (:LEXICAL B
   :INDEXES B :NAMESPACES ALIST-OR-:ABSENT :ORIGIN NODE-OR-NIL), or NIL
   for no options. The keys are the four the section describes, checked by
   %OPTIONS-MAP (spec:fn-40#options “Options”: any other is err:XPTY0004); `lexical' and
   `indexes' are xs:boolean, `namespaces' a map from prefix to URI (ALIST
   of (PREFIX . URI) strings, \"\" for the empty prefix), `origin' a node
   — a value of another type is err:XPTY0004 (the option parameter
   conventions coerce to the declared type, afl-fl C4 2026-10-12)."
  (let ((map (%options-map options '("origin" "lexical" "namespaces" "indexes") "fn:path")))
    (when map
      ;; `namespaces', `Type: map((xs:NCName | enum('')), xs:anyURI)?', converted by the
      ;; converter every option shares (%OPTION-COERCED): each key coerced to the choice,
      ;; each value to xs:anyURI, so map{1: 'u'}, map{'1x': 'u'}, map{'p': 1} and two URIs
      ;; are XPTY0004. Until 2026-12-06 any map was taken and its keys and values printed
      ;; (internal record of 2026-12-06, decision of 2026-12-06)
      (let ((ns (let ((v (%option-coerced map "namespaces" "map((xs:NCName | enum('')), xs:anyURI)?"
                                           "fn:path")))
                  (if (consp v) (car v) v)))
            (origin (%option-value map "origin")))
        (unless (or (null ns) (xm:xdm-map-p ns))
          (coded-error "err:XPTY0004 — fn:path: the option \"namespaces\" must be a map, not ~s" ns))
        ;; `Type: node()?' — a GNode, so a JNode origin (J5, 2026-10-15)
        (unless (or (null origin) (cl-xml-vocabularies/dom:gnode-p origin))
          ;; the value by its lexical form (MESSAGE-VALUE, internal record of 2026-11-01's door): until
          ;; 2026-12-06 a map or a function printed as a Lisp object with its address (internal record of 2026-12-06)
          (coded-error "err:XPTY0004 — fn:path: the option \"origin\" must be a node, not ~a"
                       (message-value origin)))
        (list :lexical (%option-boolean map "lexical" "fn:path" nil)
              :indexes (%option-boolean map "indexes" "fn:path" t)
              :namespaces (if ns
                              (let ((alist '()))
                                (xm:do-map (k v ns (nreverse alist))
                                  (push (cons (to-xpath-string k) (to-xpath-string v)) alist)))
                              :absent)
              :origin origin)))))

(defun %path-prefix-for (uri opts &optional (non-empty t))
  "A prefix the `namespaces' option of OPTS maps to URI — a non-empty one,
   or when NON-EMPTY is NIL the empty one — or NIL. spec:fn-40#func-path “fn:path”: `If
   there is more than one such prefix, then one of them is chosen
   arbitrarily': the first in the map's order."
  (let ((ns (getf opts :namespaces :absent)))
    (and (listp ns)
         (car (find-if (lambda (pair)
                         (and (string= (cdr pair) uri)
                              (if non-empty (plusp (length (car pair))) (zerop (length (car pair))))))
                       ns)))))

(defun %path-fn-call (local opts)
  "The call on fn:LOCAL (`root', `local-name') a path writes, as
   spec:fn-40#func-path “fn:path” formats fn:root: `fn:LOCAL()' under the lexical option, `P:LOCAL()'
   when the namespaces option maps a non-empty P to the function namespace,
   `LOCAL()' when it maps the empty prefix to it, and the 3.1 form
   `Q{http://www.w3.org/2005/xpath-functions}LOCAL()' otherwise."
  (let* ((uri "http://www.w3.org/2005/xpath-functions")
         (p (%path-prefix-for uri opts)))
    (cond ((getf opts :lexical) (format nil "fn:~a()" local))
          (p (format nil "~a:~a()" p local))
          ((%path-prefix-for uri opts nil) (format nil "~a()" local))
          (t (format nil "Q{~a}~a()" uri local)))))

(defun %path-element-name (node opts)
  "An element step's name, spec:fn-40#func-path “fn:path”: fn:name under the lexical
   option; else, with the namespaces option, P:L for a non-empty prefix P
   mapped to its namespace, L when the empty prefix is mapped to it (a map
   from \"\" to \"\" so naming no namespace, QT4 path046), or L for a
   no-namespace element when the empty prefix is not mapped at all; else
   Q{U}L, the 3.1 form."
  (let* ((uri (or (cl-xml-vocabularies/dom:namespace-uri node) ""))
         (local (cl-xml-vocabularies/dom:local-name node))
         (ns (getf opts :namespaces :absent))
         (present (not (eq ns :absent)))
         (p (and present (plusp (length uri)) (%path-prefix-for uri opts))))
    (cond ((getf opts :lexical) (fn:|name| node))
          (p (format nil "~a:~a" p local))
          ((and present
                (or (%path-prefix-for uri opts nil)
                    (and (zerop (length uri)) (not (assoc "" ns :test #'string=)))))
           local)
          (t (format nil "Q{~a}~a" uri local)))))

(defun %path-attribute-name (node opts)
  "An attribute step's name, spec:fn-40#func-path “fn:path”: fn:name under the lexical
   option; L for an attribute in no namespace; P:L for a non-empty prefix
   the namespaces option maps to its namespace; else Q{U}L (the 3.1 form)."
  (let* ((uri (or (cl-xml-vocabularies/dom:namespace-uri node) ""))
         (local (cl-xml-vocabularies/dom:local-name node))
         (p (and (plusp (length uri)) (%path-prefix-for uri opts))))
    (cond ((getf opts :lexical) (fn:|name| node))
          ((zerop (length uri)) local)
          (p (format nil "~a:~a" p local))
          (t (format nil "Q{~a}~a" uri local)))))

(defun %path-index (node opts)
  "`[N]', NODE's %PATH-POSITION — or \"\" when the indexes option is false
   (spec:fn-40#func-path “fn:path”: `The suffix [position] is omitted if the indexes
   option is present with the value false')."
  (if (or (null opts) (getf opts :indexes))
      (format nil "[~d]" (%path-position node))
      ""))

(defun %path-jnode-step (node)
  "fn:path's step for the JNode NODE, without its leading `/' (J5,
   2026-10-15). spec:fn-40#func-path “fn:path”, `For a JNode: Let K be the value of the
   jkey property':
     `If K is an xs:string, xs:untypedAtomic, or xs:anyURI that is
      castable to xs:NCName, then the result of casting K to xs:NCName' —
      the cast collapses whitespace first, as xs:NCName's facet does;
     `If the value is an xs:string, xs:untypedAtomic, or xs:anyURI that is
      not castable to xs:NCName, then the string \"K\" (including the
      quotation marks), with any contained quotation marks escaped by
      doubling them';
     `If K is numeric, then the string N where N is the result of casting
      K to xs:string' (an array's index among them);
     `If K is an xs:QName, then the string #Q{uri}local';
     `If K is an xs:boolean, then the string true() or false()';
     `If K is of any other type, then as the string child::{xs:T(\"S\")}
      … where T is the local part of the name of the most specific
      built-in atomic type of which the value is an instance, and S is the
      result of casting K to xs:string'.
   The family is the key's primitive on the atomic-type spine, by its
   keyword (the spine's identity, never its spelling — discipline guard
   28), and T is fn:type-of's spelling of the key (%ITEM-TYPE-STRING) — one
   owner each."
  (let* ((key (cl-xml-vocabularies/dom:jnode-key node))
         (atype (cl-xml-vocabularies/atomic-types:keyword->atype (xt:xpath-type-of key)))
         (primitive (and atype (cl-xml-vocabularies/atomic-types:atype-keyword
                                (cl-xml-vocabularies/atomic-types:primitive-of atype)))))
    (case primitive
      ((:string :untypedatomic :anyuri)
       (let* ((s (to-xpath-string key))
              (ncname (fn:|normalize-space| s)))
         (if (%ncname-p ncname)
             ncname
             (with-output-to-string (out)
               (write-char #\" out)
               (loop for c across s
                     do (when (char= c #\") (write-char c out))
                        (write-char c out))
               (write-char #\" out)))))
      ((:decimal :double :float) (to-xpath-string key))
      (:qname
       (let ((q (xt:unwrap key)))
         (format nil "#Q{~a}~a" (or (xpath-qname-namespace q) "") (xpath-qname-local-name q))))
      (:boolean (if (member (xt:unwrap key) '(t :true)) "true()" "false()"))
      (t (format nil "child::{~a(\"~a\")}" (%item-type-string key) (to-xpath-string key))))))

(defun %path-step (node &optional opts)
  "fn:path's step for NODE, by kind (F&O 3.1 §13.6), WITHOUT its leading
   `/' (FN:|PATH| joins the steps). OPTS is %PATH-OPTIONS' reading of F&O
   4.0 spec:fn-40#func-path “fn:path”'s $options — NIL is no options, the 3.1 output exactly: names
   as Q{uri}local (%PATH-ELEMENT-NAME, %PATH-ATTRIBUTE-NAME) and every
   position written (%PATH-INDEX). A JNode's step is %PATH-JNODE-STEP's,
   after every XNode kind (J5, 2026-10-15); the local name is asked only
   of the two kinds that write it, since a JNode has none."
  (flet ((local () (cl-xml-vocabularies/dom:local-name node)))
    (ecase (cl-xml-vocabularies/dom:node-type node)
      (:document "")
      (:element
       (format nil "~a~a" (%path-element-name node opts) (%path-index node opts)))
      (:attribute (format nil "@~a" (%path-attribute-name node opts)))
      (:text (format nil "text()~a" (%path-index node opts)))
      ;; Until 2026-09-29 these two were always [1], and the PI step had
      ;; no name (XSLT30TS accessor-054/060/061).
      (:comment (format nil "comment()~a" (%path-index node opts)))
      (:processing-instruction
       (format nil "processing-instruction(~a)~a" (local) (%path-index node opts)))
      ;; §13.6's two forms: the prefix, or — for the default namespace,
      ;; which has no name — a predicate on the empty local name
      ;; (accessor-057/064; an ECASE fall-through before).
      (:namespace
       (let ((local (local)))
         (if (plusp (length (or local "")))
             (format nil "namespace::~a" local)
             (format nil "namespace::*[~a=\"\"]" (%path-fn-call "local-name" opts)))))
      (:jnode (%path-jnode-step node)))))

(defun %path-below-origin (nodes origin)
  "NODES (root first, ending at the node whose path is wanted) after
   ORIGIN — the ancestors-or-self of the node that are not ancestors-or-self
   of ORIGIN. spec:fn-40#func-path “fn:path”: the origin `must be an ancestor of $node',
   and `If the value of the origin option is a node that is not an
   ancestor of $node … dynamic error [err:FOPA0001]' — the node itself is
   no ancestor of itself (QT4 path064, `fn:path(/, {'origin': /})')."
  (let ((at (position origin (butlast nodes))))
    (unless at
      (error "err:FOPA0001 — fn:path: the origin is not an ancestor of the node"))
    (nthcdr (1+ at) nodes)))

(defun fn:|path| (&optional (n (focus-item-required)) options)
  "fn:path($arg as node()?) => xs:string?  F&O 3.1 §13.6: one step per
   ancestor-or-self other than the root, each `/' and a form by kind
   (%PATH-STEP) — Q{uri}local[pos], @local or @Q{uri}local, text()[pos],
   comment()[pos], processing-instruction(local)[pos], namespace::prefix
   — POS counted among the like-named siblings of the same kind;
   prefixed by Q{…xpath-functions}root() when the root is not a
   document. Split into %PATH-STEP and its two helpers when the steps
   grew their positions and names (2026-09-29): the cc-ratchet caught
   this function entering its band at 23.

   spec:fn-40#func-path “fn:path” adds $options (afl-fl C4, 2026-10-12; reached only
   under a 4.0 host — the 3.1 signature refuses fn:path#2, XPST0017):
   `lexical', `namespaces' and `indexes' change how a step is written
   (%PATH-OPTIONS, %PATH-ELEMENT-NAME, %PATH-ATTRIBUTE-NAME, %PATH-INDEX,
   %PATH-FN-CALL); `origin' makes the path RELATIVE — `one for each
   ancestor-or-self of $node that is not an ancestor-or-self of R', the
   first without its `/', and no root() call (%PATH-BELOW-ORIGIN)."
  (when n
    ;; top-down ancestor-or-self via the membrane's axis — no local
    ;; parent-walk (m1 derivation-clone gate).
    (let* ((opts (%path-options options))
           (origin (getf opts :origin))
           (nodes (reverse (cons n (cl-xml-vocabularies/dom:axis-ancestor n)))))
      (if origin
          (format nil "~{~a~^/~}"
                  (mapcar (lambda (s) (%path-step s opts)) (%path-below-origin nodes origin)))
          ;; "one for each ancestor-or-self of $arg OTHER THAN THE ROOT
          ;; NODE" — the root is dropped whatever its kind, so a
          ;; parentless element's path is the bare Q{fn}root() (F&O 3.1
          ;; §13.6's $emp example; XSLT30TS accumulator-088). Until
          ;; 2026-09-07 only a document root was dropped and a rootless
          ;; element named itself again after the prefix.
          ;; spec:fn-40#func-path “fn:path”: the root() call is written only `If R is an
          ;; XNode other than a document node'; a JNode root is `/' alone
          ;; (`If $node is a document node, or a JNode with no parent, the
          ;; function returns the string \"/\"'), J5 2026-10-15
          (let* ((prefix (if (member (cl-xml-vocabularies/dom:node-type (first nodes))
                                     '(:document :jnode))
                             ""
                             (%path-fn-call "root" opts)))
                 (p (format nil "~a~{/~a~}" prefix
                            (mapcar (lambda (s) (%path-step s opts)) (rest nodes)))))
            (if (zerop (length p)) "/" p))))))

(defun fn:|element-with-id| (ids &optional (node (focus-item-required)))
  "fn:element-with-id($arg as xs:string*, $node as node()?) => element()*

   F&O 3.1 §14.5.2, verbatim: \"Whereas the fn:id function, for legacy
   reasons, returns the element that has the is-id property, this
   function returns the element identified by the ID, which is the
   parent of the element having the is-id property.\" So an element E
   is returned when \"The element has an child element node whose
   is-id property … is true and whose typed value is equal to V\", or
   when \"The element has an attribute node whose is-id property … is
   true\" with that value — the attribute half shared with fn:id
   through %ELEMENT-ID-VALUES, the child half this function's own.
   Document order, duplicates eliminated.

   Until 2026-09-06 this was an alias of fn:id, correct only for
   attribute IDs (\"for DTD/xml:id identified ELEMENTS this coincides
   with fn:id\"): a schema-typed xs:ID CHILD element was found by
   neither. XSLT30TS match-054/055/056's `element-with-id('C', $x)'
   pattern over a strictly validated `<row><id>C</id>…' selected
   nothing."
  (%elements-with-id-value ids node
                           (lambda (elem)
                             (append (%element-id-values elem)
                                     (loop for c in (cl-xml-vocabularies/dom:child-nodes elem)
                                           for v = (and (eq (cl-xml-vocabularies/dom:node-type c) :element)
                                                        (%element-is-id-value c))
                                           when v collect v)))))

(defun %node-set (nodes &key ancestors)
  "An EQ hash set of NODES, or (given ANCESTORS) of every ancestor of
   every one of NODES, read through the membrane's ancestor axis, not a
   parent-walk. fn:innermost and fn:outermost share this one owner, so
   each reads each node's ancestors once: O(N × depth). Until 2026-10-24
   each compared every PAIR and read the ancestor axis per pair, which is
   O(N² × depth): `count(outermost(account/t))' over a tree of 41,000 rows
   took 326 s (afl-mp M1, the F2 memory claim's tree-route control)."
  (let ((set (make-hash-table :test 'eq)))
    (dolist (n nodes set)
      (if ancestors
          (dolist (a (cl-xml-vocabularies/dom:axis-ancestor n))
            (setf (gethash a set) t))
          (setf (gethash n set) t)))))

(defun fn:|innermost| (nodes)
  "fn:innermost($nodes as node()*) => node()*  Nodes with no
   descendant in the input: drop any node that is an ancestor of
   another input node.

   DOCUMENT ORDER, duplicates eliminated: F&O 3.1 §13.8 says so twice
   and states the equivalence `$nodes except $nodes/ancestor::node()`,
   whose path step is what orders and dedups. This preserved INPUT order
   on the claim that callers hand us document order; nothing enforced
   that, and `innermost((/r/c, /r/a))` answered `c, a` where the spec's
   own expression answers `a, c` — found 2026-09-12 while measuring this
   as the oracle for the Swift port
   (narrative/swift-xpst0017-bucket-2026-09.md)."
  (let ((nodes (if (consp nodes) nodes (and nodes (list nodes)))))
    ;; A node is dropped when it is an ancestor of another input node
    ;; (%NODE-SET's ancestors). SORT-INTO-DOCUMENT-ORDER dedups as well,
    ;; which is why the REMOVE-DUPLICATES it replaces is gone rather than
    ;; kept.
    (let ((ancestors (%node-set nodes :ancestors t)))
      (cl-xml-vocabularies/dom:sort-into-document-order
       (remove-if (lambda (n) (gethash n ancestors)) nodes)))))

(defun fn:|outermost| (nodes)
  "fn:outermost($nodes as node()*) => node()*  Nodes with no
   ancestor in the input, in DOCUMENT ORDER with duplicates eliminated
   (F&O 3.1 §13.9 @outermost-definition, equivalent to
   `$nodes[not(ancestor::node() intersect $nodes)]/.` — the trailing
   step is what orders). See FN:|INNERMOST| for the input-order bug the
   two shared until 2026-09-12.

   An ATTRIBUTE is not a descendant of its element, but the element IS
   its ancestor, which is why this tests the ancestor axis rather than
   subtracting descendants — §13.9's @own-note own note makes the same point."
  (let ((nodes (if (consp nodes) nodes (and nodes (list nodes)))))
    ;; A node is dropped when one of its ancestors is an input node.
    (let ((inputs (%node-set nodes)))
      (cl-xml-vocabularies/dom:sort-into-document-order
       (remove-if (lambda (n)
                    (some (lambda (a) (gethash a inputs))
                          (cl-xml-vocabularies/dom:axis-ancestor n)))
                  nodes)))))

(defvar *default-language* "en"
  "The dynamic context's default language, an xs:language lexical form —
   spec:xpath-31#dt-default-language “Default language”: `the natural
   language used when creating human-readable output … if no other language
   is requested'. \"en\" unless the host binds another: the QT3 driver binds
   the one a case's default-language dependency names (default-language-006,
   fr-CA). A constant until internal record of 2026-11-09 S2 (2026-11-09), when the harness could
   only decline such a case. fn:default-language reads it; the format-*
   family's absent $language does not yet (context-table :DEFAULT-LANGUAGE).")

(defun fn:|default-language| ()
  "fn:default-language() => xs:language — spec:fn-31#func-default-language
   “fn:default-language”: `Returns the value of the default language
   property from the dynamic context', *DEFAULT-LANGUAGE*. An xs:language,
   as declared: a bare string answered false to `instance of xs:language'
   until 2026-10-08 (QT3 fn-function-lookup-735 asks it of default-language#0
   found by fn:function-lookup), the result relabel local-name-from-QName's
   xs:NCName had."
  (xt:make-typed-value :type :language :value *default-language*))

(defvar *environment-variables* :process
  "The dynamic context's available environment variables (F&O 3.1
   §14.6.8: `a set of (name, value) pairs forming part of the dynamic
   context'): :PROCESS — this process's own environment, as before — or
   an alist of (name . value) strings a host supplies instead. The QT3
   driver binds the two its catalog assumes, QTTEST=42 and QTTEST2=other
   (environment-variable-005/006, fn-available-environment-variables-011),
   rather than writing them into the process environment. Read only by
   trusted code: untrusted code sees no environment at all
   (DOM:*TRUST-ENVIRONMENT*; decision of 2026-11-15, internal record of 2026-11-15).")

(defun process-environment-value (name &optional (environ (host:posix-environ)))
  "The value ENVIRON (`NAME=VALUE' strings, HOST:POSIX-ENVIRON's answer)
   holds for NAME, compared exactly (STRING=), or NIL: the lookup that agrees
   with the list fn:available-environment-variables makes of the same
   entries on every system. An entry without `=' has the empty value."
  (dolist (entry environ nil)
    (let ((sep (position #\= entry)))
      (when (string= name entry :end2 (or sep (length entry)))
        (return (if sep (subseq entry (1+ sep)) ""))))))

(defun fn:|environment-variable| (name)
  "fn:environment-variable($name as xs:string) => xs:string?
   The value *ENVIRONMENT-VARIABLES* holds for NAME, as a string — an
   EMPTY value included: this read uiop:getenvp, which answers NIL for a
   variable set to the empty string, so a name fn:available-environment-
   variables listed came back as the empty sequence (QT3 fn-available-
   environment-variables-006/007, 2026-10-07). Untrusted code
   (DOM:*TRUST-ENVIRONMENT* NIL) sees none: the empty sequence for every
   name (decision of 2026-11-15, internal record of 2026-11-15). The process's value is read from the
   SAME list fn:available-environment-variables names (HOST:POSIX-ENVIRON),
   by the name exactly as listed (PROCESS-ENVIRONMENT-VALUE): on Windows,
   whose own lookup ignores case, getenv answered `PATH' where only `Path'
   is listed, and the two functions disagreed (XSLT function-1501;
   internal record of 2026-12-15 E5, internal record of 2026-12-16)."
  (let ((n (to-xpath-string name)))
    (cond ((not cl-xml-vocabularies/dom:*trust-environment*) nil)
          ((eq *environment-variables* :process) (process-environment-value n))
          (t (cdr (assoc n *environment-variables* :test #'string=))))))

(defun fn:|available-environment-variables| ()
  "fn:available-environment-variables() => xs:string* — the names
   *ENVIRONMENT-VARIABLES* holds — none in untrusted code
   (DOM:*TRUST-ENVIRONMENT* NIL; decision of 2026-11-15, internal record of 2026-11-15): F&O 4.0's
   fn:available-environment-variables, `If access to environment variables
   has been disabled, fn:available-environment-variables always returns the
   empty sequence'."
  (cond ((not cl-xml-vocabularies/dom:*trust-environment*) nil)
        ((eq *environment-variables* :process)
         (mapcar (lambda (entry)
                   (subseq entry 0 (or (position #\= entry) (length entry))))
                 (host:posix-environ)))
        (t (mapcar #'car *environment-variables*))))

;;; ===================================================================
;;; Availability and system properties (XSLT 3.0 §18)
;;; ===================================================================
;;;
;;; Four functions a stylesheet uses to ask what the processor can do —
;;; and, in use-when, to ask it BEFORE anything else is compiled. None
;;; of them existed, so `use-when="function-available('fn:sort')"` did
;;; not answer false: it raised `unknown function`, and the whole
;;; stylesheet failed to compile. 102 of the suite's stylesheets call
;;; system-property or function-available.
;;;
;;; Every answer here is a CLAIM about this engine, and a wrong claim
;;; is worse than a missing function — a stylesheet that believes
;;; supports-streaming takes a branch that then does not work. So the
;;; conservative values are deliberate, and each one that changes
;;; should change because the capability landed — or back, when a
;;; claim is measured ahead of its capability (supports-streaming,
;;; 2026-10-21).

(defparameter +xsl-namespace-uri+ "http://www.w3.org/1999/XSL/Transform")

(defparameter +xsl-system-properties+
  `(("version"                          . "3.0")
    ("vendor"                           . "cl-xml-vocabularies")
    ;; The project's own URL (decision of 2026-11-21, 2026-11-22: the repository's
    ;; address), read from the primary .asd's :homepage when this is
    ;; loaded: that line is the one place a hosting URL is written
    ;; (tools/home-url-scan.sh), so a move of home is still one edit.
    ("vendor-url"                       . ,(asdf:system-homepage
                                             (asdf:find-system "cl-xml-vocabularies")))
    ("product-name"                     . "cl-xml-vocabularies")
    ("product-version"                  . "0.3.0")
    ;; Answered `yes` on 2026-08-14, the day xsl:import-schema started
    ;; LOADING schemas into the XSD registry (schema-aware slice 2 —
    ;; narrative/schema-aware-2026-08). The claim is ahead of the
    ;; capability by two slices (validation= and typed matching are
    ;; the arc's 3 and 4); the gate and the survey ratchet measure
    ;; what the early claim costs, and the XTSE1650 rule retires
    ;; through this line exactly as its own comment said it would.
    ("is-schema-aware"                  . "yes")
    ("supports-serialization"           . "yes")
    ("supports-backwards-compatibility" . "yes")
    ;; Answered `yes` on 2026-08-13, the day the axis stopped being
    ;; `nil ; TODO: namespace nodes`.
    ("supports-namespace-axis"          . "yes")
    ;; Answered `no` again on 2026-10-21 (David's decision; it was
    ;; `yes` from 2026-10-06, narrative xslt30-streaming-claim-2026-10).
    ;; XSLT 3.0 §27.5 makes the streaming feature a claim about MEMORY,
    ;; and intel-fs measured the claim ahead of it: every stream source
    ;; still reads its input whole, and 53% of the streaming census's
    ;; cases snapshot the whole document (test/streaming-census.sexp,
    ;; its :WHOLE-DOCUMENT ceiling). The answer turns back to `yes`
    ;; when that census meets done — bounded input (no stream source
    ;; reading its input whole) and the :WHOLE-DOCUMENT ceiling at zero,
    ;; docs/backlog/full-streaming.xhtml — and the coordinator flips it
    ;; then. The
    ;; §19 analysis and streamed evaluation stay; only the claim waits.
    ;; Which cases the XSLT 3.0 driver runs is a separate decision
    ;; (test/xslt30-driver.lisp, TEST-DEPENDENCIES-OK-P).
    ("supports-streaming"               . "no")
    ;; Answered `yes` on 2026-08-14 — xsl:evaluate landed (§9.4),
    ;; the dynamic expression parsed at run time and stamped with the
    ;; declaration's static context.
    ("supports-dynamic-evaluation"      . "yes")
    ("supports-higher-order-functions"  . "yes")
    ("xpath-version"                    . "3.1")
    ("xsd-version"                      . "1.1"))
  "The system properties in the XSLT namespace, and this engine's
   answers. Any other name — in any namespace — answers the empty
   string, which is what §18.1 requires of an unknown property.

   ONE entry is not a constant: `supports-dynamic-evaluation`. The
   value here is the CAPABILITY claim — this processor implements
   xsl:evaluate — and it is the answer a static expression gets. What
   a run-time call gets also depends on the current CONFIGURATION, and
   DYNAMIC-EVALUATION-AVAILABLE-P below is the one place that
   distinction is made.")

(defvar *in-static-expression* nil
  "True while a STATIC EXPRESSION is being evaluated (XSLT 3.0 §9.7 @static-expression-flag).

   Bound by the XSLT static pass around all three contexts §9.7 @three-contexts names:
   `[xsl:]use-when` attributes, the select of a static
   xsl:variable/xsl:param, and shadow attributes. Declared here rather
   than in the XSLT package because the functions that READ it live
   here and load first — the same arrangement
   *STATIC-STYLESHEET-DOCUMENT* uses, and for the same reason.

   WHY THE DISTINCTION IS NOT LOCAL TO xsl:evaluate. §5.3.2 states it
   generally, of system-property and element-available together: `If
   these functions are called within a static expression, the results
   will reflect the capabilities and configuration of the processor
   used to perform static analysis, while if they are called
   elsewhere, the results should reflect the capabilities and
   configuration of the processor used to perform dynamic evaluation,
   which might give a different result.' §8.2.4's rules are one
   instance of that rule, and the only instance this engine can
   currently distinguish —
   because dynamic evaluation is the only capability in
   +XSL-SYSTEM-PROPERTIES+ that a caller can still change after static
   analysis has run.")

(defvar *dynamic-evaluation-reader* nil
  "A function of no arguments answering whether xsl:evaluate is enabled
   (XSLT::*DYNAMIC-EVALUATION-ENABLED*, in force where it is called), filled
   by the XSLT layer, which loads after this file; NIL in an engine without
   it, where xsl:evaluate is not available. Until internal record of 2026-12-04 (decision of 2026-12-04)
   the switch was looked up by name.")

(defun dynamic-evaluation-available-p ()
  "Is xsl:evaluate available TO THE EXPRESSION BEING EVALUATED?

   In a static expression: yes, unconditionally. The stylesheet is
   being analysed; whether the caller will enable the feature is not
   yet knowable, and §8.2.4 answers `yes'/true there precisely
   because it is not. Anywhere else: whatever the current
   configuration says.

   Reaches *DYNAMIC-EVALUATION-ENABLED* through *DYNAMIC-EVALUATION-READER*
   because it is proclaimed in the XSLT package, which loads after this
   file and fills the reader. An engine built without the XSLT system has
   no such variable and no xsl:evaluate, so the answer there is `not
   available', which is the honest one."
  (or *in-static-expression*
      (and *dynamic-evaluation-reader* (funcall *dynamic-evaluation-reader*) t)))

(defvar *processor-version-reader* nil
  "A function of no arguments answering the processor's level, the
   evaluator's EVAL::*XSLT-PROCESSOR-VERSION* in force where it is called
   (:3.0 or :4.0), filled by the evaluator, which loads after this file; NIL
   without it. Until internal record of 2026-12-04 (decision of 2026-12-04) looked up by name.")

(defun xsl-system-property-value (local)
  "This processor's answer for the XSLT-namespace system property LOCAL, or
   NIL for one it does not define: +XSL-SYSTEM-PROPERTIES+, except that
   `version' and `xpath-version' follow the processor's level, the host's
   switch EVAL::*XSLT-PROCESSOR-VERSION* (:4.0 makes this an XSLT 4.0
   processor). Not XSLT::PROCESSOR-XSLT-VERSION, which also reads
   CK:*LANGUAGE-VERSION* and so takes a calling XQuery 4.0 query's version
   for the stylesheet's: fn:transform of a version=\"2.0\" stylesheet from a
   4.0 query then answered 4.0 (QT4 fn-transform-82e, found when the QT4
   ledger was re-booked). XSLT 4.0 #func-system-property: `xsl:version, a
   number giving the version of XSLT implemented by the processor; for
   implementations conforming to the version of XSLT specified by this
   document, this is the string \"4.0\"', and the same of xsl:xpath-version.
   Until 2026-10-08 the table's 3.0 and 3.1 were the answer at every level
   (internal record of 2026-10-26 S10, XSLT 4.0 system-property-001a, -015a). Reached through
   *PROCESSOR-VERSION-READER*, as DYNAMIC-EVALUATION-AVAILABLE-P reaches a
   later layer's switch: the evaluator loads after this file and fills it. The one reader of the table
   for a value: FN:SYSTEM-PROPERTY and fn:system-properties' XSLT entries
   ask it."
  (let ((value (cdr (assoc local +xsl-system-properties+ :test #'equal))))
    (if (and value (member local '("version" "xpath-version") :test #'equal))
        (if (and *processor-version-reader* (eq (funcall *processor-version-reader*) :4.0)) "4.0" value)
        value)))

(defun fn:|current-output-uri| ()
  "fn:current-output-uri() => xs:anyURI?
   The current output URI (XSLT 3.0 §25.3.1): the base output URI on
   initial invocation, an xsl:result-document's resolved href inside
   it, absent — the empty sequence — where the REC clears it and when
   no base output URI was supplied (see *CURRENT-OUTPUT-URI*, declared
   in runtime.lisp). Tagged xs:anyURI, as FN:STATIC-BASE-URI is.

   Not a statically known function of a STATIC EXPRESSION (§9.7's
   table: the F&O functions plus five named XSLT ones, of which this
   is not one), so a shadow attribute or use-when calling it is
   XPST0017 (XSLT30TS current-output-uri-901). Placed AFTER
   *IN-STATIC-EXPRESSION*'s defvar, which it reads — the cold-compile
   guard's undefined-variable warning is the cost of the other order.
   spec:xslt-30#func-current-output-uri (implements) “If the function is called when the current output URI is absent, the function returns the empty sequence.”"
  (when *in-static-expression*
    (error "err:XPST0017 — fn:current-output-uri is not available in a static expression (XSLT 3.0 §9.7)"))
  (when *current-output-uri*
    (xt:make-typed-value :type :anyuri :value *current-output-uri*)))

(defvar *xslt-instruction-names* nil
  "Local names of the xsl: elements usable as INSTRUCTIONS, set by the
   XSLT system at load time.

   Not read from the xsl vocabulary package directly, which lists the
   whole implemented element set — xsl:template and xsl:output are in
   it and are not instructions. NIL (the engine loaded without XSLT)
   answers false for everything, which is the honest reading of `is
   this instruction available' when there is no instruction processor.")

(defvar *xslt-element-names* nil
  "Local names of every xsl: element this processor IMPLEMENTS —
   declarations as well as instructions — set by the XSLT system at load
   time from its vocabulary. XSLT 3.0 changed fn:element-available to
   answer true for all of them (the incompatibilities appendix: `In XSLT
   3.0 the rules have been changed so that it returns true for the names
   of such elements'); until 2026-09-25 only instructions answered, so
   element-available('xsl:stylesheet') was false (SaxonJ-HE 13.0: true;
   found by the Rust tier's step 39, p41 eav04).")

(defvar *extension-elements* '()
  "The extension elements this processor IMPLEMENTS, each (URI LOCAL
   COMPILER): the expanded name, and the symbol of the XSLT compiler's
   function that compiles such an element to IR — registered by the XSLT
   system when it loads, as *XSLT-ELEMENT-NAMES* is. One today: EXSLT
   common's exsl:document (REGISTER-EXSLT-COMMON; decision of 2026-11-29, internal record of 2026-11-29).
   fn:element-available and the compiler's extension-instruction door both
   ask EXTENSION-ELEMENT-IMPLEMENTATION, so `available' and `compiled as
   implemented' cannot disagree (XSLT 3.0 §24.2, Extension Instructions).")

(defvar *extension-elements-withheld* nil
  "Whether the host withholds every implemented extension element: under it
   fn:element-available answers false for each and the compiler treats each
   as an extension instruction with no implementation — its xsl:fallback,
   or XTDE1450 (XSLT 3.0 §24.2.3, Fallback). NIL by default; the browser
   profile binds it T (CALL-WITH-HOST-PROFILE :browser), since browsers
   ship exsl:node-set alone of EXSLT (decision of 2026-11-29, internal record of 2026-11-29).")

(defun extension-element-implementation (uri local)
  "The COMPILER of the implemented extension element {URI}LOCAL
   (*EXTENSION-ELEMENTS*), or NIL when none is implemented under that name
   or the host withholds them (*EXTENSION-ELEMENTS-WITHHELD*)."
  (and (not *extension-elements-withheld*)
       (third (find-if (lambda (e) (and (equal (first e) uri) (equal (second e) local)))
                       *extension-elements*))))

(defun %ncname-p (s)
  "A lexical NCName: a Name with no colon.

   Namespaces in XML §3 @ncname-production [4], via XML 1.0 §2.3 [4]/[4a] — asked of the
   umbrella's transcription of those productions rather than of
   ALPHA-CHAR-P / ALPHANUMERICP, which is what this read until
   2026-08-30 and which is wrong in BOTH directions (it under-accepts
   the modifier letters in [#xF8-#x2FF] and over-accepts U+00AA, U+00B5
   and U+00BA). Reached from %VALID-KEY-NAME-P and
   %STATIC-QNAME-PARTS, both of which raise error codes on the answer.

   The citation moved with the delegation: this named section four of XML Names,
   and the production `NCName ::= Name - (Char* ':' Char*)` is §3 @production-sits-in-section-three.
   Which section that IS was not asserted here, because Namespaces in
   XML was not a tracked document and an unchecked deep-link is the
   failure this project has already paid for once.

   It is tracked now (specs/xml-names-rec3e.xml, 2026-08-30), so the
   answer can be stated and is: §4 @is-qualified-names is `Qualified Names`. Both halves
   are asserted, not asserted-by-me — tools/ncname-production.lisp
   extracts the section the NCName production actually sits under and
   its title from the document itself, so if either moves the
   gate says so. The original guess was not silly: that section is where QName
   is defined, and NCName reads like it belongs beside it."
  (xname:ncname-p s))

(defun %static-qname-parts (name code fname)
  "Split a QName-valued string into (values prefix local). PREFIX is a
   plain string for the lexical `prefix:local` form, or `(:uri URI)`
   for an EQName `Q{URI}local` — the same already-resolved shape
   RESOLVE-ATOMIC-TYPE-KEYWORD and XSD-NAMESPACE-DESIGNATOR-P use, so
   %RESOLVE-STATIC-PREFIX (its one caller here) needs no second
   convention.

   CODE is the spec error to raise when NAME is not a valid QName or
   its prefix is not in scope — XTDE1390 for system-property, XTDE1400
   for function-available, XTDE1428 for type-available. Each of these
   functions has its OWN code for the same two mistakes, which is why
   the code is a parameter rather than a constant.

   THE EQNAME FORM (F of docs/typing-rung-scope.md §11). Saxon accepts
   `type-available('Q{http://www.w3.org/2001/XMLSchema}integer')`; this
   function took only the lexical `prefix:local` form and raised for
   every EQName argument. Measured 2026-08-23: 6 truth-table cells,
   one cause. F&O 3.1's own definition of these functions passes $name
   as an xs:QName built by (the equivalent of) fn:QName / the EQName
   grammar, and XPath 3.1 §2 (EQName, URIQualifiedName) makes Q{} legal syntax for any lexical
   QName's source form, not only ones the parser sees directly."
  ;; an xs:QName by its expanded name, not its lexical form
  ;; (%XSLT-NAME-ARGUMENT, XSLT 4.0's PR 925)
  (let ((s (to-xpath-string (%xslt-name-argument name fname))))
    (if (and (> (length s) 1) (string= "Q{" s :end2 2))
        (let ((close (position #\} s)))
          (unless close
            (error "err:~A — ~A: ~S is not a valid EQName (no closing brace)"
                   code fname s))
          (let ((uri (cl-xml-vocabularies/eqname:normalize-braced-uri (subseq s 2 close)))
                (local (subseq s (1+ close))))
            (unless (%ncname-p local)
              (error "err:~A — ~A: ~S is not a valid EQName" code fname s))
            (values (list :uri uri) local)))
        (let* ((colon (position #\: s))
               (prefix (when colon (subseq s 0 colon)))
               (local (if colon (subseq s (1+ colon)) s)))
          (unless (and (%ncname-p local)
                       (or (null prefix) (%ncname-p prefix)))
            (error "err:~A — ~A: ~S is not a valid lexical QName" code fname s))
          (when (and prefix (null (%resolve-static-prefix prefix)))
            (error "err:~A — ~A: namespace prefix `~A' is not in scope"
                   code fname prefix))
          (values prefix local)))))

(defun %resolve-static-prefix (prefix)
  "URI for PREFIX in the static context, or NIL. PREFIX is a string,
   or `(:uri URI)` from %STATIC-QNAME-PARTS's EQName arm — already
   resolved, so it is simply unwrapped.

   `xsl` and `fn` are answered directly as a fallback: the static
   context reaches here through *STATIC-NAMESPACE-BINDINGS*, which a
   host may not have bound, and system-property('xsl:version') must
   not depend on that."
  ;; in a stylesheet expression, its element's in-scope namespaces ONLY
  ;; (NAV:RESOLVE-LEXICAL-QNAME-PREFIX, SCOPED): neither the stylesheet-wide
  ;; union nor the xsl / fn / xs fallback below, which is for a host with
  ;; no static context at all (internal record of 2026-12-13)
  (if (and (consp prefix) (eq (car prefix) :uri))
      (second prefix)
      (multiple-value-bind (uri scoped)
          (cl-xml-vocabularies/dom:resolve-lexical-qname-prefix prefix)
        (or uri
            (and (not scoped)
                 (cond ((equal prefix "xsl") +xsl-namespace-uri+)
                       ((equal prefix "fn")  "http://www.w3.org/2005/xpath-functions")
                       ((member prefix '("xs" "xsd") :test #'equal)
                        "http://www.w3.org/2001/XMLSchema")))))))

(defun fn:|system-property| (name)
  "fn:system-property($property-name as xs:string) => xs:string

   Unknown property, or one in any namespace but XSLT's: the empty
   string (§18.1). A name that is not a lexical QName, or one whose
   prefix is not in scope, is an error — err:XTDE1390.

   ONE PROPERTY DEPENDS ON WHERE IT IS ASKED.
   `xsl:supports-dynamic-evaluation` answers `yes` in a static
   expression and, when the caller has not enabled xsl:evaluate, `no`
   anywhere else — §8.2.4's rules 3 and 4 for a processor whose
   feature is DYNAMICALLY disabled, which is the regime this engine is
   in (the switch is a run-time binding, so static analysis cannot
   know the answer). See DYNAMIC-EVALUATION-AVAILABLE-P; the rules are
   carried verbatim in src/xslt/dynamic-evaluation-30.xml and checked
   by tools/dynamic-evaluation-guard.lisp.

   The override is applied to the TABLE's value rather than replacing
   it: the table entry is the capability claim, which is still what a
   static expression is told, and FN:AVAILABLE-SYSTEM-PROPERTIES must
   go on listing the property whatever its current value.

   ONE PROPERTY IS THE ENGINE'S OWN: `Q{urn:cl-xml-vocabularies:readings}profile' answers
   the readings in force (READING-PROFILE-DESCRIPTION: `default', or the bundle and every
   setting it departs by) — internal record of 2026-12-09, decision of 2026-12-06. The spec leaves a property outside
   XSLT's namespace to the implementation."
  (multiple-value-bind (prefix local)
      (%static-qname-parts name "XTDE1390" "fn:system-property")
    (let ((uri (if prefix (%resolve-static-prefix prefix) "")))
      (when (and (equal uri cl-xml-vocabularies/dom:+readings-namespace+) (equal local "profile"))
        (return-from fn:|system-property| (cl-xml-vocabularies/dom:reading-profile-description)))
      (if (and (equal uri +xsl-namespace-uri+)
               (equal local "supports-dynamic-evaluation")
               (not (dynamic-evaluation-available-p)))
          "no"
          (or (and (equal uri +xsl-namespace-uri+)
                   (xsl-system-property-value local))
              "")))))

(defun fn-schema-aware-p ()
  "This processor's answer to `xsl:is-schema-aware`, read from the one
   table that holds it.

   Exposed as a function so the XSLT validator can condition a rule on
   the capability rather than restating it — see XTSE1650. Two
   statements of the same fact is how a capability claim and the
   behaviour behind it drift apart."
  (cdr (assoc "is-schema-aware" +xsl-system-properties+ :test #'equal)))

(defun fn:|available-system-properties| ()
  "fn:available-system-properties() => xs:QName*

   Every property system-property would answer non-empty for — which
   is the relation the spec states, and the reason both read one
   table rather than two lists that can disagree. The engine's own
   `Q{urn:cl-xml-vocabularies:readings}profile' too, which system-property
   answers outside the table (internal record of 2026-12-09, decision of 2026-12-09; no W3C case counts
   or lists the whole sequence)."
  (append (mapcar (lambda (entry)
                    (make-xpath-qname +xsl-namespace-uri+ (car entry) "xsl"))
                  +xsl-system-properties+)
          (list (make-xpath-qname cl-xml-vocabularies/dom:+readings-namespace+ "profile" "rd"))))

(defvar *xslt-only-functions* nil
  "The evaluator's +XSLT-ONLY-FUNCTIONS+ (XSLT 3.0 appendix G.2 less F&O
   3.1's), filled by the evaluator, which loads after this file. NIL means
   it did not, which %EXCLUDED-FROM-STATIC-CONTEXT-P refuses rather than read
   as an empty table. Until internal record of 2026-12-04 (decision of 2026-12-04) looked up by name.")

(defun %excluded-from-static-context-p (uri local)
  "Inside a STATIC EXPRESSION (*IN-STATIC-EXPRESSION*), is the standard
   function URI:LOCAL one the static context does not contain? XSLT 3.0
   §9.7, statically known function signatures: \"The functions defined
   in [Functions and Operators 3.0] in the fn and math namespaces,
   together with: the functions element-available, function-available,
   type-available, available-system-properties, and system-property
   defined in this specification\" -- so every OTHER XSLT-defined
   function (+XSLT-ONLY-FUNCTIONS+, appendix G.2 less F&O 3.1's) is
   absent: \"The effect of this rule is to ensure that function-available
   returns true in respect of functions that can be called within the
   static expression\" (use-when-0407a: current, key,
   unparsed-entity-uri, unparsed-entity-public-id false; generate-id,
   system-property true). The table lives in the eval layer, loaded
   after this one, which fills *XSLT-ONLY-FUNCTIONS* with it — and a table
   not filled is an ERROR, not an empty table: when the table moved from
   the XSLT layer to eval (2026-10-07) a quiet NIL here excluded nothing,
   and use-when-0407a went red in the survey."
  (and *in-static-expression*
       (equal uri "http://www.w3.org/2005/xpath-functions")
       (progn
         (unless *xslt-only-functions*
           (error "%excluded-from-static-context-p: *XSLT-ONLY-FUNCTIONS*, the evaluator's +XSLT-ONLY-FUNCTIONS+, is not filled"))
         (and (member local *xslt-only-functions* :test #'string=)
              (not (member local '("element-available" "function-available"
                                   "type-available" "available-system-properties"
                                   "system-property")
                           :test #'string=))))))

(defparameter +xslt10-functions+
  '(;; XPath 1.0 §4, the core function library
    "last" "position" "count" "id" "local-name" "namespace-uri" "name"
    "string" "concat" "starts-with" "contains" "substring-before"
    "substring-after" "substring" "string-length" "normalize-space"
    "translate" "boolean" "not" "true" "false" "lang" "number" "sum"
    "floor" "ceiling" "round"
    ;; XSLT 1.0 §12, XSLT 1.0 §14 and XSLT 1.0 §15, the functions XSLT 1.0 adds
    "document" "key" "format-number" "current" "unparsed-entity-uri"
    "generate-id" "system-property" "element-available" "function-available")
  "The 36 functions of an XSLT 1.0 processor's default function namespace,
   the set function-available() answers under *FUNCTION-AVAILABLE-XSLT10-SET*.")

(defvar *function-available-xslt10-set* nil
  "Whether function-available(), asked under XSLT 1.0 behaviour (XPath 1.0
   compatibility mode), answers as a 1.0 host answers it: a function of the
   default function namespace is available only when it is one of
   +XSLT10-FUNCTIONS+ (XSLT 1.0 §15: `The function returns true if and only
   if the expanded-name is the name of a function in the function
   library'), so a 1.0 stylesheet's guard takes its 1.0 branch — WPT's
   functions.tentative cells. An extension function's answer (exsl:node-set)
   is unchanged, and a call is unchanged: the switch moves the answer only.
   NIL, the default, answers from the static context at every version; the
   browser profile (XSLT:+HOST-PROFILES+' :browser, decision of 2026-11-29) binds it
   true.")

(defvar *xpath-1.0-compat-reader* nil
  "A function of no arguments answering whether XPath 1.0 compatibility
   mode is in force where it is called (EVAL::*XPATH-1.0-COMPAT*), filled by
   the evaluator, which loads after this file; NIL without it. Until
   internal record of 2026-12-04 (decision of 2026-12-04) the variable was looked up by name.")

;; FN:|DOCUMENT|'s door for its second argument; here, below the reader it
;; asks for XPath 1.0 compatibility mode, so the variable is declared where
;; the function is compiled (internal record of 2026-12-08).
(defun %document-second-argument (base)
  "Refuse fn:document's second argument BASE (as the call door hands it: NIL
   for the empty sequence, one item, or a list of items) when it does not
   match the parameter's type at the level in force (CK:*LANGUAGE-VERSION*),
   with err:XPTY0004; otherwise return NIL. FN:|DOCUMENT| calls it only when a
   second argument was supplied.

   No declared signature reaches this position: the F&O signature index holds
   no XSLT function, and *FN-ARG-CONVENTIONS* gives it :node, which unwraps a
   singleton and refuses nothing. Until internal record of 2026-12-08 the function took the first
   item of a list and ignored anything that was not a node, so `()', a string
   and two nodes each resolved against the static base (internal record of 2026-12-07 F9; decision
   1736, matching the port's decision of 2026-12-07).

   At 3.0 the type is node(): spec:xslt-30#func-document “fn:document”: `The
   XPath rules for function calling ensure that it is a type error if the
   supplied value of the second argument is anything other than a single
   node', and spec:xpath-31#id-function-conversion-rules “Function Conversion
   Rules”: `If, after the above conversions, the resulting value does not
   match the expected type according to the rules for SequenceType Matching,
   a type error is raised [err:XPTY0004]'. So an options map is refused at 3.0
   (internal record of 2026-12-08, decision of 2026-12-08, settling internal record of 2026-12-07's question 2 and decision
   1803; until then a map was read at every level): the map is fn:doc#2's,
   and the two arrive together, at 4.0.

   At 4.0 the type is (map(*)|node())?: spec:xslt-40#func-document
   “fn:document”: `The second argument, if present, may be either a node, or
   an options map' — so the empty sequence matches, a map is read by fn:doc#2's
   reader (%XML-PARSE-OPTIONS) under its policy (%WITH-EXTERNAL-TRUST), and a
   string or two nodes do not (spec:xpath-40#id-eval-static-function-call: `a type error will be
   raised if the value (after coercion) does not match the required type').

   In XPath 1.0 compatibility mode (*XPATH-1.0-COMPAT-READER*) the value is
   first replaced by its first item, and that is judged as above (internal record of 2026-12-08,
   decision of 2026-12-08; until then the mode admitted anything):
   spec:xslt-30#func-document “fn:document”: `If XPath 1.0 compatibility mode is enabled, then a
   sequence of nodes may be supplied, and the first node in the sequence will
   be used', and spec:xpath-31#id-function-conversion-rules “Function
   Conversion Rules”: `If the expected type calls for a single item or
   optional single item (examples: ... node(), node()?, ...), then the value V
   is effectively replaced by V[1]' — so two nodes take the first, and the
   empty sequence, a string and an integer are still refused at 3.0. node() is
   neither xs:string nor xs:double, so the mode's string() and number()
   conversions do not reach it.

   Left as it was: the 1.0 host's empty node-set
   (*DOCUMENT-EMPTY-BASE-RESOLVES-NOTHING*)."
  (let* ((all (mapcar #'xt:unwrap (if (listp base) base (list base))))
         (items (if (and all *xpath-1.0-compat-reader* (funcall *xpath-1.0-compat-reader*))
                    (list (first all))
                    all))
         (at-40 (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
         ;; an options map only in a 4.0 region (internal record of 2026-12-08, decision of 2026-12-08)
         (fits (every (lambda (item)
                        (or (cl-xml-vocabularies/dom:node-p item) (and at-40 (xm:xdm-map-p item))))
                      items)))
    (unless (or (and (null items) *document-empty-base-resolves-nothing*)
                (and fits (if at-40 (<= (length items) 1) (= (length items) 1))))
      (error "err:XPTY0004 — fn:document: the second argument must be ~:[a single node~;~
              a node, an options map or the empty sequence~], not ~a"
             at-40
             (cond ((null items) "the empty sequence")
                   ((cdr items) (format nil "a sequence of ~D items" (length items)))
                   ((and (not at-40) (xm:xdm-map-p (first items)))
                    "an options map (a 4.0 region's only)")
                   (t "an item that is neither a node nor a map"))))))

(defun %outside-xslt10-set-p (uri local)
  "Under *FUNCTION-AVAILABLE-XSLT10-SET* and XPath 1.0 compatibility mode
   (EVAL::*XPATH-1.0-COMPAT*, read through *XPATH-1.0-COMPAT-READER*: the
   eval layer loads after this one), is URI:LOCAL a default-namespace
   function outside +XSLT10-FUNCTIONS+?"
  (and *function-available-xslt10-set*
       (equal uri "http://www.w3.org/2005/xpath-functions")
       *xpath-1.0-compat-reader*
       (funcall *xpath-1.0-compat-reader*)
       (not (member local +xslt10-functions+ :test #'string=))))

(defvar *named-function-lookup* nil
  "The evaluator's named-function lookup, (QNAME ARITY) to a function item or
   NIL — EVAL::LOOKUP-NAMED-FUNCTION-AS-ITEM's symbol, the one fn:function-
   lookup asks — filled by the evaluator, which loads after this file; NIL
   without it, where nothing is available. Until internal record of 2026-12-04 (decision of 2026-12-04)
   looked up by name.")

(defun fn:|function-available| (name &optional arity)
  "fn:function-available($name as xs:string, $arity as xs:integer?)
   => xs:boolean

   Asked of the SAME lookup fn:function-lookup uses, so the two cannot
   disagree about what exists. Without an arity the question is
   whether ANY arity is available; the search stops at 8, which is
   past every arity in the library."
  (let ((lookup *named-function-lookup*))
    (if (null lookup)
        :false
        (multiple-value-bind (prefix local)
            (%static-qname-parts name "XTDE1400" "fn:function-available")
          (let* ((uri (if prefix
                          (%resolve-static-prefix prefix)
                          ;; An unprefixed function name is in the
                          ;; DEFAULT FUNCTION namespace, not in no
                          ;; namespace (XPath 3.1 §2.1.1).
                          "http://www.w3.org/2005/xpath-functions"))
                 (qname (and uri (make-xpath-qname uri local)))
                 (arities (if arity
                              (list (round (if (numberp arity)
                                               arity
                                               (or (parse-integer
                                                    (to-xpath-string arity)
                                                    :junk-allowed t)
                                                   0))))
                              (loop for a from 0 to 8 collect a))))
            (if (or (null qname)
                    (%excluded-from-static-context-p uri local)
                    (%outside-xslt10-set-p uri local))
                :false
                (if (some (lambda (a)
                            (handler-case (and (funcall lookup qname a) t)
                              (error () nil)))
                          arities)
                    :true
                    :false)))))))

(defun fn:|element-available| (name)
  "fn:element-available($name as xs:string) => xs:boolean

   True for an xsl: element this compiler implements, and for an
   extension element it implements (*EXTENSION-ELEMENTS*: EXSLT common's
   exsl:document since internal record of 2026-11-29, decision of 2026-11-29) unless the host withholds
   them. Everything else — every other extension namespace's element — is
   false.

   xsl:evaluate IS such an instruction and is in the list, but its
   answer is not a constant: it is available in a static expression,
   and elsewhere only when the caller has enabled it (§8.2.4 rules 1
   and 2, XSLT 3.0 §27.6). Same predicate as FN:SYSTEM-PROPERTY's, so the two
   functions cannot disagree about the same feature.

   Until 2026-08-29 `evaluate` was simply ABSENT from
   +XSLT-INSTRUCTION-NAMES+, so every one of the four answers was
   `false`. Three of the four are wrong that way; the fourth — a
   run-time call with the feature disabled — was right, and looked
   like evidence that the distinction was implemented here. It was
   evidence of a missing name in a list."
  ;; XTDE1440, not XTDE1425 — verified against the REC 2026-08-19 via
  ;; error-1440a/b. XTDE1425 is a DIFFERENT error entirely (extension
  ;; function evaluation under XSLT 1.0 backwards-compatible mode);
  ;; the code here was simply mis-assigned, and function-available's
  ;; XTDE1400 / type-available's XTDE1428 were checked at the same
  ;; time and confirmed correct.
  (multiple-value-bind (prefix local)
      (%static-qname-parts name "XTDE1440" "fn:element-available")
    ;; an unprefixed name takes the default namespace in scope, if any:
    ;; `If there is a default namespace in scope, then it is used to
    ;; expand an unprefixed lexical QName' (XSLT 3.0 §24.2.2) — the
    ;; ("" . URI) binding the static context carries
    (let ((uri (if prefix
                   (%resolve-static-prefix prefix)
                   (or (cdr (assoc "" cl-xml-vocabularies/dom:*static-namespace-bindings*
                                   :test #'equal))
                       ""))))
      (if (or (and (equal uri +xsl-namespace-uri+)
                   (or (member local *xslt-instruction-names* :test #'equal)
                       (member local *xslt-element-names* :test #'equal))
                   (or (not (equal local "evaluate"))
                       (dynamic-evaluation-available-p)))
              ;; an implemented extension element (exsl:document), unless
              ;; the host withholds it: spec:xslt-30#func-element-available
              ;; “fn:element-available” — true `if and only if the processor
              ;; has an implementation available of an extension
              ;; instruction with the given expanded QName'
              (extension-element-implementation uri local))
          :true
          :false))))

(defvar *schema-type-finder* nil
  "The evaluator's FIND-IN-SCOPE-SCHEMA-TYPE, (URI LOCAL) to the schema type
   an xsl:import-schema put in scope or NIL, filled by the evaluator, which
   loads after this file; NIL without it. Until internal record of 2026-12-04 (decision of 2026-12-04)
   looked up by name.")

(defun fn:|type-available| (name)
  "fn:type-available($name as xs:string) => xs:boolean

   The in-scope schema types are the built-in XSD ones — this engine
   is not schema-aware (system-property('xsl:is-schema-aware') says
   so), so no imported type can be in scope and the question reduces
   to whether the name is a built-in."
  (multiple-value-bind (prefix local)
      (%static-qname-parts name "XTDE1428" "fn:type-available")
    (let ((uri (if prefix (%resolve-static-prefix prefix) "")))
      ;; Case-EXACT, through the type's name-symbol (T-A2 review).
      ;; This used to upcase LOCAL into KEYWORD and ask the spine, so
      ;; type-available('xs:INTEGER') was true: the identity re-derived
      ;; from the spelling, the same defect RESOLVE-ATOMIC-TYPE-KEYWORD
      ;; had. The non-atomic XSD names the spine cannot carry are
      ;; named literally and case-exactly.
      (if (or (and (equal uri "http://www.w3.org/2001/XMLSchema")
                   (or (xt:type-symbol-for-name local)
                       (member local '("IDREFS" "NMTOKENS" "ENTITIES"   ; list types
                                       "anySimpleType" "anyType" "numeric"
                                       ;; the complex built-in XDM 3.1 §2.7.1
                                       ;; adds (type-available-0146/0147)
                                       "untyped")
                               :test #'string=)))
              ;; a type an xsl:import-schema put in scope — XSLT 3.0
              ;; §3.14; this engine IS schema-aware now, and
              ;; type-available('shortString') answered false
              ;; (type-available-0149, 2026-10-05)
              (and uri *schema-type-finder* (funcall *schema-type-finder* uri local)))
          :true
          :false))))
