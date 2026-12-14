# Indexed Navigator for Large XML Documents

<!-- audience: contributor -->

> **Status: FUTURE WORK (post-XSLT-2).** Not blocking the XPath 3.1 or XSLT 2
> tracks. The existing FXML/CXML navigators are correct and fast enough for
> documents that fit comfortably in memory. Revisit once real large-document
> workloads arrive, or as the natural substrate for `xsl:key` after XSLT 2
> core is in place. Streaming (XSLT 3.0) explicitly does NOT use this — it
> needs a separate pull-based backend.

Design document for a navigator backend that replaces naive tree traversal
with pre/post numbering, structural indexes, and memoized string-values.
Same CLOS generic protocol (`nav:axis-child`, `nav:string-value`, etc.),
different backend. Targets 100MB+ documents with O(1) ancestor/descendant
tests and O(k) axis traversal (k = result size).

## 1. Architecture Overview

```
                    +---------------------+
                    |  eval-path          |
                    |  apply-step         |
                    |  traverse-axis      |
                    +--------+------------+
                             |
                    nav:axis-child, nav:axis-descendant, ...
                    nav:node-test-matches-p
                    nav:string-value
                             |
              +--------------+--------------+
              |              |              |
      fxml-navigator  cxml-navigator  indexed-navigator
      (dom:node)      (cdom:node)     (indexed-node)
```

The evaluator calls the same generic functions. The indexed navigator
provides methods specialized on `indexed-node` (a struct, not a DOM node)
that answer axis queries via array lookups and sorted scans instead of
pointer chasing.

## 2. Pre/Post Numbering Scheme

Every node gets four integers assigned during a single document-order walk:

```
(defstruct indexed-node
  (pre   0 :type fixnum)   ; document-order rank (DFS entry)
  (post  0 :type fixnum)   ; DFS exit number
  (depth 0 :type fixnum)   ; tree depth (root = 0)
  (parent-pre -1 :type fixnum) ; pre number of parent (-1 for root)
  ;; Node identity
  (kind  :element :type keyword)  ; :document :element :text :comment :pi :attribute
  (local-name  nil :type (or null string))
  (namespace-uri "" :type string)
  (qualified-name "" :type string)
  ;; Payload
  (string-value nil :type (or null string))  ; memoized, computed eagerly
  (attributes nil :type list)    ; list of indexed-node (kind :attribute)
  ;; Child span for direct children (indexes into pre-ordered array)
  (first-child-pre -1 :type fixnum)
  (last-child-pre  -1 :type fixnum))
```

### Key properties of pre/post numbering

Given nodes `u` and `v`:

| Relationship            | Test                                        |
|-------------------------|---------------------------------------------|
| `u` is ancestor of `v`  | `u.pre < v.pre` AND `u.post > v.post`      |
| `u` is descendant of `v`| `v.pre < u.pre` AND `v.post > u.post`      |
| `u` precedes `v`        | `u.pre < v.pre` AND `u.post < v.post`      |
| `u` follows `v`         | `u.pre > v.pre` AND `u.post > v.post`      |
| `u` is parent of `v`    | ancestor test AND `u.depth = v.depth - 1`  |
| `u` is child of `v`     | descendant test AND `u.depth = v.depth + 1` |
| Document order           | Sort by `pre`                               |

All tests are O(1) per node pair. No tree walking required.

## 3. Core Data Structure: The Document Store

```lisp
(defstruct indexed-document
  ;; Pre-ordered node array: nodes[i].pre = i
  (nodes     #() :type (simple-array indexed-node (*)))
  ;; Post-to-pre mapping: post-to-pre[post-number] = pre-number
  (post-to-pre #() :type (simple-array fixnum (*)))
  ;; Indexes (see section 4)
  (name-index     (make-hash-table :test 'equal))  ; local-name -> sorted pre list
  (qname-index    (make-hash-table :test 'equal))  ; (ns . local) -> sorted pre list
  (attr-name-index (make-hash-table :test 'equal)) ; attr-local-name -> sorted pre list (of owning elements)
  (attr-value-index (make-hash-table :test 'equal)) ; (attr-name . value) -> sorted pre list
  ;; Document metadata
  (node-count 0 :type fixnum)
  (max-depth  0 :type fixnum))
```

The `nodes` array is the primary store. Since `nodes[i].pre = i`, any
pre number is a direct array index -- O(1) node lookup.

## 4. Indexes

### 4.1 Element Name Index

```
name-index: local-name (string) -> #(pre1 pre2 pre3 ...)
```

Sorted vector of pre numbers for all elements with that local name.
Built eagerly during the parse walk. Used to accelerate `child::foo`,
`descendant::foo`, and `//foo` patterns.

### 4.2 Qualified Name Index

```
qname-index: (namespace-uri . local-name) -> #(pre1 pre2 ...)
```

Same structure, keyed by (ns . local) pair. For namespace-aware queries.

### 4.3 Attribute Name Index

```
attr-name-index: attr-local-name -> #(owner-pre1 owner-pre2 ...)
```

Maps attribute names to the pre numbers of their owning elements.
Accelerates `@foo` lookups.

### 4.4 Attribute Value Index

```
attr-value-index: (attr-name . value) -> #(owner-pre1 ...)
```

For common XPath patterns like `//div[@class='foo']`. Only built for
attributes that appear in predicates (populated lazily on first
predicate evaluation, or eagerly for `@id` and `@xml:id`).

### 4.5 Text Content Index (Optional, Lazy)

For `contains()`, `starts-with()`, and text equality predicates on
large documents. Built lazily on first use. Could use a suffix array
or simple inverted index depending on query patterns.

## 5. Axis Implementation via Pre/Post

### 5.1 child axis

Children of node `u` have `u.pre < c.pre < u.post` AND
`c.depth = u.depth + 1`. Stored directly in the child span:

```lisp
(defmethod nav:axis-child ((node indexed-node))
  (let* ((doc (indexed-node-document node))
         (nodes (indexed-document-nodes doc)))
    ;; Scan from first-child-pre to last-child-pre,
    ;; collecting only depth = node.depth + 1
    (loop with target-depth = (1+ (indexed-node-depth node))
          for i from (indexed-node-first-child-pre node)
                  to (indexed-node-last-child-pre node)
          for candidate = (aref nodes i)
          when (= (indexed-node-depth candidate) target-depth)
          collect candidate)))
```

Alternative: store explicit child list per node (uses more memory but
O(k) instead of scanning non-child descendants). For very deep trees,
child span scan is still fast since it only visits the subtree.

### 5.2 descendant axis

All descendants of `u` are nodes with pre in `(u.pre+1 .. u.post)`:

```lisp
(defmethod nav:axis-descendant ((node indexed-node))
  (let* ((doc (indexed-node-document node))
         (nodes (indexed-document-nodes doc)))
    (loop for i from (1+ (indexed-node-pre node))
                below (indexed-node-post node)
          collect (aref nodes i))))
```

Already in document order. O(k) where k = subtree size.

### 5.3 descendant with name test (Staircase Join)

The critical optimization. When the evaluator requests
`descendant::foo`, don't scan the entire subtree -- intersect with
the name index:

```lisp
(defun axis-descendant-named (node local-name doc)
  "Staircase join: intersect descendant range with name index."
  (let* ((candidates (gethash local-name (indexed-document-name-index doc)))
         (lo (1+ (indexed-node-pre node)))
         (hi (indexed-node-post node)))
    (when candidates
      ;; Binary search for first candidate >= lo
      (let ((start (sorted-vector-lower-bound candidates lo)))
        (loop for i from start below (length candidates)
              for pre = (aref candidates i)
              while (< pre hi)
              collect (aref (indexed-document-nodes doc) pre))))))
```

This is the essence of the Staircase Join from BaseX/Natix. For
`//item` on a document with 10M nodes but only 50K `<item>` elements,
this visits 50K candidates with a binary search, not 10M nodes.

### 5.4 ancestor axis

Ancestors of `u`: walk parent-pre chain upward. O(d) where d = depth:

```lisp
(defmethod nav:axis-ancestor ((node indexed-node))
  (let* ((doc (indexed-node-document node))
         (nodes (indexed-document-nodes doc))
         (result '()))
    (loop for p = (indexed-node-parent-pre node)
                then (indexed-node-parent-pre (aref nodes p))
          while (>= p 0)
          do (push (aref nodes p) result))
    (nreverse result)))  ; reverse doc order (nearest first)
```

### 5.5 following-sibling / preceding-sibling

Children of the same parent, filtered by pre number:

```lisp
(defmethod nav:axis-following-sibling ((node indexed-node))
  (let ((parent-pre (indexed-node-parent-pre node)))
    (when (>= parent-pre 0)
      (let* ((parent (aref nodes parent-pre))
             (children (nav:axis-child parent)))
        (loop for c in children
              when (> (indexed-node-pre c) (indexed-node-pre node))
              collect c)))))
```

### 5.6 following / preceding axes

Following nodes: `v.pre > u.pre` AND `v.post > u.post` (not a
descendant). Scan from `u.post` to end of document:

```lisp
(defmethod nav:axis-following ((node indexed-node))
  (let* ((doc (indexed-node-document node))
         (nodes (indexed-document-nodes doc))
         (n (indexed-document-node-count doc))
         (my-post (indexed-node-post node)))
    ;; Everything with pre > post (since post >= pre for all descendants,
    ;; and non-descendants after us have pre > our post)
    ;; Actually: use post-to-pre mapping. Nodes following us in document
    ;; order and not our descendants have pre >= (post+1) when we use
    ;; the property that post(u) = max(pre of u's subtree) + offset.
    ;; Simpler: scan from post+1 onward in pre order, they're all following.
    (loop for i from (1+ (indexed-node-post node)) below n
          for candidate = (aref nodes i)
          ;; Skip: not needed, all nodes after post are following
          collect candidate)))
```

Wait -- this needs care. With standard pre/post numbering (pre = DFS
entry, post = DFS exit), the pre-order array has descendants
interleaved. The correct approach:

**Following**: All nodes `v` where `v.pre > u.pre` AND NOT
`u` is ancestor of `v`. Equivalently: `v.pre > u.post` in the
**post-order exit** sense. Since we store nodes in pre-order and
`post(u)` is the DFS exit, following nodes are those with
`pre > post(u)` ... but that's not right either because pre and post
are on different scales.

Better approach using the **extended pre-order** scheme from BaseX:
assign pre numbers as DFS entry order AND size = (number of descendants).
Then descendants of `u` occupy pre range `[u.pre+1, u.pre+u.size]`,
and following nodes have `pre > u.pre + u.size`.

Let me revise the node structure:

```lisp
(defstruct indexed-node
  (pre    0 :type fixnum)   ; DFS entry order = array index
  (size   0 :type fixnum)   ; number of descendants (not counting self)
  (depth  0 :type fixnum)
  (parent-pre -1 :type fixnum)
  ;; ... rest unchanged
  )
```

Now:
- Descendants of `u`: pre in `[u.pre+1, u.pre+size]`
- Following of `u`: pre in `[u.pre+size+1, doc.node-count)`
- Preceding of `u`: pre in `[0, u.pre)` minus ancestors

This is simpler and avoids the separate post array entirely.

### 5.6 (revised) following / preceding with pre+size

```lisp
(defmethod nav:axis-following ((node indexed-node))
  (let* ((doc (indexed-node-document node))
         (nodes (indexed-document-nodes doc))
         (start (+ (indexed-node-pre node) (indexed-node-size node) 1))
         (n (indexed-document-node-count doc)))
    (loop for i from start below n
          collect (aref nodes i))))

(defmethod nav:axis-preceding ((node indexed-node))
  ;; All nodes with pre < node.pre, excluding ancestors.
  ;; Ancestors have pre < node.pre but node.pre <= anc.pre + anc.size.
  (let* ((doc (indexed-node-document node))
         (nodes (indexed-document-nodes doc))
         (my-pre (indexed-node-pre node))
         (result '()))
    (loop for i from (1- my-pre) downto 0
          for candidate = (aref nodes i)
          ;; Skip ancestors: candidate is ancestor if
          ;; my-pre <= candidate.pre + candidate.size
          unless (<= my-pre (+ (indexed-node-pre candidate)
                               (indexed-node-size candidate)))
          do (push candidate result))
    result))  ; already reverse document order
```

## 6. Revised Node Structure (Final)

```lisp
(defstruct (indexed-node (:conc-name inode-))
  ;; Structural position
  (pre        0 :type fixnum)   ; DFS entry order = index into nodes array
  (size       0 :type fixnum)   ; # descendants (subtree occupies pre..pre+size)
  (depth      0 :type fixnum)   ; tree depth, root=0
  (parent-pre -1 :type fixnum)  ; pre of parent, -1 for document root
  ;; Node identity
  (kind       :element :type keyword)
  (local-name  nil :type (or null simple-string))
  (ns-uri      ""  :type simple-string)
  (qname       ""  :type simple-string)
  ;; Payload (eagerly computed)
  (string-value nil :type (or null simple-string))
  (attributes   nil :type list)   ; list of indexed-node with kind :attribute
  ;; Backpointer to document
  (document    nil :type (or null indexed-document)))
```

Memory estimate per node: ~160 bytes (8 fixnums + 4 string pointers +
list pointer + document pointer + struct overhead). For 10M nodes,
that's ~1.6 GB for the node array alone. This is acceptable for
in-memory operation on modern hardware, but motivates the
memory-mapped option (section 10).

## 7. Building the Index

### 7.1 SAX-Based Construction

Parse with SAX (not DOM) to avoid building a DOM tree we'll discard:

```lisp
(defun build-indexed-document (source)
  "Parse XML source into an indexed-document using SAX."
  (let ((builder (make-instance 'index-builder)))
    (cxml:parse source builder)
    (finalize-indexed-document builder)))
```

The `index-builder` is a SAX handler that:

1. **start-element**: Push node onto stack, assign pre number
   (incrementing counter), record depth, parent-pre from stack top.
2. **characters**: Create text node, assign pre, compute string-value
   directly from character data.
3. **end-element**: Pop stack, compute size = (current-pre - node.pre),
   compute string-value by concatenating descendant text nodes.
4. **Finalize**: Convert node vector to simple-array, build name indexes.

Single-pass construction. O(n) time and space.

### 7.2 Index Construction

After the node array is built:

```lisp
(defun build-name-indexes (doc)
  (let ((name-idx (indexed-document-name-index doc))
        (qname-idx (indexed-document-qname-index doc))
        (nodes (indexed-document-nodes doc)))
    (loop for i below (length nodes)
          for node = (aref nodes i)
          when (eq (inode-kind node) :element)
          do (let ((ln (inode-local-name node))
                   (ns (inode-ns-uri node)))
               (push i (gethash ln name-idx))
               (push i (gethash (cons ns ln) qname-idx))))
    ;; Convert push-accumulated lists to sorted vectors
    (maphash (lambda (k v)
               (setf (gethash k name-idx)
                     (coerce (nreverse v) '(simple-array fixnum (*)))))
             name-idx)
    (maphash (lambda (k v)
               (setf (gethash k qname-idx)
                     (coerce (nreverse v) '(simple-array fixnum (*)))))
             qname-idx)))
```

Since we iterate in pre-order, the pushed lists are already in
descending pre order; `nreverse` gives ascending. O(n) total.

## 8. Staircase Join Integration

The Staircase Join optimization requires the evaluator to pass the
name test down to the axis function, rather than traversing all nodes
then filtering. Two approaches:

### 8.1 Approach A: Fused traverse-axis + node-test

Add an optional `node-test` parameter to axis generics:

```lisp
(defgeneric axis-descendant (node &key node-test document)
  ;; Default method: walk tree, filter afterward (existing behavior)
  ;; Indexed method: use staircase join when node-test is a name
  )
```

**Rejected** -- changes the generic protocol for all backends.

### 8.2 Approach B: Specialize node-test-matches-p to do pre-filtering

The evaluator already calls `node-test-matches-p` in `apply-step`.
We can keep that pattern but make `traverse-axis` index-aware for
the indexed backend by specializing `apply-step` behavior:

**Rejected** -- `apply-step` is a function, not a generic.

### 8.3 Approach C: Override at the axis level with a wrapper generic

Define a new generic `traverse-axis-filtered` that the evaluator
calls instead of the separate traverse + filter pattern:

```lisp
(defgeneric traverse-axis-filtered (node axis-kw node-test)
  (:method ((node t) axis-kw node-test)
    ;; Default: fall back to existing traverse + filter
    (let ((candidates (traverse-axis node axis-kw)))
      (remove-if-not (lambda (n) (node-test-matches-p n node-test axis-kw))
                     candidates))))

(defmethod traverse-axis-filtered ((node indexed-node) (axis-kw (eql :descendant)) node-test)
  ;; Staircase join when node-test is a name string
  (if (stringp node-test)
      (axis-descendant-named node node-test (inode-document node))
      (call-next-method)))

(defmethod traverse-axis-filtered ((node indexed-node) (axis-kw (eql :descendant-or-self)) node-test)
  (let ((desc (traverse-axis-filtered node :descendant node-test)))
    (if (node-test-matches-p node node-test axis-kw)
        (cons node desc)
        desc)))

(defmethod traverse-axis-filtered ((node indexed-node) (axis-kw (eql :child)) node-test)
  ;; For named child, scan children only (already O(k)), no join needed.
  ;; But could use name-index intersected with child range for nodes with
  ;; thousands of children.
  (call-next-method))
```

Then modify `apply-step` in eval.lisp to call `traverse-axis-filtered`
instead of separate `traverse-axis` + `node-test-matches-p` filter.
The default method preserves existing behavior for FXML/CXML backends.

**This is the recommended approach.** Minimal eval.lisp change, backward
compatible, enables staircase join only for indexed backend.

### 8.4 Change to apply-step

Current:
```lisp
;; In apply-step:
(let ((candidates (traverse-axis node axis-kw)))
  (remove-if-not (lambda (n) (node-test-matches-p n node-test axis-kw))
                 candidates))
```

Proposed:
```lisp
;; In apply-step:
(traverse-axis-filtered node axis-kw node-test)
```

One-line change. The default method on `t` does exactly what the
current code does.

## 9. String-Value Memoization

String-value is computed eagerly during SAX parsing and stored in
`inode-string-value`. For element nodes, this is the concatenation of
all descendant text content (computed bottom-up during end-element
events).

```lisp
(defmethod nav:string-value ((node indexed-node))
  (inode-string-value node))
```

Zero-cost at query time. The memory cost is the strings themselves,
which already exist in the DOM -- we're just keeping them instead of
recomputing on every `string-value` call. For a 100MB document, total
string-value storage is bounded by O(document-size) since each
character appears in at most O(depth) string-values. In practice,
element string-values share structure with text node values via
displaced arrays or copy.

### 9.1 Lazy Alternative

If memory is tight, compute string-value lazily and cache:

```lisp
(defmethod nav:string-value ((node indexed-node))
  (or (inode-string-value node)
      (setf (inode-string-value node)
            (compute-string-value-from-descendants node))))
```

## 10. Memory-Mapped Storage

For documents exceeding available RAM, a memory-mapped backend stores
the node array and string table on disk:

### 10.1 File Layout

```
[Header: 64 bytes]
  magic, version, node-count, string-table-offset, index-offset

[Node Array: node-count * 48 bytes]
  Each node: pre(8) size(8) depth(4) parent-pre(8) kind(1)
             local-name-offset(4) ns-uri-offset(4) qname-offset(4)
             string-value-offset(4) string-value-length(4)

[String Table: variable]
  Concatenated UTF-8 strings, referenced by offset+length

[Name Index: variable]
  Serialized hash tables mapping name -> sorted pre vectors
```

### 10.2 Access via mmap

```lisp
(defun open-indexed-document (path)
  "Memory-map a pre-built indexed document file."
  (let ((fd (sb-posix:open path sb-posix:o-rdonly)))
    (sb-posix:mmap nil file-size
                   sb-posix:prot-read
                   sb-posix:map-private
                   fd 0)))
```

Node access becomes pointer arithmetic into the mmap'd region.
The OS handles paging -- only touched pages are loaded.

### 10.3 When to Use

| Document Size | Strategy |
|---------------|----------|
| < 100 MB      | In-memory indexed-document (struct array) |
| 100 MB - 1 GB | In-memory with lazy string-values |
| > 1 GB        | Memory-mapped file |

The mmap path requires a separate build step (parse to file), but
amortizes across multiple queries on the same document.

## 11. CLOS Integration

### 11.1 Navigator Methods

Every generic in the navigator protocol gets a method on
`indexed-node`:

```lisp
(defmethod nav:node-p ((x indexed-node)) t)
(defmethod nav:node-type ((n indexed-node)) (inode-kind n))
(defmethod nav:local-name ((n indexed-node)) (inode-local-name n))
(defmethod nav:namespace-uri ((n indexed-node)) (inode-ns-uri n))
(defmethod nav:qualified-name ((n indexed-node)) (inode-qname n))

(defmethod nav:parent-node ((n indexed-node))
  (let ((pp (inode-parent-pre n)))
    (when (>= pp 0)
      (aref (indexed-document-nodes (inode-document n)) pp))))

(defmethod nav:child-nodes ((n indexed-node))
  (nav:axis-child n))

(defmethod nav:attributes ((n indexed-node))
  (inode-attributes n))

(defmethod nav:string-value ((n indexed-node))
  (inode-string-value n))

(defmethod nav:document-element ((n indexed-node))
  ;; Document node is pre=0, document-element is pre=1
  (when (eq (inode-kind n) :document)
    (aref (indexed-document-nodes (inode-document n)) 1)))
```

### 11.2 Axis Functions

The axis functions in navigator.lisp are currently plain `defun`s,
not generics. To allow dispatch, either:

**Option A**: Convert to generics with default methods calling the
existing defun bodies. The indexed-navigator adds `:before`/`:around`
or primary methods specialized on `indexed-node`.

**Option B**: Keep axis functions as defuns but have them check the
node type and dispatch:

```lisp
(defun axis-descendant (node)
  (if (indexed-node-p node)
      (indexed-axis-descendant node)
      ;; existing walk code
      ...))
```

**Option A is cleaner** and follows the existing CLOS pattern. Axis
functions become generics with `(node t)` default methods containing
the current bodies:

```lisp
(defgeneric axis-child (node)
  (:method ((node t)) (child-nodes node)))

(defgeneric axis-descendant (node)
  (:method ((node t))
    (let ((result '()))
      (labels ((walk (n)
                 (dolist (child (child-nodes n))
                   (push child result)
                   (walk child))))
        (walk node))
      (nreverse result))))

;; Indexed specializations:
(defmethod axis-descendant ((node indexed-node))
  (let* ((doc (inode-document node))
         (nodes (indexed-document-nodes doc)))
    (loop for i from (1+ (inode-pre node))
              to (+ (inode-pre node) (inode-size node))
          collect (aref nodes i))))
```

This is a non-breaking change: existing callers see identical behavior.

## 12. Implementation Plan

### Phase 1: Core Data Structures

1. Define `indexed-node` struct and `indexed-document` struct
2. SAX-based builder: parse XML to pre-ordered node array
3. Compute pre, size, depth, parent-pre during SAX walk
4. Eager string-value computation (bottom-up during end-element)
5. Build name-index and qname-index

Deliverable: `(build-indexed-document source)` returns an
`indexed-document` with correct structural numbering.

### Phase 2: Navigator Protocol Methods

1. Convert axis functions from `defun` to `defgeneric` (preserve
   existing behavior as default methods)
2. Implement all navigator generics for `indexed-node`
3. Implement axis methods:
   - `axis-child`: scan pre range at target depth
   - `axis-descendant`: slice pre range `[pre+1, pre+size]`
   - `axis-ancestor`: walk parent-pre chain
   - `axis-following-sibling` / `axis-preceding-sibling`: parent's children
   - `axis-following`: scan from `pre+size+1`
   - `axis-preceding`: scan backward, skip ancestors
   - `axis-self`, `axis-attribute`, `axis-parent`: trivial
4. Verify: all QT3 tests pass with indexed backend

### Phase 3: Staircase Join

1. Define `traverse-axis-filtered` generic
2. Modify `apply-step` to call it
3. Implement staircase join for descendant + name test
4. Implement staircase join for descendant-or-self + name test
5. Benchmark: `//item` on 1M-node document

### Phase 4: Attribute Indexes

1. Build attr-name-index eagerly
2. Build attr-value-index lazily (on first predicate hit for that attr)
3. Optimize `[@attr='value']` predicates via index lookup

### Phase 5: Memory-Mapped Backend (Optional)

1. Define binary file format
2. Serializer: indexed-document -> file
3. Loader: mmap file -> indexed-document with lazy node access
4. String table with offset/length references

### Phase 6: Benchmarks and Tuning

1. Benchmark suite: 1MB, 10MB, 100MB, 1GB documents
2. Axis-by-axis comparison: indexed vs. naive
3. Memory profiling
4. Tune child-span scan vs. explicit child list threshold

## 13. Risks and Mitigations

| Risk | Mitigation |
|------|------------|
| Memory overhead of duplicated string-values | Lazy computation (section 9.1); share strings with text nodes |
| defun-to-defgeneric migration breaks callers | Default `(t)` methods preserve exact current behavior |
| Attribute nodes outside pre-order array | Store attributes in a separate list on owning element, not in the pre-order array. Attribute nodes are not in document order per XPath spec. |
| Large index hash tables | Name indexes are bounded by vocabulary size, not document size. A 100MB document with 500 distinct element names has 500 hash entries. |
| Staircase join only helps named axes | Correct. Wildcard descendant (`descendant::*`) still scans the subtree. But that scan is a contiguous array slice, which is cache-friendly. |

## 14. Attribute Node Handling

XPath attributes are not in document order and not children. They
occupy a separate axis. In the indexed navigator:

- Attribute nodes are `indexed-node` structs with `kind = :attribute`
- They are NOT in the pre-order `nodes` array
- They are stored in the owning element's `attributes` list
- Their `parent-pre` points to the owning element
- `axis-attribute` returns the element's attribute list directly
- The `attr-name-index` and `attr-value-index` map to owning element
  pre numbers (not attribute pre numbers)

This matches the XPath data model where attributes are accessible
only via the attribute axis of their parent element.

## 15. Namespace Node Handling

Namespace nodes are not implemented in the current navigator (returns
nil). The indexed navigator follows suit. If needed later, namespace
nodes can be synthesized per-element from a namespace declaration
table built during SAX parsing.
