;;;; mutation-differential.lisp — the scaffold mutation substrate against
;;;; a trusted mutable tree, law by law.
;;;;
;;;; This is the executable half of docs/scaffold-mutation-spec.md. The
;;;; spec names a small edit API over the record/buffer substrate
;;;; (piece-document + scaffold) and the laws it must satisfy; this file
;;;; states those laws as DIFFERENTIALS against an oracle that already
;;;; exists — cxml-stp, a mutable tree with decades behind it — in the
;;;; shape tools/scaffold-differential.lisp and tools/piece-differential.lisp
;;;; established: parse both ways, edit both ways, compare through the
;;;; navigator from the document element down, with adjacent text
;;;; coalesced (compare-trees is borrowed from the scaffold differential
;;;; for exactly that reason).
;;;;
;;;; GATE POSTURE (decided 2026-08-16, recorded in the narrative
;;;; scaffold-mutation-spec-2026-08): the suite is WIRED IN with skip
;;;; semantics. Every law declares the API it needs; when a symbol is
;;;; absent the law reports SKIP with the missing name and counts as
;;;; the gate's third value, never as a failure. Laws whose legs both
;;;; exist today — the oracle's own consistency, the identity/forwarding
;;;; preconditions §4.4 rests on, the E=0 blit, the transform path
;;;; against the oracle, the static pass's pinned semantics — run for
;;;; real. So the gate stays green with a visible skip count that
;;;; ratchets down as the substrate lands, and nothing here is a test
;;;; "expected to fail". A law that fails today is a defect in something
;;;; that already ships.
;;;;
;;;; The API names probed here ARE the spec's API (docs/scaffold-
;;;; mutation-spec.md §5). Change one, change both.

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;; The oracle side parses with cxml-stp and reads it through the STP
;; navigator backend: declared here since 2026-10-02, when /impl stopped
;; bringing cxml-stp (narrative/stp-out-of-core-2026-10).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/dom-stp"))

(unless (find-package "SCAFFOLD-DIFFERENTIAL")
  (load (merge-pathnames "tools/scaffold-differential.lisp"
                         (asdf:system-source-directory :cl-xml-vocabularies))))

(defpackage #:mutation-differential
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:xslt #:cl-xml-vocabularies/xslt)
                    (#:ev #:cl-xml-vocabularies/eval)
                    (#:sdiff #:scaffold-differential))
  (:export #:check #:*laws* #:oracle-apply #:random-script))

(in-package #:mutation-differential)

;;; ------------------------------------------------------------------
;;; The API under test, resolved by name so this file loads and runs
;;; before the implementation exists. Names live in the DOM package,
;;; conc-name style matching piece.lisp (`pd-` on documents, `pb-` on
;;; the builder). The spec's §5 table is generated from THIS list.

(defparameter *api*
  '(;; Entering edit mode: the whole-document blit of a scaffold into a
    ;; piece-document, or identity on a piece node. Returns the
    ;; document piece-node.
    "PD-FROM-SCAFFOLD"
    ;; The one structural primitive: replace PARENT's children in the
    ;; inclusive range [FROM, TO] (child nodes; NIL = open end) with
    ;; the nodes of WITH (a list of nodes from any backend, or a
    ;; document node whose children are the fragment). Returns the
    ;; inserted nodes, now piece-nodes of PARENT's document.
    "PD-REPLACE-CHILDREN"
    ;; Derived forms, provided for the consumers' legibility.
    "PD-DELETE-NODE" "PD-INSERT-BEFORE" "PD-INSERT-AFTER" "PD-APPEND-CHILD"
    ;; Attribute edits on an element.
    "PD-SET-ATTRIBUTE" "PD-REMOVE-ATTRIBUTE"
    ;; Content repoint on a text / comment / PI / attribute record: a
    ;; fresh slice, no structural change, no card-table entry — the
    ;; cheapest edit in the design. Empty content on a text node
    ;; deletes it (XQUF §2.4.4).
    "PD-SET-CONTENT"
    ;; The card-table query: does any recorded edit fall inside this
    ;; node's record run? NIL means the run is contiguous and blittable
    ;; at full speed.
    "PD-RUN-DIRTY-P"
    ;; Has this document any edit layer at all?
    "PD-EDITED-P"
    ;; REGIONAL collection (the layout is fractal — a run is document-
    ;; shaped): re-blit ONE run into a fresh contiguous block and splice
    ;; it in; that run is clean, its ancestors stay dirty until rebuilt
    ;; in turn. Returns (values new-node old->new-map). With :forward t
    ;; the block's live handles are repointed (EQ preserved); otherwise
    ;; the caller remaps through the map. Like every edit op, signals
    ;; inside a *document-order-index* extent (the borrow check).
    ;; The whole-document case is (pd-rebuild root :forward t) — there
    ;; is deliberately no separate "flatten" entity.
    "PD-REBUILD"
    ;; The fractal extent (spec §4.6.1): a read borrow of ONE node's
    ;; logical subtree for the dynamic extent of the body. Edits whose
    ;; cover intersects it signal; edits on disjoint, non-adjacent
    ;; subtrees proceed. Binding *document-order-index* is the root
    ;; case. A macro — fboundp is true of macros, so the probe holds.
    "WITH-READ-EXTENT"
    ;; Which granularity of §4.6.1 rule 4 this build implements —
    ;; :root or :run. DECLARED rather than inferred (§14bis.5), because
    ;; both are correct and a root-only build fails law per-run-borrows'
    ;; "proceeds" assertions by construction; the law reads this and
    ;; skips on :root. v1 answers :root.
    "PD-BORROW-GRANULARITY"
    ;; The first consumer's primitive: pb-blit with a per-node keep
    ;; decision and an attribute rewrite hook.
    "PB-FILTERED-BLIT"))

(defun api (name)
  "The DOM-package function named NAME, or NIL when it does not exist
   yet. Fboundp, not just interned — the reader interns on sight."
  (let ((s (find-symbol name "CL-XML-VOCABULARIES/DOM")))
    (and s (fboundp s) s)))

(defun missing-api (names)
  (remove-if #'api names))

;;; ------------------------------------------------------------------
;;; The oracle: an edit script applied to cxml-stp, serialised, and
;;; re-parsed by the scaffold so both legs are compared in ONE
;;; representation (and STP's split-text artifact is normalised away).
;;;
;;; SCRIPT ops. PATH is a list of ELEMENT-child ordinals from the
;;; document element (NIL = the document element itself). Element
;;; ordinals rather than node ordinals so both legs agree even where
;;; STP splits text at entity boundaries. Fragments are XML strings
;;; whose document element WRAPS the fragment: its children are what
;;; gets inserted.
;;;
;;;   (:delete PATH)
;;;   (:replace-children PATH FROM TO XML)   ; element ordinals, incl.
;;;   (:insert-before PATH XML)
;;;   (:insert-after PATH XML)
;;;   (:append-child PATH XML)
;;;   (:set-attribute PATH LOCAL VALUE)
;;;   (:remove-attribute PATH LOCAL)
;;;   (:set-text PATH TEXT)                  ; first text child of PATH
;;;   (:set-comment PATH TEXT)               ; first comment child of PATH
;;;   (:set-pi PATH TEXT)                    ; first PI child of PATH
;;;   (:set-attribute-content PATH LOCAL VALUE)  ; pd-set-content on an
;;;                                          ;   ATTRIBUTE record, not
;;;                                          ;   pd-set-attribute
;;;
;;; The last three exist because spec §4.9 defines pd-set-content over
;;; text / comment / PI / ATTRIBUTE records and the suite only ever
;;; drove the text case.

(defun stp-parse (xml)
  (cxml:parse (sb-ext:string-to-octets xml :external-format :utf-8)
              (stp:make-builder)))

(defun stp-element-children (element)
  (remove-if-not (lambda (n) (typep n 'stp:element)) (stp:list-children element)))

(defun stp-locate (doc path)
  (let ((node (stp:document-element doc)))
    (dolist (i path node)
      (setf node (nth i (stp-element-children node))))))

(defun stp-fragment (xml)
  "Fresh STP nodes for the children of XML's document element."
  (mapcar #'stp:copy (stp:list-children (stp:document-element (stp-parse xml)))))

(defun stp-apply-op (doc op)
  (destructuring-bind (kind path &rest args) op
    (let ((node (stp-locate doc path)))
      (ecase kind
        (:delete (stp:delete-child node (stp:parent node)))
        (:replace-children
         (destructuring-bind (from to xml) args
           (let* ((elements (stp-element-children node))
                  (children (stp:list-children node))
                  (start (if from (position (nth from elements) children) 0))
                  (end (if to (position (nth to elements) children)
                           (1- (length children))))
                  (doomed (subseq children start (1+ end)))
                  (anchor (and (> start 0) (nth (1- start) children))))
             (dolist (d doomed) (stp:delete-child d node))
             (let ((prev anchor))
               (dolist (n (stp-fragment xml))
                 (cond (prev (stp:insert-child-after node n prev))
                       ((stp:list-children node)
                        (stp:insert-child-before node n (first (stp:list-children node))))
                       (t (stp:append-child node n)))
                 (setf prev n))))))
        (:insert-before
         (let ((parent (stp:parent node)))
           (dolist (n (stp-fragment (first args)))
             (stp:insert-child-before parent n node))))
        (:insert-after
         (let ((parent (stp:parent node)) (prev node))
           (dolist (n (stp-fragment (first args)))
             (stp:insert-child-after parent n prev)
             (setf prev n))))
        (:append-child
         (dolist (n (stp-fragment (first args)))
           (stp:append-child node n)))
        (:set-attribute
         (destructuring-bind (local value) args
           (setf (stp:attribute-value node local) value)))
        (:remove-attribute
         (let ((a (stp:find-attribute-named node (first args))))
           (when a (stp:remove-attribute node a))))
        (:set-text
         ;; STP splits one XDM text node at entity boundaries ("two ",
         ;; "&", " three"); the XDM — and the scaffold — has ONE. The
         ;; op addresses the XDM node, so the run of adjacent STP text
         ;; siblings is treated as one: set the first, drop the rest.
         (let* ((children (stp:list-children node))
                (first-text (position-if (lambda (c) (typep c 'stp:text)) children)))
           (when first-text
             (let* ((run (loop for c in (nthcdr first-text children)
                               while (typep c 'stp:text) collect c))
                    (text (first run)))
               (dolist (extra (rest run)) (stp:delete-child extra node))
               (if (zerop (length (first args)))
                   (stp:delete-child text node)
                   (setf (stp:data text) (first args)))))))
        (:set-comment
         (let ((c (find-if (lambda (x) (typep x 'stp:comment))
                           (stp:list-children node))))
           (when c (setf (stp:data c) (first args)))))
        (:set-pi
         (let ((p (find-if (lambda (x) (typep x 'stp:processing-instruction))
                           (stp:list-children node))))
           (when p (setf (stp:data p) (first args)))))
        (:set-attribute-content
         (destructuring-bind (local value) args
           ;; find-attribute-named defaults the uri to "" — same match
           ;; rule the substrate leg uses below.
           (let ((a (stp:find-attribute-named node local)))
             (when a (setf (stp:value a) value))))))))
  doc)

(defun stp-serialise (doc)
  (stp:serialize doc (cxml:make-octet-vector-sink)))

(defun oracle-apply (xml script)
  "The trusted answer: SCRIPT over cxml-stp, then serialise + scaffold
   re-parse. Returns the scaffold DOCUMENT node."
  (let ((doc (stp-parse xml)))
    (dolist (op script) (stp-apply-op doc op))
    (nav:scaffold-parse (stp-serialise doc))))

;;; ------------------------------------------------------------------
;;; The substrate leg — the same script over the piece-document API.
;;; Only callable when the API exists; the laws that use it declare so.

(defun nav-element-children (node)
  (remove-if-not (lambda (n) (eq (nav:node-type n) :element)) (nav:child-nodes node)))

(defun nav-locate (root path)
  (let ((node (nav:document-element root)))
    (dolist (i path node)
      (setf node (nth i (nav-element-children node))))))

(defparameter *fragment-backend* :scaffold
  "Which backend supplies the nodes handed to WITH. Spec §5:
   pd-replace-children takes \"a list of nodes from ANY backend\", so
   the same script must read identically whether the fragment arrives
   as slice-nodes (blit path), STP nodes (walk-copy over the interop
   navigator), or piece-nodes (walk-copy today, §13's piece→piece blit
   later). Only the SUBSTRATE leg consults this; the oracle always
   builds its own STP fragment.")

(defun fragment-nodes (xml)
  "The children of XML's document element, as nodes of
   *fragment-backend*. Default :scaffold — slice-nodes, so the
   substrate leg exercises the zero-copy adoption path on insert."
  (ecase *fragment-backend*
    (:scaffold (nav:child-nodes (nav:document-element (nav:scaffold-parse xml))))
    (:stp (stp:list-children (stp:document-element (stp-parse xml))))
    (:piece (let ((pb (nav:make-piece-builder)))
              (nav:pb-append-copy pb (nav:document-element (nav:scaffold-parse xml)))
              (nav:child-nodes (first (nav:child-nodes (nav:piece-builder-root pb))))))))

(defun substrate-apply-op (root op)
  (destructuring-bind (kind path &rest args) op
    (let ((node (nav-locate root path)))
      (ecase kind
        (:delete (funcall (api "PD-DELETE-NODE") node))
        (:replace-children
         (destructuring-bind (from to xml) args
           (let ((elements (nav-element-children node)))
             (funcall (api "PD-REPLACE-CHILDREN") node
                      :from (and from (nth from elements))
                      :to (and to (nth to elements))
                      :with (fragment-nodes xml)))))
        (:insert-before (funcall (api "PD-INSERT-BEFORE") node (fragment-nodes (first args))))
        (:insert-after (funcall (api "PD-INSERT-AFTER") node (fragment-nodes (first args))))
        (:append-child (funcall (api "PD-APPEND-CHILD") node (fragment-nodes (first args))))
        (:set-attribute
         (destructuring-bind (local value) args
           (funcall (api "PD-SET-ATTRIBUTE") node nil local "" value)))
        (:remove-attribute
         ;; The oracle's stp:find-attribute-named defaults the URI to
         ;; "" — `p:k` is NOT found by "k". Match the same way, or on
         ;; the ns document the oracle leg no-ops while this leg
         ;; removes p:k (review 2026-08-16).
         (let ((a (find-if (lambda (x) (and (equal (nav:local-name x) (first args))
                                            (member (nav:namespace-uri x) '(nil "")
                                                    :test #'equal)))
                           (nav:attributes node))))
           (when a (funcall (api "PD-REMOVE-ATTRIBUTE") node a))))
        (:set-text
         (let ((text (find :text (nav:child-nodes node) :key #'nav:node-type)))
           (when text (funcall (api "PD-SET-CONTENT") text (first args)))))
        (:set-comment
         (let ((c (find :comment (nav:child-nodes node) :key #'nav:node-type)))
           (when c (funcall (api "PD-SET-CONTENT") c (first args)))))
        (:set-pi
         (let ((p (find :processing-instruction (nav:child-nodes node)
                        :key #'nav:node-type)))
           (when p (funcall (api "PD-SET-CONTENT") p (first args)))))
        (:set-attribute-content
         ;; pd-set-content on an ATTRIBUTE record (§4.9's fourth kind),
         ;; not pd-set-attribute. Matched the same way :remove-attribute
         ;; is, so the oracle's uri-"" default cannot desynchronise the
         ;; legs on the ns document.
         (destructuring-bind (local value) args
           (let ((a (find-if (lambda (x) (and (equal (nav:local-name x) local)
                                              (member (nav:namespace-uri x) '(nil "")
                                                      :test #'equal)))
                             (nav:attributes node))))
             (when a (funcall (api "PD-SET-CONTENT") a value)))))))))

(defun substrate-apply (xml script)
  "SCRIPT over the piece-document API, starting from a scaffold parse
   of XML. Returns the piece DOCUMENT node (unflattened)."
  (let ((root (funcall (api "PD-FROM-SCAFFOLD") (nav:scaffold-parse xml))))
    (dolist (op script) (substrate-apply-op root op))
    root))

;;; ------------------------------------------------------------------
;;; Comparison and XPath helpers

(defun same-tree-p (a b)
  "NIL when the two document nodes agree from the document element
   down (compare-trees returns the first difference)."
  (sdiff:compare-trees (nav:document-element a) (nav:document-element b) ""))

(defun xp (expr node)
  (ev:evaluate-xpath expr :environment (ev:make-environment :context-item node)))

(defun all-nodes (root)
  "Every node reachable from ROOT — elements, attributes, text,
   comments, PIs — in whatever order the walk finds them."
  (let ((out '()))
    (labels ((walk (n)
               (push n out)
               (when (member (nav:node-type n) '(:document :element))
                 (dolist (a (nav:attributes n)) (push a out))
                 (dolist (c (nav:child-nodes n)) (walk c)))))
      (walk root))
    (nreverse out)))

(defun index-order-signature (root)
  "Every node's RECORD index in document order. Spec §6.8: after a root
   rebuild, index order IS document order, which is the guard the
   `document-order-lessp` fast path would key on. A list that is
   already sorted is the assertion."
  (mapcar #'nav::pn-index (nav:sort-into-document-order (all-nodes root))))

(defun namespace-carriage-defects (root)
  "Every element/attribute in ROOT whose PREFIX does not resolve, at
   its own position, to the URI its record carries.

   Spec §4.9 says names carry their URI per record, so `compare-trees`
   — and therefore every oracle differential in this file — passes
   whatever the declarations say. Carriage is only observable through
   the namespace axis and serialisation. This is that observation, and
   it needs no oracle: a result whose prefixes do not resolve to their
   own URIs cannot be serialised and re-read as itself.

   Note the case with no prefix: an element named `x` in NO namespace,
   inserted under a parent carrying a default namespace, must acquire
   an `xmlns=\"\"` undeclaration or this returns it as a defect."
  (let ((out '()))
    (dolist (element (xp "//*" root) (nreverse out))
      (dolist (n (cons element (nav:attributes element)))
        (let* ((qname (or (nav:qualified-name n) ""))
               (colon (position #\: qname))
               (prefix (if colon (subseq qname 0 colon) ""))
               (uri (or (nav:namespace-uri n) ""))
               ;; An unprefixed ATTRIBUTE is in no namespace by
               ;; definition — the default declaration does not reach it.
               (bound (if (and (null colon) (eq (nav:node-type n) :attribute))
                          ""
                          (or (nav:namespace-uri-for-prefix element prefix) ""))))
          (unless (equal bound uri)
            (push (list qname :carries uri :prefix-resolves-to bound) out)))))))

(defun attribute-count-signature (root)
  "How many attribute nodes each element has, in document order.

   `compare-trees` compares attributes as SETS (cxml's order is its
   own), so a DUPLICATE is invisible to it: two records for one
   `(uri, local)` with the same value collapse, and a tombstoned record
   still enumerated collapses with its live replacement. Under the
   measured write model (replace-in-place with a kind-6 revive arm —
   benchmarked 2026-08-16 against append-and-clobber, 38× on writes and
   no dead-record growth) no duplicate is ever CREATED, so a duplicate
   here means the in-place scan missed a record and appended beside it,
   and a count that is too high means `attributes` failed to skip a
   tombstone. Counting is the observation that sees either."
  (mapcar (lambda (e) (length (nav:attributes e))) (xp "//*" root)))

(defun materialise-and-reparse (root)
  "The substrate document through the v1 SERIALISER — the route an
   actual output file takes (`piece-materialize-stp` → serialise →
   parse), and an external consumer entirely independent of the
   navigator's `attributes`. Returns the scaffold document node; the
   content sits under `piece-materialize-stp`'s `_xsl-result` wrapper,
   which `//` reaches through."
  (nav:scaffold-parse (stp-serialise (nav:piece-materialize-stp root))))

(defun attribute-nodes-named (element local &optional (uri ""))
  (remove-if-not (lambda (a) (and (equal (nav:local-name a) local)
                                  (equal (or (nav:namespace-uri a) "") uri)))
                 (nav:attributes element)))

(defun refusal-condition (thunk)
  "The condition THUNK signalled, or NIL when it returned normally."
  (handler-case (progn (funcall thunk) nil) (error (c) c)))

(defun dom-condition-class (name)
  "The condition class NAME in the DOM package, or NIL before it
   exists. Resolved by NAME so this file loads before the substrate
   defines any of them; until then every predicate below answers NIL,
   which is what stops a stray type-error passing for a refusal."
  (let ((s (find-symbol name "CL-XML-VOCABULARIES/DOM")))
    (and s (find-class s nil))))

(defun condition-of-p (condition name)
  (let ((class (dom-condition-class name)))
    (and condition class (typep condition class))))

(defun borrow-refusal-p (condition)
  "T when CONDITION is a refusal the spec names. §14bis.6:
   `borrow-conflict` is the GENERAL condition and
   `edit-inside-read-extent` a SUBTYPE of it signalled for the root
   case, so testing the general one covers both."
  (or (condition-of-p condition "BORROW-CONFLICT")
      (condition-of-p condition "EDIT-INSIDE-READ-EXTENT")))

(defun stale-node-p (condition)
  "T when CONDITION is `stale-node` (§14bis.7 — required alongside the
   `index := -1` marking, so the laws assert both)."
  (condition-of-p condition "STALE-NODE"))

(defun order-signature (root)
  "Document order over every node as a list of (type local string-value)
   triples — comparable across backends."
  (mapcar (lambda (n) (list (nav:node-type n)
                            (ignore-errors (nav:local-name n))
                            (unless (member (nav:node-type n) '(:document :element))
                              (nav:string-value n))))
          (nav:sort-into-document-order (all-nodes root))))

;;; ------------------------------------------------------------------
;;; The corpus: hand documents covering namespaces (declared at nested
;;; levels), attributes, mixed content, entities (a decoded slice),
;;; CDATA, comments and PIs — the shapes the piece differential learned
;;; are where representation bugs live.

(defparameter *documents*
  '(("flat" "<r><a id='1'/><b/><c/></r>")
    ("nested" "<r><a><b>t</b></a><c/></r>")
    ("mixed" "<r>lead<a>one</a>mid<b>two &amp; three</b>tail</r>")
    ("ns" "<r xmlns:p='urn:p'><p:a p:k='v'><b xmlns='urn:d'><c/></b></p:a><p:d/></r>")
    ("prolog" "<r><!--c1--><?pi data?><a><![CDATA[x<y]]></a><b k='1' j='2'>t</b></r>")
    ("deep" "<r><a><b><c><d>deep</d></c></b></a><e/><f><g/></f></r>")))

(defun document-xml (name) (second (assoc name *documents* :test #'string=)))

;;; Random edit scripts, seeded so a failure names its script and
;;; reproduces. The generator applies each op to its OWN stp tree as it
;;; goes, so every path is valid at the moment it is applied — the
;;; same sequential semantics both legs use.

(defparameter *fragments*
  '("<f><x/></f>" "<f>text</f>" "<f><y a='1'>in</y><z/></f>"
    "<f>lead<w/>trail</f>" "<f xmlns:q='urn:q'><q:n q:m='1'/></f>"))

(defun element-paths (doc)
  "Every element's path in DOC (STP), document element first."
  (let ((out '()))
    (labels ((walk (e path)
               (push (reverse path) out)
               (loop for c in (stp-element-children e) for i from 0
                     do (walk c (cons i path)))))
      (walk (stp:document-element doc) '()))
    (nreverse out)))

(defun random-script (xml n &key (seed 1))
  "N random ops over XML. Returns the script; the caller reruns it
   through oracle-apply for the trusted result."
  (let ((doc (stp-parse xml))
        (state (sb-ext:seed-random-state seed))
        (script '()))
    (dotimes (k n (nreverse script))
      (let* ((paths (element-paths doc))
             (path (elt paths (random (length paths) state)))
             (node (stp-locate doc path))
             (fragment (elt *fragments* (random (length *fragments*) state)))
             (choice (random 9 state))
             (op (case choice
                   (0 (and path (list :delete path)))          ; never the root
                   (1 (and path (list :insert-before path fragment)))
                   (2 (and path (list :insert-after path fragment)))
                   (3 (list :append-child path fragment))
                   (4 (list :set-attribute path
                            (elt '("id" "k" "new") (random 3 state))
                            (format nil "v~D" k)))
                   (5 (let ((attrs (stp:list-attributes node)))
                        (and attrs (list :remove-attribute path
                                         (stp:local-name (elt attrs (random (length attrs) state)))))))
                   ;; Content repoints, including the empty-deletes case
                   ;; (§4.9) — the only op kind the generator never
                   ;; reached, so the merge/delete rules met random
                   ;; interleavings only through insertion.
                   (6 (let ((texts (remove-if-not (lambda (c) (typep c 'stp:text))
                                                  (stp:list-children node))))
                        (and texts (list :set-text path
                                         (if (zerop (random 4 state))
                                             ""
                                             (format nil "t~D" k))))))
                   (t (let ((count (length (stp-element-children node))))
                        (if (zerop count)
                            (list :append-child path fragment)
                            (let* ((from (random count state))
                                   (to (+ from (random (- count from) state))))
                              (list :replace-children path from to fragment))))))))
        (when op
          (stp-apply-op doc op)
          (push op script))))))

;;; ------------------------------------------------------------------
;;; The law framework: each law is a thunk returning (values pass fail);
;;; REQUIRES lists API names — any missing → the law is SKIPPED with
;;; the names printed, and counts as a skip in the gate.
;;;
;;; SKIP-WHEN is a form evaluated AFTER the requires check passes,
;;; returning a reason string to skip or NIL to run. It exists for
;;; §14bis.5: borrow granularity is a DECLARED property of the build,
;;; both values are correct, and a root-only build fails law
;;; per-run-borrows' "proceeds" assertions by construction. Without a
;;; declared skip the gate cannot tell a permitted choice from a
;;; defect — which is the undecidable state the audit flagged.

(defvar *laws* '())
(defvar *pass* 0)
(defvar *fail* 0)
(defvar *verbose* nil)

(defmacro deflaw (name (&key requires skip-when) doc &body body)
  `(progn
     (setf *laws* (remove ',name *laws* :key #'first))
     (setf *laws* (append *laws*
                          (list (list ',name ',requires ,doc
                                      (lambda () ,@body)
                                      (lambda () ,skip-when)))))
     ',name))

(defun ok (test label &rest args)
  (if test
      (incf *pass*)
      (progn (incf *fail*)
             (format t "~&    FAIL ~?~%" label args))))

;;; ---- Laws that RUN TODAY (both legs exist) ----------------------

(deflaw oracle-consistency ()
  "The oracle is trustworthy for identity, and each op does what it
   says — before it is trusted to judge anything else."
  (dolist (entry *documents*)
    (destructuring-bind (name xml) entry
      (ok (null (same-tree-p (oracle-apply xml '()) (nav:scaffold-parse xml)))
          "oracle identity on ~A" name)))
  (let ((xml (document-xml "nested")))
    (ok (= 2 (xp "count(//*)" (oracle-apply xml '((:delete (0))))))
        "oracle delete a")
    (ok (= 5 (xp "count(//*)" (oracle-apply xml '((:insert-after (0) "<f><x/></f>")))))
        "oracle insert-after")
    (ok (equal "2" (xp "string(/r/a/@id)" (oracle-apply xml '((:set-attribute (0) "id" "2")))))
        "oracle set-attribute")
    (ok (equal "new" (xp "string(/r/a)" (oracle-apply xml '((:replace-children (0) 0 0 "<f>new</f>")))))
        "oracle replace-children")
    (ok (= 6 (xp "count(//*)" (oracle-apply xml '((:append-child (1) "<f><x/></f>")
                                                  (:append-child (1 0) "<f><y/></f>")))))
        "oracle nested append (r a b c + x + y)")))

(deflaw identity-and-forwarding-preconditions ()
  "What §4.4 of the spec rests on: EQ-is-index for both wrapper kinds,
   the index slot is writable and every accessor follows it, and the
   wrapper table can be permuted. If any of this drifts, forwarding
   is no longer available and the spec's forwarding option is void."
  (let* ((scaf (nav:scaffold-parse "<r><a><b>t</b></a><c/></r>"))
         (sd (nav::sn-document scaf))
         (a (nav::scaffold-node sd 2)))
    (ok (eq a (nav::scaffold-node sd 2)) "scaffold-node memoises (EQ is index)")
    (ok (equal "a" (nav:local-name a)) "record 2 is <a>")
    (let ((memo (make-hash-table :test 'eq)))
      (setf (gethash a memo) t)
      (setf (nav::sn-index a) 5)
      (ok (equal "c" (nav:local-name a)) "local-name follows a forwarded index")
      (ok (gethash a memo) "an EQ-keyed memo survives forwarding")
      (ok (eq (svref (nav::sd-wrappers sd) 2) a)
          "the wrapper table does NOT follow by itself — placing handles is a forwarded rebuild's job")
      (rotatef (svref (nav::sd-wrappers sd) 2) (svref (nav::sd-wrappers sd) 5))
      (ok (eq (nav::scaffold-node sd 5) a) "wrapper table permutable")
      (setf (nav::sn-index a) 2)
      (rotatef (svref (nav::sd-wrappers sd) 2) (svref (nav::sd-wrappers sd) 5))))
  (let* ((pb (nav:make-piece-builder))
         (root (progn (nav:pb-start-element pb nil "r" "")
                      (nav:pb-start-element pb nil "a" "")
                      (nav:pb-end-element pb)
                      (nav:pb-start-element pb nil "c" "")
                      (nav:pb-end-element pb)
                      (nav:pb-end-element pb)
                      (nav:piece-builder-root pb)))
         (pd (nav::pn-document root))
         (a (nav::piece-node-at pd 2)))
    (ok (eq a (nav::piece-node-at pd 2)) "piece-node-at memoises")
    (ok (equal "a" (nav:local-name a)) "piece record 2 is <a>")
    (setf (nav::pn-index a) 3)
    (ok (equal "c" (nav:local-name a)) "piece local-name follows a forwarded index")
    (setf (nav::pn-index a) 2)
    (ok (adjustable-array-p (nav::pd-wrappers pd)) "piece wrapper table grows (nursery-ready)")))

(deflaw blit-of-unedited-subtree ()
  "E=0 case of the card-table law: every element subtree of every
   corpus document blits into a piece-document that reads identically
   to the scaffold subtree — structure, attributes, values, and the
   scaffold's buffers adopted rather than copied."
  (dolist (entry *documents*)
    (destructuring-bind (name xml) entry
      (let* ((scaf (nav:scaffold-parse xml)))
        (dolist (element (xp "//*" scaf))
          (let* ((pb (nav:make-piece-builder))
                 (_ (nav:pb-append-copy pb element))
                 (root (nav:piece-builder-root pb))
                 (copy (first (nav:child-nodes root))))
            (declare (ignore _))
            (ok (null (sdiff:compare-trees copy element ""))
                "blit of ~A//~A reads identically: ~A" name (nav:local-name element)
                (sdiff:compare-trees copy element ""))
            (ok (member (nav::sd-source (nav::sn-document element))
                        (coerce (nav::pd-buffers (nav::pn-document root)) 'list)
                        :test #'eq)
                "blit of ~A//~A adopts the scaffold's source buffer" name
                (nav:local-name element))))))))

(deflaw transform-path-agrees-with-oracle ()
  "read(transform_equivalent(doc, edits)) ≡ oracle(doc, edits): the
   bulk path — an identity transform with overriding templates over a
   scaffold source into the piece sink — must reach the same document
   the mutable oracle reaches. This is one half of the spec's
   complementarity law; the overlay half joins it when the API lands."
  (let ((sheet-head "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'><xsl:mode on-no-match='shallow-copy'/>")
        (sheet-tail "</xsl:stylesheet>"))
    (flet ((run (name xml script templates)
             (let* ((sheet (nav:parse-xml (concatenate 'string sheet-head templates sheet-tail)))
                    (result (handler-case
                                (xslt:transform sheet (nav:scaffold-parse xml)
                                                :result-sink :pieces :finish :raw)
                              (error (c) c)))
                    (expected (oracle-apply xml script)))
               (if (typep result 'error)
                   (ok nil "~A: transform errored: ~A" name result)
                   (ok (null (same-tree-p result expected))
                       "~A: transform vs oracle: ~A" name (same-tree-p result expected))))))
      (run "delete-b" (document-xml "nested") '((:delete (0 0)))
           "<xsl:template match='b'/>")
      (run "set-attribute" (document-xml "nested") '((:set-attribute (0) "id" "2"))
           "<xsl:template match='a'><xsl:copy><xsl:attribute name='id'>2</xsl:attribute><xsl:apply-templates select='@*,node()'/></xsl:copy></xsl:template>")
      (run "insert-after-a" (document-xml "nested") '((:insert-after (0) "<f><x/></f>"))
           "<xsl:template match='a'><xsl:copy-of select='.'/><x/></xsl:template>")
      (run "replace-children-of-a" (document-xml "nested") '((:replace-children (0) nil nil "<f>new</f>"))
           "<xsl:template match='a'><xsl:copy><xsl:apply-templates select='@*'/>new</xsl:copy></xsl:template>")
      (run "remove-attribute" (document-xml "prolog") '((:remove-attribute (1) "k"))
           "<xsl:template match='b/@k'/>")
      (run "append-into-c" (document-xml "nested") '((:append-child (1) "<f><y a='1'>in</y></f>"))
           "<xsl:template match='c'><xsl:copy><xsl:apply-templates select='@*,node()'/><y a='1'>in</y></xsl:copy></xsl:template>")
      (run "ns-preserving-delete" (document-xml "ns") '((:delete (0 0)))
           "<xsl:template match='*[local-name()=\"b\"]'/>")
      (run "mixed-insert-before" (document-xml "mixed") '((:insert-before (1) "<f>lead<w/>trail</f>"))
           "<xsl:template match='b'>lead<w/>trail<xsl:copy-of select='.'/></xsl:template>"))))

(deflaw static-pass-semantics-pinned ()
  "What the first consumer must reproduce: apply-static-exclusions'
   observable behaviour today — use-when=false subtrees gone, shadow
   attributes substituted, the root's own use-when honoured. Pinned so
   the filtered blit is held to the same answers (see the pending law
   filtered-blit-matches-static-pass)."
  (let ((xsl "http://www.w3.org/1999/XSL/Transform"))
    (flet ((pass-over (sheet)
             ;; The compiler hands the pass the stylesheet ELEMENT
             ;; (compiler.lisp: root-elem), and the pass's pre-check
             ;; scans elements only — the document node returns
             ;; untouched. Same calling convention here.
             (xslt::apply-static-exclusions
              (nav:document-element (nav:parse-xml sheet))))
           (elements (root local)
             (remove-if-not (lambda (n) (and (eq (nav:node-type n) :element)
                                             (equal (nav:local-name n) local)))
                            (xp "//*" root))))
      (let* ((sheet "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'><xsl:param name='p' static='yes' select='true()'/><xsl:template name='keep' use-when='$p'/><xsl:template name='drop' use-when='not($p)'><xsl:sequence select='1'/></xsl:template><xsl:template name='shadow' _priority='{if ($p) then 7 else 1}'/></xsl:stylesheet>")
             (result (pass-over sheet))
             (templates (elements result "template")))
        (ok (= 2 (length templates)) "use-when=false template pruned (2 of 3 remain, got ~D)"
            (length templates))
        (ok (null (find "drop" templates :key (lambda (e) (xp "string(@name)" e)) :test #'equal))
            "the pruned one is 'drop'")
        (let ((shadow (find "shadow" templates :key (lambda (e) (xp "string(@name)" e)) :test #'equal)))
          (ok (equal "7" (and shadow (xp "string(@priority)" shadow)))
              "shadow attribute _priority substituted to priority=7")
          (ok (equal "" (and shadow (xp "string(@_priority)" shadow)))
              "the shadow attribute itself removed"))
        (ok (member (nav:namespace-uri (nav:document-element result)) (list xsl) :test #'equal)
            "result root is xsl:stylesheet"))
      (ok (eq :excluded (pass-over "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0' use-when='false()'/>"))
          "root use-when=false → :excluded")
      ;; Review 2026-08-16: an element carrying BOTH `_x` and `x`.
      ;; Today the shadow is substituted AFTER the raw attributes
      ;; exist, so `_x` wins regardless of source order. The filtered
      ;; blit's attribute-fn runs in source order over pb-add-attribute
      ;; (last wins) — with `_priority` written FIRST here, a naive
      ;; filtered blit would answer 1. Pinned so it must answer 7.
      (let* ((both (pass-over "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'><xsl:param name='p' static='yes' select='true()'/><xsl:template name='t' _priority='{if ($p) then 7 else 1}' priority='1'/></xsl:stylesheet>"))
             (tmpl (first (elements both "template"))))
        (ok (equal "7" (and tmpl (xp "string(@priority)" tmpl)))
            "shadow _priority beats an explicit priority regardless of attribute order (today's answer, got ~S)"
            (and tmpl (xp "string(@priority)" tmpl))))
      (let ((plain "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'><xsl:template match='/'/></xsl:stylesheet>"))
        (ok (nav::slice-node-p (pass-over plain))
            "a stylesheet with no static feature is returned untouched (still a slice-node)")))))

;;; ---- Laws PENDING the substrate (skip until the API exists) --------

(defun overlay-vs-oracle (name xml script)
  (let ((expected (oracle-apply xml script))
        (actual (handler-case (substrate-apply xml script) (error (c) c))))
    (if (typep actual 'error)
        (ok nil "~A: substrate errored: ~A~%      script ~S" name actual script)
        (progn
          (ok (null (same-tree-p actual expected))
              "~A: overlay vs oracle: ~A~%      script ~S" name (same-tree-p actual expected) script)
          ;; compare-trees COALESCES adjacent text, which is right for
          ;; the data model but would hide an unmerged seam. XQUF
          ;; §2.4.4: after updates, adjacent text nodes are merged and
          ;; empty ones removed — so the counts must agree too.
          (ok (= (xp "count(//text())" actual) (xp "count(//text())" expected))
              "~A: text nodes merged at seams (~D vs oracle ~D)~%      script ~S"
              name (xp "count(//text())" actual) (xp "count(//text())" expected) script)
          ;; …and compare-trees compares attributes as SETS, so it
          ;; cannot see a DUPLICATE at all. `pd-set-attribute` repoints
          ;; an existing (uri, local) in place — reviving a kind-6 hit —
          ;; and appends only on a miss; `attributes` skips kind 6. A
          ;; scan that misses a record and appends beside it, or a
          ;; tombstone still enumerated, shows up only in the counts.
          ;; Both are standing assertions on EVERY script, random ones
          ;; included — the attribute axis over the whole document, and
          ;; the per-element count.
          (ok (= (xp "count(//@*)" actual) (xp "count(//@*)" expected))
              "~A: attribute axis over the whole document (~D vs oracle ~D)~%      script ~S"
              name (xp "count(//@*)" actual) (xp "count(//@*)" expected) script)
          (ok (equal (attribute-count-signature actual) (attribute-count-signature expected))
              "~A: attributes per element ~S vs oracle ~S~%      script ~S"
              name (attribute-count-signature actual) (attribute-count-signature expected)
              script)))
    actual))

(deflaw overlay-invisible-to-readers
    ;; Audit 2026-08-16: PD-SET-CONTENT added — the random generator now
    ;; emits :set-text, and a name missing from :requires becomes a
    ;; (funcall nil …) counted AGAINST the substrate instead of a skip.
    (:requires ("PD-FROM-SCAFFOLD" "PD-REPLACE-CHILDREN" "PD-DELETE-NODE"
                "PD-INSERT-BEFORE" "PD-INSERT-AFTER" "PD-APPEND-CHILD"
                "PD-SET-ATTRIBUTE" "PD-REMOVE-ATTRIBUTE" "PD-SET-CONTENT"))
  "read(overlay(doc, edits)) ≡ oracle(doc, edits), through the
   navigator, for hand scripts and seeded random scripts over every
   corpus document. The overlay is invisible: a reader cannot tell an
   edited piece-document from a freshly parsed one."
  (overlay-vs-oracle "delete" (document-xml "nested") '((:delete (0))))
  (overlay-vs-oracle "delete-leaf" (document-xml "nested") '((:delete (0 0))))
  (overlay-vs-oracle "insert-before-first" (document-xml "flat") '((:insert-before (0) "<f><x/></f>")))
  (overlay-vs-oracle "insert-after-last" (document-xml "flat") '((:insert-after (2) "<f>text</f>")))
  (overlay-vs-oracle "append-into-empty" (document-xml "flat") '((:append-child (1) "<f><y a='1'>in</y><z/></f>")))
  (overlay-vs-oracle "replace-all-children" (document-xml "mixed") '((:replace-children nil nil nil "<f>only</f>")))
  (overlay-vs-oracle "replace-middle" (document-xml "flat") '((:replace-children nil 1 1 "<f><p/><q/></f>")))
  (overlay-vs-oracle "set-new-attr" (document-xml "nested") '((:set-attribute (0) "k" "v")))
  (overlay-vs-oracle "set-existing-attr" (document-xml "flat") '((:set-attribute (0) "id" "9")))
  (overlay-vs-oracle "remove-attr" (document-xml "prolog") '((:remove-attribute (1) "k")))
  ;; --- attribute edits, externally invisible ------------------------
  ;; David, 2026-08-16: "no external program should see the duplicated
  ;; attribute" — satisfied by never CREATING one. The measured write
  ;; model is replace-in-place: pd-set-attribute scans the element's
  ;; attribute records for (uri, local), repoints a hit in place and
  ;; REVIVES it if it was kind 6, and appends to late-attributes only
  ;; on a miss; pd-remove-attribute tombstones; `attributes` skips kind
  ;; 6. So revival is one arm of the write scan rather than a read-time
  ;; dedupe. What must be proved either way is that neither the
  ;; tombstone nor a botched revive is visible through any path an
  ;; external program takes, so each script below is checked through
  ;; FOUR independent consumers: the attribute axis, the
  ;; whole-document attribute count, the navigator's `attributes`, and
  ;; the SERIALISER (the route an output file actually takes).
  ;; compare-trees is not one of them — it compares attributes as sets
  ;; and cannot see a duplicate.
  (flet ((attribute-invisible-p (label root element-path local expected-value expected-total)
           (when (and root (not (typep root 'error)))
             (let* ((element (nav-locate root element-path))
                    (axis (format nil "count(//*[local-name()='~A']/@~A)"
                                  (nav:local-name element) local))
                    (value (format nil "string(//*[local-name()='~A']/@~A)"
                                   (nav:local-name element) local))
                    (serialised (handler-case (materialise-and-reparse root)
                                  (error (c) c))))
               ;; 1. the attribute AXIS
               (ok (eql 1 (round (xp axis root)))
                   "~A: the attribute axis sees ONE ~A (got ~S)" label local (xp axis root))
               (ok (equal expected-value (xp value root))
                   "~A: …and it is the LAST value written (~S vs ~S)" label
                   (xp value root) expected-value)
               ;; 2. the navigator's `attributes` — the chokepoint itself
               (ok (= 1 (length (attribute-nodes-named element local)))
                   "~A: (attributes E) yields exactly one node named ~A (got ~D)" label local
                   (length (attribute-nodes-named element local)))
               ;; 3. the whole-document attribute count
               (ok (eql expected-total (round (xp "count(//@*)" root)))
                   "~A: the document carries ~D attributes in all (got ~S)" label
                   expected-total (xp "count(//@*)" root))
               ;; 4. the SERIALISER — an actual output file
               (if (typep serialised 'error)
                   (ok nil "~A: serialising the edited document errored: ~A" label serialised)
                   (progn
                     (ok (eql 1 (round (xp axis serialised)))
                         "~A: the SERIALISED document carries ~A once (got ~S)" label local
                         (xp axis serialised))
                     (ok (equal expected-value (xp value serialised))
                         "~A: …with the last value (~S)" label (xp value serialised))
                     (ok (eql expected-total (round (xp "count(//@*)" serialised)))
                         "~A: …and the same total (got ~S)" label
                         (xp "count(//@*)" serialised))))))))
    ;; flat = <r><a id='1'/><b/><c/></r> — one attribute in the document.
    (attribute-invisible-p
     "remove-then-set-same-attr"
     (overlay-vs-oracle "remove-then-set-same-attr" (document-xml "flat")
                        '((:remove-attribute (0) "id") (:set-attribute (0) "id" "9")))
     '(0) "id" "9" 1)
    (attribute-invisible-p
     "set-set-same-attr (clobber without a tombstone)"
     (overlay-vs-oracle "set-set-same-attr" (document-xml "flat")
                        '((:set-attribute (0) "id" "8") (:set-attribute (0) "id" "9")))
     '(0) "id" "9" 1)
    ;; nested = <r><a><b>t</b></a><c/></r> — no attributes at all.
    (attribute-invisible-p
     "set-remove-set-new-attr"
     (overlay-vs-oracle "set-remove-set-new-attr" (document-xml "nested")
                        '((:set-attribute (0) "k" "1") (:remove-attribute (0) "k")
                          (:set-attribute (0) "k" "2")))
     '(0) "k" "2" 1)
    ;; A remove with NO re-set: the tombstone must be invisible too, and
    ;; the total must drop by exactly one. prolog's b carries k and j.
    (let ((root (overlay-vs-oracle "remove-attr-tombstone-invisible" (document-xml "prolog")
                                   '((:remove-attribute (1) "k")))))
      (when (and root (not (typep root 'error)))
        (let ((element (nav-locate root '(1)))
              (serialised (handler-case (materialise-and-reparse root) (error (c) c))))
          (ok (null (attribute-nodes-named element "k"))
              "tombstone: (attributes E) does not enumerate the removed k")
          (ok (eql 0 (round (xp "count(//b/@k)" root)))
              "tombstone: the attribute axis does not reach it")
          (ok (eql 1 (round (xp "count(//@*)" root)))
              "tombstone: the document's attribute total dropped by exactly one (2 → got ~S)"
              (xp "count(//@*)" root))
          (ok (= 1 (length (nav:attributes element)))
              "tombstone: E enumerates only the surviving j (got ~D)"
              (length (nav:attributes element)))
          (if (typep serialised 'error)
              (ok nil "tombstone: serialising errored: ~A" serialised)
              (ok (eql 1 (round (xp "count(//@*)" serialised)))
                  "tombstone: the SERIALISED document carries one attribute (got ~S)"
                  (xp "count(//@*)" serialised)))))))
  (overlay-vs-oracle "remove-attr-then-set-a-different-one" (document-xml "prolog")
                     '((:remove-attribute (1) "k") (:set-attribute (1) "new" "v")))
  ;; Attribute POSITION. XDM treats attributes as unordered and
  ;; compare-trees compares them as SETS, so NOTHING else in this suite
  ;; can see this — and it is exactly what separates the two write
  ;; models measured on 2026-08-16: an in-place repoint leaves the
  ;; record where it was, an append moves the name to the end (and
  ;; grows a dead record per write, quadratic over a session). It also
  ;; keeps serialisation stable and matches the STP oracle's
  ;; (setf attribute-value).
  (let* ((root (funcall (api "PD-FROM-SCAFFOLD")
                        (nav:scaffold-parse "<r><a x='1' y='2' z='3'/></r>")))
         (a (nav-locate root '(0))))
    (funcall (api "PD-SET-ATTRIBUTE") a nil "y" "" "9")
    (ok (equal '("x" "y" "z") (mapcar #'nav:local-name (nav:attributes a)))
        "an existing-name set is an in-place repoint: attribute POSITION is preserved (got ~S)"
        (mapcar #'nav:local-name (nav:attributes a)))
    (ok (equal "9" (xp "string(/r/a/@y)" root)) "…carrying the new value")
    (ok (eql 3 (round (xp "count(//@*)" root))) "…and no record was added (got ~S)"
        (xp "count(//@*)" root))
    ;; a MISS appends — position is only promised for a hit
    (funcall (api "PD-SET-ATTRIBUTE") a nil "w" "" "4")
    (ok (equal '("x" "y" "z" "w") (mapcar #'nav:local-name (nav:attributes a)))
        "a NEW name appends after the existing ones (got ~S)"
        (mapcar #'nav:local-name (nav:attributes a))))
  (let ((root (overlay-vs-oracle "ns-fragment-into-ns-doc" (document-xml "ns")
                                 '((:append-child (0) "<f xmlns:q='urn:q'><q:n q:m='1'/></f>")))))
    ;; Spec §4.9 claims this law holds namespace DECLARATIONS to STP's
    ;; answer; compare-trees compares names and URIs only. Review
    ;; 2026-08-16: assert the in-scope binding SETS per element in
    ;; document order as well. If this ever fails for an oracle-side
    ;; reason (STP's serialised carriage differing but equally valid),
    ;; relax it to URI-resolution equality — do not delete it.
    (when (and root (not (typep root 'error)))
      (let ((expected (oracle-apply (document-xml "ns")
                                    '((:append-child (0) "<f xmlns:q='urn:q'><q:n q:m='1'/></f>")))))
        (flet ((bindings (doc)
                 (mapcar (lambda (e) (sort (mapcar (lambda (b) (format nil "~A=~A" (car b) (cdr b)))
                                                   (nav:in-scope-namespace-bindings e))
                                           #'string<))
                         (xp "//*" doc))))
          (ok (equal (bindings root) (bindings expected))
              "ns-fragment-into-ns-doc: in-scope bindings per element ~S vs oracle ~S"
              (bindings root) (bindings expected))))))
  (overlay-vs-oracle "text-adjacent-to-text" (document-xml "mixed") '((:insert-after (0) "<f>more</f>")))
  (overlay-vs-oracle "text-include-shape" (document-xml "mixed")
                     ;; XInclude parse="text": an element between two
                     ;; texts replaced by a text → one merged node
                     '((:replace-children nil 0 0 "<f>TEXT</f>")))
  ;; --- pd-replace-children's RANGE, every shape §5 admits ----------
  ;; NIL = open end, both NIL = all. Only the both-NIL case was driven;
  ;; a half-open range and an empty parent are the two shapes an
  ;; implementation gets wrong first (the anchor is NIL in one and the
  ;; parent's first-child link is the write in the other).
  (overlay-vs-oracle "replace-open-to" (document-xml "flat")
                     '((:replace-children nil 1 nil "<f><p/></f>")))
  (overlay-vs-oracle "replace-open-from" (document-xml "flat")
                     '((:replace-children nil nil 0 "<f><q/></f>")))
  (overlay-vs-oracle "replace-children-of-empty-element" (document-xml "flat")
                     '((:replace-children (1) nil nil "<f><z/></f>")))
  (overlay-vs-oracle "replace-into-empty-with-nothing" (document-xml "flat")
                     '((:replace-children (1) nil nil "<f/>")))
  (overlay-vs-oracle "delete-the-only-child-then-refill" (document-xml "nested")
                     '((:delete (0 0)) (:append-child (0) "<f>after</f>")))
  ;; --- the derived forms against the primitive they expand to ------
  ;; §5 gives pd-delete-node's expansion outright; the oracle cannot
  ;; see the difference between a derived form and a bespoke
  ;; implementation of it, so these compare the two SUBSTRATE
  ;; documents to each other.
  (flet ((build (thunk)
           (let ((root (funcall (api "PD-FROM-SCAFFOLD")
                                (nav:scaffold-parse (document-xml "flat")))))
             (funcall thunk root)
             root))
         (agree (label a b)
           (ok (null (sdiff:compare-trees (nav:document-element a)
                                          (nav:document-element b) ""))
               "derived ~A ≡ its replace-children expansion: ~A" label
               (sdiff:compare-trees (nav:document-element a)
                                    (nav:document-element b) ""))))
    (agree "pd-delete-node"
           (build (lambda (root) (funcall (api "PD-DELETE-NODE") (nav-locate root '(1)))))
           (build (lambda (root)
                    (let ((b (nav-locate root '(1))))
                      (funcall (api "PD-REPLACE-CHILDREN") (nav:parent-node b)
                               :from b :to b :with '())))))
    (agree "pd-append-child into an empty element"
           (build (lambda (root)
                    (funcall (api "PD-APPEND-CHILD") (nav-locate root '(1))
                             (fragment-nodes "<f><y a='1'>in</y><z/></f>"))))
           (build (lambda (root)
                    (funcall (api "PD-REPLACE-CHILDREN") (nav-locate root '(1))
                             :from nil :to nil
                             :with (fragment-nodes "<f><y a='1'>in</y><z/></f>"))))))
  ;; --- WITH from every backend §5 admits --------------------------
  ;; "a list of nodes from any backend": slice-nodes take the blit
  ;; path, STP nodes and piece-nodes the walk-copy path. A substrate
  ;; that only handles slice-nodes passes every other script in this
  ;; law.
  (dolist (backend '(:scaffold :stp :piece))
    (let ((*fragment-backend* backend))
      (overlay-vs-oracle (format nil "with/~(~A~): insert a fragment" backend)
                         (document-xml "nested")
                         '((:insert-after (0) "<f><y a='1'>in</y><z/></f>")))
      (overlay-vs-oracle (format nil "with/~(~A~): replace a middle range" backend)
                         (document-xml "flat")
                         '((:replace-children nil 1 1 "<f>lead<w/>trail</f>")))
      (overlay-vs-oracle (format nil "with/~(~A~): a namespaced fragment" backend)
                         (document-xml "ns")
                         '((:append-child (1) "<f xmlns:q='urn:q'><q:n q:m='1'/></f>")))))
  ;; --- WITH as a DOCUMENT node ------------------------------------
  ;; §5's other admitted form: "a document node whose children are the
  ;; fragment". The oracle inserts <x k='1'/>; the substrate is handed
  ;; the DOCUMENT of "<x k='1'/>", whose one child is that element.
  (let* ((xml (document-xml "flat"))
         (expected (oracle-apply xml '((:append-child (1) "<f><x k='1'/></f>"))))
         (actual (handler-case
                     (let ((root (funcall (api "PD-FROM-SCAFFOLD")
                                          (nav:scaffold-parse xml))))
                       (funcall (api "PD-APPEND-CHILD") (nav-locate root '(1))
                                (nav:scaffold-parse "<x k='1'/>"))
                       root)
                   (error (c) c))))
    (if (typep actual 'error)
        (ok nil "with = a document node: substrate errored: ~A" actual)
        (progn
          (ok (null (same-tree-p actual expected))
              "with = a document node inserts that document's CHILDREN: ~A"
              (same-tree-p actual expected))
          (ok (= (xp "count(//text())" actual) (xp "count(//text())" expected))
              "…and merges text the same way"))))
  ;; --- namespace carriage on insert from a FOREIGN document -------
  ;; §4.9. compare-trees cannot see ANY of these: names carry their URI
  ;; per record, so every leg agrees on the data model whatever the
  ;; declarations say. namespace-carriage-defects is the observation
  ;; that the declarations actually resolve — the property serialisation
  ;; and the namespace axis depend on, and the one the static pass
  ;; (first consumer) never exercises because it never inserts foreign
  ;; content. XInclude does, on day one.
  (dolist (case '(("no-ns fragment under a default-ns parent" (0 0) "<f><x y='1'><z/></x></f>")
                  ("prefix shadowed at the insertion point" (0) "<f xmlns:p='urn:other'><p:s p:t='v'/></f>")
                  ("prefix already in scope with the same uri" (0) "<f xmlns:p='urn:p'><p:s/></f>")
                  ("default-ns fragment under a differently-defaulted parent" (0 0) "<f xmlns='urn:e'><e1><e2/></e1></f>")))
    (destructuring-bind (label path xml) case
      (let ((root (overlay-vs-oracle (format nil "ns carriage: ~A" label)
                                     (document-xml "ns")
                                     (list (list :append-child path xml)))))
        (when (and root (not (typep root 'error)))
          (ok (null (namespace-carriage-defects root))
              "ns carriage: ~A — every prefix resolves to the URI its record carries: ~S"
              label (namespace-carriage-defects root))))))
  ;; §14bis.4 — the UNDECLARATION arm, as its own REQUIREMENT rather
  ;; than a by-product of the sweep above. §4.9's original rule
  ;; ("declare every in-scope binding of the SOURCE not already in
  ;; scope at the new parent") declares NOTHING here, because the
  ;; source has no default binding to carry; the inserted `x` would
  ;; then serialise as if bound to the parent's `urn:d` while its
  ;; record says "". Neither compare-trees nor the oracle can see it —
  ;; names carry their URI per record, and STP emits xmlns="" on its
  ;; own — so this assertion is the ONLY thing standing between a
  ;; substrate that omits the arm and a green gate.
  (let ((root (overlay-vs-oracle "undeclaration arm (§14bis.4)" (document-xml "ns")
                                 '((:append-child (0 0) "<f><x y='1'><z/></x></f>")))))
    (when (and root (not (typep root 'error)))
      (let* ((elements (xp "//*" root))
             (b (nav-locate root '(0 0)))
             (x (find "x" elements :key #'nav:local-name :test #'equal))
             (z (find "z" elements :key #'nav:local-name :test #'equal)))
        (ok (equal "urn:d" (nav:namespace-uri-for-prefix b ""))
            "the precondition holds: the new parent b carries a non-empty default binding (got ~S)"
            (nav:namespace-uri-for-prefix b ""))
        (ok (and x z) "the inserted x and its child z are in the tree")
        (ok (and x (equal "" (or (nav:namespace-uri x) "")))
            "x's record says it is in NO namespace")
        (ok (and x (member (nav:namespace-uri-for-prefix x "") '(nil "") :test #'equal))
            "…and the inserted top carries xmlns=\"\": the default prefix resolves to no namespace AT x (got ~S)"
            (and x (nav:namespace-uri-for-prefix x "")))
        (ok (and z (member (nav:namespace-uri-for-prefix z "") '(nil "") :test #'equal))
            "…and inside it, at z (got ~S)" (and z (nav:namespace-uri-for-prefix z "")))
        ;; the same document must survive the serialiser, which is what
        ;; the declaration is FOR
        (let ((serialised (handler-case (materialise-and-reparse root) (error (c) c))))
          (if (typep serialised 'error)
              (ok nil "serialising the undeclared fragment errored: ~A" serialised)
              (ok (null (namespace-carriage-defects serialised))
                  "…and it survives serialise + re-parse with every prefix still resolving: ~S"
                  (namespace-carriage-defects serialised)))))))
  (dolist (entry *documents*)
    (destructuring-bind (name xml) entry
      (loop for seed from 1 to 6
            do (overlay-vs-oracle (format nil "random ~A#~D" name seed)
                                  xml (random-script xml 8 :seed seed))))))

(deflaw content-repoint-is-structure-free
    ;; Review 2026-08-16: PD-SET-ATTRIBUTE added — the second script
    ;; calls it through substrate-apply-op, and a missing name there is
    ;; a (funcall nil), which would count as a substrate failure.
    (:requires ("PD-FROM-SCAFFOLD" "PD-SET-CONTENT" "PD-SET-ATTRIBUTE"
                "PD-RUN-DIRTY-P" "PD-EDITED-P"))
  "Changing a text node's content is a slice repoint: it reads as the
   oracle says, and NO run becomes dirty — the blit and index-scan fast
   paths stay valid over the whole document, and §6.8's global guard
   pd-edited-p stays NIL, so a content-only edit does not cost the
   order-by-index fast path either. §4.9 defines the same repoint over
   COMMENT, PI and ATTRIBUTE records; all four are driven here. Empty
   content deletes the text node — that one IS structural, and its
   parent's run says so.

   Replacing an EXISTING attribute's value is the same kind of edit:
   §4.9's in-place repoint, no card entry — the write model measured on
   2026-08-16 (replace-in-place with a kind-6 revive arm, 38× faster
   than append-and-clobber on writes and with no dead-record growth).
   The corollary an implementation must NOT lose is that a set of a NEW
   name appends a record and DOES take a card entry; that half is the
   positive control, asserted in card-table-localises-blittability."
  (flet ((every-run-clean-p (root)
           (and (not (funcall (api "PD-RUN-DIRTY-P") root))
                (notany (api "PD-RUN-DIRTY-P") (xp "//*" root)))))
    (let ((root (overlay-vs-oracle "set-text" (document-xml "mixed") '((:set-text (1) "changed")))))
      (when (and root (not (typep root 'error)))
        (ok (every-run-clean-p root) "no run dirty after a content repoint")
        ;; §4.3's global flag: no card entry, no nursery record, no
        ;; tombstone — so a content-only document is NOT edited in the
        ;; sense §6.8's index-order guard uses.
        (ok (not (funcall (api "PD-EDITED-P") root))
            "a content-only edit leaves pd-edited-p NIL (§4.3 / §6.8's guard)")))
    ;; §4.9: replacing an EXISTING (uri, local) is a name-id + content
    ;; repoint on a record that is already there — no new record, no
    ;; structural change, so no card entry and the run stays blittable.
    ;; The contrasting NEW-name case lives in
    ;; card-table-localises-blittability, where the three-way control
    ;; set (existing / new / removed) is asserted together.
    (let ((root (overlay-vs-oracle "set-attribute-existing" (document-xml "flat") '((:set-attribute (0) "id" "9")))))
      (when (and root (not (typep root 'error)))
        (ok (every-run-clean-p root)
            "no run dirty after replacing an EXISTING attribute's value in place (§4.9)")
        (ok (not (funcall (api "PD-EDITED-P") root))
            "…and pd-edited-p stays NIL — an in-place attribute replace adds no card entry, nursery record or tombstone")))
    ;; §4.9's other three record kinds. The suite only ever drove the
    ;; text case; comment / PI / attribute repoints are the same
    ;; (buffer, off, len) write and must be equally structure-free.
    (let ((root (overlay-vs-oracle "set-comment-content" (document-xml "prolog")
                                   '((:set-comment nil "rewritten")))))
      (when (and root (not (typep root 'error)))
        (ok (every-run-clean-p root) "no run dirty after a COMMENT repoint")
        (ok (equal "rewritten"
                   (nav:string-value (find :comment (nav:child-nodes (nav-locate root '()))
                                           :key #'nav:node-type)))
            "…and the comment reads its new content")))
    (let ((root (overlay-vs-oracle "set-pi-content" (document-xml "prolog")
                                   '((:set-pi nil "other")))))
      (when (and root (not (typep root 'error)))
        (ok (every-run-clean-p root) "no run dirty after a PI repoint")))
    (let ((root (overlay-vs-oracle "set-attribute-record-content" (document-xml "prolog")
                                   '((:set-attribute-content (1) "k" "9")))))
      (when (and root (not (typep root 'error)))
        (ok (every-run-clean-p root) "no run dirty after an ATTRIBUTE repoint")
        (ok (equal "9" (xp "string(/r/b/@k)" root))
            "…and the attribute reads its new content")))
    ;; Empty content on a comment/PI is NOT a deletion — §4.9 says
    ;; "empty content on a TEXT node deletes it", and only that.
    (let ((root (overlay-vs-oracle "set-comment-empty-keeps-the-node" (document-xml "prolog")
                                   '((:set-comment nil "")))))
      (when (and root (not (typep root 'error)))
        (ok (find :comment (nav:child-nodes (nav-locate root '())) :key #'nav:node-type)
            "an EMPTY comment is still a comment node (only text is deleted by empty content)")
        (ok (every-run-clean-p root) "…and emptying a comment is still structure-free")))
    (let ((root (overlay-vs-oracle "set-text-empty-deletes" (document-xml "mixed") '((:set-text (0) "")))))
      (when (and root (not (typep root 'error)))
        (ok (funcall (api "PD-RUN-DIRTY-P") (nav-locate root '(0)))
            "deleting a text node by emptying it dirties its parent's run (structural)")
        (ok (not (funcall (api "PD-RUN-DIRTY-P") (nav-locate root '(1))))
            "…and leaves the sibling's run clean")
        (ok (funcall (api "PD-EDITED-P") root)
            "…and pd-edited-p is now T — that repoint WAS an edit")))))

(deflaw nested-insertion
    ;; Audit 2026-08-16: PD-REPLACE-CHILDREN added — the returned-handle
    ;; block below drives the primitive directly, and it is the
    ;; primitive XInclude's expand-one calls.
    (:requires ("PD-FROM-SCAFFOLD" "PD-INSERT-AFTER" "PD-APPEND-CHILD" "PD-DELETE-NODE"
                "PD-REPLACE-CHILDREN"))
  "Insertion INTO an inserted fragment — XInclude's shape (replace,
   then recurse into the substituted subtree) and the case the
   backlog names as where a flat delta list stops sufficing. Under a
   link overlay it is no different from any other edit; this law says
   so, three levels deep, with a deletion inside the nursery too.

   And the half of §8.2 nothing else tests: expand-one recurses into
   the handles pd-replace-children RETURNS, so those handles are part
   of the contract (§5: \"returns the new piece-node handles\") — live
   piece-nodes of the parent's document, children of that parent, in
   order, and editable in turn."
  (overlay-vs-oracle "nursery-into-nursery" (document-xml "flat")
                     '((:insert-after (0) "<f><x/></f>")
                       (:append-child (1) "<f><y/></f>")
                       (:append-child (1 0) "<f><z k='1'/></f>")
                       (:delete (1 0 0))
                       (:append-child (1 0) "<f>leaf</f>")))
  ;; XInclude proper: replace ONE element with a foreign fragment, then
  ;; recurse into the returned handles and do it again inside them.
  (overlay-vs-oracle "xinclude-shape: replace an element with a fragment, nested"
                     (document-xml "nested")
                     '((:replace-children nil 0 0 "<f><inc><i1/></inc>tail</f>")
                       (:replace-children (0) 0 0 "<f><deeper><d1/></deeper></f>")
                       (:append-child (0 0 0) "<f>leaf</f>")))
  ;; --- the returned handles ---------------------------------------
  (let* ((xml (document-xml "flat"))
         (root (funcall (api "PD-FROM-SCAFFOLD") (nav:scaffold-parse xml)))
         (parent (nav-locate root '(1)))                ; <b/>, empty
         (with (fragment-nodes "<f><i1 k='1'><g1/></i1><i2/></f>"))
         (returned (funcall (api "PD-REPLACE-CHILDREN") parent
                            :from nil :to nil :with with)))
    (ok (and (listp returned) (= 2 (length returned)))
        "pd-replace-children returns one handle per inserted top-level node (got ~S)"
        returned)
    (ok (every #'nav::piece-node-p returned)
        "…they are piece-nodes, not the slice-nodes handed in as WITH")
    (ok (every (lambda (r) (eq (nav::pn-document r) (nav::pn-document parent))) returned)
        "…of the PARENT's document — §4.8: inserted nodes are COPIES, not the WITH nodes moved")
    (ok (every (lambda (n) (nav::slice-node-p n)) with)
        "…and the WITH nodes are untouched, still slice-nodes of their own document")
    (ok (equal '("i1" "i2") (mapcar #'nav:local-name returned))
        "…in document order, naming what was inserted (got ~S)"
        (mapcar #'nav:local-name returned))
    (ok (every (lambda (r) (eq parent (nav:parent-node r))) returned)
        "…each is a child of the parent it was inserted under")
    (ok (equal returned (nav:child-nodes parent))
        "…and they ARE the parent's child list, EQ for EQ")
    ;; recurse into a returned handle, exactly as expand-one does
    (let ((inner (funcall (api "PD-REPLACE-CHILDREN") (first returned)
                          :from nil :to nil
                          :with (fragment-nodes "<f><n1/><n2/></f>"))))
      (ok (equal '("n1" "n2") (mapcar #'nav:local-name inner))
          "a returned handle is editable in turn — nested insertion through the returned handle")
      (ok (equal '("n1" "n2") (mapcar #'nav:local-name (nav:child-nodes (first returned))))
          "…and reading the handle back agrees")
      (ok (equal "" (nav:string-value (first returned)))
          "…the fragment's original grandchild g1 is gone, replaced")))
  ;; --- the return contract across a TEXT MERGE (§14bis.3) ----------
  ;; "One handle per SURVIVING inserted node, in document order; when an
  ;; inserted text node is merged away, the handle returned in its place
  ;; is the SURVIVING record's." The return value addresses CONTENT, not
  ;; records — so it can hand back a record that existed before the
  ;; call. Three shapes, and each pins a different half of that.
  ;;
  ;; (a) the inserted record survives and absorbs the following text
  ;;     (§4.9: "merged into the earlier record" — here the new one).
  (let* ((root (funcall (api "PD-FROM-SCAFFOLD")
                        (nav:scaffold-parse (document-xml "mixed"))))
         (parent (nav-locate root '()))
         (a (nav-locate root '(0)))
         (returned (funcall (api "PD-INSERT-AFTER") a (fragment-nodes "<f>more</f>"))))
    (ok (= 1 (length returned))
        "one inserted text node yields exactly ONE handle (got ~D)" (length returned))
    (ok (every (lambda (r) (and (nav::piece-node-p r)
                                (eq parent (nav:parent-node r))
                                (member r (nav:child-nodes parent))))
               returned)
        "…a LIVE child of the parent, never a handle onto the dissolved record (got ~S)"
        returned)
    (ok (eq (first returned) (third (nav:child-nodes parent)))
        "…and it IS the surviving record at the seam")
    (ok (equal '(:text :element :text :element :text)
               (mapcar #'nav:node-type (nav:child-nodes parent)))
        "…the seam is ONE text node, not two (got ~S)"
        (mapcar #'nav:node-type (nav:child-nodes parent)))
    (ok (equal "moremid" (nav:string-value (first returned)))
        "…carrying both halves in order (got ~S)" (nav:string-value (first returned))))
  ;; (b) the PRE-EXISTING record survives — insert BEFORE an element
  ;;     that follows text, so the earlier record at the seam is one
  ;;     that existed before the call. §14bis.3 says that handle is what
  ;;     comes back; a substrate returning the dissolved new record
  ;;     hands XInclude a stale handle to recurse into.
  (let* ((root (funcall (api "PD-FROM-SCAFFOLD")
                        (nav:scaffold-parse (document-xml "mixed"))))
         (parent (nav-locate root '()))
         (b (nav-locate root '(1)))
         (mid (third (nav:child-nodes parent))))
    ;; the precondition is checked BEFORE the edit — after it, mid's
    ;; content is the merged string, which is the point.
    (ok (equal "mid" (nav:string-value mid)) "the pre-existing seam record is 'mid' (got ~S)"
        (nav:string-value mid))
    (let ((returned (funcall (api "PD-INSERT-BEFORE") b (fragment-nodes "<f>more</f>"))))
      (ok (= 1 (length returned)) "one handle for the one inserted text node (got ~D)"
          (length returned))
      (ok (eq (first returned) mid)
          "…and it is the SURVIVING record, which here EXISTED BEFORE THE CALL (§14bis.3: the return addresses content, not records)")
      (ok (equal "midmore" (nav:string-value (first returned)))
          "…now carrying both halves in order (got ~S)" (nav:string-value (first returned)))
      (ok (equal '(:text :element :text :element :text)
                 (mapcar #'nav:node-type (nav:child-nodes parent)))
          "…and the seam is one text node (got ~S)"
          (mapcar #'nav:node-type (nav:child-nodes parent)))))
  ;; (c) two INSERTED text nodes merging into one yield ONE handle.
  ;;     XML cannot express adjacent text in a single document, so the
  ;;     WITH list is two fragments concatenated — which is also the
  ;;     shape XInclude produces when it substitutes several parse="text"
  ;;     includes in a row.
  (let* ((root (funcall (api "PD-FROM-SCAFFOLD")
                        (nav:scaffold-parse "<r><a/><b/></r>")))
         (parent (nav-locate root '()))
         (a (nav-locate root '(0)))
         (returned (funcall (api "PD-INSERT-AFTER") a
                            (append (fragment-nodes "<f>one</f>")
                                    (fragment-nodes "<f>two</f>")))))
    (ok (= 1 (length returned))
        "two inserted text nodes that merge yield ONE handle, not two (got ~D)" (length returned))
    (ok (equal "onetwo" (nav:string-value (first returned)))
        "…addressing the merged content (got ~S)" (nav:string-value (first returned)))
    (ok (eq (first returned) (second (nav:child-nodes parent)))
        "…and it is the record actually in the tree")
    (ok (equal '(:element :text :element)
               (mapcar #'nav:node-type (nav:child-nodes parent)))
        "…with one text node between the elements (got ~S)"
        (mapcar #'nav:node-type (nav:child-nodes parent)))))

(deflaw root-rebuild-preserves-reads
    ;; Review 2026-08-16: random-script emits every op kind but
    ;; :set-text, so the requires must name every op substrate-apply-op
    ;; can reach — three were missing.
    ;; Audit 2026-08-16: PD-RUN-DIRTY-P and PD-EDITED-P were called by
    ;; the body and ABSENT from :requires — the exact defect the review
    ;; fixed elsewhere, still here. PD-SET-CONTENT added with the
    ;; generator's new :set-text op.
    (:requires ("PD-FROM-SCAFFOLD" "PD-REBUILD" "PD-REPLACE-CHILDREN" "PD-DELETE-NODE"
                "PD-INSERT-BEFORE" "PD-INSERT-AFTER" "PD-APPEND-CHILD"
                "PD-SET-ATTRIBUTE" "PD-REMOVE-ATTRIBUTE" "PD-SET-CONTENT"
                "PD-RUN-DIRTY-P" "PD-EDITED-P"))
  "read(overlay) ≡ read(rebuild(root, overlay)) — including DOCUMENT
   ORDER over every node — and the whole-document rebuild (root,
   :forward t) is index-clean: no run is dirty, no edit layer remains,
   record index order is document order again (§6.8's guard, asserted
   directly and not merely by the flags)."
  (flet ((rebuild-and-check (name xml script)
           (let* ((before (substrate-apply xml script))
                  (sig-before (order-signature before))
                  (tree-before (oracle-apply xml script))
                  (after (funcall (api "PD-REBUILD") before :forward t)))
             (ok (eq before after) "~A: forwarded root rebuild returns the same document node" name)
             (ok (null (same-tree-p after tree-before))
                 "~A: reads after root rebuild equal reads before: ~A~%      script ~S" name
                 (same-tree-p after tree-before) script)
             (ok (equal sig-before (order-signature after))
                 "~A: document order preserved across root rebuild~%      script ~S" name script)
             (ok (notany (api "PD-RUN-DIRTY-P") (xp "//*" after))
                 "~A: no run dirty after root rebuild~%      script ~S" name script)
             (ok (not (funcall (api "PD-EDITED-P") after))
                 "~A: edit layer gone after root rebuild~%      script ~S" name script)
             ;; §6.8: "after a root rebuild index order is document
             ;; order again" — the payoff the substrate promises to keep
             ;; available. The flags above do not imply it; this does.
             (let ((indices (index-order-signature after)))
               (ok (equal indices (sort (copy-list indices) #'<))
                   "~A: record index order IS document order after the root rebuild (§6.8): ~S"
                   name indices))
             after)))
    ;; §4.7's CORRECTION, stated as its own script rather than hoped for
    ;; from a seed: rebuild drops card entries by LOGICAL subtree
    ;; membership — the domain of the old→new map — not by the physical
    ;; interval [E, run-end(E)), which does not contain a nursery
    ;; descendant's index. With the physical rule a root rebuild leaves
    ;; stale entries behind and "edit layer gone" fails. Every script
    ;; here plants a card entry on a NURSERY parent.
    (rebuild-and-check "nested-insertion (the §4.7 correction)" (document-xml "flat")
                       '((:insert-after (0) "<f><x/></f>")
                         (:append-child (1) "<f><y/></f>")
                         (:append-child (1 0) "<f><z/></f>")
                         (:append-child (1 0 0) "<f>deep</f>")))
    (rebuild-and-check "nested insertion under a nested replace" (document-xml "nested")
                       '((:replace-children nil 0 0 "<f><inc><i1/></inc></f>")
                         (:append-child (0 0) "<f><i2 k='1'/></f>")
                         (:set-attribute (0 0 0) "id" "9")
                         (:remove-attribute (0 0 0) "k")))
    (dolist (entry *documents*)
      (destructuring-bind (name xml) entry
        (loop for seed from 11 to 13
              do (rebuild-and-check (format nil "~A#~D" name seed)
                                    xml (random-script xml 6 :seed seed)))))))

(deflaw card-table-localises-blittability
    ;; Audit 2026-08-16: PD-INSERT-AFTER, PD-REMOVE-ATTRIBUTE and
    ;; PD-EDITED-P added — the §4.4 clean-sibling block and the
    ;; two-flags block below call them, and PD-DELETE-NODE was declared
    ;; and never called (now it is).
    (:requires ("PD-FROM-SCAFFOLD" "PD-RUN-DIRTY-P" "PD-DELETE-NODE" "PD-APPEND-CHILD"
                "PD-SET-ATTRIBUTE" "PD-INSERT-AFTER" "PD-REMOVE-ATTRIBUTE"
                "PD-EDITED-P"))
  "A subtree the edit list does not intersect is still blittable and
   its blit is identical to the unedited case; a subtree containing an
   edit point — and every ancestor of it — is dirty; siblings that do
   not contain one are clean."
  (let* ((xml (document-xml "deep"))
         (pristine (nav:scaffold-parse xml))
         (root (funcall (api "PD-FROM-SCAFFOLD") (nav:scaffold-parse xml))))
    ;; edit inside /r/a/b/c: append a child to d
    (funcall (api "PD-APPEND-CHILD") (nav-locate root '(0 0 0 0)) (fragment-nodes "<f><n/></f>"))
    (let ((r (nav-locate root '())) (a (nav-locate root '(0))) (b (nav-locate root '(0 0)))
          (c (nav-locate root '(0 0 0))) (d (nav-locate root '(0 0 0 0)))
          (e (nav-locate root '(1))) (f (nav-locate root '(2))) (g (nav-locate root '(2 0))))
      (dolist (dirty (list r a b c d))
        (ok (funcall (api "PD-RUN-DIRTY-P") dirty) "~A dirty (contains the edit point)" (nav:local-name dirty)))
      (dolist (clean (list e f g))
        (ok (not (funcall (api "PD-RUN-DIRTY-P") clean)) "~A clean (does not contain it)" (nav:local-name clean)))
      ;; the clean subtree /r/f blits identically to the pristine /r/f.
      ;; (Review 2026-08-16: today pb-append-copy of a PIECE node is
      ;; pb-walk-copy — a link walk, not the index-run blit — so this
      ;; assertion is weaker than its label until a piece→piece blit
      ;; exists (spec §13). Kept: it is still the reader-level claim.)
      (let* ((pb (nav:make-piece-builder))
             (_ (nav:pb-append-copy pb f))
             (copy (first (nav:child-nodes (nav:piece-builder-root pb)))))
        (declare (ignore _))
        (ok (null (sdiff:compare-trees copy (nav-locate pristine '(2)) ""))
            "clean subtree f blits identically to the unedited f"))
      ;; Review 2026-08-16: a NURSERY element's run. With a derived
      ;; subtree-end the nursery element n's interval would be [n, 5)
      ;; — empty — and n would read CLEAN after its own child list
      ;; changed (worked in the image). The run-ends column is what
      ;; makes this hold; assert it.
      (let ((n (nav-locate root '(0 0 0 0 0))))
        (ok (and n (equal "n" (nav:local-name n))) "the inserted n is at /r/a/b/c/d/n")
        (ok (not (funcall (api "PD-RUN-DIRTY-P") n)) "a freshly inserted nursery element is clean")
        (funcall (api "PD-APPEND-CHILD") n (fragment-nodes "<f><m/></f>"))
        (ok (funcall (api "PD-RUN-DIRTY-P") n) "nursery element n dirty after its child list changed")
        (ok (funcall (api "PD-RUN-DIRTY-P") d) "…and its base ancestor d still dirty")
        ;; §4.3's CORRECTION: "a parent's index lies inside every
        ;; ancestor's run" is FALSE for a nursery parent (its index is
        ;; past the base count, outside every base ancestor's
        ;; interval). The property holds by MONOTONICITY — the earlier
        ;; insertion's own entry is inside them and entries are never
        ;; removed except by rebuild. So the WHOLE base ancestor chain
        ;; must still read dirty, and the disjoint subtrees must not.
        (dolist (ancestor (list (nav-locate root '()) (nav-locate root '(0))
                                (nav-locate root '(0 0)) (nav-locate root '(0 0 0))))
          (ok (funcall (api "PD-RUN-DIRTY-P") ancestor)
              "~A still dirty with only a NURSERY parent's entry to prove it (monotonicity, §4.3)"
              (nav:local-name ancestor)))
        (dolist (clean (list (nav-locate root '(1)) (nav-locate root '(2))))
          (ok (not (funcall (api "PD-RUN-DIRTY-P") clean))
              "…and ~A is still clean — the nursery entry did not leak sideways"
              (nav:local-name clean)))))
    ;; an attribute edit dirties its element's run but not a sibling's
    (funcall (api "PD-SET-ATTRIBUTE") (nav-locate root '(1)) nil "k" "" "v")
    (ok (funcall (api "PD-RUN-DIRTY-P") (nav-locate root '(1))) "attribute edit dirties e")
    (ok (not (funcall (api "PD-RUN-DIRTY-P") (nav-locate root '(2)))) "…and leaves f clean")
    ;; a subtree DELETION is not a tombstone (§4.3): it unlinks, the
    ;; records stay physically inside the parent's run, and that is
    ;; exactly why the parent is now dirty.
    (funcall (api "PD-DELETE-NODE") (nav-locate root '(2 0)))
    (ok (funcall (api "PD-RUN-DIRTY-P") (nav-locate root '(2)))
        "deleting g dirties f — the unlinked records are still inside f's run"))
  ;; --- §4.4's worked example, asserted on the consumer that breaks --
  ;; The spec's reproduction: <r><a/><b><c/></b><d>dt</d></r> with a
  ;; nursery element inserted after b. With a DERIVED subtree-end, b's
  ;; run becomes [b, nursery) and swallows d, so string-value(b)
  ;; answers "dt" — d's text — while b is CLEAN by the card table (b's
  ;; child list never changed). A clean run with a wrong extent is the
  ;; silent failure the run-ends COLUMN exists to prevent; assert it on
  ;; string-value (piece-node), the one caller pn-subtree-end has.
  (let* ((root (funcall (api "PD-FROM-SCAFFOLD")
                        (nav:scaffold-parse "<r><a/><b><c/></b><d>dt</d></r>")))
         (b (nav-locate root '(1)))
         (d (nav-locate root '(2))))
    (funcall (api "PD-INSERT-AFTER") b (fragment-nodes "<f><n/></f>"))
    (ok (not (funcall (api "PD-RUN-DIRTY-P") b))
        "b is CLEAN after a sibling insertion — its own child list did not change")
    (ok (not (funcall (api "PD-RUN-DIRTY-P") d))
        "…and so is d")
    (ok (funcall (api "PD-RUN-DIRTY-P") (nav-locate root '()))
        "…while r, whose child list DID change, is dirty")
    (ok (equal "" (nav:string-value b))
        "string-value(b) is empty — a clean sibling's run must not swallow the nursery record or d (got ~S)"
        (nav:string-value b))
    (ok (equal "dt" (nav:string-value d))
        "string-value(d) is its own text, not the nursery's (got ~S)" (nav:string-value d))
    (ok (equal "" (xp "string(/r/b)" root))
        "…the same through XPath, which is how a consumer meets it (got ~S)"
        (xp "string(/r/b)" root))
    (ok (equal "" (nav:string-value (nav-locate root '(2))))
        "and the inserted n, read as a run of its own, carries no text (got ~S)"
        (nav:string-value (nav-locate root '(2))))
    (ok (equal '("a" "b" "n" "d") (mapcar #'nav:local-name (nav-element-children (nav-locate root '()))))
        "…with the links themselves correct throughout (got ~S)"
        (mapcar #'nav:local-name (nav-element-children (nav-locate root '())))))
  ;; --- the three-way attribute control set --------------------------
  ;; Write model measured 2026-08-16 (replace-in-place + kind-6 revive,
  ;; 38× the write throughput of append-and-clobber and no dead-record
  ;; growth). Its three cases land differently on the card table:
  ;;   set of an EXISTING name → in-place repoint → no card entry, CLEAN
  ;;   set of a NEW name       → appended record  → card entry,   DIRTY
  ;;   remove                  → tombstone        → no card entry, CLEAN
  ;; The first two DISAGREE, and that is the sharpest positive/negative
  ;; pair pd-run-dirty-p admits: an implementation that appends on every
  ;; set, or repoints on every set, collapses them and passes neither.
  (flet ((after (edit)
           (let* ((root (funcall (api "PD-FROM-SCAFFOLD")
                                 (nav:scaffold-parse "<r><a id='1' j='2'/><b/></r>")))
                  (a (nav-locate root '(0))))
             (funcall edit a)
             (values root a))))
    (multiple-value-bind (root a)
        (after (lambda (a) (funcall (api "PD-SET-ATTRIBUTE") a nil "id" "" "9")))
      (ok (not (funcall (api "PD-RUN-DIRTY-P") a))
          "set of an EXISTING attribute name repoints in place — a's run stays CLEAN")
      (ok (notany (api "PD-RUN-DIRTY-P") (xp "//*" root))
          "…and no run anywhere is dirty"))
    (multiple-value-bind (root a)
        (after (lambda (a) (funcall (api "PD-SET-ATTRIBUTE") a nil "k" "" "v")))
      (ok (funcall (api "PD-RUN-DIRTY-P") a)
          "set of a NEW attribute name appends a record — a's run is DIRTY")
      (ok (not (funcall (api "PD-RUN-DIRTY-P") (nav-locate root '(1))))
          "…while the sibling b stays clean"))
    (multiple-value-bind (root a)
        (after (lambda (a) (funcall (api "PD-REMOVE-ATTRIBUTE") a
                                    (find "id" (nav:attributes a)
                                          :key #'nav:local-name :test #'equal))))
      (ok (not (funcall (api "PD-RUN-DIRTY-P") a))
          "remove tombstones — no card entry, a's run stays CLEAN")
      (ok (notany (api "PD-RUN-DIRTY-P") (xp "//*" root))
          "…and no run anywhere is dirty")))
  ;; --- pd-edited-p and pd-run-dirty-p answer DIFFERENT questions ----
  ;; §4.3 / §6.8. A tombstone takes NO card entry — the run stays
  ;; contiguous and no index scan is misled — so every run reads CLEAN
  ;; while the GLOBAL flag is T. §6.8's order-by-index guard is the
  ;; global one precisely because order is a global property, and an
  ;; implementation that made one of these an alias for the other would
  ;; pass every other law in this suite.
  (let* ((root (funcall (api "PD-FROM-SCAFFOLD")
                        (nav:scaffold-parse (document-xml "prolog"))))
         (b (nav-locate root '(1)))
         (k (find "k" (nav:attributes b) :key #'nav:local-name :test #'equal)))
    (ok (not (funcall (api "PD-EDITED-P") root)) "a freshly blitted document is not edited")
    (funcall (api "PD-REMOVE-ATTRIBUTE") b k)
    (ok (not (funcall (api "PD-RUN-DIRTY-P") b))
        "a tombstone takes NO card entry — b's run is still contiguous and blittable")
    (ok (notany (api "PD-RUN-DIRTY-P") (xp "//*" root))
        "…no run anywhere is dirty")
    (ok (funcall (api "PD-EDITED-P") root)
        "…and yet pd-edited-p is T: the two flags answer different questions (§4.3, §6.8)")
    ;; §14bis.2: pd-edited-p is COMPUTED from three O(1) terms, not
    ;; latched. Reviving the last tombstone on an otherwise-unedited
    ;; document takes the tombstone count back to zero and the flag
    ;; back to NIL — which is what makes §6.8's order-by-index guard
    ;; RECOVERABLE. A sticky flag is sound and passes every other
    ;; assertion in this suite; only this one separates them.
    (funcall (api "PD-SET-ATTRIBUTE") b nil "k" "" "2")
    (ok (not (funcall (api "PD-RUN-DIRTY-P") b))
        "reviving the tombstone is still an in-place write — b's run stays CLEAN")
    (ok (not (funcall (api "PD-EDITED-P") root))
        "…and pd-edited-p returns to NIL: it is EXACT, not sticky (§14bis.2)")
    (ok (eql 2 (round (xp "count(//b/@*)" root)))
        "…with both attributes present again (got ~S)" (xp "count(//b/@*)" root))
    ;; the positive control for the pair: a structural edit moves BOTH
    (funcall (api "PD-APPEND-CHILD") b (fragment-nodes "<f><z/></f>"))
    (ok (funcall (api "PD-RUN-DIRTY-P") b) "a structural edit on b dirties b's run")
    (ok (funcall (api "PD-EDITED-P") root) "…and pd-edited-p is T again")))

(deflaw identity-across-operations
    ;; Audit 2026-08-16: PD-APPEND-CHILD was declared and never called;
    ;; it is now (the attribute-shadowing block). PD-SET-ATTRIBUTE and
    ;; PD-REMOVE-ATTRIBUTE added for the two blocks §4.8 and Decision of 2026-11-18
    ;; require.
    (:requires ("PD-FROM-SCAFFOLD" "PD-REBUILD" "PD-DELETE-NODE" "PD-INSERT-AFTER"
                "PD-APPEND-CHILD" "PD-SET-ATTRIBUTE" "PD-REMOVE-ATTRIBUTE"))
  "EQ-is-index survives every edit; across a FORWARDED root rebuild, a
   surviving handle is EQ to itself and answers as before; a handle
   onto a deleted subtree is parentless-but-readable until the
   enclosing run is rebuilt and STALE after it (§4.8); an UNFORWARDED
   rebuild stales instead of forwarding (§4.7's index := -1), which is
   the \"iff\" in \"EQ across a rebuild iff :forward\".

   Three attribute cases the measured write model makes observable
   (replace-in-place with a kind-6 revive arm, benchmarked 2026-08-16):
   a handle to an attribute SURVIVES a set of that attribute, is EQ to
   the handle the set returns and reads the new value (agreeing with
   the STP oracle, which the append model would not); remove-then-set
   of the same name REVIVES that record, EQ to the original handle,
   which is the only observable difference between a revive and a fresh
   append; and a handle to a record removed and NEVER re-set signals on
   kind dispatch (Decision of 2026-11-18: `node-type`'s ecase has no 6 arm, and
   that is §4.8's stale-handle behaviour, not a defect)."
  (let* ((root (funcall (api "PD-FROM-SCAFFOLD") (nav:scaffold-parse (document-xml "deep"))))
         (g (nav-locate root '(2 0)))
         (d (nav-locate root '(0 0 0 0)))
         (d-index (nav::pn-index d))
         (e (nav-locate root '(1)))
         (memo (make-hash-table :test 'eq)))
    (setf (gethash g memo) :g (gethash d memo) :d)
    (ok (eq d (nav::piece-node-at (nav::pn-document root) d-index))
        "EQ is index identity before any edit")
    (funcall (api "PD-INSERT-AFTER") e (fragment-nodes "<f><x/></f>"))
    (ok (eq d (nav::piece-node-at (nav::pn-document root) d-index))
        "…and after an in-place insertion: nothing moved (§4.8)")
    (funcall (api "PD-DELETE-NODE") d)
    ;; §4.8's XQUF-shaped window, untested until now: between the
    ;; delete and the rebuild the handle is PARENTLESS but READABLE.
    (ok (null (nav:parent-node d)) "a deleted subtree's root is parentless immediately")
    (ok (equal "d" (nav:local-name d)) "…but still readable through its handle (§4.8, XQUF-shaped)")
    (ok (equal "deep" (nav:string-value d)) "…including its content")
    (ok (eq g (nav-locate root '(3 0))) "g still EQ after an insertion shifted its path")
    (ok (eq e (nav-locate root '(1))) "e still EQ after edits around it")
    (let ((document (nav::pn-document g)))
      (funcall (api "PD-REBUILD") root :forward t)
      ;; §14bis.1: a rebuild NEVER changes the document — the new block
      ;; is appended to the same columns and spliced in, root case
      ;; included, so forwarding rewrites pn-index only. §4.7's
      ;; "reclaimed only by a root rebuild into a fresh document" is
      ;; retracted; reclamation is §13's deferred item.
      (ok (eq document (nav::pn-document g))
          "a forwarded rebuild rewrites pn-index only — pn-document is never touched (§14bis.1)")
      (ok (eq document (nav::pn-document root))
          "…and the document handle still points at the same piece-document"))
    (ok (eq g (nav-locate root '(3 0))) "g EQ across a forwarded root rebuild")
    (ok (equal "g" (nav:local-name g)) "g answers its name after the rebuild")
    (ok (eq :g (gethash g memo)) "EQ-keyed memo survives the rebuild")
    (ok (stale-node-p (refusal-condition (lambda () (nav:local-name d))))
        "a handle onto a deleted subtree signals `stale-node` after the rebuild (§14bis.7)")
    (ok (eql -1 (nav::pn-index d)) "…and carries the -1 marking (got ~D)" (nav::pn-index d)))
  ;; --- the "iff" : an UNFORWARDED rebuild does NOT preserve EQ ------
  (let* ((root (funcall (api "PD-FROM-SCAFFOLD") (nav:scaffold-parse (document-xml "deep"))))
         (f (nav-locate root '(2)))
         (g (nav-locate root '(2 0))))
    (funcall (api "PD-APPEND-CHILD") f (fragment-nodes "<f><h/></f>"))
    (let ((f2 (funcall (api "PD-REBUILD") f)))
      (ok (not (eq f2 f)) "without :forward, the rebuilt run's handle is NOT the old one")
      (ok (not (eq g (nav-locate root '(2 0))))
          "…nor are its descendants' — EQ across a rebuild holds IFF :forward (§4.8)")
      ;; §4.7 step 4 / §14bis.7 state BOTH halves of the mechanism and
      ;; require both: the old wrapper's index := -1, AND every accessor
      ;; on it signals `stale-node`. A handle must never silently read
      ;; whatever record now occupies its old slot.
      (ok (eql -1 (nav::pn-index g))
          "…the old wrapper is marked stale (§4.7: index := -1, got ~D)" (nav::pn-index g))
      (ok (refusal-condition (lambda () (nav:local-name g)))
          "…and an accessor on it signals rather than answering")
      (ok (every (lambda (accessor) (stale-node-p (refusal-condition
                                                   (lambda () (funcall accessor g)))))
                 (list #'nav:local-name #'nav:node-type #'nav:child-nodes #'nav:parent-node))
          "…specifically `stale-node`, from every accessor (§14bis.7)")
      (ok (equal "g" (nav:local-name (first (nav:child-nodes f2))))
          "…while the rebuilt block reads exactly as before")))
  ;; --- attribute handles under replace-in-place ---------------------
  ;; The write model measured on 2026-08-16. A set of an EXISTING name
  ;; repoints the record that is already there, so the handle taken
  ;; BEFORE the set is the same record and reads the NEW value — EQ
  ;; preserved, and agreeing with the STP oracle's
  ;; (setf attribute-value), which the append model would not.
  (let* ((root (funcall (api "PD-FROM-SCAFFOLD")
                        (nav:scaffold-parse "<r><a id='1' j='2'/><b/><c/></r>")))
         (a (nav-locate root '(0)))
         (id (first (nav:attributes a)))
         (j (second (nav:attributes a))))
    (ok (equal '("id" "j") (mapcar #'nav:local-name (nav:attributes a)))
        "the source attributes are in source order (got ~S)"
        (mapcar #'nav:local-name (nav:attributes a)))
    (ok (equal "1" (nav:string-value id)) "…and id reads its source value")
    (let ((returned (funcall (api "PD-SET-ATTRIBUTE") a nil "id" "" "9")))
      (ok (eq returned id)
          "pd-set-attribute of an EXISTING name repoints that record — the returned handle is EQ to the one held before")
      (ok (equal "9" (nav:string-value id))
          "…so a handle taken BEFORE the set reads the NEW value (got ~S) — the cached string was cleared"
          (nav:string-value id))
      (ok (equal '("id" "j") (mapcar #'nav:local-name (nav:attributes a)))
          "…and POSITION is preserved (got ~S)" (mapcar #'nav:local-name (nav:attributes a)))
      (ok (= 2 (length (nav:attributes a)))
          "…with no record added (got ~D)" (length (nav:attributes a))))
    ;; Revival is EQ-preserving too: the kind-6 arm of the same scan.
    ;; This is the observable signature that distinguishes a revive from
    ;; a fresh append — nothing else can tell them apart.
    (funcall (api "PD-REMOVE-ATTRIBUTE") a id)
    (ok (equal '("j") (mapcar #'nav:local-name (nav:attributes a)))
        "a tombstoned attribute is absent from `attributes` (got ~S)"
        (mapcar #'nav:local-name (nav:attributes a)))
    (let ((revived (funcall (api "PD-SET-ATTRIBUTE") a nil "id" "" "5")))
      (ok (eq revived id)
          "remove then set the same name REVIVES the record in place — EQ to the original handle, not a fresh append")
      (ok (equal "5" (nav:string-value id)) "…reading the new value (got ~S)" (nav:string-value id))
      (ok (equal '("id" "j") (mapcar #'nav:local-name (nav:attributes a)))
          "…in its original position (got ~S)" (mapcar #'nav:local-name (nav:attributes a)))
      (ok (= 2 (length (nav:attributes a)))
          "…still exactly two attributes (got ~D)" (length (nav:attributes a))))
    ;; Decision of 2026-11-18(b): kind dispatch on a tombstone SIGNALS. This must
    ;; use an attribute that is NEVER re-set — a revived one is live
    ;; again and would pass for the wrong reason. `j` is that one.
    (funcall (api "PD-REMOVE-ATTRIBUTE") a j)
    (ok (equal '("id") (mapcar #'nav:local-name (nav:attributes a)))
        "the removed-and-never-re-set j is gone from `attributes` (got ~S)"
        (mapcar #'nav:local-name (nav:attributes a)))
    (ok (eql 0 (round (xp "count(//a/@j)" root))) "…and from the attribute axis")
    (dolist (accessor (list (cons "node-type" #'nav:node-type)
                            (cons "local-name" #'nav:local-name)
                            (cons "string-value" #'nav:string-value)))
      (ok (handler-case (progn (funcall (cdr accessor) j) nil) (error () t))
          "a handle to the TOMBSTONED record signals on ~A (Decision of 2026-11-18: the kind ecase has no 6 arm)"
          (car accessor)))))

(deflaw edits-refused-inside-read-extent
    ;; Audit 2026-08-16: PD-REPLACE-CHILDREN, PD-INSERT-BEFORE,
    ;; PD-INSERT-AFTER and PD-REMOVE-ATTRIBUTE added — the law claims
    ;; EVERY edit op is checked and drove only five of nine.
    (:requires ("PD-FROM-SCAFFOLD" "PD-REBUILD" "PD-DELETE-NODE"
                "PD-APPEND-CHILD" "PD-SET-ATTRIBUTE" "PD-SET-CONTENT"
                "PD-REPLACE-CHILDREN" "PD-INSERT-BEFORE" "PD-INSERT-AFTER"
                "PD-REMOVE-ATTRIBUTE"))
  "The borrow discipline: a *document-order-index* extent — a
   transform or an XPath evaluation in progress — is a shared read
   borrow, and EVERY edit is an exclusive one. Each of the nine edit
   ops signals inside the extent and succeeds outside it; the
   condition is one the spec names (`borrow-conflict` §4.6.1 /
   `edit-inside-read-extent` §4.7), not whatever error a wrong arity
   would raise; and READS inside the extent proceed, because it is a
   SHARED borrow and not a lock. A runtime RefCell, enforced rather
   than hoped for."
  (let ((conditions '()))
    (flet ((refused-p (label thunk)
             (let ((c (refusal-condition
                       (lambda ()
                         (let ((nav:*document-order-index* (make-hash-table :test 'eq)))
                           (funcall thunk))))))
               (push (cons label c) conditions)
               (and c t)))
           ;; Audit 2026-08-16: the corpus "mixed" document has NO
           ;; attributes, so the remove-attribute probes below would
           ;; have passed NIL and "refused" for the wrong reason. This
           ;; document has text directly under the root AND attributes.
           (fresh () (funcall (api "PD-FROM-SCAFFOLD")
                              (nav:scaffold-parse
                               "<r>lead<a id='1'>one</a>mid<b k='2'>two</b>tail</r>"))))
      (let* ((root (fresh))
             (text (lambda () (find :text (nav:child-nodes (nav-locate root '()))
                                    :key #'nav:node-type))))
        (ok (refused-p "delete" (lambda () (funcall (api "PD-DELETE-NODE") (nav-locate root '(0))))) "delete refused in extent")
        (ok (refused-p "append-child" (lambda () (funcall (api "PD-APPEND-CHILD") (nav-locate root '(0)) (fragment-nodes "<f><x/></f>")))) "append refused in extent")
        (ok (refused-p "insert-before" (lambda () (funcall (api "PD-INSERT-BEFORE") (nav-locate root '(0)) (fragment-nodes "<f><x/></f>")))) "insert-before refused in extent")
        (ok (refused-p "insert-after" (lambda () (funcall (api "PD-INSERT-AFTER") (nav-locate root '(0)) (fragment-nodes "<f><x/></f>")))) "insert-after refused in extent")
        (ok (refused-p "replace-children" (lambda () (funcall (api "PD-REPLACE-CHILDREN") (nav-locate root '(0)) :from nil :to nil :with (fragment-nodes "<f><x/></f>")))) "replace-children refused in extent")
        (ok (refused-p "set-attribute" (lambda () (funcall (api "PD-SET-ATTRIBUTE") (nav-locate root '(0)) nil "k" "" "v"))) "set-attribute refused in extent")
        (ok (refused-p "remove-attribute" (lambda () (funcall (api "PD-REMOVE-ATTRIBUTE") (nav-locate root '(1)) (first (nav:attributes (nav-locate root '(1))))))) "remove-attribute refused in extent")
        (ok (refused-p "set-content" (lambda () (funcall (api "PD-SET-CONTENT") (funcall text) "z"))) "set-content refused in extent")
        (ok (refused-p "regional rebuild" (lambda () (funcall (api "PD-REBUILD") (nav-locate root '(0))))) "regional rebuild refused in extent")
        (ok (refused-p "root rebuild" (lambda () (funcall (api "PD-REBUILD") root :forward t))) "root rebuild refused in extent")
        ;; The refusals must be REFUSALS. `refused-p` accepts any error,
        ;; so a wrong arity, a NIL argument or an unrelated type-error
        ;; would read as "correctly refused" — the defect the review
        ;; found here and fixed with positive controls. This is the
        ;; other half of that fix: the condition class itself.
        (let ((wrong (remove-if (lambda (entry) (borrow-refusal-p (cdr entry))) conditions)))
          (ok (null wrong)
              "every refusal signalled a condition the spec names (borrow-conflict / edit-inside-read-extent); these did not: ~S"
              (mapcar (lambda (entry) (list (car entry) (type-of (cdr entry)))) wrong)))
        ;; §14bis.6: one condition, one subtype. `borrow-conflict` is
        ;; the general form; `edit-inside-read-extent` is a SUBTYPE of
        ;; it, signalled for the ROOT case — which is every refusal in
        ;; this law. Asserting the relation directly stops the two
        ;; names drifting into two unrelated classes.
        (ok (let ((general (dom-condition-class "BORROW-CONFLICT"))
                  (specific (dom-condition-class "EDIT-INSIDE-READ-EXTENT")))
              (and general specific (subtypep specific general)))
            "edit-inside-read-extent is a SUBTYPE of borrow-conflict, both in CL-XML-VOCABULARIES/DOM (§14bis.6)")
        (let ((wrong (remove-if (lambda (entry)
                                  (condition-of-p (cdr entry) "EDIT-INSIDE-READ-EXTENT"))
                                conditions)))
          (ok (null wrong)
              "…and a *document-order-index* extent is the ROOT case, so each refusal signalled edit-inside-read-extent specifically; these did not: ~S"
              (mapcar (lambda (entry) (list (car entry) (type-of (cdr entry)))) wrong)))
        ;; A read extent is a SHARED borrow: reading inside it proceeds.
        ;; Without this, "refuse everything while the variable is bound"
        ;; passes the law and breaks every transform.
        (ok (handler-case
                (let ((nav:*document-order-index* (make-hash-table :test 'eq)))
                  (and (plusp (xp "count(//*)" root))
                       (stringp (xp "string(/r/a)" root))))
              (error () nil))
            "reads inside the extent proceed — it is a shared borrow, not a lock")
        ;; Positive controls, one per op — same document, no extent
        ;; bound (review 2026-08-16, extended to the four ops added).
        ;; Each control must PROCEED and LAND. "Returned without
        ;; signalling" is exactly what a do-nothing stub does, so a
        ;; control without an effect check certifies nothing (measured
        ;; against stubs 2026-08-16). Fragments carry distinct names so
        ;; each effect is identifiable.
        ;; Document: <r>lead<a id='1'>one</a>mid<b k='2'>two</b>tail</r>
        (flet ((succeeds-p (thunk verify)
                 (handler-case (progn (funcall thunk)
                                      (or (funcall verify)
                                          (progn (format t "~&      (proceeded but did not land)~%") nil)))
                   (error (c) (format t "~&      (~A)~%" c) nil)))
               (names (node) (mapcar #'nav:local-name (nav-element-children node))))
          (ok (succeeds-p (lambda () (funcall (api "PD-APPEND-CHILD") (nav-locate root '(0)) (fragment-nodes "<f><c1/></f>")))
                          (lambda () (equal '("c1") (names (nav-locate root '(0))))))
              "append lands outside any extent")
          (ok (succeeds-p (lambda () (funcall (api "PD-INSERT-BEFORE") (nav-locate root '(0)) (fragment-nodes "<f><c2/></f>")))
                          (lambda () (equal '("c2" "a" "b") (names (nav-locate root '())))))
              "insert-before lands outside any extent")
          (ok (succeeds-p (lambda () (funcall (api "PD-INSERT-AFTER") (nav-locate root '(0)) (fragment-nodes "<f><c3/></f>")))
                          (lambda () (equal '("c2" "c3" "a" "b") (names (nav-locate root '())))))
              "insert-after lands outside any extent")
          (ok (succeeds-p (lambda () (funcall (api "PD-SET-ATTRIBUTE") (nav-locate root '(0)) nil "k" "" "v"))
                          (lambda () (equal "v" (xp "string(//c2/@k)" root))))
              "set-attribute lands outside any extent")
          (ok (succeeds-p (lambda () (funcall (api "PD-REMOVE-ATTRIBUTE") (nav-locate root '(0))
                                              (first (nav:attributes (nav-locate root '(0))))))
                          (lambda () (eql 0 (round (xp "count(//c2/@*)" root)))))
              "remove-attribute lands outside any extent")
          (ok (succeeds-p (lambda () (funcall (api "PD-SET-CONTENT") (funcall text) "z"))
                          (lambda () (equal "z" (nav:string-value (funcall text)))))
              "set-content lands outside any extent")
          (ok (succeeds-p (lambda () (funcall (api "PD-REPLACE-CHILDREN") (nav-locate root '(0))
                                              :from nil :to nil :with (fragment-nodes "<f><c4/></f>")))
                          (lambda () (equal '("c4") (names (nav-locate root '(0))))))
              "replace-children lands outside any extent")
          (ok (succeeds-p (lambda () (funcall (api "PD-REBUILD") (nav-locate root '(0))))
                          (lambda () (and (equal "c2" (nav:local-name (nav-locate root '(0))))
                                          (equal '("c4") (names (nav-locate root '(0)))))))
              "regional rebuild lands outside any extent (and is read-invisible)")
          (ok (succeeds-p (lambda () (funcall (api "PD-DELETE-NODE") (nav-locate root '(0)))
                                  (funcall (api "PD-REBUILD") root :forward t))
                          (lambda () (equal '("c3" "a" "b") (names (nav-locate root '())))))
              "delete + root rebuild land outside any extent"))))))

(defvar *borrow-node* nil)
(defvar *borrow-thunk* nil)

(defun with-borrow (node thunk)
  "Run THUNK inside (with-read-extent (NODE) …). The macro is resolved
   by name at run time, so this file loads before it exists."
  (let ((*borrow-node* node) (*borrow-thunk* thunk))
    (eval `(,(api "WITH-READ-EXTENT") (mutation-differential::*borrow-node*)
             (funcall mutation-differential::*borrow-thunk*)))))

(deflaw per-run-borrows
    (:requires ("PD-FROM-SCAFFOLD" "WITH-READ-EXTENT" "PD-REBUILD" "PD-APPEND-CHILD"
                "PD-INSERT-AFTER" "PD-DELETE-NODE" "PD-SET-ATTRIBUTE"
                "PD-BORROW-GRANULARITY")
     ;; §14bis.5: granularity is DECLARED, not inferred. Both values of
     ;; §4.6.1 rule 4 are correct, and a root-only build fails this
     ;; law's "proceeds" assertions by construction — so without the
     ;; declaration the gate cannot tell a permitted choice from a
     ;; defect. v1 answers :root, so this law is expected to skip; the
     ;; point is that it skips for a STATED reason.
     :skip-when (let ((granularity (funcall (api "PD-BORROW-GRANULARITY"))))
                  (unless (eq granularity :run)
                    (format nil "this build declares (pd-borrow-granularity) = ~S; per-run assertions apply only to :run (§14bis.5)"
                            granularity))))
  "The fractal extent: a read borrow covers ONE node's logical subtree.
   Edits and rebuilds on a disjoint, non-adjacent sibling proceed;
   edits under the borrowed node, on its ancestors, and the adjacent-
   sibling rebuild whose splice writes its link record are refused;
   nested reads coexist; a borrow ends with its extent.

   Runs only on a build that declares (pd-borrow-granularity) = :run.
   On :root — v1's answer — every \"proceeds\" assertion here would fail
   correctly-but-uselessly, so the law reports a declared SKIP naming
   the granularity instead (§14bis.5)."
  (flet ((refused-p (thunk)
           ;; Audit 2026-08-16: this law's six refusals had NO positive
           ;; controls at all, and a bare handler-case accepts any error
           ;; — a wrong arity, a NIL argument or a missing node read as
           ;; "correctly refused". Requiring the spec's own condition
           ;; class closes that; the controls at the end close the rest.
           (let ((c (refusal-condition thunk)))
             (and c (borrow-refusal-p c))))
         (proceeds-p (thunk &optional verify)
           ;; …and the mirror defect: `(not (refused-p …))` was true for
           ;; ANY non-borrow error too, so a broken call read as
           ;; "proceeds". A proceed must be a clean return — AND, where
           ;; VERIFY is given, the edit must actually have HAPPENED.
           ;; Measured against do-nothing stubs 2026-08-16: without
           ;; VERIFY an inert substrate scored 14 of this law's
           ;; assertions, because "did not signal" is exactly what a
           ;; no-op does.
           (let ((c (refusal-condition thunk)))
             (when c (format t "~&      (signalled: ~A)~%" c))
             (and (null c)
                  (or (null verify)
                      (handler-case (and (funcall verify) t)
                        (error (e) (format t "~&      (verify errored: ~A)~%" e) nil))))))
         ;; Review 2026-08-16: c needs a child — the nested-borrow
         ;; assertion below borrows (1 0), which was NIL in the
         ;; original `<c/>` document and would have "refused" for the
         ;; wrong reason.
         (fresh () (funcall (api "PD-FROM-SCAFFOLD")
                            (nav:scaffold-parse "<r><a><b/></a><c><c1/></c><d><e/></d><f/></r>"))))
    ;; borrow c (path 1); a=0 previous sibling, d=2 next, f=3 non-adjacent
    (let ((root (fresh)))
      (with-borrow (nav-locate root '(1))
        (lambda ()
          (ok (proceeds-p (lambda () (funcall (api "PD-APPEND-CHILD") (nav-locate root '(3)) (fragment-nodes "<f><x/></f>")))
                          (lambda () (equal '("x") (mapcar #'nav:local-name
                                                          (nav-element-children (nav-locate root '(3)))))))
              "edit on non-adjacent sibling f proceeds under a borrow of c — and lands")
          (ok (proceeds-p (lambda () (funcall (api "PD-SET-ATTRIBUTE") (nav-locate root '(2 0)) nil "k" "" "v"))
                          (lambda () (equal "v" (xp "string(//e/@k)" root))))
              "edit deep under sibling d proceeds — and lands")
          ;; Review 2026-08-16: only REBUILD's splice is directional
          ;; (§4.6.1); an ordinary edit on the adjacent next sibling
          ;; writes inside d and proceeds.
          (ok (proceeds-p (lambda () (funcall (api "PD-APPEND-CHILD") (nav-locate root '(2)) (fragment-nodes "<f><y/></f>")))
                          (lambda () (equal '("e" "y") (mapcar #'nav:local-name
                                                               (nav-element-children (nav-locate root '(2)))))))
              "append-child on the ADJACENT next sibling d proceeds (its writes are inside d) — and lands")
          (ok (proceeds-p (lambda () (funcall (api "PD-REBUILD") (nav-locate root '(3))))
                          (lambda () (and (equal '("x") (mapcar #'nav:local-name
                                                                (nav-element-children (nav-locate root '(3)))))
                                          (equal "f" (nav:local-name (nav-locate root '(3)))))))
              "rebuild of non-adjacent sibling f proceeds — and f still reads as itself")
          (ok (refused-p (lambda () (funcall (api "PD-APPEND-CHILD") (nav-locate root '(1)) (fragment-nodes "<f><x/></f>"))))
              "edit under the borrowed node c is refused")
          (ok (refused-p (lambda () (funcall (api "PD-DELETE-NODE") (nav-locate root '(1)))))
              "deleting the borrowed node (a write to its parent's child list) is refused")
          (ok (refused-p (lambda () (funcall (api "PD-APPEND-CHILD") (nav-locate root '()) (fragment-nodes "<f><x/></f>"))))
              "edit on the ancestor r (cover contains c) is refused")
          ;; Review 2026-08-16: the spec's write-set table gives
          ;; replace-children the edit borrow subtree(P) — the PARENT —
          ;; so inserting a sibling of c anywhere under r is refused
          ;; while c is borrowed, adjacency or not. Pinned so the
          ;; consequence is visible; a finer write set would relax it.
          (ok (refused-p (lambda () (funcall (api "PD-INSERT-AFTER") (nav-locate root '(3)) (fragment-nodes "<f><x/></f>"))))
              "inserting a new sibling under r (after non-adjacent f) is refused — the edit borrows subtree(r)")
          (ok (refused-p (lambda () (funcall (api "PD-REBUILD") (nav-locate root '(2)))))
              "rebuild of the NEXT sibling d is refused — its splice writes c's next-link")
          (ok (proceeds-p (lambda () (funcall (api "PD-REBUILD") (nav-locate root '(0))))
                          (lambda () (and (equal "a" (nav:local-name (nav-locate root '(0))))
                                          (equal '("b") (mapcar #'nav:local-name
                                                                (nav-element-children (nav-locate root '(0))))))))
              "rebuild of the PREVIOUS sibling a proceeds — its splice writes r's first-child, not c — and a survives it")
          (ok (proceeds-p (lambda () (with-borrow (nav-locate root '(1 0)) (lambda () t))))
              "a nested read borrow under c coexists")
          (ok (proceeds-p (lambda () (with-borrow (nav-locate root '()) (lambda () t))))
              "a read borrow of the root coexists with a read borrow of c")
          ;; A read borrow is SHARED: reading inside it proceeds, under
          ;; the borrowed node and outside it alike.
          (ok (proceeds-p (lambda () (nav:string-value (nav-locate root '(1)))))
              "reading the borrowed subtree proceeds — a read borrow is shared")))
      (ok (proceeds-p (lambda () (funcall (api "PD-APPEND-CHILD") (nav-locate root '(1)) (fragment-nodes "<f><y/></f>")))
                      (lambda () (equal '("c1" "y") (mapcar #'nav:local-name
                                                            (nav-element-children (nav-locate root '(1)))))))
          "the borrow ended with its extent: the same edit under c now proceeds — and lands"))
    ;; --- positive controls, one per refusal above -------------------
    ;; Every op the borrow refused must be a WORKING call on the same
    ;; shape with no borrow live. Without these, a `pd-rebuild` of the
    ;; wrong arity or a `pd-insert-after` that does not exist would
    ;; satisfy the refusals and the law would be green on a substrate
    ;; that cannot edit at all.
    (flet ((control (label edit verify)
             ;; Each control both PROCEEDS and LANDS: an inert stub
             ;; returns normally and would otherwise score every one of
             ;; these (measured 2026-08-16).
             (let ((root (fresh)))
               (ok (proceeds-p (lambda () (funcall edit root))
                               (lambda () (funcall verify root)))
                   "control (no borrow live): ~A" label))))
      ;; fresh = <r><a><b/></a><c><c1/></c><d><e/></d><f/></r>
      (flet ((names (node) (mapcar #'nav:local-name (nav-element-children node))))
        (control "append-child under c"
                 (lambda (root) (funcall (api "PD-APPEND-CHILD") (nav-locate root '(1)) (fragment-nodes "<f><x/></f>")))
                 (lambda (root) (equal '("c1" "x") (names (nav-locate root '(1))))))
        (control "delete c"
                 (lambda (root) (funcall (api "PD-DELETE-NODE") (nav-locate root '(1))))
                 (lambda (root) (equal '("a" "d" "f") (names (nav-locate root '())))))
        (control "append-child under r"
                 (lambda (root) (funcall (api "PD-APPEND-CHILD") (nav-locate root '()) (fragment-nodes "<f><x/></f>")))
                 (lambda (root) (equal '("a" "c" "d" "f" "x") (names (nav-locate root '())))))
        (control "insert-after f"
                 (lambda (root) (funcall (api "PD-INSERT-AFTER") (nav-locate root '(3)) (fragment-nodes "<f><x/></f>")))
                 (lambda (root) (equal '("a" "c" "d" "f" "x") (names (nav-locate root '())))))
        (control "rebuild d"
                 (lambda (root) (funcall (api "PD-REBUILD") (nav-locate root '(2))))
                 (lambda (root) (and (equal '("a" "c" "d" "f") (names (nav-locate root '())))
                                     (equal '("e") (names (nav-locate root '(2)))))))))
    ;; the root case is unchanged: *document-order-index* bound = root read borrow
    (let ((root (fresh)))
      (ok (refused-p (lambda () (let ((nav:*document-order-index* (make-hash-table :test 'eq)))
                                  (funcall (api "PD-APPEND-CHILD")
                                           (nav-locate root '(3)) (fragment-nodes "<f><x/></f>")))))
          "binding *document-order-index* still refuses every edit (root borrow)"))))

(deflaw regional-rebuild
    ;; Audit 2026-08-16: PD-DELETE-NODE was declared and never called —
    ;; dropped. PD-EDITED-P added: the two-flags block below is the one
    ;; place a rebuild makes them disagree.
    (:requires ("PD-FROM-SCAFFOLD" "PD-REBUILD" "PD-RUN-DIRTY-P" "PD-APPEND-CHILD"
                "PD-EDITED-P"))
  "Fractal collection: rebuilding ONE dirty run makes THAT run clean
   and leaves its siblings untouched and its ancestors dirty; reads are
   unchanged; the returned map is exact — a FUNCTION, total on the
   rebuilt run's LOGICAL subtree (§4.7's correction: nursery
   descendants included, though their indices lie outside the physical
   interval) and NIL outside it; handles into the old block are stale
   unless forwarding was asked for, in which case they are EQ."
  (let* ((xml (document-xml "deep"))
         (script '((:append-child (0 0 0 0) "<f><n/></f>")   ; edit deep under a
                   (:append-child (2) "<f><h/></f>")))        ; and under f
         (expected (oracle-apply xml script))
         (root (substrate-apply xml script))
         (a (nav-locate root '(0))) (b (nav-locate root '(0 0)))
         (c (nav-locate root '(0 0 0)))
         (d (nav-locate root '(0 0 0 0)))
         (n (nav-locate root '(0 0 0 0 0)))    ; the NURSERY child of d
         (b-old-index (nav::pn-index b))
         (c-old-index (nav::pn-index c))
         (d-old-index (nav::pn-index d))
         (n-old-index (nav::pn-index n))
         (e (nav-locate root '(1)))
         (e-old-index (nav::pn-index e))
         (f (nav-locate root '(2))))
    (ok (equal "n" (nav:local-name n)) "the nursery child n is where the script put it")
    (ok (>= n-old-index (nav::pn-index f))
        "…and its index is past the base records — it is genuinely in the nursery (~D vs f at ~D)"
        n-old-index (nav::pn-index f))
    (ok (funcall (api "PD-RUN-DIRTY-P") b) "b dirty before rebuild")
    (ok (funcall (api "PD-RUN-DIRTY-P") f) "f dirty before rebuild")
    ;; rebuild b WITHOUT forwarding
    (multiple-value-bind (b2 map) (funcall (api "PD-REBUILD") b)
      (ok (and b2 (not (eq b2 b))) "unforwarded rebuild returns a NEW handle")
      (ok (not (funcall (api "PD-RUN-DIRTY-P") b2)) "rebuilt run b' is clean")
      (ok (funcall (api "PD-RUN-DIRTY-P") a) "ancestor a still dirty (its child list changed)")
      (ok (funcall (api "PD-RUN-DIRTY-P") f) "sibling subtree f untouched (still dirty for its own reason)")
      (ok (not (funcall (api "PD-RUN-DIRTY-P") e)) "clean sibling e untouched")
      (ok (eq e (nav-locate root '(1))) "…and its handle was not disturbed by a rebuild elsewhere")
      (ok (eq b2 (nav-locate root '(0 0))) "b' spliced in where b was")
      (ok (null (same-tree-p root expected)) "reads unchanged after regional rebuild: ~A" (same-tree-p root expected))
      ;; §4.3 / §6.8 again, from the other side: a run can be CLEAN
      ;; while the document is EDITED. The two flags answer different
      ;; questions and an implementation must not alias them.
      (ok (and (not (funcall (api "PD-RUN-DIRTY-P") b2))
               (funcall (api "PD-EDITED-P") root))
          "the rebuilt run is clean while the DOCUMENT is still edited — the two flags disagree, by design")
      (ok (stale-node-p (refusal-condition (lambda () (nav:local-name d))))
          "an unforwarded handle into the old block signals `stale-node`, never silently reads garbage (§14bis.7)")
      (ok (eql -1 (nav::pn-index d)) "…and carries §4.7's -1 marking (got ~D)" (nav::pn-index d))
      (ok (stale-node-p (refusal-condition (lambda () (nav:local-name n))))
          "…and so does a handle onto a NURSERY record of that logical subtree")
      ;; --- the map -------------------------------------------------
      (ok (functionp map) "the second value is a FUNCTION old-index -> new-index | NIL (got ~S)" map)
      (when (functionp map)
        (flet ((maps-to (old expected-name)
                 (let ((new (funcall map old)))
                   (ok (and (integerp new)
                            (equal expected-name
                                   (nav:local-name (nav::piece-node-at (nav::pn-document root) new))))
                       "map(~D) is the record that is now ~A (got ~S)" old expected-name new))))
          (maps-to b-old-index "b")
          (maps-to c-old-index "c")
          (maps-to d-old-index "d")
          ;; §4.7's CORRECTION made checkable: the map's domain is the
          ;; LOGICAL subtree. A physical-interval implementation drops
          ;; n — whose index is past the base count — and with it the
          ;; card entry that keeps pd-edited-p wrongly true forever.
          (maps-to n-old-index "n"))
        (ok (null (funcall map e-old-index))
            "…and NIL for a record OUTSIDE the rebuilt subtree (e), so the map is not a blanket shift")))
    ;; rebuild f WITH forwarding
    (let ((g (nav-locate root '(2 0))))
      (multiple-value-bind (f2 map) (funcall (api "PD-REBUILD") f :forward t)
        (ok (eq f2 f) "forwarded rebuild keeps the run's handle EQ")
        (ok (eq g (nav-locate root '(2 0))) "…and its descendants' handles EQ")
        (ok (equal "g" (nav:local-name g)) "…answering as before")
        (ok (functionp map) "…and a forwarded rebuild returns the map as well (§4.7 returns it either way)")
        (ok (not (funcall (api "PD-RUN-DIRTY-P") f)) "f clean after rebuild")
        (ok (funcall (api "PD-RUN-DIRTY-P") (nav-locate root '()))
            "…while r, whose child list the splice changed, is dirty")
        (ok (null (same-tree-p root expected)) "reads unchanged after forwarded rebuild")))
    ;; root rebuild: everything clean
    (funcall (api "PD-REBUILD") root :forward t)
    (ok (notany (api "PD-RUN-DIRTY-P") (xp "//*" root)) "root rebuild leaves no run dirty")
    (ok (not (funcall (api "PD-EDITED-P") root)) "…and the document is no longer edited")
    (ok (null (same-tree-p root expected)) "reads unchanged after root rebuild")))

(defun pass-through-attribute (attribute)
  "attribute-fn's identity answer: (prefix local uri value)."
  (list (nav::piece-copy-prefix attribute)
        (nav:local-name attribute)
        (nav:namespace-uri attribute)
        (nav:string-value attribute)))

(defun static-pass-element (result)
  "apply-static-exclusions returns the DOCUMENT copy even for an
   element argument (§8.1 review note); pb-filtered-blit's result is a
   piece-builder-root, also a document. Compare element to element."
  (if (eq (nav:node-type result) :document) (nav:document-element result) result))

(deflaw filtered-blit-matches-static-pass
    (:requires ("PB-FILTERED-BLIT"))
  "The first consumer: a filtered blit that keeps every element except
   use-when=false ones and rewrites shadow attributes reads identically
   to apply-static-exclusions' answer today, and its result is a
   record-family document (no STP, no backend switch).

   Two things the law did not hold it to and §8.1 depends on: the hooks
   are never called BELOW an omitted element (the pass never evaluates
   a pruned subtree, and a `use-when` inside one must not be
   evaluated); and §5's corrected attribute contract — a REWRITTEN name
   beats a pass-through of the same (uri, local) on the same element IN
   EITHER ORDER. attribute-fn runs in SOURCE order over
   pb-add-attribute, whose rule is last-wins, so the order where the
   shadow comes FIRST is the one a naive filtered blit gets wrong: it
   answers 1 where the pass answers 7."
  (let* ((sheet "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'><xsl:param name='p' static='yes' select='true()'/><xsl:template name='keep' use-when='$p'/><xsl:template name='drop' use-when='not($p)'><xsl:sequence select='1'/></xsl:template><xsl:template name='shadow' _priority='{if ($p) then 7 else 1}'/></xsl:stylesheet>")
         (root (nav:parse-xml sheet))
         (expected (xslt::apply-static-exclusions (nav:document-element root)))
         (pb (nav:make-piece-builder))
         (kept-seen '())
         (attrs-seen '()))
    (funcall (api "PB-FILTERED-BLIT") pb (nav:document-element root)
             :keep-p (lambda (element)
                       (push (nav:local-name element) kept-seen)
                       (not (equal "drop" (xp "string(@name)" element))))
             :attribute-fn (lambda (element attribute)
                             (push (cons (nav:local-name element)
                                         (nav:local-name attribute))
                                   attrs-seen)
                             (if (equal "_priority" (nav:local-name attribute))
                                 (list nil "priority" "" "7")
                                 (pass-through-attribute attribute))))
    (let ((actual (nav:piece-builder-root pb)))
      (ok (nav::piece-node-p actual) "filtered blit yields a piece-node")
      (ok (eq :document (nav:node-type actual))
          "…a DOCUMENT node, the shape the compiler rebinds root-node to (§8.1)")
      (ok (null (sdiff:compare-trees (nav:document-element actual)
                                     (static-pass-element expected) ""))
          "filtered blit reads identically to apply-static-exclusions: ~A"
          (sdiff:compare-trees (nav:document-element actual)
                               (static-pass-element expected) ""))
      ;; §8.1: "Descendants of an omitted element are never evaluated in
      ;; either." A NIL keep-p omits the whole RUN, hooks included.
      (ok (member "template" kept-seen :test #'equal)
          "keep-p was called on the templates (got ~S)" kept-seen)
      (ok (not (member "sequence" kept-seen :test #'equal))
          "keep-p is NOT called below an omitted element — the run is skipped whole (saw ~S)"
          kept-seen)
      (ok (not (find "sequence" attrs-seen :key #'car :test #'equal))
          "…nor is attribute-fn (saw ~S)" attrs-seen)
      (ok (find "_priority" attrs-seen :key #'cdr :test #'equal)
          "attribute-fn IS called per attribute of every kept element (saw ~S)" attrs-seen))
    ;; --- §5's corrected attribute contract, BOTH orders -------------
    (dolist (order '(("shadow first" "_priority='{if ($p) then 7 else 1}' priority='1'")
                     ("explicit first" "priority='1' _priority='{if ($p) then 7 else 1}'")))
      (destructuring-bind (label attributes) order
        (let* ((sheet (format nil "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'><xsl:param name='p' static='yes' select='true()'/><xsl:template name='t' ~A/></xsl:stylesheet>"
                              attributes))
               (source (nav:parse-xml sheet))
               (pinned (xslt::apply-static-exclusions (nav:document-element source)))
               (pb (nav:make-piece-builder)))
          (funcall (api "PB-FILTERED-BLIT") pb (nav:document-element (nav:parse-xml sheet))
                   :keep-p (constantly t)
                   :attribute-fn (lambda (element attribute)
                                   (declare (ignore element))
                                   (if (equal "_priority" (nav:local-name attribute))
                                       (list nil "priority" "" "7")
                                       (pass-through-attribute attribute))))
          (let ((blitted (nav:piece-builder-root pb)))
            (ok (equal "7" (xp "string(//*[local-name()='template']/@priority)" blitted))
                "~A: the REWRITTEN priority wins over the pass-through of the same name (got ~S)"
                label (xp "string(//*[local-name()='template']/@priority)" blitted))
            (ok (equal "" (xp "string(//*[local-name()='template']/@_priority)" blitted))
                "~A: …and the shadow attribute itself is gone" label)
            (ok (eql 1 (round (xp "count(//*[local-name()='template']/@priority)" blitted)))
                "~A: …exactly one priority attribute survives (got ~S)" label
                (xp "count(//*[local-name()='template']/@priority)" blitted))
            (ok (null (sdiff:compare-trees (nav:document-element blitted)
                                           (static-pass-element pinned) ""))
                "~A: …and the whole result matches the pinned pass: ~A" label
                (sdiff:compare-trees (nav:document-element blitted)
                                     (static-pass-element pinned) ""))))))))

(deflaw overlay-and-filtered-blit-agree
    (:requires ("PB-FILTERED-BLIT" "PD-FROM-SCAFFOLD" "PD-DELETE-NODE"
                "PD-SET-ATTRIBUTE" "PD-REMOVE-ATTRIBUTE" "PD-REBUILD"))
  "The two paths on the same edit: filtered-blit(doc, keep, rewrite)
   ≡ rebuild(overlay(blit(doc), the edits keep/rewrite imply)). This
   is the complementarity law made concrete for the first consumer."
  (let* ((xml "<r><a k='1'><b/></a><drop><c/></drop><d _p='x'/></r>")
         (source (nav:scaffold-parse xml))
         (pb (nav:make-piece-builder)))
    (funcall (api "PB-FILTERED-BLIT") pb (nav:document-element source)
             :keep-p (lambda (e) (not (equal "drop" (nav:local-name e))))
             :attribute-fn (lambda (e a) (declare (ignore e))
                             (if (equal "_p" (nav:local-name a))
                                 (list nil "p" "" "X")
                                 (list nil (nav:local-name a) "" (nav:string-value a)))))
    (let ((bulk (nav:piece-builder-root pb))
          (overlay (funcall (api "PD-FROM-SCAFFOLD") (nav:scaffold-parse xml))))
      (funcall (api "PD-DELETE-NODE") (nav-locate overlay '(1)))
      (let ((d (nav-locate overlay '(1))))
        (funcall (api "PD-SET-ATTRIBUTE") d nil "p" "" "X")
        (funcall (api "PD-REMOVE-ATTRIBUTE") d (find "_p" (nav:attributes d) :key #'nav:local-name :test #'equal)))
      (ok (null (same-tree-p bulk overlay)) "bulk ≡ overlay before rebuild: ~A" (same-tree-p bulk overlay))
      (funcall (api "PD-REBUILD") overlay :forward t)
      (ok (null (same-tree-p bulk overlay)) "bulk ≡ overlay after rebuild: ~A" (same-tree-p bulk overlay))))
  ;; --- the filtered blit's own mechanics, against the same overlay --
  ;; A document with everything a kept run can contain — comments, a
  ;; PI, CDATA, mixed text, namespaces at two levels — plus an
  ;; attribute-fn that DROPS one attribute (§5: "or NIL to drop"), the
  ;; case the static pass never produces and nothing else tests.
  (let* ((xml "<r xmlns:p='urn:p'><!--c--><?pi d?><a p:k='1' drop-me='x'>t1<b xmlns='urn:d'><![CDATA[y<z]]></b>t2</a><gone><deep/></gone><c/></r>")
         (source (nav:scaffold-parse xml))
         (pb (nav:make-piece-builder)))
    (funcall (api "PB-FILTERED-BLIT") pb (nav:document-element source)
             :keep-p (lambda (e) (not (equal "gone" (nav:local-name e))))
             :attribute-fn (lambda (e a) (declare (ignore e))
                             (unless (equal "drop-me" (nav:local-name a))
                               (pass-through-attribute a))))
    (let ((bulk (nav:piece-builder-root pb))
          (overlay (funcall (api "PD-FROM-SCAFFOLD") (nav:scaffold-parse xml))))
      ;; the same two edits through the overlay API
      (funcall (api "PD-DELETE-NODE") (nav-locate overlay '(1)))
      (let ((a (nav-locate overlay '(0))))
        (funcall (api "PD-REMOVE-ATTRIBUTE") a
                 (find "drop-me" (nav:attributes a) :key #'nav:local-name :test #'equal)))
      (ok (null (same-tree-p bulk overlay))
          "filtered blit ≡ overlay on a document with comments, a PI, CDATA, mixed text and namespaces: ~A"
          (same-tree-p bulk overlay))
      ;; compare-trees coalesces text and compares attributes as sets;
      ;; the two counts are what see a lost seam or a stray attribute.
      (ok (= (xp "count(//text())" bulk) (xp "count(//text())" overlay))
          "…text nodes agree (~S vs ~S)" (xp "count(//text())" bulk) (xp "count(//text())" overlay))
      (ok (= (xp "count(//@*)" bulk) (xp "count(//@*)" overlay))
          "…attributes agree (~S vs ~S)" (xp "count(//@*)" bulk) (xp "count(//@*)" overlay))
      (ok (eql 0 (round (xp "count(//@drop-me)" bulk)))
          "attribute-fn returning NIL DROPS the attribute (§5)")
      (ok (eql 0 (round (xp "count(//gone)" bulk)))
          "keep-p returning NIL omits the whole run")
      (ok (eql 0 (round (xp "count(//deep)" bulk)))
          "…including its descendants")
      (ok (eql 1 (round (xp "count(//comment())" bulk)))
          "text/comment/PI records inside kept runs are blitted unchanged — the comment survives")
      (ok (eql 1 (round (xp "count(//processing-instruction())" bulk)))
          "…and the PI")
      (ok (null (namespace-carriage-defects bulk))
          "…and every prefix in the blitted result resolves to its own URI: ~S"
          (namespace-carriage-defects bulk))
      ;; §8.1: "the filtered variant is pb-blit per kept run" — a blit
      ;; references the source's buffers. A walk-copy that materialises
      ;; every string would pass every assertion above and lose the
      ;; whole point of the consumer.
      (ok (member (nav::sd-source (nav::sn-document (nav:document-element source)))
                  (coerce (nav::pd-buffers (nav::pn-document bulk)) 'list)
                  :test #'eq)
          "the filtered blit ADOPTS the source's buffers rather than copying content (§8.1: pb-blit per kept run)"))))

;;; ------------------------------------------------------------------
;;; The runner

(defun run-law (law)
  "Returns (values pass fail skipped-p)."
  (destructuring-bind (name requires doc thunk skip-when) law
    (declare (ignore doc))
    (let ((missing (missing-api requires)))
      (cond
        (missing
         (format t "~&  ~36@< ~(~A~)~>  SKIP — awaiting ~{~A~^, ~}~%" name missing)
         (values 0 0 t))
        ((let ((reason (handler-case (funcall skip-when)
                         (error (c) (format nil "skip-when errored: ~A" c)))))
           (when reason
             (format t "~&  ~36@< ~(~A~)~>  SKIP — ~A~%" name reason)
             t))
         (values 0 0 t))
        (t
         (let ((*pass* 0) (*fail* 0))
           (handler-case (funcall thunk)
             (error (c)
               (incf *fail*)
               (format t "~&    ERROR in ~(~A~): ~A~%" name c)))
           (format t "~&  ~36@< ~(~A~)~>  pass ~D, fail ~D~%" name *pass* *fail*)
           (values *pass* *fail* nil)))))))

(defun check (&key verbose)
  "Run every law. Returns (values pass fail skip) — the gate's shape;
   SKIP is the number of laws awaiting the substrate."
  (let ((*verbose* verbose) (pass 0) (fail 0) (skip 0))
    (format t "~&~%  ---- mutation-differential (docs/scaffold-mutation-spec.md) ----~%")
    (dolist (law *laws*)
      (multiple-value-bind (p f s) (run-law law)
        (incf pass p) (incf fail f) (when s (incf skip))))
    (format t "~&mutation-differential: ~D pass, ~D fail, ~D laws awaiting the substrate~%"
            pass fail skip)
    (values pass fail skip)))
