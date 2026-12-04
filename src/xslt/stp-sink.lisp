;;;; stp-sink.lisp — the cxml-stp result-builder, as an OPTIONAL sink.
;;;;
;;;; This is the sink XSLT built result trees into from the beginning:
;;;; an stp:document seeded with a `_xsl-result` wrapper element, nodes
;;;; inserted under a moving `current`, text runs buffered and written
;;;; through once. It was the default until 2026-08-18, when
;;;; MAKE-BUILDER became a piece builder; from then until 2026-08-19 it
;;;; sat in builder.lisp with zero callers on the transform path,
;;;; reachable only through MAKE-STP-BUILDER for a differential.
;;;;
;;;; Now it lives here, in the cl-xml-vocabularies/xslt-stp system,
;;;; which depends on /xslt and on dom-stp and is loaded by nothing in
;;;; the default graph. That is the shape "loadable but not
;;;; automatically included" (David, 2026-08-18) takes for a SINK: the
;;;; nine %sink-* methods on RESULT-BUILDER are the whole of what it
;;;; owes the protocol, and a caller who wants an STP result tree loads
;;;; this and binds NAV:*SINK* to (MAKE-STP-BUILDER).
;;;;
;;;; What is deliberately NOT here: BUILDER-FINISH's materialise-to-STP
;;;; branch and SERIALIZE-RESULT's fallback. Those are the OTHER
;;;; dependency on STP — the serialiser's proxy chain consumes an
;;;; stp:document, so a piece result is materialised to one whenever
;;;; the output spec is out of PIECE-TO-XML-OCTETS' reach — and they
;;;; are the serialiser's business (fxml, a separate job), not this
;;;; sink's. Moving this file does not, by itself, take dom-stp out of
;;;; /xslt's closure; the dependency-guard says so and the narrative
;;;; (stp-removal-2026-08) records why.

(in-package #:cl-xml-vocabularies/xslt)

(defstruct result-builder
  "Shared state for building a single XSLT result tree.

   DOCUMENT is the stp:document. CURRENT is the element currently
   being populated (parent for APPEND-*). STACK preserves the
   WITH-ELEMENT nesting so pop-element can return to the prior parent.
   PLACEHOLDER-P is T until the first real element replaces STP's
   mandatory initial document element.

   PENDING-* is a text RUN being accumulated — see APPEND-TEXT. The
   node is already in the tree; its stp:data is stale until
   FLUSH-PENDING-TEXT writes the buffer into it, which is why every
   path that inserts, pops or reads flushes first."
  document
  current
  (stack nil :type list)
  (placeholder-p t :type boolean)
  (pending-node nil)
  (pending-buffer nil)
  (last-inserted nil))

(defvar *text-run-writes* 0
  "How many times a text run has been written through to stp:data.

   The countable form of the property APPEND-TEXT exists for: n
   appends into one parent must cost ONE write, not n. A drift guard
   asserts on this; see tools/result-text-guard.lisp.")

(defun flush-pending-text (builder)
  "Write an accumulated text run into its node. Idempotent."
  (when (result-builder-p builder)
    (let ((node (result-builder-pending-node builder))
          (buffer (result-builder-pending-buffer builder)))
      (setf (result-builder-pending-node builder) nil
            (result-builder-pending-buffer builder) nil)
      (when (and node buffer (> (fill-pointer buffer) (length (stp:data node))))
        (incf *text-run-writes*)
        ;; ONE validation and ONE copy for the whole run — the cost
        ;; this whole arrangement exists to pay once instead of per
        ;; append.
        (setf (stp:data node) (coerce buffer 'simple-string))))))

(defun make-stp-builder ()
  "The pre-2026-08-18 STP-backed result builder.

   Kept because the two sinks disagreeing is a REAL failure mode with
   a measured precedent — the attribute re-set ordering divergence
   that parked the piece pipeline on 2026-08-14 (see APPEND-ATTRIBUTE)
   — and a differential needs both sides to be constructible. Not
   called by the transform path."
  (let* ((root (stp:make-element "_xsl-result"))
         (doc (stp:make-document root)))
    (make-result-builder :document doc :current root
                         :stack '() :placeholder-p nil)))

;; The STP sink's door, declared in builder.lisp (which loads before this
;; optional system and so cannot name it), filled here (internal record plan-0747, decision
;; 1276): `:result-sink :tree' builds with MAKE-STP-BUILDER, and
;; xsl:result-document asks STP-RESULT-BUILDER-P of the principal's builder.
(setf *stp-builder-maker* 'make-stp-builder)

(defmethod stp-result-builder-p ((builder result-builder))
  "The STP result builder is one (STP-RESULT-BUILDER-P, builder.lisp)."
  t)

(defmethod nav:%sink-start-element ((builder result-builder) namespace-uri local-name prefix)
  (let ((elt (if (and namespace-uri (not (string= namespace-uri "")))
                 (stp:make-element (make-qualified-name prefix local-name)
                                    namespace-uri)
                 (stp:make-element local-name))))
    (insert-into-current builder elt)
    (push (result-builder-current builder) (result-builder-stack builder))
    (setf (result-builder-current builder) elt)
    elt))

(defmethod nav:%sink-end-element ((builder result-builder))
  (flush-pending-text builder)
  (let ((parent (pop (result-builder-stack builder))))
    (setf (result-builder-last-inserted builder) (result-builder-current builder))
    (setf (result-builder-current builder) parent)))

(defmethod nav:%sink-text ((builder result-builder) text)
  (let ((current (result-builder-current builder)))
          ;; Continue the open run, if it is still this element's.
          (unless (and (result-builder-pending-node builder)
                       (eq (stp:parent (result-builder-pending-node builder)) current))
            (flush-pending-text builder)
            (let ((last (let ((previous (result-builder-last-inserted builder)))
                          ;; O(1): the builder remembers what it put
                          ;; here last. The old code asked
                          ;; `(car (last (stp:list-children current)))`,
                          ;; which is O(children) on every append.
                          (and (typep previous 'stp:text)
                               (eq (stp:parent previous) current)
                               previous))))
              (if last
                  ;; Adopt the trailing text node: one copy of what is
                  ;; already there, then the run is buffered like any
                  ;; other.
                  (setf (result-builder-pending-node builder) last
                        (result-builder-pending-buffer builder)
                        (make-array (length (stp:data last))
                                    :element-type 'character
                                    :adjustable t :fill-pointer t
                                    :initial-contents (stp:data last)))
                  (let ((node (stp:make-text text)))
                    (insert-into-current builder node)
                    (setf (result-builder-pending-node builder) node
                          (result-builder-pending-buffer builder)
                          (make-array (length text)
                                      :element-type 'character
                                      :adjustable t :fill-pointer t
                                      :initial-contents text))
                    (note-text-span node 0 (length text))
                    (return-from nav:%sink-text))))))
        ;; Extend the open run.
        (let* ((buffer (result-builder-pending-buffer builder))
               (start (fill-pointer buffer)))
          (loop for character across text do (vector-push-extend character buffer))
          (note-text-span (result-builder-pending-node builder)
                          start (fill-pointer buffer))))

(defmethod nav:%sink-attribute ((builder result-builder) namespace-uri local-name prefix value)
  (let ((current (result-builder-current builder)))
    (unless (typep current 'stp:element)
      (xslt-error
        "cannot add attribute ~A: current node is ~S, not an element"
        local-name current))
    (let ((attr (if (and namespace-uri (not (string= namespace-uri "")))
                    (stp:make-attribute value
                                         (make-qualified-name prefix local-name)
                                         namespace-uri)
                    (stp:make-attribute value local-name))))
      (add-or-replace-attribute current (note-provenance attr)))))

(defun add-or-replace-attribute (element attribute)
  "Add ATTRIBUTE, or replace an existing one of the same (uri, local)
   IN PLACE — keeping its position among the element's attributes.

   STP's own ADD-ATTRIBUTE removes the old one and appends the new, so
   re-setting an attribute MOVES IT TO THE END: set `a`, set `b`,
   re-set `a`, and STP serialises `b a`. The piece builder's
   PB-ADD-ATTRIBUTE replaces in place and serialises `a b`. Both are
   valid XML — the Infoset says attribute order is insignificant — but
   the two paths then disagree BYTE-WISE, which is one named cause of
   the divergence that parked the piece pipeline (2026-08-14), and
   PB-ADD-ATTRIBUTE's docstring claims a parity with STP that did not
   exist.

   Rather than teach the piece builder to copy an artifact of
   `remove + append`, the artifact goes: we call this instead, and
   both paths keep position. STP exposes everything needed —
   FIND-ATTRIBUTE-NAMED, (SETF VALUE), and RENAME-ATTRIBUTE for the
   case where the same expanded name arrives under a different prefix,
   which is the one thing (SETF LOCAL-NAME) cannot do alone.

   Only the sites that can actually collide use this. Copying
   attributes onto a FRESH element cannot, because a source element
   may not carry duplicates, and those loops are hot enough that the
   extra scan is not worth paying."
  (let ((existing (stp:find-attribute-named element
                                            (stp:local-name attribute)
                                            (stp:namespace-uri attribute))))
    (cond
      ((null existing) (stp:add-attribute element attribute) attribute)
      (t
       (unless (equal (stp:namespace-prefix existing)
                      (stp:namespace-prefix attribute))
         (stp:rename-attribute existing
                               (stp:namespace-prefix attribute)
                               (stp:namespace-uri attribute)))
       (setf (stp:value existing) (stp:value attribute))
       existing))))

(defmethod nav:%sink-namespaces ((builder result-builder) bindings &key skip-prefix)
  ;; Through APPEND-NAMESPACE, not SINK-NAMESPACE, so the XTDE0430
  ;; translation below applies per binding.
  (let ((own (or skip-prefix "")))
    (dolist (binding bindings t)
      (unless (or (equal (car binding) own) (nav:undeclaration-no-node-p binding))
        (append-namespace builder (car binding) (cdr binding))))))

(defmethod nav:%sink-namespace ((builder result-builder) prefix uri)
  (let ((current (result-builder-current builder)))
    (unless (typep current 'stp:element)
      (xslt-error
        "xsl:namespace: no current element to receive the declaration"))
    ;; STP enforces the same rule XSLT does — a namespace node that
    ;; contradicts one already on the element — but it reports it in
    ;; its own words, and a raw library message reaching a stylesheet
    ;; author is an engine bug wearing the wrong name. XTDE0430 is
    ;; that rule (XSLT 3.0 §11.7).
    (handler-case
        (progn (stp:add-extra-namespace current (or prefix "") (or uri "")) t)
      (xslt-error (c) (error c))
      ;; STP's own conflict error becomes the protocol's NIL; the
      ;; producer names it (XTDE0430).
      (error () nil))))

(defmethod nav:%sink-comment ((builder result-builder) text)
  (insert-into-current builder (stp:make-comment text)))

(defmethod nav:%sink-processing-instruction ((builder result-builder) target data)
  (insert-into-current builder
                       (stp:make-processing-instruction target data)))

(defmethod nav:%sink-copy ((builder result-builder) node &key copy-namespaces)
  (declare (ignore copy-namespaces))   ; the STP walker reads *copy-namespaces*
  (cond
    ((eq (nav:node-type node) :attribute)
     (let ((current (result-builder-current builder)))
       (unless (typep current 'stp:element)
         (xslt-error
           "xsl:copy-of: cannot add attribute ~A outside an element"
           (nav:local-name node)))
       (let* ((ns (nav:namespace-uri node))
              (local (nav:local-name node))
              (val (nav:string-value node))
              (prefix (extract-prefix (nav:qualified-name node))))
         (add-or-replace-attribute
           current
           (if (and ns (not (string= ns "")))
               (stp:make-attribute val
                                    (make-qualified-name prefix local) ns)
               (stp:make-attribute val local))))))
    ((eq (nav:node-type node) :document)
     ;; §11.9.2: copying a document node contributes its CHILDREN —
     ;; all of them, text and several elements included, which is what
     ;; a temporary tree (now a piece document, any backend before)
     ;; holds at top level.
     (dolist (child (nav:child-nodes node))
       (let ((c (copy-any-node-to-stp child)))
         (when c (insert-into-current builder c)))))
    (t
     (let ((copy (copy-any-node-to-stp node)))
       (when copy
         (insert-into-current builder copy))))))

(defun insert-into-current (builder node)
  "Append NODE to the current element. The main builder starts with
   a `_xsl-result` wrapper as CURRENT, so top-level insertions — text,
   multiple elements, comments, PIs — all go inside the wrapper
   without hitting STP's document-level constraints.

   The old placeholder-swap path only applied when we legacy-created
   builders directly at document level; new callers always have an
   element as current."
  (note-provenance node)
  ;; Any structural insertion ends an open text run: the run's node is
  ;; already in the tree and must carry its final data before anything
  ;; lands after it.
  (unless (eq node (result-builder-pending-node builder))
    (flush-pending-text builder))
  (setf (result-builder-last-inserted builder) node)
  (let ((current (result-builder-current builder)))
    (cond
      ;; Document-level (legacy RTF-style building): preserve old
      ;; placeholder-p semantics so any remaining make-rtf-builder
      ;; paths keep working.
      ((and (typep current 'stp:document) (typep node 'stp:element)
            (result-builder-placeholder-p builder))
       (let ((placeholder (stp:document-element current)))
         (stp:replace-child current placeholder node))
       (setf (result-builder-placeholder-p builder) nil))
      ((typep current 'stp:document)
       (stp:append-child current node))
      (t (stp:append-child current node)))))

(defun copy-any-node-to-stp (node &optional (inherited nil inherited-p))
  (case (nav:node-type node)
    (:element          (if inherited-p
                           (copy-element-to-stp node inherited)
                           (copy-element-to-stp node)))
    (:text             (stp:make-text (nav:string-value node)))
    (:comment          (stp:make-comment (nav:string-value node)))
    (:processing-instruction
      (stp:make-processing-instruction
        (or (nav:local-name node) "")
        (nav:string-value node)))
    (:attribute
      (stp:make-attribute (nav:string-value node)
                           (or (nav:qualified-name node)
                               (nav:local-name node) "")
                           (or (nav:namespace-uri node) nil)))
    (:document
      ;; Deep-copy of a document isn't meaningful in XSLT copy-of.
      ;; The caller typically copies the document's element tree.
      (let ((de (nav:document-element node)))
        (and de (copy-element-to-stp de))))
    (t nil)))

(defun %stp-default (bindings)
  "Have BINDINGS, an element's in-scope namespaces, a default namespace?"
  (plusp (length (cdr (assoc "" bindings :test #'string=)))))

(defun copy-element-to-stp (elem &optional (inherited nil inherited-p))
  "Deep-copy ELEM. INHERITED is the alist of (prefix . uri) already in
   scope at the copy's insertion point; bindings it already carries are
   not re-declared. Absent (the top of a copy), every in-scope binding
   is declared, because the copied element becomes the root of the
   copied subtree and XSLT copies its namespace NODES — all of them,
   including those its ancestors declared."
  (let* ((ns (nav:namespace-uri elem))
         (local (nav:local-name elem))
         (qname (nav:qualified-name elem))
         (prefix (extract-prefix qname))
         (elt (if (and ns (not (string= ns "")))
                  (stp:make-element (make-qualified-name prefix local) ns)
                  (stp:make-element local))))
    ;; copy-namespaces="no": what its name needs is its own (PB-WALK-COPY)
    (unless *copy-namespaces* (nav:mark-local-namespaces elt :withheld))
    ;; Namespace nodes (copy-namespaces="yes", the default)
    (when *copy-namespaces*
      (let ((in-scope (nav:in-scope-namespace-bindings elem)))
        ;; a default its parent in the copy has and it has not (PB-WALK-COPY)
        (when (and prefix (%stp-default inherited) (not (%stp-default in-scope)))
          (stp:add-extra-namespace elt "" ""))
        (dolist (binding in-scope)
          (unless (or
                   ;; no namespace node
                   (zerop (length (cdr binding)))
                   ;; Already in scope where the copy lands.
                   (and inherited-p
                        (equal (cdr (assoc (car binding) inherited :test #'string=))
                               (cdr binding)))
                   ;; Declared by the element's own name, which STP
                   ;; rejects as an extra-namespace — and which the
                   ;; in-scope walk reads off the name anyway.
                   (equal (car binding) (or prefix "")))
            (stp:add-extra-namespace elt (car binding) (cdr binding))))
        (setf inherited in-scope inherited-p t)))
    ;; Attributes
    (dolist (attr (nav:attributes elem))
      (let ((a-ns (nav:namespace-uri attr))
            (a-local (nav:local-name attr))
            (a-val (nav:string-value attr)))
        (stp:add-attribute
          elt
          (if (and a-ns (not (string= a-ns "")))
              (stp:make-attribute a-val
                                   (make-qualified-name
                                     (extract-prefix (nav:qualified-name attr))
                                     a-local)
                                   a-ns)
              (stp:make-attribute a-val a-local)))))
    ;; Children
    (dolist (child (nav:child-nodes elem))
      (let ((c (if inherited-p
                   (copy-any-node-to-stp child inherited)
                   (copy-any-node-to-stp child))))
        (when c (stp:append-child elt c))))
    elt))

(defun make-stp-element-like (elem)
  (let ((ns (nav:namespace-uri elem))
        (local (nav:local-name elem))
        (prefix (extract-prefix (nav:qualified-name elem))))
    (if (and ns (not (string= ns "")))
        (stp:make-element (make-qualified-name prefix local) ns)
        (stp:make-element local))))

(defmethod nav:%sink-open-element-namespace ((builder result-builder))
  ;; The differential's second sink answers as the piece builder does.
  (let ((current (result-builder-current builder)))
    (if (and (typep current 'stp:element) (result-builder-stack builder))
        (values (or (stp:namespace-uri current) "") t)
        (values nil nil))))

(defmethod nav:%sink-open-element ((builder result-builder))
  ;; the current STP element while one is open
  (and (result-builder-stack builder) (result-builder-current builder)))

;; An in-memory tree: nothing it accepts leaves the process, so it is
;; reversible for validation — discarded whole on a violation — though it
;; has no SINK-CHECKPOINT to roll an xsl:try back with (2026-10-19, step S;
;; NAV:SINK-REVERSIBLE-P says why the two questions differ). Nor does it
;; hold back: there are no bytes to hold.
(defmethod nav:sink-reversible-p ((builder result-builder)) t)

(defmethod sink-mark-non-inheriting ((sink result-builder))
  (let ((current (result-builder-current sink)))
    (when (typep current 'stp:element)
      ;; the element's own namespace nodes only (SINK-MARK-NON-INHERITING)
      (nav:mark-local-namespaces current :withheld))))


;;; ===================================================================
;;; The STP serialiser and finish path — moved here 2026-08-19
;;; ===================================================================
;;;
;;; SERIALIZE-RESULT in builder.lisp serialises a piece document through
;;; PIECE-TO-XML-OCTETS and copies any other navigator tree into one.
;;; The forms below are what it did BEFORE that was always possible:
;;; promote the `_xsl-result` wrapper (FINISH-WRAPPED-DOCUMENT), drive
;;; STP's serialiser through the fxml sax-proxy chain (SERIALIZE-XML,
;;; serializer/), strip void-element slashes for html. They are the STP
;;; sink's serialiser now — reached only through SERIALIZE-NATIVELY when
;;; a caller has loaded xslt-stp and asked for an STP result. Nothing in
;;; the default graph calls them; docs/serialiser-scope.md measured
;;; ZERO uses across every corpus before they moved.

(defun builder-finish (builder)
  "Return the completed stp:document.

   When the top-level result has exactly one element child and no
   significant text at top level, the `_xsl-result` wrapper is
   replaced with that element so serialization produces a single
   rooted XML document. Otherwise the wrapper stays — downstream
   callers that expect a proper document can special-case
   `_xsl-result` via RESULT-IS-FRAGMENT-P."
  (finish-wrapped-document (sink-document-for-finish builder)))

(defgeneric sink-document-for-finish (sink)
  (:documentation "The STP document BUILDER-FINISH promotes — the one
   thing the `:finish :document` contract still needs from any sink.
   The piece builder MATERIALISES here (piece-materialize-stp, defined
   by dom-stp); the STP result-builder flushes and answers its own
   document (stp-sink.lisp). A sink with neither is not a result sink
   and has no business at BUILDER-FINISH.")
  (:method ((sink nav:piece-builder))
    ;; V1 materialises at finish so the WHOLE serialiser pipeline
    ;; (character maps, empty-element policy, doctype) is reused as
    ;; is; a native SAX driver over the records is the recorded v2.
    ;; Pipeline callers who want the records themselves take
    ;; NAV:PIECE-BUILDER-ROOT before finishing, or ask for :finish :raw.
    (nav:piece-materialize-stp (nav:piece-builder-root sink))))

(defun finish-wrapped-document (doc)
  "The wrapper-promotion half of BUILDER-FINISH, shared by both sinks."
  (let* ((wrapper (stp:document-element doc))
         (children (when wrapper (stp:list-children wrapper)))
         (element-children (remove-if-not
                             (lambda (c) (typep c 'cxml-stp:element))
                             children))
         (only-ws (every (lambda (c)
                           (or (not (typep c 'cxml-stp:text))
                               (every (lambda (ch)
                                        (member ch '(#\Space #\Tab
                                                     #\Newline #\Return)))
                                      (cxml-stp:data c))))
                         children)))
    (cond
      ;; Single element child, other top-level nodes are whitespace
      ;; or absent → promote that element to the document root, and
      ;; CARRY THE MISC WITH IT.
      ;;
      ;; Promotion used to discard the wrapper and everything else
      ;; inside it, so an identity transform silently lost every
      ;; top-level processing instruction and comment:
      ;;
      ;;   in     <?keep me?><!--and me--><r><x/></r><?after too?>
      ;;   saxon  <?keep me?><!--and me--><r><x/></r><?after too?>
      ;;   was    <r><x/></r>
      ;;
      ;; ONLY-WS above is why it went unnoticed: its test is
      ;; `(or (not (typep c 'text)) …)`, so a PI or a comment is not a
      ;; text node, passes the OR, and counts as whitespace. The guard
      ;; meant "nothing significant is being dropped" and answered yes
      ;; while significant things were being dropped.
      ;;
      ;; XML 1.0 §2.1 allows Misc either side of the document element,
      ;; so the fix is placement, not exclusion: whatever preceded the
      ;; element goes before it, whatever followed goes after. Found by
      ;; benchmarking against Saxon on a 3 MB WordprocessingML workload — a
      ;; 42-octet canonical difference that turned out to be exactly
      ;; `<?mso-application progid="Word.Document"?>`, which every one
      ;; of those documents carries.
      ((and (= (length element-children) 1) only-ws)
       (let* ((element (car element-children))
              (at (position element children))
              (miscp (lambda (c) (or (typep c 'cxml-stp:processing-instruction)
                                     (typep c 'cxml-stp:comment))))
              (before (remove-if-not miscp (subseq children 0 at)))
              (after (remove-if-not miscp (subseq children (1+ at)))))
         (dolist (m before) (stp:detach m))
         (dolist (m after) (stp:detach m))
         (stp:detach element)
         (stp:replace-child doc wrapper element)
         ;; BEFORE goes in order — each insertion lands immediately
         ;; ahead of the element, so the last one inserted ends up
         ;; nearest it. AFTER must go in REVERSE for the same reason
         ;; mirrored: each lands immediately behind the element, so
         ;; inserting the last one first leaves the original order.
         (dolist (m before) (stp:insert-child-before doc m element))
         (dolist (m (reverse after)) (stp:insert-child-after doc m element)))
       doc)
      ;; Otherwise leave the `_xsl-result` wrapper in place; the
      ;; wrapper IS the document element. Callers that care about
      ;; this can check RESULT-IS-FRAGMENT-P.
      (t doc))))

(defun result-is-fragment-p (doc)
  "T if DOC still carries the synthetic `_xsl-result` wrapper, meaning
   the transform produced a fragment (text-only, multi-element, or
   mixed content) rather than a single-rooted XML document."
  (let ((e (stp:document-element doc)))
    (and e (equal (stp:local-name e) "_xsl-result"))))

(defun stp-element-declarations (element)
  "The namespace declarations ELEMENT is written with, as (PREFIX . URI)
   in the order they are written: SORTED BY PREFIX, the default namespace
   (\"\") first — gathered from its own name's binding, its extra
   namespaces and its attributes' prefixes, each prefix once, the xml
   prefix never, and none its parent already has in scope (a no-namespace
   default with nothing above it needs no undeclaration).

   THE PIECE WRITER'S ORDER (%EMIT-BINDINGS sorts the same set the same
   way), so the two result sinks write one literal result element alike,
   and the order is a function of the stylesheet's TEXT: internal record plan-0393
   measured the order bound differing with the stylesheet's backend
   (cxml-stp's reader answers an element's declarations in the reverse of
   the scaffold's), so one stylesheet gave two byte streams, and SaxonC-HE
   12.9 writes prefix order whatever was bound; decision 656 (internal record plan-0397)
   chose prefix order. cxml-stp's own STP:SERIALIZE collects the set into
   a hash table (COLLECT-LOCAL-NAMESPACES) and PUSHES each onto the
   attribute list, the reverse of the order bound — why this exists
   (internal record plan-0389). Namespace declarations are unordered (XDM 3.1 §6.2.3: an
   element's namespaces are a set; Namespaces in XML 1.0 §3: attribute
   order is not significant), so the order is the engine's to choose;
   piece-differential holds the two sinks to it and to Saxon's bytes."
  (let* ((parent (let ((p (stp:parent element))) (and (typep p 'stp:element) p)))
         (seen '())
         (written '()))
    (flet ((note (prefix uri)
             (let ((prefix (or prefix ""))
                   (uri (or uri "")))
               (unless (or (equal prefix "xml") (assoc prefix seen :test #'equal))
                 (push (cons prefix uri) seen)
                 (let ((upper (and parent (stp:find-namespace prefix parent))))
                   (unless (or (equal upper uri) (and (null upper) (zerop (length uri))))
                     (push (cons prefix uri) written)))))))
      (note (stp:namespace-prefix element) (stp:namespace-uri element))
      (stp:map-extra-namespaces #'note element)
      (dolist (a (stp:list-attributes element))
        (when (plusp (length (stp:namespace-prefix a)))
          (note (stp:namespace-prefix a) (stp:namespace-uri a)))))
    ;; the one ordering predicate of the three writers (internal record plan-0400)
    (nav:sort-declarations-by-prefix (nreverse written))))

(defun serialize-stp-node (node handler)
  "NODE, a cxml-stp node, as SAX events to HANDLER: what STP:SERIALIZE
   sends, but an element's namespace declarations in
   STP-ELEMENT-DECLARATIONS' order, ahead of its attributes."
  (typecase node
    (stp:document
     (sax:start-document handler)
     (dolist (child (stp:list-children node)) (serialize-stp-node child handler))
     (sax:end-document handler))
    (stp:element
     (let ((uri (stp:namespace-uri node))
           (local-name (stp:local-name node))
           (qname (stp:qualified-name node)))
       (sax:start-element
        handler uri local-name qname
        (append
         (mapcar (lambda (binding)
                   (destructuring-bind (prefix . value) binding
                     (sax:make-attribute
                      :namespace-uri "http://www.w3.org/2000/xmlns/"
                      :local-name (if (plusp (length prefix)) prefix "xmlns")
                      :qname (if (plusp (length prefix))
                                 (concatenate 'string "xmlns:" prefix)
                                 "xmlns")
                      :value value)))
                 (stp-element-declarations node))
         (mapcar (lambda (a)
                   (sax:make-attribute :namespace-uri (stp:namespace-uri a)
                                       :local-name (stp:local-name a)
                                       :qname (stp:qualified-name a)
                                       :value (stp:value a)))
                 (stp:list-attributes node))))
       (dolist (child (stp:list-children node)) (serialize-stp-node child handler))
       (sax:end-element handler uri local-name qname)))
    (t (stp:serialize node handler))))

(defun serialize-xml (result-doc spec &optional stylesheet)
  "XML-family serialization (xml, xhtml, html). Drives STP through a
   pipeline of fxml:sax-proxy rules — see serializer/base.lisp — and
   terminates in an fxml character-stream-sink.

   xhtml + html still need one tail post-process (html-void-slash)
   until we subclass the terminal sink: cxml always writes `<br/>`
   but HTML wants `<br>`. Everything else (non-void empty expansion,
   method dispatch, doctype) lives in the proxy chain."
  (let* ((doctype-public (xslt-output-spec-doctype-public spec))
         (doctype-system (xslt-output-spec-doctype-system spec))
         (method    (xslt-output-spec-method spec))
         ;; Indentation is inserted into the TREE (on a copy) rather
         ;; than requested from the sink — see INDENT-RESULT-TREE for
         ;; why the sink cannot do it correctly.
         (result-doc (if (xslt-output-spec-indent spec)
                         (indented-copy result-doc)
                         result-doc))
         (raw
           (with-output-to-string (s)
             ;; Before the sink runs, and only when the sink cannot
             ;; say what the spec asks (standalone, a non-1.0
             ;; version). Both write to S in sequence, so this lands
             ;; ahead of any DOCTYPE the pipeline emits.
             (write-xml-declaration s spec)
             (let* ((terminal (make-terminal-sink s spec))
                    (head (build-serializer-pipeline stylesheet spec
                                                      terminal)))
               (cond
                 ((result-is-fragment-p result-doc)
                  (serialize-fragment-children
                    (stp:document-element result-doc)
                    head doctype-public doctype-system))
                 ((or doctype-public doctype-system)
                  (serialize-with-doctype result-doc head
                                           doctype-public doctype-system))
                 (t (serialize-stp-node result-doc head)))))))
    ;; Tail post-process: strip the slash from HTML void elements. Small
    ;; enough to live inline — migrates into a custom terminal sink if
    ;; more html-specific byte-level tweaks accrue.
    (if (eq method :html)
        (html-void-slash-strip raw)
        raw)))

(defun html-void-slash-strip (s)
  "Turn self-closing void elements `<br/>` into `<br>` — the HTML4
   serialization rule (Serialization 3.1 §7.1). Non-void empties have already been
   expanded by the empty-element-policy proxy.

   The replacement lambda uses CL-PPCRE's full callback signature
   (7 args including reg-starts/ends so we can read the captured
   element name and attribute fragment). `:simple-calls` MUST be
   nil (default) for that signature; the earlier `:simple-calls t`
   form was latent — it never tripped while the only self-closing
   tags in HTML output were being expanded by empty-element-policy,
   but the meta-injector emits its synthesized meta as a self-close
   which finally exercises this regex path."
  (cl-ppcre:regex-replace-all
    "<([a-zA-Z][^\\s/>]*)([^>]*)/>"
    s
    (lambda (target-string start end match-start match-end reg-starts reg-ends)
      (declare (ignore start end match-start match-end))
      (let* ((name (subseq target-string (aref reg-starts 0) (aref reg-ends 0)))
             (attrs (subseq target-string (aref reg-starts 1) (aref reg-ends 1))))
        (cond
          ((html-void-element-p name)
           (format nil "<~A~A>" name attrs))
          (t (format nil "<~A~A/>" name attrs)))))))

(defun serialize-fragment-children (wrapper sink doctype-public doctype-system)
  "Emit each top-level child of the `_xsl-result` wrapper through
   SINK in sequence — text + elements + PIs interleaved. Drives the
   sink via SAX events rather than stp:serialize on the wrapper so
   the wrapper element doesn't appear in the output."
  (declare (ignore doctype-public doctype-system))
  (sax:start-document sink)
  (dolist (child (stp:list-children wrapper))
    (cond
      ((typep child 'stp:element)
       (serialize-stp-node child sink))
      ((typep child 'stp:text)
       (sax:characters sink (stp:data child)))
      ((typep child 'stp:comment)
       (sax:comment sink (stp:data child)))
      ((typep child 'stp:processing-instruction)
       (sax:processing-instruction sink (stp:target child)
                                    (stp:data child)))))
  (sax:end-document sink))

(defun serialize-with-doctype (doc sink doctype-public doctype-system)
  "Emit DOC with a DOCTYPE declaration. Sink-level DTD events emit
   the DOCTYPE line; the body follows as a child sequence.

   CHILD BY CHILD, NOT (STP:SERIALIZE DOC SINK), and that is a bug fix
   rather than a preference. STP:SERIALIZE on a DOCUMENT emits its own
   SAX:START-DOCUMENT, so after the one above it the sink wrote the XML
   declaration TWICE, with the DOCTYPE stranded between them:

       <?xml version=\"1.0\" encoding=\"UTF-8\"?>
       <!DOCTYPE out SYSTEM \"out.dtd\">
       <?xml version=\"1.0\" encoding=\"UTF-8\"?>
       <out><a/></out>

   which is not well-formed — a declaration may only open a document.
   Every stylesheet naming doctype-system or doctype-public has been
   producing that. The fragment path beside this one already drives
   children directly for the same reason, and STP:SERIALIZE on an
   ELEMENT does not emit the event; only the document case does.

   Found 2026-08-17 by the Tier 2 output-spec parity cases, comparing
   this against the piece serialiser and then arbitrating with Saxon.
   No test held the DOCTYPE output before that, which is why three
   months of green never mentioned it.

   The DOCTYPE names the document element with its QUALIFIED name.
   STP:LOCAL-NAME was dropping the prefix, so a namespaced root gave
   `<!DOCTYPE out …>` for `<x:out>` — the doctypedecl's Name must
   match the root element's tag exactly (XML 1.0 §2.8 validity)."
  (sax:start-document sink)
  (let* ((root-elem (stp:document-element doc))
         (prefix (stp:namespace-prefix root-elem))
         (name (if (and prefix (plusp (length prefix)))
                   (concatenate 'string prefix ":" (stp:local-name root-elem))
                   (stp:local-name root-elem))))
    (sax:start-dtd sink name doctype-public doctype-system)
    (sax:end-dtd sink))
  (dolist (child (stp:list-children doc))
    (cond
      ((typep child 'stp:element) (serialize-stp-node child sink))
      ((typep child 'stp:comment) (sax:comment sink (stp:data child)))
      ((typep child 'stp:processing-instruction)
       (sax:processing-instruction sink (stp:target child) (stp:data child)))))
  (sax:end-document sink))

(defun serialize-text (result-doc)
  "method='text' — the text output method (Serialization 3.1 §8):
   concatenate text-value of all text nodes in document order. No markup, no XML declaration,
   element tags dropped entirely."
  (with-output-to-string (s)
    (labels ((walk (node)
               (cond
                 ((typep node 'stp:document)
                  (dolist (c (stp:list-children node)) (walk c)))
                 ((typep node 'stp:element)
                  (dolist (c (stp:list-children node)) (walk c)))
                 ((typep node 'stp:text)
                  (write-string (stp:data node) s)))))
      (walk result-doc))))

;;; The STP sink's answer to BUILDER-FINISH: flush the open text run and
;;; hand over the document it has been building all along.
(defmethod sink-document-for-finish ((sink result-builder))
  (flush-pending-text sink)
  (result-builder-document sink))


;;; The STP result-builder's document has its own serialiser: this one.
(defmethod serialize-natively-p ((tree cxml-stp:document)) t)
(defmethod serialize-natively-p ((tree cxml-stp:node)) t)
(defmethod serialize-natively ((tree cxml-stp:node) spec stylesheet)
  (ecase (xslt-output-spec-method spec)
    (:text  (serialize-text tree))
    ((:xml :html :xhtml) (serialize-xml tree spec stylesheet))))


;;; TRANSFORM's `:finish :document` on an STP sink: the old promotion.
(defmethod finish-result ((sink result-builder))
  (builder-finish sink))
