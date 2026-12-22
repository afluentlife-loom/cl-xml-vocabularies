;;;; scaffold.lisp — zero-copy source documents: the slice scaffold, an
;;;; XML 1.0 §2 parser (an undeclared § here is XML 1.0's).
;;;;
;;;; The port of the Swift scaffold (narrative/slice-scaffold-2026-08),
;;;; which is differential-gated there at 2,985/2,986 against the
;;;; incumbent loader. A source document is ONE pass over its octets:
;;;; per node, a handful of (signed-byte 32) fields — kind, parent,
;;;; sibling/child links, and byte slices for name and content. Names,
;;;; delimiters and clean text are never copied; a node is an index.
;;;;
;;;; THE ENTITY DESIGN IS DAVID'S DITAMAP MOVE: text containing entity
;;;; references, CDATA pieces or CR line-ends is decoded AT SCAN into a
;;;; small side buffer, and the token slices THAT buffer — one flag bit
;;;; records which. Every access is a uniform slice of some buffer; the
;;;; raw form stays recoverable by offset; nothing materialises at read
;;;; time. The map references, the buffers own.
;;;;
;;;; READ-SIDE: the scaffold serves every document the engine READS —
;;;; sources, and stylesheets, which PARSE-STYLESHEET-FILE / -TEXT parse
;;;; here and the compiler walks (since 2026-08-19). Result trees are
;;;; built on the piece table (piece.lisp; since 2026-08-18), which
;;;; xsl:copy-of fills by blitting scaffold slices. STP is an optional
;;;; boundary format only (the dom-stp and xslt-stp systems).
;;;; The evaluator reaches it through the navigator generics — the seam
;;;; design_clos_navigator exists for, carrying its fourth backend.
;;;;
;;;; Two scanner rules were LEARNED by the Swift differential rather
;;;; than read from the spec, and are ported as law: §2.11 line-end
;;;; normalisation applies to comments and PI content too, and `?` ends
;;;; a name (or `<?pi?>` eats its own terminator).

(in-package #:cl-xml-vocabularies/dom)

;; defined in size-contracts.lisp, which loads after the stream layer
(declaim (ftype function check-parsed-size-contract))

(deftype octets () '(simple-array (unsigned-byte 8) (*)))
(deftype i32vec () '(array (signed-byte 32) (*)))

;;; The post-scan columns — SYMBOL-IDS and the element chain — are
;;; built at an exact size and never grow, so they are SIMPLE arrays.
;;; Their slots carry no type, though, so a caller must say so to get
;;; an open-coded AREF; without it every read goes through
;;; VECTOR-HAIRY-DATA-VECTOR-REF, which a transform profile put at 6.6%.
(deftype i32simple () '(simple-array (signed-byte 32) (*)))

;;; THE RECORD INDEX (internal record of 2026-12-08, decision of 2026-12-07): the width of an in-memory
;;; tree's record indexes lives behind this ONE name. Every column that holds
;;; a record index or a count of records (the parsed scaffold's PARENTS,
;;; NEXT-SIBLINGS, ATTR-COUNTS — no FIRST-CHILDREN since internal record of 2026-12-08 — and its element chain and
;;; same-name columns; the piece document's PARENTS, NEXT-SIBLINGS,
;;; FIRST-CHILDREN, ATTR-COUNTS and RUN-ENDS; PB-BLIT's record map) is made of
;;; and declared as it, and the limit, +RECORD-INDEX-LIMIT+, is read off it.
;;; Widening the tree is changing this one definition, (signed-byte 32) to
;;; (signed-byte 64), and recompiling; NOT ADOPTED (decision of 2026-12-06 (a): a raise
;;; needs an A/B on the calibrated host; internal record of 2026-12-08 S4 measured its cost). The
;;; byte-offset columns (internal record of 2026-12-07's second quantity), the name and type ids
;;; stay I32VEC: other quantities, with widths of their own. Signed: -1 is
;;; the columns' none.
(deftype record-index () '(signed-byte 32))

(deftype record-index-vector ()
  "A growing column of RECORD-INDEXes: I32VEC's shape for the record index."
  '(array record-index (*)))

(deftype record-index-simple ()
  "A column of RECORD-INDEXes as a simple vector: I32SIMPLE's shape for the
   record index, so an AREF on it open-codes."
  '(simple-array record-index (*)))

(defconstant +record-index-bits+
  (loop for bits from 1
        while (typep (ash 1 bits) 'record-index)
        finally (return (1+ bits)))
  "RECORD-INDEX's width in bits, sign included, read off the type: 32 while it
   is (signed-byte 32). The refusal's text names it (IN-MEMORY-TREE-LIMIT-
   EXCEEDED).")

(defconstant +record-index-limit+
  (min (1- (ash 1 (1- +record-index-bits+)))
       (1- array-dimension-limit))
  "The most records one in-memory tree can hold: the largest RECORD-INDEX,
   2^31−1 at the default width, the same on x86-64 and arm64 — and never
   past ARRAY-DIMENSION-LIMIT, the second bound a wider index meets (a
   column is an array). The wide build's limit is read off the platform's
   ARRAY-DIMENSION-LIMIT, far below a (signed-byte 64)'s 2^63−1, and two
   are measured on SBCL 2.6.9: 2^44−1 = 17,592,186,044,415 on x86-64
   (internal record of 2026-12-08) and 2^45−1 = 35,184,372,088,831 on arm64 (internal record of 2026-12-08;
   decision of 2026-12-08). The default of *IN-MEMORY-TREE-RECORD-LIMIT*, which a
   cell may lower and nothing raises.")

(defmacro with-i32-column-data (bindings &body body)
  "BODY with each VAR of BINDINGS, (VAR COLUMN-FORM), bound to the SIMPLE
   data vector behind the i32 column COLUMN-FORM, declared I32SIMPLE so
   every AREF on it open-codes.

   For a READ of a column that is not growing. The scanner's columns are
   adjustable (MAKE-I32: they grow with the records), so an AREF on one
   is VECTOR-HAIRY-DATA-VECTOR-REF; the data vector behind it is simple
   and starts at 0, which the expansion asserts. A record index below the
   column's fill pointer is a valid index into it. Added 2026-10-10 for
   SCAFFOLD-INTERN-NAMES, whose pass reads six columns per record.

   A binding (VAR COLUMN-FORM TYPE) declares VAR TYPE instead:
   RECORD-INDEX-SIMPLE for a column of record indexes (internal record of 2026-12-08), whose
   width is RECORD-INDEX's, not the i32 columns'."
  (if (null bindings)
      `(progn ,@body)
      (destructuring-bind (var form &optional (type 'i32simple)) (first bindings)
        (let ((start (gensym "START")) (end (gensym "END")))
          `(host:with-array-data ((,var ,form) (,start) (,end))
             (declare (ignore ,end) (type ,type ,var))
             (assert (zerop ,start))
             (with-i32-column-data ,(rest bindings) ,@body))))))

;;; Record kinds, as stored in the KINDS column: 0 document, 1 element,
;;; 2 attribute, 3 text, 4 comment, 5 processing-instruction.
(defconstant +kind-document+ 0)
(defconstant +kind-element+ 1)
(defconstant +kind-text+ 3)
(defconstant +kind-comment+ 4)
(defconstant +kind-pi+ 5)
(defconstant +kind-attribute+ 2)
;; Flag bits. 0 and 1 are per-record (content / uri live in the decode
;; buffer, not the source); 2 is set on RECORD 0 only — see the call to
;; ADD-RECORD that creates it.
(defconstant +sd-flag-decoded-content+ 1)
(defconstant +sd-flag-stripped+ 4)
;;; Bit 3: this record's PREFIX and LOCAL offsets point into SD-DECODED
;;; rather than SD-SOURCE. Needed once the input-source stack existed:
;;; a name inside an entity's replacement text lives in a buffer the
;;; document does not keep, so the span is copied into the decode
;;; buffer at record time and marked here. Bits 0/1 already say the
;;; same thing for content and for the URI; names simply never needed
;;; it before, because before the stack every name was in the source.
(defconstant +sd-flag-decoded-name+ 8)

;;; Bit 4, RECORD 0 only, like bit 2: this document's SOURCE holds a
;;; sequence a 1.0 octet sink must write as a character reference — 7F,
;;; C2 80 to C2 9F, or E2 80 A8 (%SOURCE-REFERENCES-P) — so its octets may
;;; not be copied verbatim (NODE-SOURCE-REFERENCES-P; the octet sink's copy
;;; blit, internal record of 2026-11-14, decisions 346-347). Set once, when the scan finishes.
(defconstant +sd-flag-source-references+ 16)

(defvar *document-creation-counter* 0
  "Every document this engine builds — a scaffold parse, a piece
   document (a temporary tree, a result document) — takes the next
   value at construction, as its CREATION-ORDER. Document order
   between nodes of DIFFERENT trees is implementation-dependent but
   must be stable (XDM 3.1 §2.4), and the order the trees came into
   being is the one a stylesheet author can predict: `$second |
   $first' answers $first's nodes first when $first was built first
   (XSLT30TS evaluate-002, 2026-09-07). Read by DOCUMENT-ORDER-LESSP;
   the same counter serves both document kinds so they interleave.")

(defstruct (scaffold-document (:conc-name sd-))
  ;; See *DOCUMENT-CREATION-COUNTER*: the tree's place in creation
  ;; order, the tie-break DOCUMENT-ORDER-LESSP uses across trees.
  (creation-order (incf *document-creation-counter*) :type fixnum)
  (source (make-array 0 :element-type '(unsigned-byte 8)) :type octets)
  ;; ALWAYS :UTF-8. An ISO-8859-1 document is transcoded by
  ;; SCAFFOLD-PARSE before the scan ever sees it, so every buffer in
  ;; every scaffold is UTF-8 and no consumer has to ask.
  ;;
  ;; Carrying the encoding instead was tried and abandoned: it works
  ;; inside the scaffold, then LEAKS. PD-FROM-SCAFFOLD adopts these
  ;; buffers into a piece document, whose own decode is UTF-8; the
  ;; piece serialiser blits slices straight into UTF-8 output; the
  ;; canonicaliser does the same. Six documents failed the full C14N
  ;; run with "Illegal :UTF-8 character" before this became a
  ;; transcode. One conversion at the door beats an encoding parameter
  ;; threaded through four files.
  (encoding :utf-8)
  (decoded (make-array 0 :element-type '(unsigned-byte 8)
                         :adjustable t :fill-pointer 0))
  ;; Parallel record arrays; index = node id = document order.
  (kinds (make-array 0 :element-type '(unsigned-byte 8)
                       :adjustable t :fill-pointer 0))
  (flagbits (make-array 0 :element-type '(unsigned-byte 8)
                          :adjustable t :fill-pointer 0))
  ;; the record-index columns: RECORD-INDEX's width (internal record of 2026-12-08). No
  ;; FIRST-CHILDREN (internal record of 2026-12-08, decision of 2026-12-08): a parsed record's first
  ;; child is DERIVED, i + 1 + its attribute count when that record's
  ;; parent is i (SD-FIRST-CHILD). The piece document keeps its column.
  (parents (make-record-index-column) :type record-index-vector)
  (next-siblings (make-record-index-column) :type record-index-vector)
  (attr-counts (make-record-index-column) :type record-index-vector)
  (prefix-offs (make-i32) :type i32vec) (prefix-lens (make-i32) :type i32vec)
  (local-offs (make-i32) :type i32vec)  (local-lens (make-i32) :type i32vec)
  (uri-offs (make-i32) :type i32vec)    (uri-lens (make-i32) :type i32vec)
  (content-offs (make-i32) :type i32vec) (content-lens (make-i32) :type i32vec)
  ;; xmlns declarations, only where made: record-index -> alist.
  (ns-declarations (make-hash-table :test 'eql))
  ;; The IN-SCOPE bindings at each DECLARING record — the record's own
  ;; declarations followed by the nearest declaring ancestor's scope,
  ;; minus what the record shadows. Computed once at scan end
  ;; (FINISH-SCAFFOLD); the read path only looks up. One list object
  ;; per declaring record, SHARED by every element under it, which is
  ;; what lets a consumer recognise "same scope as last time" with EQ
  ;; instead of thirty string compares. Measured 2026-08-18: rebuilding
  ;; this list per element was 18% of an identity transform of the 3 MB
  ;; benchmark document (~30 root bindings × 88k elements). Empty for a document with
  ;; no declarations.
  (ns-scopes (make-hash-table :test 'eql))
  ;; Lazy wrappers and lazy content strings, one slot per record. Both
  ;; are WEAK vectors once the scan finishes (SCAFFOLD-WRAPPER-CACHE,
  ;; SCAFFOLD-CONTENT-CACHE, internal record of 2026-12-07 R2): an entry lives exactly as
  ;; long as something else holds it, so a walked tree keeps nothing the
  ;; walk built, and two references that exist at once are still EQ.
  (wrappers #() :type simple-vector)
  (content-strings #() :type simple-vector)
  ;; The DOCUMENT NODE (record 0's wrapper), held STRONGLY: the side
  ;; tables that hold a document's base URI, unparsed entities,
  ;; document-uri and validation state key it weakly (navigator.lisp,
  ;; fn/runtime.lisp, fn/uri-schemes.lisp), so it must not be collected
  ;; and made again while its scaffold lives. Set by SCAFFOLD-NODE.
  (document-node nil)
  ;; EVENT-PATH NAME CACHE — hash of the raw name bytes to the ONE
  ;; string object handed out for them. Created only when the scan is
  ;; driving an event handler, and only ever holding names, which are
  ;; low-entropy against content (105:1 measured), so it stays small.
  ;;
  ;; Exists because the event path was allocating a FRESH string per
  ;; prefix, local and URI, per element AND per attribute — 1.8M
  ;; strings on a 600k-element document, which is most of why emitting
  ;; measured 65% slower than building the tree while doing less work.
  ;; Same trick the column interner uses (%NAME-HASH over raw bytes,
  ;; %NAME-BYTES= to confirm, decode only on first sight); this is its
  ;; incremental twin, usable DURING a scan rather than over finished
  ;; columns.
  ;;
  ;; SOURCE-BUFFER NAMES ONLY. The decode buffer's contents are not
  ;; stable — SCAN-TEXT rewinds its fill pointer when it discards
  ;; stripped whitespace — so a cache entry pointing into it could go
  ;; stale and hand back the wrong name. Names carrying entity
  ;; references are vanishingly rare; they simply allocate.
  (event-names nil)
  ;; EVENT-PATH SYMBOL CACHE — uri-string -> (local-string -> symbol),
  ;; both keys EQ-unique because they come from EVENT-NAMES, so both
  ;; tables are EQ. One INTERN per distinct expanded name. See
  ;; %EVENT-SYMBOL.
  (event-symbols nil)
  ;; The ONE text run handed to every text event — see %EMIT-TEXT and
  ;; the contract in navigator.lisp. Reset per node, never reallocated.
  (event-run nil)
  ;; INTERNED NAMES — local, namespace URI and prefix. Names are
  ;; low-entropy against content (measured 2026-08-17 on a 6.85MB
  ;; markup-dense document: 159,931 name occurrences resolve to 1,516
  ;; distinct locals and 165 distinct URIs — 105:1), so a name is an id
  ;; into ONE shared table and each DISTINCT name is decoded exactly
  ;; once at scan end, not once per record on first read.
  ;;
  ;; Two consequences beyond the decode saving. The read path stops
  ;; WRITING: the per-record lazy string caches these replace were
  ;; filled by READERS, which is what makes a shared document's reads
  ;; unsafe to parallelise. And equal names become EQ, because every
  ;; record carrying a name shares one string object — the precondition
  ;; for turning the bytewise name comparisons into pointer tests later.
  ;; Id 0 is the empty name; a record with no name in a given role
  ;; indexes it and gets "", which is what the slice accessors returned
  ;; before. Identity is by BYTES, so a URI seen in the source buffer
  ;; and the same URI seen in the decode buffer share one id.
  (local-ids nil) (uri-ids nil) (prefix-ids nil)
  (name-strings #() :type simple-vector)
  ;; THE SYMBOL COLUMN — identity, as opposed to the strings above,
  ;; which are the API. A name's identity is its (URI, local) PAIR, and
  ;; the repo's founding correspondence says that pair is a SYMBOL whose
  ;; home package is the namespace. So `p` in the wordprocessingml
  ;; namespace is one symbol, EQ across every document that mentions it
  ;; and EQ to the same name resolved from a stylesheet — which is the
  ;; property a name test needs and a per-document table cannot give.
  ;; The prefix is deliberately NOT part of it: identity is the URI, so
  ;; w:p and foo:p are the same name iff w and foo name one namespace.
  ;; SYMBOL-IDS indexes NAME-SYMBOLS; entry 0 is NIL, for records that
  ;; carry no name at all.
  (symbol-ids nil)
  (name-symbols #() :type simple-vector)
  ;; THE ELEMENT CHAIN — a second sibling chain that SKIPS records
  ;; which still exist.
  ;;
  ;; The precedent is already here: attributes live at indices
  ;; i+1..i+attr-count and are NOT on the child chain (first child /
  ;; next-siblings), yet they are addressable and carry their slices.
  ;; This does the same for the element-only view, so a consumer that
  ;; wants structure rather than content walks a chain instead of
  ;; filtering a sequence it rebuilds per query.
  ;;
  ;; A record excluded from a chain is NOT lost — it keeps its index,
  ;; its slices and its place in document order, and a subtree is still
  ;; a contiguous index range. That is what makes the full-fidelity
  ;; guarantee survive the compression.
  ;;
  ;; NOTE THE PREDICATE, because it is the part that will differ
  ;; elsewhere. Here it is "is an element", which is what the sibling
  ;; matcher wants. For a code LST the analogous chain would exclude
  ;; whitespace trivia but KEEP comments — comments carry meaning and
  ;; may carry annotations placed deliberately. Same mechanism,
  ;; different predicate; the mechanism is what this proves.
  (first-element-children nil)
  (next-element-siblings nil)
  ;; SAME-NAME POSITION — for each element, its 1-based position among
  ;; the siblings sharing its name symbol, and how many there are. The
  ;; focus an XSLT pattern predicate sees (XSLT 3.0 §5.5.3): `w:p[4646]` and
  ;; `w:r[1]` both ask exactly this. Lazy like the element chain, and
  ;; for the same reason: absent until a pattern predicate asks, then
  ;; one pass over the document, and O(1) per candidate after that.
  ;; Before it, NODE-STEP-POSITION built a per-parent hash table whose
  ;; one-entry memo thrashed under dispatch — 14% of the include-chain
  ;; transform (2026-08-18).
  (same-name-positions nil)
  (same-name-counts nil)
  ;; The same by LOCAL NAME only — the focus a bare (unprefixed) name
  ;; test's predicate sees, since a string test matches by local name
  ;; in any namespace. Built in the same pass.
  ;; The TYPE-ANNOTATION column (schema-aware slice 1). NIL until a
  ;; validator first annotates — unvalidated documents pay nothing,
  ;; and the accessor answers the XDM defaults (xs:untyped for
  ;; elements, xs:untypedAtomic for attributes) when the column is
  ;; absent. When present: one i32 per record into TYPE-NAMES, id 0
  ;; the untyped sentinel. The interned table beside the name table —
  ;; the same low-entropy bet: thousands of nodes, a handful of
  ;; distinct types.
  (type-ids nil)
  (type-names (make-array 1 :adjustable t :fill-pointer 1
                            :initial-element nil))
  (type-name-ids (make-hash-table :test 'equal))
  ;; The XML version the document's declaration gave, "1.0" or "1.1" —
  ;; *SCAN-XML-VERSION* as SCAFFOLD-SCAN bound it from %DOCUMENT-XML-VERSION,
  ;; kept because the source octets that hold the declaration are not (a
  ;; windowed scan replaces them). Read by NODE-DECLARED-XML-VERSION: a
  ;; principal input declaring 1.1 makes its run 1.1 (internal record of 2026-12-08, decision of 2026-12-07).
  (xml-version "1.0" :type simple-string))

(defun make-i32 ()
  ;; A small initial capacity: every piece document's first act is to
  ;; add record 0, which on a zero-length column allocated a fresh data
  ;; vector per column — a dozen regrowths per temporary tree. The
  ;; scaffold reserves its columns from the source length anyway.
  (make-array 8 :element-type '(signed-byte 32) :adjustable t :fill-pointer 0))

(defun make-record-index-column ()
  "MAKE-I32 for a column of RECORD-INDEXes (internal record of 2026-12-08): the same small
   adjustable column, its element type the record index's."
  (make-array 8 :element-type 'record-index :adjustable t :fill-pointer 0))

;;; THE LINK READERS (internal record of 2026-12-08 S1, decision of 2026-12-08). Every read of the parsed
;;; scaffold's PARENTS, NEXT-SIBLINGS, FIRST-CHILDREN and ATTR-COUNTS goes
;;; through one of these, so the hybrid layout (internal record of 2026-12-08: parent absolute,
;;; next sibling 16-bit relative with an escape, attribute count 8 bits with an
;;; escape, first child derived) changes how a link is READ in one place each.
;;; SD-* take the document and read its adjustable column, as the open-coded
;;; AREFs they replace did. RD-* take the column's simple data vector, bound
;;; by the caller (WITH-I32-COLUMN-DATA, always with RECORD-INDEX-SIMPLE
;;; spelled out: internal record of 2026-12-08), for a loop that reads many records. The piece
;;; document has its own columns and readers; these are the scaffold's.
(declaim (inline sd-parent sd-next-sibling sd-attr-count sd-first-child
                 rd-parent rd-next-sibling rd-attr-count rd-first-child))

(defstruct (slice-node (:conc-name sn-)
                       (:print-function
                        (lambda (n s d)
                          (declare (ignore d))
                          (print-unreadable-object (n s :type t)
                            (format s "~D ~A" (sn-index n)
                                    (ignore-errors (local-name n)))))))
  (document nil :type scaffold-document)
  (index 0 :type fixnum))

(defun sd-parent (doc i)
  "Record I's parent in DOC, -1 for the document record. Absolute in every
   layout internal record of 2026-12-08 weighed (decision of 2026-12-08): a parent escapes on every child
   of a wide container once relative."
  (aref (sd-parents doc) i))

(defun sd-next-sibling (doc i)
  "Record I's next sibling in DOC, -1 for none (an attribute has none)."
  (aref (sd-next-siblings doc) i))

(defun sd-attr-count (doc i)
  "How many attribute records follow record I in DOC (records I+1 ..
   I+count): 0 for any record but an element."
  (aref (sd-attr-counts doc) i))

(defun sd-first-child (doc i)
  "Record I's first child in DOC, -1 for none (attributes are not children).
   DERIVED, not stored (internal record of 2026-12-08, decision of 2026-12-08): a parsed record's
   attributes are records I+1 .. I+count, and its first child, when it has
   one, is the record right after them — records are in document order and
   a subtree is the contiguous range after its root. So the candidate is
   C = I + 1 + attribute count, and it is I's child exactly when its parent
   is I; otherwise C is I's next sibling, an ancestor's, or past the last
   record, and I has no child. Held on every record of 1,054 suite
   documents and internal record of 2026-12-08's 15 (internal record of 2026-12-08/s2-derivation.txt). The PIECE
   document keeps its stored column: late attributes and mutation break the
   derivation there (PIECE-DOCUMENT's FIRST-CHILDREN)."
  (declare (type fixnum i))
  (let ((parents (sd-parents doc))
        (c (+ i 1 (aref (sd-attr-counts doc) i))))
    (declare (type fixnum c))
    (if (and (< c (fill-pointer parents)) (= (aref parents c) i)) c -1)))

(defun rd-parent (parents i)
  "SD-PARENT over the PARENTS column's simple data vector."
  (declare (type record-index-simple parents) (type fixnum i))
  (aref parents i))

(defun rd-next-sibling (nexts i)
  "SD-NEXT-SIBLING over the NEXT-SIBLINGS column's simple data vector."
  (declare (type record-index-simple nexts) (type fixnum i))
  (aref nexts i))

(defun rd-attr-count (counts i)
  "SD-ATTR-COUNT over the ATTR-COUNTS column's simple data vector."
  (declare (type record-index-simple counts) (type fixnum i))
  (aref counts i))

(defun rd-first-child (counts parents count i)
  "SD-FIRST-CHILD over the ATTR-COUNTS and PARENTS columns' simple data
   vectors, COUNT the document's records: the derivation, I + 1 + attribute
   count when that record's parent is I, else -1. COUNT bounds it, not the
   data vectors' length, which runs past the records until the scan's trim."
  (declare (type record-index-simple counts parents) (type fixnum count i))
  (let ((c (+ i 1 (aref counts i))))
    (declare (type fixnum c))
    (if (and (< c count) (= (aref parents c) i)) c -1)))

(defun node-source-octets (node)
  "The source octets NODE's document was parsed from, or NIL when this
   backend keeps no such buffer.

   The scaffold is a zero-copy VIEW over these octets, so for a slice
   node they are always present and always byte-exact. cxml-stp and
   sxml trees own their structure instead and answer NIL.

   Exposed because the scaffold is deliberately READ-ONLY: a consumer
   that needs to REWRITE a tree — the XSLT static pass, which prunes
   use-when=false elements and substitutes shadow attributes — cannot
   mutate a slice node, and should not attempt a representation
   conversion either. It can re-parse these same bytes into a mutable
   tree, which is exact by construction rather than by a translation
   that would have to be kept correct."
  (when (slice-node-p node)
    (sd-source (sn-document node))))

(defun node-declared-xml-version (node)
  "The XML version NODE's document declared when it was parsed — \"1.0\" or
   \"1.1\", as %DOCUMENT-XML-VERSION read it (XML 1.1 sec-version-info: `The
   version declaration appearing in the document entity determines the
   version of the document as a whole') — or NIL when NODE is no scaffold
   node (a streamed document; a backend that keeps no declaration). A
   scaffold the engine built rather than read answers the slot's default,
   \"1.0\".

   The principal input's half of a run's XML version (FN::RUN-XML-VERSION,
   internal record of 2026-12-08, decision of 2026-12-07): a run whose principal input declares 1.1 is a
   1.1 run."
  (when (slice-node-p node)
    (sd-xml-version (sn-document node))))

(defun sd-source-verbatim-p (doc)
  "NIL when this scan dropped whitespace-only text, so the source
   octets carry nodes the records do not."
  (zerop (logand (aref (sd-flagbits doc) 0) +sd-flag-stripped+)))

(defun sd-scan-past-gt (doc from)
  "The offset just past the next `>` at or after FROM, or NIL.

   Only ever called where nothing but END TAGS can lie between: an end
   tag admits no quotes, no text and no markup, so the first `>` is
   the right one and `</a  >` costs nothing. That is why this is exact
   and why no end-tag LENGTH is ever computed."
  (let ((bytes (sd-source doc)))
    (loop for i of-type fixnum from from below (length bytes)
          when (= (aref bytes i) 62) return (1+ i))))

(defun sd-start-tag-end (doc index)
  "The offset just past the `>` closing INDEX's start tag.

   Quote-aware, because `<a k=\">\">` is legal and a naive search for
   `>` would stop inside the attribute value. Starts at the end of the
   element NAME, so no attribute offset is needed — which matters,
   since an attribute value that needed decoding has no source offset
   at all."
  (let* ((bytes (sd-source doc))
         (n (length bytes))
         (i (+ (aref (sd-local-offs doc) index) (aref (sd-local-lens doc) index)))
         (quotation 0))
    (declare (type fixnum i n quotation))
    (loop while (< i n)
          do (let ((b (aref bytes i)))
               (cond ((plusp quotation) (when (= b quotation) (setf quotation 0)))
                     ((or (= b 34) (= b 39)) (setf quotation b))
                     ((= b 62) (return-from sd-start-tag-end (1+ i)))))
             (incf i))
    nil))

(defun sd-last-record-in-subtree (doc index)
  "The highest record index inside INDEX's subtree, skipping back over
   trailing ATTRIBUTE records (an attribute is the owning element's
   business, not a node whose serialised form ends the subtree).

   O(depth): the next record after the subtree is the next sibling of
   INDEX or of the nearest ancestor that has one — which is exactly
   what makes `a subtree is a contiguous index range` useful."
  (let ((n (fill-pointer (sd-kinds doc)))
        (j index)
        (stop -1))
    (loop
      (let ((sibling (sd-next-sibling doc j)))
        (when (>= sibling 0) (setf stop sibling) (return))
        (let ((parent (sd-parent doc j)))
          (when (minusp parent) (return))
          (setf j parent))))
    (let ((last (if (minusp stop) (1- n) (1- stop))))
      (loop while (and (> last index)
                       (= (aref (sd-kinds doc) last) +kind-attribute+))
            do (decf last))
      last)))

(defun sd-record-source-end (doc index)
  "The offset just past this record's serialised form in SOURCE, or NIL
   when its bytes are not verbatim source (content that needed
   decoding — an entity, a CR, a CDATA section — lives in the decode
   buffer and has no source extent).

   Called only on the LAST record of a subtree, which by construction
   has no children, so there is no recursion here."
  (let ((kind (aref (sd-kinds doc) index))
        (flags (aref (sd-flagbits doc) index))
        (off (aref (sd-content-offs doc) index))
        (len (aref (sd-content-lens doc) index)))
    (cond
      ((plusp (logand flags +sd-flag-decoded-content+)) nil)
      ((= kind +kind-text+) (+ off len))
      ((= kind +kind-comment+) (+ off len 3))          ; -->
      ((= kind +kind-pi+) (+ off len 2))               ; ?>
      ((= kind +kind-element+)
       ;; childless: `<a/>` ends at its own `>`, `<a></a>` at the end
       ;; tag's.
       (let ((e (sd-start-tag-end doc index)))
         (when e
           (if (= (aref (sd-source doc) (- e 2)) 47)   ; `/` before `>`
               e
               (sd-scan-past-gt doc e)))))
      (t nil))))

(defun sd-depth (doc index)
  (let ((d 0) (j index))
    (loop for parent = (sd-parent doc j)
          while (>= parent 0)
          do (incf d) (setf j parent))
    d))

;;; ===================================================================
;;; Line/column from a byte offset (source-location-2026-08)
;;; ===================================================================
;;;
;;; Nothing in the reader tracks line/column during the scan — it
;;; doesn't need to: every record already carries a byte OFFSET into
;;; SD-SOURCE (LOCAL-OFFS et al.), so a line index built ONCE per
;;; document, on first request, answers any offset in O(log n) with
;;; zero parse-path cost. An EXTERNAL EQ-weak table, not a struct
;;; slot: this document is compiled once, well before any transform
;;; runs, and a struct-slot addition would be a defstruct-layout
;;; change live consumers would need an image restart for (CLAUDE.md's
;;; warm-image hazard) — a memo table sidesteps that entirely.

(defvar *sd-line-index-cache* (host:make-hash-table* :test 'eq :weakness :key)
  "SCAFFOLD-DOCUMENT → sorted vector of byte offsets, one past each
   0x0A in SD-SOURCE. Memoized per document; see SD-LINE-INDEX.")

(defun sd-line-index (doc)
  "DOC's line index — the RAW byte position of every 0x0A in
   SD-SOURCE, ascending — computing and caching it on first request:
   one linear scan, never repeated for this document."
  (or (gethash doc *sd-line-index-cache*)
      (setf (gethash doc *sd-line-index-cache*)
            (let ((source (sd-source doc)) (positions '()))
              (dotimes (i (length source))
                (when (= (aref source i) 10) (push i positions)))
              (coerce (nreverse positions) 'simple-vector)))))

(defun sd-offset-line-column (doc offset)
  "(values line column), both 1-based, for byte OFFSET into DOC's
   SD-SOURCE. LO, after the binary search, is the count of newlines
   at a position STRICTLY BEFORE OFFSET — i.e. the number of complete
   lines before this one, so LINE = LO+1 and COLUMN counts from the
   byte right after the (LO-1)th newline (or from 0 on line 1, with
   no preceding newline). COLUMN counts bytes, not characters, inside
   a multibyte UTF-8 line — an approximation this call's only
   consumer (diagnostic $err:line-number / $err:column-number,
   source-location-2026-08) does not need exact, unlike the OFFSET
   argument itself, which callers must get right (a name's own
   LOCAL-OFFS, not the element's `<`)."
  (let* ((idx (sd-line-index doc))
         (lo 0) (hi (length idx)))
    (loop while (< lo hi)
          do (let ((mid (ash (+ lo hi) -1)))
               (if (< (aref idx mid) offset)
                   (setf lo (1+ mid))
                   (setf hi mid))))
    (values (1+ lo)
            (- offset (if (zerop lo) -1 (aref idx (1- lo)))))))

(defun node-source-content-range (node)
  "For an element NODE backed by source octets: (values octets start
   end) spanning its CHILDREN — everything between its start tag and
   its end tag — so a consumer that is writing XML octets anyway can
   copy the range instead of re-deriving it event by event. NIL when
   there is no such range.

   THE ELEMENT'S OWN TAGS ARE NOT IN IT, and that is the design, not a
   limitation. A copied element's start tag has to be re-emitted
   anyway — its namespace declarations must be reconciled with the
   scope in force at the INSERTION point, which the source bytes know
   nothing about. Emitting the start tag as events and blitting only
   the content means the children's inherited scope is exactly the one
   the re-emitted start tag just established: correct by construction,
   with no scope comparison anywhere, and the descendants — the part
   that is actually large — still go out as one `replace`.

   The range is faithful to the SOURCE, which is not always what the
   tree serialiser would write: a source `&#65;` stays `&#65;`, a CDATA
   section stays a CDATA section, an unescaped `>` stays `>`. Each
   reparses to the same XDM text node, so the infoset is identical and
   the octets are not. Callers that must match a tree serialisation
   byte for byte cannot use this.

   NIL for every backend that is not a scaffold (cxml-stp and sxml own
   their structure, not bytes), for an element with no children, for a
   document whose scan stripped whitespace, and whenever the extent
   cannot be established exactly."
  (when (slice-node-p node)
    (let* ((doc (sn-document node))
           (index (sn-index node)))
      (when (and (= (aref (sd-kinds doc) index) +kind-element+)
                 (sd-source-verbatim-p doc)
                 (>= (sd-first-child doc index) 0))
        (let ((start (sd-start-tag-end doc index))
              (last (sd-last-record-in-subtree doc index)))
          (when start
            (let ((end (sd-record-source-end doc last)))
              (when end
                ;; Everything from the last record's end to the start of
                ;; THIS element's end tag is end tags, one per level
                ;; between them; consume that many `>` and we are at the
                ;; `<` of our own.
                (let ((closes (- (sd-depth doc last) (sd-depth doc index) 1)))
                  (dotimes (k closes)
                    (setf end (sd-scan-past-gt doc end))
                    (unless end (return)))
                  (when (and end (>= end start))
                    (values (sd-source doc) start end)))))))))))

(defun %source-references-p (octets start end)
  "Does OCTETS[START,END), UTF-8, hold a character a 1.0 octet sink must
   write as a character reference where the source may hold it literally:
   #x7F (7F), #x80-#x9F (C2 80 to C2 9F) or LINE SEPARATOR (E2 80 A8)?
   Serialization 3.1 §5 (spec:ser-31#xml-output): `the non-whitespace
   control characters in the ranges #x1 through #x1F and #x7F through #x9F
   MUST always be escaped, regardless of the value of' the version
   parameter, and `NEL and LINE SEPARATOR characters in text and attribute
   nodes MUST always be escaped'. #x1-#x1F are not here: XML 1.0 refuses
   them literally, and XML 1.1 refuses them too (its RestrictedChar), so no
   source holds one. #x2029 is not named, and is written literally.

   A WORD AT A TIME (SB-KERNEL:%VECTOR-RAW-BITS): a word none of whose
   octets is 7F or 80 and above — (w OR ((w AND 7F…7F) + 01…01)) AND
   80…80 is zero, the sum carrying no octet into the next — holds none of
   the three and is passed whole; only a word holding one is read an octet
   at a time. Run once per document, over its whole source, when the scan
   finishes (%NOTE-SOURCE-REFERENCES); until internal record of 2026-11-14 the octet sink
   scanned each range it was about to copy, for C2 80-9F only
   (%O-SOURCE-C1-P, internal record of 2026-11-13, decision of 2026-11-12), +2.2 to 3 ms a copy of a
   7.75 MB document."
  (declare (type octets octets) (type fixnum start end) (optimize speed))
  (let ((k start))
    (declare (type fixnum k))
    (flet ((at (j)
             ;; a sequence of the three starts at J
             (declare (type fixnum j))
             (let ((b (aref octets j)))
               (or (= b #x7F)
                   (and (= b #xC2) (< (1+ j) end) (<= #x80 (aref octets (1+ j)) #x9F))
                   (and (= b #xE2) (< (+ j 2) end)
                        (= (aref octets (1+ j)) #x80) (= (aref octets (+ j 2)) #xA8))))))
      (declare (inline at))
      ;; the octets before the first word boundary
      (loop while (and (< k end) (logtest k 7))
            do (when (at k) (return-from %source-references-p t))
               (incf k))
      ;; whole words: one with no octet of 7F or above is passed at once
      (loop while (<= (+ k 8) end)
            do (let ((w (host:%vector-raw-bits octets (ash k -3))))
                 (declare (type (unsigned-byte 64) w))
                 (when (logtest (logior w (+ (logand w #x7F7F7F7F7F7F7F7F) #x0101010101010101))
                                #x8080808080808080)
                   (loop for j of-type fixnum from k below (+ k 8)
                         when (at j) do (return-from %source-references-p t))))
               (incf k 8))
      ;; the octets after the last whole word
      (loop for j of-type fixnum from k below end
              thereis (at j)))))

(defun %note-source-references (doc window)
  "Record on DOC's document record (+SD-FLAG-SOURCE-REFERENCES+) whether
   its SD-SOURCE holds a sequence a 1.0 octet sink must write as a
   reference (%SOURCE-REFERENCES-P), once, when the scan finishes: the
   source as the scan read it, after the reader's own rewrites (XML 1.1's
   line ends, the DTD made whole), which is what a copy would blit. A
   WINDOWED scan (WINDOW non-NIL) keeps only its last window, so its flag
   is set unread: a copy from it is walked, never blitted from octets this
   pass did not see. Since internal record of 2026-11-15 (decision of 2026-11-14) SCAFFOLD-PARSE refuses
   a window with indexing, so no scan that reaches here has one; the arm
   stays as the flag's own guard."
  (when (or window
            (let ((source (sd-source doc)))
              (%source-references-p source 0 (length source))))
    (setf (aref (sd-flagbits doc) 0)
          (logior (aref (sd-flagbits doc) 0) +sd-flag-source-references+))))

(defun node-source-references-p (node)
  "Does the source NODE's document was parsed from hold a character a 1.0
   octet sink must write as a reference — #x7F, #x80-#x9F or LINE
   SEPARATOR, literally (%SOURCE-REFERENCES-P)? The reader's flag, read in
   O(1); NIL for a node of another backend, which keeps no source octets.
   PER DOCUMENT, not per range: one such character anywhere in the source —
   a comment, another subtree — answers T for every node of it, so a copy
   from that document is walked, writing the same octets more slowly
   (internal record of 2026-11-14, decision of 2026-11-09)."
  (and (slice-node-p node)
       (logtest (aref (sd-flagbits (sn-document node)) 0) +sd-flag-source-references+)))

(defun node-content-octets (node)
  "(values octets start end): the UTF-8 octets of NODE's string value
   where they lie in the source — an attribute's or a text node's own,
   or an element's whose content is one text node or nothing. NIL when
   there is no such range: a node of another backend; content the scan
   decoded (a reference expanded, an attribute value normalized), which
   lies in SD-DECODED, not a simple vector; an element with any other
   content.

   For a consumer that can read octets and would make the string only
   to read it once: SD-CONTENT-AT's decode cost 119 ns a value over
   120,000 ten-character values, where a pattern facet's match took 17
   (2026-10-10). XSD's validator asks a pattern facet through this
   (OCTETS-SETTLE-TYPE-P, xsd/instance-validator.lisp)."
  (when (slice-node-p node)
    (let* ((doc (sn-document node))
           (index (sn-index node))
           (kind (aref (sd-kinds doc) index)))
      (flet ((record (r)
               (unless (logtest +sd-flag-decoded-content+ (aref (sd-flagbits doc) r))
                 (let ((off (aref (sd-content-offs doc) r)))
                   (values (sd-source doc) off (+ off (aref (sd-content-lens doc) r)))))))
        (cond ((or (= kind +kind-text+) (= kind +kind-attribute+))
               (record index))
              ((= kind +kind-element+)
               (let ((from (+ index 1 (sd-attr-count doc index)))
                     (end (sn-subtree-end node)))
                 (cond ((= end from) (values (sd-source doc) 0 0))
                       ;; one text child — and not one a validation
                       ;; marked insignificant, which STRING-VALUE
                       ;; leaves out of the element's
                       ((and (= end (1+ from))
                             (= (aref (sd-kinds doc) from) +kind-text+)
                             (let ((ids (sd-type-ids doc)))
                               (not (and ids (= (aref ids from)
                                                +insignificant-whitespace-type-id+)))))
                        (record from))))))))))

(defun node-has-element-child-p (node)
  "True when one of NODE's children is an element.

   For a scaffold node the children's kinds are read from the record
   columns, so no child is wrapped and no list of them made — which is
   what asking (find :element (child-nodes node) :key #'node-type) did,
   for a question whose answer is nearly always no: an element of simple
   type has one text child, and the wrapper made for it there was the
   only one it ever got. Any other backend is asked that way still."
  (if (slice-node-p node)
      (let ((doc (sn-document node)))
        (loop for c = (sd-first-child doc (sn-index node))
                then (sd-next-sibling doc c)
              while (/= c -1)
              thereis (= (aref (sd-kinds doc) c) +kind-element+)))
      (and (find :element (child-nodes node) :key #'node-type) t)))

(defun node-whitespace-only-p (node)
  "True when NODE's string value is XML whitespace alone — spaces, tabs,
   newlines, returns — or empty.

   Asked of the octets where the document keeps them
   (NODE-CONTENT-OCTETS): the text between the elements of an indented
   document is nothing else, and its string was made only to be told so.
   In UTF-8 the octets 9, 10, 13 and 32 are only ever those characters.
   A node with no such range is asked of its string."
  (multiple-value-bind (octets start end) (node-content-octets node)
    (if octets
        (loop for i of-type fixnum from start below end
              always (let ((octet (aref (the octets octets) i)))
                       (or (= octet 32) (= octet 10) (= octet 9) (= octet 13))))
        (every (lambda (ch) (member ch '(#\Space #\Tab #\Newline #\Return)))
               (string-value node)))))

(defun scaffold-node (doc index)
  "The wrapper for a record — EQ is index identity, which the
   document-order cache, dedup and pattern memos rely on. Made when no
   wrapper of the record is held anywhere: the cache is weak (internal record of 2026-12-07
   R2), so while any reference to a record's wrapper exists this answers
   that object, and once none does a new one is indistinguishable from
   it (a SLICE-NODE is its document and index, nothing else). Record 0's
   is held by the document (SD-DOCUMENT-NODE), never made twice."
  (or (svref (sd-wrappers doc) index)
      (let ((node (make-slice-node :document doc :index index)))
        (when (zerop index)
          (setf (sd-document-node doc) node))
        (setf (svref (sd-wrappers doc) index) node))))

(defun scaffold-wrapper-cache (count)
  "The wrapper cache of a scaffold of COUNT records: one slot a record, WEAK
   (HOST:MAKE-WEAK-VECTOR, a SIMPLE-VECTOR whose entries the collector
   clears when nothing else holds them; through the facade, whose home
   moved at SBCL 2.6.11, internal record of 2026-12-08). internal record of 2026-12-07 R2: a strong cache kept a
   32-byte SLICE-NODE for every record a walk handed out, for the document's
   life — 32 B a record of count(//node()), the largest cost of a walked tree
   after the column trim (M5). Weak, a walked tree holds what a fresh one
   does, and identity holds (SCAFFOLD-NODE)."
  (host:make-weak-vector count :initial-element nil))

(defun scaffold-content-cache (count)
  "The content-string cache of a scaffold of COUNT records: one slot a
   record, WEAK like SCAFFOLD-WRAPPER-CACHE (internal record of 2026-12-07 R2). An entry is the
   record's text decoded from the source (SD-CONTENT-AT), which a later ask
   decodes again once nothing holds it: 4 B a character kept for the
   document's life before. A COPY that writes values the source cannot give
   (SCAFFOLD-WITH-ATTRIBUTE-VALUES) COPY-SEQs it, which is strong."
  (host:make-weak-vector count :initial-element nil))

;;; ------------------------------------------------------------------
;;; Slices back to strings (lazily, cached per record)

(defun %utf8-decode-into (octets start end out)
  "Fill the string OUT with the characters the UTF-8 octets
   OCTETS[START, END) spell, OUT as long as they are many
   (%UTF8-SLICE-STRING counted them). True when they were well-formed;
   NIL at the first sequence that is not — cut short, a stray
   continuation or a lead no sequence has (80-C1, F5-FF), an overlong
   form, a surrogate, a code past Unicode — with OUT half filled."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type (simple-array character (*)) out)
           (type fixnum start end) (optimize speed))
  ;; J never passes OUT's end: each character decoded took one octet that
  ;; is not a continuation, and OUT has a place for each of those.
  (let ((i start) (j 0))
    (declare (type fixnum i j))
    (flet ((tail (k)
             ;; the K-th octet after the lead: a continuation's six bits
             (let ((o (if (< (+ i k) end) (aref octets (+ i k)) 0)))
               (unless (= (logand o #xC0) #x80)
                 (return-from %utf8-decode-into nil))
               (logand o #x3F))))
      (declare (inline tail))
      (loop while (< i end)
            do (let ((o (aref octets i)))
                 (if (< o #x80)
                     ;; An ASCII octet is its character: nothing to
                     ;; assemble, and none of the four refusals below
                     ;; can be its. Asked those all the same, the ASCII
                     ;; of mixed text cost as a sequence does: French
                     ;; prose 1,420 -> 1,250 ns a kilobyte by this alone
                     ;; (2026-10-10).
                     (progn (setf (schar out j) (code-char o))
                            (incf i))
                     (let ((code (cond ((< o #xC2) (return-from %utf8-decode-into nil))
                                       ((< o #xE0)
                                        (prog1 (logior (ash (logand o #x1F) 6) (tail 1))
                                          (incf i 2)))
                                       ((< o #xF0)
                                        (prog1 (logior (ash (logand o #x0F) 12)
                                                       (ash (tail 1) 6) (tail 2))
                                          (incf i 3)))
                                       ((< o #xF5)
                                        (prog1 (logior (ash (logand o #x07) 18)
                                                       (ash (tail 1) 12) (ash (tail 2) 6) (tail 3))
                                          (incf i 4)))
                                       (t (return-from %utf8-decode-into nil)))))
                       (declare (type (unsigned-byte 21) code))
                       (when (or (>= code #x110000) (<= #xD800 code #xDFFF)
                                 (and (>= o #xE0) (< code #x800))
                                 (and (>= o #xF0) (< code #x10000)))
                         (return-from %utf8-decode-into nil))
                       (setf (schar out j) (code-char code))))
                 (incf j))))
    t))

(defun %utf8-slice-string (buffer start end)
  "The string the UTF-8 octets BUFFER[START, END) spell, or NIL when they
   are not well-formed UTF-8 — a sequence cut short, a stray
   continuation, an overlong form, a surrogate, a code past Unicode:
   TEXT:DECODE-OCTETS's to judge (SD-STRING; internal record of 2026-12-10).

   WHY. Every string read from a scaffold is made here, and
   OCTETS-TO-STRING builds one by VECTOR-PUSH-EXTEND into an adjustable
   string it then copies: 109 ns for a ten-character date, where
   counting the characters, making the string once and filling it takes
   13 (2026-10-10). It was 14% of validating 20,000 rows.

   HOW. A character is every octet that is not a continuation
   (10xxxxxx), so one pass counts them and sees whether any octet is
   past ASCII; then ASCII is copied, and anything else decoded
   (%UTF8-DECODE-INTO).

   THE COUNT, A WORD AT A TIME. The pass reads the vector eight octets a
   word (SB-KERNEL:%VECTOR-RAW-BITS): a word's continuations are its
   octets with bit 7 set and bit 6 clear, counted at once by LOGCOUNT,
   and its octets past ASCII show in the same word. The word START is in
   and the word END is in are read whole and the octets outside the
   slice shifted or masked off, so a slice of a few octets anywhere in
   its buffer — most slices: a value is 4 to 9 octets in the mean — is
   one or two words and no loop of its own. Both words lie within the
   vector: an octet vector's storage is whole words. Counting an octet
   at a time, a kilobyte of ASCII was 860 ns and of text one character
   in ten past ASCII 1,580; a word at a time 480 and 850, and the short
   slices no slower (a date 14.0 -> 12.9 ns, the mean over the eight
   places in a word it can start; 2026-10-10). Counting by words with
   an octet loop either side was as fast on the kilobyte and SLOWER on
   those: 15.2 ns the date.

   BUFFER may be SD-DECODED, adjustable with a fill pointer: its data
   vector is read."
  (declare (type fixnum start end))
  (host:with-array-data ((octets buffer) (start start) (end end) :check-fill-pointer nil)
    (declare (type (simple-array (unsigned-byte 8) (*)) octets) (optimize speed))
    (let ((count 0) (high 0))
      (declare (type fixnum count) (type (unsigned-byte 64) high))
      (flet ((word (w n)
               ;; N octets, in the low end of W: seen, and counted but
               ;; for the continuations among them
               (declare (type (unsigned-byte 64) w) (type (integer 1 8) n))
               (setf high (logior high w))
               (incf count (- n (logcount (logand (ash w -7) (lognot (ash w -6))
                                                  #x0101010101010101))))))
        (declare (inline word))
        (when (< start end)
          (let* ((k (ash start -3))
                 (lo (- start (ash k 3)))
                 (n (min (- 8 lo) (- end start)))
                 (w (ash (host:%vector-raw-bits octets k) (* -8 lo))))
            (declare (type fixnum k) (type (integer 0 7) lo) (type (integer 1 8) n)
                     (type (unsigned-byte 64) w))
            ;; the word START is in: from START, and no further than END
            (word (if (< n 8) (logand w (1- (ash 1 (* 8 n)))) w) n)
            (incf k)
            ;; whole words
            (loop while (<= (ash (1+ k) 3) end)
                  do (word (host:%vector-raw-bits octets k) 8)
                     (incf k))
            ;; the word END is in, up to END, when the slice reaches it
            (let ((rest (- end (ash k 3))))
              (when (plusp rest)
                (word (logand (host:%vector-raw-bits octets k)
                              (1- (ash 1 (* 8 (the (integer 1 7) rest)))))
                      rest))))))
      (let ((out (make-string count)))
        (cond ((not (logtest high #x8080808080808080))
               (loop for i of-type fixnum from start below end
                     for j of-type fixnum from 0
                     do (setf (schar out j) (code-char (aref octets i))))
               out)
              ((%utf8-decode-into octets start end out) out))))))

(defun sd-string (doc off len decodedp)
  "The string at (OFF, LEN) of the decoded or the source buffer.

   Decoded by :START/:END, NOT through a displaced array: SBCL keeps a
   weak back-pointer on the target of every displaced array and prunes
   that list with REMOVE-IF-NOT as it grows, so the k-th slice decoded
   from one buffer paid for the k-1 before it — quadratic over a
   document. Measured 2026-09-16 (XSLT30TS si-apply-imports over the
   2.5 MB citygml.xml, 34 s against under 1 s; sb-sprof 92% under
   SD-CONTENT-AT → %MAKE-ARRAY → REMOVE-IF-NOT / WEAK-POINTER-VALUE).
   PN-CONTENT in piece.lisp had the same shape and the same fix."
  (if (zerop len)
      ""
      (let ((buffer (if decodedp (sd-decoded doc) (sd-source doc))))
        ;; decoded here (%UTF8-SLICE-STRING); a slice that is not
        ;; well-formed is the meet's to refuse (XML 1.0 §4.3.3; internal record of 2026-12-10)
        (or (%utf8-slice-string buffer off (+ off len))
            (cl-xml-vocabularies/text:decode-octets buffer :start off :end (+ off len)
                                                           :errorp t)))))

(defun %ns-slice-hash (buffer off len hash)
  "FNV-1a over the octets BUFFER[OFF, OFF+LEN), continuing HASH (32 bits),
   the length folded in last so that (\"ab\" . \"c\") and (\"a\" . \"bc\")
   hash apart. BUFFER is the source or the decode buffer; read in place,
   nothing made (%SCAN-SHARED-NS-PAIR)."
  (declare (type fixnum off len) (type (unsigned-byte 32) hash) (optimize speed))
  (host:with-array-data ((v buffer) (start) (end) :check-fill-pointer nil)
    (declare (ignore end) (type octets v) (type fixnum start))
    (loop for i of-type fixnum from (+ start off) below (+ start off len)
          do (setf hash (logand #xFFFFFFFF (* (logxor hash (aref v i)) 16777619))))
    (logand #xFFFFFFFF (* (logxor hash (logand len #xFF)) 16777619))))

(defun %ns-slice-equal-p (buffer off len stored)
  "Do the octets BUFFER[OFF, OFF+LEN) equal STORED? Read in place."
  (declare (type fixnum off len) (type octets stored) (optimize speed))
  (and (= len (length stored))
       (host:with-array-data ((v buffer) (start) (end) :check-fill-pointer nil)
         (declare (ignore end) (type octets v) (type fixnum start))
         (loop for i of-type fixnum below len
               always (= (aref v (+ start off i)) (aref stored i))))))

(defun %ns-slice-copy (buffer off len)
  "A fresh octet vector holding BUFFER[OFF, OFF+LEN)."
  (declare (type fixnum off len))
  (replace (make-array len :element-type '(unsigned-byte 8)) buffer
           :start2 off :end2 (+ off len)))

(defun %scan-shared-ns-pair (box doc doff dlen ddec uoff ulen udec)
  "The ONE (prefix . uri) cons this parse uses for a declaration whose
   prefix is the span (DOFF, DLEN) and URI the span (UOFF, ULEN) — of the
   decode buffer when DDEC / UDEC, else the source, as SD-STRING reads
   them. Made the first time the pair is declared and handed back for
   every later declaration of it. BOX: a cons local to one SCAFFOLD-SCAN,
   dropped with it, whose CAR this fills at the first declaration with an
   EQL hash table from the spans' octet hash (%NS-SLICE-HASH) to entries
   (pair prefix-octets . uri-octets) — so the scan pays no branch for it,
   and a document declaring nothing no table (the scan's cyclomatic
   complexity stays at its ceiling, crap-cc-ratchet). A repeat
   is recognised IN PLACE — hashed and compared against the first
   occurrence's octets, nothing decoded or made — so only a pair never
   seen before is decoded. A declaring element's list in
   SD-NS-DECLARATIONS is still its own; only the pairs are shared.

   WHY (internal record of 2026-12-08, from internal record of 2026-12-08 F1/F3): before this every declaration
   held two fresh strings and a fresh cons, 164 B a declared pair — 60% of
   a namespace-heavy tree (ns-100mb: 4.9 M strings for 40 URIs and 7
   prefixes). Measured on copies against internal record of 2026-12-07 R3's source offsets,
   shared pairs cost the same (20.5 B a pair against 20.4) and leave every
   reader a string to read rather than a slice to decode at each read.
   The first cut decoded both strings and looked the pair up in an EQUAL
   table: ns-10mb parsed 9-11% slower (about 40 ns a declaration); read in
   place, a repeat costs a hash and a compare.

   SAFE BECAUSE no reader of the table mutates a pair or its strings
   (scope lists already shared the pairs with every descendant), and none
   compares pairs or namespace strings by identity: the identity tests
   the code graph finds among the readers compare scope LISTS, which stay
   one per declaring element (internal record of 2026-12-08 S2, instruments/readers.lisp)."
  (let* ((table (or (car box) (setf (car box) (make-hash-table :test 'eql))))
         (pbuf (if ddec (sd-decoded doc) (sd-source doc)))
         (ubuf (if udec (sd-decoded doc) (sd-source doc)))
         (hash (%ns-slice-hash ubuf uoff ulen (%ns-slice-hash pbuf doff dlen 2166136261))))
    (or (loop for entry in (gethash hash table)
              when (and (%ns-slice-equal-p pbuf doff dlen (cadr entry))
                        (%ns-slice-equal-p ubuf uoff ulen (cddr entry)))
                return (car entry))
        (let ((pair (cons (sd-string doc doff dlen ddec) (sd-string doc uoff ulen udec))))
          (push (list* pair
                       (%ns-slice-copy pbuf doff dlen)
                       (%ns-slice-copy ubuf uoff ulen))
                (gethash hash table))
          pair))))

;;; Names are interned at scan end (see SCAFFOLD-INTERN-NAMES), so these
;;; are pure reads — no decode, no allocation, and nothing written back
;;; into the document. That last property is the point: a reader of a
;;; shared document must not mutate it.

(defun sn-local (node)
  (let ((doc (sn-document node)))
    (svref (sd-name-strings doc)
           (aref (sd-local-ids doc) (sn-index node)))))

(defun sn-uri (node)
  (let ((doc (sn-document node)))
    (svref (sd-name-strings doc)
           (aref (sd-uri-ids doc) (sn-index node)))))

(defun sn-prefix (node)
  (let ((doc (sn-document node)))
    (svref (sd-name-strings doc)
           (aref (sd-prefix-ids doc) (sn-index node)))))

(defun sn-name-symbol (node)
  "NODE's name as a SYMBOL — EQ across documents, and EQ to the same
   name resolved anywhere else through CL-XML-XMLNS. NIL for a record
   that carries no name (text, comment, the document node).

   This is the identity accessor. SN-LOCAL and SN-URI remain the string
   API every existing consumer uses; nothing is required to move."
  (let ((doc (sn-document node)))
    (svref (sd-name-symbols doc)
           (aref (sd-symbol-ids doc) (sn-index node)))))

(defun sd-content-at (doc index)
  "A record's own text, by INDEX — no wrapper needed.

   Split out from SN-CONTENT because STRING-VALUE walks a descendant
   RANGE, and asking for a slice-node per text record there allocated a
   wrapper (and wrote it into the wrappers cache) purely to read a
   slice back out of the same document."
  (or (svref (sd-content-strings doc) index)
      (setf (svref (sd-content-strings doc) index)
            (sd-string doc (aref (sd-content-offs doc) index)
                       (aref (sd-content-lens doc) index)
                       (logbitp 0 (aref (sd-flagbits doc) index))))))

(defun sn-content (node)
  (sd-content-at (sn-document node) (sn-index node)))

(defun sd-subtree-end (doc index)
  "SN-SUBTREE-END of record INDEX of DOC, read from the columns with no
   wrapper: the next sibling of INDEX or of its nearest ancestor that has
   one, else the end of the records (internal record of 2026-12-07: the column tally walks
   ranges by index)."
  (loop for probe = index
          then (sd-parent doc probe)
        while (/= probe -1)
        do (let ((next (sd-next-sibling doc probe)))
             (when (/= next -1) (return next)))
        finally (return (fill-pointer (sd-kinds doc)))))

(defun sn-subtree-end (node)
  "Descendants are the CONTIGUOUS record range from past this node's
   attributes to its next sibling (or the nearest ancestor's) — the
   flat layout's gift, and why string-value needs no recursion."
  (sd-subtree-end (sn-document node) (sn-index node)))

;;; ------------------------------------------------------------------
;;; The navigator backend — ten methods, same as every other backend

(defmethod node-p ((n slice-node)) t)

(defmethod node-type ((n slice-node))
  (ecase (aref (sd-kinds (sn-document n)) (sn-index n))
    (0 :document) (1 :element) (2 :attribute)
    (3 :text) (4 :comment) (5 :processing-instruction)))

(defmethod local-name ((n slice-node)) (sn-local n))

(defmethod name ((n slice-node)) (sn-name-symbol n))

(defmethod namespace-uri ((n slice-node))
  ;; "" for no namespace, NOT nil — the convention every other
  ;; backend follows (stp returns ""), and the first differential run
  ;; failed 2,468 of 2,491 files on exactly this before comparing
  ;; anything real. A backend's job is the protocol's dialect, not a
  ;; prettier one.
  (sn-uri n))

(defmethod qualified-name ((n slice-node))
  ;; The prefix was decoded per CALL before names were interned — a
  ;; displaced array plus a UTF-8 decode on every qualified-name of a
  ;; prefixed node, cached nowhere. It is now the same table lookup as
  ;; the local name; only the concatenation remains.
  (let ((prefix (sn-prefix n)))
    (if (zerop (length prefix))
        (sn-local n)
        (concatenate 'string prefix ":" (sn-local n)))))

(defmethod parent-node ((n slice-node))
  (let ((p (sd-parent (sn-document n) (sn-index n))))
    (if (= p -1) nil (scaffold-node (sn-document n) p))))

(defmethod child-nodes ((n slice-node))
  (let ((doc (sn-document n))
        (out '()))
    (loop for c = (sd-first-child doc (sn-index n))
            then (sd-next-sibling doc c)
          while (/= c -1)
          do (push (scaffold-node doc c) out))
    (nreverse out)))

(defmethod element-children ((n slice-node))
  "The element children by their records' kinds: the default asks CHILD-NODES
   and drops every other child's wrapper (SLICE-AXIS-NODES, internal record of 2026-12-07 R6)."
  (slice-axis-nodes n :element-children))

(defmethod attributes ((n slice-node))
  (let* ((doc (sn-document n)) (i (sn-index n))
         (count (sd-attr-count doc i)))
    (loop for a from (1+ i) to (+ i count)
          collect (scaffold-node doc a))))

(defun %slice-text-content (doc from end)
  "Concatenated text of the descendant range (FROM, END).

   ONE PASS. A measure-then-fill version was written and MEASURED, and
   it was 50% SLOWER — cold 17ms to 25ms, warm 14ms to 22ms sweeping
   every element of the benchmark document. The reason is worth keeping:
   STRING-VALUE on an ancestor already scans its whole subtree, and
   88,563 elements each scanning their own range is the dominant cost.
   A sizing pass DOUBLES exactly that, and the single allocation it
   buys does not come close to paying for it. Contiguity makes the walk
   cheap; it does not make a second walk free.

   What does pay is not asking for a WRAPPER per text record. The
   previous version called SCAFFOLD-NODE on every text descendant —
   allocating a slice-node, and writing it into the wrappers cache —
   only to read a slice back out of the same document. SD-CONTENT-AT
   goes by index.

   Nor a STREAM (internal record of 2026-12-01 R3): the walk keeps the text records' own
   strings (SD-CONTENT-AT's, cached on the document) and their summed
   length, and the answer is one string of that length filled from them —
   no string output stream, its buffers and the copy GET-OUTPUT-STREAM-STRING
   makes of them (about 30% of XT-Speedo xmark-q14-4's transform,
   internal record of 2026-12-01 F6). Still one walk of the range; the kinds column read
   through its data vector, as SLICE-MATCHING-DESCENDANTS reads it."
  (let ((kinds (sd-kinds doc))
        (ids (sd-type-ids doc)))
    ;; the copy asked for first, by a measuring pass made only while a
    ;; ledger is kept (internal record of 2026-11-22; the port's `a node's string value')
    (meter-ask (* 4 (loop for k of-type fixnum from from below end
                          when (and (= (aref kinds k) +kind-text+)
                                    (not (and ids (= (aref ids k) +insignificant-whitespace-type-id+))))
                            sum (length (sd-content-at doc k))))
               "a node's string value")
    (let ((parts '())
          (total 0))
      (declare (fixnum total))
      (host:with-array-data ((kinds kinds) (kinds-start) (kinds-end))
        (declare (ignore kinds-end) (type octets kinds))
        (assert (zerop kinds-start))
        (loop for k of-type fixnum from from below end
              when (and (= (aref kinds k) +kind-text+)
                        (not (and ids (= (aref ids k) +insignificant-whitespace-type-id+))))
                do (let ((s (sd-content-at doc k)))
                     (incf total (length s))
                     (push s parts))))
      ;; PARTS is last-first: fill from the end
      (let ((out (make-string total))
            (pos total))
        (declare (fixnum pos))
        (dolist (s parts out)
          (decf pos (length s))
          (replace out s :start1 pos))))))

(defmethod string-value ((n slice-node))
  (let* ((doc (sn-document n)) (i (sn-index n))
         (kind (aref (sd-kinds doc) i)))
    (if (or (= kind +kind-document+) (= kind +kind-element+))
        (let ((from (+ i 1 (sd-attr-count doc i)))
              (end (sn-subtree-end n)))
          ;; The commonest element by far — <initial>12.5</initial> —
          ;; has exactly one text child. Its string value is that
          ;; record's own string; the general range walk built it
          ;; through a string-output-stream every time (7.6% of the
          ;; xmark-q11 profile under numeric comparison, 2026-08-18).
          ;; Excluded when that one child is marked insignificant
          ;; (schema-aware arc 6d) — falls through to the range walk,
          ;; which already skips it and correctly answers "".
          (if (and (= end (1+ from))
                   (= (aref (sd-kinds doc) from) +kind-text+)
                   (let ((ids (sd-type-ids doc)))
                     (not (and ids (= (aref ids from)
                                      +insignificant-whitespace-type-id+)))))
              (sd-content-at doc from)
              (%slice-text-content doc from end)))
        (sn-content n))))

(defmethod document-element ((n slice-node))
  (let ((doc (sn-document n)))
    (loop for c = (sd-first-child doc 0)
            then (sd-next-sibling doc c)
          while (/= c -1)
          when (= (aref (sd-kinds doc) c) 1)
            return (scaffold-node doc c))))

(defun %scaffold-nearest-declaring (doc index)
  "The nearest ancestor-or-self of record INDEX that declares a
   namespace, or -1. An integer walk up the parents column with one
   EQL hash probe per step — depth-bounded, allocation-free."
  (let ((declarations (sd-ns-declarations doc)))
    (loop for probe of-type fixnum = index then (sd-parent doc probe)
          while (/= probe -1)
          when (gethash probe declarations) return probe
          finally (return -1))))

(defun %prefix-undeclaration-p (pair)
  "Is PAIR (prefix . uri) a prefixed undeclaration, xmlns:p=\"\"? The
   default's (\"\" . \"\") is not one: it stays, as it always has."
  (and (plusp (length (car pair))) (zerop (length (cdr pair)))))

(defun scaffold-resolve-scopes (doc)
  "Fill SD-NS-SCOPES: for every declaring record, in document order so
   ancestors resolve first, its in-scope list = own declarations then
   the nearest declaring ancestor's scope minus the prefixes shadowed.
   The order is exactly what the per-call walk produced before this
   table existed (nearest first, first occurrence of a prefix wins), so
   no consumer sees a different list — only the same list object again."
  (let* ((declarations (sd-ns-declarations doc))
         (scopes (sd-ns-scopes doc))
         (keys (sort (loop for k being the hash-keys of declarations collect k)
                     #'<)))
    (clrhash scopes)
    (dolist (record keys)
      (let* ((own (gethash record declarations))
             (parent (sd-parent doc record))
             (above (if (= parent -1) -1 (%scaffold-nearest-declaring doc parent)))
             (inherited (if (= above -1) '() (gethash above scopes))))
        (setf (gethash record scopes)
              ;; a prefix UNDECLARED here (xmlns:p="", XML Names 1.1
              ;; §6.1, admitted in a 1.1 document) shadows the inherited
              ;; binding and is itself no binding: no namespace node
              (remove-if #'%prefix-undeclaration-p
                         (append own
                                 (remove-if (lambda (pair)
                                              (assoc (car pair) own :test #'string=))
                                            inherited))))))
    scopes))

(defmethod in-scope-namespace-bindings ((n slice-node))
  "The SHARED scope list of the nearest declaring ancestor-or-self —
   see SD-NS-SCOPES. Callers must treat it as immutable; every one in
   the engine reads it, and PB-DECLARE-NAMESPACES stores it directly,
   which is the point."
  (let* ((doc (sn-document n))
         (declaring (%scaffold-nearest-declaring doc (sn-index n))))
    (if (= declaring -1)
        '()
        (gethash declaring (sd-ns-scopes doc)))))

(defmethod namespace-uri-for-prefix ((n slice-node) prefix)
  "The generic's raw answer over the shared scope list: the nearest
   declaration, else \"\" for the default prefix and the XML and xmlns
   namespaces for xml and xmlns (RAW-NAMESPACE-URI-FOR-PREFIX). The ASSOC
   alone answered NIL for those three until internal record of 2026-11-10."
  (raw-namespace-uri-for-prefix prefix (in-scope-namespace-bindings n)))

;;; ------------------------------------------------------------------
;;; Type annotations (schema-aware slice 1)

(defmethod type-annotation ((n slice-node))
  (let* ((doc (sn-document n))
         (ids (sd-type-ids doc)))
    (or (when ids
          (let ((id (aref ids (sn-index n))))
            (when (plusp id) (aref (sd-type-names doc) id))))
        (default-type-annotation n))))

(defmethod typed-value-of ((n slice-node))
  (or (annotation-typed-value n) (call-next-method)))

(defun annotate-slice-node (node uri local)
  "Stamp NODE's record with the type named URI/LOCAL, allocating the
   column on first use. The validator's write port; nothing else
   writes here."
  (let* ((doc (sn-document node))
         (count (fill-pointer (sd-kinds doc))))
    (unless (sd-type-ids doc)
      (setf (sd-type-ids doc)
            (make-array count :element-type '(signed-byte 32)
                              :initial-element 0)))
    (setf (aref (sd-type-ids doc) (sn-index node))
          (intern-type-name (sd-type-names doc) (sd-type-name-ids doc)
                            uri local))))

(defun %typed-value-table ()
  "Scaffold document -> (TYPE-IDS . VALUES): the typed values a schema-compiled validation made
   (internal record of 2026-11-30, XSD:SCHEMA-COMPILED-VALIDATE), VALUES one entry per record, :NO-TYPED-VALUE where none
   was kept. Weak on the document; an entry stands only while TYPE-IDS is still the document's
   annotation column (a stripped copy has another). Not a slot of SCAFFOLD-DOCUMENT: its slot list is
   churning (decisions of 2026-11-20, 2026-11-20)."
  (load-time-value (host:make-hash-table* :test 'eq :weakness :key :synchronized t)))

(defun keep-typed-values (doc values)
  "VALUES (a simple vector, one entry per record of DOC, :NO-TYPED-VALUE where none) kept as DOC's
   typed values against its annotation column as it stands — written after the annotations."
  (setf (gethash doc (%typed-value-table)) (cons (sd-type-ids doc) values)))

(defun forget-typed-values (doc)
  "DOC's kept typed values dropped: a validation is about to annotate it afresh."
  (remhash doc (%typed-value-table)))

(defun kept-typed-value (node)
  "The typed value a schema-compiled validation kept for NODE (KEEP-TYPED-VALUES), or NIL: NODE is
   not a scaffold's, its document is unannotated or kept none, its annotation column has been
   replaced since, or none was kept for its record. Asks the table only while it holds a document:
   its lock cost every validated node's atomization 5% when nothing was ever kept (internal record of 2026-11-30 S2,
   big-transactions and iTunes)."
  (when (and (slice-node-p node) (plusp (hash-table-count (%typed-value-table))))
    (let* ((doc (sn-document node)) (ids (sd-type-ids doc)))
      (when ids
        (let ((entry (gethash doc (%typed-value-table))))
          (when (and entry (eq (car entry) ids))
            (let ((v (svref (cdr entry) (sn-index node))))
              (if (eq v :no-typed-value) nil v))))))))

(defmethod node-id-kind ((n slice-node))
  (let ((ids (sd-type-ids (sn-document n))))
    (when (and ids (< (sn-index n) (length ids)))
      (case (aref ids (sn-index n))
        (#.+is-id-type-id+ :id)
        (#.+is-idrefs-type-id+ :idref)
        (t nil)))))

(defmethod strip-input-annotations ((node slice-node))
  "The slice mirror of the piece method: the document node's record
   over a copy carrying the stripped column."
  (let* ((doc (sn-document node))
         (ids (sd-type-ids doc)))
    (if (null ids)
        node
        (let ((copy (copy-structure doc)))
          ;; A fresh wrappers cache, as in the piece method: the cached
          ;; slice-nodes point at the original document.
          (setf (sd-type-ids copy) (%strip-annotation-column ids (sd-type-names doc)
                                                          ;; a node of DOC, the typed original
                                                          (lambda (index) (scaffold-node doc index)))
                (sd-wrappers copy) (scaffold-wrapper-cache (length (sd-wrappers doc)))
                (sd-document-node copy) nil)
          ;; a new document node: the side tables keyed on the old one
          ;; follow it (internal record of 2026-12-07, internal record of 2026-12-07 F3)
          (carry-stripped-document-properties node (scaffold-node copy (sn-index node)))))))

(defun mark-slice-node-id-kind (node kind)
  "The slice mirror of MARK-PIECE-NODE-ID-KIND."
  (let* ((doc (sn-document node))
         (count (fill-pointer (sd-kinds doc))))
    (unless (sd-type-ids doc)
      (setf (sd-type-ids doc)
            (make-array count :element-type '(signed-byte 32)
                              :initial-element 0)))
    (setf (aref (sd-type-ids doc) (sn-index node))
          (ecase kind (:id +is-id-type-id+) (:idref +is-idrefs-type-id+)))))

(defvar *dtd-id-declarations-sink* nil
  "NIL, or a function SCAFFOLD-SCAN calls, once its tree is built, with the
   scan's ATTLIST kinds ((element-name attribute-name kind) ...), newest
   first, as %MARK-DTD-ID-ATTRIBUTES receives them. Bound by the stream
   door's prolog read (%STREAM-PROLOG-UNPARSED-ENTITIES), which scans the
   DOCTYPE before the first start tag and keeps them for the streamed
   attributes (internal record of 2026-12-08); NIL everywhere else, a null test per scan.")

(defun %offer-dtd-id-declarations (declarations)
  "Hand DECLARATIONS, a finished scan's ATTLIST kinds, to
   *DTD-ID-DECLARATIONS-SINK* when one is bound. Its own function so the
   test is not a branch of SCAFFOLD-SCAN, whose CC is at its ceiling."
  (when *dtd-id-declarations-sink*
    (funcall *dtd-id-declarations-sink* declarations)))

(defun dtd-declared-id-kind (ordered element-name attribute-name)
  "The is-id / is-idrefs kind — :ID, :IDREF or NIL — the DTD gives the
   attribute ATTRIBUTE-NAME of an element ELEMENT-NAME (both qualified names
   as written: a DTD is not namespace-aware). ORDERED is the scan's
   ((element-name attribute-name kind) ...) for every AttDef, OLDEST FIRST:
   XML 1.0 §3.3, \"the first declaration is binding\", so a first
   declaration of kind NIL (CDATA, say) leaves the attribute unmarked
   whatever follows — SaxonJ-HE 13.0's answer.
   spec:xslt-30#id-in-data-model “4.5”: `Attributes with a DTD-derived type
   of ID, IDREF, or IDREFS will be marked in the XDM tree as having the
   is-id or is-idrefs properties.' The ONE rule: the tree route
   (%MARK-DTD-ID-ATTRIBUTES) and a streamed attribute (%STREAM-ATTRIBUTE-ID-KIND,
   internal record of 2026-12-08) both ask it."
  (let ((decl (find-if (lambda (d)
                         (and (string= (first d) element-name)
                              (string= (second d) attribute-name)))
                       ordered)))
    (and decl (third decl))))

(defun %mark-dtd-id-attributes (doc declarations)
  "Mark every attribute DECLARATIONS types — ((element-name attribute-name
   kind) ...) for EVERY AttDef, KIND :id / :idref / NIL, both names as
   WRITTEN in the internal subset, since a DTD is not namespace-aware —
   with its KIND through MARK-SLICE-NODE-ID-KIND, the carrier fn:id and
   fn:idref already read first (NODE-ID-KIND, before any schema
   annotation). Each attribute is decided by DTD-DECLARED-ID-KIND, the rule
   a streamed attribute is decided by too (internal record of 2026-12-08). A no-op for every
   document whose DTD declares no ID type — nearly all of them."
  (when (some #'third declarations)
    (let ((ordered (reverse declarations)))
      (labels ((walk (node)
                 (when (eq (node-type node) :element)
                   (let ((element-name (qualified-name node)))
                     (dolist (attr (attributes node))
                       (let ((kind (dtd-declared-id-kind ordered element-name (qualified-name attr))))
                         (when kind
                           (mark-slice-node-id-kind attr kind))))))
                 (dolist (c (child-nodes node)) (walk c))))
        (walk (scaffold-node doc 0))))))

(defun mark-slice-node-insignificant (node)
  "Stamp NODE's record with +INSIGNIFICANT-WHITESPACE-TYPE-ID+ — the
   validator's write port for PSVI whitespace stripping, allocating
   the column on first use exactly like ANNOTATE-SLICE-NODE (the
   SAME column; see that constant's docstring for why one column
   safely serves both writers)."
  (let* ((doc (sn-document node))
         (count (fill-pointer (sd-kinds doc))))
    (unless (sd-type-ids doc)
      (setf (sd-type-ids doc)
            (make-array count :element-type '(signed-byte 32)
                              :initial-element 0)))
    (setf (aref (sd-type-ids doc) (sn-index node))
          +insignificant-whitespace-type-id+)))

(defun slice-node-insignificant-p (node)
  "Is NODE a whitespace text node MARK-SLICE-NODE-INSIGNIFICANT stamped —
   one PSVI construction empties (XDM 3.1 const-psvi-text)? Bounds-checked
   like %PN-INSIGNIFICANT-P: the column may be absent or shorter."
  (let ((ids (sd-type-ids (sn-document node)))
        (i (sn-index node)))
    (and ids (< i (length ids))
         (= (aref ids i) +insignificant-whitespace-type-id+))))

(defun intern-type-name (table ids uri local)
  "One table entry per DISTINCT type name; returns its id."
  (let ((key (cons (or uri "") (or local ""))))
    (or (gethash key ids)
        (progn (vector-push-extend key table)
               (setf (gethash key ids)
                     (1- (fill-pointer table)))))))

;;; ------------------------------------------------------------------
;;; The scanner

(define-condition scaffold-error (error)
  ((message :initarg :message :reader scaffold-error-message)
   (position :initarg :position :reader scaffold-error-position)
   ;; What was being read, when the caller handed over something
   ;; nameable. A byte offset alone identifies a defect but not a
   ;; DOCUMENT, and the scanner is fed from a corpus walk as often as
   ;; from one hand-written string: "no document element at byte 0",
   ;; nineteen times, names nothing. NIL for string and octet input,
   ;; which have no name to give.
   (source :initarg :source :initform nil :reader scaffold-error-source)
   ;; Which rule refused, for a caller that must answer in ITS OWN
   ;; vocabulary: a query document's bad character reference is XQST0090
   ;; to the XQueryX front end, not a parse failure. NIL when no rule
   ;; has named itself; :CHAR-REFERENCE from %REQUIRE-XML-1.0-CHAR.
   (kind :initarg :kind :initform nil :accessor scaffold-error-kind))
  (:report (lambda (c s)
             (format s "scaffold: ~A at byte ~D~@[ of ~A~]"
                     (scaffold-error-message c) (scaffold-error-position c)
                     (scaffold-error-source c)))))

(define-condition scaffold-window-indexed (scaffold-error)
  ()
  (:default-initargs
   :position 0
   :message "a WINDOW (an OCTET-WINDOW) cannot be scanned with indexing: the scan keeps only its last window, so the document record it would build is that window's tree, not the document's — scan a windowed source with :INDEX-P NIL and a HANDLER (the stream producer), or the whole source without a window")
  (:documentation
   "SCAFFOLD-PARSE was given a WINDOW together with :INDEX-P true. A
    windowed scan refills one buffer and keeps only its last window
    (SCAFFOLD-SCAN), so an index built over it named the last window's
    names and text and lost the rest (internal record of 2026-11-14 S1: `<w><z>zzzz</z>…', its
    first window gone) — a tree that is never right. The only windowed
    caller, the stream producer, indexes nothing. Refused before any scan
    (internal record of 2026-11-15, decision of 2026-11-14; internal record of 2026-11-14 R4 / QUESTIONS Q3)."))

(defun %read-file-octets (path)
  "The octets of the file PATH, whole, as SCAFFOLD-PARSE's pathname door
   reads them.

   BY THE SYSTEM CALLS THEMSELVES (internal record of 2026-12-01 R6, decision of 2026-12-01): open,
   fstat, read into the octet vector, close. A Lisp stream (WITH-OPEN-FILE,
   FILE-LENGTH, READ-SEQUENCE) cost a 45-octet document about 25,000 of its
   290,000 instructions over the same calls — 8% of a tiny parse, a fixed
   cost of every parse of a file (internal record of 2026-12-01 S1). Anything else takes the
   stream's path, so its refusal is the one it always was: a wild or
   logical pathname, a name the system cannot open, what is not a regular
   file (a directory opens; FSTAT says what it is), a read that comes up
   short."
  (flet ((by-stream ()
           (with-open-file (in path :element-type '(unsigned-byte 8))
             (let ((buffer (make-array (file-length in) :element-type '(unsigned-byte 8))))
               (read-sequence buffer in)
               buffer))))
    (let ((name (and (not (wild-pathname-p path))
                     (not (typep path 'logical-pathname))
                     (ignore-errors (host:native-namestring (merge-pathnames path) :as-file t)))))
      (or (and name
               (let ((fd (host:unix-open name host:o_rdonly 0)))
                 (when fd
                   (unwind-protect
                        (multiple-value-bind (ok dev ino mode nlink uid gid rdev size)
                            (host:unix-fstat fd)
                          (declare (ignore dev ino nlink uid gid rdev))
                          (when (and ok (= (logand mode host:s-ifmt) host:s-ifreg))
                            (let ((buffer (make-array size :element-type '(unsigned-byte 8)))
                                  (got 0))
                              (declare (type fixnum got))
                              (host:with-pinned-objects (buffer)
                                (loop while (< got size)
                                      do (let ((k (host:unix-read fd (host:sap+ (host:vector-sap buffer) got)
                                                                     (- size got))))
                                           (if (and k (plusp k)) (incf got k) (return)))))
                              (and (= got size) buffer))))
                     (host:unix-close fd)))))
          (by-stream)))))

(defun scaffold-parse (input &key strip-whitespace-only-text handler (index-p t) symbols location prepared window)
  "Parse INPUT (string, octet vector, or pathname) into a scaffold,
   returning the DOCUMENT slice-node. One pass; entities decoded at
   scan into the side buffer; namespaces resolved at scan against a
   scope stack; well-formedness checked. The DTD internal subset is
   read as XML 1.0 §5.1 asks of a non-validating processor: general
   entities expanded, ATTLIST defaults supplied (see SCAFFOLD-SCAN's
   SCAN-ATTLIST-DECL). A local external subset and parameter entities are
   read too, by rewriting the DOCTYPE before the scan (dtd.lisp); one
   that cannot be read leaves the old posture — its entities and defaults
   refused by name rather than misread.

   Under a *DTD-VALIDATION-SINK* (and no HANDLER) the parse is
   PARSE-VALIDATING-DTD's, which judges the document as it builds it.

   A WINDOW with :INDEX-P true is refused, SCAFFOLD-WINDOW-INDEXED, before
   anything is read: a windowed scan keeps only its last window, so its
   index would be that window's tree (internal record of 2026-11-15, decision of 2026-11-14). The
   technique, its prior art and its measurement:
   spec:doc-source-tree#columns (implements) “A document is columns over its octets”."
  (when (and window index-p)
    (error 'scaffold-window-indexed :source location))
  (let ((sink *dtd-validation-sink*))
    (when (and sink (null handler))
      (let ((*dtd-validation-sink* nil))
        (multiple-value-bind (doc findings)
            (parse-validating-dtd input :location location :index-p index-p :symbols symbols
                                        :strip-whitespace-only-text strip-whitespace-only-text)
          (funcall sink findings)
          (return-from scaffold-parse doc)))))
  (let ((bytes (etypecase input
                 ;; A string's declared encoding has no meaning (F&O 3.1
                 ;; §14.7.1): its UTF-8, the declaration rewritten to say
                 ;; so, a surrogate refused — STRING-DOCUMENT-OCTETS, the
                 ;; one place every string door makes its octets (internal record of 2026-11-15).
                 (string (string-document-octets input))
                 ((vector (unsigned-byte 8)) (coerce input 'octets))
                 ;; by the system calls, not a stream (%READ-FILE-OCTETS, internal record of 2026-12-01 R6)
                 (pathname (%read-file-octets input)))))
    ;; Only the pathname branch has a name worth carrying; a string or
    ;; octet vector arrived from somewhere this function cannot see —
    ;; unless the caller says where (LOCATION), so its DTD's external
    ;; identifiers resolve.
    (let ((source (or (when (pathnamep input) input)
                      (and location (pathname location)))))
      ;; UTF-8, the DOCTYPE made whole, XML 1.1's document-wide rules:
      ;; %PREPARE-DOCUMENT-OCTETS, the pipeline the streamed reader runs too.
      ;; Around the scan, the one place a supplied undeclared reference is
      ;; reported: once per document (CALL-NOTING-UNDECLARED-ENTITIES).
      ;; PREPARED: octets the caller has already prepared (a stream's door,
      ;; OPEN-STREAM-DOCUMENT), which are not prepared again — nor, under
      ;; validation, their DTD rewrite recorded into a *DTD-MODEL* a second
      ;; time. Two closures, not one
      ;; that tests PREPARED: capturing it made every parse's closure a word
      ;; larger, 16 bytes a parse for an option one caller uses.
      ;; WINDOW (an OCTET-WINDOW, PREPARED octets its head): the scan
      ;; refills from it — a bounded stream's door (G1, 2026-10-21).
      ;; At *SAFETY* 2 the tree's size contract is checked on the way out
      ;; (CHECK-PARSED-SIZE-CONTRACT, size-contracts.lisp).
      (check-parsed-size-contract
       (call-noting-undeclared-entities
        (if prepared
            (lambda ()
              (scaffold-scan bytes strip-whitespace-only-text source handler index-p symbols
                             window))
            (lambda ()
              (scaffold-scan (%prepare-document-octets bytes source)
                             strip-whitespace-only-text source handler index-p symbols)))
        source)
       handler window))))

(defun %declared-encoding (bytes)
  "The encoding named in the XML declaration at the start of BYTES,
   downcased, or NIL — read by READ-XML-DECLARATION, the reader the scanner
   reads the declaration with.

   Until X46 (2026-10-17) this searched the first 200 bytes, as Latin-1,
   for the text `encoding=' after a bare `<?xml'. XML 1.0 §2.3 has
   `Eq ::= S? '=' S?', so `encoding = \"ISO-8859-1\"' was not found and the
   document was decoded as UTF-8 (and with a space after `=' the quote was
   read as the value); and `<?xml-stylesheet … encoding=\"…\"?>' is a PI,
   not the declaration. The scoping that commit 2026-08-19 added (XSLT30
   regex-019: only inside the declaration, every read bounded) is the
   reader's own: it reads only the declaration, and refuses rather than
   reads past it."
  (let ((value (xml-declaration-value bytes "encoding")))
    (and value (string-downcase value))))

(define-condition xml-version-violation (scaffold-error) ()
  (:documentation
   "A rule XML 1.1 makes fatal ACROSS entities (§4.3.4: \"the rules of XML
    1.1 are applied to the entire document\") broken by an external entity
    or subset: a later version than the document's, or a RestrictedChar
    written literally under a 1.1 document. A SCAFFOLD-ERROR like any
    other, but a distinct type because the DTD rewrite (dtd.lisp) treats
    any other failure to read an external subset as \"not rewritten\" and
    falls back to the unread posture — which here would turn a fatal error
    into an accepted document."))

(defun %declared-xml-version (bytes)
  "(values VERSION END): the VersionNum written in the XML declaration (or,
   for an external entity, the text declaration) at the start of BYTES —
   after an optional UTF-8 byte-order mark — as a string, or NIL when there
   is no declaration or it gives no version; END the octet offset just past
   the declaration, or NIL.

   ONE READER for both: a document's version (%DOCUMENT-XML-VERSION) and an
   external entity's (%READ-EXTERNAL-TEXT, XML 1.1 §4.3.4) are the same
   pseudo-attribute of the same `<?xml ... ?>' shape. Only located here:
   the grammar of the declaration is %SCAN-XML-DECLARATION's.

   Reads the octets in place through READ-XML-DECLARATION, the reader the
   scanner reads the declaration with (X46, 2026-10-17): it searched for
   `version' anywhere before `?>' within 200 bytes, a second grammar; and
   allocates only the pseudo-attribute strings."
  (declare (type octets bytes))
  (let* ((n (length bytes))
         (start (if (and (>= n 3) (= (aref bytes 0) #xEF) (= (aref bytes 1) #xBB) (= (aref bytes 2) #xBF))
                    3 0)))
    (multiple-value-bind (pairs next) (read-xml-declaration bytes start n)
      (when next
        (values (cdr (assoc "version" pairs :test #'string=)) next)))))

(defun %document-xml-version (bytes)
  "THE DOOR for a document's XML version: \"1.1\" when the XML declaration
   of BYTES (UTF-8) says version 1.1, else \"1.0\" — and, second value, the
   octet offset past that declaration.

   XML 1.1 §4.3.4: \"The version declaration appearing in the document
   entity determines the version of the document as a whole\" and \"If an
   entity (including the document entity) is not labeled with a version
   number, it is treated as if labeled as version 1.0.\" A VersionNum of
   1.x other than 1.1 is a 1.0 document to this processor (XML 1.0 §2.8's
   VersionNum ::= '1.' [0-9]+). Every rule that differs by version asks
   *SCAN-XML-VERSION*, which is bound from here and nowhere else."
  (multiple-value-bind (version end) (%declared-xml-version bytes)
    (values (if (equal version "1.1") "1.1" "1.0") end)))

(defun %require-xml-1.1-unrestricted (bytes start source &optional (condition 'scaffold-error))
  "Refuse BYTES (UTF-8) from START on if any RestrictedChar is written in
   them LITERALLY; otherwise return the offset of the first NEL or LINE
   SEPARATOR from START (a line end by XML 1.1 §2.11), or NIL. For an XML 1.1
   document and every entity it reads — 1.0 never asks.

     [1]  document ::= ( prolog element Misc* ) - ( Char* RestrictedChar Char* )
     [2a] RestrictedChar ::= [#x1-#x8] | [#xB-#xC] | [#xE-#x1F] | [#x7F-#x84] | [#x86-#x9F]

   (XML 1.1 §2.1, §2.2; [78] extParsedEnt the same for an external parsed
   entity.) A character REFERENCE to one is how 1.1 admits it — the scanner
   resolves those after this pass, which sees only literal octets: one
   below #x20 other than tab, LF and CR; DEL (7F); or C2 80-84 / C2 86-9F
   (#x85, NEL, is a line end — XML 1.1 §2.11 — not restricted). CONDITION is the
   type signalled: XML-VERSION-VIOLATION for an external entity, so the DTD
   rewrite does not mistake it for an unreadable subset.

   ONE PASS for both 1.1 rules that look at every octet, typed: measured on
   the perf ratchet's xmark-shaped document as 1.1, two generic passes cost
   10% over the line-end search alone (2026-10-15)."
  (declare (type octets bytes) (type fixnum start) (optimize speed))
  (let ((n (length bytes)) (first nil))
    (declare (type fixnum n))
    (flet ((refuse (k code)
             (error condition
                    :message (format nil "character #x~2,'0X written literally — a RestrictedChar, which an XML 1.1 document may contain only as a character reference (XML 1.1 §2.2)"
                                     code)
                    :position k :source source)))
      (loop for k of-type fixnum from start below n
            for b of-type (unsigned-byte 8) = (aref bytes k)
            do (cond ((< b #x20)
                      (unless (or (= b #x09) (= b #x0A) (= b #x0D)) (refuse k b)))
                     ((= b #x7F) (refuse k b))
                     ((and (= b #xC2) (< (1+ k) n))
                      (let ((c (aref bytes (1+ k))))
                        (cond ((= c #x85) (unless first (setf first k)))
                              ((<= #x80 c #x9F) (refuse k c)))))
                     ((and (= b #xE2) (null first) (< (+ k 2) n)
                           (= (aref bytes (1+ k)) #x80) (= (aref bytes (+ k 2)) #xA8))
                      (setf first k)))))
    first))

(defun %nel-or-ls-length (bytes k)
  "The octet length of the NEL (C2 85) or LINE SEPARATOR (E2 80 A8) at K
   in BYTES, or NIL."
  (cond ((and (= (aref bytes k) #xC2) (< (1+ k) (length bytes))
              (= (aref bytes (1+ k)) #x85))
         2)
        ((and (= (aref bytes k) #xE2) (< (+ k 2) (length bytes))
              (= (aref bytes (1+ k)) #x80) (= (aref bytes (+ k 2)) #xA8))
         3)))

(defun %rewrite-line-ends (bytes first)
  "BYTES copied with each NEL or LS from FIRST on written as one LF octet.

   A CR immediately before a LINE SEPARATOR is ITS OWN line end, not half
   of one: XML 1.1 §2.11 pairs CR only with LF and with NEL (\"the two-
   character sequence #xD #x85\"), and makes \"any #xD character that is
   not immediately followed by #xA or #x85\" a line end alone. So CR LS is
   TWO line feeds, and the CR is written as LF here — left as CR, it would
   meet the LS's LF and the scanner would read CR LF as one (eduni rmt-029,
   2026-10-15). CR NEL stays CR LF, which the scanner reads as one."
  (let ((out (make-array (length bytes) :element-type '(unsigned-byte 8) :fill-pointer 0)))
    (loop with k = 0
          while (< k (length bytes))
          do (let ((len (and (>= k first) (%nel-or-ls-length bytes k))))
               (cond ((null len) (vector-push (aref bytes k) out) (incf k))
                     (t (when (and (= len 3) (plusp (fill-pointer out))
                                   (= (aref out (1- (fill-pointer out))) #x0D))
                          (setf (aref out (1- (fill-pointer out))) #x0A))
                        (vector-push #x0A out) (incf k len)))))
    (coerce out 'octets)))

(defun %line-end-in-unread-declaration (bytes)
  "The offset of the first NEL (octets C2 85) or LINE SEPARATOR (E2 80 A8)
   inside an XML declaration at the start of BYTES that READ-XML-DECLARATION
   cannot read — or NIL. Either is fatal there whatever the version: XML 1.1
   §2.11 makes NEL and LS `a fatal error ... within the XML declaration',
   and in XML 1.0 neither is S (§2.8's VersionInfo ::= S 'version' Eq …).
   Since X46 the version is read only by the grammar, so a declaration a
   NEL breaks has no version to read; this keeps §2.11's reason for it."
  (let* ((n (length bytes))
         (start (if (and (>= n 3) (= (aref bytes 0) #xEF) (= (aref bytes 1) #xBB) (= (aref bytes 2) #xBF)) 3 0)))
    (when (and (%xml-declaration-at-p bytes start n) (null (read-xml-declaration bytes start n)))
      (let ((end (or (loop for k from start below (1- n)
                           when (and (= (aref bytes k) 63) (= (aref bytes (1+ k)) 62)) return k)
                     n)))
        (loop for k from start below end
              when (or (and (= (aref bytes k) #xC2) (< (1+ k) n) (= (aref bytes (1+ k)) #x85))
                       (and (= (aref bytes k) #xE2) (< (+ k 2) n) (= (aref bytes (1+ k)) #x80)
                            (= (aref bytes (+ k 2)) #xA8)))
                return k)))))

(defun %xml-1.1-line-ends (bytes &optional source)
  "BYTES (UTF-8, the document entity as written, before the DTD rewrite) read
   by XML 1.1's two document-wide rules when %DOCUMENT-XML-VERSION says
   1.1; otherwise BYTES itself, untouched — a 1.0 document pays the
   declaration sniff and nothing else.

   XML 1.1 §2.2 / [1]: no RestrictedChar written literally, anywhere — refused
   (%REQUIRE-XML-1.1-UNRESTRICTED). Run first, over the bytes as written.

   XML 1.1 §2.11 adds two line-end characters to 1.0's CR and CRLF: NEL (#x85,
   octets C2 85) and LINE SEPARATOR (#x2028, octets E2 80 A8), and the pair
   CR NEL, each passed to the application as a single LF. Each is rewritten
   here, BEFORE the scan, to the octet 0A (%REWRITE-LINE-ENDS). Only
   LITERAL characters change — a character reference such as &#x85; is not
   a line end and stays what it names. The same section makes NEL and LS a
   fatal error inside the XML declaration itself (they cannot be recognised
   before it has been read); that is refused.

   BEFORE the DTD rewrite (dtd.lisp), which resolves references in entity
   values to characters that must not then read as written; an external
   subset or entity a 1.1 document invokes gets the same rules where it is
   read (%READ-EXTERNAL-TEXT — XML 1.1 §4.3.4: \"the rules of XML 1.1 are applied
   to the entire document\"). A 1.0 document
   is untouched: there NEL and LS are ordinary characters (the
   :FO30-D-PARSE-XML-FRAGMENT-PARSER-VERSION rule's measured row)."
  (multiple-value-bind (version decl-end) (%document-xml-version bytes)
    (if (string/= version "1.1")
        ;; a declaration a NEL or LS breaks reads as no declaration at all
        ;; (X46: the version is the grammar's); refused here with its reason
        (let ((at (%line-end-in-unread-declaration bytes)))
          (if at
              (error 'scaffold-error
                     :message "NEL or LINE SEPARATOR inside the XML declaration (XML 1.1 §2.11; in XML 1.0 neither is white space, §2.8)"
                     :position at)
              bytes))
        ;; one pass: RestrictedChars refused, the first NEL / LS found
        (let ((first (%require-xml-1.1-unrestricted bytes 0 source)))
          (cond ((null first) bytes)
                ((< first decl-end)
                 (error 'scaffold-error
                        :message "NEL or LINE SEPARATOR inside the XML declaration (XML 1.1 §2.11)"
                        :position first))
                (t (%rewrite-line-ends bytes first)))))))

(declaim (inline %utf8-lead %utf8-sequence-end %utf8-noncharacter))

(defun %utf8-lead (b)
  "Unicode's Table 3-7 row for lead byte B: (values LENGTH LO HI) — the
   sequence's length in bytes and the range its SECOND byte must fall in
   (every later byte is #x80-#xBF). LENGTH 0: B starts no well-formed
   sequence (#x80-#xC1 and #xF5-#xFF). The narrowed second-byte ranges
   are what exclude overlongs (E0, F0), encoded surrogates (ED) and code
   points past U+10FFFF (F4)."
  (declare (type (unsigned-byte 8) b))
  (cond ((<= #xC2 b #xDF) (values 2 #x80 #xBF))
        ((= b #xE0) (values 3 #xA0 #xBF))
        ((= b #xED) (values 3 #x80 #x9F))
        ((<= #xE1 b #xEF) (values 3 #x80 #xBF))
        ((= b #xF0) (values 4 #x90 #xBF))
        ((= b #xF4) (values 4 #x80 #x8F))
        ((<= #xF1 b #xF3) (values 4 #x80 #xBF))
        (t (values 0 0 0))))

(defun %utf8-sequence-end (bytes i n)
  "The index just past the well-formed UTF-8 sequence starting at I in
   BYTES (of length N), or NIL when none starts there — a bad lead, a
   second byte outside its row's range, a later byte that is not a
   continuation, or a sequence cut off by the end."
  (declare (type octets bytes) (type fixnum i n))
  (multiple-value-bind (len lo hi) (%utf8-lead (aref bytes i))
    (declare (type fixnum len))
    (and (plusp len)
         (<= (+ i len) n)
         (<= lo (aref bytes (+ i 1)) hi)
         (loop for k of-type fixnum from (+ i 2) below (+ i len)
               always (<= #x80 (aref bytes k) #xBF))
         (+ i len))))

(defun %utf8-noncharacter (bytes i)
  "#xFFFE or #xFFFF when the well-formed sequence at I in BYTES encodes
   it (EF BF BE / EF BF BF) — legal UTF-8 but not a Char (XML 1.0 §2.2),
   the only such code points among well-formed sequences — else NIL."
  (declare (type octets bytes) (type fixnum i))
  (and (= (aref bytes i) #xEF)
       (= (aref bytes (+ i 1)) #xBF)
       (case (aref bytes (+ i 2)) (#xBE #xFFFE) (#xBF #xFFFF))))

(defun %require-utf8-chars (bytes source ascii-only)
  "Refuse BYTES unless every non-ASCII sequence in it is legal UTF-8
   and encodes a Char; return BYTES.

     §4.3.3  It is a fatal error ... if an entity ... contains byte
             sequences that are not legal in that encoding.
     §2.2    Char ::= ... | [#x20-#xD7FF] | [#xE000-#xFFFD]
                    | [#x10000-#x10FFFF]

   LEGAL is Unicode's Table 3-7 of well-formed byte sequences, which is
   what rules out overlong forms (C0, C1, E0 80-9F, F0 80-8F), encoded
   surrogates (ED A0-BF) and anything past U+10FFFF (F4 90-, F5-FF) —
   all of which decode to SOMETHING under a lenient decoder. Of the
   legal sequences only U+FFFE and U+FFFF fall outside Char. Bytes below
   #x80 are the scanner's business (%TEXT-CONTROL-CLEAN and kin refuse
   the controls), so they are skipped here. ASCII-ONLY: the declaration
   said US-ASCII, and any byte >= #x80 is outside it.

   ONE PASS AT THE DOOR, before the scan, rather than inside it: the
   scanner never looks at a byte >= #x80 — every markup test is ASCII —
   so there is no existing per-byte test to piggyback on, and a check
   per text byte inside SCAFFOLD-SCAN is what once cost 21% of the scan.
   A separate tight loop whose ASCII path is one comparison per byte is
   the cheaper place. Until 2026-10-02 nothing checked these bytes at
   all: `<a>' FF FE `</a>' parsed, and a bad byte in a NAME escaped as
   SBCL's own decoding error (narrative/scaffold-utf8-door-2026-10).

   The ASCII run between sequences is %FIND-NON-ASCII's (byte-scan.lisp):
   sixteen octets a step where sb-simd loads, one comparison an octet
   otherwise; each sequence it stops at is validated as before
   (narrative scaffold-simd, 2026-10-10)."
  (declare (type octets bytes) (optimize speed))
  (let ((n (length bytes)) (i 0))
    (declare (type fixnum n i))
    (flet ((illegal ()
             (error 'scaffold-error
                    :message (if ascii-only
                                 "byte above #x7F in a document declared US-ASCII (XML 1.0 §4.3.3)"
                                 "byte sequence is not legal UTF-8 (XML 1.0 §4.3.3)")
                    :position i :source source :kind :encoding)))
      (loop
        (setf i (%find-non-ascii bytes i n))
        (when (>= i n) (return bytes))
        (when ascii-only (illegal))
        (let ((end (%utf8-sequence-end bytes i n)))
          (unless end (illegal))
          (let ((nonchar (%utf8-noncharacter bytes i)))
            (when nonchar
              (error 'scaffold-error
                     :message (format nil "character #x~X is not a Char (XML 1.0 §2.2)" nonchar)
                     :position i :source source)))
          (setf i end))))))

(defun %utf16-order (bytes)
  "BYTES's UTF-16 byte order, :LE or :BE, or NIL: by its byte-order mark
   (FF FE, FE FF), else by XML 1.0 Appendix F's autodetection of an
   unmarked document that opens `<?' (3C 00 3F 00, 00 3C 00 3F)."
  (when (>= (length bytes) 2)
    (let ((b0 (aref bytes 0)) (b1 (aref bytes 1)))
      (cond ((and (= b0 #xFF) (= b1 #xFE)) :le)
            ((and (= b0 #xFE) (= b1 #xFF)) :be)
            ((and (>= (length bytes) 4) (= b0 #x3C) (= b1 0) (= (aref bytes 2) #x3F) (= (aref bytes 3) 0)) :le)
            ((and (>= (length bytes) 4) (= b0 0) (= b1 #x3C) (= (aref bytes 2) 0) (= (aref bytes 3) #x3F)) :be)))))

(defun %as-utf8-document (text)
  "TEXT, a decoded document, as UTF-8 octets with its XML declaration's
   encoding (if it names one) rewritten to UTF-8 — the buffer stays
   self-describing (see %TO-UTF8). The one rewrite both transcodes use.

   The declaration is found and its encoding's span read by
   READ-XML-DECLARATION, over the octets: the declaration is ASCII and at
   the start, so its octet offsets are its character offsets. Until X46
   (2026-10-17) this searched for the literal text `encoding=' after a bare
   `<?xml', the defect %DECLARED-ENCODING had."
  (let ((octets (cl-xml-vocabularies/text:encode-string text)))
    (multiple-value-bind (pairs next spans) (read-xml-declaration octets)
      (declare (ignore pairs))
      (let ((span (and next (cdr (assoc "encoding" spans :test #'string=)))))
        (if span
            (concatenate '(simple-array (unsigned-byte 8) (*))
                         (subseq octets 0 (car span))
                         (map '(simple-array (unsigned-byte 8) (*)) #'char-code "UTF-8")
                         (subseq octets (cdr span)))
            octets)))))

(defun string-document-octets (text)
  "TEXT, a document (or entity) given as a Lisp string, as the octets every
   reader of a string reads: UTF-8, with the XML declaration's encoding (if
   it names one) rewritten to UTF-8 (%AS-UTF8-DOCUMENT, the rewrite the
   engine's own transcode makes). THE ONE PLACE A STRING BECOMES OCTETS
   (internal record of 2026-11-15, decision of 2026-11-14): SCAFFOLD-PARSE's string branch, the streamed
   reader's (%STREAM-READ-OCTETS, %STREAM-OPEN-INPUT) and
   XSD:PARSE-TO-SYMBOL-TREE's call it.

   F&O 3.1 §14.7.1 (fn:parse-xml, a Note): `Since the XML document is
   presented to the parser as a string, rather than as a sequence of
   octets, the encoding specified within the XML declaration has no
   meaning. If the XML parser accepts input only in the form of a sequence
   of octets, then the processor must ensure that the string is encoded as
   octets in a way that is consistent with rules used by the XML parser to
   detect the encoding.' Until internal record of 2026-11-15 each door encoded the string as
   UTF-8 and left the declaration as written, so a string declaring
   ISO-8859-1 had its UTF-8 read as Latin-1 (`é' became `Ã©'), and one
   declaring UTF-16 or an encoding the scanner does not read was refused.

   A leading U+FEFF is encoded as the UTF-8 byte-order mark it then is, and
   the declaration after it rewritten, so the two agree (XML 1.0 §4.3.3).
   A Lisp string may hold a surrogate code point, which has no UTF-8
   encoding: SBCL's encoder refused it with its own condition until
   2026-10-02. It is not a Char (XML 1.0 §2.2), refused here at the byte it
   would have started at."
  (let ((bad (position-if (lambda (c) (<= #xD800 (char-code c) #xDFFF)) text)))
    (when bad
      (error 'scaffold-error
             :message (format nil "character #x~X is not a Char (XML 1.0 §2.2)"
                              (char-code (char text bad)))
             :position (length (cl-xml-vocabularies/text:encode-string text :end bad)))))
  (if (and (plusp (length text)) (char= (char text 0) (code-char #xFEFF)))
      (concatenate '(simple-array (unsigned-byte 8) (*))
                   (cl-xml-vocabularies/text:encode-string text :end 1)
                   (%as-utf8-document (subseq text 1)))
      (%as-utf8-document text)))

(defun %require-declared-encoding-agrees (declared detected)
  "Refuse an entity whose byte-order mark or autodetected UTF-16 (DETECTED,
   :UTF-8 or :UTF-16) contradicts the encoding DECLARED in its XML or text
   declaration (downcased, or NIL when none is declared).

   XML 1.0 §4.3.3: \"In the absence of information provided by an
   external transport protocol (e.g. HTTP or MIME), it is a fatal error
   for an entity including an encoding declaration to be presented to
   the XML processor in an encoding other than that named in the
   declaration\". A UTF-8 byte-order mark before `encoding=\"iso-8859-1\"'
   (hst-lhs-007) was read as UTF-8 because the declaration was looked
   for at offset 0 only; UTF-16 declaring `utf-8' (hst-lhs-008) was
   transcoded and its declaration rewritten without being asked."
  (unless (or (null declared)
              (if (eq detected :utf-16)
                  (member declared '("utf-16" "utf-16le" "utf-16be" "iso-10646-ucs-2" "ucs-2")
                          :test #'string=)
                  (member declared '("utf-8" "utf8") :test #'string=)))
    (error 'scaffold-error
           :message (format nil "an entity presented in ~A declares the encoding ~A (XML 1.0 §4.3.3)"
                            (if (eq detected :utf-16) "UTF-16" "UTF-8 (by its byte-order mark)") declared)
           :position 0)))

(defun require-declared-encoding (bytes &optional source)
  "Refuse BYTES, an entity's octets as written, when its declared encoding
   is one the scaffold would refuse it for, with the scaffold's own
   SCAFFOLD-ERROR (SOURCE naming it); else return BYTES. THE SCAFFOLD'S
   JUDGMENT FOR A READER THAT IS NOT THE SCAFFOLD (internal record of 2026-11-16, decision of 2026-11-15):
   XSD:PARSE-TO-SYMBOL-TREE asks it of a file and an octet vector before
   cxml reads them, since cxml read UTF-8 octets declaring UTF-16 or EUC-JP
   as UTF-8.

   XML 1.0 §4.3.3: \"it is a fatal error for an entity including an
   encoding declaration to be presented to the XML processor in an
   encoding other than that named in the declaration\". Judged with the
   scaffold's two checks, not a copy of them: a UTF-8 byte-order mark or
   UTF-16 (%UTF16-ORDER: by its mark, or Appendix F's autodetection)
   against the declaration, %REQUIRE-DECLARED-ENCODING-AGREES, as %TO-UTF8
   asks it; and with neither, the declared name against the names the
   scanner reads, %DECLARED-ENCODING-SUPPORTED-P, refused in
   %SCAN-XML-DECLARATION's words. Only the head is read: the declaration
   is within its first 400 octets."
  (let* ((head (subseq bytes 0 (min 400 (length bytes))))
         (order (%utf16-order head)))
    (cond ((and (>= (length head) 3)
                (= (aref head 0) #xEF) (= (aref head 1) #xBB) (= (aref head 2) #xBF))
           (%require-declared-encoding-agrees (%declared-encoding (subseq head 3)) :utf-8))
          (order
           (let ((text (cl-xml-vocabularies/text:decode-octets
                        head :start (if (member (aref head 0) '(#xFF #xFE)) 2 0)
                             :encoding (if (eq order :le) :utf-16le :utf-16be)
                             :replacement #\?)))
             (%require-declared-encoding-agrees
              (%declared-encoding (cl-xml-vocabularies/text:encode-string
                                   text :encoding :latin-1 :replacement #\?))
              :utf-16)))
          (t
           (let ((declared (%declared-encoding head)))
             (unless (%declared-encoding-supported-p declared)
               (error 'scaffold-error
                      :message (format nil "declared encoding ~A is not supported" declared)
                      :position 0 :source source)))))
    bytes))

(defun transcode-declared-encoding (bytes &optional source)
  "BYTES, an entity's octets as written, judged and read by their declared
   encoding as the scaffold reads them, for a reader that is not the
   scaffold: REQUIRE-DECLARED-ENCODING first (its refusals, SOURCE naming
   the entity), then the scaffold's own decision, %DOCUMENT-ENCODING. An
   entity declaring ISO-8859-1 (or an alias the scanner reads) is decoded as
   Latin-1 and returned as UTF-8 with its declaration rewritten
   (%AS-UTF8-DOCUMENT), as %TO-UTF8 returns it; any other is returned as it
   is, the same vector, for the reader's own decoding (cxml reads UTF-8 and
   UTF-16 itself). THE ONE OWNER beside REQUIRE-DECLARED-ENCODING (internal record of 2026-11-16,
   decision of 2026-11-16): XSD:PARSE-TO-SYMBOL-TREE asks it of a file and an octet
   vector before cxml reads them, since cxml refused UTF-8 octets declaring
   ISO-8859-1 (`Bad nesting') that the scaffold reads as Latin-1 — the
   octets are what the declaration names them (XML 1.0 §4.3.3)."
  (require-declared-encoding bytes source)
  (if (eq (%document-encoding (subseq bytes 0 (min 400 (length bytes)))) :latin-1)
      (%as-utf8-document (cl-xml-vocabularies/text:decode-octets bytes :encoding :latin-1))
      bytes))

(defun %document-encoding (bytes)
  "What BYTES, a document entity as written, are encoded in, as %TO-UTF8
   reads them: :LATIN-1 when the declaration names ISO-8859-1 (or an alias),
   :UTF-16LE or :UTF-16BE by byte-order mark or Appendix F's autodetection
   (%UTF16-ORDER), :UTF-8 or :ASCII when it is, or says it is, UTF-8 or
   US-ASCII (checked by %REQUIRE-UTF8-CHARS), and :UNCHECKED for any other
   declared encoding — left for the scanner to refuse by name. Second value:
   the declared encoding, downcased, or NIL.

   THE ONE DECISION, taken by %TO-UTF8 over a whole document and by the
   bounded reader (OCTET-WINDOW, 2026-10-21) over its head, then applied to
   every later chunk: an encoding is a property of the entity, read once at
   its start (XML 1.0 §4.3.3)."
  (let ((declared (%declared-encoding bytes)))
    (values (cond ((and declared
                        (member declared '("iso-8859-1" "iso8859-1" "latin-1" "latin1" "l1")
                                :test #'string=))
                   :latin-1)
                  ((%utf16-order bytes)
                   (if (eq (%utf16-order bytes) :le) :utf-16le :utf-16be))
                  ((member declared '(nil "utf-8" "utf8") :test #'equal) :utf-8)
                  ((member declared '("us-ascii" "ascii") :test #'equal) :ascii)
                  (t :unchecked))
            declared)))

(defun %utf16-text (bytes start encoding)
  "BYTES from START decoded as ENCODING (:UTF-16LE or :UTF-16BE), a
   SCAFFOLD-ERROR when they are not legal UTF-16 (XML 1.0 §4.3.3) — the
   decode %TO-UTF8 runs on a whole document and %ENCODING-CHUNK-TO-UTF8 on
   each later chunk of a bounded one.

   U+FFFE and U+FFFF are legal UTF-16 but not Chars (XML 1.0 §2.2), the
   UTF-16 half of %UTF8-NONCHARACTER's refusal: SBCL's decoder refused
   them as it decoded, the meet (TEXT:DECODE-OCTETS, internal record of 2026-12-10) reads them,
   as Unicode does, so they are refused here (xmlconf o-p02fail30/31)."
  (let ((text (handler-case (cl-xml-vocabularies/text:decode-octets bytes :start start :encoding encoding :errorp t)
                (error ()
                  (error 'scaffold-error :message "byte sequence is not legal UTF-16 (XML 1.0 §4.3.3)"
                                         :position 0)))))
    (let ((bad (position-if (lambda (c) (member (char-code c) '(#xFFFE #xFFFF))) text)))
      (when bad
        (error 'scaffold-error
               :message (format nil "character #x~X is not a Char (XML 1.0 §2.2)"
                                (char-code (char text bad)))
               :position (+ start (* 2 (+ bad (count-if (lambda (c) (> (char-code c) #xFFFF))
                                                        text :end bad)))))))
    text))

(defun %encoding-chunk-to-utf8 (bytes encoding source)
  "BYTES, a run of an entity whose encoding %DOCUMENT-ENCODING decided as
   ENCODING, as UTF-8: ISO-8859-1 and UTF-16 decoded, UTF-8 and US-ASCII
   CHECKED (%REQUIRE-UTF8-CHARS) and returned as they are, :UNCHECKED
   returned as it is. No declaration is read or rewritten: that is the
   head's, %TO-UTF8's. The per-chunk half of the door for a bounded reader
   (OCTET-WINDOW, 2026-10-21), whose chunks are cut at character
   boundaries (%WINDOW-CHARACTER-CUT), so a sequence is never split across
   two calls."
  (ecase encoding
    (:latin-1 (cl-xml-vocabularies/text:encode-string
               (cl-xml-vocabularies/text:decode-octets bytes :encoding :latin-1)))
    ((:utf-16le :utf-16be)
     (cl-xml-vocabularies/text:encode-string (%utf16-text bytes 0 encoding)))
    ((:utf-8 :ascii) (%require-utf8-chars (coerce bytes 'octets) source (eq encoding :ascii)))
    (:unchecked bytes)))

(defun %to-utf8 (bytes &optional source)
  "ISO-8859-1 or UTF-16 input, transcoded to UTF-8 with its declaration
   rewritten. Input that is, or says it is, UTF-8 or US-ASCII is CHECKED
   (%REQUIRE-UTF8-CHARS, SOURCE naming it in the refusal) and returned
   untouched. Anything else — an encoding the scanner does not support —
   is returned untouched for the scanner to refuse by name, which says
   more than `not legal UTF-8' would.

   ONE CONVERSION AT THE DOOR. Carrying the encoding through the
   scaffold instead was tried: it works there, and then leaks —
   PD-FROM-SCAFFOLD adopts the buffers into a piece document that
   decodes UTF-8, the piece serialiser blits slices into UTF-8 output,
   the canonicaliser likewise. Six documents failed the full C14N run
   with `Illegal :UTF-8 character` before this became a transcode.

   The DECLARATION is rewritten too, and that is not cosmetic:
   NODE-SOURCE-OCTETS hands these bytes to the XSLT static pass to
   RE-PARSE, and bytes that say ISO-8859-1 while holding UTF-8 would be
   read back wrong. Rewriting keeps the buffer self-describing
   (%AS-UTF8-DOCUMENT).

   UTF-16 (2026-10-07): XML 1.0 §4.3.3, `All XML processors MUST accept
   the UTF-8 and UTF-16 encodings of Unicode'. It was refused here as
   breaking the byte-offset model — true of CARRYING it, which the
   paragraph above already ruled out for every encoding; a transcode at
   the door, the Latin-1 path's own shape, leaves the model untouched
   (QT3 fn-doc-26). Recognised by byte-order mark, or by Appendix F's
   autodetection of an unmarked `<?' (%UTF16-ORDER); malformed UTF-16 is
   a SCAFFOLD-ERROR."
  (let ((encoding (%document-encoding bytes)))
    ;; A UTF-8 byte-order mark puts the declaration at offset 3, where
    ;; %DECLARED-ENCODING does not look: what it declares is only ever
    ;; asked to agree (§4.3.3).
    (when (and (>= (length bytes) 3) (= (aref bytes 0) #xEF) (= (aref bytes 1) #xBB) (= (aref bytes 2) #xBF))
      (%require-declared-encoding-agrees (%declared-encoding (subseq bytes 3 (min 203 (length bytes)))) :utf-8))
    (case encoding
      (:latin-1
       (%as-utf8-document (cl-xml-vocabularies/text:decode-octets bytes :encoding :latin-1)))
      ((:utf-16le :utf-16be)
       (let ((text (%utf16-text bytes (if (member (aref bytes 0) '(#xFF #xFE)) 2 0) encoding)))
         (%require-declared-encoding-agrees
          (%declared-encoding (cl-xml-vocabularies/text:encode-string
                               text :end (min 200 (length text)) :encoding :latin-1 :replacement #\?))
          :utf-16)
         (%as-utf8-document text)))
      (t
       (%encoding-chunk-to-utf8 bytes encoding source)
       bytes))))

;;; THE IN-MEMORY TREE'S RECORD LIMIT (internal record of 2026-12-07). Both in-memory trees —
;;; the scaffold a parse builds, the piece document a builder makes — number
;;; their records with (signed-byte 32) indexes (their parent, sibling, child
;;; and run-end columns), so one document holds at most 2^31−1 records. The
;;; limit is the in-memory tree builder's, a sink's, not the engine's: a
;;; streaming parse keeps one scratch row (SCAFFOLD-SCAN's ADD-RECORD under
;;; INDEX-P NIL) and never meets it. The builder refuses the record past it
;;; by name, IN-MEMORY-TREE-LIMIT-EXCEEDED, at its two doors: the scaffold's
;;; column growth (SCAFFOLD-COLUMNS-GROW, reached only when the columns are
;;; full, so a parsed record pays nothing) and PD-ADD-RECORD (one compare a
;;; record). Before, the first index of 2^31 or more stored into a column was
;;; a bare TYPE-ERROR from inside the builder (internal record of 2026-12-07 S1).
(defvar *in-memory-tree-record-limit* +record-index-limit+
  "The most records one in-memory tree (a parsed scaffold, a constructed
   piece document) holds: +RECORD-INDEX-LIMIT+, 2^31−1, set by its
   RECORD-INDEX record indexes (internal record of 2026-12-08: the width behind one name). Never
   raised: the columns could not hold the index. A cell
   lowers it (a binding, or SETF around a producer thread) to reach the
   refusal without building two billion records.")

(defvar *in-memory-tree-byte-limit* (1- (expt 2 31))
  "The most bytes one parsed tree's source, and its decoded side buffer, may
   hold: 2^31−1, set by the (signed-byte 32) offset and length columns that
   index them (internal record of 2026-12-07, decision of 2026-12-07). The second quantity of
   IN-MEMORY-TREE-LIMIT-EXCEEDED: the source is checked once a document, before
   its scan (SCAFFOLD-COLUMNS-RESERVE), the side buffer at each of its growths
   (%DECODED-GROW). Never raised: the columns could not hold the offset. A cell
   lowers it to reach the refusal without a 2 GiB file.")

(define-condition in-memory-tree-limit-exceeded (error)
  ((tree :initarg :tree :reader in-memory-tree-limit-exceeded-tree
         :documentation "Which in-memory tree refused: :PARSED (the scaffold a
   parse builds) or :CONSTRUCTED (a piece document a builder makes).")
   (quantity :initarg :quantity :initform :records
             :reader in-memory-tree-limit-exceeded-quantity
             :documentation "What passed its limit: :RECORDS (the tree's record count,
   *IN-MEMORY-TREE-RECORD-LIMIT*), :SOURCE-BYTES (a parsed document's source) or
   :DECODED-BYTES (its decoded side buffer), both *IN-MEMORY-TREE-BYTE-LIMIT*
   (internal record of 2026-12-07).")
   (limit :initarg :limit :reader in-memory-tree-limit-exceeded-limit
          :documentation "The quantity's limit: the records, or the bytes, the tree holds at most."))
  (:report (lambda (c stream)
             (let ((limit (in-memory-tree-limit-exceeded-limit c)))
               (format stream "err:XPDY0130 — in-memory tree builder: ~?; stream it instead of building it in memory (a streaming parse, SCAFFOLD-EMIT-EVENTS or OPEN-STREAM-DOCUMENT, or xsl:source-document with streamable=\"yes\")"
                       (case (in-memory-tree-limit-exceeded-quantity c)
                         (:source-bytes "a parsed document's source holds at most ~:d bytes (32-bit source offsets) and this one has more")
                         (:decoded-bytes "a parsed document's decoded text (entity replacements, character references, normalized values) holds at most ~:d bytes (32-bit offsets) and this one needs more")
                         (t "a ~a document holds at most ~:d records (~d-bit record indexes) and this one needs more"))
                       (if (member (in-memory-tree-limit-exceeded-quantity c) '(:source-bytes :decoded-bytes))
                           (list limit)
                           (list (if (eq (in-memory-tree-limit-exceeded-tree c) :constructed)
                                     "constructed"
                                     "parsed")
                                 limit
                                 ;; the width, the one name's (internal record of 2026-12-08)
                                 +record-index-bits+))))))
  (:documentation "The in-memory tree builder's refusal of a tree past one of its
   limits. RECORDS (internal record of 2026-12-07): one document's records are numbered by RECORD-INDEX
   indexes, (signed-byte 32) (internal record of 2026-12-08: the width behind one name), so it holds at
   most *IN-MEMORY-TREE-RECORD-LIMIT* (+RECORD-INDEX-LIMIT+, 2^31−1). BYTES
   (internal record of 2026-12-07, decision of 2026-12-07): a parsed document's records index its source and its
   decoded side buffer by (signed-byte 32) offsets and lengths, so each holds at most
   *IN-MEMORY-TREE-BYTE-LIMIT* (2^31−1) bytes. The limits are that sink's, not the
   engine's — a streaming parse never meets them — and the remedy the message names
   is streaming. Its code is XPath 3.1 §2.3.1's XPDY0130 (\"limitations may exist on
   the maximum numbers or sizes of various objects. An error must be raised if such a
   limitation is exceeded\"), led into the message as QUOTA-EXCEEDED's is."))

(defun in-memory-tree-limit-exceeded-code (condition)
  "The error code of the in-memory tree builder's refusal: XPDY0130."
  (declare (ignore condition))
  "XPDY0130")

(defun refuse-past-in-memory-tree-limit (tree &optional (quantity :records))
  "Signal IN-MEMORY-TREE-LIMIT-EXCEEDED for TREE (:PARSED or :CONSTRUCTED): its
   builder is asked for a record past *IN-MEMORY-TREE-RECORD-LIMIT*, or (QUANTITY
   :SOURCE-BYTES or :DECODED-BYTES, internal record of 2026-12-07) a byte past
   *IN-MEMORY-TREE-BYTE-LIMIT*."
  (error 'in-memory-tree-limit-exceeded
         :tree tree :quantity quantity
         :limit (if (eq quantity :records)
                    *in-memory-tree-record-limit*
                    *in-memory-tree-byte-limit*)))

(defvar *document-depth-limit* 2000
  "The deepest an element may nest in a document the scaffold reader parses
   (the document element is depth 1): 2,000 by default, a cell the host may
   raise. Past it the parse is refused, IMPLEMENTATION-LIMIT-EXCEEDED,
   err:XPDY0130 (spec:xpath-31#id-kinds-of-errors: `an
   implementation may raise a dynamic error for a reason beyond the scope of
   this specification. For example, limitations may exist on the maximum
   numbers or sizes of various objects'), at every door the scaffold reader
   serves — dom:parse-xml, a transform's principal source and stylesheet
   modules, fn:doc, fn:parse-xml, document(), xsl:source-document — tree or
   stream alike. The HTML parser's open elements and the Turtle and SPARQL
   readers' nesting are held to the same cell. WHY: the parse is iterative,
   but serialization, copying and stylesheet compilation recurse once a
   level. Measured on a 2 MB control stack, each holds at least: compiling
   nested xsl:if 2,000 levels (out by 2,250), nested literal result
   elements 3,000 (out by 3,500), serialization and xsl:copy-of 4,000 (out
   by 4,500), the HTML parser's copy and the Turtle and SPARQL readers
   10,000 (out by 20,000). The limit keeps every parsed document within the
   tightest of them; a recursion that still runs out is reported as
   XPDY0130 by CALL-CONVERTING-STACK-EXHAUSTION. A host that raises the
   limit should run the engine on a thread with a larger stack.")

(defun %document-depth-refusal (depth what)
  "Signal IMPLEMENTATION-LIMIT-EXCEEDED for WHAT (an element, or a reader's
   nesting) at DEPTH, past *DOCUMENT-DEPTH-LIMIT*."
  (error 'implementation-limit-exceeded
         :limit "document-depth"
         :detail (format nil "~a nested ~:d deep; a parsed document may nest at most ~:d (DOM:*DOCUMENT-DEPTH-LIMIT*)"
                         what depth *document-depth-limit*)))

(declaim (inline refuse-past-document-depth))

(defun refuse-past-document-depth (depth &optional (what "an element"))
  "Refuse WHAT at DEPTH past *DOCUMENT-DEPTH-LIMIT* (%DOCUMENT-DEPTH-REFUSAL);
   else NIL. SCAFFOLD-SCAN asks it once an element, before the element's
   record is made — a call, not a branch, inside its ratcheted body — and
   the HTML parser, the Turtle reader and the SPARQL reader once a level."
  (when (> depth *document-depth-limit*)
    (%document-depth-refusal depth what)))

(defvar *scan-decoded-limit* nil
  "The bytes the decoded side buffer of the tree being built may hold, or NIL
   when no tree is built: bound per scan by SCAFFOLD-SCAN (its INDEX-P's
   *IN-MEMORY-TREE-BYTE-LIMIT*, NIL for a streaming scan, which keeps no offset
   past its scratch row) and by SCAFFOLD-WITH-ATTRIBUTE-VALUES. Read only when
   the buffer is full (%DECODED-GROW), so a byte pays nothing for it.")

(defun %scan-decoded-limit (index-p)
  "The decoded side buffer's limit for a scan: *IN-MEMORY-TREE-BYTE-LIMIT* when it
   builds a tree (INDEX-P), NIL when it streams. Out of SCAFFOLD-SCAN so the scan's
   complexity stays under its ceiling (crap-cc-ratchet; internal record of 2026-12-07 S4)."
  (and index-p *in-memory-tree-byte-limit*))

(defun %decoded-grow (out)
  "OUT, a parsed document's decoded side buffer, is full: refuse when a tree is
   being built and it already holds *SCAN-DECODED-LIMIT*'s bytes
   (IN-MEMORY-TREE-LIMIT-EXCEEDED, :DECODED-BYTES); otherwise double it, never
   past that limit, so a tree's buffer holds at most the limit's bytes and every
   offset and length into it fits its (signed-byte 32) column.

   THE SIDE BUFFER'S DOOR (internal record of 2026-12-07, decision of 2026-12-07). Its length is not known
   before the scan — entity expansion (up to the entity budget), character
   references, line ends, normalized values and the `xml' URI all write it as
   the scan goes — so the source's once-a-document check cannot cover it. Here,
   and not at each byte or each record's store, because this runs only when the
   buffer is full: a compare a doubling, some thirty in a buffer's whole life."
  (let ((limit *scan-decoded-limit*)
        (size (array-total-size out)))
    (when (and limit (>= (fill-pointer out) limit))
      (refuse-past-in-memory-tree-limit :parsed :decoded-bytes))
    (adjust-array out (let ((wanted (max 64 (* 2 size))))
                        (if limit (min limit wanted) wanted)))))

(declaim (inline %decoded-push))

(defun %decoded-push (byte out)
  "Append BYTE to OUT, a parsed document's decoded side buffer: VECTOR-PUSH-EXTEND,
   its growth through %DECODED-GROW (the side buffer's limit, internal record of 2026-12-07). Every
   writer of the buffer during and after a scan goes through it — SCAFFOLD-SCAN's
   DEC, %SPACE-COLLAPSED and SCAFFOLD-WITH-ATTRIBUTE-VALUES — but the windowed
   stream's compaction, which only shrinks it."
  (unless (vector-push byte out)
    (%decoded-grow out)
    (vector-push byte out)))

(defun scaffold-columns-reserve (doc byte-count)
  "Pre-size the record columns from the source length: the scan's FIRST
   reserve, which SCAFFOLD-COLUMNS-GROW replaces once the scan has seen how
   dense the document is.

   Every column starts at length 0 (MAKE-I32), and ADD-RECORD pushes
   into FOURTEEN of them per record, so a 295k-record document pays
   fourteen independent doubling sequences — each a fresh allocation
   plus a copy. The Swift port already reserves and states the guess:
   one record per ~16 source bytes. Measured here on the same corpus,
   the real figure is 23 bytes/record, so /16 over-reserves by ~40% —
   the cheap direction, since the overshoot costs address space and the
   undershoot costs another doubling of everything. The overshoot lasts
   only as long as the scan: SCAFFOLD-COLUMNS-TRIM cuts every column to the
   record count when it finishes (internal record of 2026-12-07 R1).

   AT MOST 262,144 RECORDS (internal record of 2026-12-07 R3, section 4). Past that the guess
   is not needed: the columns fill, and SCAFFOLD-COLUMNS-GROW sizes them
   from the records made per byte read. Uncapped, the guess was the parse's
   whole excess on text-heavy input — 312 MB of columns for text-100mb's
   49,803 records, 3.1 bytes a byte (M5) — and on dense input the start of
   a doubling sequence whose dropped copies outlived the scan (S15). Under
   4 MB of input (16 × 262,144 bytes) the reserve is what it was. NOT LOWER:
   at 65,536 (S17's first head) xmark4 (4.8 MB, 206,670 records, no
   collection during its parse) grew twice where the guess had fitted, and
   every dropped vector stayed in its peak, 7.4 → 9.1 bytes a byte.

   NEVER PAST THE RECORD LIMIT (internal record of 2026-12-07): the reserve is at most
   *IN-MEMORY-TREE-RECORD-LIMIT*, so the columns are full, and
   SCAFFOLD-COLUMNS-GROW refuses, exactly at the limit.

   THE SOURCE'S DOOR (internal record of 2026-12-07, decision of 2026-12-07): BYTE-COUNT, the source's
   whole length, is known here, before the scan — a tree is built only from
   whole octets (a WINDOW with indexing is refused, SCAFFOLD-WINDOW-INDEXED) —
   and every source offset and length a record stores is below it. One compare
   a document: past *IN-MEMORY-TREE-BYTE-LIMIT*, IN-MEMORY-TREE-LIMIT-EXCEEDED,
   :SOURCE-BYTES, before a record is made."
  (when (> byte-count *in-memory-tree-byte-limit*)
    (refuse-past-in-memory-tree-limit :parsed :source-bytes))
  (scaffold-columns-resize doc (min *in-memory-tree-record-limit*
                                    (max 16 (min (floor byte-count 16) 262144)))))

(defun scaffold-columns-resize (doc capacity)
  "Each of DOC's thirteen record columns (fourteen until internal record of 2026-12-08 dropped
   FIRST-CHILDREN) to CAPACITY entries, its records
   kept (ADJUST-ARRAY on the adjustable column: a new data vector, the old
   one garbage), and the nine columns a record's push MOVES over rather than
   writes (%SCAFFOLD-PUSH-RECORD, internal record of 2026-12-01 R4) zero past their fill
   pointers — written here, not assumed of the allocator. All thirteen share
   one capacity, so a push never meets a full column (ADD-RECORD grows them
   together first)."
  (dolist (column (list (sd-kinds doc) (sd-flagbits doc)
                        (sd-parents doc) (sd-next-siblings doc)
                        (sd-attr-counts doc)
                        (sd-prefix-offs doc) (sd-prefix-lens doc)
                        (sd-local-offs doc) (sd-local-lens doc)
                        (sd-uri-offs doc) (sd-uri-lens doc)
                        (sd-content-offs doc) (sd-content-lens doc)))
    ;; destructive on an :adjustable array; fill-pointer is preserved
    (adjust-array column capacity))
  (dolist (column (list (sd-attr-counts doc)
                        (sd-prefix-offs doc) (sd-prefix-lens doc)
                        (sd-local-offs doc) (sd-local-lens doc)
                        (sd-uri-offs doc) (sd-uri-lens doc)
                        (sd-content-offs doc) (sd-content-lens doc)))
    ;; ATTR-COUNTS a record-index column, the eight spans i32 (internal record of 2026-12-08)
    (fill (the (or i32simple record-index-simple) (host:%array-data column)) 0
          :start (fill-pointer column)))
  doc)

(defun scaffold-columns-grow (doc bytes-read byte-count)
  "DOC's columns are full: grow all fourteen at once to the records the scan's
   density so far predicts for its whole input — the records made over
   BYTES-READ of BYTE-COUNT, scaled, plus an eighth — and never by less than
   an eighth nor more than 64-fold, so growth stays geometric and one
   unrepresentative start cannot reserve without bound in a step. BYTES-READ
   NIL (unknown) doubles. Returns DOC.

   64, NOT 16 (S17, M5): from the first reserve's 262,144 records a 16-fold
   step stops at 4.2 M, so a 100 MB dense document grew twice and its first
   growth's 210 MB of columns, promoted before it was dropped, stayed in its
   peak (deep-100mb 13.5 → 14.5 bytes a byte, attrs-100mb 8.3 → 10.2). 64-fold
   reaches 16.8 M records in one step, past every document measured.

   internal record of 2026-12-07 R3 (section 4, S15's census, M5). Grown by VECTOR-PUSH-EXTEND,
   each column doubled on its own: a dense document (deep-100mb, a record per
   6.5 bytes) outran the reserve twice, ended its scan with 25 M records of
   capacity for 15.3 M, and kept the 22 vectors the doublings dropped — 725
   MB, promoted before they died, so no young collection took them — beside
   the 485 MB the trim cuts but returns only at an old collection. Those two
   were the parse peak's whole excess over the tree (2,565 MB peak, 1,355 MB
   fresh). Sized from the density instead, the first growth lands within an
   eighth of the record count on uniform input, and what it drops is the
   first reserve, a few MB.

   THE RECORD LIMIT'S DOOR (internal record of 2026-12-07): the columns full at
   *IN-MEMORY-TREE-RECORD-LIMIT* records, the next record is refused,
   IN-MEMORY-TREE-LIMIT-EXCEEDED; below it, no growth passes it. Here, and
   not at each record's push, because this is reached only when the columns
   are full: a parsed record pays nothing for the limit."
  (let ((records (fill-pointer (sd-kinds doc)))
        (capacity (array-total-size (sd-kinds doc)))
        (limit *in-memory-tree-record-limit*))
    (when (>= records limit)
      (refuse-past-in-memory-tree-limit :parsed))
    (scaffold-columns-resize
     doc
     (min limit
          (if (and bytes-read (plusp bytes-read))
              (let ((estimate (ceiling (* records byte-count) bytes-read)))
                (max (+ capacity (ceiling capacity 8))
                     (min (* 64 capacity) (+ estimate (ceiling estimate 8)))))
              (* 2 capacity))))))

(declaim (inline scaffold-columns-room))

(defun scaffold-columns-room (doc input-stack i n)
  "Before a record's push: if DOC's columns are full, grow all fourteen
   together (SCAFFOLD-COLUMNS-GROW), sized from the records made per DOCUMENT
   byte read — inside an entity, the place the outermost one suspended the
   document (its INPUT-STACK frame's I and N), else the scan's own I of N.
   Out of SCAFFOLD-SCAN so the scan's complexity stays under its ceiling
   (internal record of 2026-12-07 S18, crap-cc-ratchet); inline, so a record pays no call.
   Returns nothing useful."
  (let ((kinds (sd-kinds doc)))
    (when (= (fill-pointer kinds) (array-total-size kinds))
      (let ((outer (car (last input-stack))))
        (scaffold-columns-grow doc (if outer (second outer) i)
                               (if outer (third outer) n))))))

(defun scaffold-columns-trim (doc)
  "Cut each of DOC's thirteen record columns to its fill pointer, the record
   count, IN PLACE: the scan is over (FINISH-SCAFFOLD), so the capacity past
   it is the reserve's guess and the doubling's slack, and the scaffold is
   read-only from here (the mutable document is a piece document, which
   copies). Returns DOC.

   internal record of 2026-12-07 R1 (internal record of 2026-12-07 F1, decision of 2026-12-07). Untrimmed, every document paid
   SCAFFOLD-COLUMNS-RESERVE's one record per 16 input bytes — 3.1 bytes a
   byte, 30 MB of columns for text-10mb's 4,999 records — and a denser one
   its last doubling's slack, 2.5 M entries for 1.5 M records (80 of a
   record's 122 bytes where 48 are used).

   IN PLACE, NOT A COPY. ADJUST-ARRAY to the count allocates each exact data
   vector and copies into it, and no collection lands between the fourteen
   (internal record of 2026-12-07 S1, M5): 50 bytes a record at once at the end of the parse,
   733 MB on small-100mb beside its 1.82 GB tree, where internal record of 2026-12-07 found the
   parse's peak is what a 100 MB document dies of. So each column's data
   vector is shrunk where it lies (HOST:%SHRINK-VECTOR, its tail returned
   at the next collection) and its header told its new capacity and
   dimension: nothing is allocated. Each column stays what it was —
   adjustable, fill-pointered, I32VEC or octets — so every reader, the typed
   pushes and VECTOR-PUSH-EXTEND see an ordinary full column. A column with
   no slack is left alone; a displaced one (none is) is copied, and so is
   every column on a host with no trim in place (HOST:+SHRINKS-IN-PLACE+
   false: Clozure CL, internal record of 2026-12-12), which pays the copy's peak."
  (dolist (column (list (sd-kinds doc) (sd-flagbits doc)
                        (sd-parents doc) (sd-next-siblings doc)
                        (sd-attr-counts doc)
                        (sd-prefix-offs doc) (sd-prefix-lens doc)
                        (sd-local-offs doc) (sd-local-lens doc)
                        (sd-uri-offs doc) (sd-uri-lens doc)
                        (sd-content-offs doc) (sd-content-lens doc)))
    (let ((count (fill-pointer column)))
      (when (< count (array-total-size column))
        (if (or (not host:+shrinks-in-place+) (host:%array-displaced-p column))
            (adjust-array column count)
            (let ((data (host:%array-data column)))
              (assert (eq data (host:%shrink-vector data count)))
              (setf (host:%array-available-elements column) count)
              (host:%set-array-dimension column 0 count))))))
  doc)

(declaim (inline %push-i32-column %push-u8-column))

(defun %push-i32-column (value column)
  "VECTOR-PUSH-EXTEND of VALUE onto the i32 COLUMN, open-coded: while the
   column has room (SCAFFOLD-COLUMNS-RESERVE sized it) the value goes
   straight into its simple data vector and the header's fill pointer moves
   on — the column a reader sees is the one VECTOR-PUSH-EXTEND would have
   left. Full, or displaced (no column is), it takes VECTOR-PUSH-EXTEND
   itself. Returns the index written."
  (declare (type (and (array (signed-byte 32) (*)) (not simple-array)) column)
           (type (signed-byte 32) value) (optimize speed))
  (let ((k (host:%array-fill-pointer column)))
    (declare (type fixnum k))
    (if (and (< k (host:%array-available-elements column))
             (not (host:%array-displaced-p column)))
        (progn (setf (aref (the i32simple (host:%array-data column)) k) value
                     (host:%array-fill-pointer column) (1+ k))
               k)
        (vector-push-extend value column))))

(defun %push-u8-column (value column)
  "%PUSH-I32-COLUMN for an octet column (the kinds, the flag bits)."
  (declare (type (and (array (unsigned-byte 8) (*)) (not simple-array)) column)
           (type (unsigned-byte 8) value) (optimize speed))
  (let ((k (host:%array-fill-pointer column)))
    (declare (type fixnum k))
    (if (and (< k (host:%array-available-elements column))
             (not (host:%array-displaced-p column)))
        (progn (setf (aref (the octets (host:%array-data column)) k) value
                     (host:%array-fill-pointer column) (1+ k))
               k)
        (vector-push-extend value column))))

(declaim (inline %bump-i32-column))

(defun %bump-i32-column (column)
  "%PUSH-I32-COLUMN of 0 onto the i32 COLUMN WITHOUT the write: the column's
   tail past its fill pointer is zero already (SCAFFOLD-COLUMNS-RESERVE
   wrote it, and each growth here writes the new tail), so moving the fill
   pointer over it is the push. Full, or displaced (no column is), it takes
   VECTOR-PUSH-EXTEND and zeroes the grown tail. Returns the index pushed."
  (declare (type (and (array (signed-byte 32) (*)) (not simple-array)) column) (optimize speed))
  (let ((k (host:%array-fill-pointer column)))
    (declare (type fixnum k))
    (if (and (< k (host:%array-available-elements column))
             (not (host:%array-displaced-p column)))
        (setf (host:%array-fill-pointer column) (1+ k))
        (progn (vector-push-extend 0 column)
               (fill (the i32simple (host:%array-data column)) 0 :start (1+ k))))
    k))

(declaim (inline %push-record-index %bump-record-index))

(defun %push-record-index (value column)
  "%PUSH-I32-COLUMN for a RECORD-INDEX column (internal record of 2026-12-08): VALUE, a record
   index, onto COLUMN's simple data vector while it has room, else
   VECTOR-PUSH-EXTEND. Returns the index written."
  (declare (type (and record-index-vector (not simple-array)) column)
           (type record-index value) (optimize speed))
  (let ((k (host:%array-fill-pointer column)))
    (declare (type fixnum k))
    (if (and (< k (host:%array-available-elements column))
             (not (host:%array-displaced-p column)))
        (progn (setf (aref (the record-index-simple (host:%array-data column)) k) value
                     (host:%array-fill-pointer column) (1+ k))
               k)
        (vector-push-extend value column))))

(defun %bump-record-index (column)
  "%BUMP-I32-COLUMN for a RECORD-INDEX column (internal record of 2026-12-08): a push of 0
   without the write, the tail past the fill pointer being zero already; full
   or displaced, VECTOR-PUSH-EXTEND and the grown tail zeroed. Returns the
   index pushed."
  (declare (type (and record-index-vector (not simple-array)) column) (optimize speed))
  (let ((k (host:%array-fill-pointer column)))
    (declare (type fixnum k))
    (if (and (< k (host:%array-available-elements column))
             (not (host:%array-displaced-p column)))
        (setf (host:%array-fill-pointer column) (1+ k))
        (progn (vector-push-extend 0 column)
               (fill (the record-index-simple (host:%array-data column)) 0 :start (1+ k))))
    k))

(defun %scaffold-push-record (doc kind flags parent)
  "Append one record to DOC's thirteen columns — KIND, FLAGS, PARENT, no
   sibling yet, no attributes, every span empty — and return its index:
   SCAFFOLD-SCAN's ADD-RECORD, once a record. No first child is stored
   (internal record of 2026-12-08, decision of 2026-12-08: SD-FIRST-CHILD derives it); the history
   below counts the fourteen columns there were.

   TYPED PUSHES (internal record of 2026-12-01 R1, decision of 2026-11-30). The columns are adjustable
   vectors with fill pointers, so each of the fourteen VECTOR-PUSH-EXTENDs
   this replaces was a full call down the generic array path — about 515
   instructions of a 3,077-instruction record on xmark4, the largest single
   site of the parse (the parse 0.833x without them, internal record of 2026-12-01 S1). Each
   push here writes the column's simple data vector and moves its header's
   fill pointer, so every column, fill pointer and growth is what
   VECTOR-PUSH-EXTEND would have made it.

   FIVE WRITES, NINE MOVES (internal record of 2026-12-01 R4, decision of 2026-12-01). Nine of the
   fourteen start a record at zero — the attribute count and the four
   spans — and their tails past the fill pointer are zero already
   (SCAFFOLD-COLUMNS-RESERVE, %BUMP-I32-COLUMN), so those nine only move
   their fill pointers: xmark4's parse 0.6% fewer instructions but 7% less
   wall time (internal record of 2026-12-01 S1 round 3), the nine stores a record being memory
   traffic more than instructions."
  (declare (type scaffold-document doc) (optimize speed))
  (%push-u8-column kind (sd-kinds doc))
  (%push-u8-column flags (sd-flagbits doc))
  (%push-record-index parent (sd-parents doc))
  (%push-record-index -1 (sd-next-siblings doc))
  (%bump-record-index (sd-attr-counts doc))
  (%bump-i32-column (sd-prefix-offs doc))
  (%bump-i32-column (sd-prefix-lens doc))
  (%bump-i32-column (sd-local-offs doc))
  (%bump-i32-column (sd-local-lens doc))
  (%bump-i32-column (sd-uri-offs doc))
  (%bump-i32-column (sd-uri-lens doc))
  (%bump-i32-column (sd-content-offs doc))
  (%bump-i32-column (sd-content-lens doc)))

;;; ------------------------------------------------------------------
;;; Event emission — GLOBAL functions, deliberately not LABELS.
;;;
;;; These were first written as labels inside SCAFFOLD-SCAN, which is
;;; the natural place: they want DOC, BYTES, SCOPES and HANDLER, and a
;;; label gets those for free. It cost 21% of the parse — 151.6 ms to
;;; 184.1 ms on a 10.9 MB document, reproducible to ±1 ms — WITH THE
;;; HANDLER NIL, so not one of the bodies ever ran.
;;;
;;; The bodies were not the cost (no-oping them changed nothing). The
;;; cost is that a label REFERENCING the scan's mutable state joins
;;; that state's closure analysis, and SBCL then cannot keep it in
;;; registers across the hot loop. Six labels reaching for SCOPES,
;;; BYTES and XML-URI-OFF were enough to deoptimise a scan that never
;;; called them.
;;;
;;; As global functions taking what they need as arguments they are
;;; outside that analysis entirely, and the emit points cost what they
;;; look like they cost: a NIL test. The lesson generalises and is the
;;; same one this file's interning postmortem records — in the hot
;;; path, measure the shape you will ship, because the ergonomic
;;; arrangement and the fast one differ.
;;;
;;; %EVENT-URI takes SCOPES rather than consulting the columns, so
;;; these serve a consumer that keeps no index. The xml: prefix is a
;;; literal here instead of the interned decode-buffer offset the tree
;;; path uses: for an EVENT the answer is a string, and that string is
;;; a constant.

(defun %event-name (doc bytes off len)
  "The name at (OFF, LEN) in the SOURCE buffer, as a string — the SAME
   string object every time those bytes are seen.

   The slice technique, applied to emission: hash the raw bytes,
   compare raw bytes to confirm, and build a string only when the name
   has not been seen before. A document's names repeat enormously
   (159,931 occurrences to 1,516 distinct locals, measured), so after
   the first few elements this allocates nothing at all.

   Buckets hold (off len . string) and are checked with %NAME-BYTES=,
   so two different names that collide on the hash are distinguished
   by CONTENT rather than trusted to the hash."
  (if (zerop len)
      ""
      (let* ((cache (sd-event-names doc))
             (h (%name-hash bytes off len)))
        ;; Buckets hold (off len buffer . string). The BUFFER is not
        ;; decoration: with the input-source stack an offset alone
        ;; identifies nothing, because a name inside an entity's
        ;; replacement text lives at some offset in THAT buffer and the
        ;; same offset in the source names different bytes entirely.
        ;; Comparing a stored offset against the current buffer, and
        ;; decoding through SD-STRING (which always reads SD-SOURCE),
        ;; is how `<b>` inside an entity first came out as `<!>`.
        (or (loop for entry in (gethash h cache)
                  when (and (= (second entry) len)
                            (%name-bytes= (third entry) (first entry) bytes off len))
                    return (cdddr entry))
            ;; :START/:END, not a displaced array — see SD-STRING for
            ;; the quadratic a displaced array over one buffer costs.
            (let ((s (cl-xml-vocabularies/text:decode-octets bytes :start off :end (+ off len)
                                                                   :errorp t)))
              ;; the name's own octets, not the buffer they were seen in:
              ;; a bounded reader's buffers are dropped as it moves on
              ;; (OCTET-WINDOW, 2026-10-21), and an entry holding one held
              ;; it for the life of the document
              (push (list* 0 len (subseq bytes off (+ off len)) s) (gethash h cache))
              s)))))

(defun %event-symbol (doc uri local)
  "The (URI, LOCAL) pair as a SYMBOL homed in the namespace's package —
   the event path's answer to SN-NAME-SYMBOL, and EQ to it for the same
   expanded name.

   IDENTITY, which is the one thing the string cache cannot give.
   %EVENT-NAME already returns one object per distinct name, so two
   occurrences of `p` compare EQ as strings — but `p` in two different
   namespaces is the SAME local string and two DIFFERENT names, and
   only the pair distinguishes them. A streaming matcher wants that
   distinction as one pointer comparison, and a stack frame wants to
   carry one word rather than four spans.

   Interned at FIRST SIGHT rather than in a post-pass, because a stream
   has no end to post-process from — the substance of what
   `SCAFFOLD-INTERN-NAMES` does over finished columns, done
   incrementally. Cheap: the table is keyed by two strings that are
   ALREADY EQ-unique (both come from %EVENT-NAME), so the outer table
   can be EQ, and there is one INTERN per distinct pair — 2,040 for the
   entire W3C catalogue."
  (when (plusp (length local))
    (let* ((cache (sd-event-symbols doc))
           (by-uri (or (gethash uri cache)
                       (setf (gethash uri cache) (make-hash-table :test 'eq)))))
      (or (gethash local by-uri)
          (setf (gethash local by-uri)
                (intern local (scaffold-namespace-package uri)))))))

(declaim (inline %xml-prefix-p))
(defun %xml-prefix-p (bytes off len)
  "Is the prefix span OFF LEN in BYTES the reserved `xml', bound to the XML
   namespace without a declaration? One owner for the event path
   (%EVENT-URI) and SCAFFOLD-SCAN's RESOLVE, which wrote the same four
   tests each (2026-10-21: moved out of the scan for its complexity
   ceiling, which G1's refill had reached)."
  (and (= len 3)
       (= (aref bytes off) 120)
       (= (aref bytes (+ off 1)) 109)
       (= (aref bytes (+ off 2)) 108)))

(defun %event-uri (bytes scopes doc prefix-off prefix-len attributep)
  "The namespace URI in force for a prefix span, as a STRING."
  (cond
    ((zerop prefix-len)
     (if attributep
         ""
         (loop for (poff plen uoff ulen udec) in scopes
               when (zerop plen)
                 do (return (if udec (sd-string doc uoff ulen t)
                                (%event-name doc bytes uoff ulen)))
               finally (return ""))))
    ((%xml-prefix-p bytes prefix-off prefix-len)
     "http://www.w3.org/XML/1998/namespace")
    (t
     ;; PDEC says which buffer the scope's prefix was captured in — a
     ;; namespace declared inside an entity has its spans copied into
     ;; SD-DECODED, since the entity's buffer does not outlive the
     ;; scope. The query prefix is always in the buffer being scanned.
     (loop for (poff plen uoff ulen udec pdec) in scopes
           for pbuf = (if pdec (sd-decoded doc) (sd-source doc))
           when (and (= plen prefix-len)
                     (loop for k below prefix-len
                           always (= (aref bytes (+ prefix-off k))
                                     (aref pbuf (+ poff k)))))
             do (return (if udec (sd-string doc uoff ulen t)
                            (%event-name doc bytes uoff ulen)))
           finally (return "")))))

(defun %emit-text-event (handler doc off len decodedp)
  "Character data as a borrowed RUN — see the contract in navigator.lisp.

   The run is the document's, reset per text node rather than
   allocated per text node: on 1.2M nodes that is the difference
   between 0 bytes and 653 MB, and it is the whole reason the event
   can hand over a range at all."
  (when handler
    (let ((run (sd-event-run doc)))
      (setf (run-buffer run) (if decodedp (sd-decoded doc) (sd-source doc))
            (run-start run) off
            (run-end run) (+ off len))
      (xml-text-run handler run))))

(defun %emit-comment-event (handler doc off len decodedp)
  (when handler (xml-comment handler (sd-string doc off len decodedp))))

(defun %emit-pi-event (handler doc bytes toff tlen doff dlen ddec)
  (when handler
    (xml-processing-instruction handler
                                (%event-name doc bytes toff tlen)
                                (sd-string doc doff dlen ddec))))

(defun %emit-start-event (handler doc bytes scopes poff plen loff llen declarations raw)
  "Emit the start event; RETURN the element's symbol.

   Returned so the caller can park it in the open-element frame — the
   end event needs the same identity, and interning it a second time
   per element measured +12%. Each of LOCAL, URI and SYMBOL is
   computed exactly ONCE here; an earlier version recomputed them for
   the return value and was slower than not caching at all, which is
   the whole hazard of returning a value a function already built."
  (when handler
    (let* ((local (%event-name doc bytes loff llen))
           (uri   (%event-uri bytes scopes doc poff plen nil))
           ;; Only when the consumer asked. A serialising consumer
           ;; (c14n) never looks at the symbol, and interning one per
           ;; element measured ~7% — nobody should pay for an identity
           ;; they do not test.
           (symbol (when (sd-event-symbols doc) (%event-symbol doc uri local))))
      (xml-start-element
       handler
       (%event-name doc bytes poff plen)
       local
       uri
       ;; DECLARATIONS is already (prefix-string . uri-string) — the
       ;; scan decodes those eagerly because the scope stack needs
       ;; them — and is still in push order here, so REVERSE (not
       ;; NREVERSE: the caller nreverses it for the tree immediately
       ;; after).
       (reverse declarations)
       (mapcar (lambda (a)
                 (destructuring-bind (apoff aplen aloff allen voff vlen vdec) a
                   (list (%event-name doc bytes apoff aplen)
                         (%event-name doc bytes aloff allen)
                         (%event-uri bytes scopes doc apoff aplen t)
                         ;; An undecoded value is a slice of the buffer
                         ;; being scanned, which inside an entity is not
                         ;; SD-SOURCE — and SD-STRING always reads
                         ;; SD-SOURCE for the undecoded case. Same shape
                         ;; as the %EVENT-NAME bug: an offset without
                         ;; its buffer names whatever sits there.
                         (if vdec
                             (sd-string doc voff vlen t)
                             (if (zerop vlen)
                                 ""
                                 ;; :START/:END, not a displaced array —
                                 ;; see SD-STRING.
                                 (cl-xml-vocabularies/text:decode-octets
                                  bytes :start voff :end (+ voff vlen)
                                  :errorp t))))))
               raw)
       symbol)
      symbol)))

(defun %emit-end-event (handler doc bytes scopes poff plen loff llen symbol)
  "Called BEFORE the element's frames are popped from SCOPES, so its
   own declarations are still in force to resolve its URI.

   SYMBOL comes from the open-element frame, where %EMIT-START parked
   it, rather than being interned a second time."
  (when handler
    (xml-end-element handler
                     (%event-name doc bytes poff plen)
                     (%event-name doc bytes loff llen)
                     (%event-uri bytes scopes doc poff plen nil)
                     symbol)))

;;; THE GUARDS (internal record of 2026-12-01 R5, decision of 2026-12-01). Each emit point of SCAFFOLD-
;;; SCAN calls one of these, INLINE: a scan with no handler pays one NIL
;;; test and no call — the calls to the global bodies above, each passing
;;; up to ten arguments only to return at its own NIL test, were 2.5% of a
;;; parse of xmark4 (internal record of 2026-12-01 S1 round 3; internal record of 2026-12-01 F4 measured them a
;;; floor of 1.5% to 2.5%). The bodies stay global functions for the reason
;;; the note above gives: an inline guard evaluates its arguments only past
;;; its test and closes over nothing, so the scan's state stays out of any
;;; closure analysis; the source carries no branch for the CC ratchet.
(declaim (inline %emit-text %emit-comment %emit-pi %emit-start %emit-end))

(defun %emit-text (handler doc off len decodedp)
  "%EMIT-TEXT-EVENT when there is a HANDLER (the guards' note above)."
  (when handler (%emit-text-event handler doc off len decodedp)))

(defun %emit-comment (handler doc off len decodedp)
  "%EMIT-COMMENT-EVENT when there is a HANDLER."
  (when handler (%emit-comment-event handler doc off len decodedp)))

(defun %emit-pi (handler doc bytes toff tlen doff dlen ddec)
  "%EMIT-PI-EVENT when there is a HANDLER."
  (when handler (%emit-pi-event handler doc bytes toff tlen doff dlen ddec)))

(defun %emit-start (handler doc bytes scopes poff plen loff llen declarations raw)
  "%EMIT-START-EVENT when there is a HANDLER — the element's symbol — else NIL."
  (when handler (%emit-start-event handler doc bytes scopes poff plen loff llen declarations raw)))

(defun %emit-end (handler doc bytes scopes poff plen loff llen symbol)
  "%EMIT-END-EVENT when there is a HANDLER."
  (when handler (%emit-end-event handler doc bytes scopes poff plen loff llen symbol)))

(defvar *scan-xml-version* "1.0"
  "The XML version of the document being read, \"1.0\" or \"1.1\" — bound
   from %DOCUMENT-XML-VERSION, the one door, by SCAFFOLD-SCAN and around
   the DTD rewrite (%PREPARE-DOCUMENT-OCTETS); nothing assigns it. Read by
   %READ-EXTERNAL-TEXT (an entity's version and 1.1's rules for it) and by
   two rules XML 1.1 relaxes:
   a character reference may name a C0 control (XML 1.1 §2.2, `Char ::=
   [#x1-#xD7FF] | ...'; %REQUIRE-XML-1.0-CHAR), and a prefix may be
   undeclared (XML Names 1.1 §6.1; %REQUIRE-NAMESPACE-BINDING).")

(defvar *scan-standalone* nil
  "True when the XML declaration of the document SCAFFOLD-SCAN is reading
   says standalone=\"yes\" (%SCAN-XML-DECLARATION sets it, the scan binds
   it). Read by one rule: XML 1.0 §4.1's WFC: Entity Declared binds such a
   document, so an undeclared reference in it is never supplied from an
   external subset (PUBLIC-DTD-ENTITY-REPLACEMENT).")

(defun %prepare-document-octets (bytes source)
  "BYTES as the scanner reads them: decoded to UTF-8 (%TO-UTF8), the
   DOCTYPE made whole — external subset, parameter entities, conditional
   sections (%DTD-FLATTEN, dtd.lisp) — and XML 1.1's document-wide rules
   applied (%XML-1.1-LINE-ENDS). SOURCE is what system identifiers resolve
   against.

   THE ONE PIPELINE both doors run — SCAFFOLD-PARSE and the streamed
   reader's OPEN-STREAM-DOCUMENT — so a rule added to it reaches both. The
   document's version (%DOCUMENT-XML-VERSION) is bound around the DTD
   rewrite because the rewrite reads external entities, and an entity's
   own rules depend on the document's version (XML 1.1 §4.3.4;
   %READ-EXTERNAL-TEXT). Defined after *SCAN-XML-VERSION*, which it binds."
  ;; 1.1's rules BEFORE the rewrite, on the document entity as written:
  ;; after it, a character the rewrite resolved from a reference in an
  ;; entity value (`&#x7F;', `&#x85;') would read as written literally
  ;; (IBM ibm77v19-v27, valid). External text gets the same rules where it
  ;; is read, %READ-EXTERNAL-TEXT.
  (%prepare-utf8-document (coerce (%to-utf8 bytes source) 'octets) source))

(defun %prepare-utf8-document (utf8 source)
  "The UTF-8 half of %PREPARE-DOCUMENT-OCTETS: UTF8, the document entity
   as %TO-UTF8 left it, with XML 1.1's document-wide rules applied
   (%XML-1.1-LINE-ENDS) and the DOCTYPE made whole (%DTD-FLATTEN) under the
   document's version. Split out (2026-10-21) for the bounded reader
   (OPEN-OCTET-WINDOW), which runs it over the document's HEAD — the prolog
   whole and what follows it so far — so the head goes through the same
   owners the whole document does."
  ;; 1.1's rules BEFORE the rewrite, on the document entity as written:
  ;; after it, a character the rewrite resolved from a reference in an
  ;; entity value (`&#x7F;', `&#x85;') would read as written literally
  ;; (IBM ibm77v19-v27, valid). External text gets the same rules where it
  ;; is read, %READ-EXTERNAL-TEXT.
  (let ((*scan-xml-version* (%document-xml-version utf8)))
    (coerce (%dtd-flatten (%xml-1.1-line-ends utf8 source) source) 'octets)))

(defparameter *stream-window-octets* 65536
  "Octets a bounded reader (OCTET-WINDOW) reads per refill: the size its
   window is refilled by, and so, with the longest token and the prolog it
   keeps, what a streamed document holds of its input (docs/backlog/
   full-streaming.xhtml G1, 2026-10-21). Read when a stream opens.")

(defstruct (octet-window (:conc-name ow-))
  "A BOUNDED READER of one document entity (docs/backlog/full-streaming.xhtml
   G1, 2026-10-21): the octets arrive a chunk at a time, are prepared as the
   door prepares a whole document — the head by %PREPARE-UTF8-DOCUMENT, each
   later chunk by the per-encoding half (%ENCODING-CHUNK-TO-UTF8, 1.1's line
   ends) — and SCAFFOLD-SCAN refills its buffer from it between tokens
   (%WINDOW-REFILL). READ is (BUFFER START END) → the index past the last
   octet read, READ-SEQUENCE's contract; CLOSE releases the input."
  read close
  (chunk *stream-window-octets*)
  ;; %DOCUMENT-ENCODING's answer for the head, applied to every chunk
  (encoding :utf-8)
  ;; %DOCUMENT-XML-VERSION's answer for the head
  (version "1.0")
  ;; raw octets after the last character boundary, read with the next chunk
  (raw-carry (make-array 0 :element-type '(unsigned-byte 8)))
  ;; prepared octets held back: a 1.1 CR whose NEL may be in the next chunk
  (held (make-array 0 :element-type '(unsigned-byte 8)))
  (eof-p nil)
  ;; UTF-8 octets delivered before the next chunk, before 1.1's rewrite: the
  ;; coordinates the door's encoding and 1.1 refusals are reported in
  (offset 0)
  ;; the prepared head's prolog length: kept at the front of every buffer,
  ;; since the DTD's declarations are spans into it (%ATTLIST-UNWRITTEN)
  (pin 0)
  ;; the document offset of buffer index 0, for SCAFFOLD-ERROR positions
  (base 0)
  ;; the input's length in octets when known: the entity budget's scale
  length
  source)

(defun %window-reader (input)
  "(values READ CLOSE LENGTH) over INPUT, a pathname (an open file, closed
   by CLOSE) or an octet vector (read from in place). The file is opened
   for any thread (HOST:OPEN-SHARED): a streaming parse's producer thread
   reads and closes it."
  (etypecase input
    (pathname
     (let ((in (host:open-shared input :element-type '(unsigned-byte 8))))
       (values (lambda (buffer start end) (read-sequence buffer in :start start :end end))
               (lambda () (close in))
               (file-length in))))
    ((vector (unsigned-byte 8))
     (let ((pos 0) (n (length input)))
       (values (lambda (buffer start end)
                 (let ((k (min (- end start) (- n pos))))
                   (replace buffer input :start1 start :end1 (+ start k) :start2 pos)
                   (incf pos k)
                   (+ start k)))
               (lambda () nil)
               n)))))

(defun %window-read-raw (w count)
  "W's carried raw octets followed by up to COUNT more read from its input;
   EOF-P set when the input ran short. The carry is consumed."
  (let* ((carry (ow-raw-carry w))
         (buffer (make-array (+ (length carry) count) :element-type '(unsigned-byte 8))))
    (replace buffer carry)
    (let ((end (funcall (ow-read w) buffer (length carry) (length buffer))))
      (when (< end (length buffer)) (setf (ow-eof-p w) t))
      (setf (ow-raw-carry w) (make-array 0 :element-type '(unsigned-byte 8)))
      (if (= end (length buffer)) buffer (subseq buffer 0 end)))))

(defun %window-character-cut (raw encoding eof-p)
  "The index in RAW, octets of ENCODING, past its last WHOLE character:
   what precedes it is decoded now, what follows is carried to the next
   read. At the end of the input (EOF-P) everything is decoded, and a
   sequence cut short there is the door's to refuse. UTF-16: an even
   length, less a final high surrogate whose low half has not arrived.
   UTF-8 and kin: less a final lead octet whose continuations have not all
   arrived (Unicode's Table 3-7 lengths, %UTF8-LEAD); a lead that starts no
   sequence is left in place for %REQUIRE-UTF8-CHARS to refuse. ISO-8859-1
   has no multi-octet characters."
  (let ((n (length raw)))
    (cond
      (eof-p n)
      ((member encoding '(:utf-16le :utf-16be))
       (let ((even (logand n -2)))
         (if (< even 2)
             even
             (let ((unit (if (eq encoding :utf-16le)
                             (logior (aref raw (- even 2)) (ash (aref raw (- even 1)) 8))
                             (logior (ash (aref raw (- even 2)) 8) (aref raw (- even 1))))))
               (if (<= #xD800 unit #xDBFF) (- even 2) even)))))
      ((eq encoding :latin-1) n)
      (t
       (let ((k (1- n)))
         (loop while (and (>= k 0) (< (- n k) 4) (<= #x80 (aref raw k) #xBF))
               do (decf k))
         (if (and (>= k 0) (>= (aref raw k) #xC0)
                  (> (values (%utf8-lead (aref raw k))) (- n k)))
             k
             n))))))

(defun %window-offset-errors (base source thunk)
  "THUNK's value; a SCAFFOLD-ERROR it signals at a chunk's offset is
   re-signalled at BASE plus that offset, of the same type — so a refusal in
   a later chunk names the octet a whole-document read would have named."
  (handler-case (funcall thunk)
    (scaffold-error (c)
      (error (type-of c) :message (scaffold-error-message c)
                         :position (+ base (or (scaffold-error-position c) 0))
                         :source (or (scaffold-error-source c) source)
                         :kind (scaffold-error-kind c)))))

(defun %window-utf8-chunk (w min)
  "W's next run of the document as UTF-8, before 1.1's rewrite: at least MIN
   raw octets read (or the chunk size), cut at a character boundary
   (%WINDOW-CHARACTER-CUT) and transcoded by the head's decision
   (%ENCODING-CHUNK-TO-UTF8). NIL at the end of the input. A refusal is
   placed as the whole door places it: UTF-8's and US-ASCII's at the
   offending octet (%REQUIRE-UTF8-CHARS counts in the chunk, so the offset
   delivered before it is added), UTF-16's at 0, where %UTF16-TEXT puts
   every one (2026-10-21: xmlconf hst-lhs-009, o-p02fail30/31 parted on the
   position alone)."
  (loop
    (when (and (ow-eof-p w) (zerop (length (ow-raw-carry w))))
      (return nil))
    (let* ((raw (%window-read-raw w (max min (ow-chunk w))))
           (cut (%window-character-cut raw (ow-encoding w) (ow-eof-p w))))
      (setf (ow-raw-carry w) (subseq raw cut))
      (when (plusp cut)
        (let ((utf8 (%window-offset-errors
                     (if (member (ow-encoding w) '(:utf-8 :ascii)) (ow-offset w) 0)
                     (ow-source w)
                     (lambda ()
                       (coerce (%encoding-chunk-to-utf8 (if (= cut (length raw)) raw (subseq raw 0 cut))
                                                        (ow-encoding w) (ow-source w))
                               'octets)))))
          (incf (ow-offset w) (length utf8))
          (return utf8))))))

(defun %window-exhausted-p (w)
  "Has W delivered its last octet — the input read to its end, nothing
   carried and nothing held back?"
  (and (ow-eof-p w)
       (zerop (length (ow-raw-carry w)))
       (zerop (length (ow-held w)))))

(defun %window-next-octets (w min)
  "W's next run of PREPARED octets — %WINDOW-UTF8-CHUNK's, after any octet
   held back, with XML 1.1's document-wide rules applied when the head said
   1.1 (%REQUIRE-XML-1.1-UNRESTRICTED, %REWRITE-LINE-ENDS: the per-chunk half
   of %XML-1.1-LINE-ENDS). Under 1.1 a CR that ends a run is held back to
   the next, so CR NEL across the cut is still one line end (XML 1.1
   §2.11). NIL when W is exhausted; possibly empty."
  (let* ((held (ow-held w))
         (base (- (ow-offset w) (length held)))
         (utf8 (%window-utf8-chunk w min)))
    (when (or utf8 (plusp (length held)))
      (setf (ow-held w) (make-array 0 :element-type '(unsigned-byte 8)))
      (let ((octets (if (plusp (length held))
                        (concatenate 'octets held (or utf8 #()))
                        utf8)))
        (if (string/= (ow-version w) "1.1")
            octets
            (let ((n (length octets)))
              (when (and (not (ow-eof-p w)) (plusp n) (= (aref octets (1- n)) 13))
                (setf (ow-held w) (subseq octets (1- n))
                      octets (subseq octets 0 (1- n))))
              (let ((first (%window-offset-errors
                            base (ow-source w)
                            (lambda () (%require-xml-1.1-unrestricted octets 0 (ow-source w))))))
                (if first (coerce (%rewrite-line-ends octets first) 'octets) octets))))))))

(defun %window-prefix-p (bytes i n pattern)
  "Does PATTERN (a string of ASCII) start at I in BYTES below N? Second
   value T when BYTES end first having matched so far — not yet known."
  (declare (type octets bytes) (type fixnum i n) (type simple-string pattern))
  (let ((m (length pattern)))
    (loop for k from 0 below m
          do (cond ((>= (+ i k) n) (return-from %window-prefix-p (values nil t)))
                   ((/= (aref bytes (+ i k)) (char-code (char pattern k)))
                    (return-from %window-prefix-p (values nil nil)))))
    (values t nil)))

(defun %window-text-end (bytes i n)
  "The end of the character-data token starting at I in BYTES below N —
   the `<' after it that opens no CDATA section, with every CDATA section on
   the way skipped to its `]]>' (SCAN-TEXT reads text and CDATA as ONE run)
   — or NIL when it does not end below N. XML 1.0 §2.4: character data holds
   no literal `<'; §2.7: a CDATA section ends at the first `]]>'."
  (declare (type octets bytes) (type fixnum i n) (optimize speed))
  (loop
    (let ((lt (position 60 bytes :start i :end n)))
      (unless lt (return nil))
      (multiple-value-bind (cdata unknown) (%window-prefix-p bytes lt n "<![CDATA[")
        (cond (unknown (return nil))
              ((not cdata) (return lt))
              (t (let ((close (search #(93 93 62) bytes :start2 (+ lt 9) :end2 n)))
                   (unless close (return nil))
                   (setf i (+ close 3)))))))))

(defun %window-tag-end (bytes i n)
  "The index past the `>' that ends the tag whose name starts at I in BYTES
   below N, stepping over quoted attribute values (XML 1.0 §3.1: a `>' may
   sit in one, a `<' may not), or NIL when it does not end below N."
  (declare (type octets bytes) (type fixnum i n) (optimize speed))
  (let ((quote nil))
    (declare (type (or null (unsigned-byte 8)) quote))
    (loop for k from i below n
          for b = (aref bytes k)
          do (cond (quote (when (= b quote) (setf quote nil)))
                   ((or (= b 34) (= b 39)) (setf quote b))
                   ((= b 62) (return (1+ k)))))))

(defun %window-token-end (bytes i n)
  "The index past the token SCAFFOLD-SCAN's main loop reads from I in BYTES
   below N — character data (and the CDATA sections it runs through), a
   comment, a PI (the XML declaration among them), a DOCTYPE, or a tag — or
   NIL when it does not complete below N. CONSERVATIVE by construction: what
   it cannot place (a `<!' that opens none of the three, a prefix cut by N)
   is incomplete, which costs the window a larger buffer and never a token
   cut in two (docs/backlog/full-streaming.xhtml G1).

   Dispatched on the octet after the `<': a tag, the common token, is known
   by it, without trying the four prefixes first (2026-10-21, measured: the
   prefix tests were a seventh of a streamed scan)."
  (declare (type octets bytes) (type fixnum i n))
  (flet ((at (pattern)
           (multiple-value-bind (yes unknown) (%window-prefix-p bytes i n pattern)
             (when unknown (return-from %window-token-end nil))
             yes))
         (past (pattern from)
           (let ((p (search pattern bytes :start2 (min from n) :end2 n)))
             (and p (+ p (length pattern))))))
    (cond ((/= (aref bytes i) 60) (%window-text-end bytes i n))
          ;; a `<' that ends BYTES may open anything: not yet known
          ((>= (1+ i) n) nil)
          ((= (aref bytes (1+ i)) 33)          ; `<!'
           (cond ((at "<![CDATA[") (%window-text-end bytes i n))
                 ((at "<!--") (past #(45 45 62) (+ i 4)))
                 ((at "<!DOCTYPE") (let ((end (%doctype-end bytes i))) (and end (<= end n) end)))
                 (t nil)))
          ((= (aref bytes (1+ i)) 63)          ; `<?'
           (past #(63 62) (+ i 2)))
          (t (%window-tag-end bytes (1+ i) n)))))

(defun %window-safe-end (bytes start eof-p)
  "Where SCAFFOLD-SCAN may read BYTES to from START: the end of the last
   COMPLETE token (%WINDOW-TOKEN-END), or all of BYTES at the end of the
   input (EOF-P), where an unfinished token is the scanner's to refuse."
  (let ((n (length bytes)) (i start))
    (if eof-p
        n
        (loop
          (when (>= i n) (return i))
          ;; an end that does not advance is no token: stop, never spin
          ;; (a lexer broken to answer I itself hung the producer, 2026-10-21)
          (let ((end (%window-token-end bytes i n)))
            (if (and end (> end i)) (setf i end) (return i)))))))

(defun %window-head (w)
  "W's first buffer, PREPARED: the raw octets read until the XML
   declaration has ended (its `>') so %DOCUMENT-ENCODING can decide, cut at
   a character boundary and given to %TO-UTF8 — the BOM, Appendix F's sniff,
   the declared encoding's agreement and check, the declaration rewritten;
   then UTF-8 read on until the PROLOG is whole (%PROLOG-WALK), so the DOCTYPE
   arrives entire; then %PREPARE-UTF8-DOCUMENT over all of it — 1.1's line
   ends and the DOCTYPE made whole, under the version the head declares.
   Sets W's encoding, version and PIN (the DOCTYPE's end: its declarations
   are spans into it)."
  (let ((raw (%window-read-raw w (ow-chunk w))))
    ;; an octet PAST the `>': in UTF-16LE its character's second octet
    ;; follows it, and the cut would carry the `>' away (2026-10-21)
    (loop until (or (ow-eof-p w)
                    (let ((gt (position 62 raw))) (and gt (< (1+ gt) (length raw)))))
          do (setf (ow-raw-carry w) raw
                   raw (%window-read-raw w (ow-chunk w))))
    (setf (ow-encoding w) (%document-encoding raw))
    (let* ((cut (%window-character-cut raw (ow-encoding w) (ow-eof-p w)))
           (utf8 (progn (setf (ow-raw-carry w) (subseq raw cut))
                        (coerce (%to-utf8 (subseq raw 0 cut) (ow-source w)) 'octets))))
      (setf (ow-offset w) (length utf8))
      (loop while (and (null (nth-value 2 (%prolog-walk utf8)))
                       (not (and (ow-eof-p w) (zerop (length (ow-raw-carry w))))))
            do (let ((more (%window-utf8-chunk w (length utf8))))
                 (when more (setf utf8 (concatenate 'octets utf8 more)))))
      (setf (ow-version w) (%document-xml-version utf8))
      (let ((n (length utf8)))
        (when (and (string= (ow-version w) "1.1") (plusp n) (= (aref utf8 (1- n)) 13)
                   (not (and (ow-eof-p w) (zerop (length (ow-raw-carry w))))))
          (setf (ow-held w) (subseq utf8 (1- n))
                utf8 (subseq utf8 0 (1- n)))))
      (let ((head (%prepare-utf8-document utf8 (ow-source w))))
        (multiple-value-bind (dstart dend) (%prolog-walk head)
          (setf (ow-pin w) (if (and dstart dend) dend 0)))
        head))))

(defun close-octet-window (w)
  "Release W's input. Idempotent."
  (let ((close (ow-close w)))
    (when close
      (setf (ow-close w) nil)
      (funcall close))))

(defun open-octet-window (input &key (chunk *stream-window-octets*) source)
  "A bounded reader of INPUT, a pathname or an octet vector, refilled CHUNK
   octets at a time: (values WINDOW HEAD), HEAD the prepared first buffer
   (%WINDOW-HEAD) for SCAFFOLD-PARSE :PREPARED T :WINDOW WINDOW. SOURCE is
   what the DTD's system identifiers resolve against and refusals name.
   Close with CLOSE-OCTET-WINDOW; an error reading the head closes it here.
   docs/backlog/full-streaming.xhtml G1 (2026-10-21)."
  (multiple-value-bind (read close length) (%window-reader input)
    (let ((w (make-octet-window :read read :close close :chunk (max 1 chunk)
                                :length length :source source))
          (done nil))
      (unwind-protect
           (let ((head (%window-head w)))
             (setf done t)
             (values w head))
        (unless done (close-octet-window w))))))

(defun %window-compact-decoded (doc scopes xml-uri-off)
  "Rebuild DOC's decoded side buffer holding only what a scan between
   tokens still reads from it — the namespace scopes' decoded spans and the
   `xml' URI at XML-URI-OFF (-1 when never made) — and rewrite those offsets;
   returns the new XML-URI-OFF. Without it the side buffer grows by every
   decoded reference, CR and normalised value in the document (no index, so
   nothing else is kept: the producer copies each run out as it passes)."
  (let* ((dec (sd-decoded doc))
         (saved (subseq dec 0 (fill-pointer dec))))
    (setf (fill-pointer dec) 0)
    (flet ((keep (off len)
             (prog1 (fill-pointer dec)
               (loop for k from off below (+ off len)
                     do (vector-push-extend (aref saved k) dec)))))
      (dolist (e scopes)
        (destructuring-bind (doff dlen uoff ulen udec ddec) e
          (when (and ddec (plusp dlen)) (setf (first e) (keep doff dlen)))
          (when (and udec (plusp ulen)) (setf (third e) (keep uoff ulen)))))
      (if (= xml-uri-off -1) -1 (keep xml-uri-off 36)))))

(defun %window-refill (w bytes i n doc scopes stack xml-uri-off)
  "SCAFFOLD-SCAN's refill, at the top of its main loop with no entity open:
   BYTES is read up to I, which is a token boundary. Answer (values BUFFER
   I N XML-URI-OFF) for the scan to go on with — the ones it has, BYTES I N
   XML-URI-OFF unchanged, without a window (W NIL) or once W is exhausted,
   so the scan's side of the refill is one assignment and no branch (its
   complexity ceiling, 2026-10-21).

   BUFFER is [the PIN: the prolog through the DOCTYPE, whose declarations
   are spans into it] [the LIVE spans: each open element's name, and each
   namespace scope's prefix and URI written in BYTES — relocated here, the
   frames and scope entries rewritten in place] [BYTES' unread tail, then
   W's next octets, read until it holds a complete token]. N is the end of
   the last complete token (%WINDOW-SAFE-END), so no token the scanner reads
   inline meets the buffer's end. The decoded side buffer is compacted to
   what the scopes still read (%WINDOW-COMPACT-DECODED). BUFFER becomes
   DOC's source, and W's BASE keeps error positions in the document's
   coordinates. docs/backlog/full-streaming.xhtml G1 (2026-10-21)."
  (unless w
    (return-from %window-refill (values bytes i n xml-uri-off)))
  (let ((tail (subseq bytes i)))
    (loop
      (when (and (plusp (length tail))
                 (plusp (or (%window-token-end tail 0 (length tail)) 0)))
        (return))
      (let ((more (%window-next-octets w (max 1 (length tail)))))
        (unless more (return))
        ;; straight into octets: by way of a general vector, every octet
        ;; was boxed and unboxed (measured, 2026-10-21)
        (setf tail (concatenate 'octets tail more))))
    (when (and (zerop (length tail)) (%window-exhausted-p w))
      (return-from %window-refill (values bytes i n xml-uri-off)))
    (let* ((pin (ow-pin w))
           (live (make-array 64 :element-type '(unsigned-byte 8) :fill-pointer 0 :adjustable t))
           (moved-frames '()))
      (flet ((move (off len)
               (prog1 (+ pin (fill-pointer live))
                 (loop for k from off below (+ off len)
                       do (vector-push-extend (aref bytes k) live)))))
        (dolist (f stack)
          ;; an open element's frame, a simple vector (internal record of 2026-12-01 R2):
          ;; its name spans at 3 to 6, their buffer at 7
          (when (eq (svref f 7) bytes)
            (setf (svref f 3) (move (svref f 3) (svref f 4))
                  (svref f 5) (move (svref f 5) (svref f 6)))
            (push f moved-frames)))
        (dolist (e scopes)
          (destructuring-bind (doff dlen uoff ulen udec ddec) e
            (when (and (not ddec) (plusp dlen) (>= doff pin)) (setf (first e) (move doff dlen)))
            (when (and (not udec) (plusp ulen) (>= uoff pin)) (setf (third e) (move uoff ulen))))))
      (let* ((start (+ pin (fill-pointer live)))
             (new (make-array (+ start (length tail)) :element-type '(unsigned-byte 8))))
        (replace new bytes :end2 pin)
        (replace new live :start1 pin)
        (replace new tail :start1 start)
        (dolist (f moved-frames) (setf (svref f 7) new))
        (setf (sd-source doc) new)
        (incf (ow-base w) (- i start))
        (values new start (%window-safe-end new start (%window-exhausted-p w))
                (%window-compact-decoded doc scopes xml-uri-off))))))

(defun %scan-limit (bytes window)
  "Where SCAFFOLD-SCAN's first buffer BYTES ends for the scan: all of it,
   or under a WINDOW the end of its last complete token (%WINDOW-SAFE-END)."
  (if window
      (%window-safe-end bytes 0 (%window-exhausted-p window))
      (length bytes)))

(defun %scan-entity-budget (bytes window)
  "The octets entity expansion may produce in one scan: sixteen times the
   input, at least a mebibyte (SCAFFOLD-SCAN's billion-laughs defence) —
   the INPUT's length, which under a WINDOW is its reader's, not the first
   buffer's."
  (max 1048576 (* 16 (or (and window (ow-length window)) (length bytes)))))

(defun %scan-error-position (window input-stack i)
  "A refusal's position: I, in the document's coordinates — under a WINDOW
   and outside any entity, its buffer's BASE plus I. With I 0, where the
   buffer starts in the document: %SCAN-XML-DECLARATION's ORIGIN."
  (if (and window (null input-stack)) (+ (ow-base window) i) i))

(declaim (inline %xml-1.0-char-p))
(defun %xml-1.0-char-p (value)
  "Is VALUE a Char per XML 1.0 Fifth Edition §2.2?

     Char ::= #x9 | #xA | #xD | [#x20-#xD7FF]
            | [#xE000-#xFFFD] | [#x10000-#x10FFFF]

   A TOP-LEVEL PREDICATE rather than an inline test inside
   SCAFFOLD-SCAN, and that is not only tidiness: SCAFFOLD-SCAN's
   cyclomatic complexity is ratcheted (ceiling 316 then; see
   tools/crap-cc-ledger.lisp for the live one), and six more
   branches in the scanner body broke it. Extracting the decision
   keeps the scanner's own branching unchanged and puts the rule
   somewhere it can be read on its own.

   THIS IS WHERE THE XML 1.0 / 1.1 CHOICE LIVES (F&O appendix D entry
   45; rule :FO30-D-PARSE-XML-FRAGMENT-PARSER-VERSION). XML 1.1 would
   additionally admit #x1-#x8, #xB, #xC and #xE-#x1F here. 1.0 is
   chosen because this scanner's line-end handling is already 1.0 —
   CR and CRLF normalised, NEL and LS left alone — and switching would
   have changed the text content of every document carrying a NEL."
  (declare (type (integer 0) value))
  (or (= value #x9) (= value #xA) (= value #xD)
      (<= #x20 value #xD7FF)
      (<= #xE000 value #xFFFD)
      (<= #x10000 value #x10FFFF)))

(defun %text-control-clean (b clean fail)
  "One content byte below #x20: refuse it unless it is tab, LF or CR,
   and return the updated CLEAN flag (CR forces the decode path, as
   before).

   CALLED ONLY BEHIND `(< b #x20)`, which is what makes this affordable
   on the hot path. The text loop ALREADY tested every content byte for
   CR; `(< b #x20)` subsumes that test at the same cost, so the common
   case — ordinary text — pays exactly what it paid before, and the
   call happens only for bytes that were already going to be examined.

   That distinction is the one the loop's own comment records: a CALL
   PER BYTE cost 21% of the event scan on xmark4. This is a call per
   CONTROL byte, which in a pretty-printed document means per newline,
   not per character.

   Returning CLEAN rather than testing it at the call site keeps
   SCAFFOLD-SCAN's branch count unchanged — the function sits on a
   cyclomatic ratchet at its ceiling (see %XML-1.0-CHAR-P)."
  (cond ((= b #x0D) nil)
        ((or (= b #x09) (= b #x0A)) clean)
        (t (funcall fail
                    (format nil "character #x~2,'0X is not a Char (XML 1.0 §2.2)" b)))))

(defparameter +text-stop-octets+
  (make-octet-set (lambda (b) (or (= b 60) (= b 38) (= b 93)
                                  (and (< b #x20) (/= b 9) (/= b 10)))))
  "The octets SCAFFOLD-SCAN's character-data loop must look at: `<' ends
   the run, `&' starts a reference, `]' may start `]]>', and the controls
   below #x20 but tab and LF — CR, which forces the decode path, and the
   rest, which are refused (%TEXT-CONTROL-CLEAN). Tab, LF and every octet from #x20 up (#x80 and
   above included: the door has validated them) need nothing, and the loop
   skips them %FIND-IN-OCTET-SET at a time — sixteen a step where sb-simd
   loads. Measured 2026-10-10 (narrative scaffold-simd): an octet at a
   time, with the `]]>' match a local call per octet, the loop was 11% of
   a parse of the XSLT 3.0 Recommendation's source.")

(declaim (type octet-set +text-stop-octets+))

(defparameter +ascii-name-class+
  (let ((tbl (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)))
    ;; bit 0 = NameStartChar, bit 1 = NameChar (XML 1.0 §2.3, ASCII half)
    (flet ((mark (ch bits) (setf (aref tbl (char-code ch))
                                 (logior (aref tbl (char-code ch)) bits))))
      (loop for c from (char-code #\A) to (char-code #\Z) do (mark (code-char c) 3))
      (loop for c from (char-code #\a) to (char-code #\z) do (mark (code-char c) 3))
      (mark #\: 3) (mark #\_ 3)
      (loop for c from (char-code #\0) to (char-code #\9) do (mark (code-char c) 2))
      (mark #\- 2) (mark #\. 2))
    tbl)
  "One byte per ASCII code: bit 0 NameStartChar, bit 1 NameChar.

   A TABLE rather than a comparison chain, and the difference was
   measured rather than assumed: the chain cost +13.4% on a
   name-dense 7.3 MB document (40,000 elements x 3 names), which is
   the kind of number that decides whether a correctness fix is worth
   taking at all.")
(declaim (type (simple-array (unsigned-byte 8) (128)) +ascii-name-class+))

(defun %require-non-ascii-name (bytes start end fail)
  "Refuse the name BYTES[START,END), which holds a byte >= #x80, unless
   every character is a NameChar and the first a NameStartChar (XML 1.0
   §2.3), judged by the one implementation of those productions
   (CL-XML-VOCABULARIES/XML-NAMES). Malformed UTF-8 has already been
   refused at the door (%REQUIRE-UTF8-CHARS)."
  (let ((s (cl-xml-vocabularies/text:decode-octets bytes :start start :end end :errorp t)))
    (loop for c across s
          for first = t then nil
          unless (if first
                     (cl-xml-vocabularies/xml-names:name-start-char-p c)
                     (cl-xml-vocabularies/xml-names:name-char-p c))
            do (funcall fail
                        (format nil "name contains U+~4,'0X, which is not a ~:[NameChar~;NameStartChar~] (XML 1.0 §2.3)"
                                (char-code c) first)))))

(defun %require-xml-name (bytes start end fail)
  "Refuse a name that violates XML 1.0 §2.3.

   THE ASCII HALF IS ENFORCED HERE, byte by byte, from a class table;
   a name holding ANY byte >= #x80 is then decoded and judged whole by
   %REQUIRE-NON-ASCII-NAME. Until 2026-10-07 every such byte was ACCEPTED
   without decoding — a declared deviation, on the ground that decoding
   every name on the hottest path to refuse rare inputs cost too much.
   The cost argument holds for ASCII names, which still never decode; it
   never covered the rare names themselves, and QT3 fn-doc-27/28 are two
   (`germanÃ¼umlaut': U+00BC is no NameChar, so the document is not
   well-formed and fn:doc owes FODC0002).

   The ASCII half's measurement still stands: `<1a/>', `<-a/>',
   `<.a/>', `<a$b/>', `<a(b/>', `<a,b/>' and `<a'b/>' all parsed before
   it existed (2026-08-28).

   A RANGE CHECK AFTER THE NAME IS DELIMITED, not a test inside the
   scanning loop, for the reason %REQUIRE-CLEAN-CONTENT gives at the
   CDATA door: SCAFFOLD-SCAN sits on a cyclomatic ratchet at its
   ceiling, and a call adds no branch where an inline test adds one.
   One call per NAME, not per byte.

   Note what the loop's own delimiters already guarantee: it stops on
   space, tab, LF and CR, so a byte below #x20 reaching a name cannot
   be legal whitespace — it is always an illegal control, and needs no
   exception carved for it here."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes)
           (type fixnum start end)
           (optimize (speed 3) (safety 0)))
  (let ((tbl +ascii-name-class+)
        (wide nil))
    (declare (type (simple-array (unsigned-byte 8) (128)) tbl))
    (when (< start end)
      (let ((b (aref bytes start)))
        (cond ((>= b #x80) (setf wide t))
              ((not (logbitp 0 (aref tbl b)))
               (funcall fail
                        (format nil "name begins with #x~2,'0X, which is not a NameStartChar (XML 1.0 §2.3)" b)))))
      (loop for k of-type fixnum from (1+ start) below end
            for b of-type (unsigned-byte 8) = (aref bytes k)
            do (cond ((>= b #x80) (setf wide t))
                     ((not (logbitp 1 (aref tbl b)))
                      (funcall fail
                               (format nil "name contains #x~2,'0X, which is not a NameChar (XML 1.0 §2.3)" b)))))
      (when wide (%require-non-ascii-name bytes start end fail)))))

(defparameter +name-octet-class+
  (let ((tbl (make-array 256 :element-type '(unsigned-byte 8) :initial-element 4)))
    ;; 0 ends a name (white space, `>', `/', `=', `?'); 1 a NameStartChar
    ;; (so a NameChar too); 2 a NameChar only; 3 the colon; 4 what the full
    ;; check must judge: #x80 and above, an ASCII octet that is no NameChar
    (dolist (b '(32 10 9 13 62 47 61 63)) (setf (aref tbl b) 0))
    (loop for b from 0 below 128
          for c = (aref +ascii-name-class+ b)
          do (cond ((= b 58) (setf (aref tbl b) 3))
                   ((logbitp 0 c) (setf (aref tbl b) 1))
                   ((logbitp 1 c) (setf (aref tbl b) 2))))
    tbl)
  "One octet's place in a tag's name, for %SCAN-QNAME-END: 0 ends it, 1
   NameStartChar, 2 NameChar only, 3 the colon, 4 for the full check
   (%REQUIRE-XML-NAME) — +ASCII-NAME-CLASS+'s bits and the name's
   delimiters in one table.")

(declaim (type (simple-array (unsigned-byte 8) (256)) +name-octet-class+))

(defun %scan-qname-end (bytes i n)
  "(values END COLON JUDGE): the end of the name that starts at I in BYTES
   (N the scan's limit) — the first octet that ends a name, white space,
   `>', `/', `=' or `?' — its LAST colon's index, or -1, and whether the
   name needs the full check of XML 1.0 §2.3 (`Name ::= NameStartChar
   (NameChar)*'), %REQUIRE-XML-NAME: true when it holds an octet the table
   does not vouch for, or does not start with a NameStartChar.

   ONE WALK, ONE TABLE (internal record of 2026-12-01 R1, decision of 2026-12-01). SCAFFOLD-SCAN's QNAME
   walked the name testing each octet against eight delimiters with MEMBER,
   then %REQUIRE-XML-NAME walked it again through +ASCII-NAME-CLASS+: 5% of
   a parse of xmark4, the name octets read twice. +NAME-OCTET-CLASS+ answers
   both questions an octet at a time, so a name of ASCII NameChars that
   starts with a NameStartChar — nearly every name — is delimited and judged
   in the one walk; any other (an octet of #x80 or above, an ASCII octet no
   NameChar, a first octet no NameStartChar) goes to %REQUIRE-XML-NAME
   whole (%REQUIRE-JUDGED-XML-NAME), its refusal, message and position as
   before. Route A's scan takes the name's end by memchr3 and never asks the
   second question at all (internal record of 2026-12-01 s1-route-a.txt); this asks it, of the
   octets it concerns, in the walk that finds the end."
  (declare (type octets bytes) (type fixnum i n) (optimize speed))
  (let ((tbl +name-octet-class+) (start i) (colon -1) (judge nil))
    (declare (type fixnum start colon))
    (loop while (< i n)
          do (case (aref tbl (aref bytes i))
               (0 (return))
               (3 (setf colon i))
               (4 (setf judge t)))
             (incf i))
    (values i colon (or judge (and (< start i) (/= 1 (aref tbl (aref bytes start))))))))

(declaim (inline %require-judged-xml-name))

(defun %require-judged-xml-name (judge bytes start end fail)
  "%REQUIRE-XML-NAME of the name BYTES[START,END) when JUDGE (%SCAN-QNAME-END's
   third value) says the table could not vouch for it. INLINE: SCAFFOLD-SCAN
   asks it of every name, and a name the table vouched for costs one test."
  (when judge (%require-xml-name bytes start end fail)))

(defun %require-clean-content (bytes start end fail)
  "Refuse any byte in [START,END) below #x20 other than tab/LF/CR.

   The RANGE form of %TEXT-CONTROL-CLEAN, for the two content loops
   that never look at their bytes at all: a CDATA run and (before
   2026-08-28) a PI body are delimited by MATCHES alone, so there was
   no existing per-byte test to subsume and adding one inline would
   have grown SCAFFOLD-SCAN's ratcheted branch count. A single call
   after the run is delimited adds none.

   THE REVIEW THAT ADDED THIS is the reason it exists: 92fd186 said
   `three doors, one production` — text, comments, attribute values —
   and measurement found CDATA sections and PI content accepting
   literal #x1/#xB while the three named doors refused them. The
   enumeration stopped early, which is this session's recurring
   defect shape, this time in a commit message that sounded complete."
  (loop for k from start below end
        for b = (aref bytes k)
        do (when (and (< b #x20)
                      (/= b #x09) (/= b #x0A) (/= b #x0D))
             (funcall fail
                      (format nil "character #x~2,'0X is not a Char (XML 1.0 §2.2)" b)))))

(defun %attr-value-clean (b clean fail)
  "The same rule for one attribute-value byte below #x27, returning the
   updated CLEAN flag.

   The guard is `(< b #x27)` rather than `(< b #x20)` because this loop
   already had to notice `&` (#x26) as well as tab/LF/CR, and one
   comparison covering both is cheaper than two. The cost is that
   SPACE and a few punctuation bytes also reach here and return CLEAN
   unchanged; attribute values are short and this is not the character
   -data path."
  (cond ((= b #x26) nil)                          ; &
        ((or (= b #x09) (= b #x0A) (= b #x0D)) nil)
        ((>= b #x20) clean)
        (t (funcall fail
                    (format nil "character #x~2,'0X is not a Char (XML 1.0 §2.2)" b)))))

(defun %require-xml-1.0-char (value hex fail)
  "Refuse VALUE unless it is a Char; FAIL is the scanner's own failure
   closure, which carries the byte position.

   The BRANCH lives here rather than at the call site, and that is
   deliberate: SCAFFOLD-SCAN's cyclomatic complexity is ratcheted
   (ceiling 316 then; the live number is its row in
   tools/crap-cc-ledger.lisp — 232 since 2026-10-02) and it was already at it, so even the single `unless`
   this replaces pushed it to 317. A plain call adds none. The ratchet
   is doing its job — a function that large should not grow a branch
   for a rule that can live in a predicate."
  ;; XML 1.1 §2.2: a reference may name any of [#x1-#x1F] — the
  ;; RestrictedChars a 1.1 document must write AS references
  (unless (or (%xml-1.0-char-p value)
              (and (<= 1 value #x1F) (string= *scan-xml-version* "1.1")))
    ;; Tagged in passing, so every FAIL closure (the scanner's, the
    ;; DTD reader's) carries the kind without a signature change.
    (handler-bind ((scaffold-error (lambda (c) (setf (scaffold-error-kind c) :char-reference))))
      (funcall fail
               ;; ~:* here once backed the argument pointer onto HEX
               ;; itself, so the hex branch printed `&#xT;` — the one
               ;; datum the message exists to carry, destroyed on the
               ;; path every hex-written reference takes. Found by the
               ;; 2026-08-28 appendix F review reading an actual
               ;; refusal; no test ever asserted on the message, only
               ;; on the code, which is how it survived a green gate.
               (format nil "character reference &#~:[~d~;x~x~]; is not a Char (XML 1.0 §2.2)"
                       hex value)))))

(defun %require-comment-text (bytes start end fail)
  "Refuse a comment body BYTES[START,END) that holds `--' or ends in `-'.

     Comment ::= '<!--' ((Char - '-') | ('-' (Char - '-')))* '-->'

   XML 1.0 §2.5 — \"the string `--' (double-hyphen) MUST NOT occur within
   comments\", and the production refuses `--->' as well, since its body
   ends in a `-' the closing delimiter cannot absorb.

   THE WELL-FORMEDNESS PREDICATES BELOW (narrative
   scaffold-wellformedness-2026-10) share one shape and one reason. Each
   was found by a differential against fxml over a rule set ENUMERATED
   from the spec markup (12 WFC boxes, 7 productions with an exclusion,
   4 Namespaces constraints), and each is a CALL from SCAFFOLD-SCAN made
   after the construct is delimited, never a test inside its loop:
   SCAFFOLD-SCAN sits on a cyclomatic ratchet at its ceiling (its row in
   tools/crap-cc-ledger.lisp), and a call adds no branch. A second pass
   over a comment's bytes is the price; comments are rare beside text."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes) (type fixnum start end))
  (loop for k of-type fixnum from start below end
        do (when (and (= (aref bytes k) 45)
                      (or (= (1+ k) end) (= (aref bytes (1+ k)) 45)))
             (funcall fail (if (= (1+ k) end)
                               "comment ends in `-' before `-->' (XML 1.0 §2.5)"
                               "`--' within a comment (XML 1.0 §2.5)")))))

(defun %require-pi-target (bytes start end fail)
  "Refuse the processing-instruction target BYTES[START,END) when it is
   `xml' in any case.

     PITarget ::= Name - (('X' | 'x') ('M' | 'm') ('L' | 'l'))

   XML 1.0 §2.6. The XML declaration is NOT a PI and never reaches here
   (%XML-DECLARATION-AT-P routes it to %SCAN-XML-DECLARATION), so a
   target of exactly these three letters is always the reserved name
   misused — `<r><?xml d?></r>', or an XML declaration that is not at
   the start of the document. `(logior b 32)' folds ASCII case: only
   `X'/`x' fold to 120, `M'/`m' to 109, `L'/`l' to 108."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes) (type fixnum start end))
  ;; Namespaces in XML §7: \"No entity names, processing instruction
  ;; targets, or notation names contain any colons.\"
  (when (find 58 bytes :start start :end end)
    (funcall fail "processing-instruction target contains a colon (Namespaces in XML §7)"))
  (when (and (= (- end start) 3)
             (= (logior (aref bytes start) 32) 120)
             (= (logior (aref bytes (+ start 1)) 32) 109)
             (= (logior (aref bytes (+ start 2)) 32) 108))
    (funcall fail "processing-instruction target `xml' is reserved (XML 1.0 §2.6)")))

(defun %require-pi-target-end (bytes i n fail)
  "Refuse a processing instruction whose target, ending at I in BYTES, is
   followed by neither white space nor `?>'.

     PI ::= '<?' PITarget (S (Char* - (Char* '?>' Char*)))? '?>'

   XML 1.0 §2.6 [16]: the S is not optional when anything follows the
   target. Without it `<?xmlversion='1.0' ?>' read as a PI whose target
   is `xmlversion' and whose data is `='1.0' ' (ibm24n02), and `<?_)…?>'
   as target `_' (ibm88n01)."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes) (type fixnum i n))
  (unless (and (< i n)
               (or (member (aref bytes i) '(32 10 9 13))
                   (and (= (aref bytes i) 63) (< (1+ i) n) (= (aref bytes (1+ i)) 62))))
    (funcall fail "white space or `?>' required after a processing-instruction target (XML 1.0 §2.6 [16])")))

(declaim (inline %require-close-within-entity))

(defun %confirmed-close-end (stack bytes i n)
  "The index past an end tag's name when that name CONFIRMS the open
   element's, else NIL. XML 1.0 §3 [WFC: Element Type Match]: `The Name in
   an element's end-tag MUST match the element type in the start-tag.' The
   start tag already scanned, validated and interned that name, so when
   BYTES[I, ...) holds the open element's name octets (the frame on STACK,
   its spans in this same buffer) followed by a byte that ends a name, the
   end tag needs no scan and no validation; anything else — a mismatch, an
   entity's buffer, a window's edge, nothing open — answers NIL and the
   scan takes QNAME's full path and its errors. A call, so SCAFFOLD-SCAN's
   branches stay at its ceiling (internal record of 2026-11-30 R1: the scan, the re-validation
   and the comparison were all paid at every end tag)."
  (declare (type octets bytes) (type fixnum i n))
  (let ((frame (first stack)))
    (when frame
      (let* ((poff (svref frame 3)) (plen (svref frame 4))
             (loff (svref frame 5)) (llen (svref frame 6))
             (start (if (plusp plen) poff loff))
             (len (if (plusp plen) (+ plen 1 llen) llen))
             (end (+ i len)))
        (declare (type fixnum poff plen loff llen start len end))
        (and (eq (svref frame 7) bytes)
             (< end n)
             (let ((b (aref bytes end)))
               (or (= b 62) (= b 32) (= b 10) (= b 9) (= b 13)))
             (loop for k of-type fixnum below len
                   always (= (aref bytes (+ i k)) (aref bytes (+ start k))))
             end)))))

(defun %close-tag-matches-p (confirmed poff plen loff llen open-poff open-plen open-loff open-llen
                             bytes open-buffer)
  "Does the end tag's name (POFF..LLEN in BYTES) match the open element's
   (OPEN-POFF..OPEN-LLEN in OPEN-BUFFER)? XML 1.0 §3 [WFC: Element Type
   Match]. CONFIRMED: %CONFIRMED-CLOSE-END answered, comparing these very
   octets, and the spans are the open element's own — true without a
   compare (internal record of 2026-12-01 R3, internal record of 2026-12-01 R2: SCAN-CLOSE-TAG's two SLICES-EQUAL
   after the confirmation were 0.6% of xmark4's parse). A call, so
   SCAFFOLD-SCAN's own branches do not grow."
  (or confirmed
      (and (slices-equal poff plen open-poff open-plen bytes open-buffer)
           (slices-equal loff llen open-loff open-llen bytes open-buffer))))

(defun %refuse-deep-entity-nesting (input-stack fail)
  "Refuse a reference that would open a forty-first nested entity
   (INPUT-STACK the entities open), through FAIL. SCAFFOLD-SCAN's PUSH-INPUT
   asked it inline; a call keeps that function's branches at its ceiling,
   which internal record of 2026-11-30 R1's end-tag confirmation needed one of."
  (when (> (length input-stack) 40)
    (funcall fail "entity nesting too deep")))

(defun %require-close-within-entity (input-stack stack fail)
  "Refuse a close tag read inside an entity's replacement text (INPUT-STACK
   non-empty, its innermost frame's fourth element the element depth when
   the entity was entered) that would close an element opened OUTSIDE it.

   XML 1.0 §4.3.2: a general entity referenced in content is well-formed
   when its replacement text matches [43] content — every end tag inside
   it closes a start tag inside it. The pop at the entity's end checked
   only the DEPTH it returns to, so `<!ENTITY e \"</foo><foo>\">' inside a
   `<foo>' left at the depth it entered and passed (not-wf-sa-074).
   INLINE, and one null test when no entity is being read: every close
   tag of every document passes here."
  (when (and input-stack (<= (length stack) (the fixnum (fourth (first input-stack)))))
    (funcall fail "end tag inside an entity closes an element opened outside it — the entity is not well-balanced (XML 1.0 §4.3.2)")))

(declaim (inline %attribute-replacement-byte))

(defun %attribute-replacement-byte (b attributep)
  "The byte an entity's replacement-text byte B contributes: in an
   attribute value (ATTRIBUTEP), a white space character becomes #x20.

   XML 1.0 §3.3.3, step 3: \"For an entity reference, recursively apply
   step 3 of this algorithm to the replacement text of the entity.\" and
   \"For a white space character (#x20, #xD, #xA, #x9), append a space
   character (#x20) to the normalized value.\" — so a TAB, LF or CR that
   a CHARACTER REFERENCE put into an entity's replacement text (§4.5) is
   a space once the entity is referenced from an attribute, where the
   same reference written in the attribute itself keeps its character
   (the section's Note). Until 2026-10-15 the replacement was copied
   verbatim (W3C valid-sa-108/110). INLINE, called per replacement byte."
  (declare (type (unsigned-byte 8) b))
  (if (and attributep (or (= b 9) (= b 10) (= b 13))) 32 b))

(declaim (inline %source-cr-p))

(defun %source-cr-p (b buffer source)
  "Is B, read from BUFFER, a CR the scanner must take as a line end — one
   in the document's own SOURCE? An entity's buffer reaches the scanner
   with its line ends normalised already (%ENTITY-CR-LINE-ENDS,
   %DTD-ENTITY-LITERAL), so a CR in it came from a character reference
   and is data. INLINE, asked per byte of text that is not clean."
  (and (= b 13) (eq buffer source)))

;; INLINE: these two run per NAME and per ATTRIBUTE, and their common
;; case is one comparison. Measured 2026-10-02 as calls: +2.5% on the
;; perf ratchet's scan-tags row, +6.5% on an attribute-dense document.
;; Inlining changes the compiled scanner, not its source, so the CC
;; ratchet (which reads source) is unmoved.
(declaim (inline %require-qname-colons %require-attribute-separator
                 %require-unique-attributes))

(defun %require-qname-colons (bytes start end colon fail)
  "Refuse a name BYTES[START,END) whose colons do not make a QName.
   COLON is the LAST colon's index, or -1 (SCAFFOLD-SCAN's QNAME tracks
   it already, so the colon-free name — nearly every name — costs one
   comparison).

     QName ::= PrefixedName | UnprefixedName
     PrefixedName ::= Prefix ':' LocalPart     (both NCNames)

   Namespaces in XML §3 and §7 (\"all element and attribute names
   contain either zero or one colon\"): `<:a/>', `<a:/>' and `<a:b:c/>'
   are names in XML 1.0 and not QNames."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes) (type fixnum start end colon))
  (unless (or (= colon -1)
              (and (> colon start) (< colon (1- end))
                   (not (find 58 bytes :start start :end colon))))
    (funcall fail "name is not a QName: an empty prefix or local part, or more than one colon (Namespaces in XML §3)")))

(defun %require-attribute-separator (bytes i n fail)
  "After an attribute value closes at I: refuse anything but white space,
   `>' or `/' next.

     STag ::= '<' Name (S Attribute)* S? '>'

   XML 1.0 §3.1 — the S before each Attribute is REQUIRED, so
   `<r a=\"1\"b=\"2\"/>' is not well-formed. The tag loop skips white space
   that is not there and reads the next name, which is why the scanner
   took it. End of input is left to the loop, which names it."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes) (type fixnum i n))
  (when (and (< i n) (not (member (aref bytes i) '(32 10 9 13 62 47))))
    (funcall fail "white space required between attributes (XML 1.0 §3.1)")))

(defun %normal-id-bytes-p (buffer off len)
  "Are BUFFER[OFF,+LEN) already a normalised value — no leading or
   trailing #x20, and no two adjacent?"
  (let ((end (+ off len)))
    (or (zerop len)
        (and (/= (aref buffer off) 32) (/= (aref buffer (1- end)) 32)
             (loop for k from off below (1- end)
                   never (and (= (aref buffer k) 32) (= (aref buffer (1+ k)) 32)))))))

(defun %space-collapsed (doc buffer voff vlen vdec)
  "(values OFF LEN DECODEDP): the attribute value BUFFER[VOFF,+VLEN) (VDEC:
   BUFFER is DOC's SD-DECODED) with leading and trailing #x20 discarded and
   each run of #x20 made one — XML 1.0 §3.3.3: \"If the attribute type is
   not CDATA, then the XML processor MUST further process the normalized
   attribute value by discarding any leading and trailing space (#x20)
   characters, and by replacing sequences of space (#x20) characters by a
   single space (#x20) character.\" — and the xml:id Recommendation's
   normalisation, which is the same. The value has had the CDATA pass
   already (TAB, LF and CR are #x20), and #x20 never occurs inside a
   multi-byte UTF-8 character, so the bytes are worked directly.

   A value already normal keeps its slice (David, 2026-10-07: set aside
   only when NOT already normal; gap 159 pins it by the record's decoded
   flag); any other is copied into SD-DECODED."
  (if (%normal-id-bytes-p buffer voff vlen)
      (values voff vlen vdec)
      (let* ((out (sd-decoded doc))
             (start (fill-pointer out))
             (pending nil))
        (loop for k from voff below (+ voff vlen)
              for b = (aref buffer k)
              do (if (= b 32)
                     (setf pending (> (fill-pointer out) start))
                     (progn (when pending (%decoded-push 32 out) (setf pending nil))
                            (%decoded-push b out))))
        (values start (- (fill-pointer out) start) t))))

(defun %xml-id-normalized (doc bytes apoff aplen aloff allen voff vlen vdec)
  "The scanner's raw attribute entry (APOFF APLEN ALOFF ALLEN VOFF VLEN
   VDEC), with an xml:id attribute's value NORMALISED — leading and
   trailing spaces removed, each internal run of spaces made one: the
   xml:id Recommendation's processor applies attribute value normalisation
   to it, and its normalised value is the attribute's value. This scanner
   is one (decided 2026-10-07, narrative qt3-frontier-2026-10): the ID
   lookup already normalised, but the attribute kept its padding, which
   matched neither of QT3 fn-doc-37's accepted answers. XSLT 3.0 §11.3
   already requires it of a CONSTRUCTED xml:id, so no unnormalised xml:id
   can now arise anywhere.

   AT PARSE, so every door downstream — accessors, the blits that copy
   source bytes past them, both serialisers, C14N — sees one value. The
   value has had XML 1.0 §3.3.3's CDATA normalisation already (tab, LF and
   CR are #x20), so only spaces remain to trim and collapse, and that
   works on UTF-8 bytes directly: #x20 never occurs inside a multi-byte
   character. A value already normal is returned untouched, its slice
   intact (%NORMAL-ID-BYTES-P); any other attribute too, at the cost of a
   five-byte compare."
  (flet ((entry (o l d) (list apoff aplen aloff allen o l d)))
    (let ((buffer (if vdec (sd-decoded doc) bytes)))
      (if (not (and (= aplen 3) (= allen 2)
                    (= (aref bytes apoff) 120) (= (aref bytes (+ apoff 1)) 109)
                    (= (aref bytes (+ apoff 2)) 108)
                    (= (aref bytes aloff) 105) (= (aref bytes (+ aloff 1)) 100)))
          (entry voff vlen vdec)
          (multiple-value-call #'entry (%space-collapsed doc buffer voff vlen vdec))))))

(defun %require-namespace-binding (doc bytes poff plen prefixedp voff vlen vdec fail)
  "Refuse a namespace declaration the Namespaces constraints forbid.
   PREFIXEDP: `xmlns:P' (P at BYTES[POFF,+PLEN)) rather than `xmlns'; the
   value at VOFF,VLEN of SD-DECODED when VDEC, else of BYTES.

   Namespaces in XML §3, Namespace constraint: Reserved Prefixes and
   Namespace Names — `xml' MAY be declared but only to its own name, and
   no other prefix (nor the default) may be bound to it; `xmlns' MUST NOT
   be declared, and nothing may be bound to its name. Namespace
   constraint: No Prefix Undeclaring (Namespaces in XML 1.0 §5, the 1.0 rule) — `xmlns:p=\"\"'.

   Neither reserved name is compared unless the LENGTH matches (36 and
   29 octets), so an ordinary declaration costs two integer tests."
  (let ((value-buffer (if vdec (sd-decoded doc) bytes)))
    (flet ((prefix-is (s) (and (= plen (length s))
                               (loop for c across s for k from poff
                                     always (= (aref bytes k) (char-code c)))))
           (value-is (s) (and (= vlen (length s))
                              (loop for c across s for k from voff
                                    always (= (aref value-buffer k) (char-code c))))))
      (let ((xml-ns "http://www.w3.org/XML/1998/namespace")
            (xmlns-ns "http://www.w3.org/2000/xmlns/"))
        (cond ((and prefixedp (prefix-is "xmlns"))
               (funcall fail "the prefix xmlns MUST NOT be declared (Namespaces in XML §3)"))
              ((and prefixedp (prefix-is "xml"))
               (unless (value-is xml-ns)
                 (funcall fail "the prefix xml MUST NOT be bound to any other namespace name (Namespaces in XML §3)")))
              ((value-is xml-ns)
               (funcall fail "the XML namespace name MUST NOT be bound to any prefix but xml (Namespaces in XML §3)"))
              ((value-is xmlns-ns)
               (funcall fail "the xmlns namespace name MUST NOT be declared (Namespaces in XML §3)"))
              ;; XML Names 1.1 §6.1 allows the undeclaration, in a
              ;; 1.1 document only
              ((and prefixedp (zerop vlen) (string/= *scan-xml-version* "1.1"))
               (funcall fail "a prefix cannot be undeclared in XML 1.0 (Namespaces in XML §5)")))))))

(defun %scope-uri-for-prefix (doc bytes scopes poff plen)
  "The namespace name SCOPES binds to the prefix BYTES[POFF,+PLEN), as a
   string, or NIL — SCAFFOLD-SCAN's RESOLVE, answering with the value
   rather than writing a column (an index-free scan has no column)."
  (loop for (spoff splen uoff ulen udec pdec) in scopes
        when (slices-equal poff plen spoff splen
                           bytes (if pdec (sd-decoded doc) (sd-source doc)))
          return (sd-string doc uoff ulen udec)))

(defun %require-prefix-still-bound (ulen fail)
  "Refuse a prefixed name whose innermost binding (namespace name ULEN
   octets long) is an UNDECLARATION — `xmlns:p=\"\"', which XML Names 1.1
   §6.1 admits in a 1.1 document (%REQUIRE-NAMESPACE-BINDING).
   XML Names 1.1 §5, Namespace constraint: Prefix Declared — the
   prefix \"MUST have been declared in a namespace declaration attribute
   in either the start-tag of the element where the prefix is used or in
   an ancestor element … Furthermore, the attribute value in the
   innermost such declaration MUST NOT be an empty string.\" (eduni
   rmt-ns11-005: `<a:bar xmlns:a=\"\"/>'.) A call, not a branch, inside
   SCAFFOLD-SCAN's ratcheted body."
  (when (zerop ulen)
    (funcall fail "the prefix is used where it has been undeclared (XML Names 1.1 §5, NSC: Prefix Declared)")))

(defparameter +unique-attributes-pairwise-limit+ 16
  "The most attributes, or namespace declarations, one start tag's uniqueness
   check compares pairwise (%REQUIRE-UNIQUE-ATTRIBUTES-1); past it a table
   keyed by name answers, so the check is linear in the tag.")

(defun %require-unique-declarations (declarations fail)
  "Refuse a start tag declaring one prefix (or the default namespace) twice —
   DECLARATIONS its (PREFIX . URI) pairs; XML 1.0 §3.1, WFC: Unique Att Spec,
   since a declaration is an attribute. Prefixes compare as STRING= compares
   them; past +UNIQUE-ATTRIBUTES-PAIRWISE-LIMIT+ declarations through a table
   of their STRINGs, the same comparison."
  (flet ((refuse ()
           (funcall fail "namespace declared twice on one element (XML 1.0 §3.1, WFC: Unique Att Spec)")))
    (cond ((null (cdr declarations)))
          ((> (length declarations) +unique-attributes-pairwise-limit+)
           (let ((seen (make-hash-table :test 'equal)))
             (dolist (d declarations)
               (let ((key (string (car d))))
                 (when (gethash key seen) (refuse))
                 (setf (gethash key seen) t)))))
          (t (loop for (d . rest) on declarations
                   when (find (car d) rest :key #'car :test #'string=)
                     do (refuse))))))

(defun %require-unique-attributes-hashed (doc bytes raw scopes fail)
  "%REQUIRE-UNIQUE-ATTRIBUTES-1's answer for a tag of many attributes, in one
   pass. The pairwise test is an equivalence: A and B clash when their local
   parts are equal and both are unprefixed (then their names are equal) or
   both prefixed with prefixes resolving to one namespace name (a prefix
   that resolves to nothing reads as NIL, as the pairwise test reads it); a
   prefixed and an unprefixed attribute never clash. So each attribute is
   keyed by (namespace name, or :NONE unprefixed . local part), each prefix
   resolved once (SEEN-PREFIXES). The pairwise loop's FIRST clash is the
   class whose first member comes earliest, with its second member; that
   pair is refused here with the pairwise loop's message — equal prefixes
   (the same name written twice) or not (the same expanded name)."
  (let ((classes (make-hash-table :test 'equal))
        (seen-prefixes (make-hash-table :test 'equal))
        (first-clash nil))
    (flet ((octets (off len)
             (let ((s (make-string len)))
               (dotimes (k len s) (setf (char s k) (code-char (aref bytes (+ off k)))))))
           (prefix-uri (poff plen key)
             (multiple-value-bind (uri found) (gethash key seen-prefixes)
               (if found
                   uri
                   (setf (gethash key seen-prefixes)
                         (%scope-uri-for-prefix doc bytes scopes poff plen))))))
      (loop for a in raw
            for index from 0
            do (destructuring-bind (apoff aplen aloff allen &rest ignore) a
                 (declare (ignore ignore))
                 (let* ((key (cons (if (plusp aplen)
                                       (prefix-uri apoff aplen (octets apoff aplen))
                                       :none)
                                   (octets aloff allen)))
                        (class (gethash key classes)))
                   (cond ((null class) (setf (gethash key classes) (list index a)))
                         ((null (cddr class))
                          (setf (cddr class) (list a))
                          (when (or (null first-clash) (< (first class) (first first-clash)))
                            (setf first-clash class)))))))
      (when first-clash
        (destructuring-bind (index a b) first-clash
          (declare (ignore index))
          (if (slices-equal (first a) (second a) (first b) (second b) bytes bytes)
              (funcall fail "attribute appears twice in one tag (XML 1.0 §3.1, WFC: Unique Att Spec)")
              (funcall fail "two attributes with the same expanded name (Namespaces in XML §6.3, NSC: Attributes Unique)")))))))

(defun %require-unique-attributes-1 (doc bytes raw declarations scopes fail)
  "Refuse a start tag whose attributes repeat a name.

   XML 1.0 §3.1, WFC: Unique Att Spec — \"An attribute name MUST NOT
   appear more than once in the same start-tag or empty-element tag.\"
   RAW is SCAFFOLD-SCAN's attribute list, (APOFF APLEN ALOFF ALLEN …) per
   attribute, spans in BYTES; DECLARATIONS its (PREFIX . URI) namespace
   declarations, which are attributes too (`xmlns:a' twice is the same
   violation).

   Namespaces in XML §6.3, Namespace constraint: Attributes Unique —
   no two attributes with the same EXPANDED name: `a:x' and `b:x' with a
   and b bound to one namespace. Only a pair with equal local parts and
   two different prefixes reaches the lookup (SCOPES, as RESOLVE reads
   it), so the common tag pays the pairwise span comparison alone.

   Pairwise up to +UNIQUE-ATTRIBUTES-PAIRWISE-LIMIT+ attributes; past it
   by a table (%REQUIRE-UNIQUE-ATTRIBUTES-HASHED), which answers as the
   pairwise loop does: pairwise was quadratic in the attributes and, for
   attributes sharing a local name under distinct prefixes, cubic (each
   pair resolved both prefixes through SCOPES): 2,000 of them, a 60 KB
   tag, took 23 s."
  (%require-unique-declarations declarations fail)
  (if (> (length raw) +unique-attributes-pairwise-limit+)
      (%require-unique-attributes-hashed doc bytes raw scopes fail)
      (loop for (a . rest) on raw
            do (destructuring-bind (apoff aplen aloff allen &rest ignore) a
                 (declare (ignore ignore))
                 (dolist (b rest)
                   (destructuring-bind (bpoff bplen bloff bllen &rest ignore) b
                     (declare (ignore ignore))
                     (when (slices-equal aloff allen bloff bllen bytes bytes)
                       (cond ((slices-equal apoff aplen bpoff bplen bytes bytes)
                              (funcall fail "attribute appears twice in one tag (XML 1.0 §3.1, WFC: Unique Att Spec)"))
                             ((and (plusp aplen) (plusp bplen)
                                   (equal (%scope-uri-for-prefix doc bytes scopes apoff aplen)
                                          (%scope-uri-for-prefix doc bytes scopes bpoff bplen)))
                              (funcall fail "two attributes with the same expanded name (Namespaces in XML §6.3, NSC: Attributes Unique)"))))))))))

(defun %require-unique-attributes (doc bytes raw declarations scopes fail)
  "%REQUIRE-UNIQUE-ATTRIBUTES-1, asked only when the tag HAS two
   attributes or two namespace declarations — most tags have neither, and
   for them this inline gate is the whole cost (see the INLINE note above
   %REQUIRE-QNAME-COLONS)."
  (when (or (cdr raw) (cdr declarations))
    (%require-unique-attributes-1 doc bytes raw declarations scopes fail)))

(defun %xml-declaration-at-p (bytes i n)
  "Does `<?xml' followed by white space or `?' begin at I in BYTES?

   XMLDecl ::= '<?xml' VersionInfo EncodingDecl? SDDecl? S? '?>', and
   VersionInfo begins with S — ANY of the four white-space characters.
   The test this replaces matched `<?xml ' and `<?xml?' only, so an XML
   declaration written `<?xml' newline `version=…' was read as a PI with
   target `xml'. A name continuing past the three letters
   (`<?xml-stylesheet') is a PI and not this."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes) (type fixnum i n))
  (and (<= (+ i 6) n)
       (= (aref bytes i) 60) (= (aref bytes (+ i 1)) 63)
       (= (aref bytes (+ i 2)) 120) (= (aref bytes (+ i 3)) 109) (= (aref bytes (+ i 4)) 108)
       (member (aref bytes (+ i 5)) '(32 10 9 13 63))
       t))

(defun %xml-declaration-pseudo-attributes (bytes i n fail)
  "The XML declaration at I as (values PAIRS NEXT SPANS): PAIRS its
   pseudo-attributes in written order, (NAME . VALUE) strings, NEXT the
   index past `?>', and SPANS each value's octet span, (NAME START . END)
   in the same order (READ-XML-DECLARATION's rewrite of an encoding). Only the SHAPE is read here — S before each,
   Eq, a value closed by the quote that opened it (XML 1.0 §2.8, §2.3
   Eq ::= S? '=' S?); which names, in which order, with which values is
   %REQUIRE-XML-DECLARATION's. Latin-1 decoding is exact for every legal
   byte of a declaration, which is ASCII."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes) (type fixnum i n))
  (let ((k (+ i 5)) (pairs '()) (spans '()))
    (flet ((skip-ws () (loop while (and (< k n) (member (aref bytes k) '(32 10 9 13))) do (incf k)))
           (text (s e) (cl-xml-vocabularies/text:decode-octets bytes :start s :end e :encoding :latin-1)))
      (loop
        (let ((ws-start k))
          (skip-ws)
          (cond ((>= (1+ k) n) (funcall fail "unterminated XML declaration (XML 1.0 §2.8)"))
                ((and (= (aref bytes k) 63) (= (aref bytes (1+ k)) 62))
                 (return (values (nreverse pairs) (+ k 2) (nreverse spans))))
                ((= k ws-start)
                 (funcall fail "white space required before each pseudo-attribute of the XML declaration (XML 1.0 §2.8)"))))
        (let ((name-start k))
          (loop while (and (< k n) (<= 97 (aref bytes k) 122)) do (incf k))
          (let ((name (text name-start k)))
            (skip-ws)
            (unless (and (< k n) (= (aref bytes k) 61))
              (funcall fail "`=' expected in the XML declaration (XML 1.0 §2.8)"))
            (incf k)
            (skip-ws)
            (let* ((q (if (< k n) (aref bytes k) 0))
                   (close (and (member q '(34 39)) (position q bytes :start (1+ k) :end n))))
              (unless close
                (funcall fail "a quoted value expected in the XML declaration (XML 1.0 §2.8)"))
              (push (cons name (text (1+ k) close)) pairs)
              (push (list* name (1+ k) close) spans)
              (setf k (1+ close)))))))))

(defun read-xml-declaration (bytes &optional (start 0) (end (length bytes)))
  "THE ONE READER of an XML declaration (XML 1.0 §2.8 [23]) or a text
   declaration (§4.3.1 [77]) at START of BYTES (octets; the declaration is
   ASCII in every ASCII-compatible encoding): (values PAIRS NEXT SPANS) as
   %XML-DECLARATION-PSEUDO-ATTRIBUTES gives them, or NIL when none is there
   or it does not read. `Is this an XML declaration' is
   %XML-DECLARATION-AT-P's — `<?xml' and then S or `?' — so a PI whose
   target only begins with the letters (`<?xml-stylesheet', `<?xmlfoo') is
   not one, and every S of the grammar (#x20 | #x9 | #xD | #xA) is read in
   every position: after `<?xml', before each pseudo-attribute, around each
   Eq (`Eq ::= S? '=' S?'), before `?>'.

   Every sniff asks this — the version (%DECLARED-XML-VERSION), the
   encoding (%DECLARED-ENCODING, %AS-UTF8-DOCUMENT), standalone
   (%DECLARED-STANDALONE-P), and fn's readers (fn:parse-xml-fragment,
   fn:unparsed-text) — and the scanner reads the same two functions
   strictly (%SCAN-XML-DECLARATION), so they cannot disagree. Until X46
   (2026-10-17) the encoding sniffs searched for the literal text
   `encoding=' after a bare `<?xml': `encoding = \"…\"' went unread and the
   document was decoded as UTF-8, and a leading `<?xml-stylesheet …
   encoding=\"…\"?>' was taken for the declaration."
  (let ((bytes (if (typep bytes '(simple-array (unsigned-byte 8) (*)))
                   bytes
                   (coerce bytes '(simple-array (unsigned-byte 8) (*))))))
    (and (%xml-declaration-at-p bytes start end)
         (block read
           (%xml-declaration-pseudo-attributes
            bytes start end (lambda (m) (declare (ignore m)) (return-from read nil)))))))

(defun xml-declaration-value (bytes name &optional (start 0))
  "The value of pseudo-attribute NAME (\"version\", \"encoding\",
   \"standalone\") in the XML or text declaration at START of BYTES, as
   READ-XML-DECLARATION reads it, or NIL."
  (cdr (assoc name (read-xml-declaration bytes start) :test #'string=)))

(defun check-text-declaration (bytes fail &optional (start 0))
  "The text declaration (XML 1.0 §4.3.1 [77]) at START of BYTES checked as
   the scanner checks an external entity's — READ-XML-DECLARATION's
   recognition and pseudo-attributes, %REQUIRE-XML-DECLARATION's
   text-declaration rules (version optional, then the encoding, required;
   no standalone) — FAIL called with the reason when it breaks them.
   Returns the offset past `?>', or NIL when no declaration is there. For
   fn:parse-xml-fragment (X46, 2026-10-17), which had its own reading."
  (let* ((bytes (if (typep bytes '(simple-array (unsigned-byte 8) (*)))
                    bytes
                    (coerce bytes '(simple-array (unsigned-byte 8) (*)))))
         (n (length bytes)))
    (when (%xml-declaration-at-p bytes start n)
      (multiple-value-bind (pairs next) (%xml-declaration-pseudo-attributes bytes start n fail)
        (%require-xml-declaration pairs fail t)
        next))))

(defun %require-xml-declaration (pairs fail &optional text-declaration-p)
  "Refuse an XML declaration whose PAIRS (from
   %XML-DECLARATION-PSEUDO-ATTRIBUTES) the grammar does not allow, and
   return its encoding name downcased, or NIL.

     XMLDecl      ::= '<?xml' VersionInfo EncodingDecl? SDDecl? S? '?>'
     VersionNum   ::= '1.' [0-9]+
     EncName      ::= [A-Za-z] ([A-Za-z0-9._] | '-')*
     SDDecl       ::= S 'standalone' Eq (\"'\" ('yes' | 'no') \"'\" | …)

   XML 1.0 §2.8 and §4.3.3. VersionInfo is REQUIRED and first; the other
   two are optional and in that order; nothing else is a pseudo-attribute
   — so the four orderings below are the whole language of names.

   TEXT-DECLARATION-P: PAIRS are an external parsed entity's or the
   external subset's TEXT declaration instead (§4.3.1),

     [77] TextDecl ::= '<?xml' VersionInfo? EncodingDecl S? '?>'

   — the version optional, the encoding REQUIRED, no standalone: two
   orderings. Until 2026-10-15 a text declaration was cut off unread
   (%READ-EXTERNAL-TEXT), and one without an encoding, with a standalone
   or in the wrong order passed (sun decl01/dtd07/encoding07, ibm77n01,
   not-wf-ext-sa-002, o-p30fail1)."
  (flet ((value (name) (cdr (assoc name pairs :test #'string=)))
         (ascii-digits-p (s) (and (plusp (length s)) (every (lambda (c) (char<= #\0 c #\9)) s))))
    (if text-declaration-p
        (unless (member (mapcar #'car pairs) '(("encoding") ("version" "encoding")) :test #'equal)
          (funcall fail (format nil "text declaration with pseudo-attributes ~{~a~^ ~} — version?, then encoding (XML 1.0 §4.3.1 [77])"
                                (mapcar #'car pairs))))
        (unless (member (mapcar #'car pairs)
                        '(("version") ("version" "encoding") ("version" "standalone")
                          ("version" "encoding" "standalone"))
                        :test #'equal)
          (funcall fail (format nil "XML declaration with pseudo-attributes ~{~a~^ ~} — version, then encoding?, then standalone? (XML 1.0 §2.8)"
                                (mapcar #'car pairs)))))
    (let ((version (value "version")) (encoding (value "encoding")) (standalone (value "standalone")))
      (unless (or (and text-declaration-p (null version))
                  (and (> (length version) 2) (string= "1." version :end2 2)
                       (ascii-digits-p (subseq version 2))))
        (funcall fail (format nil "XML declaration version ~s is not a VersionNum (XML 1.0 §2.8)" version)))
      (unless (or (null encoding)
                  (and (plusp (length encoding)) (char<= #\a (char-downcase (char encoding 0)) #\z)
                       (every (lambda (c) (or (char<= #\a (char-downcase c) #\z) (char<= #\0 c #\9) (find c "._-")))
                              encoding)))
        (funcall fail (format nil "XML declaration encoding ~s is not an EncName (XML 1.0 §4.3.3)" encoding)))
      (unless (member standalone '(nil "yes" "no") :test #'equal)
        (funcall fail (format nil "XML declaration standalone ~s is neither yes nor no (XML 1.0 §2.9)" standalone)))
      (and encoding (string-downcase encoding)))))

(defun %declared-encoding-supported-p (name)
  "Does the scanner read an entity declaring the encoding NAME (downcased,
   or NIL when none is declared)? UTF-8 and its ASCII subset, and
   ISO-8859-1, under their aliases; every other name is refused by
   %SCAN-XML-DECLARATION (`declared encoding … is not supported'). The one
   list (internal record of 2026-11-16, decision of 2026-11-15): the scanner asks it, and so does
   REQUIRE-DECLARED-ENCODING, the judgment a reader other than the scanner
   borrows."
  (or (null name)
      (member name '("utf-8" "utf8" "us-ascii" "ascii"
                     "iso-8859-1" "iso8859-1" "latin-1" "latin1" "l1")
              :test #'string=)))

(defun %scan-xml-declaration (bytes i n in-entity fail &optional (origin 0))
  "The XML declaration at I (%XML-DECLARATION-AT-P said so), checked,
   returning the index past its `?>'. IN-ENTITY: the scanner is reading
   an entity's replacement text, not the document. ORIGIN: the document
   offset of BYTES' index 0 — not 0 in a bounded reader's later buffers,
   whose index 0 is no longer the document's start (G1, 2026-10-21: until
   then a declaration after the document element, refilled to index 0,
   passed; xmlconf not-wf-sa-151).

   XML 1.0 §2.8: the declaration is the FIRST thing in the document —
   offset 0, or 3 behind a UTF-8 byte-order mark — and nowhere else; any
   other `<?xml …?>' is a PI whose target is the reserved name (§2.6).
   Until 2026-10-02 SCAFFOLD-SCAN took one wherever it appeared, and read
   it only for its encoding — `version' absent, `standalone=\"maybe\"',
   the pseudo-attributes out of order or unknown all passed.

   ENCODING SUPPORT IS UNCHANGED, moved here from SCAFFOLD-SCAN's SCAN-PI
   with the parse: UTF-8 (and its ASCII subset) and ISO-8859-1 are
   accepted, anything else is REFUSED at scan rather than becoming a lazy
   decode error with no position minutes later. Latin-1 costs nothing at
   scan — one byte, one character, every offset unchanged; SCAFFOLD-PARSE
   transcodes and rewrites the declaration, so reaching here with Latin-1
   means raw octets were handed to SCAFFOLD-SCAN, which is accepted.
   Moving the parse out of the scanner took branches out of its ratcheted
   count rather than adding them."
  (unless (and (not in-entity)
               (= origin 0)
               (or (= i 0)
                   (and (= i 3) (= (aref bytes 0) #xEF) (= (aref bytes 1) #xBB) (= (aref bytes 2) #xBF))))
    (funcall fail "XML declaration not at the start of the document — the PI target `xml' is reserved (XML 1.0 §2.8, §2.6)"))
  (multiple-value-bind (pairs next) (%xml-declaration-pseudo-attributes bytes i n fail)
    (let ((name (%require-xml-declaration pairs fail)))
      (unless (%declared-encoding-supported-p name)
        (funcall fail (format nil "declared encoding ~A is not supported" name))))
    ;; The VERSION is not set here: %DOCUMENT-XML-VERSION decides it once,
    ;; before the DTD rewrite reads any external entity (X11, 2026-10-15).
    (setf *scan-standalone* (equal (cdr (assoc "standalone" pairs :test #'string=)) "yes"))
    next))

(defun %declared-standalone-p (bytes)
  "Does the XML declaration at the start of BYTES (after an optional UTF-8
   byte-order mark) say standalone='yes'? Read by the XML declaration's
   own reader (READ-XML-DECLARATION); a malformed declaration answers NIL here and is refused by
   %SCAN-XML-DECLARATION when the document is scanned. For the DTD
   rewrite, which runs before the scan (*DF-STANDALONE*)."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes))
  (let* ((n (length bytes))
         (at (if (and (>= n 3) (= (aref bytes 0) #xEF) (= (aref bytes 1) #xBB) (= (aref bytes 2) #xBF)) 3 0)))
    (equal (xml-declaration-value bytes "standalone" at) "yes")))

(defun %require-in-prolog (root-seen fail)
  "Refuse a document type declaration once the document element has
   begun. XML 1.0 §2.8: `prolog ::= XMLDecl? Misc* (doctypedecl Misc*)?'
   and `document ::= prolog element Misc*' — \"The document type
   declaration MUST appear before the first element in the document.\""
  (when root-seen
    (funcall fail "document type declaration after the document element began (XML 1.0 §2.8)")))

(defun %require-internal-in-attribute (name attributep external-uris fail)
  "Refuse a reference to the EXTERNAL entity NAME inside an attribute
   value (ATTRIBUTEP). EXTERNAL-URIS is the DTD's (name . uri) list of
   external parsed entities.

   XML 1.0 §3.1, WFC: No External Entity References — \"Attribute values
   MUST NOT contain direct or indirect entity references to external
   entities.\" Asked at every expansion with the attribute flag, so an
   internal entity whose replacement names an external one is caught at
   the inner reference: the indirect case."
  (when (and attributep (assoc name external-uris :test #'string=))
    (funcall fail (format nil "reference to the external entity \"~A\" in an attribute value (XML 1.0 §3.1, WFC: No External Entity References)" name))))

(defun %require-entity-reference (bytes i n fail)
  "At I in BYTES a `&' that does not begin `&#': refuse unless a Name and
   `;' follow — EntityRef ::= '&' Name ';' (XML 1.0 §4.1). For literals
   whose references are BYPASSED at declaration (an EntityValue, §4.5),
   so the reference is not expanded here and only its shape is asked."
  (let ((semi (position 59 bytes :start (1+ i) :end n)))
    (unless (and semi (> semi (1+ i))
                 (not (find-if (lambda (b) (member b '(32 9 10 13 34 37 38 39 60)))
                               bytes :start (1+ i) :end semi)))
      (funcall fail "`&' that does not begin a reference — EntityRef ::= '&' Name ';' (XML 1.0 §4.1)"))
    (%require-xml-name bytes (1+ i) semi fail)))

(defun %require-pubid-literal (public fail)
  "Refuse the public identifier PUBLIC (a string, delimiters stripped)
   when it holds a character outside PubidChar.

     PubidChar ::= #x20 | #xD | #xA | [a-zA-Z0-9] | [-'()+,./:=?;!*#@$_%]

   XML 1.0 §2.3 PubidLiteral; the delimiter itself is excluded by the
   reader that stripped it."
  (let ((bad (find-if-not (lambda (c)
                            (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9)
                                (find c (coerce '(#\Space #\Return #\Newline) 'string))
                                (find c "-'()+,./:=?;!*#@$_%")))
                          public)))
    (when bad
      (funcall fail (format nil "public identifier holds ~s, which is not a PubidChar (XML 1.0 §2.3)" bad)))))

(defun slices-equal (off1 len1 off2 len2 buf1 buf2)
  "Byte-equal spans, each in its own buffer. Both buffers are always
   passed: they used to be implicit — every span was in the source —
   and the callers (the namespace-scope search, the close-tag check,
   and now the ATTLIST-default lookups) can be comparing a span
   captured in one buffer against a span in another. &OPTIONAL
   defaults were tried and dropped: nothing used them, and they are
   not free. Hoisted out of SCAFFOLD-SCAN's LABELS on 2026-09-05 so
   the DTD-default helpers beside it can share it."
  (declare (type fixnum off1 len1 off2 len2))
  ;; the SAME span is equal without a byte read — an end tag confirmed
  ;; against its open element compares the element's own spans (internal record of 2026-11-30 R1)
  (and (= len1 len2)
       (or (and (eq buf1 buf2) (= off1 off2))
           (loop for k of-type fixnum below len1
                 always (= (aref buf1 (+ off1 k)) (aref buf2 (+ off2 k)))))))

(defun %attlist-skip-type (bytes i n fail)
  "Step past an AttDef's AttType (XML 1.0 §3.3.1) starting at I, returning
   the index after it — and as a SECOND value :ID for the keyword ID and
   :IDREF for IDREF or IDREFS: the declarations that give an attribute the
   XDM is-id / is-idrefs property (XDM 3.1 §5.5), which fn:id and fn:idref
   select by. Until 2026-09-24 the type was read past and dropped, so a
   document whose DTD declared `<!ATTLIST i id ID #IMPLIED>' answered
   nothing to fn:id in any mode (SaxonJ-HE 13.0 finds it). The THIRD value
   is true for every type but CDATA: §3.3.3's \"If the attribute type is
   not CDATA\" further normalisation (%SPACE-COLLAPSED), for written and
   defaulted attributes alike (since 2026-10-15; X12d). The FOURTH is the
   full type under *DTD-MODEL* (%ATTLIST-SKIP-TYPE-1)."
  (declare (type octets bytes) (type fixnum i n))
  (flet ((keyword-p (word)
           (let ((end (+ i (length word))))
             (and (<= end n)
                  (loop for c across word for k from i
                        always (= (aref bytes k) (char-code c)))
                  (or (= end n) (member (aref bytes end) '(32 10 9 13)))))))
    (multiple-value-bind (next type) (%attlist-skip-type-1 bytes i n fail)
      (values next
              (cond ((keyword-p "ID") :id)
                    ((or (keyword-p "IDREF") (keyword-p "IDREFS")) :idref))
              (not (keyword-p "CDATA"))
              type))))

(defun %attlist-name-list (bytes i n fail kind)
  "The parenthesised list at I (`(' is BYTES[I]) of an Enumeration (KIND
   :NMTOKEN, XML 1.0 §3.3.1 [59]) or a NotationType (:NAME, [58]):
   '(' S? item (S? '|' S? item)* S? ')' — at least one item, `|' and only
   `|' between them, each a Nmtoken (every character a NameChar, §2.3
   [7]) or a Name. Returns the index after `)' — and, under *DTD-MODEL*,
   the items as strings, as a second value."
  (declare (type octets bytes) (type fixnum i n))
  (flet ((ws-p (b) (member b '(32 10 9 13)))
         (bad (what) (funcall fail (format nil "~A in an attribute type's parenthesised list (XML 1.0 §3.3.1 ~:[[59] Enumeration~;[58] NotationType~])"
                                           what (eq kind :name)))))
    (let ((k (1+ i)) (items '()))
      (loop
        (loop while (and (< k n) (ws-p (aref bytes k))) do (incf k))
        (let* ((start k)
               (end (or (position-if (lambda (b) (or (ws-p b) (member b '(124 41 40 62 34 39 44))))
                                     bytes :start k :end n)
                        n)))
          (when (= start end) (bad "an empty item"))
          (if (eq kind :name)
              (%require-xml-name bytes start end fail)
              (loop for c across (cl-xml-vocabularies/text:decode-octets bytes :start start :end end :errorp t)
                    unless (cl-xml-vocabularies/xml-names:name-char-p c)
                      do (bad (format nil "U+~4,'0X, which is not a NameChar, in a Nmtoken" (char-code c)))))
          (when *dtd-model* (push (%dtd-source-string bytes start (- end start)) items))
          (setf k end)
          (loop while (and (< k n) (ws-p (aref bytes k))) do (incf k))
          (cond ((>= k n) (bad "an unterminated list"))
                ((= (aref bytes k) 41) (return (values (1+ k) (reverse items))))
                ((= (aref bytes k) 124) (incf k))
                (t (bad (format nil "`~A' where `|' or `)' belongs" (code-char (aref bytes k)))))))))))

(defun %attlist-skip-type-1 (bytes i n fail)
  "Read an AttDef's AttType (XML 1.0 §3.3.1) starting at I and return the
   index after it, REFUSING what the grammar does not admit — a
   non-validating processor checks \"the entire internal DTD subset, for
   well-formedness\" (§5.1), and a type it never interprets is still
   syntax:

     [54] AttType ::= StringType | TokenizedType | EnumeratedType
     [55] StringType ::= 'CDATA'
     [56] TokenizedType ::= 'ID' | 'IDREF' | 'IDREFS' | 'ENTITY'
                          | 'ENTITIES' | 'NMTOKEN' | 'NMTOKENS'
     [58] NotationType ::= 'NOTATION' S '(' S? Name (S? '|' S? Name)* S? ')'
     [59] Enumeration ::= '(' S? Nmtoken (S? '|' S? Nmtoken)* S? ')'

   Until 2026-10-15 the type was skipped to the next white space, so
   `NAME', `cdata', `(a,b)' and `()' all passed (the W3C XML Conformance
   Test Suite's §3.3.1 class, 42 cases; X12). See %ATTLIST-SKIP-TYPE,
   which also says which keyword it was.

   Under *DTD-MODEL*, the type (DTD-ATTDEF's TYPE) as a second value:
   the keyword, (:ENUMERATION NMTOKEN ...) or (:NOTATION NAME ...)."
  (declare (type octets bytes) (type fixnum i n))
  (flet ((ws-p (b) (member b '(32 10 9 13))))
    (if (and (< i n) (= (aref bytes i) 40))
        (multiple-value-bind (next items) (%attlist-name-list bytes i n fail :nmtoken)
          (values next (and *dtd-model* (cons :enumeration items))))
        (let* ((start i)
               (end (or (position-if (lambda (b) (or (ws-p b) (member b '(40 62 34 39 35))))
                                     bytes :start i :end n)
                        n))
               (word (map 'string #'code-char (subseq bytes start end))))
          (cond ((member word '("CDATA" "ID" "IDREF" "IDREFS" "ENTITY" "ENTITIES" "NMTOKEN" "NMTOKENS")
                         :test #'string=)
                 (values end (and *dtd-model* (%dtd-model-type-keyword word))))
                ((string= word "NOTATION")
                 (let ((k end))
                   (loop while (and (< k n) (ws-p (aref bytes k))) do (incf k))
                   (unless (and (> k end) (< k n) (= (aref bytes k) 40))
                     (funcall fail "NOTATION must be followed by white space and a parenthesised list of notation names (XML 1.0 §3.3.1 [58])"))
                   (multiple-value-bind (next items) (%attlist-name-list bytes k n fail :name)
                     (values next (and *dtd-model* (cons :notation items))))))
                (t (funcall fail (format nil "~S is not an attribute type: CDATA, ID, IDREF, IDREFS, ENTITY, ENTITIES, NMTOKEN, NMTOKENS, NOTATION or an enumeration (XML 1.0 §3.3.1 [54]-[59])"
                                         word))))))))

;;; --- A local path as a URI and back: ONE rule (internal record of 2026-12-16, internal record of 2026-12-15 R1) ---
;;;
;;; Four judgements, each asked of the host it runs on and each taking
;;; WINDOWS as a parameter, so a cell asks the Windows answer on any host
;;; (as FN::WINDOWS-NETWORK-PATH-P does): DRIVE-LETTER-PATH-P (does a string
;;; begin with a drive letter), NATIVE-ABSOLUTE-PATH-STRING-P (is a base or
;;; path a caller hands over a local path, not a URI), FILE-URI-PATH-STRING
;;; (a native path as a file: URI's path) and FILE-URI-LOCAL-PATH-STRING (a
;;; file: URI's path as the native path). Here, in the lowest layer that
;;; needs them: this layer's %URI-SCHEME-P and the DTD's source path read a
;;; drive path by them (E2: the streamed route took C:/d/x.xml for a URI
;;; whose scheme is `c', so it had no location), and fn's PATH-TO-FILE-URI,
;;; XDM-URI, STATIC-BASE-LOCAL-FILE and PARSE-FILE-URI, xlink's trust check,
;;; the EXPath File module and SPARQL's local path are written over them.
;;; internal record of 2026-12-15's authority rule (R6: FN::REFUSE-REMOTE-FILE-URI,
;;; FN::REFUSE-NETWORK-PATH) is untouched: a drive letter is read from the
;;; PATH, after the authority has been judged.

(defun drive-letter-path-p (string &optional (windows (uiop:os-windows-p)) (start 0))
  "Does STRING, from START, begin with a DOS or Windows drive letter — an
   ASCII letter and `:' — followed by a separator (`/', or a native `\\') or
   by its end? Only on a WINDOWS host: elsewhere `C:/x' is a relative path,
   or a URI whose scheme is `c', and is left so. Nor ever `X://…': two
   slashes after the colon begin a URI's authority (`d://tests/', a
   one-letter scheme — XSLT 3.0 base-uri-013, internal record of 2026-12-16 pass 2 on Windows),
   which no drive path is written with.
   spec:rfc-8089#appendix-E.2 (implements) “On Windows- or DOS-like file
   systems, an absolute file path can begin with a drive letter.”"
  (let ((n (length string)))
    (and windows
         (>= n (+ start 2))
         (let ((code (char-code (char string start))))
           (or (<= 65 code 90) (<= 97 code 122)))
         (char= (char string (1+ start)) #\:)
         (or (= n (+ start 2)) (find (char string (+ start 2)) "/\\"))
         (not (and (> n (+ start 3))
                   (char= (char string (+ start 2)) #\/)
                   (char= (char string (+ start 3)) #\/)))
         t)))

(defun native-absolute-path-string-p (string &optional (windows (uiop:os-windows-p)))
  "Is STRING, a base or a path as a caller hands it over, an absolute local
   path in this host's native spelling — `/…' on every host, and on a
   WINDOWS host a drive path (DRIVE-LETTER-PATH-P) or one rooted at `\\'?
   The test that tells a native path from a URI wherever the engine is given
   either: read as a URI, a drive path has its drive letter for a scheme.
   spec:rfc-8089#appendix-E.2.1 (implements) “A relative reference starting
   with a drive letter would be interpreted by a generic URI parser as a URI
   with the drive letter as its scheme.”"
  (and (plusp (length string))
       (or (char= (char string 0) #\/)
           (and windows (char= (char string 0) #\\))
           (drive-letter-path-p string windows))))

(defun file-uri-path-string (path &optional (windows (uiop:os-windows-p)))
  "The path of the file: URI naming PATH, an absolute native path string,
   before percent-encoding: PATH itself on a POSIX host; on a WINDOWS host
   its `\\' separators written `/' and a drive path given the leading `/'
   that makes its drive letter the first segment of a path-absolute
   (`C:\\d\\a.txt' → `/C:/d/a.txt', so the URI is file:///C:/d/a.txt and
   never file://C:/d/a.txt, whose authority would be `C:').
   spec:rfc-8089#appendix-D.2 (implements) “When mapping a DOS- or
   Windows-like file path to a file URI, the drive letter (e.g., \"c:\") is
   typically mapped into the first path segment.”"
  (if (not windows)
      path
      (let ((s (substitute #\/ #\\ path)))
        (if (drive-letter-path-p s windows)
            (concatenate 'string "/" s)
            s))))

(defun file-uri-local-path-string (path &optional (windows (uiop:os-windows-p)))
  "The native path a file: URI's PATH names — its scheme, authority and
   query already taken off, its escapes decoded: PATH itself on a POSIX
   host; on a WINDOWS host, a path whose first segment is a drive letter
   (`/C:/…', `/C:') without the `/' before it (`C:/…'), the minimal form's
   `C:/…' (file:C:/…) as it stands, and the old vertical line read as a
   colon (`/C|/…' → `C:/…'). spec:rfc-8089#appendix-E.2 (implements) “URIs
   of the form \"file:///c:/path/to/file\" are already supported by the
   \"path-absolute\" rule.”; spec:rfc-8089#appendix-E.2.2 (implements) “To
   update such an old URI, replace the vertical line \"|\" with a colon
   \":\".”"
  (if (not windows)
      path
      (let* ((start (if (and (plusp (length path)) (char= (char path 0) #\/)) 1 0))
             (colon (if (and (> (length path) (1+ start))
                             (char= (char path (1+ start)) #\|))
                        (concatenate 'string (subseq path 0 (1+ start)) ":"
                                     (subseq path (+ start 2)))
                        path)))
        (if (drive-letter-path-p colon windows start)
            (subseq colon start)
            path))))

(defun %file-uri-percent-decode (s)
  "S with each run of %HH escapes read as the UTF-8 octets it spells; a run
   that is no well-formed UTF-8 is kept as written. S itself when it holds
   no escape. Written out at this layer, which carries no library."
  (if (not (find #\% s))
      s
      (with-output-to-string (o)
        (let ((i 0) (n (length s)))
          (flet ((escape-at-p (k)
                   (and (< (+ k 2) n) (char= (char s k) #\%)
                        (digit-char-p (char s (1+ k)) 16) (digit-char-p (char s (+ k 2)) 16))))
            (loop while (< i n)
                  do (if (escape-at-p i)
                         (let ((start i) (octets '()))
                           (loop while (escape-at-p i)
                                 do (push (parse-integer s :start (1+ i) :end (+ i 3) :radix 16) octets)
                                    (incf i 3))
                           (let* ((bytes (coerce (nreverse octets) '(simple-array (unsigned-byte 8) (*))))
                                  (out (make-string (count-if (lambda (b) (/= (logand b #xC0) #x80)) bytes))))
                             (write-string (if (%utf8-decode-into bytes 0 (length bytes) out)
                                               out
                                               (subseq s start i))
                                           o)))
                         (progn (write-char (char s i) o) (incf i)))))))))

(defun file-uri-native-path-string (uri &optional (windows (uiop:os-windows-p)))
  "The native path the file: URI URI names — THE RULE'S INVERSE whole, at
   the lowest layer that reads one (internal record of 2026-12-17; FN::PARSE-FILE-URI is it as
   a pathname): the scheme `file:' taken off, an authority (`//', `//host',
   cxml's `//+') taken off with it, the query too, every escape decoded
   (%FILE-URI-PERCENT-DECODE), then FILE-URI-LOCAL-PATH-STRING — so on
   Windows file:///C:/d/a%20b.txt is C:/d/a b.txt and on POSIX
   file:///d/a%20b.txt is /d/a b.txt. A string with no `file:' is read as
   the path part of one, as FN::PARSE-FILE-URI always read it.
   spec:rfc-8089#appendix-E.2 (implements) “URIs of the form
   \"file:///c:/path/to/file\" are already supported by the
   \"path-absolute\" rule.”"
  (let ((s uri))
    (when (and (>= (length s) 5) (string-equal "file:" s :end2 5))
      (setf s (subseq s 5)))
    (when (and (>= (length s) 2) (string= "//" s :end2 2))
      (setf s (subseq s 2))
      (let ((slash (position #\/ s)))
        (setf s (if slash (subseq s slash) ""))))
    (let ((q (position #\? s)))
      (when q (setf s (subseq s 0 q))))
    (file-uri-local-path-string (%file-uri-percent-decode s) windows)))

(defun %uri-scheme-p (s)
  "Does S begin with a URI scheme (RFC 3986 §3.1: ALPHA *( ALPHA / DIGIT
   / \"+\" / \"-\" / \".\" ) \":\")? Written out rather than a regex: this
   layer carries no dependencies. On Windows a drive path, `C:/…', is a
   path and not a URI whose scheme is `c' (DRIVE-LETTER-PATH-P; internal record of 2026-12-16,
   E2: the streamed route's document location was lost so)."
  (let ((colon (position #\: s)))
    (and colon (> colon 0)
         (not (drive-letter-path-p s))
         (alpha-char-p (char s 0))
         (every (lambda (c) (or (alphanumericp c) (find c "+-.")))
                (subseq s 0 colon)))))

(defun %remove-dot-segments (path)
  "PATH with its `.' and `..' segments resolved (RFC 3986 §5.2.4), so a
   system identifier `../grafix/x.gif' next to `/a/fn/u/doc.xml' is
   `/a/fn/grafix/x.gif' and not a path that merely leads there."
  (let ((out '()))
    (dolist (seg (loop with start = 0
                       for slash = (position #\/ path :start start)
                       collect (subseq path start slash)
                       while slash
                       do (setf start (1+ slash))))
      (cond ((string= seg ".") nil)
            ((string= seg "..") (when (rest out) (pop out)))
            (t (push seg out))))
    (format nil "~{~a~^/~}" (reverse out))))

(defun %resolve-system-id (system source)
  "SYSTEM, a DTD system identifier, made absolute against SOURCE — the
   pathname of the resource the declaration was read from (XDM's
   dm:unparsed-entity-system-id is \"an absolute URI, obtained by
   resolving the system identifier as written against the base URI\").
   One with a scheme is absolute already; with no SOURCE there is nothing
   to resolve against, and it is answered as written. A local path by the
   one rule (internal record of 2026-12-16): a file: URI's path is FILE-URI-LOCAL-PATH-STRING's
   (on Windows file:///C:/d is C:/d), an absolute one is
   NATIVE-ABSOLUTE-PATH-STRING-P's, and the source's directory keeps its
   drive (DIRECTORY-NAMESTRING drops a Windows pathname's device)."
  (cond ((%uri-scheme-p system)
         (if (and (> (length system) 7) (string-equal "file://" system :end2 7))
             (file-uri-native-path-string system)
             system))
        ((or (null source) (zerop (length system))) system)
        ((native-absolute-path-string-p system) (%remove-dot-segments system))
        (t (%remove-dot-segments
            (concatenate 'string
                         (namestring (make-pathname :name nil :type nil :version nil
                                                    :defaults (merge-pathnames source)))
                         system)))))

(defun %entity-by-document-version (text start path)
  "Refuse the external entity TEXT (UTF-8, its text declaration ending
   before START, read from PATH) where the document's version
   (*SCAN-XML-VERSION*, from %DOCUMENT-XML-VERSION) forbids it:

   - it declares a LATER version than the document. XML 1.1 §4.3.4: \"An
     XML 1.1 document may invoke XML 1.0 external entities\" — that
     direction only; the document's version governs \"the document as a
     whole\", and a 1.0 document cannot be governed by 1.1 rules in part
     (eduni rmt-001/-002, IBM ibm77n13).
   - under a 1.1 document, it writes a RestrictedChar literally: \"the
     rules of XML 1.1 are applied to the entire document\", whatever
     version the entity itself declares or omits (IBM ibm77n01-n08).

   Signals XML-VERSION-VIOLATION, which the DTD rewrite lets through
   rather than reading as an unreadable subset."
  (let ((declared (%declared-xml-version text))
        (document *scan-xml-version*))
    (when (and declared (string= declared "1.1") (string/= document "1.1"))
      ;; SOURCE is the entity's own path: %RECORD-EXTERNAL-ENTITY keeps the
      ;; reason only for an error about the entity's text, and the message
      ;; carries no path (it may reach a server's clients).
      (error 'xml-version-violation
             :message (format nil "the external entity declares XML 1.1 in an XML ~a document — a later version than the document's (XML 1.1 §4.3.4)"
                              document)
             :position 0 :source (pathname path)))
    (when (string= document "1.1")
      (%require-xml-1.1-unrestricted text start (pathname path) 'xml-version-violation))))

(defun %xml-1.1-entity-line-ends (text)
  "TEXT, an external parsed entity's replacement text read for an XML 1.1
   document, with its NEL and LS line ends made LF (XML 1.1 §2.11: \"the
   XML processor MUST behave as if it normalized all line breaks in
   external parsed entities (including the document entity) on input\").
   The document entity and the rewritten DTD get the same treatment from
   %XML-1.1-LINE-ENDS; an external GENERAL entity is read during the scan,
   after that pass, so it is normalised here."
  (let ((first (loop for k from 0 below (length text)
                     when (%nel-or-ls-length text k) return k)))
    (if first (%rewrite-line-ends text first) text)))

(defun %entity-cr-line-ends (text)
  "TEXT, an external parsed entity's replacement text, with each CR LF and
   each lone CR made one LF — XML 1.0 §2.11: \"the XML processor MUST
   behave as if it normalized all line breaks in external parsed entities
   (including the document entity) on input, before parsing, by
   translating both the two-character sequence #xD #xA and any #xD that is
   not followed by #xA to a single #xA character.\" Copied only when a CR
   is present.

   So EVERY entity's replacement text reaches the scanner normalised —
   an internal one's literal is at declaration (%DTD-ENTITY-LITERAL) —
   and a CR left in it can only have come from a character reference,
   which is not a line end (§4.5: \"&#13;\" is included as the
   character): the scanner treats CR as a line end in the document's own
   buffer only (%SOURCE-CR-P; W3C valid-sa-068)."
  (if (not (find 13 text))
      text
      (let ((out (make-array (length text) :element-type '(unsigned-byte 8) :fill-pointer 0)))
        (loop with k = 0
              while (< k (length text))
              do (let ((b (aref text k)))
                   (cond ((/= b 13) (vector-push b out))
                         (t (vector-push 10 out)
                            (when (and (< (1+ k) (length text)) (= (aref text (1+ k)) 10))
                              (incf k))))
                   (incf k)))
        (coerce out 'octets))))

(defvar *trust-external* nil
  "Whether a parse may FETCH an external resource its document names: an
   external DTD subset, an external parameter entity, an external parsed
   general entity. Read by %READ-EXTERNAL-TEXT, the one fetch point, before
   it opens anything. NIL — the DEFAULT — so a parse no caller grants (a
   document another party sent, handed to DOM:PARSE-XML; the principal
   source; a stylesheet module) resolves no external identifier: a reference
   to one is EXTERNAL-RESOURCE-UNTRUSTED. A caller GRANTS it by binding it T
   around the parse, as fn:put's writes are granted through
   *TRUST-EXPATH-FILE* — the conformance harnesses do, and the engine's own
   CLDR data is parsed at T (decision of 2026-11-21, internal record of 2026-11-21, closing internal record of 2026-11-21's
   external-entity door; T by default until then). The doors with a
   trust-external option bind it — fn:doc,
   fn:doc-available, fn:parse-xml, XSLT's fn:document (spec:fn-40#func-doc “fn:doc” and
   spec:fn-40#func-parse-xml “fn:parse-xml”: default false; David, 2026-10-20, issue #30: under 4.0
   an absent option means false, and an inner scope may make trust
   stricter, never looser). The FODC0016 doors section of
   docs/backlog/dtd-validation.xhtml.")

(defvar *engine-refusal-door* nil
  "True inside an ENGINE door that turns a refused fetch
   (EXTERNAL-RESOURCE-UNTRUSTED) into its own error — FN::%WITH-EXTERNAL-TRUST,
   fn:doc's, fn:parse-xml's, document()'s and XLink's, binds it, and so does
   fn:collection's member read (FN::%COLLECTION-MEMBER-NODE, internal record of 2026-11-22,
   decision of 2026-11-22). A host door
   (CALL-WITH-REFUSAL-AS-ERROR: DOM:PARSE-XML among them) reached inside one
   lets the refusal go on to it as itself; outside every one, it raises
   err:FODC0016 (internal record of 2026-11-22, decision of 2026-11-21).")

(defvar *trust-expath-file* nil
  "Whether the optional EXPath File module (cl-xml-vocabularies/expath-file)
   may touch the filesystem: NIL — the DEFAULT — refuses every file: call
   with FODC0016 before any path is resolved; T trusts it; a directory
   trusts it WITHIN that directory, the sandbox root, outside which a path
   is refused the same way. Beside *TRUST-EXTERNAL* and separate from it on
   purpose: trust-external governs what a PARSE may fetch and is T outside
   the doors that bind it; the File module can write and delete, so loading
   it is not enough — a host must say so here (David, 2026-10-23: \"File
   behind trust\"; docs/backlog/expath-extensions.xhtml, E3).")

(defvar *trust-local-files* t
  "Whether a stylesheet or query may READ the local file system, and where
   a transform may DELIVER its secondary results — EXPath File's shape:
   T — the DEFAULT, so a host that sets nothing reads and delivers as it
   always has; NIL refuses every local file the code names and every
   delivery, FODC0016 (REFUSE-UNTRUSTED-PATH), before the file is touched;
   a DIRECTORY admits only a path within it, `..' and links resolved
   (TRUST-ADMITS-PATH-P), and admits no network retrieval (the optional
   http(s) handler asks for T). Read at the fall-through points, AFTER the
   host's own answers — the :document-resolver, the mirror
   *URI-RESOURCE-OVERRIDES*, the available documents and collections, which
   are the caller's allow-list — and before the file system: the file:
   scheme handler's methods, RETRIEVE-RESOURCE's schemeless branch, the
   archive-part reader, %DOCUMENT-PATH, fn:stream-available, a streamed
   xsl:source-document, fn:transform's stylesheet-location, the XSLT
   module reference (xsl:include / xsl:import / xsl:import-schema), XQuery's
   location hints (import module, import schema, fn:load-xquery-module),
   xsl:output's parameter-document, and both result-delivery backends.
   T by default where *TRUST-EXPATH-FILE* is NIL: these doors are read-only
   or opt-in (delivery needs :DELIVER-RESULTS) and open by the project's
   written policy (SECURITY.md); the cell is what a host closes them with.
   fn:transform and fn:load-xquery-module bind it NIL for untrusted nested
   code (their 4.0 `trusted' option). internal record of 2026-11-09, review decision of 2026-11-09
   (David, 2026-11-09).")

(defvar *trust-environment* t
  "Whether the executing code may read the environment variables —
   fn:environment-variable and fn:available-environment-variables, which
   answer none without it (FN::*ENVIRONMENT-VARIABLES* is what they read
   with it). T by default: a query or stylesheet a host runs is trusted.
   NIL inside untrusted nested code (CALL-WITH-NESTED-CODE-TRUST), and
   restored with the other cells for a function item the trusted caller
   made (CURRENT-CODE-TRUST, CALL-WITH-CODE-TRUST).
   spec:xquery-40#id-security-resources “External Resources and Security”
   lists `Access to environment variables and system properties using
   functions such as environment-variable, available-environment-variables'
   among the external-resource capabilities, and untrusted code has `No
   external resources … other than those in the caller's resource
   allow-list' (decision of 2026-11-15, internal record of 2026-11-15, reversing the environment half of
   decision of 2026-11-09: QT4 fn-load-xquery-module-524, -525).")

(defun %normalized-path-string (absolute)
  "The absolute native path string ABSOLUTE with empty and `.' components
   dropped and each `..' taken back one component: \"/\" for the root, no
   trailing separator otherwise. On Windows `\\' is read as `/' and a drive
   (DRIVE-LETTER-PATH-P) stays in front, never taken back by `..' — `C:\\d\\..'
   is `C:/' (internal record of 2026-12-16: until then a Windows path was one component, and no
   path lay within a Windows sandbox root)."
  (let* ((s (if (uiop:os-windows-p) (substitute #\/ #\\ absolute) absolute))
         (drive (and (drive-letter-path-p s) (subseq s 0 2)))
         (out '()))
    (dolist (c (uiop:split-string (if drive (subseq s 2) s) :separator "/"))
      (cond ((or (string= c "") (string= c ".")))
            ((string= c "..") (pop out))
            (t (push c out))))
    (format nil "~a/~{~a~^/~}" (or drive "") (reverse out))))

(defun canonical-path-string (path)
  "Where PATH (a pathname or native namestring; relative to
   *DEFAULT-PATHNAME-DEFAULTS* when that is absolute, else to the process's
   working directory) really leads: absolute, `.' and `..' resolved, and
   symbolic links resolved along its longest EXISTING prefix — so a path
   through a link, or to a file not yet written, is judged by the
   directory it lands in. The reading EXPath File's sandbox check makes
   (CANONICAL in src/expath/file.lisp)."
  (let* ((base (let ((d *default-pathname-defaults*))
                 (if (and (pathnamep d) (uiop:absolute-pathname-p d)) d (uiop:getcwd))))
         (abs (%normalized-path-string
               (uiop:native-namestring
                (merge-pathnames (if (stringp path) (uiop:parse-native-namestring path) path) base))))
         (rest '())
         (p abs))
    (loop
      (let ((probe (ignore-errors (probe-file (uiop:parse-native-namestring p)))))
        (when probe
          (return (%normalized-path-string
                   (format nil "~a~{/~a~}" (uiop:native-namestring probe) rest))))
        ;; the root, `/' — or on Windows a drive's, `C:/' (internal record of 2026-12-16)
        (let ((root (if (drive-letter-path-p p) 3 1)))
          (when (<= (length p) root) (return abs))
          (let ((slash (position #\/ p :from-end t)))
            (push (subseq p (1+ slash)) rest)
            (setf p (if (< slash root) (subseq p 0 root) (subseq p 0 slash)))))))))

(defun trust-admits-path-p (trust path)
  "Does TRUST — a trust cell's value, the EXPath File shape — admit PATH?
   NIL admits nothing; T admits every path; a DIRECTORY admits a path whose
   canonical form (CANONICAL-PATH-STRING) is the directory or lies within
   it, and nothing at all when the directory does not exist."
  (cond ((null trust) nil)
        ((eq trust t) t)
        (t (let ((root (ignore-errors (probe-file (uiop:ensure-directory-pathname trust)))))
             (and root
                  ;; C within R: R itself, or below R's directory — R a
                  ;; root (`/', on Windows `C:/') ends in `/' already
                  (let* ((r (%normalized-path-string (uiop:native-namestring root)))
                         (c (canonical-path-string path))
                         (under (if (char= (char r (1- (length r))) #\/) r (concatenate 'string r "/"))))
                    (or (string= c r)
                        (and (> (length c) (length under))
                             (string= under c :end2 (length under))))))))))

(define-condition path-untrusted (simple-error) ()
  (:documentation
   "What REFUSE-UNTRUSTED-PATH signals: a SIMPLE-ERROR whose report is the
    err:FODC0016 text, so every handler that reads a code from an error's
    message reads it as before, and a caller that turns ANY error into an
    answer — SPARQL FROM's loader, whose unloadable IRI is an empty graph —
    can tell a trust refusal from a missing file and let it through
    (internal record of 2026-11-09, decision of 2026-11-10)."))

(defun refuse-untrusted-path (trust path function cell)
  "THE PATH TRUST DOOR, shared by the NIL / T / directory trust cells
   (*TRUST-EXPATH-FILE*'s shape): unless TRUST, the value of the special
   named CELL, admits PATH (TRUST-ADMITS-PATH-P), signal err:FODC0016 —
   F&O 4.0's `External resources not available: call is untrusted' —
   naming FUNCTION and CELL. Called before the file system is touched for
   that path; returns PATH. The report names the reference as the caller
   gave it and the cell, never the trusted root: it can reach a remote
   caller (internal record of 2026-11-09, review decisions of 2026-11-09 and 2026-11-09). The condition is
   PATH-UNTRUSTED, a SIMPLE-ERROR (internal record of 2026-11-09)."
  (unless (trust-admits-path-p trust path)
    (error 'path-untrusted
           :format-control "err:FODC0016 — ~a: ~a"
           :format-arguments
           (list function
                 (if trust
                     (format nil "~a is outside the directory ~s trusts" path cell)
                     (format nil "the file system is not trusted (~s is NIL)" cell)))))
  path)

(defun call-with-nested-code-trust (trusted thunk)
  "THUNK run with the trust F&O 4.0's `trusted' option gives nested code
   (fn:transform, fn:load-xquery-module): TRUSTED true — `The loaded
   stylesheet has the same level of trust as the caller', every cell as it
   stands; false — UNTRUSTED, `unable to access external resources unless
   these have been made explicitly available by a trusted caller', so at the
   strictest trust: *TRUST-LOCAL-FILES*, *TRUST-EXTERNAL*,
   *TRUST-EXPATH-FILE* and *TRUST-ENVIRONMENT* all NIL. What the caller made
   available — its resolver, its mirror, its available documents — is asked
   before any cell, and stays available. Binding NIL can only narrow, so
   trust is never widened, however deep the nesting (internal record of 2026-11-09, review
   decision of 2026-11-09). The ENVIRONMENT is narrowed with the rest: untrusted code
   sees no environment variables (*TRUST-ENVIRONMENT*; decision of 2026-11-15,
   internal record of 2026-11-15, which reverses decision of 2026-11-09's `the environment is kept'). A
   function item the nested code hands back is marked by its caller's door
   (FN::MARK-UNTRUSTED-FUNCTION-ITEMS), so it runs here too whenever it is
   invoked (decision of 2026-11-09)."
  (if trusted
      (funcall thunk)
      (let ((*trust-local-files* nil)
            (*trust-external* nil)
            (*trust-expath-file* nil)
            (*trust-environment* nil))
        (funcall thunk))))

(defun current-code-trust ()
  "The trust the executing code holds, as CALL-WITH-CODE-TRUST restores it:
   the four cells CALL-WITH-NESTED-CODE-TRUST narrows, as they stand — the
   environment's among them since decision of 2026-11-15 (internal record of 2026-11-15). The key the
   execution-scope document cache files a document under carries it
   (FN::DOCUMENTS-BY-URI-KEY, decision of 2026-11-15).
   spec:xquery-40#id-security-resources “External Resources and Security”:
   `The static context includes a boolean property called trusted' — trust
   belongs to the code, so a door between trusted and untrusted code takes
   the caller's with a function item the caller hands in (internal record of 2026-11-15)."
  (list *trust-local-files* *trust-external* *trust-expath-file* *trust-environment*))

(defun call-with-code-trust (trust thunk)
  "THUNK run with the cells as CURRENT-CODE-TRUST answered TRUST: the trust
   of the code that made a function item, restored when that item runs
   inside code another door narrowed. Never wider than the caller that
   captured it held (internal record of 2026-11-15). An engine entry point (internal record of 2026-11-19):
   outside every engine scope it re-enters itself inside WITH-ENGINE-SCOPE."
  (enter-engine-scope call-with-code-trust (call-with-code-trust trust thunk))
  (destructuring-bind (local external expath environment) trust
    (let ((*trust-local-files* local)
          (*trust-external* external)
          (*trust-expath-file* expath)
          (*trust-environment* environment))
      (funcall thunk))))

(define-condition external-resource-untrusted (serious-condition)
  ((what :initarg :what :reader external-resource-untrusted-what)
   (path :initarg :path :reader external-resource-untrusted-path)
   ;; the code a door raises it under: FODC0016, or a subclass's own
   ;; (SYSTEM-IDENTIFIER-UNBASED's FODC0002; internal record of 2026-11-22)
   (code :initarg :code :initform "FODC0016" :reader external-resource-refusal-code))
  (:report (lambda (c s)
             (format s "the ~a ~s is an external resource, and trust-external is not true"
                     (external-resource-untrusted-what c)
                     (let ((p (external-resource-untrusted-path c)))
                       (if (pathnamep p) (file-namestring p) (file-namestring (pathname p)))))))
  (:documentation "A fetch refused under *TRUST-EXTERNAL* NIL — F&O 4.0's
   err:FODC0016, `if external resources are required (for example, external
   entities) that are not available because the trust-external option is
   not set to true', which the door that bound the flag raises. A
   SERIOUS-CONDITION and NOT an ERROR on purpose: the parse is full of
   `error → fallback' doors (the DTD rewrite falls back on an unreadable
   subset, an entity whose text cannot be read is noted unusable, the
   doors' FODC0006 and FODC0002 wrappers), and a refused fetch is none of
   those — it is not a malformed document, and must reach its door as
   itself. The path is reported by its file name only: the report can reach
   a remote caller."))

(define-condition system-identifier-unbased (external-resource-untrusted)
  ()
  (:default-initargs :code "FODC0002" :what "system identifier")
  (:report (lambda (c s)
             (format s "the relative system identifier ~s has no base URI to resolve it against"
                     (external-resource-untrusted-path c))))
  (:documentation "A RELATIVE system identifier read where there is no base
   URI — a string or octets parsed with no LOCATION, an XPath whose static
   base is absent — so %RESOLVE-SYSTEM-ID answered it as written: nothing
   to resolve it against, and nothing opened. Until internal record of 2026-11-22 it was opened
   against *DEFAULT-PATHNAME-DEFAULTS*, the process's directory, which is
   no document's (granted, a document read a file beside the PROCESS), or
   fell back unnamed (an external subset, a parameter entity). Refused by
   name at every trust (decision of 2026-11-22), err:FODC0002 at the door — the code
   F&O 3.1 §14.6.1 (fn:doc) gives a relative URI reference `supplied, and
   the base-URI property in the static context is absent'. A subclass of
   EXTERNAL-RESOURCE-UNTRUSTED, so it takes that refusal's road to its door
   (noted unusable at a declaration, required at a reference, past the
   parse's error-to-fallback handlers), raised there under its own code
   (EXTERNAL-RESOURCE-REFUSAL-CODE). The identifier is reported as written:
   it is relative, so it names no place on the host."))

(defun refuse-unbased-system-id (path)
  "Refuse PATH — a system identifier as %RESOLVE-SYSTEM-ID answered it —
   when it is still RELATIVE: no scheme, not rooted, not empty. Only an
   identifier with no base to resolve against comes out so;
   SYSTEM-IDENTIFIER-UNBASED, before any trust is asked (what cannot be
   located is no question of trust) and after the scheme (what is never
   fetched is no question of a base). An empty identifier is left to the
   caller's own fallback, as before (internal record of 2026-11-22, decision of 2026-11-22)."
  (when (and (plusp (length path))
             (not (%uri-scheme-p path))
             ;; absolute by the one rule: on Windows C:/… too (internal record of 2026-12-16)
             (not (native-absolute-path-string-p path)))
    (error 'system-identifier-unbased :path path)))

(defun %read-external-text (path fail what &optional (malformed fail))
  "The replacement text of an EXTERNAL parsed entity or subset at PATH
   (XML 1.0 §4.3.1), as owned UTF-8 octets: decoded from whatever its
   encoding declaration names (%TO-UTF8, as a document's own bytes are),
   with its TEXT DECLARATION removed — `<?xml version? encoding?>' is not
   part of the replacement text. Only the local file system is read: a
   system identifier with any other scheme is refused by name, the
   posture a byte scanner fetching resources on a document's say-so
   should have. Under *TRUST-EXTERNAL* NIL nothing is opened: the fetch is
   refused, EXTERNAL-RESOURCE-UNTRUSTED (FODC0016 at its door). The scheme
   is asked FIRST: what is never fetched is no question of trust, so an
   XHTML DOCTYPE naming an http: DTD is the same fallback at every trust —
   asked second, it made every such document unparseable once the trust's
   default was closed (internal record of 2026-11-21 S0). Between the two, a RELATIVE path —
   an identifier with no base to resolve against — is refused by name,
   SYSTEM-IDENTIFIER-UNBASED (FODC0002 at its door), granted or not: it
   was opened against the process's directory (internal record of 2026-11-22, decision of 2026-11-22)."
  (when (%uri-scheme-p path)
    (funcall fail (format nil "~a ~s is not a local file — not fetched" what path)))
  ;; a relative PATH had no base to resolve against: refused by name at
  ;; every trust, never opened against the process's directory (internal record of 2026-11-22)
  (refuse-unbased-system-id path)
  (unless *trust-external*
    (error 'external-resource-untrusted :what what :path path))
  (let ((bytes (handler-case
                   (with-open-file (in path :element-type '(unsigned-byte 8))
                     (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8))))
                       (read-sequence b in)
                       b))
                 (file-error ()
                   (funcall fail (format nil "~a ~s could not be read" what path))))))
    (let* ((text (coerce (%to-utf8 bytes (pathname path)) 'octets))
           (n (length text))
           ;; The text declaration, read and checked (§4.3.1 [77]) by the
           ;; XML declaration's own owners. Only `<?xml' and S or `?'
           ;; opens one: `<?xml-stylesheet …?>' is a PI and stays. A
           ;; malformed one is MALFORMED, not unreadable: the DTD rewrite
           ;; falls back on an unreadable subset, and would accept it
           ;; (sun dtd07, o-p30fail1).
           ;; XML 1.0 §4.3.3: "entities encoded in UTF-8 MAY begin with
           ;; the Byte Order Mark ... This is an encoding signature, not
           ;; part of either the markup or the character data of the XML
           ;; document." %TO-UTF8 drops a UTF-16 one in transcoding; this
           ;; one is stepped over, ONE of it (W3C invalid-bo-3, -6) —
           ;; judged on the entity's own BYTES: a U+FEFF that a UTF-16
           ;; entity's transcoding leaves at the start is a second one,
           ;; character data (invalid-bo-4, -5; valid-ext-sa-014).
           (bom (if (and (>= (length bytes) 3)
                         (= (aref bytes 0) #xEF) (= (aref bytes 1) #xBB) (= (aref bytes 2) #xBF))
                    3 0))
           (start (if (%xml-declaration-at-p text bom n)
                      (multiple-value-bind (pairs next)
                          (%xml-declaration-pseudo-attributes text bom n malformed)
                        (%require-xml-declaration pairs malformed t)
                        next)
                      bom)))
      (%entity-by-document-version text start path)
      (let ((replacement (coerce (subseq text start) 'octets)))
        (%entity-cr-line-ends
         (if (string= *scan-xml-version* "1.1")
             (%xml-1.1-entity-line-ends replacement)
             replacement))))))

(defun %trusted-file-entity-path (system &optional (windows (uiop:os-windows-p)))
  "The native path of the local file SYSTEM names — a system identifier as
   cxml prints it, in one of its three spellings of a local file
   (%TRUSTED-FILE-ENTITY-STREAM) — on a WINDOWS host or not, by the one
   rule's inverse; NIL for anything else."
  (cond ((and (> (length system) 5) (string-equal "file:" system :end2 5))
         (let* ((rest (subseq system 5))
                (authority (and (>= (length rest) 2) (string= "//" rest :end2 2)
                                (subseq rest 2 (or (position #\/ rest :start 2) (length rest))))))
           (cond ((or (null authority) (string= authority "") (string-equal authority "localhost"))
                  (file-uri-native-path-string system windows))
                 ((char= (char authority 0) #\+)
                  ;; cxml's own: `+' then the device it carries
                  (let ((local (file-uri-native-path-string system windows))
                        (device (subseq authority 1)))
                    (if (and windows (plusp (length device)) (not (drive-letter-path-p local windows)))
                        (concatenate 'string device ":" local)
                        local))))))
        ((and (plusp (length system)) (char= (char system 0) #\/))
         (file-uri-native-path-string system windows))))

(defun %trusted-file-entity-stream (system)
  "For SYSTEM, a granted external entity's system identifier as cxml PRINTS
   it, an (UNSIGNED-BYTE 8) input stream on the local file it names, by the
   one rule's inverse — which cxml's entity-resolver protocol takes in place
   of its own opening; NIL for anything else (another scheme, a relative
   reference), which cxml opens as usual. cxml hands three spellings of a
   local file (measured on SBCL for Windows, internal record of 2026-12-17): a file: URI as the
   document wrote it (no authority, an empty one or `localhost'); the same
   merged on its base and printed with no scheme, `/C:/d/x.ent'; and its own
   pathname URI, the host `+' carrying the device, `file://+C/C:/d/x.ent'.
   Each is read by FILE-URI-NATIVE-PATH-STRING (an authority of cxml's own,
   `+' and a device, taken off; a path with no drive given that device back).
   Until internal record of 2026-12-17 every one was cxml's: its URI-TO-PATHNAME reads /C:/x as a
   directory beginning `C:' with no device, and Windows merged it as C:/C:/x
   (0453 C1/S1). On POSIX the same files are opened, by the rule.
   spec:xml-10#sec-external-ent (implements) “It is meant to be converted
   to a URI reference (as defined in [IETF RFC 3986]), as part of the
   process of dereferencing it to obtain input for the XML processor to
   construct the entity's replacement text.”"
  (let ((path (%trusted-file-entity-path system)))
    (and path
         (open (pathname path) :direction :input :element-type '(unsigned-byte 8)))))

(defun trusted-entity-resolver (public-id system-id)
  "An ENTITY RESOLVER for a parse another XML library makes (cxml's
   :ENTITY-RESOLVER protocol: called with the public and system identifier
   of every external subset and entity before it is opened, NIL meaning
   `open it as usual'): the question %READ-EXTERNAL-TEXT asks, in its
   order. A system identifier with a scheme other than file: is no trust
   question — NIL, and the library's own refusal stands (cxml's `URI scheme
   not supported'); otherwise under *TRUST-EXTERNAL* NIL the fetch is
   refused, EXTERNAL-RESOURCE-UNTRUSTED naming the file by its name only;
   granted, NIL — except for a file: URI as written (no authority, or
   `localhost'), which is opened HERE, at the path the one rule's inverse
   names (%TRUSTED-FILE-ENTITY-STREAM), and given to the library as the
   octet stream its protocol takes. SYSTEM-ID is read by its printed form
   (cxml hands a PURI:URI), so this layer carries no XML library (internal record of 2026-11-22,
   decision of 2026-11-21: XSD:PARSE-TO-SYMBOL-TREE and NAV:PARSE-FILE-TO-STP fetched
   an external subset whatever the trust said)."
  (declare (ignore public-id))
  ;; a relative one cxml would open against the process's directory —
  ;; asked of the identifier as cxml prints it, before the file: prefix is
  ;; taken off: cxml's file URI has the host `+' (file://+/abs/path), which
  ;; would read as relative without its scheme (internal record of 2026-11-22)
  (refuse-unbased-system-id (princ-to-string system-id))
  (let ((path (%resolve-system-id (princ-to-string system-id) nil)))
    (unless (or (%uri-scheme-p path) *trust-external*)
      (error 'external-resource-untrusted :what "external entity" :path path))
    (%trusted-file-entity-stream (princ-to-string system-id))))

(defun call-with-refusal-as-error (door thunk)
  "THUNK at a HOST's door, DOOR naming it: a refused fetch
   (EXTERNAL-RESOURCE-UNTRUSTED, a SERIOUS-CONDITION) reaches the host as
   an ERROR its handler catches — `err:FODC0016 — DOOR: REPORT', the
   condition and message every engine door already raises (F&O 4.0's
   fn:doc and fn:parse-xml: err:FODC0016 `if external resources are
   required (for example, external entities) that are not available because
   the trust-external option is not set to true'). Raised from the handler,
   where the condition is signalled, so no error-to-fallback handler inside
   the parse sees it; inside the parse it stays the SERIOUS-CONDITION it is
   (internal record of 2026-11-21). Inside an ENGINE door (*ENGINE-REFUSAL-DOOR*: fn:doc's
   FN::%WITH-EXTERNAL-TRUST) the refusal goes on to that door as itself,
   past the error-to-fallback handlers between — XLink's linkbase parse
   has one, and an ERROR raised here would be swallowed there as `not
   well-formed'. internal record of 2026-11-22, decision of 2026-11-21: DOM:PARSE-XML, a transform's
   principal source and the cxml parses let it escape as itself, past
   every handler for ERROR. An unbased system identifier
   (SYSTEM-IDENTIFIER-UNBASED) is raised under its own code,
   `err:FODC0002 — DOOR: REPORT' (internal record of 2026-11-22, decision of 2026-11-22)."
  (if *engine-refusal-door*
      (funcall thunk)
      (handler-bind ((external-resource-untrusted
                       (lambda (c)
                         ;; FODC0016, or an unbased identifier's FODC0002
                         (error "err:~a — ~a: ~a" (external-resource-refusal-code c) door c))))
        (funcall thunk))))

(defun %read-entity-external-id (bytes i n fail)
  "The ExternalID and optional NDataDecl of an entity declaration, from I
   (at SYSTEM or PUBLIC) through its `>' (XML 1.0 §4.2.2). Returns (values
   NEXT SYSTEM PUBLIC NOTATION), the identifiers as written."
  (flet ((ws () (loop while (and (< i n) (member (aref bytes i) '(32 10 9 13))) do (incf i)))
         (keyword-p (w) (and (<= (+ i (length w)) n)
                             (loop for c across w for k from i
                                   always (= (aref bytes k) (char-code c)))))
         (text (start end) (cl-xml-vocabularies/text:decode-octets bytes :start start :end end :errorp t)))
    (flet ((literal ()
             (unless (and (< i n) (member (aref bytes i) '(34 39)))
               (funcall fail "entity declaration: a quoted system or public identifier expected"))
             (let* ((start (1+ i))
                    (end (position (aref bytes i) bytes :start start :end n)))
               (unless end (funcall fail "unterminated literal in entity declaration"))
               (setf i (1+ end))
               (text start end))))
      (let (system public notation)
        (cond ((keyword-p "SYSTEM") (incf i 6) (ws) (setf system (literal)))
              ((keyword-p "PUBLIC") (incf i 6) (ws) (setf public (literal))
               (%require-pubid-literal public fail) (ws) (setf system (literal)))
              (t (funcall fail "entity declaration: a quoted value, SYSTEM or PUBLIC expected")))
        (ws)
        (when (keyword-p "NDATA")
          (incf i 5) (ws)
          (let ((start i))
            (loop while (and (< i n) (not (member (aref bytes i) '(32 10 9 13 62)))) do (incf i))
            (setf notation (text start i)))
          (ws))
        (unless (and (< i n) (= (aref bytes i) 62)) (funcall fail "unterminated entity declaration"))
        (values (1+ i) system public notation)))))

(defstruct (dtd-declarations (:conc-name decls-))
  "What a DOCTYPE DECLARES, as SCAFFOLD-SCAN reads it: written while the
   prolog's DTD is scanned and FROZEN when the DOCTYPE ends — the body only
   reads it. XML 1.0 makes the phase exact: an entity must be declared
   before it is referenced (§4.1 WFC Entity Declared), the first
   declaration of a name binds (§4.2), and the document type declaration
   precedes the document element (§2.8). Every writer goes through
   %DECLS-OPEN, which refuses on a frozen value, so a body-phase write is
   an error rather than a silent revision.

   entities          name -> replacement octets (internal and external parsed)
   attlist-defaults  per element type, as written (SCAN-ATTLIST-DECL)
   attlist-id-types  ((element attribute :id|:idref) ...)
   element-decls     element type -> :element-only / :other / :multiple
   external-p        the DOCTYPE names an external subset
   public-id         its public identifier when one is named, as written —
                     what PUBLIC-DTD-ENTITY-REPLACEMENT selects HTML's
                     references by (undeclared-entities.lisp)
   unparsed          (name system public) of each NDATA entity, newest first
   external-uris     (name . uri) of each external parsed entity
   unusable          (name . reason) of each external parsed entity whose
                     text could not be used — unreadable, or refused at
                     the UTF-8 door — so a REFERENCE to it says why
                     rather than \"undefined entity\" (2026-10-02)

   The record ranges external entities expand into are NOT here: they are
   made while the BODY is scanned, and live beside it (ENTITY-RANGES in
   SCAFFOLD-SCAN). Until 2026-10-01 both lived in one list, DTD-EXTRAS;
   narrative clause-churn-2026-10 measured the two phases apart."
  (entities nil)
  (attlist-defaults '())
  (attlist-id-types '())
  (element-decls nil)
  (external-p nil)
  (public-id nil)
  (unparsed '())
  (external-uris '())
  (unusable '())
  (frozen nil))

(defun %decls-open (decls)
  "DECLS, for writing — or an error when it is frozen: a declaration
   written after its DOCTYPE ended is a defect in the scanner, not a
   property of the document. (:internal — an invariant of this
   implementation, not a rule of XML.)"
  (when (decls-frozen decls)
    (error "scaffold: the DTD declarations were written after the DOCTYPE ended (:internal)"))
  decls)

(defun %note-unusable-entity (name decls reason)
  "Record in DECLS that the external entity NAME's text could not be
   used, and REASON why — what a later reference to NAME reports: a
   string, or the EXTERNAL-RESOURCE-UNTRUSTED refusal a reference signals
   again."
  (push (cons name reason) (decls-unusable (%decls-open decls))))

(defun %unexpanded-entity-message (name decls)
  "Why a reference to the general entity NAME has no replacement text.
   An external entity DECLARED but unusable says so and why (its text
   was refused at the UTF-8 door, or could not be read) — until
   2026-10-02 it read \"undefined entity\", which sent the reader looking
   for a missing declaration that was there. Otherwise NAME is undefined,
   and when the DOCTYPE names an external subset this scanner does not
   read, that is the likely home of its declaration."
  (let ((unusable (cdr (assoc name (decls-unusable decls) :test #'string=))))
    (cond (unusable
           (format nil "external entity \"~A\" is declared but its text cannot be used: ~A"
                   name unusable))
          ((decls-external-p decls)
           (format nil "undefined entity \"~A\" — not declared in the ~
                        internal subset, and the DTD's external subset ~
                        is not read"
                   name))
          (t (format nil "undefined entity \"~A\"" name)))))

(defun %unexpanded-entity-replacement (name decls standalone fail)
  "The scanner's answer to a reference to the general entity NAME that has
   no replacement text: the refusal %UNEXPANDED-ENTITY-MESSAGE says, through
   FAIL — or, under *DTD-MODEL*, where XML 1.0 makes it a validity error
   and not a well-formedness one, NAME noted (DM-UNDECLARED) and no
   replacement text. That is an entity declared NOWHERE (one declared and
   unusable — its text refused at the door, W3C ibm77n13's 1.1 entity under
   a 1.0 document — stays refused), in a document with an external subset
   or parameter-entity references that is not standalone (STANDALONE the
   scan's *SCAN-STANDALONE*). XML 1.0 §4.1 VC: Entity Declared: `In a
   document with an external subset or parameter entity references, if the
   document is not standalone (either standalone='no' is specified or there
   is no standalone declaration), then the Name given in the entity
   reference MUST match that in an entity declaration.' Erratum E13 of the
   Third Edition (W3C rmt-e3e-13): `Even internal parameter entity
   references are enough to make undeclared entities into mere validity
   errors rather than well-formedness errors.' A parse that does not
   validate keeps its refusal: XDM holds no unexpanded reference (the X12
   queue's residue, David 2026-10-15). An entity whose fetch was refused
   under *TRUST-EXTERNAL* NIL is now REQUIRED: its refusal, kept as the
   unusable reason, is signalled again (FODC0016 at the door)."
  (let ((refused (cdr (assoc name (decls-unusable decls) :test #'string=))))
    (when (typep refused 'external-resource-untrusted)
      (error refused)))
  (let ((m *dtd-model*))
    (if (and m (not standalone)
             (not (assoc name (decls-unusable decls) :test #'string=))
             (or (dm-external-id m) (dm-parameter-entities m)))
        (progn (pushnew name (dm-undeclared m) :test #'string=)
               ;; and a streamed validator's innermost open element takes
               ;; it as a mark, so Entity Declared is judged at that
               ;; element's end — an event — not only at the document's,
               ;; which the producer reaches ahead of the consumer
               ;; (afl-sw SW3, 2026-10-19)
               (when *dtd-mark-hook* (funcall *dtd-mark-hook* :undeclared-entity))
               (make-array 0 :element-type '(unsigned-byte 8)))
        (funcall fail (%unexpanded-entity-message name decls)))))

(defun %record-external-entity (name resolved public notation fail decls)
  "Record the external entity NAME — RESOLVED its absolute system
   identifier — in DECLS unless the name is bound already (§4.2's first
   declaration binds): with a NOTATION, as unparsed; without, its text
   read into the entities and its URI into the external URIs, when the
   file can be read at all."
  (let* ((entities (decls-entities decls))
         (bound (or (and entities (nth-value 1 (gethash name entities)))
                    (find name (decls-unparsed decls) :key #'first :test #'string=)
                    ;; an unusable first declaration binds too (§4.2)
                    (assoc name (decls-unusable decls) :test #'string=))))
    (cond
      (bound nil)
      (notation (push (list name resolved public) (decls-unparsed (%decls-open decls))))
      ;; A text that cannot be used is not an error HERE — a declared
      ;; entity nothing references is harmless — but its REASON is kept,
      ;; so a reference says why instead of "undefined entity". The
      ;; reason never carries a path: it reaches SCAFFOLD-ERROR-MESSAGE,
      ;; which a server may show its clients (web's fragment endpoint).
      (t (let ((replacement
                 (handler-case (%read-external-text
                                resolved fail "external entity"
                                ;; malformed (its text declaration, §4.3.1):
                                ;; a refusal in the ENTITY's text, so the
                                ;; reason below is kept
                                (lambda (m)
                                  (error 'scaffold-error :message m :position 0
                                                         :source (pathname resolved))))
                   ;; refused under *TRUST-EXTERNAL* NIL, nothing opened: the
                   ;; refusal itself is the reason, and a REFERENCE re-signals
                   ;; it (%UNEXPANDED-ENTITY-REPLACEMENT) — FODC0016 is due
                   ;; when the entity is required, not when it is declared
                   (external-resource-untrusted (c)
                     (%note-unusable-entity name decls c)
                     nil)
                   (scaffold-error (c)
                     (%note-unusable-entity
                      name decls
                      (if (equal (scaffold-error-source c) (pathname resolved))
                          (format nil "~A at byte ~D of its text"
                                  (scaffold-error-message c) (scaffold-error-position c))
                          "its text could not be read"))
                     nil)
                   (error ()
                     (%note-unusable-entity name decls "its text could not be read")
                     nil))))
           (when replacement
             (let ((d (%decls-open decls)))
               (unless (decls-entities d) (setf (decls-entities d) (make-hash-table :test 'equal)))
               (setf (gethash name (decls-entities d)) replacement)
               (push (cons name resolved) (decls-external-uris d)))))))
    decls))

(defun %scan-external-entity-decl (name bytes i n fail source decls)
  "The rest of `<!ENTITY NAME …>' from I, where an EXTERNAL identifier
   begins (XML 1.0 §4.2.2: SYSTEM literal, or PUBLIC literal literal),
   through the declaration's `>', recorded in DECLS (a DTD-DECLARATIONS).
   Returns NEXT.

   With NDATA it is an UNPARSED entity (§4.2.2 [VC: Notation Declared] is
   a validity matter): recorded in DECLS-UNPARSED as (NAME SYSTEM PUBLIC),
   SYSTEM absolute, for fn:unparsed-entity-uri / -public-id. Without, it
   is an external PARSED entity: its text is read now (%READ-EXTERNAL-TEXT)
   and stored in DECLS-ENTITIES exactly as an internal entity's replacement is,
   and its URI in DECLS-EXTERNAL-URIS, so the nodes it contributes take it as
   their base URI. A file that cannot be read is not recorded at all — an
   entity declared and never referenced is harmless (§4.4.3: a
   non-validating processor need not include it), and one that IS
   referenced then fails there as undefined. The first declaration of a
   name binds (§4.2), across internal and external alike.

   Reading the identifiers is %READ-ENTITY-EXTERNAL-ID; recording them,
   %RECORD-EXTERNAL-ENTITY — split 2026-09-24, when the whole was CC 24."
  (multiple-value-bind (next system public notation) (%read-entity-external-id bytes i n fail)
    (let ((resolved (%resolve-system-id system source)))
      (when *dtd-model*
        (%dtd-model-note :entity
                         (make-dtd-entity-decl :name name :system resolved :public public
                                               :notation notation :origin (%dtd-model-origin))))
      (%record-external-entity name resolved public notation fail decls))
    next))

(defun %note-entity-range (external-uris ranges name start end)
  "An entity NAME the scanner expanded as input has just ended; records
   START (inclusive) to END (exclusive) were made inside it. When NAME is
   an EXTERNAL parsed entity (in EXTERNAL-URIS, the DTD's (name . uri)),
   RANGES with (URI START END) added, so %FINISH-DTD-EXTRAS can give the
   nodes it began their base URI; else RANGES. A BODY-phase record — the
   DTD only says which entities are external."
  (let ((uri (cdr (assoc name external-uris :test #'string=))))
    (if (and uri (< start end))
        (cons (list uri start end) ranges)
        ranges)))

(defvar *slice-entity-bases* (host:make-hash-table* :test 'eq :weakness :key)
  "Scaffold document → (record index → absolute URI) for each element or
   processing instruction an EXTERNAL entity began — ENTITY-BASE-URI's
   answer for a slice node. Weak on the document, like every side table
   here.")

(defun %finish-dtd-extras (doc decls ranges)
  "After a scan: give the document its unparsed entities (DECLS, in
   declaration order — they were pushed), and mark every element or PI an
   external entity began — its parent made OUTSIDE that entity's record
   range, one of RANGES (the body's (URI START END) log) — with the
   entity's URI (*SLICE-ENTITY-BASES*)."
  (when (decls-unparsed decls)
    (setf (unparsed-entities (scaffold-node doc 0)) (reverse (decls-unparsed decls))))
  (when ranges
    (let ((table (make-hash-table)))
      (dolist (range ranges)
        (destructuring-bind (uri start end) range
          (loop for k from start below (min end (fill-pointer (sd-kinds doc)))
                when (and (member (aref (sd-kinds doc) k) (list +kind-element+ +kind-pi+))
                          (< (sd-parent doc k) start))
                  do (setf (gethash k table) uri))))
      (setf (gethash doc *slice-entity-bases*) table))))

(defmethod entity-base-uri ((n slice-node))
  (let ((table (gethash (sn-document n) *slice-entity-bases*)))
    (and table (gethash (sn-index n) table))))

(defun scaffold-with-attribute-values (node values)
  "NODE's record over a copy of its scaffold document in which each attribute of
   VALUES, an alist of its attributes and strings, has that string: what a
   validation makes of a document read from a source (XDM 3.1 §6.3.4 Construction
   from a PSVI), the document itself, which others may hold, left as it was read.
   A column copy, as STRIP-INPUT-ANNOTATIONS' is, and no tree copy: only the
   columns an attribute's value and a node's type are read from are its own. The
   strings go after what SD-DECODED holds, where no record of the document read
   looks. The copy's source octets no longer say what its records do, so no writer
   copies them (SD-SOURCE-VERBATIM-P). What the document has in a side table it
   has too: its base URI, its unparsed entities, its entities' bases, and the
   typed values the validation kept, each already its normalized value's
   (internal record of 2026-12-01). internal record of 2026-12-04."
  (let* ((doc (sn-document node))
         (copy (copy-structure doc))
         (kept (gethash doc (%typed-value-table)))
         (decoded (sd-decoded doc)))
    (flet ((own (column)
             (let ((new (make-array (length column) :element-type (array-element-type column)
                                                    :adjustable t :fill-pointer (length column))))
               (replace new column))))
      (setf (sd-creation-order copy) (incf *document-creation-counter*)
            (sd-content-offs copy) (own (sd-content-offs doc))
            (sd-content-lens copy) (own (sd-content-lens doc))
            (sd-flagbits copy) (own (sd-flagbits doc))
            (sd-content-strings copy) (copy-seq (sd-content-strings doc))
            (sd-type-ids copy) (copy-seq (sd-type-ids doc))
            ;; The content strings above stay STRONG (COPY-SEQ of the weak
            ;; cache is a plain vector): the validated values below are kept as
            ;; the copy's own strings for its life, as before internal record of 2026-12-07 R2. Its
            ;; wrappers are weak like the document's, its document node its own.
            (sd-wrappers copy) (scaffold-wrapper-cache (length (sd-wrappers doc)))
            (sd-document-node copy) nil))
    (loop for (attribute . string) in values
          for i = (sn-index attribute)
          for octets = (cl-xml-vocabularies/text:encode-string string)
          do (setf (aref (sd-content-offs copy) i) (fill-pointer decoded)
                   (aref (sd-content-lens copy) i) (length octets)
                   (aref (sd-flagbits copy) i) (logior (aref (sd-flagbits copy) i) +sd-flag-decoded-content+)
                   (svref (sd-content-strings copy) i) string)
             ;; through the side buffer's door: the copy is a parsed tree too (internal record of 2026-12-07)
             (let ((*scan-decoded-limit* *in-memory-tree-byte-limit*))
               (loop for o across octets do (%decoded-push o decoded))))
    (setf (aref (sd-flagbits copy) 0) (logior (aref (sd-flagbits copy) 0) +sd-flag-stripped+))
    (when (and kept (eq (car kept) (sd-type-ids doc)))
      (keep-typed-values copy (cdr kept)))
    (let ((bases (gethash doc *slice-entity-bases*))
          (from (scaffold-node doc 0))
          (to (scaffold-node copy 0)))
      (when bases (setf (gethash copy *slice-entity-bases*) bases))
      (when (base-uri from) (setf (base-uri to) (base-uri from)))
      (carry-unparsed-entities from to))
    (scaffold-node copy (sn-index node))))

(defun %note-element-decl (table bytes start end)
  "TABLE — NIL, or an EQUAL table from element-type name AS WRITTEN to
   :ELEMENT-ONLY / :OTHER / :MULTIPLE — with the `<!ELEMENT …>'
   declaration at BYTES[START,END) noted. Element-only is XML 1.0 §3.2.1's
   `children' content spec: a parenthesised model not opening with
   #PCDATA (which is §3.2.2 Mixed); EMPTY and ANY are neither. A second
   declaration of the same name makes it :MULTIPLE, which the Infoset
   answers with NO value for [element content whitespace] (\"If … there
   are multiple declarations, this property has no value\") — so nothing
   is stripped there."
  (flet ((skip-ws (k)
           (loop while (and (< k end) (member (aref bytes k) '(32 9 10 13))) do (incf k))
           k))
    (let* ((name-start (skip-ws (+ start 9)))
           (name-end (or (position-if (lambda (b) (member b '(32 9 10 13 40 62)))
                                      bytes :start name-start :end end)
                         end))
           (spec (skip-ws name-end))
           (element-only (and (< spec end) (= (aref bytes spec) 40)               ; (
                              (let ((k (skip-ws (1+ spec))))
                                (not (and (< k end) (= (aref bytes k) 35))))))   ; #PCDATA
           (name (cl-xml-vocabularies/text:decode-octets bytes :start name-start :end name-end
                                                               :errorp t))
           (table (or table (make-hash-table :test 'equal))))
      (setf (gethash name table)
            (cond ((nth-value 1 (gethash name table)) :multiple)
                  (element-only :element-only)
                  (t :other)))
      table)))

(defun %whitespace-ignorable-p (element-decls stack)
  "Is whitespace-only text HERE not content — SCAFFOLD-SCAN's test at
   each text node, with STACK its open elements (each entry a simple
   vector `#(record frames last-child poff plen loff llen buffer symbol)')?

   At the top level, always: XML 1.0 §2.1 allows only Misc there.
   Inside an element, when ELEMENT-DECLS (%NOTE-ELEMENT-DECL) declares
   the parent's type element-only: the Infoset's [element content
   whitespace], which XDM 3.1's construction from an Infoset
   (#const-infoset-text) makes a
   zero-length text node — discarded — and which XSLT 3.0 §4.3 spells
   out: elements \"defined in a DTD or a Schema to contain element-only
   content will have whitespace text nodes stripped, regardless of the
   xsl:strip-space and xsl:preserve-space declarations\". SaxonJ-HE 13.0
   strips them by default too (its -strip:ignorable). Found by XSLT30TS
   number-4501, once the external subset declaring `iddata (el*)' was
   read at all (2026-09-24). The parent's name is read from its stack
   entry, in whichever buffer it was written — an entity's replacement
   text included."
  (or (null stack)
      (and element-decls
           (let* ((frame (first stack))
                  (poff (svref frame 3)) (plen (svref frame 4)) (loff (svref frame 5))
                  (llen (svref frame 6)) (buffer (svref frame 7)))
             (eq :element-only
                 (gethash (cl-xml-vocabularies/text:decode-octets buffer :start (if (zerop plen) loff poff)
                                                                         :end (+ loff llen)
                                                                         :errorp t)
                          element-decls))))))

(defun %attlist-remember (table bytes noff nlen apoff aplen aloff allen quote-pos tokenized)
  "TABLE with one more ATTLIST default: ((name-off name-len . defaults)
   ...), each default (apoff aplen aloff allen quote-pos tokenized), all
   offsets into BYTES (the source), in declaration order — QUOTE-POS NIL
   for an #IMPLIED or #REQUIRED declaration, which binds and supplies
   nothing; TOKENIZED true for any type but CDATA. Keyed by the element
   name AS WRITTEN — a DTD is not namespace-aware, so `p:a` and `a` are
   different types. XML 1.0 §3.3: \"When more than one definition is
   provided for the same attribute of a given element type, the first
   declaration is binding and later declarations are ignored.\""
  (let ((entry (find-if (lambda (e) (slices-equal noff nlen (first e) (second e) bytes bytes))
                        table)))
    ;; Entries NEWEST FIRST: an element type's AttDefs usually come
    ;; together, so the search above hits the first entry; every reader
    ;; finds an entry by name, so their order is no one's. (Appended, a
    ;; 4800-declaration subset cost 18.2 ms against 10.0 once every AttDef
    ;; was remembered — X12d, 2026-10-15.) Within an entry, declaration
    ;; order is kept: the first declaration binds.
    (unless entry
      (setf entry (list noff nlen))
      (push entry table))
    (unless (find-if (lambda (d)
                       (and (slices-equal apoff aplen (first d) (second d) bytes bytes)
                            (slices-equal aloff allen (third d) (fourth d) bytes bytes)))
                     (cddr entry))
      (setf (cddr entry) (append (cddr entry) (list (list apoff aplen aloff allen quote-pos tokenized)))))
    table))

(defun %attribute-tokenized-value-1 (table doc bytes poff plen loff llen apoff aplen aloff allen voff vlen vdec)
  "%ATTRIBUTE-TOKENIZED-VALUE's lookup, out of line: the value collapsed
   (%SPACE-COLLAPSED) when TABLE's binding declaration of this attribute
   of this element type — names in BYTES, the table's in DOC's source, as
   %ATTLIST-UNWRITTEN compares them — has a tokenized type."
  (let* ((source (sd-source doc))
         (name-off (if (zerop plen) loff poff))
         (name-len (- (+ loff llen) name-off))
         (entry (find-if (lambda (e) (slices-equal name-off name-len (first e) (second e) bytes source))
                         table))
         (def (and entry
                   (find-if (lambda (d)
                              (and (slices-equal apoff aplen (first d) (second d) bytes source)
                                   (slices-equal aloff allen (third d) (fourth d) bytes source)))
                            (cddr entry)))))
    (if (sixth def)
        (%space-collapsed doc (if vdec (sd-decoded doc) bytes) voff vlen vdec)
        (values voff vlen vdec))))

(declaim (inline %attribute-tokenized-value))

(defun %attribute-tokenized-value (table doc bytes poff plen loff llen apoff aplen aloff allen voff vlen vdec)
  "(values OFF LEN DECODEDP): the attribute value VOFF/VLEN/VDEC, as
   ATTRIBUTE-VALUE returned it, given XML 1.0 §3.3.3's further
   normalisation when the DTD declares the attribute (APOFF..ALLEN) of the
   element type (POFF..LLEN) with any type but CDATA: \"If the attribute
   type is not CDATA, then the XML processor MUST further process the
   normalized attribute value by discarding any leading and trailing space
   (#x20) characters, and by replacing sequences of space (#x20)
   characters by a single space (#x20) character.\" Written and defaulted
   values alike, namespace declarations included (a declared NMTOKEN
   `xmlns:b' collapses before it binds — W3C rmt-ns10-012). Until
   2026-10-15 no type was interpreted (W3C valid-sa-058/096/111, sa02,
   not-sa02..04, ibm32i03).

   INLINE, so a document whose DTD declares no attribute (TABLE NIL) —
   nearly all — pays one test per attribute and no call."
  (if table
      (%attribute-tokenized-value-1 table doc bytes poff plen loff llen apoff aplen aloff allen voff vlen vdec)
      (values voff vlen vdec)))

(defun %xmlns-attribute-kind (bytes apoff aplen aloff allen)
  ":PREFIXED for xmlns:p, :BARE for xmlns, else NIL — the test
   SCAFFOLD-SCAN's start-tag loop makes inline for written attributes,
   for the defaulted ones."
  (flet ((xmlns-at (off len)
           (and (= len 5)
                (loop for c in '(120 109 108 110 115)
                      for k from 0
                      always (= (aref bytes (+ off k)) c)))))
    (cond ((xmlns-at apoff aplen) :prefixed)
          ((and (zerop aplen) (xmlns-at aloff allen)) :bare))))

(defun %attlist-unwritten (table bytes doc poff plen loff llen raw declarations)
  "The defaults TABLE holds for the element type the start tag at
   POFF/PLEN/LOFF/LLEN (in BYTES) names, minus what the tag wrote
   itself: RAW's attribute names (spans in BYTES), and for an xmlns
   default the prefixes DECLARATIONS already holds. Each result is
   (apoff aplen aloff allen quote-pos), offsets into DOC's SOURCE —
   which is BYTES only outside an entity; the caller decides what to
   do when it is not."
  (let* ((source (sd-source doc))
         (name-off (if (zerop plen) loff poff))
         (name-len (- (+ loff llen) name-off))
         (entry (find-if (lambda (e)
                           (slices-equal name-off name-len (first e) (second e) bytes source))
                         table)))
    (loop for (apoff aplen aloff allen quote-pos) in (cddr entry)
          unless (or (null quote-pos)   ; #IMPLIED / #REQUIRED: binds, supplies nothing
                     (find-if (lambda (a)
                                (and (slices-equal apoff aplen (first a) (second a) source bytes)
                                     (slices-equal aloff allen (third a) (fourth a) source bytes)))
                              raw)
                     (let ((xmlns (%xmlns-attribute-kind source apoff aplen aloff allen)))
                       (and xmlns
                            (assoc (if (eq xmlns :prefixed) (sd-string doc aloff allen nil) "")
                                   declarations :test #'string=))))
            collect (list apoff aplen aloff allen quote-pos))))

(defun %entity-buffer-with-defaults (repl name table source cache)
  "The buffer an entity's replacement text REPL is scanned from, and the
   CACHE (a hash table or NIL) it is kept in: REPL itself when the DTD
   declares no attribute defaults (TABLE NIL); otherwise REPL followed by
   SOURCE up to the end of the last default's literal — so that a default,
   whose spans are SOURCE offsets, is read inside the entity at those
   offsets plus (LENGTH REPL), the scanner's limit there (%ATTLIST-SHIFTED).
   One copy per entity NAME (the first declaration binds, §4.2).

   XML 1.0 §3.3.2: an element \"without a specification for an attribute
   for which it has read a default value declaration\" is reported \"with
   the declared default value\", and §5.1 asks it of a non-validating
   processor for the declarations it reads — wherever the element is, an
   entity's replacement text included (§4.4.2: \"processed in place of the
   reference itself as though it were part of the document\"). Until
   2026-10-15 such an element was refused \"— not modelled\" (W3C
   valid-ext-sa-013, and the suite's own catalog xmlconf.xml)."
  (cond
    ((null table) (values repl cache))
    ((and cache (gethash name cache)) (values (gethash name cache) cache))
    (t
     (let ((cache (or cache (make-hash-table :test 'equal)))
           ;; 0 when no default has a literal (LOOP's MAXIMIZE over
           ;; nothing is unspecified, hence the explicit 0s)
           (end (reduce #'max
                        (loop for entry in table
                              nconc (loop for (nil nil nil nil quote-pos) in (cddr entry)
                                          when quote-pos
                                            collect (1+ (position (aref source quote-pos) source
                                                                  :start (1+ quote-pos)))))
                        :initial-value 0)))
       (values (setf (gethash name cache)
                     (if (zerop end)
                         repl
                         (let ((b (make-array (+ (length repl) end) :element-type '(unsigned-byte 8))))
                           (replace b repl)
                           (replace b source :start1 (length repl) :end2 end)
                           b)))
               cache)))))

(defun %attlist-shifted (defaults delta)
  "DEFAULTS (%ATTLIST-UNWRITTEN's (apoff aplen aloff allen quote-pos)
   SOURCE offsets) as offsets into an entity buffer built by
   %ENTITY-BUFFER-WITH-DEFAULTS, whose copy of the source begins at
   DELTA."
  (loop for (apoff aplen aloff allen quote-pos) in defaults
        collect (list (+ apoff delta) aplen (+ aloff delta) allen (+ quote-pos delta))))

(defun %char-ref-octets (buffer start end fail)
  "The UTF-8 octets of the character reference whose `#' is at START in
   BUFFER and whose `;' is at END — `#N' decimal or `#xH' hex — refused
   through FAIL when malformed or not a Char. The ONE door through which a
   non-Char can arrive as a VALUE rather than as bytes: content is a
   zero-copy slice and is never walked per character, so this is where the
   Char production (XML 1.0 §2.2) is enforced — for references in content
   and attribute values (APPEND-ENTITY) and in entity literals
   (%DTD-ENTITY-LITERAL) alike. %XML-1.0-CHAR-P carries the version
   decision and the reason for it.

   Most of what this refuses is illegal under BOTH XML versions and was
   once accepted: #x0, #xFFFE, #xFFFF, and anything above #x10FFFF — the
   last of which reached CODE-CHAR and died as a raw TYPE-ERROR rather than
   a well-formedness refusal."
  (let* ((hex (and (< (1+ start) end) (= (aref buffer (1+ start)) 120)))
         (value 0))
    (loop for k from (if hex (+ start 2) (1+ start)) below end
          for b = (aref buffer k)
          do (setf value
                   (+ (* value (if hex 16 10))
                      (cond ((<= 48 b 57) (- b 48))
                            ((and hex (<= 65 b 70)) (- b 55))
                            ((and hex (<= 97 b 102)) (- b 87))
                            (t (funcall fail "malformed character reference"))))))
    (%require-xml-1.0-char value hex fail)
    (cl-xml-vocabularies/text:encode-string (string (code-char value)))))

(defun %find-semicolon (buffer from limit)
  "The `;' ending an entity or character reference whose name begins at
   FROM in BUFFER, before LIMIT, or NIL. XML names have no length bound, so
   neither can this scan. It WAS bounded, at 12 bytes, which silently made
   every entity name of 11 characters or more unreferenceable —
   `&hsize2space;' in the corpus is exactly that case and reported
   \"unterminated entity reference\" for a reference that is perfectly well
   formed. The cap below only stops a stray `&' from scanning to the end of
   the document.
   MOVED-FROM rev:cl-xml-vocabularies@837121bdbaded79056e04ae5cf24c26bedad34c0/src/dom/scaffold.lisp#local(cl-xml-vocabularies/dom::scaffold-scan find-semicolon)"
  (loop for s of-type fixnum from from below (min limit (+ from 1024))
        when (= (aref buffer s) 59) return s))

(defun %entity-name-string (start end buffer)
  "The entity name at START..END of BUFFER, as a string.
   MOVED-FROM rev:cl-xml-vocabularies@837121bdbaded79056e04ae5cf24c26bedad34c0/src/dom/scaffold.lisp#local(cl-xml-vocabularies/dom::scaffold-scan entity-name-string)"
  (cl-xml-vocabularies/text:decode-octets buffer :start start :end end :errorp t))

(defstruct (dtd-cursor (:conc-name dc-))
  "Where the DOCTYPE scan is: the document's BYTES, the position I, the end
   N, the SOURCE pathname (external identifiers resolve against it), and
   the DTD-DECLARATIONS being written. The prolog's own state — the body's
   element stack, namespace scopes, input stack and output document are
   not here, because the DTD never touches them (narrative
   clause-churn-2026-10 measured it)."
  (bytes nil :type (or null octets))
  (i 0 :type fixnum)
  (n 0 :type fixnum)
  (source nil)
  (decls nil))

(defun %dtd-fail (c message)
  "The well-formedness refusal at cursor C's position — SCAFFOLD-SCAN's
   FAIL, for the DOCTYPE."
  (error 'scaffold-error :message message :position (dc-i c) :source (dc-source c)))

(defun %dtd-matches (c p)
  "Do the octets P begin at cursor C's position?"
  (declare (type octets p))
  (let ((i (dc-i c)) (bytes (dc-bytes c)))
    (and (<= (+ i (length p)) (dc-n c))
         (loop for j of-type fixnum below (length p)
               always (= (aref bytes (+ i j)) (aref p j))))))

(defmacro with-dtd-cursor ((c) &body body)
  "BODY with I, N, BYTES, SOURCE and DECLS naming cursor C's places (so
   `(incf i)' advances the cursor), FAIL refusing at its position, and
   MATCHES testing a literal there — the vocabulary SCAFFOLD-SCAN's own
   closure gives its scanners, so a DTD function reads as it did inside it."
  `(symbol-macrolet ((i (dc-i ,c)) (n (dc-n ,c)) (bytes (dc-bytes ,c))
                     (source (dc-source ,c)) (decls (dc-decls ,c)))
     (macrolet ((matches (pattern)
                  (check-type pattern string)
                  (list '%dtd-matches ',c (cl-xml-vocabularies/text:encode-string pattern))))
       (flet ((fail (message) (%dtd-fail ,c message)))
         (declare (ignorable #'fail))
         ,@body))))

(defun %dtd-skip-ws (c)
  (with-dtd-cursor (c)
    (loop while (and (< i n) (member (aref bytes i) '(32 10 9 13)))
          do (incf i))))

(defun %dtd-skip-quoted (c)
  "Past the quoted literal that begins at cursor C.
   MOVED-FROM rev:cl-xml-vocabularies@837121bdbaded79056e04ae5cf24c26bedad34c0/src/dom/scaffold.lisp#local(cl-xml-vocabularies/dom::scaffold-scan skip-quoted)"
  (with-dtd-cursor (c)
    (let ((q (aref bytes i)))
      (incf i)
      (loop while (and (< i n) (/= (aref bytes i) q)) do (incf i))
      (incf i))))

(defun %dtd-skip-to-decl-end (c)
  "To the `>' that ends a markup declaration, stepping over quoted literals
   so one containing `>' cannot end it early.
   MOVED-FROM rev:cl-xml-vocabularies@837121bdbaded79056e04ae5cf24c26bedad34c0/src/dom/scaffold.lisp#local(cl-xml-vocabularies/dom::scaffold-scan skip-to-decl-end)"
  (with-dtd-cursor (c)
    (loop while (< i n)
          do (let ((b (aref bytes i)))
               (cond ((or (= b 34) (= b 39)) (%dtd-skip-quoted c))
                     ((= b 62) (incf i) (return))
                     (t (incf i)))))))

(defun %dtd-qname (c)
  "The QName at cursor C, as (values PREFIX-OFF PREFIX-LEN LOCAL-OFF
   LOCAL-LEN), the cursor past it. The delimiter loop is SCAFFOLD-SCAN's
   QNAME's, kept apart deliberately: that one runs at every tag, and its
   refusals take their position from the closure's I. The name RULE is
   shared — %REQUIRE-XML-NAME."
  (with-dtd-cursor (c)
    (let ((start i) (colon -1))
      (loop while (and (< i n)
                       (let ((b (aref bytes i)))
                         (not (or (member b '(32 10 9 13))
                                  (member b '#.(mapcar #'char-code '(#\> #\/ #\= #\?)))))))
            do (when (= (aref bytes i) #.(char-code #\:)) (setf colon i))
               (incf i))
      (when (= i start) (fail "empty name"))
      (%require-xml-name bytes start i #'fail)
      (if (= colon -1)
          (values start 0 start (- i start))
          (values start (- colon start) (1+ colon) (- i colon 1))))))

(defun %push-char-ref-replacement (bytes amp semi out fail)
  "Append to OUT the replacement text of the character reference in an
   entity value whose `&' is at AMP and `;' at SEMI in BYTES: the
   character it names (§4.5: references are resolved at declaration) —
   EXCEPT a C0 control other than tab, LF and CR, which is appended as the
   REFERENCE, verbatim.

   Why: such a character is legal only in XML 1.1, and only as a
   reference (XML 1.1 §2.2, RestrictedChar). Resolved here it would sit in
   the replacement text as a LITERAL control, and the scanner, reading the
   replacement as content, refuses a literal control — eduni rmt-054 is
   exactly that, a form-feed reference in an entity value, valid in 1.1.
   Kept as a reference it is resolved where it is used, by the same door
   (%CHAR-REF-OCTETS) and the same 1.1 rule; in an attribute value a
   control from a reference and one from replacement text are both
   appended as themselves (§3.3.3), so the value is the same either way.
   In a 1.0 document %CHAR-REF-OCTETS refuses the reference here first."
  (let ((octets (%char-ref-octets bytes (1+ amp) semi fail)))
    (if (and (= (length octets) 1) (< (aref octets 0) #x20)
             (not (member (aref octets 0) '(#x09 #x0A #x0D))))
        (loop for k from amp to semi do (vector-push-extend (aref bytes k) out))
        (loop for o across octets do (vector-push-extend o out)))))

(defun %dtd-entity-literal (c)
  "The EntityValue literal at cursor C as replacement-text octets.
   §4.5 @construction-of-replacement-text, construction of replacement
   text: character references are resolved HERE, general-entity references
   are left verbatim (bypassed) for EXPAND-REPLACEMENT to resolve at each
   point of use. Doing char refs at declaration time is not an optimisation
   — it is what makes `&#38;#60;' mean a literal `&#60;' rather than a `<'.

   A `%' inside the literal is REFUSED (since 2026-10-02, narrative
   scaffold-wellformedness-2026-10). It used to be left as text, on the
   reasoning that refusing \"would risk rejecting an innocent per-cent
   sign\" — but EntityValue ::= '\"' ([^%&\"] | PEReference | Reference)*
   '\"' (§2.3) has no innocent per-cent sign: a bare one is not
   well-formed, and a declared `%name;' never arrives here, because
   %DTD-FLATTEN expanded it. A bare `&' is refused the same way
   (%REQUIRE-ENTITY-REFERENCE); a well-formed one is kept, bypassed.

   Until 2026-10-01 the reference was decoded by APPENDING it to the
   document's decoded buffer and truncating it back — the DTD borrowing
   the body's output; %CHAR-REF-OCTETS is the shared door instead.
   MOVED-FROM rev:cl-xml-vocabularies@837121bdbaded79056e04ae5cf24c26bedad34c0/src/dom/scaffold.lisp#local(cl-xml-vocabularies/dom::scaffold-scan read-entity-literal)"
  (with-dtd-cursor (c)
    (let ((q (aref bytes i))
          (out (make-array 32 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
      (incf i)
      (loop while (and (< i n) (/= (aref bytes i) q))
            do (let ((b (aref bytes i)))
                 (cond
                   ((and (= b 38) (< (1+ i) n) (= (aref bytes (1+ i)) 35)) ; &#
                    (let ((semi (%find-semicolon bytes (1+ i) n)))
                      (unless semi (fail "unterminated character reference"))
                      (%push-char-ref-replacement bytes i semi out #'fail)
                      (setf i semi)))
                   ;; EntityValue (XML 1.0 §2.3) admits `&' and `%' only
                   ;; as the start of a Reference / PEReference. A `&'
                   ;; is checked and kept (bypassed, §4.5); a `%' that
                   ;; reaches here was not expanded by %DTD-FLATTEN, so it
                   ;; is bare or names a parameter entity nobody declared.
                   ((= b 38)
                    (%require-entity-reference bytes i n #'fail)
                    (vector-push-extend b out))
                   ((= b 37)
                    (fail "`%' in an entity value that is not a declared parameter-entity reference (XML 1.0 §2.3, §4.1)"))
                   ;; §2.11 @line-end-normalisation line-end normalisation
                   ;; applies to the literal like everywhere else.
                   ((= b 13)
                    (vector-push-extend 10 out)
                    (when (and (< (1+ i) n) (= (aref bytes (1+ i)) 10))
                      (incf i)))
                   (t (vector-push-extend b out)))
                 (incf i)))
      (unless (< i n) (fail "unterminated entity value"))
      (incf i)                          ; past the closing quote
      (coerce out 'octets))))

(defun %dtd-entity-decl (c)
  "`<!ENTITY …>' at cursor C, recorded in its DECLS: an internal general
   entity's replacement text (%DTD-ENTITY-LITERAL), or an external one
   (%SCAN-EXTERNAL-ENTITY-DECL). The first declaration of a name binds.
   MOVED-FROM rev:cl-xml-vocabularies@837121bdbaded79056e04ae5cf24c26bedad34c0/src/dom/scaffold.lisp#local(cl-xml-vocabularies/dom::scaffold-scan scan-entity-decl)"
  (with-dtd-cursor (c)
    ;; The declaration's SHAPE first — every S, NDATA for a general entity
    ;; only — by the one owner both DTD readers ask (%DECL-GRAMMAR-ENTITY)
    (let ((text (%decl-text bytes i ">")))
      (when text (%decl-grammar-entity text #'fail)))
    ;; ── WHY AN EXTERNAL SUBSET BLOCKS THIS ──
    ;;
    ;; Expanding the internal entities of a document whose DTD
    ;; also has an EXTERNAL subset would be reading half a DTD
    ;; and reporting the result as if it were whole. The
    ;; external part can declare ATTLIST defaults — attributes
    ;; that belong in the infoset and are nowhere in the
    ;; instance — and this scanner never fetches it.
    ;;
    ;; Not hypothetical: test/xslt30-test/tests/misc/bug/bug-09.xml
    ;; is `<!DOCTYPE TEI.2 SYSTEM "xteixlite.dtd" [ <!ENTITY
    ;; mdash ...> ]>`, and the external DTD gives every element a
    ;; defaulted TEIform attribute. The moment internal entities
    ;; made that file parse, the cxml differential reported the
    ;; scaffold seeing no attributes where cxml saw TEIform —
    ;; the same shape as the ISO-8859-1/attribute-05.xml lesson
    ;; recorded on %DTD-ATTLIST-DECL, arriving by the same
    ;; route: a new capability makes a file parse, and parsing
    ;; it exposes a gap that refusal had been hiding.
    ;;
    ;; So the line is drawn where the scanner can SEE the whole
    ;; DTD: an internal subset and nothing else. This does not
    ;; change which externally-subsetted documents are accepted
    ;; — those without entity declarations parse exactly as they
    ;; always have, defaults unmodelled, which is a pre-existing
    ;; posture and not one to widen here.
    ;;
    ;; Since 2026-09-24 a READABLE external subset never reaches
    ;; this scanner: %DTD-FLATTEN (dtd.lisp) inlines it, parameter
    ;; entities expanded, and the DOCTYPE arrives with no external
    ;; identifier. What still sets DECLS-EXTERNAL-P is a subset
    ;; that could not be read — non-local, missing, malformed — and
    ;; for that one every refusal here stands.
    (when (decls-external-p decls)
      (fail "entity declarations alongside an external DTD subset — not modelled"))
    (incf i 8)                          ; past "<!ENTITY"
    (%dtd-skip-ws c)
    (when (>= i n) (fail "unterminated entity declaration"))
    (when (= (aref bytes i) 37)         ; %
      (fail "parameter entities in the DTD internal subset — not modelled"))
    (let ((name-start i))
      (loop while (and (< i n) (not (member (aref bytes i) '(32 10 9 13))))
            do (incf i))
      (when (= i name-start) (fail "entity declaration without a name"))
      (%require-xml-name bytes name-start i #'fail)
      ;; Namespaces in XML §7: entity names contain no colon.
      (when (find 58 bytes :start name-start :end i)
        (fail "entity name contains a colon (Namespaces in XML §7)"))
      (let ((name (%entity-name-string name-start i bytes)))
        (%dtd-skip-ws c)
        (unless (< i n) (fail "unterminated entity declaration"))
        (let ((b (aref bytes i)))
          (unless (or (= b 34) (= b 39))
            ;; SYSTEM / PUBLIC — an external entity, parsed or unparsed
            ;; (NDATA): %SCAN-EXTERNAL-ENTITY-DECL (2026-09-24).
            (setf i (%scan-external-entity-decl name bytes i n #'fail source decls))
            (return-from %dtd-entity-decl nil))
          (let ((replacement (%dtd-entity-literal c)))
            (%dtd-skip-ws c)
            (unless (and (< i n) (= (aref bytes i) 62))
              (fail "unterminated entity declaration"))
            (incf i)
            (when *dtd-model*
              (%dtd-model-note :entity
                               (make-dtd-entity-decl
                                :name name :origin (%dtd-model-origin)
                                :value (cl-xml-vocabularies/text:decode-octets replacement :errorp t))))
            ;; §4.2 @first-declaration-wins: the FIRST declaration of a
            ;; name wins; a later one for the same name is not an error and
            ;; is simply ignored.
            (let ((d (%decls-open decls)))
              (unless (decls-entities d)
                (setf (decls-entities d) (make-hash-table :test 'equal)))
              (unless (or (nth-value 1 (gethash name (decls-entities d)))
                          ;; an external first declaration whose text was
                          ;; unusable binds the name all the same
                          (assoc name (decls-unusable d) :test #'string=))
                (setf (gethash name (decls-entities d)) replacement)))))))))

(defun %dtd-source-string (bytes off len)
  "The UTF-8 string at OFF, LEN of BYTES — SD-STRING over the source,
   without a document (the DOCTYPE is read before there is anything to
   read it through)."
  (if (zerop len)
      ""
      (cl-xml-vocabularies/text:decode-octets bytes :start off :end (+ off len) :errorp t)))

(defun %dtd-require-ws (c what &optional (section "§3.3"))
  "Step past white space at cursor C, refusing when there is none: the
   grammar's S, which %DTD-SKIP-WS alone treats as S? (WHAT names where,
   and SECTION the rule, for the message). XML 1.0 §3.3 [52] `'<!ATTLIST'
   S Name', [53] `S Name S AttType S DefaultDecl', [60] `('#FIXED' S)?
   AttValue'; §4.7 [82] `'<!NOTATION' S Name S (ExternalID | PublicID)'."
  (with-dtd-cursor (c)
    (let ((start i))
      (%dtd-skip-ws c)
      (when (= i start)
        (fail (format nil "white space required ~A (XML 1.0 ~A)" what section))))))

(defun %dtd-require-ws-since (c before what)
  "Refuse unless the cursor C moved past white space since BEFORE — the S
   %DTD-SKIP-WS has already stepped over, now required."
  (with-dtd-cursor (c)
    (when (= i before)
      (fail (format nil "white space required ~A (XML 1.0 §3.3)" what)))))

(defun %require-default-references (bytes start end decls fail)
  "Refuse an attribute default BYTES[START,END) (the literal's inside)
   holding a direct entity reference the declarations read SO FAR do not
   allow there:

   - XML 1.0 §4.1, WFC: Entity Declared — \"the declaration of a general
     entity MUST precede any reference to it which appears in a default
     value in an attribute-list declaration\" (not-wf-sa-180, ibm68n07);
   - §3.1, WFC: No External Entity References — \"Attribute values MUST
     NOT contain direct or indirect entity references to external
     entities.\", which 3rd-edition erratum E12 extends to a default
     that is never used (rmt-e3e-12);
   - §4.1, WFC: Parsed Entity — an unparsed entity's name in a reference.

   Until 2026-10-15 the references were read only when a start tag used
   the default, so one never used was never read, and one declared after
   the ATTLIST was found by then. An indirect reference stays the
   expansion's to refuse (%REQUIRE-INTERNAL-IN-ATTRIBUTE)."
  (loop for k = (position 38 bytes :start start :end end)   ; &
          then (position 38 bytes :start (1+ k) :end end)
        while k
        unless (and (< (1+ k) end) (= (aref bytes (1+ k)) 35))  ; &# is a character reference
          do (let* ((semi (or (position 59 bytes :start k :end end) end))
                    (name (cl-xml-vocabularies/text:decode-octets bytes :start (1+ k) :end semi :errorp t)))
               (cond ((member name '("amp" "lt" "gt" "apos" "quot") :test #'string=))
                     ((or (assoc name (decls-external-uris decls) :test #'string=)
                          (assoc name (decls-unusable decls) :test #'string=))
                      (funcall fail (format nil "reference to the external entity \"~A\" in an attribute default (XML 1.0 §3.1, WFC: No External Entity References)" name)))
                     ((find name (decls-unparsed decls) :key #'first :test #'string=)
                      (funcall fail (format nil "reference to the unparsed entity \"~A\" (XML 1.0 §4.1, WFC: Parsed Entity)" name)))
                     ((not (and (decls-entities decls) (nth-value 1 (gethash name (decls-entities decls)))))
                      (funcall fail (format nil "entity \"~A\" referenced in an attribute default before it is declared (XML 1.0 §4.1, WFC: Entity Declared)" name)))))))

(defun %dtd-attlist-decl (c)
  "`<!ATTLIST …>' at cursor C, recorded in its DECLS.
   §3.3 AttlistDecl ::= '<!ATTLIST' S Name AttDef* S? '>', AttDef ::= S
   Name S AttType S DefaultDecl. Every AttDef whose DefaultDecl carries an
   AttValue — plain or #FIXED — is REMEMBERED (both name spans and the
   literal's opening quote, all offsets into the source) and supplied at
   each start tag of that element type by SCAN-OPEN-TAG, as though written.
   XML 1.0 §3.3.2 @attribute-defaults Attribute Defaults: \"When an XML
   processor encounters an element without a specification for an
   attribute for which it has read a default value declaration, it MUST
   report the attribute with the declared default value to the
   application.\" — and §5.1 asks exactly this of a non-validating
   processor, which must \"supply default attribute values\" from the
   declarations it reads in the internal subset.

   #IMPLIED and #REQUIRED add nothing: the second is a validity
   constraint, not this scanner's to check. #FIXED is supplied like a
   plain default — that an instance value must match it is a validity
   constraint too. The AttType is checked against its grammar and
   interpreted twice: ID / IDREF(S) for the XDM is-id / is-idrefs
   property, and CDATA or not for §3.3.3 @per-type-rules further
   normalisation of non-CDATA values (%ATTRIBUTE-TOKENIZED-VALUE), for
   written and defaulted attributes alike.

   History: this used to REFUSE any ATTLIST containing a quote — found
   when ISO-8859-1 support let attribute-05.xml (`<!ATTLIST page attfixed
   CDATA #FIXED \"default\">') parse and the cxml-stp differential saw a
   #FIXED attribute the scaffold lacked. Supplying the default is what
   that refusal stood in for. An EXTERNAL subset keeps it, for the reason
   %DTD-ENTITY-DECL gives: the part this scanner never reads may declare
   defaults too, and supplying half a DTD's defaults would be reported as
   the whole.
   MOVED-FROM rev:cl-xml-vocabularies@837121bdbaded79056e04ae5cf24c26bedad34c0/src/dom/scaffold.lisp#local(cl-xml-vocabularies/dom::scaffold-scan scan-attlist-decl)"
  (with-dtd-cursor (c)
    (incf i 9)                          ; past "<!ATTLIST"
    (%dtd-require-ws c "after <!ATTLIST")
    (multiple-value-bind (epoff eplen eloff ellen) (%dtd-qname c)
      (let ((origin (and *dtd-model* (%dtd-model-origin)))
            (name-off (if (zerop eplen) eloff epoff))
            (name-end (+ eloff ellen)))
        (loop
          (let ((before i))
            (%dtd-skip-ws c)
            (when (>= i n) (fail "unterminated attribute-list declaration"))
            (when (= (aref bytes i) 62) (incf i) (return))
            ;; [53] AttDef ::= S Name …: an attribute name is preceded by S
            (%dtd-require-ws-since c before "before an attribute name"))
          (multiple-value-bind (apoff aplen aloff allen) (%dtd-qname c)
            (%dtd-require-ws c "between an attribute name and its type")
            ;; EVERY AttDef is recorded, its kind NIL for anything but
            ;; ID / IDREF(S): §3.3's first declaration binds, so a CDATA
            ;; declaration ahead of an ID one must still win.
            (multiple-value-bind (next kind tokenized type) (%attlist-skip-type bytes i n #'fail)
              (setf i next)
              (push (list (%dtd-source-string bytes name-off (- name-end name-off))
                          (%dtd-source-string bytes (if (zerop aplen) aloff apoff)
                                              (- (+ aloff allen) (if (zerop aplen) aloff apoff)))
                          kind)
                    (decls-attlist-id-types (%decls-open decls)))
              (%dtd-require-ws c "between an attribute type and its default")
              ;; Every AttDef is REMEMBERED, #IMPLIED and #REQUIRED too (a
              ;; NIL quote-pos), and whether its type is tokenized: §3.3,
              ;; "the first declaration is binding", holds for a
              ;; declaration without a default as for one with — an
              ;; external #IMPLIED ahead of an internal default leaves the
              ;; attribute undefaulted (W3C valid-sa-097).
              (let ((default-start i)
                    (quote-pos
                      (cond ((matches "#REQUIRED") (incf i 9) nil)
                            ((matches "#IMPLIED") (incf i 8) nil)
                            (t (when (matches "#FIXED") (incf i 6) (%dtd-require-ws c "after #FIXED"))
                               (unless (and (< i n) (member (aref bytes i) '(34 39)))
                                 (fail "attribute default must be quoted"))
                               (when (decls-external-p decls)
                                 (fail "attribute defaults alongside an external DTD subset — not modelled"))
                               (prog1 i
                                 (let ((quote-pos i))
                                   (%dtd-skip-quoted c)
                                   (%require-default-references bytes (1+ quote-pos) (1- i) decls #'fail)))))))
                (setf (decls-attlist-defaults (%decls-open decls))
                      (%attlist-remember (decls-attlist-defaults decls) bytes
                                         name-off (- name-end name-off)
                                         apoff aplen aloff allen quote-pos tokenized))
                (when origin
                  (%dtd-model-attdef bytes name-off name-end (if (zerop aplen) aloff apoff) (+ aloff allen)
                                     type default-start quote-pos i origin))))))))))

(defun %cm-skip (bytes k lim)
  "K past white space, not beyond LIM — the content-model readers below
   thread the index through calls and return the new one."
  (loop while (and (< k lim) (member (aref bytes k) '(32 9 10 13))) do (incf k))
  k)

(defun %cm-name (bytes k lim fail)
  "Past the Name at K, refused when empty or malformed; the new index —
   and, under *DTD-MODEL*, the particle (:NAME NAME NIL) as a second value."
  (let ((s k))
    (loop while (and (< k lim)
                     (not (member (aref bytes k) '(32 9 10 13 40 41 124 44 63 42 43 62))))
          do (incf k))
    (when (= s k) (funcall fail "element declaration: a name expected (XML 1.0 §3.2)"))
    (%require-xml-name bytes s k fail)
    (values k (and *dtd-model* (list :name (%dtd-source-string bytes s (- k s)) nil)))))

(defun %cm-cp (bytes k lim fail)
  "cp ::= (Name | choice | seq) ('?' | '*' | '+')? — past it from K; under
   *DTD-MODEL*, its particle (DTD-ELEMENT-DECL) as a second value."
  (multiple-value-bind (k particle)
      (let ((k (%cm-skip bytes k lim)))
        (if (and (< k lim) (= (aref bytes k) 40))
            (%cm-group bytes k lim fail)
            (%cm-name bytes k lim fail)))
    (if (and (< k lim) (member (aref bytes k) '(63 42 43)))
        (values (1+ k) (and particle (%cm-occurs particle (aref bytes k))))
        (values k particle))))

(defun %cm-group (bytes k lim fail)
  "choice ::= '(' S? cp ( S? '|' S? cp )+ S? ')'
   seq    ::= '(' S? cp ( S? ',' S? cp )* S? ')'
   From the `(' at K, past the `)'. One separator per group: `(a,b|c)' is
   neither production. Under *DTD-MODEL*, the group's particle as a second
   value — (:SEQ NIL ...) for one cp alone, which is a seq."
  (multiple-value-bind (k first) (%cm-cp bytes (1+ k) lim fail)
    (let ((sep nil) (particles (and first (list first))))
      (loop
        (setf k (%cm-skip bytes k lim))
        (let ((b (if (< k lim) (aref bytes k) 0)))
          (cond ((= b 41)
                 (return (values (1+ k)
                                 (and particles
                                      (list* (if (eql sep 124) :choice :seq) nil (reverse particles))))))
                ((not (member b '(124 44)))
                 (funcall fail "element declaration: `|', `,' or `)' expected in a content model (XML 1.0 §3.2.1)"))
                ((and sep (/= sep b))
                 (funcall fail "element declaration: `|' and `,' mixed in one group (XML 1.0 §3.2.1)"))
                (t (multiple-value-bind (next particle) (%cm-cp bytes (1+ k) lim fail)
                     (setf sep b k next)
                     (when particle (push particle particles))))))))))

(defun %cm-mixed (bytes k lim fail)
  "Mixed ::= '(' S? '#PCDATA' (S? '|' S? Name)* S? ')*'
           | '(' S? '#PCDATA' S? ')'
   From just past `#PCDATA' at K, past the closing `)' or `)*'. Under
   *DTD-MODEL*, (:MIXED NAME ...) as a second value."
  (let ((names 0) (particles '()))
    (loop
      (setf k (%cm-skip bytes k lim))
      (let ((b (if (< k lim) (aref bytes k) 0)))
        (cond ((= b 124)
               (multiple-value-bind (next particle)
                   (%cm-name bytes (%cm-skip bytes (1+ k) lim) lim fail)
                 (setf k next)
                 (when particle (push (second particle) particles)))
               (incf names))
              ((/= b 41)
               (funcall fail "element declaration: `|' or `)' expected in mixed content (XML 1.0 §3.2.2)"))
              ((and (< (1+ k) lim) (= (aref bytes (1+ k)) 42))
               (return (values (+ k 2) (and *dtd-model* (cons :mixed (reverse particles))))))
              ((plusp names)
               (funcall fail "element declaration: mixed content naming elements must end `)*' (XML 1.0 §3.2.2)"))
              (t (return (values (1+ k) (and *dtd-model* (list :mixed))))))))))

(defun %require-element-decl (bytes start end fail)
  "Refuse the `<!ELEMENT …>' at BYTES[START,END) (END past its `>') when
   it does not match the grammar.

     elementdecl ::= '<!ELEMENT' S Name S contentspec S? '>'
     contentspec ::= 'EMPTY' | 'ANY' | Mixed | children
     children    ::= (choice | seq) ('?' | '*' | '+')?

   XML 1.0 §3.2. Until 2026-10-02 the declaration was skipped to its `>'
   and only sniffed for element-content whitespace (%NOTE-ELEMENT-DECL),
   so `(a,|b)' and `(a,b|c)' were accepted (narrative
   scaffold-wellformedness-2026-10). The readers %CM-* thread the index
   and return it, so each stays small; the content model is recursive and
   this is its recursive descent.

   Under *DTD-MODEL* the readers return the contentspec's structure too,
   and the declaration is recorded (DTD-ELEMENT-DECL): the grammar's own
   reader is the model's (dtd-model.lisp)."
  (let* ((lim (max (+ start 9) (1- end)))
         (k (%cm-skip bytes (+ start 9) lim))
         (content nil))
    (multiple-value-bind (after-name name) (%cm-name bytes k lim fail)
      (setf k (%cm-skip bytes after-name lim))
      (flet ((at (s) (and (<= (+ k (length s)) lim)
                          (loop for c across s for j from k
                                always (= (aref bytes j) (char-code c))))))
        (setf k (cond ((= k after-name)
                       (funcall fail "element declaration: white space required after the name (XML 1.0 §3.2)"))
                      ((at "EMPTY") (setf content :empty) (+ k 5))
                      ((at "ANY") (setf content :any) (+ k 3))
                      ((not (and (< k lim) (= (aref bytes k) 40)))
                       (funcall fail "element declaration: EMPTY, ANY or a content model expected (XML 1.0 §3.2)"))
                      (t (let ((inner (%cm-skip bytes (1+ k) lim)))
                           (if (and (<= (+ inner 7) lim)
                                    (loop for c across "#PCDATA" for j from inner
                                          always (= (aref bytes j) (char-code c))))
                               (multiple-value-bind (next mixed) (%cm-mixed bytes (+ inner 7) lim fail)
                                 (setf content mixed)
                                 next)
                               (multiple-value-bind (after group) (%cm-group bytes k lim fail)
                                 (setf content group)
                                 (if (and (< after lim) (member (aref bytes after) '(63 42 43)))
                                     (progn (when group (%cm-occurs group (aref bytes after)))
                                            (1+ after))
                                     after)))))))
        (unless (= (%cm-skip bytes k lim) lim)
          (funcall fail "element declaration: unexpected text before `>' (XML 1.0 §3.2)"))
        (when name
          (%dtd-model-note :element (make-dtd-element-decl :name (second name) :content content
                                                           :origin (%dtd-model-origin))))))))

(defun %dtd-notation-decl (c)
  "`<!NOTATION …>' at cursor C, read for its well-formedness — a notation
   is a validity matter to everything downstream, and recorded only under
   *DTD-MODEL* (DTD-NOTATION-DECL).

     NotationDecl ::= '<!NOTATION' S Name S (ExternalID | PublicID) S? '>'
     PublicID     ::= 'PUBLIC' S PubidLiteral

   XML 1.0 §4.7. Until 2026-10-02 this was skipped to its `>' unread,
   which accepted a public identifier holding any character
   (narrative scaffold-wellformedness-2026-10)."
  (with-dtd-cursor (c)
    (incf i 10)                         ; past "<!NOTATION"
    (%dtd-require-ws c "after <!NOTATION" "§4.7 [82]")
    (let ((start i) public system)
      (%dtd-qname c)
      ;; Namespaces in XML §7: "No entity names, processing instruction
      ;; targets, or notation names contain any colons."
      (when (find 58 bytes :start start :end i)
        (fail "notation name contains a colon (Namespaces in XML §7)"))
      (let ((name-end i))
        (%dtd-require-ws c "after a notation name" "§4.7 [82]")
        (flet ((literal ()
                 (unless (and (< i n) (member (aref bytes i) '(34 39)))
                   (fail "a quoted literal expected in a notation declaration (XML 1.0 §4.7)"))
                 (let* ((start (1+ i)) (end (position (aref bytes i) bytes :start start :end n)))
                   (unless end (fail "unterminated literal in a notation declaration"))
                   (setf i (1+ end))
                   (%dtd-source-string bytes start (- end start)))))
          ;; [75] ExternalID | [83] PublicID: the SHAPE is the one owner's
          ;; (%DECL-GRAMMAR-EXTERNAL-ID); the reads below take the content.
          (let ((text (%decl-text bytes i ">")))
            (when text (%decl-grammar-external-id text 0 #'fail :public-alone t)))
          (cond ((matches "SYSTEM") (incf i 6) (%dtd-skip-ws c) (setf system (literal)))
                ((matches "PUBLIC") (incf i 6) (%dtd-skip-ws c)
                 (setf public (literal))
                 (%require-pubid-literal public #'fail)
                 (%dtd-skip-ws c)
                 (when (and (< i n) (member (aref bytes i) '(34 39))) (setf system (literal))))
                (t (fail "SYSTEM or PUBLIC expected in a notation declaration (XML 1.0 §4.7)")))
          (%dtd-skip-ws c)
          (unless (and (< i n) (= (aref bytes i) 62))
            (fail "unterminated notation declaration (XML 1.0 §4.7)"))
          (incf i)
          (when *dtd-model*
            (%dtd-model-note :notation
                             (make-dtd-notation-decl :name (%dtd-source-string bytes start (- name-end start))
                                                     :public public :system system
                                                     :origin (%dtd-model-origin)))))))))

(defun %dtd-pi (c)
  "A processing instruction in the DTD at cursor C (at its `<?'), read
   for its well-formedness and stepped past: §2.8 [29] markupdecl admits
   PI, and §2.6 [16]-[17] is its grammar — a Name for a target, never
   `xml' in any case, then S or `?>'. Until 2026-10-15 it was skipped to
   its `?>' unread, which accepted an XML declaration inside the subset
   (not-wf-sa-149, ibm29n01) and a target of any characters (ibm85n01,
   ibm88n01, ibm89n01)."
  (with-dtd-cursor (c)
    (incf i 2)
    (let ((start i))
      (%dtd-qname c)
      (%require-pi-target bytes start i #'fail))
    (%require-pi-target-end bytes i n #'fail)
    (loop while (and (< i n) (not (matches "?>"))) do (incf i))
    (unless (< i n) (fail "unterminated PI in DTD"))
    (incf i 2)))

(defun %dtd-internal-subset (c)
  "The internal subset from cursor C (past its `[') through its `]'.
   MOVED-FROM rev:cl-xml-vocabularies@837121bdbaded79056e04ae5cf24c26bedad34c0/src/dom/scaffold.lisp#local(cl-xml-vocabularies/dom::scaffold-scan scan-internal-subset)"
  (with-dtd-cursor (c)
    (loop
      (%dtd-skip-ws c)
      (when (>= i n) (fail "unterminated DTD internal subset"))
      (let ((b (aref bytes i)))
        (cond
          ((= b 93) (incf i) (return))  ; ]
          ((matches "<!--")
           (incf i 4)
           (loop while (and (< i n) (not (matches "-->"))) do (incf i))
           (unless (< i n) (fail "unterminated comment in DTD"))
           (incf i 3))
          ((matches "<?") (%dtd-pi c))
          ((matches "<!ENTITY") (%dtd-entity-decl c))
          ((matches "<!ATTLIST") (%dtd-attlist-decl c))
          ((matches "<!ELEMENT")
           ;; Noted for [element content whitespace] — see
           ;; %WHITESPACE-IGNORABLE-P.
           (let ((start i))
             (%dtd-skip-to-decl-end c)
             (%require-element-decl bytes start i #'fail)
             (let ((d (%decls-open decls)))
               (setf (decls-element-decls d)
                     (%note-element-decl (decls-element-decls d) bytes start i)))))
          ((matches "<!NOTATION") (%dtd-notation-decl c))
          ;; A parameter-entity REFERENCE where a declaration belongs.
          ;; Since parameter-entity DECLARATIONS are refused, one
          ;; appearing here can only pull in declarations from somewhere
          ;; this scanner cannot see, which is precisely what must not
          ;; pass quietly.
          ((= b 37) (fail "parameter entity reference in DTD internal subset — not modelled"))
          (t (fail "unrecognised declaration in DTD internal subset")))))))

(defun %decl-text (seq start stop-chars)
  "The text of the markup at START in SEQ (a string or octets, decoded as
   UTF-8) up to the first character of STOP-CHARS outside a quoted
   literal — INCLUDED when it is `>' — or NIL when there is none: the
   declaration a %DECL-GRAMMAR-… function reads."
  (let ((n (length seq)) (k start) (quote nil))
    (flet ((ch (k) (let ((x (elt seq k))) (if (characterp x) x (code-char x)))))
      (loop while (< k n)
            do (let ((c (ch k)))
                 (cond (quote (when (char= c quote) (setf quote nil)))
                       ((member c '(#\" #\')) (setf quote c))
                       ((find c stop-chars)
                        (let ((end (if (char= c #\>) (1+ k) k)))
                          (return-from %decl-text
                            (if (stringp seq)
                                (subseq seq start end)
                                (cl-xml-vocabularies/text:decode-octets seq :start start :end end :errorp t)))))))
               (incf k)))
    nil))

(defun %decl-grammar-external-id (text k fail &key public-alone)
  "THE ONE READER of an ExternalID's SHAPE (XML 1.0 §4.2.2, [75]; [83]
   PublicID for a notation, PUBLIC-ALONE), over the declaration TEXT (a
   string) from K, where the keyword must begin. Returns the index after
   the last literal. Its callers — the DOCTYPE head, an ENTITY
   declaration, a NOTATION declaration, in the scanner and in the DTD
   rewrite (dtd.lisp) alike — are %DECL-GRAMMAR-DOCTYPE-HEAD and
   %DECL-GRAMMAR-ENTITY.

     [75] ExternalID ::= 'SYSTEM' S SystemLiteral
                       | 'PUBLIC' S PubidLiteral S SystemLiteral
     [83] PublicID   ::= 'PUBLIC' S PubidLiteral

   The keywords are case-sensitive; each S is REQUIRED (until 2026-10-15
   `SYSTEM\"a.dtd\"', `PUBLIC \"x\"\"y\"' and a lower-case `public' all
   passed — the conformance suite's §4.2.2 class; X12)."
  (flet ((ws-p (c) (member c '(#\Space #\Tab #\Newline #\Return)))
         (bad (what) (funcall fail (format nil "~A (XML 1.0 §4.2.2 [75] ExternalID)" what))))
    (labels ((skip-s (k what)
               (let ((e (or (position-if-not #'ws-p text :start k) (length text))))
                 (when (= e k) (bad (format nil "white space required ~A" what)))
                 e))
             (literal (k what)
               (unless (and (< k (length text)) (member (char text k) '(#\" #\')))
                 (bad (format nil "a quoted ~A expected" what)))
               (let ((close (position (char text k) text :start (1+ k))))
                 (unless close (bad (format nil "unterminated ~A" what)))
                 (1+ close))))
      (cond ((and (<= (+ k 6) (length text)) (string= "SYSTEM" text :start2 k :end2 (+ k 6)))
             (literal (skip-s (+ k 6) "after SYSTEM") "system literal"))
            ((and (<= (+ k 6) (length text)) (string= "PUBLIC" text :start2 k :end2 (+ k 6)))
             (let* ((after-pub (literal (skip-s (+ k 6) "after PUBLIC") "public identifier"))
                    (next (or (position-if-not #'ws-p text :start after-pub) (length text))))
               (cond ((and (< next (length text)) (member (char text next) '(#\" #\')))
                      (when (= next after-pub)
                        (bad "white space required between the public identifier and the system literal"))
                      (literal next "system literal"))
                     (public-alone after-pub)
                     (t (bad "a system literal must follow the public identifier")))))
            (t (bad "SYSTEM or PUBLIC expected"))))))

(defun %decl-grammar-entity-def (text k pe bad fail)
  "The EntityDef (PE NIL) or PEDef (PE true) of the ENTITY declaration TEXT
   from K, its first character; the index after it. BAD refuses with a
   phrase (%DECL-GRAMMAR-ENTITY's, which adds the citation); FAIL is the
   ExternalID owner's, which cites [75] itself.

     [73] EntityDef ::= EntityValue | (ExternalID NDataDecl?)
     [74] PEDef     ::= EntityValue | ExternalID
     [76] NDataDecl ::= S 'NDATA' S Name

   The ExternalID is %DECL-GRAMMAR-EXTERNAL-ID's."
  (flet ((ws-p (c) (member c '(#\Space #\Tab #\Newline #\Return))))
    (if (and (< k (length text)) (member (char text k) '(#\" #\')))
        (let ((close (position (char text k) text :start (1+ k))))
          (unless close (funcall bad "an unterminated entity value"))
          (1+ close))
        (let* ((k (%decl-grammar-external-id text k fail))
               (after (or (position-if-not #'ws-p text :start k) (length text))))
          (if (not (and (<= (+ after 5) (length text)) (string= "NDATA" text :start2 after :end2 (+ after 5))))
              k
              (let* ((n0 (or (position-if-not #'ws-p text :start (+ after 5)) (length text)))
                     (n1 (or (position-if (lambda (c) (or (ws-p c) (member c '(#\" #\' #\> #\%)))) text :start n0)
                             (length text))))
                (when pe (funcall bad "NDATA on a parameter entity ([74] PEDef has none)"))
                (when (= after k) (funcall bad "white space required before NDATA"))
                (when (= n0 (+ after 5)) (funcall bad "white space required after NDATA"))
                (when (= n0 n1) (funcall bad "a notation name expected after NDATA"))
                n1))))))

(defun %decl-grammar-entity (text fail)
  "Refuse the ENTITY declaration TEXT — `<!ENTITY' through its closing `>',
   a string — unless it has the SHAPE XML 1.0 §4.2 gives it:

     [71] GEDecl ::= '<!ENTITY' S Name S EntityDef S? '>'
     [72] PEDecl ::= '<!ENTITY' S '%' S Name S PEDef S? '>'
     [73] EntityDef ::= EntityValue | (ExternalID NDataDecl?)
     [74] PEDef ::= EntityValue | ExternalID
     [76] NDataDecl ::= S 'NDATA' S Name

   — every S required, NDATA for a general entity only. The name's
   characters and the literal's content are the readers' own checks
   (%REQUIRE-XML-NAME, %DTD-ENTITY-LITERAL); this is the frame they sit
   in. The one owner for both readers of a declaration: the scanner's
   internal subset (%DTD-ENTITY-DECL) and the DTD rewrite (dtd.lisp
   %DF-ENTITY-DECL). Until 2026-10-15 `<!ENTITY% e \"\">', `<!ENTITY e
   SYSTEM \"x\"NDATA n>' and a parameter entity with NDATA all passed (the
   conformance suite's §4.2 class; X12)."
  (flet ((ws-p (c) (member c '(#\Space #\Tab #\Newline #\Return)))
         (bad (what) (funcall fail (format nil "~A in an entity declaration (XML 1.0 §4.2 [71]-[76])" what))))
    (labels ((skip-s (k what)
               (let ((e (or (position-if-not #'ws-p text :start k) (length text))))
                 (when (= e k) (bad (format nil "white space required ~A" what)))
                 e))
             (name-end (k)
               (or (position-if (lambda (c) (or (ws-p c) (member c '(#\" #\' #\> #\%)))) text :start k)
                   (length text))))
      (let* ((k (skip-s 8 "after <!ENTITY"))
             (pe (and (< k (length text)) (char= (char text k) #\%)))
             (k (if pe (skip-s (1+ k) "after the % of a parameter entity") k))
             (e (name-end k)))
        (when (= e k) (bad "a name expected"))
        (setf k (%decl-grammar-entity-def text (skip-s e "after the entity's name") pe #'bad fail))
        (let ((close (or (position-if-not #'ws-p text :start k) (length text))))
          (unless (and (< close (length text)) (char= (char text close) #\>))
            (bad (format nil "`~A' where the declaration should close"
                         (if (< close (length text)) (char text close) "end")))))))))

(defun %decl-grammar-doctype-head (text fail)
  "Refuse the DOCTYPE head TEXT — `<!DOCTYPE' up to (not including) its
   `[' or `>', a string — unless it is

     [28] doctypedecl ::= '<!DOCTYPE' S Name (S ExternalID)? S? …

   (XML 1.0 §2.8): the ExternalID, when present, by
   %DECL-GRAMMAR-EXTERNAL-ID — case-sensitive keywords, every S, a system
   literal after PUBLIC. Asked by the scanner (SCAN-DOCTYPE-DECLARATION)
   and the DTD rewrite (%DTD-FLATTEN-DOCTYPE), whichever reads the head."
  (flet ((ws-p (c) (member c '(#\Space #\Tab #\Newline #\Return)))
         (bad (what) (funcall fail (format nil "~A in the document type declaration (XML 1.0 §2.8 [28])" what))))
    (let* ((k (or (position-if-not #'ws-p text :start 9) (length text))))
      (when (= k 9) (bad "white space required after <!DOCTYPE"))
      (let* ((e (or (position-if #'ws-p text :start k) (length text)))
             (after (or (position-if-not #'ws-p text :start e) (length text))))
        (when (= e k) (bad "a name expected"))
        (when (< after (length text))
          (%decl-grammar-external-id text after fail)
          (let ((tail (or (position-if-not #'ws-p text :start (%decl-grammar-external-id text after fail))
                          (length text))))
            (when (< tail (length text))
              (bad (format nil "`~A' after the external identifier" (char text tail))))))))))

(defun %dtd-require-doctype-pubid (c)
  "At cursor C a DOCTYPE's SYSTEM or PUBLIC keyword: when PUBLIC, refuse a
   following PubidLiteral holding a non-PubidChar (%REQUIRE-PUBID-LITERAL).
   Reads ahead only — the DOCTYPE loop still steps over the literal. A
   readable external subset never reaches here (%DTD-FLATTEN dropped the
   identifier, checking it on the way); this is the posture for one that
   could not be read.

   Returns the public identifier (delimiters stripped), or NIL — what
   PUBLIC-DTD-ENTITY-REPLACEMENT selects HTML's references by."
  (with-dtd-cursor (c)
    (when (matches "PUBLIC")
      (let* ((k (position-if-not (lambda (b) (member b '(32 10 9 13))) bytes :start (+ i 6) :end n))
             (q (and k (aref bytes k)))
             (close (and (member q '(34 39)) (position q bytes :start (1+ k) :end n))))
        (when close
          (let ((public (%dtd-source-string bytes (1+ k) (- close k 1))))
            (%require-pubid-literal public #'fail)
            public))))))

(defun scan-doctype-declaration (bytes i n source decls)
  "The document type declaration whose `<!DOCTYPE' is at I in BYTES (N the
   end, SOURCE the pathname its external identifiers resolve against),
   recorded in DECLS — an empty DTD-DECLARATIONS, FROZEN on return. Returns
   NEXT, past the declaration's `>'. The PROLOG half of SCAFFOLD-SCAN: it
   reads only the bytes and writes only the declarations, and the body
   reads them (narrative clause-churn-2026-10).

   The body passes its own value rather than receiving a new one: its
   binding is never assigned, and there is exactly one declarations value
   per scan.

   To the internal subset's `[', or the declaration's `>'. Quoted literals
   are skipped whole: a PUBLIC identifier is allowed to contain `>', and
   the old depth counter would have ended the DOCTYPE in the middle of one.
   MOVED-FROM rev:cl-xml-vocabularies@837121bdbaded79056e04ae5cf24c26bedad34c0/src/dom/scaffold.lisp#local(cl-xml-vocabularies/dom::scaffold-scan scan-doctype)"
  (let ((c (make-dtd-cursor :bytes bytes :i i :n n :source source :decls decls)))
    (with-dtd-cursor (c)
      ;; the head's SHAPE — [28] and its ExternalID (%DECL-GRAMMAR-DOCTYPE-HEAD)
      (let ((head (%decl-text bytes i "[>")))
        (when head (%decl-grammar-doctype-head (string-right-trim ">" head) #'fail)))
      (incf i 9)                        ; past "<!DOCTYPE"
      (when *dtd-model* (setf (dm-root *dtd-model*) (%dtd-model-doctype-name bytes i n)))
      (loop while (< i n)
            do (let ((b (aref bytes i)))
                 (cond
                   ((or (= b 34) (= b 39)) (%dtd-skip-quoted c))
                   ((or (matches "SYSTEM") (matches "PUBLIC"))
                    (setf (decls-external-p (%decls-open decls)) t)
                    ;; The PubidLiteral after PUBLIC (XML 1.0 §2.3) — the
                    ;; SYSTEM case checks nothing (any Char but the quote).
                    ;; Kept: it selects HTML's references for an undeclared
                    ;; reference (undeclared-entities.lisp).
                    (setf (decls-public-id decls) (%dtd-require-doctype-pubid c))
                    (incf i 6))
                   ((= b 91) (incf i) (%dtd-internal-subset c) (return))
                   ((= b 62) (return))
                   (t (incf i)))))
      ;; Past the closing `>' of the DOCTYPE declaration itself: [28]
      ;; `('[' intSubset ']' S?)? '>'' — white space alone may sit
      ;; between them. Skipping to the next `>' accepted `] %e; >'
      ;; (not-wf-sa-164).
      (%dtd-skip-ws c)
      (unless (and (< i n) (= (aref bytes i) 62))
        (fail "`>' expected to end the document type declaration (XML 1.0 §2.8 [28])"))
      (incf i)
      (setf (decls-frozen decls) t)
      i)))

(defun %markup-at (bytes i n)
  "What the markup at I in BYTES (a `<', N the scan's limit) opens: :END
   (`</'), :PI (`<?'), :COMMENT, :CDATA or :DOCTYPE (`<!--', `<![CDATA[',
   `<!DOCTYPE'), else :START — a start tag, or what SCAN-OPEN-TAG refuses.

   TOLD BY THE OCTET AFTER THE `<' (internal record of 2026-12-01 R2, decision of 2026-11-30). The scan's
   loop asked four MATCHES in turn — comment, CDATA, DOCTYPE, PI — and the
   end tag fifth, so the commonest markup of all, a start tag, paid all five
   before its dispatch: 5.0% of a parse of xmark4. The second octet decides
   every case but the three `<!' ones, which are asked only after a `!'. A
   call returning a keyword, so SCAFFOLD-SCAN's dispatch is a CASE of the
   same clauses and its complexity does not rise."
  (declare (type octets bytes) (type fixnum i n) (optimize speed))
  (macrolet ((at (pattern)
               ;; PATTERN's octets, a constant, at I
               `(let ((p ,(cl-xml-vocabularies/text:encode-string pattern)))
                  (declare (type octets p))
                  (and (<= (+ i (length p)) n)
                       (loop for j of-type fixnum below (length p)
                             always (= (aref bytes (+ i j)) (aref p j)))))))
    (case (if (< (1+ i) n) (aref bytes (1+ i)) 0)
      (47 :end)
      (63 :pi)
      (33 (cond ((at "<!--") :comment)
                ((at "<![CDATA[") :cdata)
                ((at "<!DOCTYPE") :doctype)
                (t :start)))
      (t :start))))

(defun %clean-text-run-end (bytes i n input-stack)
  "The index of the `<' that ends the character-data run starting at I in
   BYTES (N the scan's limit) when the run needs nothing — no reference, no
   `]', no control octet but tab and LF on the way (+TEXT-STOP-OCTETS+), the
   `<' opening no CDATA section the run would read on into, and the run in
   the source, not an entity's text (INPUT-STACK empty) — else NIL.

   SUCH A RUN IS ONE CLEAN SLICE OF THE SOURCE (internal record of 2026-12-01 R4, decision of 2026-11-30),
   so SCAN-TEXT records it at once; it built a piece list for it (four conses,
   a NREVERSE, a DESTRUCTURING-BIND) and read it back, 7.6% of a parse of
   xmark4, where most runs are such. Every other run takes the piece path as
   before."
  (declare (type octets bytes) (type fixnum i n) (optimize speed))
  (and (null input-stack)
       (let ((k (%find-in-octet-set +text-stop-octets+ bytes i n)))
         (declare (type fixnum k))
         (and (< k n)
              (= (aref bytes k) 60)
              (not (and (< (+ k 2) n) (= (aref bytes (+ k 1)) 33) (= (aref bytes (+ k 2)) 91)))
              k))))

(defun %require-white-space-outside (bytes i n stack fail)
  "Outside the document element (STACK empty), refuse character data that
   is not white space between I and the next `<' in BYTES: XML 1.0 §2.1,
   `document ::= prolog element Misc*', admits only Misc there. SCAFFOLD-
   SCAN's test before each text run, a call rather than its own loop so the
   scan's complexity stays at its ceiling (internal record of 2026-12-01 R4)."
  (declare (type octets bytes) (type fixnum i n))
  (when (null stack)
    (loop for k of-type fixnum from i below n
          until (= (aref bytes k) 60)
          unless (member (aref bytes k) '(32 10 9 13))
            do (funcall fail "character data outside the document element"))))

(defun scaffold-scan (bytes strip &optional source handler (index-p t) symbols window)
  "Scan BYTES into a scaffold document, and — when HANDLER is
   non-NIL — drive the XML event protocol (navigator.lisp) from the
   same single pass.

   HANDLER is the seam this scanner needs to stop being a
   tree-builder. Today it is ADDITIONAL to the index: both happen, and
   that is deliberate, because it makes the two directly comparable —
   SCAFFOLD-EMIT-EVENTS canonicalises the event stream while
   SLICE-TO-C14N canonicalises the tree built from the very same scan,
   and any disagreement is a defect in the emission rather than a
   difference between two documents. Making the index optional is the
   next step and is now a matter of skipping ADD-RECORD, not of
   restructuring the scan.

   With HANDLER NIL the cost is one null test at each of the eleven
   emit points, which is why the tree path's benchmark is unmoved.

   WINDOW (an OCTET-WINDOW, with INDEX-P NIL): BYTES is its prepared head,
   and the main loop, having read to the end of the last complete token,
   refills from it (%WINDOW-REFILL) rather than ending — the input bounded
   (docs/backlog/full-streaming.xhtml G1, 2026-10-21).

   An engine entry point (internal record of 2026-11-19): outside every engine scope it
   re-enters itself inside WITH-ENGINE-SCOPE."
  (declare (type octets bytes))
  (enter-engine-scope scaffold-scan (scaffold-scan bytes strip source handler index-p symbols window))
  (let* ((*scan-xml-version* (%document-xml-version bytes))   ; the one door
         (*scan-standalone* nil)        ; … or standalone="yes"
         ;; the side buffer's limit, only when a tree is built (internal record of 2026-12-07)
         (*scan-decoded-limit* (%scan-decoded-limit index-p))
         (doc (make-scaffold-document
                :source bytes
                :xml-version *scan-xml-version*
                ;; Only when emitting — the tree path never consults it.
                :event-names (when handler (make-hash-table :test 'eql))
                :event-symbols (when (and handler symbols)
                                 (make-hash-table :test 'eq))
                :event-run (when handler (make-text-run))))
         (n (%scan-limit bytes window))
         (i 0)
         (stack '())          ; #(record frames-pushed last-child …) per open element
         (depth 0)            ; STACK's length, held to *DOCUMENT-DEPTH-LIMIT* (internal record of 2026-12-15)
         (doc-last-child -1)
         ;; XML 1.0 §2.1: `document ::= prolog element Misc*`. Exactly
         ;; one document element, and only comments, PIs and whitespace
         ;; outside it.
         (root-seen nil)
         (scopes '())         ; (prefix-off prefix-len uri-off uri-len uri-decoded-p)
         ;; a box whose CAR %SCAN-SHARED-NS-PAIR fills, at the first
         ;; declaration, with the table from a declaration's octet hash to
         ;; the pairs this parse declares — so a document that declares
         ;; none pays one cons, and this function no branch (internal record of 2026-12-08)
         (ns-pairs (list nil))
         (xml-uri-off -1)
         ;; ── WHAT THE DOCTYPE DECLARES (XML 1.0 §2.8, §3.2, §3.3, §4) ──
         ;; A DTD-DECLARATIONS: general entities (NAME -> replacement
         ;; text as an OWNED octet vector), ATTLIST defaults and ID /
         ;; IDREF types as written, ELEMENT declarations, whether an
         ;; external subset is named, unparsed entities and external
         ;; entities' URIs. Written while the prolog's DTD is scanned and
         ;; FROZEN when the DOCTYPE ends (SCAN-DOCTYPE) — the body only
         ;; reads it, and a later write is refused (%DECLS-OPEN). A scan-
         ;; local, NOT a slot on the document: nothing downstream needs
         ;; it beyond %MARK-DTD-ID-ATTRIBUTES and %FINISH-DTD-EXTRAS.
         (decls (make-dtd-declarations))
         ;; (URI START END) for each record range an EXTERNAL parsed
         ;; entity expanded into — made while the BODY is scanned
         ;; (%NOTE-ENTITY-RANGE), so not a declaration.
         (entity-ranges '())
         ;; Cycle detection for WFC: No Recursion — the names whose
         ;; expansion is currently in progress.
         (entity-active '())
         ;; THE BILLION-LAUGHS DEFENCE, and it has to be this one.
         ;; A depth cap alone does not help: the classic attack is not
         ;; recursive, it is a chain of ten entities each referencing
         ;; the previous one ten times, so depth 10 yields 10^10 bytes
         ;; and every individual expansion looks innocent. Only a
         ;; budget on TOTAL bytes produced by expansion sees it. Scaled
         ;; off the input so ordinary documents never approach it.
         (entity-emitted 0)
         (entity-budget (%scan-entity-budget bytes window))
         ;; ── THE INPUT-SOURCE STACK ──────────────────────────────
         ;; An entity whose replacement text contains MARKUP cannot be
         ;; expanded into characters — §4.4.2 @replacement-is-included says the replacement is
         ;; processed as part of the document, so `<b>x</b>` contributes
         ;; an element, not seven characters spelling one. Scanning it
         ;; means suspending the current buffer and resuming it later.
         ;;
         ;; Each frame is (buffer i n stack-depth scopes-depth name).
         ;; The two depths enforce WFC "parsed entities must be
         ;; well-formed": whatever an entity opens, it must close before
         ;; its own text runs out.
         ;;
         ;; The buffers are the replacement vectors built at declaration
         ;; time — owned, immutable, never appended to. That is
         ;; deliberate: the tempting alternative, copying replacement
         ;; text into SD-DECODED and scanning there, races with
         ;; SD-DECODED's own growth, because VECTOR-PUSH-EXTEND may move
         ;; it while a scan is reading from it. Reading and recording
         ;; therefore use different buffers, always.
         (input-stack '())
         ;; entity name -> its buffer with the DTD's defaults after it
         ;; (%ENTITY-BUFFER-WITH-DEFAULTS); NIL until one is built
         (entity-buffers nil))
    (declare (type fixnum i n))
    ;; Only when there will BE columns. The reserve sizes them from
    ;; the source length (one record per ~16 bytes), so skipping it is
    ;; most of the point of INDEX-P: it is the 9x allocation itself.
    (when index-p (scaffold-columns-reserve doc n))
    (macrolet ((matches (pattern)
                 ;; The pattern is always a LITERAL, so its octets are
                 ;; a compile-time constant. Encoding it per call was
                 ;; measured at 24% of the whole scan on the benchmark document
                 ;; (2026-08-18) — STRING-TO-OCTETS runs at every `<`.
                 (check-type pattern string)
                 `(matches-octets ,(cl-xml-vocabularies/text:encode-string pattern))))
    (labels
        ((fail (message) (error 'scaffold-error :message message
                                                :position (%scan-error-position window input-stack i)
                                                :source source))
         (refill-window ()
           ;; Only at the top of the main loop, with no entity open: the one
           ;; point where I is a token boundary and nothing the scan holds is
           ;; an offset %WINDOW-REFILL cannot relocate (docs/backlog/
           ;; full-streaming.xhtml G1). NIL without a window, and at its end:
           ;; %WINDOW-REFILL then answers what the scan already has.
           (multiple-value-setq (bytes i n xml-uri-off)
             (%window-refill window bytes i n doc scopes stack xml-uri-off))
           (< i n))
         (in-entity-p () (not (null input-stack)))
         (value-span (off len decodedp)
           ;; An attribute value's span for a record: one ATTRIBUTE-VALUE
           ;; already decoded (DECODEDP) is in SD-DECODED as it stands;
           ;; any other goes through RECORD-SPAN.
           (if decodedp (values off len t) (record-span off len)))
         (record-span (off len)
           "(values OFF LEN DECODED-P) safe to store in a column.

            Outside an entity this is the identity — the whole
            zero-copy premise, untouched. Inside one the bytes are
            copied into SD-DECODED, because the entity's buffer is gone
            by the time anyone reads the column back and an offset into
            it would name whatever happened to sit at that position in
            the source. That is exactly how `<b>` inside an entity came
            back as `<!>` on the tree path."
           (if (or (zerop len) (not (in-entity-p)))
               (values off len nil)
               (let ((dstart (fill-pointer (sd-decoded doc))))
                 (loop for k of-type fixnum from off below (+ off len)
                       do (dec (aref bytes k)))
                 (values dstart len t))))
         (push-input (buf name limit)
           ;; LIMIT, not (LENGTH BUF): an entity's buffer may carry the
           ;; DTD's defaults after its replacement text
           ;; (%ENTITY-BUFFER-WITH-DEFAULTS), which are not content.
           (%refuse-deep-entity-nesting input-stack #'fail)
           (push (list bytes i n (length stack) (length scopes) name
                       (fill-pointer (sd-kinds doc)))
                 input-stack)
           (setf bytes buf i 0 n limit))
         (pop-input ()
           (destructuring-bind (b bi bn sdepth scdepth name records) (pop input-stack)
             (setf bytes b i bi n bn)
             ;; The records NAME's text made, for an external entity's
             ;; base URI (%NOTE-ENTITY-RANGE decides whether it is one).
             (setf entity-ranges (%note-entity-range (decls-external-uris decls) entity-ranges
                                                     name records (fill-pointer (sd-kinds doc))))
             ;; WFC: parsed entities must be well-formed (§4.3.2). An
             ;; element or a namespace scope opened inside the entity and
             ;; still open when its text runs out is exactly the
             ;; `<!ENTITY e "<b>">` case, which cxml reports as bad
             ;; nesting. Restoring the buffer BEFORE failing keeps the
             ;; error position pointing at the reference rather than at
             ;; an offset into a buffer the reader cannot see.
             (unless (and (= (length stack) sdepth) (= (length scopes) scdepth))
               (fail (format nil "entity \"~A\" is not well-balanced" name)))))
         (input-available-p ()
           ;; Exhausting an entity's buffer is not end of input, it is a
           ;; return to the suspended one. Popping HERE rather than at
           ;; each call site is what lets SCAN-TEXT run straight through
           ;; an entity boundary — which is what keeps `a&e;b` a SINGLE
           ;; text node when e is plain text, instead of the three
           ;; adjacent ones that would violate the data model.
           (loop (when (< i n) (return t))
                 (if input-stack (pop-input) (return nil))))
         (add-record (kind flags parent)
           ;; NO INDEX: one SCRATCH ROW, reused forever. Every caller
           ;; writes its columns through the index this returns, so
           ;; handing back 0 every time leaves all of that code
           ;; untouched and simply overwrites row 0 — which nothing
           ;; will read, because the only consumer is the event
           ;; handler and it is given values, not record ids. The
           ;; alternative was guarding a dozen column-write blocks,
           ;; which is more edits and more ways to be wrong.
           ;;
           ;; The row must EXIST before anything writes to it, hence
           ;; the lazy create on first call rather than a special case
           ;; at the document record.
           (unless index-p
             (when (zerop (fill-pointer (sd-kinds doc)))
               (vector-push-extend kind (sd-kinds doc))
               (vector-push-extend flags (sd-flagbits doc))
               (vector-push-extend parent (sd-parents doc))
               (vector-push-extend -1 (sd-next-siblings doc))
               (vector-push-extend 0 (sd-attr-counts doc))
               (vector-push-extend 0 (sd-prefix-offs doc))
               (vector-push-extend 0 (sd-prefix-lens doc))
               (vector-push-extend 0 (sd-local-offs doc))
               (vector-push-extend 0 (sd-local-lens doc))
               (vector-push-extend 0 (sd-uri-offs doc))
               (vector-push-extend 0 (sd-uri-lens doc))
               (vector-push-extend 0 (sd-content-offs doc))
               (vector-push-extend 0 (sd-content-lens doc)))
             (return-from add-record 0))
           ;; Unrolled: the two LIST forms this once looped over consed
           ;; eleven cells per record — 2.2M for a 3 MB document. Typed
           ;; (internal record of 2026-12-01 R1): the fourteen pushes write the columns' data
           ;; vectors, %SCAFFOLD-PUSH-RECORD.
           ;; FULL: all fourteen grow together, sized from the records
           ;; made per DOCUMENT byte read, rather than doubled one by one
           ;; (SCAFFOLD-COLUMNS-ROOM, internal record of 2026-12-07 R3).
           (scaffold-columns-room doc input-stack i n)
           (%scaffold-push-record doc kind flags parent))
         (add-child (kind flags)
           (let* ((parent (if stack (svref (first stack) 0) 0))
                  (record (add-record kind flags parent))
                  (previous (if stack (svref (first stack) 2) doc-last-child)))
             ;; the first child is not stored: it is the record after the
             ;; parent's attributes (SD-FIRST-CHILD, internal record of 2026-12-08)
             (unless (= previous -1)
               (setf (aref (sd-next-siblings doc) previous) record))
             (if stack
                 (setf (svref (first stack) 2) record)
                 (setf doc-last-child record))
             record))
         (matches-octets (p)
           (declare (type octets p))
           (and (<= (+ i (length p)) n)
                (loop for j of-type fixnum below (length p)
                      always (= (aref bytes (+ i j)) (aref p j)))))
         (skip-ws ()
           (loop while (and (< i n) (member (aref bytes i) '(32 10 9 13)))
                 do (incf i)))
         (qname ()
           ;; `?` ends a name — learned when `<?pi?>` ate its own
           ;; terminator in the Swift differential. Delimited and judged
           ;; in one walk (%SCAN-QNAME-END, internal record of 2026-12-01 R1).
           (let ((start i) (colon -1) (judge nil))
             (multiple-value-setq (i colon judge) (%scan-qname-end bytes i n))
             (when (= i start) (fail "empty name"))
             (%require-judged-xml-name judge bytes start i #'fail)
             (%require-qname-colons bytes start i colon #'fail)
             (if (= colon -1)
                 (values start 0 start (- i start))
                 (values start (- colon start) (1+ colon) (- i colon 1)))))
         (dec (b) (%decoded-push b (sd-decoded doc)))
         ;; APPEND-ENTITY reads the name from an arbitrary BUFFER, not
         ;; just the source. That generality is what lets an entity's
         ;; replacement text — which is an owned vector, not a slice of
         ;; the file — be expanded by the same code that expands a
         ;; reference in the document body. One expander, so the two
         ;; can never drift apart.
         (append-entity (start end &optional (buffer bytes) (attributep nil))
           (flet ((is (text)
                    (let ((p (cl-xml-vocabularies/text:encode-string text)))
                      (and (= (- end start) (length p))
                           (loop for j below (length p)
                                 always (= (aref buffer (+ start j)) (aref p j)))))))
             (cond
               ((is "amp") (dec 38)) ((is "lt") (dec 60)) ((is "gt") (dec 62))
               ((is "quot") (dec 34)) ((is "apos") (dec 39))
               ((= (aref buffer start) 35)     ; #\# — %CHAR-REF-OCTETS, the one door
                (loop for b across (%char-ref-octets buffer start end #'fail)
                      do (dec b)))
               (t (expand-general-entity start end buffer attributep)))))
         (entity-name-string (start end buffer) (%entity-name-string start end buffer))
         (expand-general-entity (start end buffer attributep)
           ;; The former `(t (fail "undefined entity"))`. A name
           ;; declared in the internal subset now expands; anything
           ;; else still fails, so a document relying on an entity from
           ;; an EXTERNAL subset is refused exactly as before rather
           ;; than silently losing text.
           ;; A name the document does not declare, under an external
           ;; subset this scanner did not read, may still have a
           ;; declaration it KNOWS: HTML's, when the DOCTYPE names one of
           ;; HTML Standard §14.2's public identifiers. One door decides
           ;; (PUBLIC-DTD-ENTITY-REPLACEMENT, undeclared-entities.lisp);
           ;; the refusal below is what it leaves.
           (let* ((name (entity-name-string start end buffer))
                  (replacement (or (let ((entities (decls-entities decls)))
                                     (and entities (gethash name entities)))
                                   (public-dtd-entity-replacement
                                    name (decls-public-id decls) *scan-standalone*))))
             (unless replacement
               ;; NAME THE ENTITY, and say where it was probably
               ;; declared. "undefined entity at byte 1505" is a true
               ;; statement that leaves the reader no better off — the
               ;; same unactionable shape as the nineteen identical
               ;; "no document element at byte 0" reports that
               ;; CHECK-REFUSAL-NAMES-FILE exists to prevent.
               ;;
               ;; The external-subset case is the common one and is
               ;; worth calling out by name: XHTML's &nbsp; and friends
               ;; live in a DTD this scanner does not fetch, so the
               ;; document is not standalone rather than malformed, and
               ;; the reader needs to know which of the two it is.
               ;;
               ;; Refusing is deliberate. XML 1.0 §4.4.3 lets a
               ;; non-validating processor skip an external entity's
               ;; replacement text, but only if it INFORMS the
               ;; application it did so; there is nowhere in a tree or
               ;; an event stream to put "there was text here I did not
               ;; read", and dropping it silently would be exactly the
               ;; misreading this scanner refuses elsewhere. cxml
               ;; refuses the same documents, by a different route — it
               ;; tries to fetch the DTD and fails. (§4.4.3 is about a
               ;; DECLARED external entity; an undeclared name under an
               ;; unread subset is §4.1's VC and §5.2 — and XDM admits no
               ;; unexpanded reference, so the choices are refuse or
               ;; supply, which the door above makes.)
               ;; Under validation, E13's case is a finding, not a
               ;; refusal (%UNEXPANDED-ENTITY-REPLACEMENT).
               (setf replacement (%unexpanded-entity-replacement name decls *scan-standalone* #'fail)))
             (%require-internal-in-attribute name attributep (decls-external-uris decls) #'fail)
             ;; WFC: No Recursion (§4.1 @no-recursion-direct). Direct or indirect — the
             ;; active list is the whole chain, not just the parent.
             (when (member name entity-active :test #'string=)
               (fail "recursive entity reference"))
             ;; PUSH/POP the shared binding, NOT a LET shadow. A LET
             ;; here binds a fresh variable visible only in this body,
             ;; while the nested EXPAND-REPLACEMENT -> APPEND-ENTITY ->
             ;; EXPAND-GENERAL-ENTITY chain closes over the OUTER one —
             ;; so the shadowed list would always look empty at the
             ;; point that reads it and the recursion check would never
             ;; fire at any depth. It compiled and it was wrong, which
             ;; is why the recursion tests below exist.
             (push name entity-active)
             (unwind-protect (expand-replacement replacement attributep)
               (pop entity-active))))
         (expand-replacement (replacement attributep)
           ;; Walk an entity's replacement text, expanding nested
           ;; references as they are met. Character references were
           ;; already resolved when the declaration was read (§4.5 @replacement-text-already-resolved,
           ;; "included in literal"); general references were left
           ;; verbatim there and are resolved HERE, which is what the
           ;; spec's bypass/include distinction asks for.
           (let ((m (length replacement)) (k 0))
             (loop while (< k m)
                   do (let ((b (aref replacement k)))
                        (cond
                          ((= b 38)             ; &
                           (let ((semi (find-semicolon replacement (1+ k) m)))
                             (unless semi
                               (fail "unterminated entity reference in replacement text"))
                             (append-entity (1+ k) semi replacement attributep)
                             (setf k semi)))
                          ;; WFC: No < in Attribute Value (§3.1 @no-lt-in-attribute-value). The
                          ;; direct `<` is rejected while scanning the
                          ;; literal; one arriving through an entity has
                          ;; to be caught here or it slips in unchecked.
                          ((and attributep (= b 60))
                           (fail "< in attribute value via entity"))
                          ;; MARKUP IN REPLACEMENT TEXT — refused, not
                          ;; misread. §4.4.2 @included-entity-wfc says an included entity's
                          ;; replacement text is processed AS PART OF
                          ;; THE DOCUMENT, so `<!ENTITY e "<b>x</b>">`
                          ;; contributes an ELEMENT, not the seven
                          ;; characters that spell one. Producing the
                          ;; characters is not a smaller version of the
                          ;; right answer, it is a different document —
                          ;; and worse, it makes an unbalanced
                          ;; replacement like "<b>" parse cleanly as
                          ;; text where cxml correctly reports bad
                          ;; nesting, so we would ACCEPT what is not
                          ;; well-formed.
                          ;;
                          ;; Doing it properly means the scanner can
                          ;; suspend the source buffer, scan a
                          ;; replacement buffer as content, and resume —
                          ;; an input-source stack, which is a real
                          ;; feature and not a branch in this loop. Until
                          ;; then this refuses.
                          ;;
                          ;; Refused at REFERENCE time rather than at
                          ;; declaration time on purpose: an entity that
                          ;; is declared and never used affects nothing,
                          ;; and cxml accepts those, so refusing the
                          ;; declaration would reject documents whose
                          ;; output we could produce exactly.
                          ((= b 60)
                           (fail "entity replacement text contains markup — not modelled"))
                          (t (charge-entity-byte) (dec (%attribute-replacement-byte b attributep))))
                        (incf k)))))
         (general-entity-at (k)
           "(values REPLACEMENT AFTER-SEMI NAME) when BYTES[K] begins a
            reference to a declared general entity, NIL otherwise.

            Predefined entities and character references deliberately
            return NIL: they are pure characters and the existing
            APPEND-DECODING path expands them inline, which is both
            cheaper and what keeps them from splitting a text run. An
            UNDEFINED name also returns NIL, so the refusal comes from
            APPEND-ENTITY with its message about which entity and why,
            rather than from here with less to say."
           (when (and (< k n) (= (aref bytes k) 38) (decls-entities decls))
             (let ((semi (find-semicolon bytes (1+ k) n)))
               (when (and semi (> semi (1+ k))
                          (/= (aref bytes (1+ k)) 35))   ; not &#...;
                 (let* ((name (entity-name-string (1+ k) semi bytes))
                        (repl (gethash name (decls-entities decls))))
                   (when repl (values repl (1+ semi) name)))))))
         (push-entity-input (repl name)
           ;; WFC: No Recursion (§4.1 @no-recursion-live-input), by inspecting the live input
           ;; stack rather than a parallel list — the stack IS the chain
           ;; of entities currently being expanded, so it cannot drift
           ;; out of step with reality the way a separate one did.
           (when (find name input-stack :key #'sixth :test #'equal)
             (fail (format nil "recursive entity reference: \"~A\"" name)))
           ;; The billion-laughs budget, charged on REPLACEMENT LENGTH at
           ;; each push. Depth alone still cannot see the attack — its
           ;; ten references per level are sequential, not nested, so it
           ;; runs at depth 8 and would produce 10^8 bytes through
           ;; perfectly shallow pushes.
           (incf entity-emitted (length repl))
           (when (> entity-emitted entity-budget)
             (fail "entity expansion exceeds budget"))
           (multiple-value-bind (buf cache)
               (%entity-buffer-with-defaults repl name (decls-attlist-defaults decls)
                                             (sd-source doc) entity-buffers)
             (setf entity-buffers cache)
             (push-input buf name (length repl))))
         (charge-entity-byte ()
           (when (> (incf entity-emitted) entity-budget)
             (fail "entity expansion exceeds budget")))
         (find-semicolon (buffer from limit) (%find-semicolon buffer from limit))
         (append-normalising (start end &optional (buffer bytes))
           ;; §2.11 @applies-to-comments-pis-cdata applies to comments, PIs and CDATA too — the rule
           ;; the Swift differential enforced on its first run.
           (let ((k start))
             (loop while (< k end)
                   do (if (%source-cr-p (aref buffer k) buffer (sd-source doc))
                          (progn (dec 10)
                                 (when (and (< (1+ k) end) (= (aref buffer (1+ k)) 10))
                                   (incf k)))
                          (dec (aref buffer k)))
                      (incf k))))
         (append-decoding (start end &optional (buffer bytes))
           (let ((k start))
             (loop while (< k end)
                   do (let ((b (aref buffer k)))
                        (cond
                          ((= b 38)          ; &
                           (let ((semi (find-semicolon buffer (1+ k) end)))
                             (unless semi (fail "unterminated entity reference"))
                             (append-entity (1+ k) semi buffer nil)
                             (setf k semi)))
                          ((%source-cr-p b buffer (sd-source doc))
                           (dec 10)
                           (when (and (< (1+ k) end) (= (aref buffer (1+ k)) 10))
                             (incf k)))
                          (t (dec b)))
                        (incf k)))))
         (all-ws-p (buffer start end)
           (loop for k from start below end
                 always (member (aref buffer k) '(32 10 9 13))))
         ;; SLICES-EQUAL is top-level now (2026-09-05) — the DTD-default
         ;; helpers beside this function share it.
         ;; LOOKUP-URI used to sit here — the namespace lookup as a VALUE,
         ;; split out of RESOLVE on 2026-08-19 for a consumer that keeps
         ;; no columns. That consumer is the event path, and it reads
         ;; %EVENT-URI (top-level) instead; the compiler reported this
         ;; copy unused, and the complexity ratchet is what sent it out
         ;; (2026-09-05, dtd-defaults).
         (resolve (record prefix-off prefix-len attributep)
           ;; DELIBERATELY NOT via LOOKUP-URI: see the perf note.
           (cond
             ((zerop prefix-len)
              (unless attributep
                (loop for (poff plen uoff ulen udec) in scopes
                      when (zerop plen)
                        do (setf (aref (sd-uri-offs doc) record) uoff
                                 (aref (sd-uri-lens doc) record) ulen)
                           (when udec
                             (setf (aref (sd-flagbits doc) record)
                                   (logior (aref (sd-flagbits doc) record) 2)))
                           (return))))
             ((%xml-prefix-p bytes prefix-off prefix-len)
              (when (= xml-uri-off -1)
                (setf xml-uri-off (fill-pointer (sd-decoded doc)))
                (loop for b across (cl-xml-vocabularies/text:encode-string
                                    "http://www.w3.org/XML/1998/namespace")
                      do (dec b)))
              (setf (aref (sd-uri-offs doc) record) xml-uri-off
                    (aref (sd-uri-lens doc) record) 36
                    (aref (sd-flagbits doc) record)
                    (logior (aref (sd-flagbits doc) record) 2)))
             (t
              (loop for (poff plen uoff ulen udec pdec) in scopes
                    when (slices-equal prefix-off prefix-len poff plen
                                       bytes (if pdec (sd-decoded doc) (sd-source doc)))
                      do (%require-prefix-still-bound ulen #'fail)
                         (setf (aref (sd-uri-offs doc) record) uoff
                               (aref (sd-uri-lens doc) record) ulen)
                         (when udec
                           (setf (aref (sd-flagbits doc) record)
                                 (logior (aref (sd-flagbits doc) record) 2)))
                         (return-from resolve))
              (fail "undeclared namespace prefix"))))
         (attribute-value ()
           ;; Returns (values off len decodedp), attribute-normalised
           ;; (§3.3.3 @attribute-value-normalisation): entities decoded, tab/CR/LF become spaces.
           (unless (and (< i n) (member (aref bytes i) '(34 39)))
             (fail "attribute value must be quoted"))
           (let ((quote (aref bytes i)))
             (incf i)
             (let ((start i) (clean t))
               (loop while (and (< i n) (/= (aref bytes i) quote))
                     do (let ((b (aref bytes i)))
                          (when (= b 60) (fail "< in attribute value"))
                          (when (< b #x27)
                            (setf clean (%attr-value-clean b clean #'fail))))
                        (incf i))
               (unless (< i n) (fail "unterminated attribute value"))
               (let ((end i))
                 (incf i)
                 (if clean
                     (values start (- end start) nil)
                     (let ((dstart (fill-pointer (sd-decoded doc)))
                           (k start))
                       (loop while (< k end)
                             do (let ((b (aref bytes k)))
                                  (cond
                                    ((= b 38)
                                     (let ((semi (find-semicolon bytes (1+ k) end)))
                                       (unless semi
                                         (fail "unterminated entity in attribute"))
                                       ;; T = attribute context, so an
                                       ;; entity smuggling in a `<` is
                                       ;; caught (§3.1 @wfc-caught-here WFC).
                                       (append-entity (1+ k) semi bytes t)
                                       (setf k semi)))
                                    ((member b '(9 10)) (dec 32))
                                    ((= b 13)
                                     (dec 32)
                                     ;; CR LF is ONE line end only in the
                                     ;; document's own text; in an entity's
                                     ;; (already normalised) a CR came from a
                                     ;; character reference, and §3.3.3 makes
                                     ;; each white space character a space —
                                     ;; `&#13;&#10;' is two (Q3R-0).
                                     (when (and (%source-cr-p b bytes (sd-source doc))
                                                (< (1+ k) end)
                                                (= (aref bytes (1+ k)) 10))
                                       (incf k)))
                                    (t (dec b)))
                                  (incf k)))
                       (values dstart (- (fill-pointer (sd-decoded doc)) dstart) t)))))))
         (clean-text (start end ignorable)
           ;; A run that is one clean slice of the source: its record,
           ;; unless it is white space that is not content.
           (unless (and (or strip ignorable)
                        (all-ws-p (sd-source doc) start end))
             (let ((record (add-child 3 0)))
               (setf (aref (sd-content-offs doc) record) start
                     (aref (sd-content-lens doc) record) (- end start)))
             (%emit-text handler doc start (- end start) nil)))
         (scan-text ()
           ;; A maximal run of character data and CDATA is ONE text
           ;; node: a single clean piece slices the SOURCE, anything
           ;; else is assembled once into the decode buffer. The run that
           ;; needs nothing (%CLEAN-TEXT-RUN-END) is that slice at once,
           ;; without the piece list (internal record of 2026-12-01 R4).
           (let ((stop (%clean-text-run-end bytes i n input-stack)))
             (if stop
                 (clean-text (shiftf i stop) stop
                             (%whitespace-ignorable-p (decls-element-decls decls) stack))
                 (scan-text-pieces))))
         (scan-text-pieces ()
           (let ((pieces '()) (clean t))
             ;; The loop runs on INPUT-AVAILABLE-P, not (< i n), so a
             ;; text run continues straight through the end of an
             ;; entity's buffer and back into the suspended one. That is
             ;; what keeps `a&e;b` a SINGLE text node when e is plain
             ;; text — three adjacent text nodes would violate the data
             ;; model, and the c14n differential would not have caught
             ;; it because adjacent text serialises identically.
             ;;
             ;; Each piece records the BUFFER it came from: with entity
             ;; pushes in play, an offset alone no longer identifies
             ;; anything.
             (loop while (or (< i n) (input-available-p))
                   do (cond
                        ((= (aref bytes i) 60)   ; <
                         (if (matches "<![CDATA[")
                             (progn
                               ;; THE owner of `CDATA only in content'
                               ;; (§2.7 [18] is reached through [43]
                               ;; content alone): a text run outside the
                               ;; element is the white space between
                               ;; Misc items, and it continued straight
                               ;; into a CDATA section after it
                               ;; (not-wf-sa-048/051/105) while the
                               ;; markup dispatch's own test saw only a
                               ;; CDATA at the start of a run.
                               (when (null stack)
                                 (fail "CDATA outside the document element"))
                               (%note-content-mark stack :cdata)
                               (setf clean nil)
                               (incf i 9)
                               (let ((start i) (buf (and input-stack bytes)))
                                 (loop while (and (< i n) (not (matches "]]>")))
                                       do (incf i))
                                 (unless (< i n) (fail "unterminated CDATA section"))
                                 (%require-clean-content bytes start i #'fail)
                                 (push (if buf (list start i :cdata buf)
                                           (list start i :cdata))
                                       pieces)
                                 (incf i 3)))
                             (return)))
                        (t
                         ;; NIL means "the source buffer", so the common
                         ;; case conses three cells per piece rather than
                         ;; four. Measured: the fourth cell alone was
                         ;; 2.7 MB on xmark4.
                         (let ((start i) (buf (and input-stack bytes)) (pushed nil))
                           (loop while (and (< i n) (/= (aref bytes i) 60))
                                 do (when (matches "]]>")
                                      (fail "]]> in character data"))
                                    ;; The `&` test is inline and the
                                    ;; lookup happens only behind it.
                                    ;; Calling GENERAL-ENTITY-AT for
                                    ;; every byte — even with its own
                                    ;; cheap guard — cost 21% of the
                                    ;; event scan on xmark4, because a
                                    ;; call per character of text is a
                                    ;; call per character of text.
                                    (let ((b (aref bytes i)))
                                      (cond
                                        ((= b 38)
                                         (multiple-value-bind (repl after name)
                                             (general-entity-at i)
                                           (cond
                                             (repl
                                              ;; A declared general
                                              ;; entity: suspend here and
                                              ;; scan its replacement as
                                              ;; content. The text before
                                              ;; it is a piece, the text
                                              ;; inside it the next, and
                                              ;; they merge below.
                                              (when (> i start)
                                                (push (if buf (list start i :raw buf)
                                                          (list start i :raw))
                                                      pieces))
                                                             (setf clean nil pushed t i after)
                                              (%note-content-mark stack :entity-reference)
                                              (push-entity-input repl name)
                                              (return))
                                             (t (%note-content-mark stack :reference)
                                                (setf clean nil) (incf i)))))
                                        (t (when (< b #x20)
                                             (setf clean
                                                   (%text-control-clean b clean #'fail)))
                                           ;; on to the next octet the
                                           ;; tests above need: the ones
                                           ;; between pass every one
                                           ;; (+TEXT-STOP-OCTETS+)
                                           (setf i (%find-in-octet-set
                                                    +text-stop-octets+ bytes (1+ i) n))))))
                           (unless pushed
                             (when (> i start)
                               (push (if buf (list start i :raw buf)
                                         (list start i :raw))
                                     pieces)))))))
             (setf pieces (nreverse pieces))
             (when pieces
               ;; Whitespace-only text that is not content: at the top
               ;; level, or in an element DTD-declared element-only.
               (let ((ignorable (%whitespace-ignorable-p (decls-element-decls decls) stack)))
                 ;; The zero-copy fast path slices SD-SOURCE, so it is
                 ;; only available when the single piece actually came
                 ;; from there. A lone piece out of an entity buffer
                 ;; looks identical here and would have been recorded as
                 ;; an offset into a buffer the document does not hold.
                 (if (and clean (null (cdr pieces))
                          (null (fourth (first pieces))))
                     (destructuring-bind (start end kind &optional buf) (first pieces)
                       (declare (ignore kind buf))
                       (clean-text start end ignorable))
                     (let ((dstart (fill-pointer (sd-decoded doc))))
                       (dolist (piece pieces)
                         (destructuring-bind (start end kind &optional buf) piece
                           (let ((buf (or buf (sd-source doc))))
                             (if (eq kind :cdata)
                                 (append-normalising start end buf)
                                 (append-decoding start end buf)))))
                       (let ((dend (fill-pointer (sd-decoded doc))))
                         (if (and (or strip ignorable)
                                  (all-ws-p (sd-decoded doc) dstart dend))
                             (setf (fill-pointer (sd-decoded doc)) dstart)
                             (progn
                               (let ((record (add-child 3 1)))
                                 (setf (aref (sd-content-offs doc) record) dstart
                                       (aref (sd-content-lens doc) record)
                                       (- dend dstart)))
                               (%emit-text handler doc dstart (- dend dstart) t))))))))))
         (scan-comment ()
           (incf i 4)
           (let ((start i) (clean t))
             (loop while (and (< i n) (not (matches "-->")))
                   do (let ((b (aref bytes i)))
                        (when (< b #x20)
                          (setf clean (%text-control-clean b clean #'fail))))
                      (incf i))
             (unless (< i n) (fail "unterminated comment"))
             (%require-comment-text bytes start i #'fail)
             (when (and clean (in-entity-p)) (setf clean nil))
             (let ((record (add-child 4 (if clean 0 1))))
               (if clean
                   (progn
                     (setf (aref (sd-content-offs doc) record) start
                           (aref (sd-content-lens doc) record) (- i start))
                     (%emit-comment handler doc start (- i start) nil))
                   (let ((dstart (fill-pointer (sd-decoded doc))))
                     (append-normalising start i)
                     (setf (aref (sd-content-offs doc) record) dstart
                           (aref (sd-content-lens doc) record)
                           (- (fill-pointer (sd-decoded doc)) dstart))
                     (%emit-comment handler doc dstart
                                    (- (fill-pointer (sd-decoded doc)) dstart)
                                    t))))
             (incf i 3)))
         (scan-pi ()
           ;; The XML declaration — position, grammar and encoding — is
           ;; %SCAN-XML-DECLARATION's (scaffold-wellformedness-2026-10).
           (when (%xml-declaration-at-p bytes i n)
             ;; ORIGIN: buffer index 0 in the document's coordinates
             (setf i (%scan-xml-declaration bytes i n input-stack #'fail
                                            (%scan-error-position window input-stack 0)))
             (return-from scan-pi))
           (incf i 2)
           (multiple-value-bind (poff plen loff llen) (qname)
             (declare (ignore plen))
             ;; POFF is where the name began, prefixed or not.
             (%require-pi-target bytes poff (+ loff llen) #'fail)
             (%require-pi-target-end bytes i n #'fail)
             (skip-ws)
             (let ((start i) (clean t))
               (loop while (and (< i n) (not (matches "?>")))
                     do (let ((b (aref bytes i)))
                          (when (< b #x20)
                            (setf clean (%text-control-clean b clean #'fail))))
                        (incf i))
               (unless (< i n) (fail "unterminated processing instruction"))
               ;; Inside an entity the `clean` slice points into a
               ;; buffer the document does not keep, so the content must
               ;; go through the decode buffer — and this has to be
               ;; decided BEFORE the record's flag byte is computed,
               ;; which is where it first went wrong: the flag said
               ;; source while the content had been written to
               ;; SD-DECODED, and the PI data came back as garbage.
               (when (and clean (in-entity-p)) (setf clean nil))
               (let ((record (add-child 5 (if clean 0 1))))
                 (multiple-value-bind (rloff rllen ldec) (record-span loff llen)
                   (setf (aref (sd-local-offs doc) record) rloff
                         (aref (sd-local-lens doc) record) rllen)
                   (when ldec
                     (setf (aref (sd-flagbits doc) record)
                           (logior (aref (sd-flagbits doc) record)
                                   +sd-flag-decoded-name+))))
                 (if clean
                     (progn
                       (setf (aref (sd-content-offs doc) record) start
                             (aref (sd-content-lens doc) record) (- i start))
                       (%emit-pi handler doc bytes loff llen start (- i start) nil))
                     (let ((dstart (fill-pointer (sd-decoded doc))))
                       (append-normalising start i)
                       (setf (aref (sd-content-offs doc) record) dstart
                             (aref (sd-content-lens doc) record)
                             (- (fill-pointer (sd-decoded doc)) dstart))
                       (%emit-pi handler doc bytes loff llen dstart
                                 (- (fill-pointer (sd-decoded doc)) dstart)
                                 t))))
               (incf i 2))))
         ;; ── The DTD internal subset ──────────────────────────
         ;;
         ;; This used to skip the whole DOCTYPE by bracket depth and
         ;; then STRING-SEARCH the result for "<!ENTITY", refusing if
         ;; it appeared. That was the right refusal for as long as
         ;; entities were unsupported, but it cannot be the basis for
         ;; supporting them: a search cannot tell a general entity from
         ;; a parameter entity, cannot find the replacement text, and
         ;; would see "<!ENTITY" inside a comment or a quoted literal.
         ;; So the subset is now parsed rather than sniffed.
         ;;
         ;; WHAT IS SUPPORTED is exactly internal general entities with
         ;; literal replacement text (§4.2 @entitydecl-gedecl EntityDecl -> GEDecl with an
         ;; EntityValue). Parameter entities and external entities are
         ;; REFUSED, each with its own message, because both need
         ;; machinery this does not have — an external subset resolver
         ;; and a security posture for fetching it. Refusing them by
         ;; name is the same discipline SCAN-ATTLIST-DECL below follows
         ;; for an external subset's defaults: not modelling a thing is
         ;; fine, silently not modelling it is misreading.
         (unwritten-attlist-defaults (poff plen loff llen raw declarations)
           ;; %ATTLIST-UNWRITTEN's answer carries SOURCE offsets, and
           ;; BYTES is the source only outside an entity; inside one it
           ;; is the replacement text with the source's defaults copied
           ;; after it at N (%ENTITY-BUFFER-WITH-DEFAULTS), so the spans
           ;; move by N and every reader of BYTES below sees the default.
           (let ((defaults (%attlist-unwritten (decls-attlist-defaults decls) bytes doc
                                               poff plen loff llen raw declarations)))
             (if (in-entity-p) (%attlist-shifted defaults n) defaults)))
         (default-attribute-value (quote-pos)
           ;; ATTRIBUTE-VALUE over the literal at QUOTE-POS: a default
           ;; is normalised (§3.3.3 @normalised-then-expanded) and its references expanded exactly
           ;; as a written value's are, at the point of USE. That an
           ;; entity it names was declared BEFORE the ATTLIST (§4.1 WFC:
           ;; Entity Declared) is asked once, at the declaration
           ;; (%REQUIRE-DEFAULT-REFERENCES).
           ;; The literal may lie past N, in an entity buffer's copy of
           ;; the defaults: read it to the buffer's end.
           (let ((saved i) (saved-n n))
             (setf i quote-pos n (length bytes))
             (multiple-value-prog1 (attribute-value)
               (setf i saved n saved-n))))
         (scan-open-tag ()
           (incf i)
           (multiple-value-bind (poff plen loff llen) (qname)
             ;; Attributes RAW first — an xmlns on this very tag is in
             ;; scope for the tag's own name.
             (let ((raw '()) (frames 0) (declarations '()) (self-closing nil))
               (loop
                 (skip-ws)
                 (unless (< i n) (fail "unterminated start tag"))
                 (let ((b (aref bytes i)))
                   (cond
                     ((= b 62) (incf i) (return))
                     ((= b 47)
                      (unless (matches "/>") (fail "stray / in start tag"))
                      (incf i 2) (setf self-closing t) (return))
                     (t
                      (multiple-value-bind (apoff aplen aloff allen) (qname)
                        (skip-ws)
                        (unless (and (< i n) (= (aref bytes i) 61))
                          (fail "attribute without ="))
                        (incf i)
                        (skip-ws)
                        (multiple-value-bind (voff vlen vdec)
                            (multiple-value-bind (v0 l0 d0) (attribute-value)
                              (%attribute-tokenized-value (decls-attlist-defaults decls) doc bytes
                                                          poff plen loff llen apoff aplen aloff allen v0 l0 d0))
                          (%require-attribute-separator bytes i n #'fail)
                          (let* ((xmlns-prefix-p
                                   (and (= aplen 5)
                                        (loop for (c k) in '((120 0) (109 1) (108 2)
                                                             (110 3) (115 4))
                                              always (= (aref bytes (+ apoff k)) c))))
                                 (bare-xmlns-p
                                   (and (zerop aplen) (= allen 5)
                                        (loop for (c k) in '((120 0) (109 1) (108 2)
                                                             (110 3) (115 4))
                                              always (= (aref bytes (+ aloff k)) c)))))
                            (if (or xmlns-prefix-p bare-xmlns-p)
                                (let ((declared-off (if xmlns-prefix-p aloff 0))
                                      (declared-len (if xmlns-prefix-p allen 0)))
                                  (%require-namespace-binding doc bytes aloff allen xmlns-prefix-p
                                                              voff vlen vdec #'fail)
                                  ;; A namespace declared INSIDE an
                                  ;; entity stays in scope while nested
                                  ;; entities are scanned, so its spans
                                  ;; outlive the buffer they came from —
                                  ;; `<!ENTITY a "<x xmlns='u'>&b;</x>">`
                                  ;; has x's scope live while b is being
                                  ;; scanned. Copying into SD-DECODED at
                                  ;; push time is what makes the entry
                                  ;; mean the same thing later.
                                  (multiple-value-bind (doff dlen ddec)
                                      (record-span declared-off declared-len)
                                    (multiple-value-bind (uoff ulen udec)
                                        (value-span voff vlen vdec)
                                      (push (list doff dlen uoff ulen udec ddec)
                                            scopes)
                                      (incf frames)
                                      (push (%scan-shared-ns-pair
                                             ns-pairs doc doff dlen ddec uoff ulen udec)
                                            declarations))))
                                (push (%xml-id-normalized doc bytes apoff aplen aloff allen
                                                          voff vlen vdec)
                                      raw)))))))))
               (when (decls-attlist-defaults decls)
                 ;; XML 1.0 §3.3.2 @internal-subset-defaults: the defaults the internal subset
                 ;; declared for this element type and the tag left
                 ;; unwritten, supplied by the SAME two routes a written
                 ;; attribute takes — an xmlns one becomes a namespace
                 ;; frame and declaration, any other joins RAW — so
                 ;; resolution, the tree, and the event stream all see
                 ;; them as though written.
                 (dolist (d (unwritten-attlist-defaults poff plen loff llen raw declarations))
                   (destructuring-bind (apoff aplen aloff allen quote-pos) d
                     (multiple-value-bind (voff vlen vdec)
                         (multiple-value-bind (v0 l0 d0) (default-attribute-value quote-pos)
                           (%attribute-tokenized-value (decls-attlist-defaults decls) doc bytes
                                                       poff plen loff llen apoff aplen aloff allen v0 l0 d0))
                       (let ((xmlns (%xmlns-attribute-kind bytes apoff aplen aloff allen)))
                         (if xmlns
                             ;; Spans through RECORD-SPAN as a written
                             ;; declaration's are: inside an entity they
                             ;; are in its buffer, not the source.
                             (multiple-value-bind (doff dlen ddec)
                                 (record-span (if (eq xmlns :prefixed) aloff 0)
                                              (if (eq xmlns :prefixed) allen 0))
                               (multiple-value-bind (uoff ulen udec) (value-span voff vlen vdec)
                                 (push (list doff dlen uoff ulen udec ddec) scopes)
                                 (incf frames)
                                 (push (%scan-shared-ns-pair
                                        ns-pairs doc doff dlen ddec uoff ulen udec)
                                       declarations)))
                             (push (%xml-id-normalized doc bytes apoff aplen aloff allen
                                                       voff vlen vdec)
                                   raw)))))))
               (setf raw (nreverse raw))
               (%require-unique-attributes doc bytes raw declarations scopes #'fail)
               (refuse-past-document-depth (1+ depth))
               (let ((record (add-child 1 0))
                     (element-symbol nil))
                 ;; The entity test is hoisted so the ordinary path is
                 ;; the four column writes it always was — RECORD-SPAN is
                 ;; identity outside an entity, but calling it twice per
                 ;; element to learn that is not free.
                 (if (null input-stack)
                     (setf (aref (sd-prefix-offs doc) record) poff
                           (aref (sd-prefix-lens doc) record) plen
                           (aref (sd-local-offs doc) record) loff
                           (aref (sd-local-lens doc) record) llen)
                     (multiple-value-bind (rpoff rplen pdec) (record-span poff plen)
                       (multiple-value-bind (rloff rllen ldec) (record-span loff llen)
                         (setf (aref (sd-prefix-offs doc) record) rpoff
                               (aref (sd-prefix-lens doc) record) rplen
                               (aref (sd-local-offs doc) record) rloff
                               (aref (sd-local-lens doc) record) rllen)
                         ;; Both spans are copied together or neither is,
                         ;; so one bit covers the pair.
                         (when (or pdec ldec)
                           (setf (aref (sd-flagbits doc) record)
                                 (logior (aref (sd-flagbits doc) record)
                                         +sd-flag-decoded-name+))))))
                 (resolve record poff plen nil)
                 ;; BEFORE the NREVERSE below, which destroys
                 ;; DECLARATIONS as a list: after it, the variable
                 ;; points at what is now the LAST cell, so an emitter
                 ;; reading it afterwards sees one entry instead of
                 ;; all of them. Found by the corpus differential —
                 ;; documents declaring several namespaces on one
                 ;; element lost all but the last (match1033 dropped
                 ;; xmlns:xlink), which the twelve hand-written cases
                 ;; could not show because none declared two.
                 (setf element-symbol
                       (%emit-start handler doc bytes scopes
                                    poff plen loff llen declarations raw))
                 (when declarations
                   (setf (gethash record (sd-ns-declarations doc))
                         (nreverse declarations)))
                 (setf (aref (sd-attr-counts doc) record) (length raw))
                 (dolist (attribute raw)
                   (destructuring-bind (apoff aplen aloff allen voff vlen vdec) attribute
                     ;; A `clean` attribute value is a slice of the
                     ;; CURRENT buffer, which inside an entity is not the
                     ;; source — so it needs copying exactly like a name.
                     ;; An already-decoded value is in SD-DECODED and is
                     ;; fine as it stands.
                     (if (null input-stack)
                         (let ((a (add-record 2 (if vdec 1 0) record)))
                           (setf (aref (sd-prefix-offs doc) a) apoff
                                 (aref (sd-prefix-lens doc) a) aplen
                                 (aref (sd-local-offs doc) a) aloff
                                 (aref (sd-local-lens doc) a) allen
                                 (aref (sd-content-offs doc) a) voff
                                 (aref (sd-content-lens doc) a) vlen)
                           (resolve a apoff aplen t))
                         (multiple-value-bind (rvoff rvlen vdec2)
                             (value-span voff vlen vdec)
                           (let ((a (add-record 2 (if vdec2 1 0) record)))
                             (multiple-value-bind (rapoff raplen pdec)
                                 (record-span apoff aplen)
                               (multiple-value-bind (raloff rallen ldec)
                                   (record-span aloff allen)
                                 (setf (aref (sd-prefix-offs doc) a) rapoff
                                       (aref (sd-prefix-lens doc) a) raplen
                                       (aref (sd-local-offs doc) a) raloff
                                       (aref (sd-local-lens doc) a) rallen
                                       (aref (sd-content-offs doc) a) rvoff
                                       (aref (sd-content-lens doc) a) rvlen)
                                 (when (or pdec ldec)
                                   (setf (aref (sd-flagbits doc) a)
                                         (logior (aref (sd-flagbits doc) a)
                                                 +sd-flag-decoded-name+)))))
                             (resolve a apoff aplen t))))))
                 (if self-closing
                     (progn
                       (%emit-end handler doc bytes scopes poff plen loff llen
                                  element-symbol)
                       (dotimes (k frames) (pop scopes)))
                     ;; The frame carries the open element's OWN NAME
                     ;; SPANS, not just its record id. See SCAN-CLOSE-TAG
                     ;; for why. Appended AFTER the original three fields
                     ;; because ADD-RECORD reads this frame positionally
                     ;; (element 0 = record, element 2 = last-child) and
                     ;; those positions must not move.
                     ;; …and the element's SYMBOL, so the close tag
                     ;; does not intern the same name a second time.
                     ;; A SIMPLE VECTOR, not a list of nine (internal record of 2026-12-01
                     ;; R2): one allocation an element, its fields read
                     ;; by index — 4.4% of a parse of xmark4.
                     (progn
                       (incf depth)
                       (push (vector record frames -1 poff plen loff llen bytes
                                     element-symbol)
                             stack)))))))
         (scan-close-tag ()
           (incf i 2)
           ;; the name CONFIRMED against the open element's where it can
           ;; be (%CONFIRMED-CLOSE-END: its spans, then), scanned and
           ;; checked by QNAME where not (internal record of 2026-11-30 R1)
           (multiple-value-bind (poff plen loff llen confirmed)
               (let ((end (%confirmed-close-end stack bytes i n)))
                 (if end
                     (let ((frame (first stack)))
                       (setf i end)
                       (values (svref frame 3) (svref frame 4) (svref frame 5) (svref frame 6) t))
                     (qname)))
             (skip-ws)
             (unless (and (< i n) (= (aref bytes i) 62))
               (fail "malformed close tag"))
             (incf i)
             (unless stack (fail "close tag with nothing open"))
             (%require-close-within-entity input-stack stack #'fail)
             ;; The name spans come from the STACK FRAME, not from the
             ;; index this scan is building. That read-back —
             ;; `(aref (sd-prefix-offs doc) record)` and its three
             ;; siblings — was the ONLY place the scanner consulted its
             ;; own output, and removing it is what lets the scanner
             ;; stop being a tree-builder: a consumer that keeps no
             ;; index (an event handler, a streaming stack machine) has
             ;; no sd-prefix-offs to read, and would have had no way to
             ;; check that `</foo>` closes a `<foo>`.
             ;;
             ;; The cost is bounded by NESTING DEPTH rather than
             ;; document size — four fixnums per open element — which is
             ;; the property that makes it affordable to a streaming
             ;; reader. (David, 2026-08-19, on why symbol interning
             ;; matters here: a windowed reader that discards consumed
             ;; bytes cannot keep OFFSETS either, and must carry the
             ;; interned name identity in the frame instead. This commit
             ;; moves the check onto the frame; carrying a symbol rather
             ;; than a span is the next step, and needs interning to
             ;; move from FINISH-SCAFFOLD into the scan.)
             (let* ((frame (first stack))
                    (frames (svref frame 1))
                    (open-poff (svref frame 3)) (open-plen (svref frame 4))
                    (open-loff (svref frame 5)) (open-llen (svref frame 6))
                    (open-buffer (svref frame 7)) (open-symbol (svref frame 8)))
               ;; OPEN-BUFFER is normally EQ to BYTES: an entity's
               ;; replacement text must be well-balanced, so whatever
               ;; opens inside it closes inside it. Comparing against it
               ;; explicitly costs nothing and means a document that
               ;; breaks that rule gets `close tag does not match` from
               ;; a real comparison rather than from two spans read out
               ;; of whichever buffer happened to be current.
               (unless (%close-tag-matches-p confirmed poff plen loff llen
                                             open-poff open-plen open-loff open-llen
                                             bytes open-buffer)
                 (fail "close tag does not match open element"))
               ;; BEFORE the frames are popped — the element's own
               ;; namespace bindings must still be in force to resolve
               ;; its URI, and its prefix may have been declared on
               ;; the element itself.
               (%emit-end handler doc open-buffer scopes
                          open-poff open-plen open-loff open-llen open-symbol)
               (dotimes (k frames) (pop scopes))
               (decf depth)
               (pop stack)))))
      (when handler (xml-start-document handler))
      ;; The main loop. A UTF-8 BOM is skipped; UTF-16 is refused
      ;; honestly rather than scanned into garbage.
      (when (and (>= n 2)
                 (or (and (= (aref bytes 0) #xFF) (= (aref bytes 1) #xFE))
                     (and (= (aref bytes 0) #xFE) (= (aref bytes 1) #xFF))))
        (fail "UTF-16 input is not supported by the scaffold"))
      (when (and (>= n 3) (= (aref bytes 0) #xEF)
                 (= (aref bytes 1) #xBB) (= (aref bytes 2) #xBF))
        (setf i 3))
      ;; Bit 2 of the DOCUMENT record's flag byte: this scan dropped
      ;; whitespace-only text, so the source octets say things the
      ;; records do not. The blit path (NODE-SOURCE-CONTENT-RANGE)
      ;; refuses such a document — bytes present, node absent, and a
      ;; copy made from the bytes would reintroduce text the tree does
      ;; not have. Bits 0 and 1 mean content-decoded / uri-decoded,
      ;; neither of which a document record can have, so the byte was
      ;; free. Nobody passes STRIP today; the bit is what makes that a
      ;; CHECK rather than a convention.
      (add-record 0 (if strip +sd-flag-stripped+ 0) -1)
      ;; The prolog/epilog guards below are `document ::= prolog element
      ;; Misc*`. They were absent, and the corpus hid it: egpe.xml — the
      ;; one file with two `<xs:schema>` roots — was refused, but for
      ;; the WRONG reason. Its second root's `xs:` prefix had gone out
      ;; of scope, so the scanner reported an undeclared prefix and
      ;; never noticed the second document element at all. With no
      ;; prefix involved, `<a/><b/>` and `<a/>trailing` both parsed
      ;; clean while cxml refused them, against a file header that says
      ;; well-formedness is checked.
      ;; (< i n) inline first: INPUT-AVAILABLE-P is only interesting at
      ;; a buffer boundary, and calling it per markup construct cost
      ;; measurably on a document with a hundred thousand elements.
      (loop while (or (< i n) (input-available-p) (refill-window))
            do (if (= (aref bytes i) 60)
                   ;; told by the octet after the `<' (%MARKUP-AT, internal record of 2026-12-01 R2)
                   (case (%markup-at bytes i n)
                     (:comment (scan-comment))
                     (:cdata (scan-text))
                     (:doctype
                      ;; XML 1.0 §2.8: a prolog holds ONE doctypedecl.
                      ;; A second would merge into the first's declarations.
                      (when (decls-frozen decls)
                        (fail "more than one document type declaration"))
                      (%require-in-prolog root-seen #'fail)
                      (setf i (scan-doctype-declaration bytes i n source decls)))
                     (:pi (scan-pi))
                     (:end (scan-close-tag))
                     (t (when (null stack)
                              (when root-seen
                                (fail "more than one document element"))
                              (setf root-seen t))
                            (scan-open-tag)))
                   (progn
                     ;; Only whitespace may sit outside the document
                     ;; element; anything else is character data where
                     ;; the grammar allows none.
                     (%require-white-space-outside bytes i n stack #'fail)
                     (scan-text))))
      (when stack (fail "unexpected end of input: unclosed element"))
      ;; The third clause of `document ::= prolog element Misc*`, and
      ;; the one the prolog/epilog guards above left open: they refuse
      ;; a SECOND document element and refuse character data outside
      ;; the first, but nothing refused ZERO. A rootless input — a
      ;; zero-byte file, or a prolog with nothing after it — scanned
      ;; clean and handed back a document whose DOCUMENT-ELEMENT is
      ;; NIL. The NIL then travelled: the failure surfaced far from
      ;; here as NO-APPLICABLE-METHOD on CHILD-NODES of (NIL), with
      ;; nothing left pointing at the file that caused it. Found
      ;; 2026-08-18 on the 19 zero-byte files the W3C XQueryX
      ;; converter shipped. cxml refuses both inputs, so the
      ;; scaffold-vs-cxml differential could never have caught this:
      ;; cxml refuses first and the scaffold is never asked.
      (unless root-seen (fail "no document element"))
      (when handler (xml-end-document handler))
      ;; FINISH-SCAFFOLD interns names across the columns and links the
      ;; element chain — both meaningless without columns, and the
      ;; document node it would be built for does not exist either.
      ;; …and whether the source holds what a 1.0 copy may not blit
      ;; (%NOTE-SOURCE-REFERENCES; internal record of 2026-11-14)
      (when index-p
        (finish-scaffold doc)
        (%note-source-references doc window)
        (%mark-dtd-id-attributes doc (decls-attlist-id-types decls))
        (%offer-dtd-id-declarations (decls-attlist-id-types decls))
        (%finish-dtd-extras doc decls entity-ranges)
        (return-from scaffold-scan (scaffold-node doc 0)))
      nil))))

(defun scaffold-emit-events (input handler &key symbols)
  "Parse INPUT and drive HANDLER with the XML event protocol
   (navigator.lisp) — the scanner as a PRODUCER.

   The third producer of that protocol, and the first that does not
   walk a tree: PIECE-EMIT-EVENTS and STP-EMIT-EVENTS both traverse an
   already-built document, whereas this one reports what the scan sees
   as it sees it. That is what makes it the event source a streaming
   executor needs — the consumer decides what, if anything, to retain.

   The scaffold is still built as a side effect (see SCAFFOLD-SCAN's
   HANDLER note), so this does not yet SAVE anything; what it
   establishes is that a correct event stream can be produced from the
   scan itself. Its correctness is checked the way this codebase
   checks producers generally — canonicalise the event stream and the
   tree from the SAME scan and require byte equality (the c14n
   differential), which compares implementations rather than
   representations."
  (scaffold-parse input :handler handler :index-p nil :symbols symbols))

;;; ------------------------------------------------------------------
;;; Name interning

;;; Both leaves take SIMPLE octet vectors and say so. The first cut of
;;; this took an untyped buffer — so it could serve the source array and
;;; the adjustable decode array from one body — and cost 61ms on a 157ms
;;; parse, against a 2ms prediction from a benchmark whose loop HAD the
;;; simple-array declaration. A 30x miss, entirely from generic AREF in
;;; the hash loop. The caller now unwraps the decode buffer's backing
;;; store once (SB-KERNEL:WITH-ARRAY-DATA, no copy) so both are simple.

(declaim (inline %name-hash %name-bytes=))

(defun %name-hash (buffer off len)
  "FNV-1a over the RAW BYTES. No decode — identity is byte identity,
   which is what lets a name be recognised without ever building a
   string for it."
  (declare (type octets buffer) (type fixnum off len)
           (optimize (speed 3) (safety 1)))
  (let ((h 2166136261))
    (declare (type (unsigned-byte 32) h))
    (dotimes (k len h)
      (setf h (ldb (byte 32 0)
                   (* (logxor h (aref buffer (+ off k))) 16777619))))))

(defun %name-bytes= (buf-a off-a buf-b off-b len)
  (declare (type octets buf-a buf-b)
           (type fixnum off-a off-b len)
           (optimize (speed 3) (safety 1)))
  (loop for k of-type fixnum below len
        always (= (aref buf-a (+ off-a k)) (aref buf-b (+ off-b k)))))

;; *NO-NAMESPACE-PACKAGE* and SCAFFOLD-NAMESPACE-PACKAGE used to live here.
;; Moved to navigator.lisp (names-as-symbols-2026-08 rung 2 review): the
;; protocol's default NAME method references both, and navigator.lisp
;; loads before this file — a cold compile warned on the forward
;; variable reference, which the warm-image FASLs had hidden.

(defstruct (name-entries (:conc-name ne-) (:constructor %make-name-entries (src dec dec-start)))
  "SCAFFOLD-INTERN-NAMES' table of DISTINCT name slices: entry ID's buffer
   flag, logical offset, length and FNV hash, an open-addressed index of
   the hashes, a direct-mapped CACHE in front of that index, and, per
   local-name id, the last (uri id → symbol id) pair it was seen with.
   Every vector is SIMPLE and typed, grown by doubling in
   %NAME-ENTRIES-ADD, so each read open-codes (2026-10-10: the adjustable
   vectors they replace were read through the generic AREF)."
  (src nil :type octets)
  (dec nil :type octets)
  (dec-start 0 :type fixnum)
  (count 0 :type fixnum)
  (decs (make-array 64 :element-type '(signed-byte 32)) :type i32simple)
  (offs (make-array 64 :element-type '(signed-byte 32)) :type i32simple)
  (lens (make-array 64 :element-type '(signed-byte 32)) :type i32simple)
  (hashes (make-array 64 :element-type '(unsigned-byte 32))
   :type (simple-array (unsigned-byte 32) (*)))
  (pair-uids (make-array 64 :element-type '(signed-byte 32) :initial-element -1) :type i32simple)
  (pair-sids (make-array 64 :element-type '(signed-byte 32) :initial-element 0) :type i32simple)
  ;; 1,024 index slots to start (4,096 before 2026-10-10), doubled at 70%:
  ;; a document has tens to a few thousand distinct names, and QT3 parses
  ;; thousands of tiny ones, each paying the initial size
  (mask 1023 :type fixnum)
  (slots (make-array 1024 :element-type '(signed-byte 32) :initial-element -1) :type i32simple)
  (cache (make-array 512 :element-type '(signed-byte 32) :initial-element 0) :type i32simple))

(defun %name-entries-add (ne decodedp off len h)
  "Append a distinct slice to NE as the next id and return it, doubling
   every entry vector when full and the hash index when 70% full. The
   caller puts the id in the index slot it found empty."
  (declare (type name-entries ne) (type fixnum decodedp off len)
           (type (unsigned-byte 32) h))
  (let ((id (ne-count ne)))
    (when (= id (length (ne-offs ne)))
      (flet ((grown (v fill)
               (let ((w (make-array (* 2 (length v)) :element-type (array-element-type v)
                                                     :initial-element fill)))
                 (replace w v))))
        (setf (ne-decs ne) (grown (ne-decs ne) 0) (ne-offs ne) (grown (ne-offs ne) 0)
              (ne-lens ne) (grown (ne-lens ne) 0) (ne-hashes ne) (grown (ne-hashes ne) 0)
              (ne-pair-uids ne) (grown (ne-pair-uids ne) -1)
              (ne-pair-sids ne) (grown (ne-pair-sids ne) 0))))
    (setf (aref (ne-decs ne) id) decodedp (aref (ne-offs ne) id) off
          (aref (ne-lens ne) id) len (aref (ne-hashes ne) id) h
          (ne-count ne) (1+ id))
    id))

(defun %name-entries-reindex (ne)
  "Double NE's hash index and re-insert every entry but the empty name's."
  (declare (type name-entries ne))
  (let* ((cap (* 2 (length (ne-slots ne))))
         (mask (1- cap))
         (slots (make-array cap :element-type '(signed-byte 32) :initial-element -1))
         (hashes (ne-hashes ne)))
    (loop for id from 1 below (ne-count ne)
          do (loop for probe = (logand (aref hashes id) mask) then (logand (1+ probe) mask)
                   when (minusp (aref slots probe))
                     do (setf (aref slots probe) id) (return)))
    (setf (ne-slots ne) slots (ne-mask ne) mask)))

(declaim (inline %name-entry-same-p %intern-name-slice))

(defun %name-entry-same-p (ne id buffer poff len)
  "Is entry ID of NE the LEN octets of BUFFER at physical offset POFF?"
  (declare (type name-entries ne) (type fixnum id poff len) (type octets buffer))
  (and (= (aref (ne-lens ne) id) len)
       (let ((decoded (= 1 (aref (ne-decs ne) id)))
             (off (aref (ne-offs ne) id)))
         (%name-bytes= (if decoded (ne-dec ne) (ne-src ne))
                       (if decoded (+ off (ne-dec-start ne)) off)
                       buffer poff len))))

(defun %intern-name-slice (ne decodedp off len)
  "The id of the name slice at logical offset OFF, LEN octets, in the
   decode buffer (DECODEDP 1) or the source (0): 0 for the empty name, an
   existing entry's id when its octets are these, else a new entry's.

   A NAME ALREADY SEEN is answered by the direct-mapped CACHE: one slot,
   keyed by the length and three of the octets, checked by comparing the
   octets — no hash, no probe. A document repeats a few dozen names
   hundreds of thousands of times (2026-10-10: 131 distinct slices over
   178,282 name occurrences in a docx, 87 over 139,728 in the XSLT 3.0
   Rec), so nearly every occurrence is a cache hit. A miss, or a slot
   another name holds, takes the FNV hash and the open-addressed index as
   before and leaves its id in the slot. Identity is by octets either way."
  (declare (type name-entries ne) (type fixnum decodedp off len))
  (if (zerop len)
      0
      (let* ((decoded (= 1 decodedp))
             (buffer (if decoded (ne-dec ne) (ne-src ne)))
             (poff (if decoded (+ off (ne-dec-start ne)) off))
             (key (logand (logxor (* len 37) (aref buffer poff)
                                  (ash (aref buffer (+ poff len -1)) 3)
                                  (ash (aref buffer (+ poff (ash len -1))) 6))
                          511))
             (hit (aref (ne-cache ne) key)))
        (declare (type octets buffer) (type fixnum poff))
        (if (and (/= hit 0) (%name-entry-same-p ne hit buffer poff len))
            hit
            (let* ((h (%name-hash buffer poff len))
                   (id (loop with slots = (ne-slots ne)
                             with mask = (ne-mask ne)
                             for probe = (logand h mask) then (logand (1+ probe) mask)
                             for found = (aref slots probe)
                             when (minusp found)
                               return (let ((new (%name-entries-add ne decodedp off len h)))
                                        (setf (aref slots probe) new)
                                        (when (> (* 10 (ne-count ne)) (* 7 (length slots)))
                                          (%name-entries-reindex ne))
                                        new)
                             when (and (= (aref (ne-hashes ne) found) h)
                                       (%name-entry-same-p ne found buffer poff len))
                               return found)))
              ;; HOST:SETF-VALUE: the caller stores this value again (internal record of 2026-12-12)
              (host:setf-value (aref (ne-cache ne) key) id))))))

(declaim (inline %name-pair-symbol-id))

(defun %name-pair-symbol-id (ne lid uid pair-ids sym-local sym-uri)
  "The symbol id of the (local id LID, uri id UID) pair, a new one when the
   pair is new. The last UID each LID was seen with, and its symbol id, are
   kept on NE: a local name nearly always occurs in one namespace, so the
   EQL table behind them is asked only on a change (2026-10-10: one
   GETHASH per named record was a sixth of the pass)."
  (declare (type name-entries ne) (type fixnum lid uid))
  (if (= (aref (ne-pair-uids ne) lid) uid)
      (aref (ne-pair-sids ne) lid)
      (let* ((key (+ (* lid 1048576) uid))
             (sid (or (gethash key pair-ids)
                      (let ((new (fill-pointer sym-local)))
                        (vector-push-extend lid sym-local)
                        (vector-push-extend uid sym-uri)
                        (setf (gethash key pair-ids) new)))))
        ;; HOST:SETF-VALUE, not SETF: the value is stored again by the
        ;; caller, which ARM CCL miscompiles (internal record of 2026-12-12)
        (host:setf-value (aref (ne-pair-uids ne) lid) uid
                         (aref (ne-pair-sids ne) lid) sid))))

(defvar *document-new-namespace-limit* nil
  "The most namespace names one parse may meet that the image has not met
   before — each one gets a home (a package) registered for it, and no later
   request reclaims it: NIL by default, no limit; the transform-untrusted
   profile binds 1,000. Past it the parse is refused before any home or name
   is made, IMPLEMENTATION-LIMIT-EXCEEDED, err:XPDY0130
   (spec:xpath-31#id-kinds-of-errors: `limitations may exist on the maximum
   numbers or sizes of various objects'; internal record of 2026-12-17). Counted where a tree's
   names are interned (SCAFFOLD-INTERN-NAMES).")

(defvar *document-new-name-limit* nil
  "The most names — a local name in its namespace — one parse may meet that
   the image has not met before, each interned in its home for good: NIL by
   default, no limit; the transform-untrusted profile binds 10,000. Past it
   the parse is refused as *DOCUMENT-NEW-NAMESPACE-LIMIT* refuses (internal record of 2026-12-17).")

(defun %refuse-past-new-name-limits (strings sym-local sym-uri count)
  "Refuse the parse, IMPLEMENTATION-LIMIT-EXCEEDED (err:XPDY0130), when its
   COUNT distinct names (ids 1 below COUNT: local STRINGS by SYM-LOCAL, URI
   strings by SYM-URI) would add more namespace homes than
   *DOCUMENT-NEW-NAMESPACE-LIMIT* or more names than *DOCUMENT-NEW-NAME-LIMIT*
   to the image — read before any is made (internal record of 2026-12-17). With neither limit
   set, one test of each."
  (let ((home-limit *document-new-namespace-limit*)
        (name-limit *document-new-name-limit*))
    (when (or home-limit name-limit)
      (let ((no-namespace (scaffold-namespace-package ""))
            (new-homes (make-hash-table :test 'equal))
            (new-names 0))
        (loop for sid from 1 below count
              for local = (svref strings (aref sym-local sid))
              for uri = (svref strings (aref sym-uri sid))
              for home = (if (zerop (length uri))
                             no-namespace
                             (cl-xml-xmlns:find-namespace-package uri))
              do (unless home (setf (gethash uri new-homes) t))
                 (unless (and home (find-symbol local home)) (incf new-names)))
        (when (and home-limit (> (hash-table-count new-homes) home-limit))
          (error 'implementation-limit-exceeded
                 :limit "document-namespaces"
                 :detail (format nil "the document names ~:d namespaces new to this image; a parsed document may add at most ~:d (DOM:*DOCUMENT-NEW-NAMESPACE-LIMIT*)"
                                 (hash-table-count new-homes) home-limit)))
        (when (and name-limit (> new-names name-limit))
          (error 'implementation-limit-exceeded
                 :limit "document-names"
                 :detail (format nil "the document uses ~:d names new to this image; a parsed document may add at most ~:d (DOM:*DOCUMENT-NEW-NAME-LIMIT*)"
                                 new-names name-limit)))))))

(defun scaffold-intern-names (doc count)
  "Map every record's local / URI / prefix byte slice to a small id,
   then decode each DISTINCT name exactly once.

   A SECOND PASS over the columns rather than fused into the scanner.
   Fusing would have to touch every site that records a name — the URI
   alone is set at three points inside RESOLVE — and the scan already
   has the bytes in cache, so it is a follow-on, not a precondition.

   COST, measured 2026-08-17 on a 6.85MB markup-dense document (295,450
   records; 159,931 name occurrences collapsing to 1,516 distinct
   locals and 165 distinct URIs). The naive alternative — decode every
   occurrence, intern the string — costs 20ms, of which 16 is UTF-8
   decode; hashing raw bytes recognises a repeat WITHOUT building
   anything, which is what removes 99% of that decode.

   The first cut of this pass nevertheless cost 61ms on a 157ms parse,
   against a 2ms prediction. The prediction came from a benchmark whose
   loop carried the OCTETS declaration; the implementation's hash leaf
   took an untyped buffer, so it could serve both the simple source
   array and the adjustable decode array from one body, and every AREF
   in the hash loop became a generic array access. Unwrapping the
   decode buffer's backing store ONCE here lets both leaves declare
   OCTETS and open-code. The lesson is cheap to state and was not:
   benchmark the types you will actually ship.

   PER OCCURRENCE, 2026-10-10 (afl-pf PF3): the pass was still 23–26% of
   a parse — 12.3 ms of the XSLT 3.0 Rec's 52, 13.6 of a docx's 53 — at
   77–93 ns a name occurrence for 87–131 distinct names. A name already
   seen is now answered by %INTERN-NAME-SLICE's direct-mapped cache (no
   hash, no probe), the (local, uri) pair by the last pair its local name
   was seen with (%NAME-PAIR-SYMBOL-ID: no GETHASH), and every column
   and entry read open-codes (WITH-I32-COLUMN-DATA, NAME-ENTRIES): 8.5,
   11.2 and, on a QT3 catalogue, 2.4 → 1.7 ms, with every id, string and
   symbol identical.

   Id 0 is the empty name; a record with no name in a given role
   indexes it and reads back \"\", which is what the slice accessors
   returned before. Identity is by BYTES ACROSS BOTH BUFFERS, so a URI
   carried literally in the source and the same URI built in the decode
   buffer (xml:, or any declaration bearing an entity) collapse to one
   id and therefore one string. An entry stores the LOGICAL offset so
   SD-STRING decodes from SD-DECODED unchanged; DEC-START is added only
   for hashing and comparison. The technique, its prior art and its
   measurement: spec:doc-source-tree#octet-names (implements) “A name test compares without making strings”."
  (host:with-array-data ((dec (sd-decoded doc)) (dec-start) (dec-end))
    (declare (ignore dec-end) (type octets dec) (type fixnum dec-start))
    (let* ((ne (%make-name-entries (sd-source doc) dec dec-start))
           ;; the flag column's data vector, as the i32 columns' below:
           ;; read through the adjustable column, two reads a record took
           ;; the generic array path, 3.2% of a parse (internal record of 2026-12-01 R3)
           (flags (the octets (host:with-array-data ((v (sd-flagbits doc)) (start) (end))
                                (declare (ignore end))
                                (assert (zerop start))
                                v)))
           (local-ids  (make-array count :element-type '(signed-byte 32)))
           (uri-ids    (make-array count :element-type '(signed-byte 32)))
           (prefix-ids (make-array count :element-type '(signed-byte 32)))
           ;; (local-id, uri-id) -> symbol-id. Distinct PAIRS are far
           ;; fewer than distinct slices (2,040 vs 1,516 on the W3C
           ;; catalogue; 515 locals over 30 URIs on the benchmark document), so this
           ;; table stays tiny and the key packs into a fixnum.
           (symbol-ids (make-array count :element-type '(signed-byte 32)))
           (pair-ids (make-hash-table :test 'eql))
           (sym-local (make-array 64 :element-type '(signed-byte 32)
                                     :adjustable t :fill-pointer 0))
           (sym-uri   (make-array 64 :element-type '(signed-byte 32)
                                     :adjustable t :fill-pointer 0)))
      ;; Entry 0 in both tables — the empty name, and the absent name.
      (%name-entries-add ne 0 0 0 0)
      (vector-push-extend 0 sym-local) (vector-push-extend 0 sym-uri)
      (with-i32-column-data ((loffs (sd-local-offs doc))  (llens (sd-local-lens doc))
                             (uoffs (sd-uri-offs doc))    (ulens (sd-uri-lens doc))
                             (poffs (sd-prefix-offs doc)) (plens (sd-prefix-lens doc)))
        ;; URI memo by SLICE, not by bytes. RESOLVE writes the
        ;; declaration's own (off, len) into every record it binds,
        ;; so consecutive records under one declaration carry the
        ;; identical slice — and a URI is ~60 bytes, the one name
        ;; role where hashing plus comparing per occurrence is
        ;; real money. Measured 2026-08-18: this pass was 33 ms of
        ;; a 101 ms parse of the benchmark document before the memo.
        (let ((memo-dec -1) (memo-off -1) (memo-len -1) (memo-id 0))
          (declare (type fixnum memo-dec memo-off memo-len memo-id))
          (dotimes (i count)
            (let* ((ndec (if (logbitp 3 (aref flags i)) 1 0))
                   (lid (%intern-name-slice ne ndec (aref loffs i) (aref llens i)))
                   (udec (if (logbitp 1 (aref flags i)) 1 0))
                   (uoff (aref uoffs i))
                   (ulen (aref ulens i))
                   ;; Zero-length (no namespace: every text record and
                   ;; unprefixed attribute) bypasses the memo, or the
                   ;; interleaving with elements would thrash it.
                   (uid (cond ((zerop ulen) 0)
                              ((and (= uoff memo-off) (= ulen memo-len) (= udec memo-dec))
                               memo-id)
                              (t (setf memo-dec udec memo-off uoff memo-len ulen
                                       memo-id (%intern-name-slice ne udec uoff ulen))))))
              (setf (aref local-ids i) lid
                    (aref uri-ids i) uid
                    (aref prefix-ids i)
                    (%intern-name-slice ne ndec (aref poffs i) (aref plens i))
                    (aref symbol-ids i)
                    ;; No local name means no name at all — symbol-id 0.
                    (if (zerop lid)
                        0
                        (%name-pair-symbol-id ne lid uid pair-ids sym-local sym-uri)))))))
      (let* ((n (ne-count ne))
             (strings (make-array n)))
        (setf (svref strings 0) "")
        (loop for id from 1 below n
              do (setf (svref strings id)
                       (sd-string doc (aref (ne-offs ne) id) (aref (ne-lens ne) id)
                                  (= 1 (aref (ne-decs ne) id)))))
        ;; One INTERN per distinct (URI, local) pair — 515 for a 3MB
        ;; WordprocessingML document, 2,040 for the whole W3C catalogue.
        (let* ((sn (fill-pointer sym-local))
               (symbols (make-array sn)))
          ;; what this parse would leave in the image, held to the host's
          ;; cells before anything is made (internal record of 2026-12-17)
          (%refuse-past-new-name-limits strings sym-local sym-uri sn)
          (setf (svref symbols 0) nil)
          (loop for sid from 1 below sn
                do (setf (svref symbols sid)
                         (intern (svref strings (aref sym-local sid))
                                 (scaffold-namespace-package
                                  (svref strings (aref sym-uri sid))))))
          (setf (sd-local-ids doc) local-ids
                (sd-uri-ids doc) uri-ids
                (sd-prefix-ids doc) prefix-ids
                (sd-name-strings doc) strings
                (sd-symbol-ids doc) symbol-ids
                (sd-name-symbols doc) symbols))))))

(defun scaffold-element-chain-columns (doc count)
  "The element-only sibling chain of DOC's COUNT records, as two fresh
   columns: (values NEXT-ELEMENT-SIBLINGS FIRST-ELEMENT-CHILDREN). It
   writes no slot of DOC — SCAFFOLD-LINK-ELEMENT-CHAIN publishes them — so
   an error or a non-local exit inside it leaves DOC as it found it
   (internal record of 2026-11-29).

   ONE REVERSE PASS, O(1) per record, because a sibling always has a
   HIGHER index than the node pointing at it — document order
   guarantees it. So when record i is reached, its next sibling has
   already been resolved, and the answer is a single hop rather than a
   search: if the next sibling is an element it IS the answer,
   otherwise the answer is that sibling's already-computed element
   successor. Same argument for the first element child.

   This is why the chain is cheap enough to be worth precomputing
   rather than filtering per query.

   TYPED (internal record of 2026-11-29 R3, decision of 2026-11-29): the three columns it reads are
   the scanner's adjustable ones, so an AREF on them was the generic
   array path — 142 to 149 instructions a record over XT-Speedo's xmark
   documents (internal record of 2026-11-29 S1), the whole of the small queries' first-run
   surplus (internal record of 2026-11-29 F2). It reads their simple data vectors: about 50
   a record (internal record of 2026-11-29 S1: 15.7 M over scan-tags' 312,006 records)."
  (let ((enext (make-array count :element-type 'record-index))
        (efirst (make-array count :element-type 'record-index)))
    (declare (type record-index-simple enext efirst))
    (host:with-array-data ((kinds (sd-kinds doc)) (kinds-start) (kinds-end))
      (declare (ignore kinds-end) (type (simple-array (unsigned-byte 8) (*)) kinds))
      (assert (zerop kinds-start))
      (with-i32-column-data ((next (sd-next-siblings doc) record-index-simple)
                             (counts (sd-attr-counts doc) record-index-simple)
                             (parents (sd-parents doc) record-index-simple))
        (loop for i of-type fixnum from (1- count) downto 0
              do (let ((s (rd-next-sibling next i)))
                   (setf (aref enext i)
                         (cond ((= s -1) -1)
                               ((= +kind-element+ (aref kinds s)) s)
                               (t (aref enext s))))
                   (let ((c (rd-first-child counts parents count i)))
                     (setf (aref efirst i)
                           (cond ((= c -1) -1)
                                 ((= +kind-element+ (aref kinds c)) c)
                                 (t (aref enext c)))))))))
    (values enext efirst)))

(defun scaffold-link-element-chain (doc count)
  "Build the element-only sibling chain of DOC's COUNT records
   (SCAFFOLD-ELEMENT-CHAIN-COLUMNS) and publish it: FIRST-ELEMENT-CHILDREN,
   a write barrier, then NEXT-ELEMENT-SIBLINGS.

   THE ORDER IS THE THREAD SAFETY (internal record of 2026-11-29, decision of 2026-11-29). The door,
   ENSURE-ELEMENT-CHAIN, tests NEXT-ELEMENT-SIBLINGS, and every reader
   past it reads FIRST-ELEMENT-CHILDREN too; stored the other way round
   (internal record of 2026-11-29's, NEXT first), a second thread could pass the door between
   the two stores and read a NIL column. Two threads that both find the
   door shut each build and publish columns EQUAL element for element, so
   whichever lands last, every reading agrees: no lock, and no thread ever
   waits on another's build. An error inside the build publishes nothing
   (the compute writes no slot), so the next walk builds it again."
  (multiple-value-bind (enext efirst) (scaffold-element-chain-columns doc count)
    (setf (sd-first-element-children doc) efirst)
    (host:barrier (:write))
    (setf (sd-next-element-siblings doc) enext)))

(defun finish-scaffold (doc)
  "Size the lazy caches and intern the names — all of it needs the record
   count, which only exists once the scan has finished.

   THE ELEMENT CHAIN IS NOT LINKED HERE, at any size (internal record of 2026-11-29, decision
   1119). internal record of 2026-11-29 R3 linked it here for a document of 16,384 records or
   more, and a parse nobody walks paid for it: perf-ratchet's scan-tags
   (312,006 records) 1.4% of its instructions, past its ceiling at i368.
   ENSURE-ELEMENT-CHAIN builds it on the first walk that asks, in one
   typed pass (about 50 instructions a record), so only a workload that
   walks it pays."
  ;; FIRST, before anything here allocates: the columns' slack is garbage
  ;; for the next collection rather than beside the id columns made below
  ;; (SCAFFOLD-COLUMNS-TRIM, internal record of 2026-12-07 R1).
  (scaffold-columns-trim doc)
  (let ((count (fill-pointer (sd-kinds doc))))
    (setf (sd-wrappers doc) (scaffold-wrapper-cache count)
          (sd-content-strings doc) (scaffold-content-cache count))
    (scaffold-intern-names doc count)
    (scaffold-resolve-scopes doc)))

(defun ensure-element-chain (doc)
  "Build the element chain on FIRST USE, and only then.

   Measured 2026-08-17: building it eagerly costs +5ms on a 165ms parse
   and +2.4MB per document — exactly two i32 columns, arithmetic
   confirmed — while buying no measurable match speedup, because
   filtering was never the bottleneck. Every document would have paid
   for a road most never walk.

   So it follows the TYPE-IDS precedent three slots up: absent until
   someone needs it, and the cost lands on the consumer that asked.

   AT EVERY SIZE (internal record of 2026-11-29, decision of 2026-11-29): internal record of 2026-11-29 R3 linked it at
   parse from 16,384 records, and scan-tags, which never walks it, paid
   1.4%; the threshold is gone with it. A thread past this door sees both
   columns: the build publishes FIRST-ELEMENT-CHILDREN before
   NEXT-ELEMENT-SIBLINGS, the column tested here, behind a write barrier,
   and the read barrier here orders this thread's later reads after the
   test (SCAFFOLD-LINK-ELEMENT-CHAIN says why no lock)."
  (let ((next (sd-next-element-siblings doc)))
    (cond (next (host:barrier (:read))
                next)
          (t (scaffold-link-element-chain doc (fill-pointer (sd-kinds doc)))
             (sd-next-element-siblings doc)))))

(declaim (inline %name-test-slot))

(defun %name-test-slot (local)
  "The entry of SLICE-NAME-TEST-SYMBOL's sixty-four LOCAL's answer is kept
   in: its length and its first and last characters mixed, three reads and
   no walk of the name."
  (declare (simple-string local))
  (let ((n (length local)))
    (if (zerop n)
        0
        (logand (+ (* 31 n) (char-code (schar local 0)) (* 7 (char-code (schar local (1- n)))))
                63))))

;;; ------------------------------------------------------------------
;;; Fast paths — the evaluator learning the layout (ported from the
;;; Swift versions, which took count(//w:p) from 17.6ms to 0.6)

(defun slice-name-test-symbol (uri local)
  "The symbol a name test with this expanded name must compare EQ
   against.

   The SAME door the scanner interns through, and that is the entire
   point: a name test is authored in a STYLESHEET and the node comes
   from a DOCUMENT, so the two sides can only meet as one object if
   identity is global. A per-document table could never have served
   this, which is why the id-primary first cut had to be corrected.

   CONFIRMED BY IDENTITY (internal record of 2026-11-30 R7). A step asks once per
   evaluation, a kind test or a rule once per node, nearly always with
   the very strings it asked with before (the expression's own, the
   bindings' URI): the last eight answers are kept with the two strings
   they were asked by, and a repeat is answered by EQ on both and the
   symbol's name, with no package lookup and no INTERN — 2% to 6% of the
   XMark transforms (names are symbols, dca6246b6: the per-step INTERN is
   what that design added at a name test). The answer is the same
   symbol, homed in the package registered for URI. Only simple strings
   are kept (a reusable buffer is not one), and a compile in progress
   (EQNAME::HOME-READS-NOTED-P) always takes the door, which notes the
   home it reads (NOTE-HOME-READ).

   DIRECT-MAPPED (internal record of 2026-12-01 R3): an answer is kept in the one entry of
   sixty-four its local name's length and end characters choose
   (%NAME-TEST-SLOT), replacing the entry there. The eight entries were
   filled in turn, so more than eight names asked in turn per item — the
   steps of XMark q16's path under each closed_auction with the rest of
   its query — evicted every answer before its next ask, and each ask
   INTERNed: 24.8% of xmark-q16-4's transform (0.793x A/B). An entry is
   a fresh list replaced whole, so a reader on another thread sees an old
   entry or a new one, either of them an answer.

   An entry answers by the name's CHARACTERS and the URI's, not by their
   string objects: one slot holds one name, and XMark q20's expressions
   each ask `income' with a string of their own — matched by EQ they
   evicted each other, 1,030 INTERNs in a run where the eight entries had
   made 22."
  (if (or (cl-xml-vocabularies/eqname::home-reads-noted-p)
          (not (simple-string-p local))
          (not (or (null uri) (simple-string-p uri))))
      (intern local (scaffold-namespace-package (or uri "")))
      (let* ((uri (or uri ""))
             (cache (load-time-value (make-array 64 :initial-element nil)))
             (slot (%name-test-slot local))
             (e (svref cache slot)))
        (if (and e
                 (or (eq (car e) uri) (string= (the simple-string (car e)) uri))
                 (string= local (symbol-name (cddr e))))
            (cddr e)
            (let ((symbol (intern local (scaffold-namespace-package uri))))
              (setf (svref cache slot) (list* uri local symbol))
              symbol)))))

(declaim (inline slice-name-matches-p))
(defun slice-name-matches-p (doc index symbol)
  "Does record INDEX carry exactly this name? ONE POINTER COMPARE.

   This was two byte loops — local, then URI. On OOXML the URI loop ran
   to the last of some sixty characters almost every time, because
   nearly every candidate in a document shares one namespace; the
   comment on the evaluator's matcher records that raw string
   comparison was 43% of the real workload's profile before the byte
   version and its pattern-side twin landed. Interning collapses both
   loops into EQ, and the name test resolves to its symbol ONCE per
   step rather than being re-encoded to octets per call."
  (declare (type scaffold-document doc) (fixnum index))
  (eq symbol (svref (sd-name-symbols doc) (aref (sd-symbol-ids doc) index))))

(defmacro %collecting-in-order ((collect) &body body)
  "Build a list front-to-back with a tail pointer.

   PUSH-then-NREVERSE walks the result a second time, and these walkers
   were 31.7% of a transform profile with LIST-NREVERSE visible
   underneath them. Same allocation, one pass."
  (let ((head (gensym "HEAD")) (tail (gensym "TAIL")) (cell (gensym "CELL")))
    `(let ((,head nil) (,tail nil))
       (flet ((,collect (item)
                (let ((,cell (list item)))
                  (if ,tail (setf (cdr ,tail) ,cell) (setf ,head ,cell))
                  (setf ,tail ,cell))))
         (declare (dynamic-extent #',collect))
         ,@body)
       ,head)))

(defun slice-matching-children (node symbol)
  "Element children of NODE with exactly this name, in document order —
   wrappers created only for matches.

   THE HOT ONE: 31.7% of the benchmark document's transform profile. Three costs
   came off it, none of them the name test:

     * it walks the ELEMENT CHAIN, so there is no per-child kind test —
       the records that would fail it were never on this road;
     * that chain and SYMBOL-IDS are SIMPLE arrays built at exact size,
       and saying so open-codes their AREF instead of going through
       VECTOR-HAIRY-DATA-VECTOR-REF;
     * the result is built front-to-back rather than pushed and
       reversed.

   What remains is one array read, one pointer compare and a wrapper
   per match — and the wrapper is the handle-representation question,
   not this function's."
  (let ((doc (sn-document node)))
    (ensure-element-chain doc)
    (let ((next (the record-index-simple (sd-next-element-siblings doc)))
          (ids (the i32simple (sd-symbol-ids doc)))
          (symbols (the simple-vector (sd-name-symbols doc))))
      (%collecting-in-order (collect)
        (loop for c of-type fixnum
                = (aref (the record-index-simple (sd-first-element-children doc))
                        (sn-index node))
                  then (aref next c)
              while (/= c -1)
              do (when (eq symbol (svref symbols (aref ids c)))
                   (collect (scaffold-node doc c))))))))

(defun scaffold-count-same-name-siblings (doc)
  "Fill SAME-NAME-POSITIONS / SAME-NAME-COUNTS in one pass over the
   element chain of every element (and the document). Siblings sharing
   a name are counted with a small hash per parent — a parent has few
   distinct child names even when it has thousands of children."
  (ensure-element-chain doc)
  (let* ((count (fill-pointer (sd-kinds doc)))
         (kinds (sd-kinds doc))
         (first (the record-index-simple (sd-first-element-children doc)))
         (next (the record-index-simple (sd-next-element-siblings doc)))
         (ids (the i32simple (sd-symbol-ids doc)))
         (positions (make-array count :element-type 'record-index
                                      :initial-element 1))
         (counts (make-array count :element-type 'record-index
                                   :initial-element 1))
         (tally (make-hash-table :test 'eql)))
    (dotimes (parent count)
      (let ((k (aref kinds parent)))
        (when (or (= k +kind-element+) (= k +kind-document+))
          (let ((c (aref first parent)))
            (when (/= c -1)
              (clrhash tally)
              (loop for e of-type fixnum = c then (aref next e)
                    while (/= e -1)
                    do (setf (aref positions e)
                             (incf (gethash (aref ids e) tally 0))))
              (loop for e of-type fixnum = c then (aref next e)
                    while (/= e -1)
                    do (setf (aref counts e) (gethash (aref ids e) tally))))))))
    (setf (sd-same-name-positions doc) positions
          (sd-same-name-counts doc) counts)))


(defun slice-same-name-position (node)
  "(values position size) of element NODE among its same-name siblings
   — the XSLT 3.0 §5.5.3 focus for a name-test step's predicate. Built on first
   use; see SAME-NAME-POSITIONS."
  (let ((doc (sn-document node)))
    (unless (sd-same-name-positions doc)
      (scaffold-count-same-name-siblings doc))
    (let ((i (sn-index node)))
      (values (aref (the record-index-simple (sd-same-name-positions doc)) i)
              (aref (the record-index-simple (sd-same-name-counts doc)) i)))))

(defun slice-nth-matching-child (node symbol k)
  "The K-th (1-based) element child of NODE with exactly this name, as
   a one-element list, or NIL — the same walk as SLICE-MATCHING-CHILDREN
   with the collection left out. `../w:p[4646]` inside a pattern
   predicate asked SLICE-MATCHING-CHILDREN for all 4,648 paragraphs of
   a document body and kept one, once per candidate node: 65% of the outline
   transform's profile (2026-08-18). K ≤ 0 selects nothing."
  (declare (type fixnum k))
  (when (plusp k)
    (let ((doc (sn-document node)))
      (ensure-element-chain doc)
      (let ((next (the record-index-simple (sd-next-element-siblings doc)))
            (ids (the i32simple (sd-symbol-ids doc)))
            (symbols (the simple-vector (sd-name-symbols doc)))
            (seen 0))
        (declare (type fixnum seen))
        (loop for c of-type fixnum
                = (aref (the record-index-simple (sd-first-element-children doc))
                        (sn-index node))
                  then (aref next c)
              while (/= c -1)
              do (when (and (eq symbol (svref symbols (aref ids c)))
                            (= (incf seen) k))
                   (return (list (scaffold-node doc c)))))))))

(defun slice-matching-attributes (node symbol)
  "Attributes of NODE with exactly this name — contiguous records, a
   miss costs a pointer compare and nothing else.

   No kind test here either, for a different reason: attributes ARE the
   range, sitting at i+1..i+attr-count.

   …and, on a miss, the schema-DEFAULTED attribute of that name, which
   ATTRIBUTES' :AROUND appends from *DEFAULT-ATTRIBUTE-MATERIALIZER* (XSD
   1.1 Part 1 cvc-au: an absent attribute whose use has a {value
   constraint} is present in the PSVI [attributes]). This walker is the
   attribute axis's name-test door on a scaffold origin, and it must
   answer what ATTRIBUTES answers: until 2026-10-09 `@attr' missed a
   defaulted attribute that `@*' found (QT3 cbcl-default-attribute-1,
   cbcl-fixed-attribute-1). Asked only on a miss, so a written attribute
   still costs the pointer compare alone."
  (let* ((doc (sn-document node))
         (i (sn-index node))
         (count (sd-attr-count doc i))
         (ids (the i32simple (sd-symbol-ids doc)))
         (symbols (the simple-vector (sd-name-symbols doc)))
         (written (%collecting-in-order (collect)
                    (loop for a of-type fixnum from (1+ i) to (+ i count)
                          do (when (eq symbol (svref symbols (aref ids a)))
                               (collect (scaffold-node doc a)))))))
    (if (or written (null *default-attribute-materializer*))
        written
        ;; a DEFAULT-ATTRIBUTE-NODE stores its NAME (internal record of 2026-11-19): EQ on it,
        ;; the one name matcher's comparison (internal record of 2026-11-19), not a symbol
        ;; re-derived from its strings
        (remove-if-not (lambda (a) (eq symbol (name a)))
                       (funcall *default-attribute-materializer* node nil)))))

(defvar *sd-local-id-memo*
  (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "Scaffold document -> (EQUAL table: local name -> id or :none). The
   walkers by local name ask for the same few names on every origin —
   `open_auction/initial` is 4,800 origins per person in xmark-q11 —
   and the search over the name table was 20% of that profile once the
   walkers existed. Weak on the document.")





(defun slice-following-siblings (node symbol &optional k)
  "Element siblings AFTER NODE named SYMBOL (a resolved (uri, local)
   symbol) — in document order, down the element chain. (A bare LOCAL
   name was the other option until 2026-09-28: names are symbols.) Before this the
   sibling axes over a scaffold went through the parent's full
   CHILD-NODES list: 24% of XT-Speedo xsltmark-trend (2026-08-18)."
  (let* ((doc (sn-document node)))
    (when symbol
      (ensure-element-chain doc)
      (let ((next (the record-index-simple (sd-next-element-siblings doc)))
            (ids (the i32simple (sd-symbol-ids doc)))
            (symbols (the simple-vector (sd-name-symbols doc))))
        (if k
            ;; The K-th match only — `following-sibling::row[4]`.
            (let ((seen 0))
              (declare (type fixnum seen))
              (loop for c of-type fixnum = (aref next (sn-index node)) then (aref next c)
                    while (/= c -1)
                    do (when (and (eq symbol (svref symbols (aref ids c)))
                                  (= (incf seen) k))
                         (return (list (scaffold-node doc c))))))
            (%collecting-in-order (collect)
              (loop for c of-type fixnum = (aref next (sn-index node)) then (aref next c)
                    while (/= c -1)
                    do (when (eq symbol (svref symbols (aref ids c)))
                         (collect (scaffold-node doc c))))))))))

(declaim (inline %previous-sibling-record))

(defun %previous-sibling-record (parents kinds i)
  "The climb over the PARENTS and KINDS columns' data vectors: record I's
   previous sibling, or -1. SD-PREVIOUS-SIBLING says why it holds. Declared
   INLINE (above): a walk of many siblings binds the vectors once and climbs
   from each. PARENTS is a RECORD-INDEX-SIMPLE: its width is the record
   index's (internal record of 2026-12-08), not the i32 columns' (internal record of 2026-12-08)."
  (declare (type record-index-simple parents) (type octets kinds) (type fixnum i))
  (let ((p (rd-parent parents i)))
    (if (or (< p 0) (= (aref kinds i) +kind-attribute+))
        -1
        (loop for j of-type fixnum = (1- i) then (rd-parent parents j)
              do (cond ((= j p) (return -1))
                       ((= (rd-parent parents j) p)
                        (return (if (= (aref kinds j) +kind-attribute+) -1 j))))))))

(defun sd-previous-sibling (doc i)
  "THE CLIMB: record I's previous sibling in DOC, or -1 — with no column and
   no forward walk (internal record of 2026-12-08, decision of 2026-12-08; internal record of 2026-12-08 measured it: 1.5
   steps on average, about 6 ns, agreeing with a previous-sibling column on
   all 15.4 M records asked). The climb itself is %PREVIOUS-SIBLING-RECORD,
   over the columns' data vectors, which a walk of many siblings binds once.

   WHY IT HOLDS. Records are in document order and a node's subtree is the
   contiguous range after it (SN-SUBTREE-END), so record I-1 is one of three:
   I's parent P; one of P's attributes (records P+1.. P+attr-count, whose
   parent is P); or the last record of the previous sibling's subtree. Every
   record between P and I lies in P's subtree, so climbing parents from I-1
   meets either a record whose parent is P — the previous sibling, unless it
   is an attribute (I is then P's first child) — or P itself (likewise). An
   attribute, and the document record, have no siblings. The climb is O(the
   depth of the previous sibling's subtree), whatever the parent's width."
  (declare (type fixnum i))
  (with-i32-column-data ((parents (sd-parents doc) record-index-simple))
    (host:with-array-data ((kinds (sd-kinds doc)) (kinds-start) (kinds-end))
      (declare (ignore kinds-end) (type octets kinds))
      (assert (zerop kinds-start))
      (%previous-sibling-record parents kinds i))))

(defun slice-preceding-siblings (node symbol &optional k)
  "Element siblings BEFORE NODE matching the name, NEAREST FIRST — the
   order a reverse axis presents to its predicates, so
   `preceding-sibling::x[1]` is the nearest x. Walks BACKWARDS from NODE by
   the climb (%PREVIOUS-SIBLING-RECORD, the columns bound once), and with K
   stops at the K-th match. Until internal record of 2026-12-08 (decision of 2026-12-08) it walked the
   parent's element chain FORWARD from its first element child up to NODE,
   O(NODE's position) for `preceding-sibling::x[1]' too: 19.5 µs from the
   last of 10,000 children (internal record of 2026-12-08/s1-cells.txt)."
  (let* ((doc (sn-document node))
         (i (sn-index node)))
    (when symbol
      (let ((ids (the i32simple (sd-symbol-ids doc)))
            (symbols (the simple-vector (sd-name-symbols doc)))
            (acc '())
            (seen 0))
        (declare (type fixnum seen))
        (with-i32-column-data ((parents (sd-parents doc) record-index-simple))
          (host:with-array-data ((kinds (sd-kinds doc)) (kinds-start) (kinds-end))
            (declare (ignore kinds-end) (type octets kinds))
            (assert (zerop kinds-start))
            (loop for c of-type fixnum = (%previous-sibling-record parents kinds i)
                    then (%previous-sibling-record parents kinds c)
                  while (/= c -1)
                  do (when (and (= (aref kinds c) +kind-element+)
                                (eq symbol (svref symbols (aref ids c))))
                       (if k
                           (when (= (incf seen) k)
                             (return-from slice-preceding-siblings (list (scaffold-node doc c))))
                           (push (scaffold-node doc c) acc))))))
        ;; ACC was pushed nearest first, so it is farthest first
        (and (null k) (nreverse acc))))))

(defmethod map-preceding-siblings (function (node slice-node))
  "The scaffold's backward sibling walk: by the climb from each sibling
   (%PREVIOUS-SIBLING-RECORD), nearest first, wrapping only what it hands on
   — never the parent's whole child list (internal record of 2026-12-08, decision of 2026-12-08). An
   attribute has none (the climb answers -1 for it)."
  (let ((doc (sn-document node)))
    (with-i32-column-data ((parents (sd-parents doc) record-index-simple))
      (host:with-array-data ((kinds (sd-kinds doc)) (kinds-start) (kinds-end))
        (declare (ignore kinds-end) (type octets kinds))
        (assert (zerop kinds-start))
        (loop for c of-type fixnum = (%previous-sibling-record parents kinds (sn-index node))
                then (%previous-sibling-record parents kinds c)
              while (/= c -1)
              do (funcall function (scaffold-node doc c)))))))

(defmethod map-preceding (function (node slice-node) &optional ancestors)
  "The scaffold's backward document walk: the records before NODE, from
   the nearest, in reverse document order — records ARE in document order —
   skipping attribute records, and NODE's ancestors (the parent chain, met
   in descending order) unless ANCESTORS. Of an attribute, its element is the
   first ancestor met and its element's other attributes are skipped, so the
   walk is that of its element (XPath 3.1 §3.3.2.1). No child list is built,
   no wrapper made but for the nodes handed on (internal record of 2026-12-08, decision of 2026-12-08)."
  (let* ((doc (sn-document node))
         (i (sn-index node)))
    (declare (type fixnum i))
    (with-i32-column-data ((parents (sd-parents doc) record-index-simple))
      (host:with-array-data ((kinds (sd-kinds doc)) (kinds-start) (kinds-end))
        (declare (ignore kinds-end) (type octets kinds))
        (assert (zerop kinds-start))
        (let ((a (rd-parent parents i)))
          (declare (type fixnum a))
          (loop for r of-type fixnum from (1- i) downto 0
                do (cond ((= r a)
                          (setf a (rd-parent parents r))
                          (when ancestors (funcall function (scaffold-node doc r))))
                         ((= (aref kinds r) +kind-attribute+))
                         (t (funcall function (scaffold-node doc r))))))))))

(defun slice-same-name-count-before (node &key siblings)
  "How many ELEMENT records before element NODE carry NODE's own expanded
   name (its name SYMBOL, internal record of 2026-11-19's one identity), counted on the columns
   with no wrapper and no pattern: with SIBLINGS, among NODE's preceding
   siblings (by the climb); else among every record before it, which are its
   preceding nodes and its ancestors.

   The two counts xsl:number asks with its DEFAULT count pattern — one that
   matches an element exactly when it has the context node's expanded name
   (XSLT 3.0 §12.3) — at level=single and multiple (1 + the siblings') and at
   level=any with no from (1 + every one before, the root resetting nothing
   it would have counted); and the count fn:path's [n] is for an element
   (its step is its EQName and its position among like siblings). internal record of 2026-12-08 (decision of 2026-12-08):
   until then each was asked of the parent's whole child list, a wrapper and
   a pattern match a node — 2.3 s to number every child of 10,000
   (internal record of 2026-12-08/s1-cells.txt)."
  (let* ((doc (sn-document node))
         (i (sn-index node))
         (ids (the i32simple (sd-symbol-ids doc)))
         (symbols (the simple-vector (sd-name-symbols doc)))
         (symbol (svref symbols (aref ids i)))
         (count 0))
    (declare (type fixnum i count))
    (with-i32-column-data ((parents (sd-parents doc) record-index-simple))
      (host:with-array-data ((kinds (sd-kinds doc)) (kinds-start) (kinds-end))
        (declare (ignore kinds-end) (type octets kinds))
        (assert (zerop kinds-start))
        (flet ((same-p (r)
                 (declare (type fixnum r))
                 (and (= (aref kinds r) +kind-element+)
                      (eq symbol (svref symbols (aref ids r))))))
          (declare (inline same-p))
          (if siblings
              (loop for c of-type fixnum = (%previous-sibling-record parents kinds i)
                      then (%previous-sibling-record parents kinds c)
                    while (/= c -1)
                    do (when (same-p c) (incf count)))
              (loop for r of-type fixnum from (1- i) downto 0
                    do (when (same-p r) (incf count)))))))
    count))

(defun slice-matching-descendants (node symbol)
  "Every descendant element with exactly this name — the layout's
   gift: descendants are a CONTIGUOUS record range, so `//name` is a
   linear scan of flat arrays, now with a pointer compare at each.

   The KINDS column is read through its simple data vector, as
   SCAFFOLD-ELEMENT-CHAIN-COLUMNS reads it: an AREF on the adjustable
   column is VECTOR-HAIRY-DATA-VECTOR-REF and its value an untyped
   integer, so each record of the range paid a generic read and a generic
   = — 42% of XT-Speedo regex-tokenize2-1's transform samples, 0.641x of
   its instructions once typed (internal record of 2026-12-01 R2). A record index below the
   column's fill pointer is a valid index into the data vector."
  (let* ((doc (sn-document node))
         (i (sn-index node))
         (end (sn-subtree-end node))
         (ids (the i32simple (sd-symbol-ids doc)))
         (symbols (the simple-vector (sd-name-symbols doc))))
    (declare (fixnum i end))
    (host:with-array-data ((kinds (sd-kinds doc)) (kinds-start) (kinds-end))
      (declare (ignore kinds-end) (type octets kinds))
      (assert (zerop kinds-start))
      ;; The kind test STAYS here, unlike the two walkers above. This is a
      ;; range scan, not a chain walk, and the range contains the
      ;; ATTRIBUTES of every descendant element — which carry names, and
      ;; so carry symbols that would match.
      (%collecting-in-order (collect)
        (loop for k of-type fixnum
                from (+ i 1 (the fixnum (sd-attr-count doc i))) below end
              do (when (and (= (aref kinds k) +kind-element+)
                            (eq symbol (svref symbols (aref ids k))))
                   (collect (scaffold-node doc k))))))))

(defun slice-axis-nodes (node axis)
  "NODE's nodes on AXIS, wrapped, in document order — a wrapper made only
   for a record handed on (internal record of 2026-12-07 R6). AXIS is :DESCENDANT (every record
   of NODE's subtree range but the attributes), :ELEMENT-DESCENDANTS (the
   elements of that range) or :ELEMENT-CHILDREN (the elements of NODE's
   child chain).

   WHY HERE. The walks that serve every backend ask CHILD-NODES, which wraps
   every child, and keep what they need: NAV:ELEMENT-CHILDREN's default keeps
   the elements, so over a scaffold each text, comment and PI child's wrapper
   was made to be dropped — by `//*', by `//@*''s context set and by
   `//node()''s — and, the wrapper cache being weak (internal record of 2026-12-07 R2), made again
   by the step after it: count(//node()) made 15.3 M wrappers for 10.2 M nodes
   on deep-100mb. The columns say a record's kind before any wrapper exists.

   THE RANGE. Past NODE's attributes to SN-SUBTREE-END lie NODE's descendants
   and their attributes, in record order, which is document order: every
   record but an attribute is linked as its parent's child when the scan adds
   it (SCAFFOLD-SCAN's ADD-CHILD), and an attribute record follows its element
   (ADD-RECORD). So the range less its attributes is the recursive CHILD-NODES
   walk, with no recursion. An attribute has no descendants and no children.
   The kinds column is read through its simple data vector, as
   SLICE-MATCHING-DESCENDANTS reads it."
  (let ((doc (sn-document node))
        (i (sn-index node)))
    (declare (fixnum i))
    (host:with-array-data ((kinds (sd-kinds doc)) (kinds-start) (kinds-end))
      (declare (ignore kinds-end) (type octets kinds))
      (assert (zerop kinds-start))
      (unless (= (aref kinds i) +kind-attribute+)
        (%collecting-in-order (collect)
          (ecase axis
            (:element-children
             (loop for c of-type fixnum = (sd-first-child doc i)
                     then (sd-next-sibling doc c)
                   while (/= c -1)
                   do (when (= (aref kinds c) +kind-element+)
                        (collect (scaffold-node doc c)))))
            ((:descendant :element-descendants)
             (let ((elements-only (eq axis :element-descendants))
                   (end (sn-subtree-end node)))
               (declare (fixnum end))
               (loop for k of-type fixnum
                       from (+ i 1 (the fixnum (sd-attr-count doc i))) below end
                     do (let ((kind (aref kinds k)))
                          (when (if elements-only
                                    (= kind +kind-element+)
                                    (/= kind +kind-attribute+))
                            (collect (scaffold-node doc k)))))))))))))

(defun %slice-kind-word (word axis)
  "The record kind the one-word kind test WORD (:NODE, :ELEMENT, :ATTRIBUTE,
   :TEXT, :COMMENT, :PROCESSING-INSTRUCTION) selects on AXIS, :ANY for node()
   on an axis whose principal kind is element, or NIL when AXIS never holds
   that kind (SLICE-COLUMN-TEST)."
  (let ((attribute-axis-p (eq axis :attribute)))
    (case word
      (:node (if attribute-axis-p +kind-attribute+ :any))
      (:attribute (and attribute-axis-p +kind-attribute+))
      (t (and (not attribute-axis-p)
              (case word
                (:element +kind-element+)
                (:text +kind-text+)
                (:comment +kind-comment+)
                (:processing-instruction +kind-pi+)))))))

(defun %slice-name-test (test principal)
  "SLICE-COLUMN-TEST's (WANT . NAME) for a resolved NAME test on an axis of
   PRINCIPAL kind: a QName (:QNAME-URI U L) its symbol, `p:*' (:NAMESPACE-URI
   U) (:URI . U), `*:l' (:WILDCARD-LOCAL L) (:LOCAL . L); NIL for any other
   test."
  (case (car test)
    (:qname-uri (and (stringp (third test))
                     (cons principal (slice-name-test-symbol (second test) (third test)))))
    (:namespace-uri (and (stringp (second test))
                         (cons principal (cons :uri (second test)))))
    (:wildcard-local (and (stringp (second test))
                          (cons principal (cons :local (second test)))))))

(defun slice-column-test (test axis)
  "The record test (WANT . NAME) that selects on AXIS what the RESOLVED node
   TEST selects there (NODE-TEST-MATCHES-P's reading of it), or NIL when the
   columns cannot say (internal record of 2026-12-07). WANT is a record kind, or :ANY for every
   kind but attribute — node() on an axis whose principal kind is element.
   NAME is NIL (any name), the name's SYMBOL (a resolved QName: one EQ, as
   SLICE-NAME-MATCHES-P), (:URI . U) for `p:*', or (:LOCAL . L) for `*:l'.
   AXIS :ATTRIBUTE has principal kind attribute; every other axis this is
   asked for (child, descendant, descendant-or-self) element.

   Only a kind test of ONE word is taken — node(), text(), comment(),
   processing-instruction(), element(), attribute() — and only on an axis
   where it can match: a kind test with a name or type, a PI target, a
   document-node() or schema test, a dynamic test, and a kind the axis
   never holds are NIL, and the step is evaluated as it always was."
  (let ((principal (if (eq axis :attribute) +kind-attribute+ +kind-element+)))
    (cond ((eq test :node) (list (%slice-kind-word :node axis)))
          ((eq test '*) (list principal))
          ((atom test) nil)
          ;; one word: (:KIND-TEST K) as written, (:KIND-TEST K NIL) resolved
          ((eq (car test) :kind-test)
           (let ((want (and (consp (cdr test))
                            (equal (cddr test) (if (cddr test) '(nil) '()))
                            (%slice-kind-word (second test) axis))))
             (and want (list want))))
          (t (%slice-name-test test principal)))))

(defun slice-column-origins (nodes attributes-p)
  "The record indices of NODES, ascending and each once, when every one is
   an element or document record of ONE scaffold — the origins the column
   tally (SLICE-AXIS-TALLY) can walk — else NIL. ATTRIBUTES-P: the step
   reads attributes, which the columns hold only when no schema default can
   be added to them: ATTRIBUTES' :AROUND appends *DEFAULT-ATTRIBUTE-
   MATERIALIZER*'s nodes to a validated element's, so a document with a
   type column (SD-TYPE-IDS) is refused while that hook is installed
   (internal record of 2026-12-07)."
  (when (and nodes (slice-node-p (first nodes)))
    (let ((doc (sn-document (first nodes)))
          (out '()))
      (unless (and attributes-p *default-attribute-materializer* (sd-type-ids doc))
        (let ((kinds (sd-kinds doc)))
          ;; sorted first, then each index kept once by its neighbour: DELETE-DUPLICATES
          ;; over the list compared every pair, quadratic in the origins — count(//row/@code)
          ;; over 12,000 rows took 15 times as long as over 3,000 (internal record of 2026-12-08)
          (dolist (n nodes (loop for (k . rest) on (sort out #'<)
                                 unless (and rest (= k (first rest)))
                                   collect k))
            (unless (and (slice-node-p n) (eq (sn-document n) doc)
                         (<= (aref kinds (sn-index n)) +kind-element+))
              (return nil))
            (push (sn-index n) out)))))))

(defun slice-record-matches-p (doc kinds k want name)
  "Does record K of DOC (KINDS its kind column) pass the record test (WANT .
   NAME) of SLICE-COLUMN-TEST: of kind WANT (:ANY, any but attribute) and,
   when NAME is given, of that name (a symbol: SLICE-NAME-MATCHES-P), that
   namespace URI (:URI . U) or that local name (:LOCAL . L)?"
  (declare (fixnum k))
  (let ((kind (aref kinds k)))
    (and (if (eq want :any) (/= kind +kind-attribute+) (= kind want))
         (cond ((null name) t)
               ((symbolp name) (slice-name-matches-p doc k name))
               (t (string= (cdr name)
                           (svref (sd-name-strings doc)
                                  (aref (if (eq (car name) :uri) (sd-uri-ids doc) (sd-local-ids doc))
                                        k))))))))

(defun slice-axis-tally (doc origins axis test &key limit collect)
  "(values COUNT NODES): how many records of DOC the step AXIS::TEST selects
   from the record indices ORIGINS (SLICE-COLUMN-ORIGINS: ascending,
   distinct, elements or the document), counted from the columns with no
   wrapper made — or, with COLLECT, also those records wrapped, in document
   order, a wrapper made only for a record handed on (internal record of 2026-12-07). LIMIT
   stops the walk at that many (an emptiness test asks 1). TEST is
   SLICE-COLUMN-TEST's.

   AXIS is :CHILD (the child chain), :ATTRIBUTE (the attribute range
   I+1..I+attr-count), :DESCENDANT or :DESCENDANT-OR-SELF (the subtree
   range, SLICE-AXIS-NODES's, less its attributes, which TEST's kind
   refuses), or :SUBTREE-ATTRIBUTES — descendant-or-self::node()/attribute::
   T, the attribute records of each origin and of every element below it,
   which lie in the same range: an attribute record follows its element
   (SCAFFOLD-SCAN's ADD-RECORD), so the range in record order is document
   order (internal record of 2026-12-07 R9).

   UNION, NOT SUM. For child and attribute, distinct origins have disjoint
   results (a node has one parent). For the three range axes an origin
   inside an earlier origin's range is skipped whole: its range lies inside
   that one's, so each record is counted once, as the path's union is."
  (let* ((kinds (sd-kinds doc))
         (want (car test))
         (name (cdr test))
         (count 0)
         (head nil) (tail nil))
    (declare (fixnum count))
    (block walk
      (flet ((visit (k)
               (declare (fixnum k))
               (when (slice-record-matches-p doc kinds k want name)
                 (when collect
                   (let ((cell (list (scaffold-node doc k))))
                     (if tail (setf (cdr tail) cell) (setf head cell))
                     (setf tail cell)))
                 (incf count)
                 (when (and limit (>= count limit))
                   (return-from walk)))))
        (ecase axis
          (:child
           (dolist (o origins)
             (loop for c of-type fixnum = (sd-first-child doc o)
                     then (sd-next-sibling doc c)
                   while (/= c -1)
                   do (visit c))))
          (:attribute
           (dolist (o origins)
             (loop for k of-type fixnum from (1+ o) to (+ o (sd-attr-count doc o))
                   do (visit k))))
          ((:descendant :descendant-or-self :subtree-attributes)
           (let ((covered -1))
             (declare (fixnum covered))
             (dolist (o origins)
               (declare (fixnum o))
               (when (>= o covered)
                 (when (eq axis :descendant-or-self) (visit o))
                 (let ((end (sd-subtree-end doc o)))
                   (declare (fixnum end))
                   (loop for k of-type fixnum from (1+ o) below end
                         do (visit k))
                   (setf covered end)))))))))
    (values count head)))

(defun slice-document-named-nodes (node symbol kind)
  "Every node of NODE's document of KIND (:ELEMENT or :ATTRIBUTE) named
   SYMBOL, in document order: one typed scan of the whole record range, the
   kinds column read through its data vector as SLICE-MATCHING-DESCENDANTS
   reads it. NIL for any other KIND. The candidates of a per-document index
   over one name (internal record of 2026-12-01: an equality predicate in a match pattern,
   XSLT:PREDICATES-MATCH-P)."
  (let* ((doc (sn-document node))
         (code (case kind (:element +kind-element+) (:attribute +kind-attribute+)))
         (end (fill-pointer (sd-kinds doc)))
         (ids (the i32simple (sd-symbol-ids doc)))
         (symbols (the simple-vector (sd-name-symbols doc))))
    (declare (fixnum end))
    (when code
      (host:with-array-data ((kinds (sd-kinds doc)) (kinds-start) (kinds-end))
        (declare (ignore kinds-end) (type octets kinds))
        (assert (zerop kinds-start))
        (%collecting-in-order (collect)
          (loop for k of-type fixnum from 0 below end
                do (when (and (= (aref kinds k) code)
                              (eq symbol (svref symbols (aref ids k))))
                     (collect (scaffold-node doc k)))))))))

(defun slice-document-child-value-bits (node symbol child-symbol literals)
  "A bit a record of NODE's document, set for each element named SYMBOL
   with an element child named CHILD-SYMBOL whose string value is one of
   LITERALS (strings, compared by code point) — or NIL when the document
   carries type annotations (SD-TYPE-IDS): only an UNTYPED document's
   element child atomizes to its string value as xs:untypedAtomic, the one
   reading this answers for. One scan of the records, the element chain
   walked for each candidate's children, a child's string value read as
   STRING-VALUE reads it (its one text record's own string, else the
   contiguous descendant range) — no wrapper made and no expression
   evaluated. The value index of `row[id = 'lit']' (XSLT::%VALUE-INDEX-BUILD)
   built from the records (internal record of 2026-12-05 R3): internal record of 2026-12-01's build evaluated the
   key by the interpreter at every candidate into a table of every key,
   13.5% of xsltmark-dbonerow's transform on a fresh source."
  (let* ((doc (sn-document node))
         (end (fill-pointer (sd-kinds doc))))
    (declare (fixnum end))
    (unless (sd-type-ids doc)
      (ensure-element-chain doc)
      (let ((first (the record-index-simple (sd-first-element-children doc)))
            (next (the record-index-simple (sd-next-element-siblings doc)))
            (ids (the i32simple (sd-symbol-ids doc)))
            (symbols (the simple-vector (sd-name-symbols doc)))
            (bits (make-array end :element-type 'bit :initial-element 0)))
        (flet ((child-string (c)
                 ;; record C's string value, an element's (STRING-VALUE's
                 ;; reading when no record is annotated)
                 (let ((from (+ c 1 (sd-attr-count doc c)))
                       (stop (loop for probe = c then (sd-parent doc probe)
                                   while (/= probe -1)
                                   do (let ((s (sd-next-sibling doc probe)))
                                        (when (/= s -1) (return s)))
                                   finally (return end))))
                   (if (and (= stop (1+ from))
                            (= (aref (sd-kinds doc) from) +kind-text+))
                       (sd-content-at doc from)
                       (%slice-text-content doc from stop)))))
          (host:with-array-data ((kinds (sd-kinds doc)) (kinds-start) (kinds-end))
            (declare (ignore kinds-end) (type octets kinds))
            (assert (zerop kinds-start))
            (loop for k of-type fixnum from 0 below end
                  do (when (and (= (aref kinds k) +kind-element+)
                                (eq symbol (svref symbols (aref ids k))))
                       (loop for c of-type fixnum = (aref first k) then (aref next c)
                             while (/= c -1)
                             do (when (and (eq child-symbol (svref symbols (aref ids c)))
                                           (member (child-string c) literals :test #'string=))
                                  (setf (sbit bits k) 1)
                                  (return))))))
          bits)))))
