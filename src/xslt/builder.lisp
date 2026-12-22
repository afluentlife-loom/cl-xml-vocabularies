;;;; builder.lisp — XSLT result-tree construction: XSLT 3.0 §5.7.1, constructing
;;;; complex content (an undeclared § here is XSLT 3.0's).
;;;;
;;;; XSLT builds a NEW tree, not a modification of the source. The
;;;; substrate is the piece table (src/dom/piece.lisp: MAKE-BUILDER is a
;;;; piece builder since 2026-08-18); cxml-stp is a result sink only when
;;;; the optional xslt-stp system is loaded and a caller asks for
;;;; `:result-sink :tree'. A BUILDER encapsulates the insertion point: you
;;;; call WITH-ELEMENT / APPEND-TEXT / APPEND-ATTRIBUTE and the builder
;;;; wires nodes into the current parent.
;;;;
;;;; The builder is navigator-polymorphic: the piece document it produces
;;;; is read through the navigator generics, so XPath queries over
;;;; in-progress result fragments work.

(in-package #:cl-xml-vocabularies/xslt)

;;; ===================================================================
;;; The text and item builders ARE the dom sinks
;;; ===================================================================
;;;
;;; Since 2026-08-18 these are `nav:text-sink` and `nav:item-sink`,
;;; defined beside the piece builder in src/dom/sink.lisp so that any
;;; producer of a built tree can use them — not only this one. The
;;; xslt-side names are kept as aliases because the instruction code
;;; reads better saying "text builder" (§5.7.2's phrase) and because
;;; forty call sites do not need to change to make the point.
;;;
;;; What moved OUT of here and into the sink: what the collector DOES
;;; with an event. What stayed HERE: what XSLT says about whether the
;;; event was legal — XTDE0410/0420/0450 are XSLT's rules about XSLT's
;;; instructions, and they live with the instructions.

(deftype text-builder () 'nav:text-sink)
(deftype item-builder () 'nav:item-sink)
(declaim (inline text-builder-p item-builder-p make-text-builder
                 make-item-builder text-builder-value item-builder-value
                 item-builder-items))
(defun text-builder-p (x) (typep x 'nav:text-sink))
(defun item-builder-p (x) (typep x 'nav:item-sink))
(defun make-text-builder (&key error-context)
  (declare (ignore error-context))
  (nav:make-text-sink))
(defun make-item-builder () (nav:make-item-sink))
(defun text-builder-value (tb) (nav:text-sink-value tb))
(defun item-builder-value (ib) (nav:item-sink-value ib))
(defun item-builder-items (ib) (nav:item-sink-items ib))

(defun append-item (builder item)
  "Add ITEM — a map, an atomic value, a node — to BUILDER's result. Only
   an item sink can hold one; a tree or text builder receiving a map is
   XTDE0450 (§21.1: a map cannot be added to a node tree)."
  (cond
    ;; COLLECTING, not merely an item sink — see NAV:SINK-COLLECTING-ITEMS-P.
    ;; A sequence sink with an element open is building that element's
    ;; CONTENT, where the tree branches below are the right ones.
    ((nav:sink-collecting-items-p builder) (nav:sink-item item))
    ((xm:xdm-map-p item)
     (xslt-error "XTDE0450: a map cannot be added to the content of a node ~
                  (xsl:map / xsl:map-entry outside xsl:map, xsl:variable as=, ~
                  or xsl:sequence)"))
    ((nav:node-p item) (append-copy-of builder item))
    (t (append-text builder (princ-to-string item)))))

(defun map-builder-p (x)
  "An item sink whose content model FORBIDS nodes — xsl:map's, and only
   xsl:map's (§21.1).

   NOT simply ITEM-BUILDER-P since 2026-09-01: NAV:SEQUENCE-SINK is an
   ITEM-SINK subclass precisely so that xsl:sequence's item-granular
   arm and the O(1) checkpoint/rollback are inherited rather than
   re-written, and it CAN hold nodes — building them is its job. Asking
   `is this an item sink?' answers a question about representation;
   what these five callers need to ask is about the CONTENT MODEL, and
   the two stopped coinciding the moment a second item sink existed.
   Measured: the sequence sink's first run raised XTDE0450 on
   `<xsl:variable as=\"item()*\"><a/><b/></xsl:variable>', an error the
   REC has nothing to do with, because the refusal fired in the XSLT
   policy layer before the sink ever saw the event."
  (and (item-builder-p x) (not (typep x 'nav:sequence-sink))))

(defun refuse-node-in-item-builder (builder what)
  (when (map-builder-p builder)
    (xslt-error "XTDE0450: cannot create ~A here — the enclosing xsl:map's ~
                 content must be a sequence of maps, not nodes" what)))

(defun make-builder ()
  "Create a new result-document builder — a PIECE builder since
   2026-08-18, for the same reasons MAKE-RTF-BUILDER became one.

   It used to seed an `stp:document` around a `_xsl-result` wrapper
   element, because STP mandates a single root and an XSLT result tree
   may legally hold text or several elements at top level. A piece
   document holds those natively, so the wrapper is not needed to
   build; BUILDER-FINISH still produces the wrapped STP shape, so this
   changes the SUBSTRATE the transform runs on and nothing about what
   callers receive.

   Why: cxml-stp inside the transform is the recorded smell
   (backlog_dependency_free_core — STP is a BOUNDARY format), and this
   was the last internal producer of it in the XSLT path. The append-*
   API was already dual-sink, and SERIALIZE-RESULT already routes a
   piece result to the dependency-free serialiser when the output spec
   is within its reach, so this is the switch those two were built for
   rather than a new path.

   ▶ Still materialising at BUILDER-FINISH. That is deliberate and is
   the recorded v1: it keeps the whole proxy serialiser (character
   maps, empty-element policy, doctype) reachable unchanged. The win
   available next is letting callers that can take records take them,
   which is what makes the materialisation optional rather than
   universal."
  (nav:make-piece-builder))

(defgeneric finish-result (sink)
  (:documentation "The completed principal result for SINK — what
   TRANSFORM returns when FINISH is not :raw. The piece builder answers
   its DOCUMENT piece-node: since 2026-08-19 there is no `_xsl-result`
   wrapper to promote and nothing to materialise, so `:document` and
   `:raw` coincide for it. Until internal record of 2026-12-06 the STP result-builder
   (xslt-stp, optional, retired) answered its stp:document through the old
   wrapper promotion.")
  (:method ((sink nav:piece-builder))
    (nav:piece-builder-root sink))
  ;; A caller-supplied sink — an octet sink, a tee — IS its own result:
  ;; the caller built it and knows how to read it back. TRANSFORM hands
  ;; it back unchanged.
  (:method ((sink t)) sink)
  ;; ... except that an octet sink writing to a STREAM has a last
  ;; partial chunk to flush, and the end of the transform is the only
  ;; moment that knows the document is complete.
  (:method ((sink nav:octet-sink)) (nav:octet-sink-finish sink)))

(defun caller-result-sink (result-sink)
  "RESULT-SINK, a value TRANSFORM's :RESULT-SINK took that is not :PIECES,
   when it is a sink the caller built: one the sink protocol has a method
   of its own for — an element, text or item event (NAV:%SINK-START-ELEMENT,
   NAV:%SINK-TEXT, NAV:%SINK-ITEM) beyond the protocol's default, which
   refuses every event — an octet sink, a tee, a text sink, an experiment.
   Anything else is refused HERE, before the transform runs, with a
   sentence naming the sinks there are. Until internal record of 2026-12-06 (decision of 2026-12-06)
   `:result-sink :tree' asked for the cxml-stp result builder of the
   optional xslt-stp system, now retired, and any other value was taken
   for a caller's sink and failed at its first event (XTDE0000 \"sink
   KEYWORD does not accept ELEMENT events\"). A caller wanting an STP tree
   copies the piece result out with dom-stp's PIECE-MATERIALIZE-STP."
  (if (flet ((own-method-p (gf args)
               ;; an applicable method other than the default, whose
               ;; specializers are all T
               (let ((default (find-method gf '() (make-list (length args) :initial-element (find-class t))
                                           nil)))
                 (remove default (compute-applicable-methods gf args)))))
        (or (own-method-p #'nav:%sink-start-element (list result-sink "" "r" ""))
            (own-method-p #'nav:%sink-text (list result-sink ""))
            (own-method-p #'nav:%sink-item (list result-sink nil))))
      result-sink
      (xslt-error "~S is not a result sink: :result-sink takes :pieces (the default, ~
                   a piece document) or a sink the caller built (an octet sink, a tee: ~
                   any object the sink protocol has methods for).~@[ :tree, the ~
                   cxml-stp result builder, was retired by internal record of 2026-12-06: copy the piece ~
                   result out with dom-stp's PIECE-MATERIALIZE-STP.~]"
                  result-sink (eq result-sink :tree))))

(defun make-rtf-builder ()
  "Builder for a temporary tree (xsl:variable / xsl:param body, an
   xsl:function body that constructs nodes, xsl:message). A PIECE
   builder since 2026-08-18: it was an STP document seeded with a
   `_xsl-rtf-fragment` wrapper, because STP wants one root and a
   temporary tree may hold text and several elements at top level; a
   piece document holds those natively, so there is no wrapper to peel
   anywhere downstream. The result is the DOCUMENT piece-node from
   RTF-RESULT — navigator backend #5, so every consumer that reads a
   temporary tree through nav: is unchanged.

   Why it moved: cxml-stp inside the transform is the recorded smell
   (backlog_dependency_free_core — STP is a BOUNDARY format), and on
   the real workload the STP RTF was the largest single allocator
   (15.5%). The piece document's side tables are lazy for the same
   reason: a fresh one was 3 KB against 0.5 KB before they were, which
   would have traded the smell for a regression."
  (nav:make-piece-builder))

(defun rtf-result (builder)
  "The finished temporary tree: its DOCUMENT node. Not BUILDER-FINISH,
   which materialises the piece table into STP — the exact conversion
   a temporary tree exists to avoid."
  (nav:piece-builder-root builder))

(defgeneric sink-mark-non-inheriting (sink)
  (:documentation "Record on the sink's OPEN element that the namespace nodes
   CREATED FOR it are not inherited by the elements built inside it —
   xsl:copy / xsl:element / an LRE with inherit-namespaces=\"no\". XSLT 3.0
   §11.2: `If the value is set to no, then these namespace nodes are not
   automatically copied to the children' — `these' being `the namespace
   nodes created for the newly constructed element (whether these were
   copied from those of the source node, or generated as a result of
   namespace fixup)'. What the element itself INHERITED still flows on: the
   :WITHHELD mark (PB-MARK-LOCAL-NAMESPACES), not the boundary that withheld
   everything, which it was until 2026-10-06 — XSLT30TS element-0306
   expects a child of an inherit-namespaces=\"no\" element to keep the
   grandparent's bindings and lose only the element's own. A grandparent's
   binding of a name the element itself has does not reach the child: XSLT
   3.0 §5.7.1 stops it at `an intermediate element' that `already has a
   namespace node with the same name' (internal record of 2026-12-04).
   XSLT-specific rather than part of the dom sink protocol, which is why it
   lives here and not in src/dom/sink.lisp; a sink that cannot record it
   ignores it.")
  ;; Any other sink records it on the piece builder it has open — a
  ;; SEQUENCE-SINK building a template's as= result, namespace-0913
  ;; (2026-10-05); ignored there until then.
  (:method ((sink t))
    (let ((pb (nav:open-piece-builder sink)))
      (when pb (nav:pb-mark-local-namespaces pb :withheld))))
  (:method ((sink nav:piece-builder)) (nav:pb-mark-local-namespaces sink :withheld))
  (:method ((sink cl-xml-vocabularies/dom::octet-sink))
    (cl-xml-vocabularies/dom::%o-mark-non-inheriting sink)))

(defun piece-serialisable-p (output-spec)
  "Can SERIALIZE-PIECE-RESULT honour OUTPUT-SPEC in full? Since
   2026-08-19: yes, always.

   This predicate was the seam that decided between the dependency-
   free serialiser and the fxml proxy chain, and it refused exactly one
   thing — character maps — because they are declared in the
   STYLESHEET and this predicate saw only the output spec. Its comment
   called that `a shape problem rather than a missing feature`. The
   shape problem is solved by RESOLVING the maps before the call
   (SERIALIZE-RESULT has the stylesheet in hand and always did), and
   the feature is now in PIECE-TO-XML-OCTETS. Kept as a function so
   the callers that asked the question still can; the answer is T."
  (declare (ignore output-spec))
  t)

;;; Character-map resolution lives HERE, beside the one caller that
;;; needs it, since 2026-08-19 — it used to be in serializer/character-
;;; map.lisp, the fxml proxy that applied the map, and moved when the
;;; proxy chain became optional. Resolution is stylesheet knowledge;
;;; application is PIECE-TO-XML-OCTETS's.
(defun resolve-character-maps (names stylesheet &optional entries)
  "Flatten NAMES into one hash-table character → replacement-string.
   Names are processed in order; later entries override earlier ones,
   per §26.1. Each referenced map's own use-character-maps chain is
   expanded depth-first before that map's own mappings are applied —
   cycle detection via a visited hash."
  (let ((table (make-hash-table))
        (maps (and stylesheet (xslt-stylesheet-character-maps stylesheet)))
        (visited (make-hash-table :test 'equal)))
    (labels ((apply-map (name)
               (when (gethash name visited) (return-from apply-map))
               (setf (gethash name visited) t)
               (let ((cm (and maps (gethash name maps))))
                 (unless cm
                   ;; Statically refused by CHECK-CHARACTER-MAP-REFERENCES for
                   ;; a compiled package; this is the same error's late door.
                   (xslt-error "XTSE1590 — xsl:character-map `~A' is not defined" name))
                 (dolist (sub (xslt-character-map-use-maps cm))
                   (apply-map sub))
                 (dolist (m (xslt-character-map-mappings cm))
                   (setf (gethash (car m) table) (cdr m))))))
      (dolist (n names) (apply-map n)))
    ;; ENTRIES: a parameter document's inline map (Serialization 3.1
    ;; §3.1's output:character-map children), applied last.
    (loop for (c . r) in entries do (setf (gethash c table) r))
    table))

(defun %canonical-xml-spec-p (spec)
  "Does SPEC ask for Serialization 4.0's canonical XML — canonical true
   under the xml or xhtml method (spec:ser-40#XML_CANONICAL “XML Output Method: canonical”, Serialization
   4.0 spec:ser-40#XHTML_CANONICAL “XHTML Output Method: canonical”)? The JSON method's is
   SERIALIZE-JSON-ITEMS'; the html and text methods have none (X40a-5)."
  (and (xslt-output-spec-canonical spec)
       (member (xslt-output-spec-method spec) '(:xml :xhtml))
       t))

(defun %canonical-piece-octets (piece-node spec)
  "PIECE-NODE as DOM:PIECE-TO-CANONICAL-XML-OCTETS writes it, from the
   parameters of SPEC that canonical keeps — spec:ser-40#XML_CANONICAL “XML Output Method: canonical”
   `normalization-form and media-type', spec:ser-40#XHTML_CANONICAL “XHTML Output Method: canonical” `normalization-form,
   html-version, media-type, and include-content-type' (X40a-5)."
  (cl-xml-vocabularies/dom:piece-to-canonical-xml-octets
   piece-node
   :method (xslt-output-spec-method spec)
   :normalization-form (xslt-output-spec-normalization-form spec)
   :media-type (xslt-output-spec-media-type spec)
   :html-version (xslt-output-spec-html-version spec)
   :include-content-type (xslt-output-spec-include-content-type spec)
   :serialization-40 (eq ck:*language-version* :4.0)))

(defun %octets-to-utf8-string (octets)
  "OCTETS, the serialiser's UTF-8 output, decoded to a CHARACTER string by
   the scaffold's %UTF8-SLICE-STRING: the characters counted a word at a
   time, one string made and filled. ASCII alone has had a loop of its own
   since internal record of 2026-11-30 R7; one octet past ASCII sent the whole result through
   SBCL's decoder, which grows an adjustable string by VECTOR-PUSH-EXTEND and
   copies it, 20% to 32% of the serialisation of a result that has one
   (internal record of 2026-12-02 R2). Octets that are not well-formed UTF-8 (the slice decoder's
   NIL) read through TEXT:DECODE-OCTETS, one U+FFFD per maximal subpart
   (internal record of 2026-12-10; SBCL's decoder signalled)."
  (or (cl-xml-vocabularies/dom::%utf8-slice-string octets 0 (length octets))
      (cl-xml-vocabularies/text:decode-octets octets)))

(defun serialize-piece-result (piece-node output-spec &optional stylesheet)
  "Serialize a PIECE result through the dependency-free path, honouring
   OUTPUT-SPEC. Returns a string. STYLESHEET is consulted only to
   resolve `use-character-maps` names into a substitution table — the
   one thing an output spec names but does not carry.

   THE TRANSLATION LAYER, and the reason it lives here rather than in
   src/dom. XSLT-OUTPUT-SPEC is an XSLT concept and this file is where
   XSLT concepts are allowed to be; PIECE-TO-XML-OCTETS takes plain
   keywords and never learns what an `xsl:output` is. That is what
   keeps the dependency pointing outward — src/dom does not know
   src/xslt exists.

   Refuses what it cannot do rather than approximating it. Call
   PIECE-SERIALISABLE-P first if the fallback matters; html and xhtml
   belong to SERIALIZE-RESULT's proxy chain. Character maps do NOT —
   they apply to :text output too (XSLT30TS character-map-012 exists
   to assert exactly that), and PIECE-TO-XML-OCTETS applies them for
   both :xml and :text, so they are resolved and passed through right
   here rather than deferred to the proxy chain."
  (let* ((spec (or output-spec (make-xslt-output-spec)))
         ;; an output definition's maps are its OWNER package's
         (stylesheet (or (xslt-output-spec-owner spec) stylesheet))
         (map-names (xslt-output-spec-use-character-maps spec))
         (entries (xslt-output-spec-character-map-entries spec))
         (character-map (and (or (and map-names stylesheet) entries)
                             (resolve-character-maps (and stylesheet map-names)
                                                     stylesheet entries))))
    ;; The encoding IS passed for html/xhtml, unlike the xml case
    ;; below, because it is not only a byte-level concern there: it
    ;; appears verbatim in the injected Content-Type meta.

    (%octets-to-utf8-string
     (if (%canonical-xml-spec-p spec)
     ;; spec:ser-40#XML_CANONICAL “XML Output Method: canonical” / spec:ser-40#XHTML_CANONICAL “XHTML Output Method: canonical” (X40a-5)
     (%canonical-piece-octets piece-node spec)
     (cl-xml-vocabularies/dom:piece-to-xml-octets
      piece-node
      :method (xslt-output-spec-method spec)
      :omit-xml-declaration (xslt-output-spec-omit-xml-declaration spec)
      :version (xslt-output-spec-version spec)
      ;; Serialization 3.1 §5.1.8: XML / XHTML, and a version above 1.0
      ;; (1.0 was refused as SEPM0010 before this)
      :undeclare-prefixes (and (xslt-output-spec-undeclare-prefixes spec)
                               (member (xslt-output-spec-method spec) '(:xml :xhtml))
                               t)
      ;; ENCODING is deliberately NOT passed through. The spec's
      ;; encoding names how the result is written to a BYTE stream,
      ;; and this returns a Lisp string; handing it on would transcode
      ;; the buffer and then immediately decode it back as UTF-8,
      ;; which is both wasted work and a lie about what happened. A
      ;; caller wanting non-UTF-8 bytes should call
      ;; PIECE-TO-XML-OCTETS directly. Its NAME does go through: the
      ;; XML declaration and the injected Content-Type meta state the
      ;; encoding the xsl:output asked for, whatever carrier this
      ;; string later takes (validation-0201, 2026-09-06: they said
      ;; UTF-8 against an `encoding="iso-8859-1"' declaration).
      :declared-encoding (xslt-output-spec-encoding spec)
      ;; Serialization 3.1 §7.4.13: the injected meta's content type.
      :media-type (xslt-output-spec-media-type spec)
      ;; Serialization 4.0's rules where they differ from 3.1's, under the
      ;; 4.0 language switch (the H2 queue, 2026-10-14)
      :serialization-40 (eq ck:*language-version* :4.0)
      ;; The requested HTML version (Serialization 3.1 §7.4.1) and the
      ;; byte-order-mark parameter (Serialization 3.1 §3), 2026-09-16.
      :html-version (xslt-output-spec-html-version spec)
      :byte-order-mark (xslt-output-spec-byte-order-mark spec)
      ;; Serialization 3.1 §7.4.12, Serialization 3.1 §5.1.9, Serialization 3.1 §7.4.3 (2026-09-16).
      :escape-uri-attributes (xslt-output-spec-escape-uri-attributes spec)
      :normalization-form (xslt-output-spec-normalization-form spec)
      :suppress-indentation (xslt-output-spec-suppress-indentation spec)
      :standalone (xslt-output-spec-standalone spec)
      :doctype-public (xslt-output-spec-doctype-public spec)
      :doctype-system (xslt-output-spec-doctype-system spec)
      :cdata-section-elements (xslt-output-spec-cdata-section-elements spec)
      :indent (xslt-output-spec-indent spec)
      ;; spec:ser-40#XML_INDENT-UNIT “XML Output Method: indent-unit” / spec:ser-40#XML_LINE-ENDING “XML Output Method: line-ending” (X40a)
      :indent-unit (xslt-output-spec-indent-unit spec)
      :line-ending (xslt-output-spec-line-ending spec)
      :include-content-type (xslt-output-spec-include-content-type spec)
      :character-map character-map)))))

(defstruct raw-serialized-result
  "A result that was serialized from the RAW sequence, with no tree
   built — XSLT 3.0 §25.1: \"The default for the build-tree attribute
   depends on the serialization method. For the xml, html, xhtml, and
   text methods the default value is yes. For the json and adaptive
   methods (available only with XPath 3.1) the default value is no.\"
   An xsl:result-document under the JSON output method registers one of
   these (EXEC-RESULT-DOCUMENT); SERIALIZE-RESULT hands its TEXT back
   as is, so every consumer of the result-documents registry keeps one
   door. 2026-09-16, json-serialization arc."
  (text "" :type string))

(defun %json-newline (out depth params)
  "Serialization 3.1 §9.1.4: under indent, a newline and two spaces per
   DEPTH beside the structural token just written; nothing otherwise."
  (when (getf params :indent)
    (terpri out)
    ;; spec:ser-40#JSON_INDENT-UNIT “JSON Output Method: indent-unit”: indent-unit's `effect is analogous to the
    ;; behavior with the XML output method' (X40a)
    (let ((unit (getf params :indent-unit)))
      (if unit
          (loop repeat depth do (write-string unit out))
          (loop repeat (* 2 depth) do (write-char #\Space out))))))

(defvar *json-character-map* nil
  "The character map (a character → replacement table) SERIALIZE-JSON-
   ITEMS is writing under, for %JSON-WRITE-STRING; NIL for none.")

(defvar *json-repertoire* nil
  "What the JSON output method's encoding can represent (DOM::%ENCODING-
   REPERTOIRE, the XML writers' own predicate), bound by SERIALIZE-JSON-
   ITEMS for %JSON-WRITE-STRING; NIL for a Unicode encoding.")

(defvar *json-normalization* nil
  "The normalization-form keyword (DOM::%NORMALIZATION-KEYWORD) the JSON
   output method writes its strings in, bound by SERIALIZE-JSON-ITEMS;
   NIL for none.")

(defvar *json-canonical* nil
  "True while SERIALIZE-JSON-ITEMS writes under spec:ser-40#JSON_CANONICAL “JSON Output Method: canonical”
   canonical (RFC 8785): strings by FN::%JCS-STRING-ESCAPE, numbers as
   doubles by FN:JCS-NUMBER-STRING, an object's properties in
   FN::%JCS-KEY< order (X40a-5).")

(defun %json-write-string (s out)
  "S as a JSON string: Serialization §9 @json-string-escaping, its
   escaping (%JSON-STRING-ESCAPE) between
   double quotation marks — after character mapping, whose output is
   exempt: Serialization 3.1 §9, `Any other character in the input string
   (but not a character produced by character mapping) is a candidate
   for Unicode Normalization if requested by the normalization-form
   parameter, and JSON escaping'. The map was applied to the finished text
   until 2026-09-28, AFTER escaping, so a map of `/' to itself met `\\/'
   (XSLT30TS output-0708). Each unmapped run is normalized
   (*JSON-NORMALIZATION*, QT3 Serialization-json-31) and escaped under the
   encoding's repertoire (*JSON-REPERTOIRE*), astral characters raw where
   the encoding holds them (Serialization-json-33, -57)."
  (write-char #\" out)
  (flet ((run (text)
           (let ((text (if *json-normalization* (cl-xml-vocabularies/text:owned-normalize text *json-normalization*) text)))
             ;; spec:ser-40#serializing-json-items “Serializing Items”: `If the canonical parameter is true,
             ;; then the string is output as specified in [RFC8785]. The
             ;; string is first normalized if requested using the
             ;; normalization-form parameter.' (X40a-5)
             (if *json-canonical*
                 (cl-xml-vocabularies/fn::%jcs-string-escape text)
                 (cl-xml-vocabularies/fn::%json-string-escape
                  text :astral nil :repertoire *json-repertoire*)))))
    (let ((table *json-character-map*))
      (if (null table)
          (write-string (run s) out)
          (let ((start 0))
            (flet ((flush (end)
                     (when (< start end)
                       (write-string (run (subseq s start end)) out))))
              (loop for i from 0 below (length s)
                    for r = (gethash (char s i) table)
                    when r do (flush i) (write-string r out) (setf start (1+ i)))
              (flush (length s)))))))
  (write-char #\" out))

(defun %json-write-seq (v depth out params)
  "A SEQUENCE V (NIL, one item, or a list) as one JSON value, written in
   full — Serialization §9: the empty sequence is null, more than one item
   is SERE0023 (%JSON-SEQ-ACTIONS). The writer's one loop: what an array or
   map still has to write (%JSON-WRITE-ITEM's ACTIONS: a member's sequence
   at its depth, a key, a literal character, a newline at a depth) is a
   stack on the heap, popped in the order the recursion it replaces wrote
   it, so the bytes and every error come out as they did — until internal record of 2026-11-28
   (decision of 2026-11-27) each level of nesting was three frames and 21,172
   nested arrays ended the image."
  (let ((pending (list (list* :seq v depth))))
    (loop while pending
          do (let ((action (pop pending)))
               (case (car action)
                 (:seq (setf pending (nconc (%json-seq-actions (cadr action) (cddr action) out params)
                                            pending)))
                 (:char (write-char (cdr action) out))
                 (:key (%json-write-string (cdr action) out))
                 (:newline (%json-newline out (cdr action) params)))))))

(defun %json-seq-actions (v depth out params)
  "One step of %JSON-WRITE-SEQ: the SEQUENCE V as one JSON value at DEPTH
   — the empty sequence null, more than one item SERE0023 (Serialization
   §9), one item by %JSON-WRITE-ITEM — answering the actions still to
   write, in order. A RANGE (`1 to 10') is a sequence of ten: until
   2026-10-03 it reached the writer as one object and printed \"(1to10)\"
   (QT3 serialize-json-131)."
  ;; any carrier (SEQ:SEQUENCE-CARRIER-P), a lazy sequence as well as a range
  (when (and v (atom v) (cl-xml-vocabularies/sequences:sequence-carrier-p v))
    (setf v (cl-xml-vocabularies/sequences:materialize v)))
  (cond ((null v) (write-string "null" out) nil)
        ((and (consp v) (cdr v))
         (error "err:SERE0023 — JSON output method: a sequence of ~D items ~
                 cannot be serialized as one JSON value" (length v)))
        ((consp v) (%json-write-item (car v) depth out params))
        (t (%json-write-item v depth out params))))

(defun %json-write-array (x depth out params)
  "An array item as a JSON array, each member a sequence (Serialization
   §9): its `[' written, the rest answered as %JSON-WRITE-SEQ's actions, in
   order — each member's comma, newline and sequence, then the closing
   newline and `]'."
  (declare (ignore params))
  (write-char #\[ out)
  (let ((actions '()))
    (loop for m across x for i from 0
          do (when (plusp i) (push (cons :char #\,) actions))
             (push (cons :newline (1+ depth)) actions)
             (push (list* :seq m (1+ depth)) actions))
    (when (plusp (length x)) (push (cons :newline depth) actions))
    (push (cons :char #\]) actions)
    (nreverse actions)))

(defun %json-write-map (x depth out params)
  "A map item as a JSON object (Serialization §9): each key's string value as a JSON
   string, each entry's value as a sequence; SERE0022 when two keys share
   one string value unless :allow-duplicate-names. Its `{' written and its
   keys read here, the rest answered as %JSON-WRITE-SEQ's actions, in
   order."
  (write-char #\{ out)
  (let ((seen (make-hash-table :test 'equal)) (entries '()) (i 0))
    (xm:do-map (k v x)
      (let ((ks (cl-xml-vocabularies/fn::to-xpath-string k)))
        ;; spec:ser-40#serializing-json-items “Serializing Items”: SERE0022 `unless the
        ;; allow-duplicate-names parameter is true and the canonical
        ;; parameter is false' — under canonical, SERIALIZE-JSON-ITEMS has
        ;; already set the parameter aside (X40a-5)
        (when (and (gethash ks seen) (not (getf params :allow-duplicate-names)))
          (error "err:SERE0022 — JSON output method: two keys of the map ~
                  have the same string value ~S (allow-duplicate-names is no, ~
                  or canonical is yes)" ks))
        (setf (gethash ks seen) t)
        (push (cons ks v) entries)))
    (setf entries (nreverse entries))
    ;; spec:ser-40#serializing-json-items “Serializing Items”: the entry order of the map `unless canonical
    ;; is true, in which case map entries must be sorted according to the
    ;; rules of [RFC8785]' (X40a-5)
    (when *json-canonical*
      (setf entries (stable-sort entries #'cl-xml-vocabularies/fn::%jcs-key< :key #'car)))
    ;; the rest as %JSON-WRITE-SEQ's actions, in order (internal record of 2026-11-28)
    (let ((actions '()))
      (loop for (ks . v) in entries
            do (when (plusp i) (push (cons :char #\,) actions))
               (incf i)
               (push (cons :newline (1+ depth)) actions)
               (push (cons :key ks) actions)
               (push (cons :char #\:) actions)
               (push (list* :seq v (1+ depth)) actions))
      (when (plusp i) (push (cons :newline depth) actions))
      (push (cons :char #\}) actions)
      (nreverse actions))))

(defun %json-write-node (x out params)
  "A node as a JSON string of its serialization under the
   :json-node-output-method (xml by default), omit-xml-declaration yes
   and nothing else set (Serialization 3.1 §9, Serialization 3.1 §9.1.17).
   That method normalizes the node as a sequence first, so an attribute or
   namespace node is its refusal: Serialization 3.1 §2, `It is a
   serialization error [err:SENR0001] if an item in S6 is an attribute
   node, a namespace node or a function' (%REFUSE-UNSERIALIZABLE-ITEM; QT3
   Serialization-json-30 — until 2026-10-09 it wrote \"\")."
  (%refuse-unserializable-item x)
  (%json-write-string
   (string-right-trim '(#\Newline)
                      ;; spec:ser-40#serializing-json-items “Serializing Items”: `otherwise (canonical is
                      ;; true) all parameters are inherited by the
                      ;; sub-serialization process' — of which canonical
                      ;; is the one the xml and xhtml methods still read
                      ;; (X40a-5)
                      (serialize-result x (make-xslt-output-spec
                                           :method (or (getf params :json-node-output-method) :xml)
                                           :omit-xml-declaration t
                                           :canonical *json-canonical*)))
   out))

(defun %json-write-atomic (x out)
  "An atomic value (Serialization §9): xs:boolean as true / false; a numeric value as
   a JSON number, SERE0020 for NaN and INF (under 4.0 only when canonical:
   otherwise null, 1e9999, -1e9999); a function item SERE0021;
   anything else as the JSON string of fn:string."
  (let ((u (xt:unwrap x)))
    (cond
      ((or (cl-xml-vocabularies/fn:xpath-function-item-p x) (functionp x))
       (error "err:SERE0021 — JSON output method: a function item cannot be serialized"))
      ((member u '(:true :false))
       (write-string (if (eq u :true) "true" "false") out))
      ;; spec:ser-40#serializing-json-items “Serializing Items”: `An atomic item of type xs:QName in the
      ;; input tree whose namespace part is
      ;; "http://www.w3.org/2005/xpath-functions" and whose local part is
      ;; "null" is serialized to the JSON token null' — `introduced in 4.0',
      ;; with parse-json's null option; 3.1 writes its string (C4c)
      ;; — the QName compared by value, element-to-map's own fn:null
      ((and (eq ck:*language-version* :4.0) (xeval::%e2m-null-p u))
       (write-string "null" out))
      ((xeval::%numeric-value-p x)
       ;; spec:ser-40#serializing-json-items “Serializing Items” gives NaN and the infinities a fallback
       ;; outside canonical JSON — `The value NaN is serialized as the JSON
       ;; token null' and `The values positive and negative infinity are
       ;; serialized as 1e9999 and -1e9999 respectively' — and keeps the
       ;; error under it, `A serialization error occurs for the values NaN,
       ;; INF, and -INF which cannot be represented in canonical JSON'; 3.1
       ;; refuses all three (X41d, 2026-10-17)
       (when (and (member u '(:nan :+inf :-inf))
                  (or *json-canonical* (not (eq ck:*language-version* :4.0))))
         (error "err:SERE0020 — JSON output method: ~A cannot be represented ~
                 as a JSON number" (cl-xml-vocabularies/fn::to-xpath-string x)))
       (write-string (case u
                       (:nan "null")
                       (:+inf "1e9999")
                       (:-inf "-1e9999")
                       (t
                        (if *json-canonical*
                            ;; spec:ser-40#serializing-json-items “Serializing Items”: `If the canonical
                            ;; parameter is true, then the value is cast to type
                            ;; xs:double and the result is serialized according
                            ;; to the rules of [RFC8785]' (X40a-5)
                            ;; a rational cast by the engine's rounding, INF past
                            ;; the range (internal record of 2026-12-08)
                            (let ((d (handler-case (cl-xml-vocabularies/xnum:promote-to-float u 'double-float)
                                       (arithmetic-error () :+inf))))
                              (when (or (keywordp d) (host:float-infinity-p d) (host:float-nan-p d))
                                (error "err:SERE0020 — canonical JSON: ~A is not representable ~
                                        as a double" (cl-xml-vocabularies/fn::to-xpath-string x)))
                              (cl-xml-vocabularies/fn::jcs-number-string d))
                            (cl-xml-vocabularies/fn::to-xpath-string x))))
                     out))
      (t (%json-write-string (cl-xml-vocabularies/fn::to-xpath-string x) out)))))

(defun %json-write-item (x depth out params)
  "One item as a JSON value — the dispatch of Serialization §9's list: array, map,
   node, atomic (function items are refused in %JSON-WRITE-ATOMIC). One
   step of %JSON-WRITE-SEQ: answers the actions an array or map still has
   to write, in order; NIL once a node or atomic value is written."
  (cond
    ((and (vectorp x) (not (stringp x))) (%json-write-array x depth out params))
    ((xm:xdm-map-p x) (%json-write-map x depth out params))
    ((nav:node-p x) (%json-write-node x out params) nil)
    (t (%json-write-atomic x out) nil)))

(defun serialize-json-items (items params)
  "Serialization 3.1 §9, the JSON output method, over the raw sequence
   ITEMS (a list). PARAMS is the serializer's keyword plist:
   :json-node-output-method (default :xml), :allow-duplicate-names,
   :indent.

   The section's rules, in its order and its words, one function each
   below this one:
   - an array item \"is serialized to a JSON array by outputting the
     serialized JSON value of each member\", a member being a SEQUENCE
     (%JSON-WRITE-ARRAY; empty → null, one item → its value, more →
     SERE0023 — %JSON-WRITE-SEQ);
   - a map item \"to a JSON object by outputting, for each key/value
     pair, the string value of the key to a JSON string, followed by
     the serialized JSON value of the entry\"; \"If any two keys of the
     map item have the same string value, serialization error
     [err:SERE0022] is raised, unless the allow-duplicate-names
     parameter has one of the values yes, true or 1\" (%JSON-WRITE-MAP);
   - a node \"to a JSON string by outputting the result of serializing
     the node using the method specified by the json-node-output-method
     parameter. The node is serialized with the serialization parameter
     omit-xml-declaration set to yes and with no other serialization
     parameters set\" (%JSON-WRITE-NODE);
   - a numeric atomic value \"to a JSON number … If the numeric value
     cannot be represented in the JSON grammar (such as Infinity or NaN),
     then the serializer MUST signal a serialization error
     [err:SERE0020]\" — the XPath lexical form is a JSON number for
     every finite value (`1.0E20' included); xs:boolean to the tokens
     true / false; \"any other type is serialized to a JSON string by
     outputting the result of applying the fn:string function to the
     item\" (%JSON-WRITE-ATOMIC);
   - \"An empty sequence in the data model instance is serialized to the
     JSON token null. A sequence of length greater than one … will
     result in a serialization error [err:SERE0023]. Any item … of type
     not specified in the above list will result in a serialization
     error [err:SERE0021]\" — a function item.
   JSON escaping is %JSON-STRING-ESCAPE's (quotation mark, backspace,
   form-feed, newline, return, tab, reverse solidus, solidus; other
   1–31 and 127–159 as \\uHHHH). Serialization 3.1 §9.1.4: under indent the serializer
   MAY add whitespace beside structural tokens — one entry per line,
   two spaces per depth (%JSON-NEWLINE) — and without it MUST add none.

   Written 2026-09-16 (json-serialization arc): fn:serialize's string
   door reached TO-XPATH-STRING for a map and raised FOTY0013 (XSLT30TS
   hof-071/072, maps-017), and xsl:output method=\"json\" was read as
   xml."
  ;; spec:ser-40#JSON_CANONICAL “JSON Output Method: canonical”: under canonical `All other parameters except
  ;; normalization-form, media-type, json-lines, and json-node-output-method
  ;; are ignored' (X40a-5)
  (when (getf params :canonical)
    (setf params (list :canonical t
                       :normalization-form (getf params :normalization-form)
                       :json-lines (getf params :json-lines)
                       :json-node-output-method (getf params :json-node-output-method)
                       :escape-solidus nil)))
  (let ((*json-canonical* (getf params :canonical))
        (*json-character-map* (getf params :character-map))
        ;; spec:ser-40#JSON_ESCAPE-SOLIDUS “JSON Output Method: escape-solidus” (X40a-3): the one switch every JSON
        ;; string escape reads
        (cl-xml-vocabularies/fn::*json-escape-solidus* (getf params :escape-solidus t))
        (*json-repertoire* (cl-xml-vocabularies/dom::%encoding-repertoire (getf params :encoding)))
        ;; the one door, told the method: fully-normalized is the xml
        ;; method's, SESU0011 here (internal record of 2026-10-30)
        (*json-normalization* (cl-xml-vocabularies/dom::%normalization-keyword
                               (getf params :normalization-form) :json)))
    ;; spec:ser-40#JSON_LINE-ENDING “JSON Output Method: line-ending”: `Newlines within JSON strings will have
    ;; been escaped (as \\n) before line endings are adjusted' (X40a)
    (if (getf params :json-lines)
        ;; spec:ser-40#id-json-lines “JSON Lines” (X40a-4): "each item in the input value
        ;; is serialized indepedently as a JSON text, and the resulting
        ;; serializations are then concatenated using a single U+000A
        ;; (NEWLINE) character as a separator"; under indent an item "must
        ;; not include U+000A (NEWLINE) or U+000D (CARRIAGE RETURN)
        ;; characters" — so each item is written unindented; "The
        ;; serializer must not output any U+000D (CARRIAGE RETURN)
        ;; characters", so line-ending does not apply; the empty sequence
        ;; is "a zero-length string".
        (let ((item-params (list* :indent nil params)))
          (with-output-to-string (out)
            (loop for (item . more) on items
                  do (%json-write-seq (list item) 0 out item-params)
                     (when more (write-char #\Newline out)))))
        (cl-xml-vocabularies/dom::%line-ended
         (with-output-to-string (out)
           (%json-write-seq items 0 out params))
         (getf params :line-ending)))))

(defun json-raw-output-p (spec)
  "Does OUTPUT-SPEC ask for the RAW result under the JSON output method?
   XSLT 3.0 §25.1: build-tree's default \"for the json and adaptive
   methods … is no\"; an explicit build-tree=\"yes\" builds a tree, which
   Serialization §9 then serializes as one JSON string (the node rule). SPEC may be
   NIL (no xsl:output — the xml method)."
  (and spec
       (member (xslt-output-spec-method spec) '(:json :adaptive))
       (not (eq (xslt-output-spec-build-tree spec) :yes))))

(defparameter +adaptive-prefixed-namespaces+
  (mapcar (lambda (binding) (cons (cdr binding) (car binding)))
          (cl-xml-vocabularies/dom:standard-namespaces :adaptive))
  "Serialization 3.1 §10: a function item's name `is output as a lexical
   QName using the conventional prefix fn, math, map, array, or xs' when
   in one of these namespaces; any other as `Q{uri}local'. (URI . PREFIX)
   for the :adaptive rows of DOM's one table of standard namespaces
   (internal record of 2026-11-05 S4), in the table's order: xs, fn, math, map, array. Written
   by hand in the sentence's order until then; its one reader,
   %ADAPTIVE-FUNCTION-NAME, looks a URI up, and the table holds each URI
   once, so the order was no content.")

(defun %adaptive-function-name (name)
  "NAME — `Q{uri}local' as function items carry it — in Serialization 3.1 §10's spelling."
  (when (cl-xml-vocabularies/fn::xpath-qname-p name)   ; a stylesheet function's
    (setf name (format nil "Q{~a}~a"                   ; name (EVAL-NAMED-FN-REF)
                       (cl-xml-vocabularies/fn:xpath-qname-namespace name)
                       (cl-xml-vocabularies/fn::xpath-qname-local-name name))))
  (cond
    ((null name) "(anonymous-function)")
    ((and (> (length name) 2) (string= "Q{" name :end2 2))
     (let* ((close (position #\} name))
            (uri (subseq name 2 close))
            (local (subseq name (1+ close)))
            (prefix (cdr (assoc uri +adaptive-prefixed-namespaces+ :test #'string=))))
       (if prefix (format nil "~a:~a" prefix local) name)))
    (t name)))

(defun %adaptive-quoted (string table)
  "Serialization 3.1 §10: `enclosing the value in double quotation marks and doubling any
   quotes within the value' — then the character map, which Serialization 3.1 §10 applies
   `to any value represented as a string enclosed in quotation marks'."
  (map-characters
   (with-output-to-string (out)
     (write-char #\" out)
     (loop for c across string
           do (write-char c out)
              (when (char= c #\") (write-char c out)))
     (write-char #\" out))
   table))

(defun %adaptive-primitive (x)
  "The primitive type the atomic value X's type reduces to, an ATYPE of
   the atomic-type spine, or NIL when the spine does not know it. A
   value of a schema's own type carries its built-in ancestor's keyword
   (XT:TYPED-VALUE), so it answers as that ancestor does."
  (let ((a (cl-xml-vocabularies/atomic-types:keyword->atype (xt:xpath-type-of x))))
    (and a (cl-xml-vocabularies/atomic-types:atype-primitive a))))

(defun %adaptive-write-qname-40 (q out)
  "The xs:QName Q by spec:ser-40#adaptive-output “Adaptive Output Method”: `serialized with a # character,
   followed by: if the name is in no namespace, the local name …; if the
   name is in one of the namespaces listed below, the corresponding
   conventional prefix, a colon, and the local name' — array, fn, map,
   math, xs, +ADAPTIVE-PREFIXED-NAMESPACES+'s five — and otherwise `the
   URI-qualified name' (C4d, 2026-10-19). An xs:NOTATION keeps Q{uri}local."
  (let ((ns (cl-xml-vocabularies/fn:xpath-qname-namespace q))
        (local (cl-xml-vocabularies/fn::xpath-qname-local-name q)))
    (write-char #\# out)
    (write-string (if (zerop (length ns)) local (%adaptive-function-name q)) out)))

(defun %adaptive-write-atomic (x out table)
  "An atomic value by Serialization 3.1 §10's list, chosen by the
   PRIMITIVE type X's type reduces to (%ADAPTIVE-PRIMITIVE): booleans as
   true() / false(); strings, untypedAtomic and anyURI quoted; `An
   instance of xs:integer or xs:decimal is serialized by converting the
   value to a string using the fn:string function'; doubles by
   format-number's `0.0##########################e0'; `An instance of
   xs:QName or xs:NOTATION is serialized as a URI-qualified name (that
   is, in the form Q{uri}local)'; and `An atomic value of any other type
   is serialized using the syntax of a constructor function:
   xs:TYPE(\"VAL\") where TYPE is the name of the primitive type, and VAL
   is the result of applying the fn:string() function' — an xs:float
   among them, which is not an xs:double."
  (let ((primitive (%adaptive-primitive x))
        (u (xt:unwrap x)))
    (when (and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
               (eq (xt:xpath-type-of x) :datetimestamp))
      (cl-xml-vocabularies/dom:note-conformance :adaptive-datetimestamp))
    (flet ((lexical () (cl-xml-vocabularies/fn::to-xpath-string x))
           (constructor (value)
             (format out "xs:~a(~a)" (cl-xml-vocabularies/atomic-types:atype-name primitive)
                     (%adaptive-quoted value nil))))
      (case (and primitive (cl-xml-vocabularies/atomic-types:atype-keyword primitive))
        (:boolean (format out "~a()" (lexical)))
        ((:string :untypedatomic :anyuri)
         (write-string (%adaptive-quoted (lexical) table) out))
        (:decimal (write-string (lexical) out))
        (:double
         ;; an infinity or NaN is no float here, and fn:string spells it
         ;; as Serialization 3.1 §10's decimal format does: infinity `The
         ;; string "INF"', NaN `The string "NaN"' — where the default
         ;; format FORMAT-NUMBER uses would write Infinity
         (write-string (if (floatp u)
                           (cl-xml-vocabularies/fn::to-xpath-string
                            (fn-ns:|format-number| x "0.0##########################e0"))
                           (lexical))
                       out))
        ((:qname :notation)
         (cond ((not (cl-xml-vocabularies/fn::xpath-qname-p u)) (write-string (lexical) out))
               ((and (eq ck:*language-version* :4.0)
                     (eq (cl-xml-vocabularies/atomic-types:atype-keyword primitive) :qname))
                (%adaptive-write-qname-40 u out))
               (t (format out "Q{~@[~a~]}~a" (cl-xml-vocabularies/fn:xpath-qname-namespace u)
                          (cl-xml-vocabularies/fn::xpath-qname-local-name u)))))
        ((nil) (write-string (%adaptive-quoted (lexical) table) out))
        (t (constructor (lexical)))))))

(defvar *adaptive-omit-declaration* nil
  "Bound by SERIALIZE-ADAPTIVE-ITEMS: the omit-xml-declaration parameter
   a node delegated to the XML output method serializes under
   (Serialization 3.1 §10.1.6).")

(defun %adaptive-write-node (x out table)
  "A node by the XML output method (Serialization 3.1 §10) with the character map applied
   (a); an attribute or namespace node `as if it had a containing
   element node' — name=\"value\"."
  (case (nav:node-type x)
    ((:attribute :namespace)
     ;; the value as the XML output method writes an attribute's
     (format out "~a=\"~a\""
             (if (eq (nav:node-type x) :attribute)
                 (nav:qualified-name x)
                 (format nil "xmlns~@[:~a~]" (let ((n (nav:local-name x))) (and n (plusp (length n)) n))))
             (nav:xml-attribute-value-text (nav:string-value x) table)))
    (t (write-string
        (string-right-trim '(#\Newline)
                           ;; Serialization 3.1 §10.1.6: `If these parameters
                           ;; call for an XML declaration to be serialized,
                           ;; then an XML declaration is to be output each
                           ;; time the Adaptive output method delegates the
                           ;; serialization of a node to the XML output
                           ;; method' — omit-xml-declaration is the spec's.
                           (serialize-result x (make-xslt-output-spec
                                                :method :xml
                                                :omit-xml-declaration *adaptive-omit-declaration*
                                                :character-map-entries
                                                (and table (loop for k being the hash-keys of table
                                                                   using (hash-value v)
                                                                 collect (cons k v))))))
        out))))

(defun %adaptive-write-seq (v out table)
  "A member or entry value — `(item,item, ...)', the parentheses
   optional for a singleton (Serialization 3.1 §10). V may be any sequence
   carrier (SEQ:SEQUENCE-CARRIER-P): a member `1 to 3' was written as one
   string, `[\"(1 to 3)\"]', until 2026-10-08. One step of
   %ADAPTIVE-WRITE-ITEM's loop: what is not written here is answered as
   its actions, in order."
  (declare (ignore table))
  (let ((items (if (cl-xml-vocabularies/sequences:sequence-carrier-p v)
                   (cl-xml-vocabularies/sequences:materialize v)
                   (list v))))
    (cond ((null items) (write-string "()" out) nil)
          ((null (cdr items)) (list (cons :item (car items))))
          (t (write-char #\( out)
             (let ((actions '()))
               (loop for i in items for k from 0
                     do (when (plusp k) (push (cons :char #\,) actions))
                        (push (cons :item i) actions))
               (push (cons :char #\)) actions)
               (nreverse actions))))))

(defun %adaptive-write-jnode (x out table)
  "A JNode by spec:ser-40#adaptive-output “Adaptive Output Method”: \"If the jkey
   property is absent (that is, for a parentless JNode), in the format
   jtree(V) where V is the adaptive serialization of the value of its
   jvalue property\"; otherwise \"in the format jnode(K: V) where K is the
   adaptive serialization of the value of its jkey property\" — written
   `jnode(\"a\":[4,5])', no space, as that section's own example prints it.
   One step of %ADAPTIVE-WRITE-ITEM's loop: the value and the closing
   parenthesis answered as its actions."
  (declare (ignore table))
  (cond ((nav:jnode-root-p x)
         (write-string "jtree(" out)
         (list (cons :seq (nav:jnode-value x)) (cons :char #\))))
        (t
         (write-string "jnode(" out)
         (list (cons :atomic (nav:jnode-key x)) (cons :char #\:)
               (cons :seq (nav:jnode-value x)) (cons :char #\))))))

(defun %adaptive-item-actions (x out table)
  "One item by Serialization 3.1 §10: array `[m,m]', map `map{k:v,k:v}' (4.0: `{k:v,k:v}'), function item
   `name#A', node, atomic. One step of %ADAPTIVE-WRITE-ITEM's loop: an
   array's or map's opening written, the rest answered as its actions, in
   order; NIL once anything else is written."
  (cond
    ((and (vectorp x) (not (stringp x)))
     (write-char #\[ out)
     (let ((actions '()))
       (loop for m across x for k from 0
             do (when (plusp k) (push (cons :char #\,) actions))
                (push (cons :seq m) actions))
       (push (cons :char #\]) actions)
       (nreverse actions)))
    ((xm:xdm-map-p x)
     ;; spec:ser-40#adaptive-output “Adaptive Output Method”: `the syntax of a MapConstructor without the
     ;; optional map keyword, that is in the format {key:value, key:value,
     ;; ...}'; 3.1's §10 writes map{…} (C4d)
     (write-string (if (eq ck:*language-version* :4.0) "{" "map{") out)
     (let ((k 0) (actions '()))
       (xm:do-map (key v x)
         (when (plusp k) (push (cons :char #\,) actions))
         (incf k)
         (push (cons :atomic key) actions)
         (push (cons :char #\:) actions)
         (push (cons :seq v) actions))
       (push (cons :char #\}) actions)
       (nreverse actions)))
    ((cl-xml-vocabularies/fn:xpath-function-item-p x)
     (format out "~a#~d"
             (%adaptive-function-name (cl-xml-vocabularies/fn::xpath-function-item-name x))
             (cl-xml-vocabularies/fn::xpath-function-item-arity x))
     nil)
    ((nav:node-p x) (%adaptive-write-node x out table) nil)
    ;; a GNode that is not an XNode: a JNode (NAV:GNODE-P, the design's
    ;; one door; 2026-10-14)
    ((nav:gnode-p x t) (%adaptive-write-jnode x out table))
    (t (%adaptive-write-atomic x out table) nil)))

(defun %adaptive-write-item (x out table)
  "One item by Serialization 3.1 §10, written in full
   (%ADAPTIVE-ITEM-ACTIONS a step). The writer's one loop: what an array, map, sequence or
   JNode still has to write (an item, a sequence, a key, a literal
   character) is a stack on the heap, popped in the order the recursion it
   replaces wrote it — until internal record of 2026-11-28 (decision of 2026-11-27) each level of
   nesting was a frame or two and 21,172 nested arrays ended the image."
  (let ((pending (list (cons :item x))))
    (loop while pending
          do (let ((action (pop pending)))
               (setf pending
                     (nconc (case (car action)
                              (:item (%adaptive-item-actions (cdr action) out table))
                              (:seq (%adaptive-write-seq (cdr action) out table))
                              (:atomic (%adaptive-write-atomic (cdr action) out table) nil)
                              (:char (write-char (cdr action) out) nil))
                            pending))))))

(defun serialize-adaptive-items (items params)
  "Serialization 3.1 §10, the Adaptive output method: `Sequence
   normalization is not performed for this output method. Each item in
   the supplied sequence is serialized individually … with an
   occurrence of the chosen item-separator between successive items'
   — a newline unless :item-separator says otherwise (Serialization 3.1 §10.1.15).
   PARAMS: :item-separator, :character-map."
  (let ((sep (or (getf params :item-separator) (string #\Newline)))
        (table (getf params :character-map))
        (*adaptive-omit-declaration* (getf params :omit-xml-declaration)))
    ;; spec:ser-40#ADAPTIVE_LINE-ENDING “Adaptive Output Method: line-ending” line-ending, over the whole output — the
    ;; item separator's newline included (X40a)
    (cl-xml-vocabularies/dom::%line-ended
     (with-output-to-string (out)
       (loop for x in items for k from 0
             do (when (plusp k) (write-string sep out))
                (%adaptive-write-item x out table)))
     (getf params :line-ending))))

(defun %csv-character (name value default)
  "The one character the CSV parameter NAME stands for — VALUE as written,
   DEFAULT when absent. spec:ser-40#CSV_SEPARATOR “CSV Output Method: csv-separator” CSV Output Method:
   csv-separator (and spec:ser-40#CSV_QUOTE-CHARACTER “CSV Output Method: csv-quote-character” csv-quote-character in the
   same words), draft of 13 October 2026: `A serialization error
   [err:SEPM0016] occurs if the value is U+000A (NEWLINE) or U+000D
   (CARRIAGE RETURN), if it is not a string consisting of exactly one
   character, or if it is the same character as the effective value of
   the' other — that last judged by the caller, which holds both.

   Wrong before 2026-10-19 (afl-i82 I2): cited the earlier draft's section
   numbers (10.2.1 and 10.2.2), which the 13 October draft moved to the
   two cited above, and admitted U+000D,
   which that draft added to the refusal."
  (cond ((null value) default)
        ((and (= 1 (length value))
              (not (member (char value 0) '(#\Newline #\Return))))
         (char value 0))
        (t (xslt-error "SEPM0016 — ~A=~S is not one character other than a newline or carriage return (spec:ser-40#CSV_SEPARATOR “CSV Output Method: csv-separator”)"
                       name value))))

(defun %csv-not-a-structure (fmt &rest args)
  "spec:ser-40#input-to-csv-serialization “Input to CSV Serialization”'s
   refusal: `A serialization error occurs if this cast fails: [err:SERE0025]'."
  (error "err:SERE0025 — CSV output method: ~?" fmt args))

(defun %csv-records (items header)
  "The output rows of ITEMS, the raw value, `Sequence normalization is not
   performed for this output method': each a list of atomic items, the header
   row first. spec:ser-40#input-to-csv-serialization “Input to CSV
   Serialization”: the input is cast, and `A serialization error occurs if this
   cast fails: [err:SERE0025]' (EVAL::CSV-INPUT, the cast).
   spec:ser-40#serializing-csv “Serializing a CSV Structure”: `If the csv-header
   parameter is true, and the input is a map with a non-empty columns entry,
   then a header row is written first'.
   Until internal record of 2026-12-04 (2026-12-04) an earlier draft's rules: a member that is no
   atomic item, a map with no rows entry and a HEADER with no columns entry
   were each SERE0025."
  (multiple-value-bind (rows columns)
      (handler-case (cl-xml-vocabularies/eval::csv-input items)
        (cl-xml-vocabularies/eval:xpath-evaluation-error (c)
          (%csv-not-a-structure "the input cannot be cast to rows of atomic items (~A)" c)))
    (if (and header columns)
        (cons columns rows)
        rows)))

(defun %csv-field-runs (s table nf)
  "S as ((:RAW . TEXT) | (:MAPPED . REPLACEMENT) …) in order: each character
   the character map TABLE maps is its own :MAPPED run, and every :RAW run
   is normalized to NF when NF is given (spec:ser-40#serializing-csv “Serializing a CSV Structure”: `but not
   a character produced by character mapping')."
  (let ((acc '()) (start 0))
    (flet ((raw (end)
             (when (< start end)
               (let ((text (subseq s start end)))
                 (push (cons :raw (if nf (cl-xml-vocabularies/text:owned-normalize text nf) text)) acc)))))
      (loop for i from 0 below (length s)
            for r = (and table (gethash (char s i) table))
            when r do (raw i) (push (cons :mapped r) acc) (setf start (1+ i)))
      (raw (length s)))
    (nreverse acc)))

(defun %csv-write-raw (text out qchar eol)
  "A field's unmapped TEXT onto OUT: each line ending — CR, LF or CR LF —
   as EOL, and when QCHAR (the quote character of a quoted field) each
   QCHAR doubled (spec:ser-40#serializing-csv “Serializing a CSV Structure”)."
  (let ((i 0) (n (length text)))
    (loop while (< i n)
          do (let ((c (char text i)))
               (cond ((char= c #\Return)
                      (write-string eol out)
                      (when (and (< (1+ i) n) (char= (char text (1+ i)) #\Newline)) (incf i)))
                     ((char= c #\Newline) (write-string eol out))
                     ((and qchar (char= c qchar)) (write-char c out) (write-char c out))
                     (t (write-char c out))))
             (incf i))))

(defun %csv-write-field (s out sep qchar eol table nf)
  "The string S as one field, onto OUT. spec:ser-40#serializing-csv “Serializing a CSV Structure”: a
   character the character map TABLE maps is replaced by its string, which
   nothing else touches; `Any other character … is a candidate for Unicode
   Normalization' (NF, a DOM::%NORMALIZATION-KEYWORD or NIL); `the field
   requires quoting if it contains the separator character, the quote
   character, a U+000A (NEWLINE) character, or a U+000D (CARRIAGE RETURN)
   character; and any line ending … is replaced by the same string that
   separates records' (EOL); quoted, `each occurrence of the quote
   character (but not one produced by character mapping) is doubled, and
   the resulting field is enclosed in' QCHAR."
  (let* ((runs (%csv-field-runs s table nf))
         (quoted (loop for (kind . text) in runs
                       thereis (and (eq kind :raw)
                                    (find-if (lambda (c) (member c (list sep qchar #\Newline #\Return))) text)))))
    (when quoted (write-char qchar out))
    (loop for (kind . text) in runs
          do (if (eq kind :mapped)
                 (write-string text out)
                 (%csv-write-raw text out (and quoted qchar) eol)))
    (when quoted (write-char qchar out))))

(defun serialize-csv-items (items spec &optional stylesheet)
  "spec:ser-40#csv-output “CSV Output Method” — ITEMS, the raw value, under
   SPEC: `The output consists of a sequence of records, one for each row,
   separated by the string supplied in the line-ending parameter. This
   string is also written after the final record. If the parameter is
   absent, the string used is implementation-defined' — here U+000A, the
   line end fn:parse-csv itself normalizes to. Fields are joined by
   csv-separator (default `,'), quoted by csv-quote-character (default
   `\"'), SEPM0016 when the two are one character (
   spec:ser-40#CSV_SEPARATOR “CSV Output Method: csv-separator”); csv-header writes a map's columns first (%CSV-RECORDS); each
   field `is derived from the string value of the corresponding item' with
   the character map and normalization-form applied (%CSV-WRITE-FIELD).
   Added 2026-10-18 (afl-q5 Q5C): until then `method=\"csv\"' was read as
   the xml method and a sequence of arrays was SENR0001."
  (let* ((sep (%csv-character "csv-separator" (xslt-output-spec-csv-separator spec) #\,))
         (qchar (%csv-character "csv-quote-character" (xslt-output-spec-csv-quote-character spec) #\"))
         (eol (or (xslt-output-spec-line-ending spec) (string #\Newline)))
         (table (getf (json-params-from-spec spec stylesheet) :character-map))
         (nf (cl-xml-vocabularies/dom::%normalization-keyword (xslt-output-spec-normalization-form spec) :csv)))
    (when (char= sep qchar)
      (xslt-error "SEPM0016 — csv-separator and csv-quote-character are both ~S (spec:ser-40#CSV_SEPARATOR “CSV Output Method: csv-separator”)" sep))
    (with-output-to-string (out)
      (dolist (record (%csv-records items (xslt-output-spec-csv-header spec)))
        (loop for (field . more) on record
              do (%csv-write-field (cl-xml-vocabularies/fn::to-xpath-string field) out sep qchar eol table nf)
                 (when more (write-char sep out)))
        (write-string eol out)))))

(defun serialize-raw-items (items spec &optional stylesheet)
  "The raw sequence ITEMS under SPEC's method — json (Serialization §9), adaptive
   (Serialization 3.1 §10) or, under 4.0, csv (spec:ser-40#csv-output “CSV Output Method”) — the one
   dispatch the raw doors share (fn:serialize's csv since afl-q5 Q5C, 2026-10-18)."
  (if (csv-output-method-p (xslt-output-spec-method spec))
      (serialize-csv-items items spec stylesheet)
      (let ((params (json-params-from-spec spec stylesheet)))
        (if (eq (xslt-output-spec-method spec) :adaptive)
            (serialize-adaptive-items
             items (list* :item-separator (xslt-output-spec-item-separator spec)
                          :omit-xml-declaration (xslt-output-spec-omit-xml-declaration spec)
                          params))
            (serialize-json-items items params)))))

(defun json-params-from-spec (spec &optional stylesheet)
  "The keyword plist SERIALIZE-JSON-ITEMS reads, from an xslt-output-spec
   — with the character map (Serialization 3.1 §9.1.11: use-character-
   maps applies to the JSON output method) resolved from the spec's
   names through STYLESHEET and its inline entries (2026-09-16)."
  (let ((names (xslt-output-spec-use-character-maps spec))
        (entries (xslt-output-spec-character-map-entries spec))
        ;; an output definition's maps are its OWNER package's
        (stylesheet (or (xslt-output-spec-owner spec) stylesheet)))
    (list :indent (xslt-output-spec-indent spec)
          ;; spec:ser-40#JSON_INDENT-UNIT “JSON Output Method: indent-unit” / spec:ser-40#JSON_LINE-ENDING “JSON Output Method: line-ending” (X40a)
          :indent-unit (xslt-output-spec-indent-unit spec)
          :line-ending (xslt-output-spec-line-ending spec)
          ;; spec:ser-40#JSON_ESCAPE-SOLIDUS “JSON Output Method: escape-solidus” (X40a-3)
          :escape-solidus (xslt-output-spec-escape-solidus spec)
          ;; spec:ser-40#id-json-lines “JSON Lines” (X40a-4)
          :json-lines (xslt-output-spec-json-lines spec)
          ;; spec:ser-40#JSON_CANONICAL “JSON Output Method: canonical” (X40a-5)
          :canonical (xslt-output-spec-canonical spec)
          :json-node-output-method (xslt-output-spec-json-node-output-method spec)
          :allow-duplicate-names (xslt-output-spec-allow-duplicate-names spec)
          ;; §9: escaping under the encoding, strings in the normalization form
          :encoding (xslt-output-spec-encoding spec)
          :normalization-form (xslt-output-spec-normalization-form spec)
          :character-map (and (or (and names stylesheet) entries)
                              (resolve-character-maps (and stylesheet names)
                                                      stylesheet entries)))))

(defun map-characters (string table)
  "STRING with TABLE (character → replacement string, RESOLVE-CHARACTER-
   MAPS's shape) applied to every character; STRING itself when TABLE is
   NIL. Serialization 3.1 §11: the replacement is emitted as it is."
  (if (null table)
      string
      (with-output-to-string (out)
        (loop for c across string
              for r = (gethash c table)
              do (if r (write-string r out) (write-char c out))))))

(defun json-raw-result-from-sink (sink spec &optional stylesheet)
  "The principal result of a transform whose output method is json with
   build-tree no: the SEQUENCE-SINK's items serialized by
   SERIALIZE-JSON-ITEMS under SPEC, as a RAW-SERIALIZED-RESULT."
  (make-raw-serialized-result
   :text (serialize-raw-items (nav:item-sink-value sink) spec stylesheet)))

(defun xsl-trim (s)
  "Whitespace-normalise an attribute value for keyword comparison.

   These attributes are typed, and every one of the types derives
   from xs:token — so `inherit-namespaces=\"   yes  \"` is `yes`, and
   copy-0609 tests exactly that. Moved here from compiler.lisp on
   2026-09-16 so the run-time output-definition parser
   (OUTPUT-SPEC-FROM-READER) can read it without a forward reference."
  (when s (string-trim '(#\Space #\Tab #\Newline #\Return #\Linefeed) s)))

(defun xsl-yes-p (s)
  "XSLT boolean-attribute truthiness: `yes` / `true` / `1` → T.
   spec:xslt-30#notation (implements) “One of the strings \"yes\", \"true\", or \"1\" to indicate the value true, or one of the strings \"no\", \"false\", or \"0\" to indicate the value false”
   The one reader for xsl:param/@tunnel, @required and
   xsl:with-param/@tunnel too (2026-09-07): six sites had their own
   `(equal … \"yes\")', and `tunnel=\"true\"' compiled to an ordinary
   parameter. Moved here from compiler.lisp with XSL-TRIM (2026-09-16)."
  (let ((s (xsl-trim s)))
    (and s (member s '("yes" "true" "1") :test #'equal) t)))

(defun %serialization-boolean (name value)
  "VALUE (a serialization parameter's string) as the boolean the
   parameter table's `A boolean value, true or false' asks for —
   XSL-YES-P's notation, \"no\" / \"false\" / \"0\" for false — or
   SEPM0016 for anything else (`if a parameter value is invalid for the
   given parameter'). The one reader for every 4.0 boolean parameter
   (indent-attributes, escape-solidus, json-lines, canonical; X40a,
   2026-10-16), whichever door the output definition came through."
  (cond ((xsl-yes-p value) t)
        ((member (xsl-trim value) '("no" "false" "0") :test #'equal) nil)
        (t (xslt-error "SEPM0016 — ~A=~S is not a boolean" name value))))

(defun split-whitespace (s)
  "S split on runs of XML whitespace, empty tokens dropped. Moved here
   from compiler.lisp with XSL-TRIM (2026-09-16)."
  (loop with len = (length s)
        with i = 0
        while (< i len)
        ;; skip whitespace
        do (loop while (and (< i len)
                            (member (char s i)
                                    '(#\Space #\Tab #\Newline #\Return)))
                 do (incf i))
        while (< i len)
        collect (let ((start i))
                  (loop while (and (< i len)
                                   (not (member (char s i)
                                                '(#\Space #\Tab
                                                  #\Newline #\Return))))
                        do (incf i))
                  (subseq s start i))))

(defun csv-output-method-p (method)
  "Is METHOD, an output-spec method keyword, spec:ser-40#csv-output “CSV Output Method”'s CSV
   Output Method in the language version in force? The ONE version gate
   for the method (afl-q5 Q5C, 2026-10-18): a 3.1 host has no csv method —
   OUTPUT-METHOD-KEYWORD reads the name as :XML there, and fn:serialize's
   map form, which interns whatever it is given, reaches the 3.1
   serializer exactly as before."
  (and (eq method :csv)
       (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)))

(defun output-method-keyword (m)
  "A method attribute's value as the output-spec keyword: Serialization
   3.1 §3's xml / html / xhtml / text / json. Anything else — an
   implementation-defined EQName method — reads as :xml, as it always
   has. A method in no namespace may be written as an EQName: Serialization
   3.1 §3.1's method-type admits `Q\\{\\s*\\}(html|text|xml|xhtml|json|
   adaptive)', `Q{}xml' being xml (QT3 K2-Serialization-29)."
  (let ((m (xsl-trim m)))
    (when (and (> (length m) 2) (string= "Q{" m :end2 2))
      (let ((close (position #\} m)))
        (when (and close (every (lambda (c) (member c '(#\Space #\Tab #\Return #\Newline)))
                                (subseq m 2 close)))
          (setf m (subseq m (1+ close))))))
    (cond ((equal m "xml")   :xml)
          ((equal m "html")  :html)
          ((equal m "xhtml") :xhtml)
          ((equal m "text")  :text)
          ((equal m "json")  :json)
          ((equal m "adaptive") :adaptive)
          ;; spec:ser-40#csv-output “CSV Output Method”, under the 4.0 switch
          ;; only (CSV-OUTPUT-METHOD-P); below it `csv' reads as every other
          ;; unknown method does (afl-q5 Q5C, 2026-10-18)
          ((and (equal m "csv") (csv-output-method-p :csv)) :csv)
          (t :xml))))

(defun %read-json-output-attributes (reader spec)
  "The JSON output method's parameters — Serialization 3.1 §9.1.17
   json-node-output-method, Serialization 3.1 §9.1.16
   allow-duplicate-names — and XSLT 3.0 §25.1's build-tree, read into
   SPEC when READER (a serialization attribute's local name → its
   string, or NIL) supplies them. Its own function (2026-09-16) so
   OUTPUT-SPEC-FROM-READER stays under the CC ratchet's band."
  (let ((jm (funcall reader "json-node-output-method")))
    (when jm (setf (xslt-output-spec-json-node-output-method spec)
                   (intern (string-upcase (xsl-trim jm)) :keyword))))
  (let ((ad (funcall reader "allow-duplicate-names")))
    (when ad (setf (xslt-output-spec-allow-duplicate-names spec) (xsl-yes-p ad))))
  (let ((bt (funcall reader "build-tree")))
    (when bt (setf (xslt-output-spec-build-tree spec) (if (xsl-yes-p bt) :yes :no))))
  ;; spec:ser-40#JSON_ESCAPE-SOLIDUS “JSON Output Method: escape-solidus” escape-solidus, `A boolean value, true or
  ;; false' (X40a-3)
  (let ((es (funcall reader "escape-solidus")))
    (when es
      (setf (xslt-output-spec-escape-solidus spec) (%serialization-boolean "escape-solidus" es))))
  ;; spec:ser-40#JSON_JSON-LINES “JSON Output Method: json-lines” json-lines, a boolean (X40a-4)
  (let ((jl (funcall reader "json-lines")))
    (when jl
      (setf (xslt-output-spec-json-lines spec) (%serialization-boolean "json-lines" jl))))
  spec)

(defun %read-csv-output-attributes (reader spec)
  "The CSV output method's three parameters into SPEC when READER supplies
   them: spec:ser-40#CSV_SEPARATOR “CSV Output Method: csv-separator” csv-separator and
   spec:ser-40#CSV_QUOTE-CHARACTER “CSV Output Method: csv-quote-character” csv-quote-character as written — their domain (`exactly one
   character', not a newline or carriage return, not each other) is judged
   where both are known, by SERIALIZE-CSV-ITEMS — and spec:ser-40#CSV_HEADER “CSV Output Method: csv-header”
   csv-header, `The default is false', a boolean (%SERIALIZATION-BOOLEAN).
   Every door of an output definition comes through OUTPUT-SPEC-FROM-
   READER, so this is the one reader (afl-q5 Q5C, 2026-10-18)."
  (let ((s (funcall reader "csv-separator")))
    (when s (setf (xslt-output-spec-csv-separator spec) s)))
  (let ((q (funcall reader "csv-quote-character")))
    (when q (setf (xslt-output-spec-csv-quote-character spec) q)))
  (let ((h (funcall reader "csv-header")))
    (when h (setf (xslt-output-spec-csv-header spec) (%serialization-boolean "csv-header" h))))
  spec)

(defun %read-indentation-output-attributes (reader spec)
  "Serialization 4.0's indent-unit (spec:ser-40#XML_INDENT-UNIT “XML Output Method: indent-unit”), indent-attributes
   (spec:ser-40#XML_INDENT-ATTRIBUTES “XML Output Method: indent-attributes”) and line-ending (spec:ser-40#XML_LINE-ENDING “XML Output Method: line-ending”), read into SPEC when READER supplies them — through
   DOM's one reader of each value (%SERIALIZATION-INDENT-UNIT,
   %SERIALIZATION-LINE-ENDING), refusing an invalid one SEPM0016 (`if a
   parameter value is invalid for the given parameter'); indent-attributes
   is the table's `A boolean value, true or false'. Every door of an output
   definition comes through here: xsl:output, xsl:result-document,
   fn:serialize's map and element forms, a parameter document, an XQuery
   output declaration (X40a, 2026-10-16)."
  (flet ((fail (m) (xslt-error "~A" m)))
    (let ((u (funcall reader "indent-unit")))
      (when u (setf (xslt-output-spec-indent-unit spec)
                    (cl-xml-vocabularies/dom::%serialization-indent-unit u #'fail))))
    (let ((l (funcall reader "line-ending")))
      (when l (setf (xslt-output-spec-line-ending spec)
                    (cl-xml-vocabularies/dom::%serialization-line-ending l #'fail))))
    (let ((a (funcall reader "indent-attributes")))
      (when a
        (setf (xslt-output-spec-indent-attributes spec) (%serialization-boolean "indent-attributes" a))))
    ;; spec:ser-40#XML_CANONICAL “XML Output Method: canonical” / spec:ser-40#XHTML_CANONICAL “XHTML Output Method: canonical” / spec:ser-40#JSON_CANONICAL “JSON Output Method: canonical” canonical, a boolean for
    ;; the xml, xhtml and json methods (X40a-5)
    (let ((c (funcall reader "canonical")))
      (when c
        (setf (xslt-output-spec-canonical spec) (%serialization-boolean "canonical" c))))))

(defun %read-markup-output-attributes (reader spec)
  "The markup-shaped parameters into SPEC when READER supplies them:
   the DOCTYPE identifiers, media-type, include-content-type, and
   (2026-09-16) html-version and byte-order-mark. Its own function so
   OUTPUT-SPEC-FROM-READER stays under the CC ratchet's band.

   include-content-type, Serialization §7: the slot existed and was
   merged across xsl:output declarations; nothing ever PARSED the
   attribute, so `include-content-type=\"no\"` was silently ignored and
   the meta injected regardless. Added 2026-08-18 with the reader in
   build-serializer-pipeline — a written value with no reader and a
   read value with no writer are the same bug seen from two ends."
  (let ((dp (funcall reader "doctype-public")))
    ;; A value that cannot be a PubidLiteral is SEPM0016 (XSLT 2.0 erratum
    ;; E3) at the doors that reach this reader with it: fn:serialize's map.
    ;; xsl:output and xsl:result-document judge it first, XTSE0020 /
    ;; XTDE0030 (SERIALIZATION-ATTRIBUTE-DOMAIN-CODE; output-0284 `£[~~~]'
    ;; answers XTSE0020 since internal record of 2026-12-06, which it accepts beside SEPM0016).
    (when (and dp (not (%pubid-literal-p dp)))
      (xslt-error "SEPM0016 — doctype-public=~s: not a PubidLiteral (XML 1.0 §2.3)" dp))
    ;; XSLT 3.0 §26: `If the attribute is absent or has a zero-length
    ;; string as its value, then the serialization parameter is not set
    ;; (is "absent")' — DECLARED still, so it overrides a lower
    ;; definition's value (output-0312/0313, erratum E31).
    (when dp (setf (xslt-output-spec-doctype-public spec) (and (plusp (length dp)) dp))))
  (let ((ds (funcall reader "doctype-system")))
    (when ds (setf (xslt-output-spec-doctype-system spec) (and (plusp (length ds)) ds))))
  (let ((mt (funcall reader "media-type")))
    (when mt (setf (xslt-output-spec-media-type spec) mt)))
  (let ((ict (funcall reader "include-content-type")))
    (when ict (setf (xslt-output-spec-include-content-type spec) (xsl-yes-p ict))))
  ;; Serialization 3.1 §7.4.1: a decimal, kept as written and trimmed
  ;; (`html-version=" 5.0 "', output-0221); the writers compare it.
  (let ((hv (funcall reader "html-version")))
    (when hv (setf (xslt-output-spec-html-version spec) (xsl-trim hv))))
  ;; Serialization 3.1 §3: yes / true / 1.
  (let ((bom (funcall reader "byte-order-mark")))
    (when bom (setf (xslt-output-spec-byte-order-mark spec) (xsl-yes-p bom))))
  spec)

(defun %eqname-pair (x)
  "X — an identity symbol from a name resolver, or an EQName / bare
   name string — as (uri . local), the shape the writers compare an
   element's expanded name against."
  (let ((s (if (symbolp x) (cl-xml-vocabularies/eqname:name-string x) x)))
    (if (and (> (length s) 2) (string= "Q{" s :end2 2))
        (let ((close (position #\} s)))
          (cons (subseq s 2 close) (subseq s (1+ close))))
        (cons "" s))))

(defun %read-tailoring-output-attributes (reader name-resolver spec)
  "The last slot-less parameters into SPEC (2026-09-16):
   escape-uri-attributes (Serialization 3.1 §7.4.12; XSLT 3.0 §26's
   default is yes), normalization-form (Serialization 3.1 §5.1.9; `none'
   is NIL), suppress-indentation (Serialization 3.1 §7.4.3: `A list of
   expanded QNames', each resolved by NAME-RESOLVER and kept as
   (uri . local)), undeclare-prefixes (Serialization 3.1 §5.1.8)."
  (let ((e (funcall reader "escape-uri-attributes")))
    (when e (setf (xslt-output-spec-escape-uri-attributes spec) (xsl-boolean-attr e t))))
  (let ((nf (funcall reader "normalization-form")))
    (when nf
      (let ((form (xsl-trim nf)))
        (setf (xslt-output-spec-normalization-form spec)
              (and (not (equal form "none")) (plusp (length form)) form)))))
  (let ((si (funcall reader "suppress-indentation")))
    (when si
      (setf (xslt-output-spec-suppress-indentation spec)
            (mapcar (lambda (n) (%eqname-pair (funcall name-resolver n)))
                    (split-whitespace si)))))
  ;; An ordinary boolean again (2026-09-23): it was briefly a tri-state
  ;; so that MERGE-OUTPUT-SPEC could tell an explicit `no' from an absent
  ;; attribute, and the spec now records the names it was DECLARED with,
  ;; which tells that for every parameter rather than for this one.
  (let ((u (funcall reader "undeclare-prefixes")))
    (when u (setf (xslt-output-spec-undeclare-prefixes spec) (xsl-yes-p u))))
  spec)

(defun %pubid-literal-p (s)
  "Is S made of XML 1.0's PubidChar only (§2.3 [13]: #x20 | #xD | #xA |
   [a-zA-Z0-9] | [-'()+,./:=?;!*#@$_%]) — what a doctype-public value
   must be to be written as a PubidLiteral?"
  (every (lambda (c)
           (or (member c '(#\Space #\Return #\Newline))
               (and (char<= c #\z) (alphanumericp c))
               (find c "-'()+,./:=?;!*#@$_%")))
         s))

(defparameter +xslt-30-serialization-attributes+
  '("method" "encoding" "omit-xml-declaration" "standalone" "indent" "version"
    "doctype-public" "doctype-system" "media-type" "cdata-section-elements"
    "include-content-type" "item-separator" "json-node-output-method"
    "allow-duplicate-names" "build-tree" "html-version" "byte-order-mark"
    "escape-uri-attributes" "normalization-form" "suppress-indentation"
    "undeclare-prefixes")
  "The serialization attributes XSLT 3.0 §26 Serialization gives xsl:output
   and XSLT 3.0 §25.1 Creating Secondary Results gives xsl:result-document
   (`version' there spelt output-version), whose values
   SERIALIZATION-ATTRIBUTE-DOMAIN-CODE judges. Serialization 4.0's
   parameters (indent-unit, json-lines, csv-separator ...) keep their own
   readers' SEPM0016 (%SERIALIZATION-BOOLEAN and its siblings). internal record of 2026-12-06.")

(defun serialization-attribute-domain-code (name value dynamic)
  "The error owed when VALUE, serialization attribute NAME of xsl:output or
   xsl:result-document, lies outside the parameter's domain — NIL when it
   lies inside, or NAME is not one of +XSLT-30-SERIALIZATION-ATTRIBUTES+.
   The domain is internal record of 2026-12-05's one predicate,
   FN::SERIALIZATION-PARAMETER-LEXICAL-VALID-P (Serialization 3.1 B Schema
   for Serialization Parameters' type for each parameter), the one the
   parameter document, fn:serialize's element and XQuery's output
   declarations ask. The code is the host language's (Serialization 3.1 §3
   Serialization Parameters: `It is the responsibility of the host language
   to specify how invalid values should be handled'): XSLT 3.0 §2.2
   Notation's XTSE0020 for a value written without curly brackets, its
   XTDE0030 for the effective value of an attribute value template (DYNAMIC
   true) — except doctype-system and encoding, which XSLT 3.0's element
   syntax types `string' and only Serialization 3.1 §3 narrows (no
   apostrophe and quotation mark both; printable ASCII): there the value is
   a permitted attribute value and an invalid parameter, SEPM0016, a
   serialization error (XSLT 3.0 §26 Serialization: `These have the same
   effect as dynamic errors'). Until internal record of 2026-12-06 (2026-12-06) a doctype-system
   holding both quotation marks was written as a broken DOCTYPE, and a
   normalization-form, json-node-output-method or QName list outside its
   type was read in silence."
  (when (and (member name +xslt-30-serialization-attributes+ :test #'string=)
             (not (cl-xml-vocabularies/fn::serialization-parameter-lexical-valid-p name value)))
    (cond ((member name '("doctype-system" "encoding") :test #'string=) "SEPM0016")
          (dynamic "XTDE0030")
          (t "XTSE0020"))))

(defun output-spec-from-reader (reader name-resolver &optional element-name-resolver)
  "ONE parser for an output definition's attributes, TWO doors: an
   xsl:output declaration at compile time (COMPILE-OUTPUT-SPEC reads the
   element's attributes) and an xsl:result-document at run time
   (%RESULT-DOCUMENT-SPEC evaluates its attribute value templates —
   XSLT 3.0 §25.1 makes every serialization attribute there an AVT).
   READER maps a serialization attribute's local name to its string,
   NIL when absent; NAME-RESOLVER maps a lexical name in
   use-character-maps to its identity symbol; ELEMENT-NAME-RESOLVER (by
   default NAME-RESOLVER) maps one in cdata-section-elements, where XSLT
   3.0 §26 differs: `In the case of an unprefixed name, the default
   namespace (that is, the namespace declared using xmlns=\"uri\") is
   used.' Options not supplied stay
   at their defaults, and the DECLARED slot records which ones were
   supplied — MERGE-OUTPUT-SPEC picks by that set, so a partial override
   touches only the attributes it names and an explicit `no' is not
   mistaken for silence.

   Until 2026-09-16 the compile-time door was the only one, and an
   xsl:result-document's method= / standalone= / doctype-system= were
   captured and never read (XSLT30TS result-document, 99 booked)."
  (let ((spec (make-xslt-output-spec))
        (declared '()))
    ;; WHAT THE READER ANSWERED FOR is the declaration: one interception
    ;; point rather than a note at each of the twenty-odd parse sites,
    ;; and the helpers below get the wrapped reader, so a parameter added
    ;; there is recorded without being remembered about. An attribute
    ;; present but EMPTY counts — "" is a value, NIL is absence.
    (let ((reader (lambda (name)
                    (let ((v (funcall reader name)))
                      (when v (pushnew name declared :test #'equal))
                      v))))
      (flet ((attr (name) (funcall reader name)))
      (let ((m (attr "method")))
        (when m
          (setf (xslt-output-spec-method spec) (output-method-keyword m)
                (xslt-output-spec-method-declared spec) t)))
      (let ((e (attr "encoding")))
        (when e (setf (xslt-output-spec-encoding spec) e)))
      (let ((o (attr "omit-xml-declaration")))
        (when o (setf (xslt-output-spec-omit-xml-declaration spec) (xsl-yes-p o))))
      (let ((s (attr "standalone")))
        (when s (setf (xslt-output-spec-standalone spec)
                      (cond ((xsl-yes-p s) :yes)
                            ((member (xsl-trim s) '("no" "false" "0") :test #'equal) :no)
                            ((equal (xsl-trim s) "omit") nil)
                            ;; Serialization 3.1 §3: `[err:SEPM0016] It is
                            ;; an error if a parameter value is invalid for
                            ;; the defined domain' — standalone is a boolean
                            ;; or `omit'. xsl:output and xsl:result-document
                            ;; judge it first since internal record of 2026-12-06, XTSE0020 /
                            ;; XTDE0030 (output-0282a `TRUE' and
                            ;; result-document-0250 accept it beside SEPM0016).
                            (t (xslt-error "SEPM0016 — standalone=~s is not a boolean or \"omit\"" s))))))
      (let ((i (attr "indent")))
        (when i (setf (xslt-output-spec-indent spec) (xsl-yes-p i))))
      (let ((v (attr "version")))
        (when v (setf (xslt-output-spec-version spec) v)))
      (%read-markup-output-attributes reader spec)
      (%read-indentation-output-attributes reader spec)
      (%read-tailoring-output-attributes reader name-resolver spec)
      ;; XSLT 3.0 §26.1: `The item-separator serialization parameter is
      ;; used when the raw result is used to construct a result tree by
      ;; applying sequence normalization' — Serialization 3.1 §2 inserts
      ;; a text node holding it between EVERY pair of adjacent items of
      ;; the raw result, nodes included. Read since 2026-09-06 (XSLT30TS
      ;; validation-0214/0215); "#absent" is the attribute's spelling of
      ;; no separator: `To set the parameter to absent, the
      ;; item-separator attribute can either be omitted, or set to the
      ;; special value item-separator="#absent"'.
      (setf (xslt-output-spec-item-separator spec)
            (let ((is (attr "item-separator")))
              (and is (not (equal is "#absent")) is)))
      (%read-json-output-attributes reader spec)
      (%read-csv-output-attributes reader spec)
      ;; EXPANDED names, (uri . local), as suppress-indentation's: the
      ;; writers compare an element's expanded QName. They were local
      ;; names compared as TEXT until 2026-09-28 — `my:h3' matched
      ;; nothing and an unprefixed name matched in every namespace
      ;; (XSLT30TS output-0138, result-document-0217/0401).
      (let ((cs (attr "cdata-section-elements")))
        (when cs (setf (xslt-output-spec-cdata-section-elements spec)
                       (loop for n in (split-whitespace cs)
                             for sym = (funcall (or element-name-resolver name-resolver) n)
                             when sym collect (%eqname-pair sym)))))
      (let ((ucm (attr "use-character-maps")))
        (when ucm (setf (xslt-output-spec-use-character-maps spec)
                        (mapcar name-resolver (split-whitespace ucm)))))))
    (setf (xslt-output-spec-declared spec) (nreverse declared))
    spec))


;;; ------------------------------------------------------------------
;;; Parameter documents — Serialization 3.1 §3.1
;;; ------------------------------------------------------------------

(defparameter +serialization-parameters-namespace+
  "http://www.w3.org/2010/xslt-xquery-serialization"
  "The `output' namespace of Serialization 3.1 §3.1's
   output:serialization-parameters element.")

(defun output-parameter-symbol (local)
  "The identity symbol of the output:LOCAL element (Serialization 3.1
   §3.1's namespace), compared with EQ against NAV:NAME as the compiler
   compares its own vocabulary — never the name as text. (Not named
   `-elt': the vocabulary-conformance harvest reads that suffix as an
   XSL element dispatch.)"
  (cl-xml-vocabularies/eqname:name-symbol
   (format nil "Q{~a}~a" +serialization-parameters-namespace+ local)))

(defun %parameter-elements (node)
  "NODE's element children that are output:* parameters, as an alist
   (local-name . element) — the local name read once, as data, for the
   reader that looks parameters up by the name Serialization 3.1 §3.1
   gives them."
  (loop for n in (nav:child-nodes node)
        when (and (eq (nav:node-type n) :element)
                  (eq (nav:name n) (output-parameter-symbol (nav:local-name n))))
          collect (cons (nav:local-name n) n)))

(defun %attribute-string (elem local)
  "ELEM's unprefixed attribute LOCAL as a string, or NIL — found by the
   attribute's identity symbol."
  (let* ((sym (cl-xml-vocabularies/eqname:name-symbol local))
         (a (find sym (nav:attributes elem) :key #'nav:name)))
    (and a (nav:string-value a))))

(defun %unqualified-attributes (elem)
  "ELEM's attributes in no namespace, by local name."
  (loop for a in (nav:attributes elem)
        when (eq (nav:name a) (cl-xml-vocabularies/eqname:name-symbol (nav:local-name a)))
          collect (nav:local-name a)))

(defun %check-character-map-element (ucm)
  "output:use-character-maps per the serialization-parameters schema: no
attribute of its own, only output:character-map children, each with exactly
`character' (one character) and `map-string' — else err:SEPM0017
(serialize-xml-005b's value=, 021b's exchange-rate=, 022b's
character-mapping, 023b's $$)."
  (when (%unqualified-attributes ucm)
    (xslt-error "SEPM0017 — use-character-maps takes character-map children, not a value"))
  (dolist (n (nav:child-nodes ucm))
    (when (eq (nav:node-type n) :element)
      (unless (and (eq (nav:name n) (output-parameter-symbol "character-map"))
                   (equal (sort (copy-list (%unqualified-attributes n)) #'string<) '("character" "map-string"))
                   (= 1 (length (%attribute-string n "character"))))
        (xslt-error "SEPM0017 — a malformed output:character-map in use-character-maps"))))
  ;; Serialization 3.1 §3.1: the map for a character is `output:character-map
  ;; [@character eq $char] /string(@map-string)', and `It is a serialization
  ;; error [err:SEPM0018] if the result of evaluating this expression for any
  ;; character is a sequence of length greater than one' (QT3 serialize-xml-024)
  (let ((chars (loop for n in (nav:child-nodes ucm)
                     when (eq (nav:node-type n) :element)
                       collect (%attribute-string n "character"))))
    (unless (= (length chars) (length (remove-duplicates chars :test #'string=)))
      (xslt-error "SEPM0018 — use-character-maps maps a character more than once"))))

(defun %check-parameter-child (n)
  "One child of output:serialization-parameters. In the output namespace it
must be a parameter the table names, with only a `value' attribute, and its
value in the parameter's type (Serialization 3.1 §3.1's schema, Serialization
3.1 B; FN::SERIALIZATION-PARAMETER-LEXICAL-VALID-P):
else err:SEPM0017 (xindent, outdent, value2=, indent=\"maybe\"). In no
namespace it is SEPM0017 too (020b's <indent>); in another namespace it is
an implementation-defined parameter, and ignored.

Names are compared by IDENTITY — the element's name symbol against each
table row's output:* symbol — never as text (invariant I2, guard26: the
first cut compared the local-name string and went red at integration)."
  (let* ((name (nav:name n))
         (row (find-if (lambda (r) (eq name (output-parameter-symbol (car r))))
                       (cl-xml-vocabularies/fn::serialization-parameter-rows)))
         (type (cdr row)))
    (cond
      (row
       (cond ((eq type :character-map) (%check-character-map-element n))
             (t (unless (equal (%unqualified-attributes n) '("value"))
                  (xslt-error "SEPM0017 — output:~A takes exactly a value attribute" (car row)))
                ;; the domain's owner, every parameter's type in
                ;; Serialization 3.1 B (standalone also takes `omit',
                ;; serialize-xml-031b); the booleans' alone until internal record of 2026-12-05
                (unless (cl-xml-vocabularies/fn::serialization-parameter-lexical-valid-p
                         (car row) (%attribute-string n "value"))
                  (xslt-error "SEPM0017 — output:~A value ~S is not in its type" (car row)
                              (%attribute-string n "value"))))))
      ((eq name (output-parameter-symbol (nav:local-name n)))
       (xslt-error "SEPM0017 — output:~A is not a serialization parameter" (nav:local-name n)))
      ((eq name (cl-xml-vocabularies/eqname:name-symbol (nav:local-name n)))
       (xslt-error "SEPM0017 — ~A in no namespace is not a serialization parameter" (nav:local-name n))))))

(defun validate-serialization-parameters (elem)
  "THE ONE VALIDATION of an output:serialization-parameters element, whatever
door it came by: fn:serialize's $params (PARAMETER-ELEMENT-PARAMS), a
parameter document of xsl:output or xsl:result-document
(OUTPUT-SPEC-FROM-PARAMETER-DOCUMENT) and XQuery's output:parameter-document
(XQ::PARAMETER-DOCUMENT-PARAMETERS, through PARAMETER-ELEMENT-PARAMS).
Serialization 3.1 §3.1 Setting Serialization Parameters by Means of a Data
Model Instance: the reader `merely needs to be capable of extracting values
from an XDM instance that conforms to the schema for serialization
parameters, while checking that the constraints implied by the schema ... are
satisfied' — err:SEPM0017: no attribute of the root in no namespace, and
each child as %CHECK-PARAMETER-CHILD says (a character mapped twice
err:SEPM0018 there); and err:SEPM0019 `if the result of evaluating ...
(count(distinct-values(*/node-name(.))) eq (count(*))) is not true' — every
child, an implementation-defined one in another namespace too, compared by
its name SYMBOL (expanded-name identity, as %CHECK-PARAMETER-CHILD compares)
(QT3 serialize-xml-019, -025). XSLT 3.0 §26 Serialization: `A serialization
error occurs if the result of dereferencing the URI is ill-formed or
invalid'. Until internal record of 2026-12-05 (2026-12-05) the XSLT doors read a document
without it: a parameter given twice was read, its first value, and an
unknown output:* element, a value outside a boolean, a malformed character
map read in silence."
  (when (%unqualified-attributes elem)
    (xslt-error "SEPM0017 — output:serialization-parameters takes no attributes"))
  (dolist (n (nav:child-nodes elem))
    (when (eq (nav:node-type n) :element) (%check-parameter-child n)))
  (let ((names (loop for n in (nav:child-nodes elem)
                     when (eq (nav:node-type n) :element) collect (nav:name n))))
    (unless (= (length names) (length (remove-duplicates names :test #'eq)))
      (xslt-error "SEPM0019 — output:serialization-parameters sets a parameter more than once"))))

(defun parameter-element-params (elem)
  "fn:serialize's $params given as an element (F&O 3.1 §14.7.3): its type
`must match the required type element(output:serialization-parameters)' —
err:XPTY0004 for another element or namespace (017b, 018b) — and it must be
valid against Serialization 3.1 §3.1's schema, err:SEPM0017 (015b), and name
no parameter twice, err:SEPM0019 — VALIDATE-SERIALIZATION-PARAMETERS, the one
validation every door asks. Read into fn:serialize's keyword plist."
  (unless (and (eq (nav:node-type elem) :element)
               (eq (nav:name elem) (output-parameter-symbol "serialization-parameters")))
    (coded-error "err:XPTY0004 — fn:serialize: $params is not an output:serialization-parameters element"))
  (validate-serialization-parameters elem)
  (let ((params (%parameter-elements elem)) (out nil))
    (flet ((value (name) (let ((e (cdr (assoc name params :test #'string=))))
                           (and e (string-trim " " (or (%attribute-string e "value") ""))))))
      (let ((m (value "method"))) (when m (setf (getf out :method) (output-method-keyword m))))
      (let ((i (value "indent"))) (when i (setf (getf out :indent) (member i '("yes" "true" "1") :test #'string=))))
      (let ((o (value "omit-xml-declaration")))
        (when o (setf (getf out :omit-xml-declaration) (and (member o '("yes" "true" "1") :test #'string=) t))))
      ;; item-separator is the schema's string-param-type, no whitespace
      ;; collapse: its value is read as written — a lone space is the
      ;; separator, not nothing (QT3 Serialization-adaptive-29, -30)
      (let ((e (cdr (assoc "item-separator" params :test #'string=))))
        (when e (setf (getf out :item-separator) (or (%attribute-string e "value") ""))))
      (let ((entries (%parameter-element-character-map-entries params)))
        (when entries (setf (getf out :character-map-entries) entries)))
      out)))

(defun %parameter-element-character-map-entries (params)
  "The character map an element's PARAMS ((local . element) …) give in
   output:use-character-maps, as ((CHARACTER . MAP-STRING) …) — what the
   map form's plist carries as :CHARACTER-MAP-ENTRIES (FN::%SERIALIZATION-
   PARAMS). Until 2026-10-09 (L2) an element's map was validated and then
   not applied (QT3 Serialization-json-34..39, Serialization-xml-03, through
   a parameter document); a function of its own for the CC ratchet. The
   JSON method's other parameters reach it through the output spec
   (JSON-PARAMS-FROM-SPEC), never this plist: entries here for them
   measured inert."
  (let ((ucm (cdr (assoc "use-character-maps" params :test #'string=))))
    (and ucm
         (loop for (nil . cm) in (%parameter-elements ucm)
               for ch = (%attribute-string cm "character")
               for rep = (%attribute-string cm "map-string")
               when (and ch (= 1 (length ch)) rep)
                 collect (cons (char ch 0) rep)))))

(defun parameter-element-output-spec (elem)
  "The output definition fn:serialize's $params ELEM — an
   output:serialization-parameters element PARAMETER-ELEMENT-PARAMS has
   validated — gives: EVERY parameter it names, read through
   OUTPUT-SPEC-FROM-READER, the parser an xsl:output declaration and a
   parameter document share, each value `the result of evaluating …
   output:serialization-parameters/output:*[local-name() eq
   $param-name]/data(@value)' (Serialization 3.1 §3.1). Names in a QName
   list resolve against ELEM, as an xsl:output's resolve against it — an
   unprefixed cdata-section-elements name in the default namespace.
   PARAMETER-ELEMENT-PARAMS read four parameters (method, indent,
   omit-xml-declaration, item-separator) and dropped the rest; until
   2026-10-09 html-version, doctype-system, cdata-section-elements,
   standalone, suppress-indentation … given this way were not applied
   (QT3 ser/method-xhtml through serialization-matches, X6)."
  (let ((params (%parameter-elements elem)))
    (output-spec-from-reader
     (lambda (name)
       (let ((e (cdr (assoc name params :test #'string=))))
         (and e (%attribute-string e "value"))))
     (lambda (n) (resolve-component-name n elem))
     (lambda (n) (resolve-name-with-default-namespace n elem)))))

(defun parameter-map-output-spec (map)
  "The output definition fn:serialize's $params MAP gives — every parameter,
   through OUTPUT-SPEC-FROM-READER, the one parser the element form
   (PARAMETER-ELEMENT-OUTPUT-SPEC), a parameter document and an xsl:output
   share. MAP is the map %SERIALIZATION-PARAMS has already checked against
   F&O 3.1 §14.7.3's types; each value is read back in its lexical form
   (%PARAMETER-MAP-LEXICAL). use-character-maps is not a name list here but
   a map of characters, which the plist's :CHARACTER-MAP-ENTRIES carries.
   Until 2026-10-09 the map form read method, indent, omit-xml-declaration,
   encoding, item-separator and the two JSON parameters, and dropped the
   rest — doctype-system, standalone, html-version, cdata-section-elements…
   (S3)."
  (let ((resolver (lambda (n) (%eqname-symbol-with-bindings n nil))))
    (output-spec-from-reader
     (lambda (name)
       (and (not (string= name "use-character-maps"))
            ;; a 4.0 parameter's key below the 4.0 switch is `not
            ;; recognized' and ignored (F&O 3.1 §14.7.3; X40a)
            (or (not (assoc name cl-xml-vocabularies/fn::+serialization-40-parameter-types+ :test #'string=))
                (cl-xml-vocabularies/fn::serialization-parameter-type name))
            (%parameter-map-lexical (xm:map-lookup map name))))
     resolver resolver)))

(defun %parameter-map-lexical (value)
  "VALUE, a fn:serialize map entry's checked value, in the lexical form an
   output definition's parameter is written in: xs:boolean `yes' / `no'; an
   xs:QName `Q{uri}local' (a no-namespace one its local name); a sequence
   of QNames those, space-separated; anything else its string. NIL for the
   empty sequence, which is the parameter absent."
  (flet ((one (x)
           (cond ((eq x :true) "yes")
                 ((eq x :false) "no")
                 ((cl-xml-vocabularies/fn:xpath-qname-p x)
                  (let ((ns (or (cl-xml-vocabularies/fn:xpath-qname-namespace x) "")))
                    (if (plusp (length ns))
                        (format nil "Q{~a}~a" ns (cl-xml-vocabularies/fn::xpath-qname-local-name x))
                        (cl-xml-vocabularies/fn::xpath-qname-local-name x))))
                 (t (cl-xml-vocabularies/fn::to-xpath-string x)))))
    (cond ((null value) nil)
          ((consp value) (format nil "~{~a~^ ~}" (mapcar #'one value)))
          (t (one value)))))

(defun output-spec-from-parameter-document (doc name-resolver)
  "DOC, an output:serialization-parameters document (Serialization 3.1
   §3.1), as (values SPEC NAMES): each parameter is `the result of
   evaluating … output:serialization-parameters/output:*[local-name()
   eq $param-name]/data(@value)', read through OUTPUT-SPEC-FROM-READER —
   the same parser as an xsl:output declaration; NAMES lists the
   parameters the document supplies, for OVERRIDE-OUTPUT-SPEC.
   use-character-maps is the exception the section makes: its
   output:character-map children (character=, map-string=) become the
   spec's inline CHARACTER-MAP-ENTRIES. A document whose element is not
   output:serialization-parameters is [err:SEPM0017]; one that is, is
   validated as fn:serialize's element is (VALIDATE-SERIALIZATION-PARAMETERS:
   SEPM0017, SEPM0018, SEPM0019) before a parameter is read — XSLT 3.0 §26
   Serialization and XSLT 3.0 §25.1 Creating Secondary Results: `A
   serialization error occurs if the result of dereferencing the URI is
   ill-formed or invalid' (internal record of 2026-12-05)."
  (let ((root (find :element (nav:child-nodes doc) :key #'nav:node-type)))
    (unless (and root (eq (nav:name root) (output-parameter-symbol "serialization-parameters")))
      (xslt-error "SEPM0017 — parameter-document: not an output:serialization-parameters document"))
    (validate-serialization-parameters root)
    (let* ((params (%parameter-elements root))
           (ucm (cdr (assoc "use-character-maps" params :test #'string=)))
           (names (remove "use-character-maps" (mapcar #'car params) :test #'string=))
           (spec (output-spec-from-reader
                  (lambda (name)
                    (let ((e (cdr (assoc name params :test #'string=))))
                      (and e (not (eq e ucm)) (%attribute-string e "value"))))
                  name-resolver)))
      (when ucm
        (setf (xslt-output-spec-character-map-entries spec)
              (loop for (nil . cm) in (%parameter-elements ucm)
                    for ch = (%attribute-string cm "character")
                    for rep = (%attribute-string cm "map-string")
                    when (and ch (= 1 (length ch)) rep)
                      collect (cons (char ch 0) rep)))
        (push "use-character-maps" names))
      (values spec names))))

(defun fetch-parameter-document (uri base)
  "The document a parameter-document URI names, resolved against BASE
   when relative (XSLT 3.0 §25.1 / §26), or NIL when `no document can
   be found at the specified location' — the attribute is then ignored."
  (let ((abs (cond ((cl-xml-vocabularies/fn::parse-uri-scheme uri) uri)
                   ((and base (plusp (length base)))
                    (cl-xml-vocabularies/fn::to-xpath-string
                     (fn-ns:|resolve-uri| uri (cl-xml-vocabularies/fn:xdm-uri base))))
                   (t uri))))
    (if (cl-xml-vocabularies/fn::parse-uri-scheme abs)
        (cl-xml-vocabularies/fn::dispatch-uri-doc abs)
        ;; a local path, once the read cell admits it (internal record of 2026-11-09); a
        ;; network-path reference //host/p (file://host/p resolved) or a
        ;; Windows network path is no document found here
        (and (not (cl-xml-vocabularies/fn::network-path-reference-p abs))
             (cl-xml-vocabularies/fn::network-path-admitted-p (pathname abs))
             (probe-file (cl-xml-vocabularies/fn::refuse-untrusted-file abs "xsl:output parameter-document"))
             (nav:parse-file-with-base-uri abs)))))

(defun apply-parameter-document (spec uri base name-resolver)
  "SPEC with the parameters of the document URI names laid over it —
   XSLT 3.0 §25.1 Creating Secondary Results: `A serialization parameter
   specified in the parameter-document takes precedence over a value
   supplied directly as an attribute of xsl:result-document, which in turn
   takes precedence over a value supplied in the selected output definition,
   except that the values of the cdata-section-elements and
   suppress-indentation attributes are merged'; XSLT 3.0 §26 Serialization
   the same over the output declaration. SPEC itself when no document is
   found.

   use-character-maps is a parameter like the rest: a document that supplies
   it (an output:use-character-maps element, empty or not) REPLACES the
   definition's maps, the named ones and any inline entries, with its own;
   one that does not leaves them. Until internal record of 2026-12-05 (2026-12-05) the
   document's entries were appended to the definition's and its named maps
   kept, so a character the stylesheet mapped and the document did not was
   still mapped."
  (let ((doc (fetch-parameter-document uri base)))
    (if (null doc)
        spec
        (multiple-value-bind (doc-spec names)
            (output-spec-from-parameter-document doc name-resolver)
          (let ((merged (override-output-spec spec doc-spec
                                              (remove "use-character-maps" names :test #'equal))))
            (when (member "use-character-maps" names :test #'equal)
              (setf (xslt-output-spec-use-character-maps merged) nil
                    (xslt-output-spec-character-map-entries merged)
                    (xslt-output-spec-character-map-entries doc-spec)))
            merged)))))

(defun merge-output-spec (base new)
  "Combine two xslt-output-spec instances — NEW overrides BASE for every
   parameter NEW DECLARED, and only those. XSLT 3.0 §26: the values from
   the declaration with higher import precedence take effect, and the
   walk hands them here in increasing precedence, so `new wins' is that
   rule.

   WHAT IT USED TO BE, and why that was wrong. Until 2026-09-23 this
   compared each slot with a fresh default struct and took NEW's when
   they differed — which cannot tell an explicit `no' on a BOOLEAN whose
   default is NIL from an absent attribute, nor an explicit `yes' on the
   two whose default is T (escape-uri-attributes, include-content-type).
   XSLT30TS output-0308 merges two definitions where the HIGHER
   precedence says undeclare-prefixes=\"no\" and the lower says \"yes\":
   the higher was invisible and `yes' won. It had been wrong since it
   was written and nothing could see it, because nothing read the slot
   in a way that told the two apart.

   The definition records what it was DECLARED with now, so this is
   OVERRIDE-OUTPUT-SPEC — the same picking xsl:result-document's own
   attributes already got (§25.1) — plus the parameters §26 says to
   CONCATENATE rather than override.

   Moved here from compiler.lisp on 2026-09-16: the run-time door (an
   xsl:result-document's overrides over the definition its format=
   names) merges too."
  (cond
    ((null base) new)
    ((null new) base)
    (t
     (let ((spec (override-output-spec base new (xslt-output-spec-declared new))))
       ;; §26 @use-character-maps: `the output definition uses the
       ;; concatenation of the sequences of expanded QNames values from
       ;; all the constituent xsl:output declarations, taking them in
       ;; order of increasing import precedence'. The inline entries a
       ;; parameter document supplies concatenate with them (§3.1), and
       ;; suppress-indentation is already concatenated by
       ;; OVERRIDE-OUTPUT-SPEC when NEW declares it.
       (setf (xslt-output-spec-use-character-maps spec)
             (append (xslt-output-spec-use-character-maps base)
                     (xslt-output-spec-use-character-maps new)))
       (setf (xslt-output-spec-character-map-entries spec)
             (append (xslt-output-spec-character-map-entries base)
                     (xslt-output-spec-character-map-entries new)))
       ;; …and suppress-indentation when NEW did NOT declare it, since
       ;; OVERRIDE-OUTPUT-SPEC only visits the names it is given.
       (unless (member "suppress-indentation" (xslt-output-spec-declared new) :test #'equal)
         (setf (xslt-output-spec-suppress-indentation spec)
               (append (xslt-output-spec-suppress-indentation base)
                       (xslt-output-spec-suppress-indentation new))))
       ;; A method declared by EITHER constituent is a declared method
       ;; (§26's default output method applies only when none declared).
       (setf (xslt-output-spec-method-declared spec)
             (or (xslt-output-spec-method-declared base)
                 (xslt-output-spec-method-declared new)))
       ;; The merged definition was declared with the union, so a THIRD
       ;; declaration merged onto this one sees what the first two said.
       (setf (xslt-output-spec-declared spec)
             (union (xslt-output-spec-declared base)
                    (xslt-output-spec-declared new)
                    :test #'equal))
       spec))))

(defparameter +output-spec-attribute-accessors+
  '(("method" . xslt-output-spec-method)
    ("encoding" . xslt-output-spec-encoding)
    ("omit-xml-declaration" . xslt-output-spec-omit-xml-declaration)
    ("standalone" . xslt-output-spec-standalone)
    ("indent" . xslt-output-spec-indent)
    ("version" . xslt-output-spec-version)
    ("doctype-public" . xslt-output-spec-doctype-public)
    ("doctype-system" . xslt-output-spec-doctype-system)
    ("media-type" . xslt-output-spec-media-type)
    ("cdata-section-elements" . xslt-output-spec-cdata-section-elements)
    ("include-content-type" . xslt-output-spec-include-content-type)
    ("item-separator" . xslt-output-spec-item-separator)
    ("json-node-output-method" . xslt-output-spec-json-node-output-method)
    ("allow-duplicate-names" . xslt-output-spec-allow-duplicate-names)
    ("build-tree" . xslt-output-spec-build-tree)
    ("html-version" . xslt-output-spec-html-version)
    ("byte-order-mark" . xslt-output-spec-byte-order-mark)
    ("escape-uri-attributes" . xslt-output-spec-escape-uri-attributes)
    ("normalization-form" . xslt-output-spec-normalization-form)
    ("suppress-indentation" . xslt-output-spec-suppress-indentation)
    ("undeclare-prefixes" . xslt-output-spec-undeclare-prefixes)
    ;; Serialization 4.0 (X40a, 2026-10-16)
    ("indent-unit" . xslt-output-spec-indent-unit)
    ("line-ending" . xslt-output-spec-line-ending)
    ("indent-attributes" . xslt-output-spec-indent-attributes)
    ("escape-solidus" . xslt-output-spec-escape-solidus)
    ("json-lines" . xslt-output-spec-json-lines)
    ("canonical" . xslt-output-spec-canonical)
    ;; spec:ser-40#CSV_PARAMS “The Influence of Serialization Parameters upon the CSV Output Method” (afl-q5 Q5C, 2026-10-18; section 10.2 before
    ;; the draft of 13 October 2026)
    ("csv-separator" . xslt-output-spec-csv-separator)
    ("csv-quote-character" . xslt-output-spec-csv-quote-character)
    ("csv-header" . xslt-output-spec-csv-header))
  "The serialization attributes an output definition holds a parameter
   for, each with the xslt-output-spec accessor that holds it — the
   attributes an xsl:result-document may override one by one (XSLT 3.0
   §25.1), and the names the compiler captures as AVTs for it.
   use-character-maps is not here: it concatenates rather than
   overrides (§26).")

(defun override-output-spec (base overrides names)
  "BASE (an xslt-output-spec or NIL) copied, with each parameter in
   NAMES — local names from +OUTPUT-SPEC-ATTRIBUTE-ACCESSORS+ — taken
   from OVERRIDES VERBATIM. Unlike MERGE-OUTPUT-SPEC, which treats a
   default-valued slot as unset, an explicit value here wins even when
   it IS the default: an xsl:result-document saying `method=\"xml\"'
   over a text format, or `item-separator=\"#absent\"' over a format
   with a separator (XSLT30TS result-document-0305), means what it
   says (XSLT 3.0 §25.1 @instruction-overrides-declaration: the instruction's attributes override the
   output definition's)."
  (let ((spec (if base (copy-xslt-output-spec base) (make-xslt-output-spec))))
    (when (member "method" names :test #'equal)
      (setf (xslt-output-spec-method-declared spec) t))
    ;; The result was declared with BASE's names and these: an override
    ;; is a declaration, and a later MERGE-OUTPUT-SPEC picks by the set.
    (setf (xslt-output-spec-declared spec)
          (union (and base (xslt-output-spec-declared base)) names :test #'equal))
    (dolist (name names spec)
      (let ((accessor (cdr (assoc name +output-spec-attribute-accessors+
                                  :test #'equal))))
        (when accessor
          (funcall (fdefinition (list 'setf accessor))
                   ;; XSLT 3.0 §25.1 @values-of-the-attributes: `the values of the
                   ;; cdata-section-elements and suppress-indentation
                   ;; attributes are merged' — and §26, for xsl:output
                   ;; declarations: `For the cdata-section-elements and
                   ;; suppress-indentation attributes, the output
                   ;; definition uses the union of the values from all the
                   ;; constituent xsl:output declarations' (XSLT30TS
                   ;; output-0122; output-0175 across two imports).
                   (if (member name '("suppress-indentation" "cdata-section-elements")
                               :test #'equal)
                       (append (funcall accessor spec) (funcall accessor overrides))
                       (funcall accessor overrides))
                   spec))))))

(defvar *result-output-specs*
  (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "Result document → the xslt-output-spec that governs its serialization,
   for every result an xsl:result-document built under a format= or a
   serialization attribute of its own (XSLT 3.0 §25.1: the named output
   definition, overridden by the instruction's attributes). Weak on the
   document: an entry lives exactly as long as the tree it describes.
   SERIALIZE-RESULT consults it before the spec its caller passes.")

(defvar *principal-output-spec-override* nil
  "Bound per transform (TRANSFORM, TRANSFORM-PREPARED): the output
   definition an href-less xsl:result-document chose for the PRINCIPAL
   result — XSLT 3.0 §25.1, no href names the principal — or NIL. The
   principal tree does not exist while the instruction runs, so the
   choice waits here until PRINCIPAL-RESULT-OF has built it and the
   transform notes it against the tree.")

(defun note-result-output-spec (result spec)
  "Record SPEC as RESULT's own output definition (see
   *RESULT-OUTPUT-SPECS*). Returns RESULT."
  (when (and result spec)
    (setf (gethash result *result-output-specs*) spec))
  result)

(defun result-output-spec (result)
  "The output definition noted against RESULT, or NIL when it has none
   of its own (it is then governed by the stylesheet's unnamed one)."
  (values (gethash result *result-output-specs*)))

(defun effective-output-spec (result compiled)
  "The output definition that governs RESULT's serialization: its own
   (an xsl:result-document's format= or attribute overrides, XSLT 3.0
   §25.1) when it has one, else COMPILED's unnamed definition (§26), else
   NIL — the xml method's defaults. What a harness must ask before it
   reads method= or indent= off the stylesheet: a result-document under
   method=\"text\" is not the stylesheet's xml."
  (or (result-output-spec result)
      (and compiled (xslt-stylesheet-output-spec compiled))))

(defun %default-output-method (result-doc)
  "XSLT 3.0 §26 @default-output-method-rule, the default output method, read off the result tree:
   `If the expanded QName of this first element child has local part
   html (in lower case), and namespace URI http://www.w3.org/1999/xhtml,
   then the default output method is normally xhtml … If the expanded
   QName of this first element child has local part html (in any
   combination of upper and lower case) and a null namespace URI, then
   the default output method is html. In all other cases, the default
   output method is xml' — provided `any text nodes preceding the first
   element child of the document node of the result tree contain only
   whitespace characters'. (§26's @version-1-0-exception version-1.0-and-implicit exception
   to xhtml is not decided here; the principal stylesheet's XSLT
   version is not carried to the serializer.)"
  (let ((elem nil) (only-whitespace t))
    (when (and (nav:node-p result-doc) (eq (nav:node-type result-doc) :document))
      (dolist (n (nav:child-nodes result-doc))
        (case (nav:node-type n)
          (:element (setf elem n) (return))
          (:text (unless (every (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                                (nav:string-value n))
                   (setf only-whitespace nil))))))
    (cond
      ((or (null elem) (not only-whitespace)) :xml)
      ((eq (nav:name elem)
           (cl-xml-vocabularies/eqname:name-symbol "Q{http://www.w3.org/1999/xhtml}html"))
       :xhtml)
      ((and (zerop (length (or (nav:namespace-uri elem) "")))
            (string-equal (nav:local-name elem) "html"))
       :html)
      (t :xml))))

(defun %principal-version-1.0-p (stylesheet)
  "Does the outermost element of STYLESHEET's principal module have the
   effective version 1.0 — its own version= on an XSLT element, xsl:version
   on a simplified stylesheet's literal result element?"
  (let* ((doc (and stylesheet (xslt-stylesheet-source-document stylesheet)))
         (root (and doc (nav:node-p doc) (eq (nav:node-type doc) :document)
                    (nav:document-element doc)))
         (version (and root (if (xsl-element-p root)
                                (attr-value root nil "version")
                                (attr-value root +xsl-namespace+ "version")))))
    (and version (eql (parse-version-decimal version) 1))))

(defun %spec-with-default-method (spec result-doc &optional stylesheet implicit-p)
  "SPEC as it is when its method was declared; otherwise a copy whose
   method is §26's default for RESULT-DOC (the copy only when that is
   not xml, the slot's own default).

   §26's exception to xhtml, verbatim: \"However, if the effective
   version of the outermost element of the principal stylesheet module
   in the top-level package has the value 1.0, and if the result tree is
   generated implicitly (rather than by an explicit xsl:result-document
   instruction), then the default output method in this situation is
   xml.\" IMPLICIT-P says the result tree is the implicit one; STYLESHEET
   carries the principal module (%PRINCIPAL-VERSION-1.0-P). Until
   2026-10-06 the serializer had neither, and a version=\"1.0\" stylesheet's
   XHTML html result was written as xhtml (XSLT30TS backwards-019)."
  (if (xslt-output-spec-method-declared spec)
      spec
      (let ((method (%default-output-method result-doc)))
        (when (and (eq method :xhtml) implicit-p (%principal-version-1.0-p stylesheet))
          (setf method :xml))
        (if (eq method :xml)
            spec
            (let ((copy (copy-xslt-output-spec spec)))
              (setf (xslt-output-spec-method copy) method)
              copy)))))

(defun %spec-with-default-version (spec stylesheet)
  "SPEC as it is when it names a version, or when no STYLESHEET's output
   definition is being written; otherwise a copy whose version is the
   host's default output version, when that is not the serializer's own
   1.0 — the answer of its one owner, FN::DEFAULT-OUTPUT-VERSION-PARAMETER,
   which gives none under the html method (decision of 2026-11-09).

   XSLT 3.0 §26 (spec:xslt-30#serialization) makes the version attribute's
   default implementation-defined: here it is the host's, \"1.0\" unless a
   host binds FN::*DEFAULT-OUTPUT-VERSION* (internal record of 2026-11-14, decision of 2026-11-10), as a
   query result's is (internal record of 2026-11-14, decision of 2026-11-09). Serialization 3.1 §5.1.1
   (spec:ser-31#XML_VERSION): the version written `MUST correspond to the
   version of XML that the serializer used', so the spec carries it to every
   check and writer after this. fn:serialize and the json and adaptive
   methods' node serializations name no stylesheet, and keep their own
   default, 1.0. Until 2026-11-15 a stylesheet's output definition without a
   version was written as 1.0 whatever the host bound."
  (let ((default (and stylesheet
                      (null (xslt-output-spec-version spec))
                      (cl-xml-vocabularies/fn::default-output-version-parameter
                       (and (eq (xslt-output-spec-method spec) :html)
                            '(("method" . "html")))))))
    (if default
        (let ((copy (copy-xslt-output-spec spec)))
          (setf (xslt-output-spec-version copy) (cdr default))
          copy)
        spec)))

(defun %encoding-supported-p (name)
  "Can this serializer write NAME? Babel's encodings and SBCL's external
   formats both serve (%ENCODING-REPERTOIRE asks SBCL; Shift_JIS and
   EUC-JP are SBCL's alone)."
  (let ((key (intern (string-upcase (xsl-trim name)) :keyword)))
    (or (ignore-errors (babel-encodings:get-character-encoding key))
        (ignore-errors (host:get-external-format key)))))

(defun %decimal-version (s)
  "S, a version as written (`4.01', ` 5 '), as a rational, or NIL when
   it is no decimal."
  (let ((s (and s (xsl-trim s))))
    (when (and s (plusp (length s))
               (every (lambda (c) (or (digit-char-p c) (char= c #\.))) s)
               (<= (count #\. s) 1)
               (digit-char-p (char s 0)))
      (let* ((dot (position #\. s))
             (int (parse-integer s :end dot))
             (frac (if dot (subseq s (1+ dot)) "")))
        (+ int (if (plusp (length frac))
                   (/ (parse-integer frac) (expt 10 (length frac)))
                   0))))))

(defun %html-requested-version (spec)
  "Serialization 3.1 §7.4.1's requested HTML version as a rational:
   html-version, else version; NIL when neither is given."
  (%decimal-version (or (xslt-output-spec-html-version spec)
                        (xslt-output-spec-version spec))))

(defun %result-root-children (result-doc)
  "RESULT-DOC's children when it is a document node, else NIL."
  (and (nav:node-p result-doc)
       (eq (nav:node-type result-doc) :document)
       (nav:child-nodes result-doc)))

(defun %check-html-content (node version &optional (written version))
  "Serialization 3.1 §7.3 over the tree under NODE: a C0/C1 control in
   text or an attribute value below HTML5 is SERE0014; `>' in a
   processing instruction's content is SERE0015, at any version
   (XSLT30TS output-0195, output-0196). VERSION is the requested version
   as a rational (%DECIMAL-VERSION), WRITTEN as written — the one the
   SERE0014 message names, `4.01' and not 401/100 (internal record of 2026-11-25, decision
   799).

   Nothing to refuse, no walk: at 5.0, or with no version asked, only a
   processing instruction can be, and a piece document knows whether it
   holds one (DOM::%PIECE-HOLDS-PI-P). Until internal record of 2026-12-02 R5 the walk decoded
   every text and attribute value for a SERE0014 it could not raise, an
   eighth of prettyprint's serialisation."
  (let ((controls-refused-p (and version (< version 5))))
    (labels ((bad-char-p (c)
               ;; the one set, which the octet sink asks too (internal record of 2026-11-12)
               (cl-xml-vocabularies/dom::%html4-forbidden-code-p (char-code c)))
             (check-text (n)
               (when controls-refused-p
                 (let ((bad (find-if #'bad-char-p (nav:string-value n))))
                   (when bad
                     (xslt-error "SERE0014 — the html output method (version ~a) cannot write the control character ~
                                  #x~x"
                                 written (char-code bad))))))
             (walk (n)
               (case (nav:node-type n)
                 (:text (check-text n))
                 (:processing-instruction
                  (when (find #\> (nav:string-value n))
                    (xslt-error "SERE0015 — the html output method cannot write `>' inside a processing instruction")))
                 ((:element :document)
                  (when (eq (nav:node-type n) :element)
                    (mapc #'check-text (nav:attributes n)))
                  (mapc #'walk (nav:child-nodes n))))))
      (when (or controls-refused-p
                (not (nav:piece-node-p node))
                (cl-xml-vocabularies/dom::%piece-holds-pi-p node))
        (walk node)))))

(defun %check-xml-parameters (spec result-doc)
  "CHECK-SERIALIZATION-PARAMETERS for the xml and xhtml methods: the XML
   version (SESU0013), omit-xml-declaration's two conflicts (SEPM0009),
   and a doctype-system or standalone over a result that is no
   single-rooted document (SEPM0004)."
  (let ((version (xslt-output-spec-version spec)))
    (when (and version (not (member (xsl-trim version) '("1.0" "1.1") :test #'equal)))
      (xslt-error "SESU0013 — XML version ~s is not supported" version))
    (when (and (xslt-output-spec-omit-xml-declaration spec)
               (or (xslt-output-spec-standalone spec)
                   (and version (not (equal (xsl-trim version) "1.0"))
                        (xslt-output-spec-doctype-system spec))))
      (xslt-error "SEPM0009 — omit-xml-declaration with standalone, or with version ~a and a doctype-system"
                  (or version "1.0")))
    (when (or (xslt-output-spec-doctype-system spec) (xslt-output-spec-standalone spec))
      (let ((children (%result-root-children result-doc)))
        (when (or (find :text children :key #'nav:node-type)
                  (> (count :element children :key #'nav:node-type) 1))
          (xslt-error "SEPM0004 — doctype-system or standalone with a result that is not a single-rooted document"))))))

(defun %check-html-parameters (spec result-doc)
  "CHECK-SERIALIZATION-PARAMETERS for the html method: the requested
   version (SESU0013 outside 4.0 / 4.01 / 5.0), then the tree
   (%CHECK-HTML-CONTENT)."
  (let ((v (%html-requested-version spec))
        (written (or (xslt-output-spec-html-version spec) (xslt-output-spec-version spec))))
    (when (and written (not (member v '(4 401/100 5))))
      (xslt-error "SESU0013 — HTML version ~s is not supported" written))
    (%check-html-content result-doc v written)))

(defun check-serialization-parameters (spec result-doc)
  "The serialization errors Serialization 3.1 §3 defines over the
   PARAMETERS, and the two Serialization 3.1 §7.3 defines over an html
   tree, raised before a byte is written:

   - SESU0007: an encoding this serializer cannot write (output-0184/0185);
   - SESU0011: a normalization-form it does not support, as the one door
     DOM::%NORMALIZATION-KEYWORD answers for the method: NFC, NFD, NFKC and
     NFKD everywhere, and fully-normalized under xml and xhtml only, whose
     SERE0012 check the writer makes (output-0193; internal record of 2026-10-30 — this list
     was a second one, refusing fully-normalized outright);
   - the xml / xhtml ones, %CHECK-XML-PARAMETERS (output-0182/0183,
     0186/0187);
   - the html ones, %CHECK-HTML-PARAMETERS (output-0194/0195/0196)."
  (let ((method (xslt-output-spec-method spec))
        (encoding (xslt-output-spec-encoding spec))
        (nf (xslt-output-spec-normalization-form spec)))
    (when (and (member method '(:xml :xhtml :html :text)) encoding
               (not (%encoding-supported-p encoding)))
      (xslt-error "SESU0007 — the ~s encoding is not supported" encoding))
    (cl-xml-vocabularies/dom::%normalization-keyword nf (or method :xml))
    (case method
      ((:xml :xhtml) (%check-xml-parameters spec result-doc))
      (:html (%check-html-parameters spec result-doc)))))

(defun %serialize-result (result-doc output-spec &optional stylesheet)
  "Serialize RESULT-DOC as a string, honouring OUTPUT-SPEC (may be
   NIL — defaults to XML). STYLESHEET is consulted by proxies that
   resolve named declarations (character-maps today; attribute-set
   references may follow). Dispatches on METHOD:

     :xml   — canonical XML serialization with full proxy pipeline.
     :text  — concatenate all text content of the result; skip markup
              entirely (§20.4). The MARKUP-shaped proxies (empty-
              element policy, CDATA-section wrapping, HTML raw-text)
              are skipped — there is no markup for them to act on. A
              character map is not one of those: section 20's
              character maps substitute over serialised CONTENT, which
              text output still produces, and PIECE-TO-XML-OCTETS
              applies one for :text the same as for :xml.
     :html
     :xhtml — same XML base pipeline, with method-specific proxies
              (empty-element policy today)."
  ;; A result serialized from the raw sequence already (a JSON
  ;; xsl:result-document with build-tree no) is its own text.
  (when (raw-serialized-result-p result-doc)
    (return-from %serialize-result (raw-serialized-result-text result-doc)))
  ;; A result document carrying its OWN output definition — an
  ;; xsl:result-document's format= / serialization attributes (XSLT
  ;; 3.0 §25.1), noted by NOTE-RESULT-OUTPUT-SPEC — is serialized by
  ;; that definition, whatever spec the caller passes: the caller's is
  ;; the stylesheet's unnamed definition, which governs only the
  ;; documents that named nothing else.
  ;; …and, a stylesheet's definition naming no version, the host's default
  ;; output version (%SPEC-WITH-DEFAULT-VERSION; internal record of 2026-11-14, decision of 2026-11-10)
  (let ((spec (%spec-with-default-version
               (%spec-with-default-method
                (or (result-output-spec result-doc)
                    output-spec
                    (make-xslt-output-spec))
                result-doc
                stylesheet
                ;; implicit: no xsl:result-document gave it its own definition
                (null (result-output-spec result-doc)))
               stylesheet)))
    ;; Serialization 3.1 §5.1.8, verbatim: `In Namespaces in XML 1.0,
    ;; prefix undeclaration is not possible. If the output method is XML
    ;; or XHTML, the value of the undeclare-prefixes parameter is one of
    ;; yes, true or 1, and the value of the version parameter is 1.0, a
    ;; serialization error [err:SEPM0010] results; the serializer MUST
    ;; signal the error.' Absent version IS 1.0, and this serializer
    ;; writes no other, so the parameter can only ever be asked for
    ;; here to be refused. Until 2026-09-23 it was carried and ignored
    ;; (SaxonJ-HE 13.0 raises it; found opening the Rust tier's
    ;; undeclare-prefixes door).
    (when (and (xslt-output-spec-undeclare-prefixes spec)
               (member (xslt-output-spec-method spec) '(:xml :xhtml))
               (member (xslt-output-spec-version spec) '(nil "1.0") :test #'equal))
      (xslt-error "SEPM0010 — undeclare-prefixes=\"yes\" with XML version 1.0: ~
                   prefix undeclaration is not possible in Namespaces in XML 1.0"))
    (check-serialization-parameters spec result-doc)
    ;; :json — Serialization 3.1 §9 over the result TREE: a node "is
    ;; serialized to a JSON string by outputting the result of
    ;; serializing the node using the method specified by the
    ;; json-node-output-method parameter" (xml by default). The raw
    ;; result of a transform whose top-level sequence is a map or an
    ;; array never reaches here — the tree builder refuses those as
    ;; node content (XTDE0450) — and is recorded as open
    ;; (json-serialization arc, 2026-09-16); this arm is the node case,
    ;; which is what a method="json" principal result IS once it has
    ;; been built as a tree.
    (when (member (xslt-output-spec-method spec) '(:json :adaptive))
      (return-from %serialize-result
        (serialize-raw-items (list result-doc) spec stylesheet)))
    ;; A piece result — every result the transform produces since the
    ;; builder moved to pieces — takes the dependency-free serialiser,
    ;; now unconditionally. The `else` arm that materialised it into
    ;; STP for the fxml proxy chain when the spec named character maps
    ;; is gone with the chain (docs/serialiser-scope.md): character
    ;; maps are in PIECE-TO-XML-OCTETS, and STYLESHEET is what resolves
    ;; their names.
    (cond
      ((nav:piece-node-p result-doc)
       (serialize-piece-result result-doc spec stylesheet))
      ;; Any OTHER navigator-readable tree — a scaffold document, a
      ;; caller's fxml tree — is copied into a piece document under
      ;; the sink protocol and serialised from there. This is what
      ;; SERIALIZE-ITEMS-FOR-FN already did for fn:serialize; now it is
      ;; the general rule, and it needs no library.
      ((nav:node-p result-doc)
       (let ((b (nav:make-piece-builder)))
         (let ((nav:*sink* b))
           (nav:sink-copy result-doc))
         (serialize-piece-result (nav:piece-builder-root b) spec stylesheet)))
      ;; Until internal record of 2026-12-06 (decision of 2026-12-06) a tree with a serialiser of its
      ;; OWN — the STP result-builder's document, the optional xslt-stp
      ;; system's — went to that (SERIALIZE-NATIVELY), and so did anything
      ;; else, refused there as a NO-APPLICABLE-METHOD. The sink is
      ;; retired; what is not a node is refused by name.
      (t (error "SERIALIZE-RESULT: ~S is not a result tree: it serializes a node ~
                 (a piece result, or any tree the navigator reads)"
                result-doc)))))

(defun serialize-result (result-doc output-spec &optional stylesheet)
  "Serialize RESULT-DOC as a string, honouring OUTPUT-SPEC (may be NIL —
   defaults to XML), under the language version STYLESHEET's
   transformation ran under: %SERIALIZE-RESULT does the work.

   Serialization 4.0's rules where they differ from 3.1's — the HTML5
   `<meta charset>' among them — are chosen by CK:*LANGUAGE-VERSION* at the
   serializer's doors (:SERIALIZATION-40). TRANSFORM and TRANSFORM-PREPARED
   bind it from the stylesheet (CK:LANGUAGE-VERSION-FOR with
   STYLESHEET-LANGUAGE-VERSION), but a result is serialized after they
   return, outside that binding — so a version=\"4.0\" stylesheet's output
   was serialized under 3.1's rules (XSLT 4.0 output-0800..0814). The same
   owner is asked here, and a 3.0 stylesheet keeps the version in force
   (X48c, 2026-10-18). The serializer recurses on depth, outside any engine
   scope, so a control stack it runs out of is XPDY0130 here, an ERROR
   (NAV:CALL-CONVERTING-STACK-EXHAUSTION, internal record of 2026-12-15)."
  (let ((ck:*language-version*
          (ck:language-version-for nil (and stylesheet (stylesheet-language-version stylesheet)))))
    (nav:call-converting-stack-exhaustion
     (lambda () (%serialize-result result-doc output-spec stylesheet)))))

(defmacro ask-result-tree (bytes)
  "Ask the evaluation's ledger for BYTES an XSLT result tree is about to
   hold, by the name `an XSLT result tree', BEFORE the sink is written
   (internal record of 2026-11-24, decision of 2026-11-23; NAV:METER-ASK, which reads the deadline too).
   The APPEND-* functions are XSLT's one door to the bound sink — a result
   document, a temporary tree (XSLT 3.0 §9.4), a text or item builder — and
   each asks, not knowing which: a node NODE (EVAL's byte model), a
   character CHAR, a copy what LEDGER-NODE-BYTES says it holds. With no
   ledger kept, one test of NAV:*LEDGER*, BYTES not evaluated."
  `(nav:meter-ask ,bytes "an XSLT result tree"))

;;; ===================================================================
;;; Insertion primitives
;;; ===================================================================

(defun append-element (builder namespace-uri local-name prefix)
  "Create a new element, append it to the current parent, push it as
   the new current. Returns the element. Ends any pending atomic run
   (§5.7.1 — a node boundary is not an atomic contribution)."
  (refuse-node-in-item-builder builder "an element")
  (when (text-builder-p builder)
    (xslt-error
      "attempted to create element `~A' where only text is allowed ~
       (err:XTDE0420)" local-name))
  (clear-pending-atomic)
  (separate-top-level-item builder)
  (ask-result-tree xeval::+ledger-node+)
  (nav:sink-start-element namespace-uri local-name prefix))

(defun pop-element (builder)
  "Close the most recent element — current returns to its parent.
   Ends any pending atomic run — see APPEND-ELEMENT."
  (clear-pending-atomic)
  (nav:sink-end-element))

;;; ===================================================================
;;; Cross-instruction atomic space-joining (XSLT 3.0 §5.7.2)
;;; ===================================================================
;;;
;;; §5.7.1 rule 2: a sequence constructor's content is conceptually
;;; ONE sequence — every child instruction's contribution concatenated
;;; — and adjacent ATOMIC VALUES in THAT sequence get exactly one
;;; space between them before text nodes are built. EMIT-RESULT-
;;; SEQUENCE already joins atomics within ONE instruction's own
;;; result; what was missing is the join ACROSS sibling instructions,
;;; because each instruction flushes its own run independently and the
;;; sink then MERGES the resulting text nodes with no separator (the
;;; correct, deliberate behaviour for genuine text-node content — see
;;; APPEND-TEXT below).
;;;
;;; *PENDING-ATOMIC* answers "did the CURRENT sink's last append end an
;;; atomic run that has not yet been followed by anything?" — an
;;; EQ-WEAK hash table keyed by SINK IDENTITY, one entry per sink with
;;; a run pending. Every *SINK*-rebinding site (RTFs, temporary trees,
;;; WITH-VALIDATED-CONSTRUCTION, text builders, …) gets a fresh sink
;;; object, so honor, set AND clear all address only the current
;;; sink's entry: a nested extent can neither see the outer flag nor
;;; destroy it — no rebinding discipline needed at any of those
;;; sites, no sink-class changes. (The first cut was a single
;;; (sink . t) cell, identity-keyed on honor only; its unconditional
;;; clear let a nested construction — an xsl:variable with a literal
;;; body, an xsl:message — clobber the OUTER sink's pending state, so
;;; `seq(1), variable, seq(2)` lost its space. Saxon-confirmed
;;; defect; a keyed clear alone would still lose the outer entry to
;;; an inner atomic SET, hence per-sink entries. Weakness on the key
;;; lets dead sinks' entries evaporate with them.)
;;;
;;; APPEND-ATOMIC-TEXT is the ONLY setter; every other wrapper below
;;; clears the current sink's entry — a text node, an element, an
;;; attribute, a copied node, any structural boundary all end an
;;; atomic run per XDM (verified against a 6-case probe matrix at
;;; scope time: adjacent xsl:value-of text nodes stay unspaced; an
;;; atomic followed by a text node gets no separator; a literal text
;;; node breaks a run in progress).

(defvar *pending-atomic* (host:make-hash-table* :test 'eq :weakness :key)
  "EQ-weak table sink → T: present iff that sink's last append was an
   atomic-value contribution (APPEND-ATOMIC-TEXT) not yet followed by
   anything. Consulted and re-set by APPEND-ATOMIC-TEXT itself;
   cleared (for the current sink only) by every other append/pop
   primitive in this file.")

(defun clear-pending-atomic ()
  "End the current sink's pending atomic run, if it has one. The table is
   EMPTY unless an atomic contribution is pending somewhere, and every
   element, attribute and text append and every element close asks: a
   REMHASH of a weak table takes SBCL's system lock (interrupts masked
   around it), 5% to 9% of a small transform that builds output and has no
   atomic run (internal record of 2026-11-30), so an empty table is not asked. Its count is a
   slot read, no lock; an entry the collector has not yet culled only
   sends the call to REMHASH, as before."
  (when (plusp (hash-table-count *pending-atomic*))
    (remhash nav:*sink* *pending-atomic*)))

(defvar *top-level-item-seen* (host:make-hash-table* :test 'eq :weakness :key)
  "EQ-weak table sink → T once a top-level ITEM has been appended to
   it, so the next top-level item is preceded by *ITEM-SEPARATOR*. The
   same shape as *PENDING-ATOMIC*, for the same reason: the builders
   have no slot for it and a transform may nest sinks.")

(defvar *item-separator-sink* nil
  "The ONE sink *ITEM-SEPARATOR* applies to — the result tree's own
   builder. A temporary tree, a text-only body, or a secondary result
   opened inside that tree has its own sink and is never separated by
   the outer document's parameter (only a FINAL result tree is
   normalized); EQ against this is the whole of that discipline.")

(defvar *item-separator* nil
  "Sequence normalization's item-separator for the final result tree
   being built — XSLT 3.0 §26.1: `used when the raw result is used to
   construct a result tree by applying sequence normalization', and
   Serialization 3.1 §2: `If there is an item-separator, then it is used
   not only between adjacent atomic values, but between any pair of
   items in the raw result' — as a TEXT NODE between them. NIL: absent,
   and only adjacent atomics get the single space (APPEND-ATOMIC-TEXT).
   Bound by CALL-WITH-TRANSFORM-SCOPE from the unnamed output
   definition, for the principal result; EXEC-RESULT-DOCUMENT rebinds
   the SINK for a document built apart. Read 2026-09-06 (XSLT30TS
   validation-0214/0215: `Validation applies after inserting item
   separators').")

(defun top-level-separator-regime-p (builder)
  "Is a separator regime in force for an append to BUILDER — a
   separator set, BUILDER the separated sink, and the insertion point
   at the top level? The question SEPARATE-TOP-LEVEL-ITEM answers with
   its side effect, asked WITHOUT it: EMIT-RESULT-SEQUENCE joins a run
   of adjacent atomics into one text before it appends, and under a
   separator the join is the separator, not §5.7.1's single space
   (Serialization 3.1 §2: between EVERY pair of items). Until
   2026-09-16 the run was space-joined and separated once as a whole
   (XSLT30TS result-document-0302 / 1403 / 1408–1410: `1 2' for `1|2')."
  (and *item-separator*
       (eq builder *item-separator-sink*)
       (nav:sink-top-level-p builder)
       t))

(defun separate-top-level-item (builder)
  "Called by every append primitive BEFORE it writes: when BUILDER is
   the separated sink (*ITEM-SEPARATOR-SINK*), a separator is in force,
   and the insertion point is the top level, emit *ITEM-SEPARATOR* as a
   text node ahead of any item but the first, and remember that an
   item has arrived. Returns T when a separator regime is in force for
   this append (so APPEND-ATOMIC-TEXT knows the space rule is
   superseded), NIL otherwise. An item INSIDE an element is not an item
   of the raw result and is never separated."
  (when (top-level-separator-regime-p builder)
    (when (gethash builder *top-level-item-seen*)
      (nav:sink-text *item-separator*))
    (setf (gethash builder *top-level-item-seen*) t)
    t))

(defvar *final-output-sink* nil
  "The sink currently receiving a FINAL result tree — XSLT 3.0's
   \"final output state\" (XSLT 3.0 §25.2 @final-output-state, Restrictions on the use of xsl:result-document), as opposed to temporary output
   state (an xsl:variable's temporary tree, a text/item sink, a
   validation buffer).

   Bound at exactly TWO sites, the two places a final result tree is
   created: CALL-WITH-TRANSFORM-SCOPE (the principal result) and
   EXEC-RESULT-DOCUMENT (a secondary result document). Everything
   else that rebinds NAV:*SINK* — every RTF builder, text sink, item
   sink, WITH-VALIDATED-CONSTRUCTION's buffer — leaves this alone, so
   FINAL-OUTPUT-STATE-P falls out of sink IDENTITY with no bookkeeping
   at any of those sites: the same trick *PENDING-ATOMIC* uses, and
   for the same reason (a nested extent gets a fresh sink object, so
   it simply stops being EQ).

   Read only by EXEC-TRY, to decide whether rollback-output=\"no\"
   has any effect: per XSLT 3.0 §8.3.1 @disables-recovery-when-final, Recovery of Result Trees, it disables recovery ONLY for a final
   result tree. The spec's own guidance depends on that distinction —
   \"it is still possible to ensure recovery of errors happens
   predictably by evaluating the potentially-failing code in temporary
   output state: typically, within an xsl:variable\" — which is only
   true if a temporary tree still rolls back.")

(defun final-output-state-p ()
  "T iff the current sink is receiving a final result tree (XSLT 3.0 §25.2 Restrictions on the use of xsl:result-document: final output state)."
  (and *final-output-sink* (eq nav:*sink* *final-output-sink*)))

(defun append-atomic-text (builder text)
  "Like APPEND-TEXT, but for a value that is an ATOMIC ITEM's string
   form (EMIT-RESULT-SEQUENCE's flushed run), not literal or copied
   text-node content. Honors *PENDING-ATOMIC* — a space precedes TEXT
   iff the CURRENT sink's immediately preceding append was itself an
   atomic contribution — then sets the flag for the next call to see.
   Honor-then-set order: two adjacent atomic runs get exactly one
   space, never a double space or a missing one."
  ;; Under an item-separator the separator stands between EVERY pair
  ;; of items, atomics included, and the single space is superseded
  ;; (Serialization 3.1 §2); APPEND-TEXT would separate again, so the
  ;; text goes to the sink directly.
  (cond
    ((separate-top-level-item builder)
     (clear-pending-atomic)
     (nav:sink-text text))
    (t
     (when (gethash nav:*sink* *pending-atomic*)
       (append-text builder " "))
     (append-text builder text)
     (setf (gethash nav:*sink* *pending-atomic*) t))))

(defvar *disable-output-escaping* nil
  "True while an xsl:text or xsl:value-of with disable-output-escaping=
   \"yes\" runs OUTSIDE temporary output state (EXEC-DISABLE-ESCAPING):
   APPEND-TEXT then hands its text to the sink as RAW (NAV:SINK-RAW-TEXT).
   XSLT 3.0 §26.2: `If output escaping is disabled for an xsl:value-of or
   xsl:text instruction evaluated when temporary output state is in
   effect, the request to disable output escaping is ignored.' A sink
   that is not a final result being serialized ignores it as well, by the
   sink protocol's default.")

(defvar *cdata-text* nil
  "True while an XSLT 4.0 xsl:text or xsl:value-of whose cdata attribute's
   effective value is yes runs (EXEC-CDATA): APPEND-TEXT then hands its text
   to the sink as a CDATA request (SINK-CDATA-TEXT): a piece tree records
   it, and its serializer honours it in a final result (a temporary tree's
   mark is not carried by the copy that is the only way out of one). spec:xslt-40#generating-cdata “Generating CDATA Sections”: `The cdata attribute, if its
   effective value is yes, is a request to the processor to serialize the
   text node as a CDATA section.'")

(defgeneric sink-cdata-text (sink string)
  (:documentation "Append STRING as text the serializer is asked to write as
   a CDATA section — spec:xslt-40#generating-cdata “Generating CDATA Sections”. `It is implementation-defined
   whether, and under what circumstances, the cdata attribute of the
   xsl:text and xsl:value-of instructions has any effect on the serialized
   output': here a final result tree records it (PB-APPEND-CDATA-TEXT, which
   the piece serializer reads) and an octet sink writes the section; any
   other sink — a sequence being collected, a tee, an STP tree — appends
   ordinary text, as the section expects of a text node that is `bound to
   a variable'. XSLT-specific like SINK-MARK-NON-INHERITING, so it lives
   here and not in src/dom/sink.lisp.")
  (:method ((sink t) string) (nav:%sink-text sink string))
  (:method ((sink nav:piece-builder) string) (nav:pb-append-cdata-text sink string))
  (:method ((sink cl-xml-vocabularies/dom::octet-sink) string)
    (%octet-sink-cdata-text sink string)))

(defun %octet-sink-cdata-text (sink string)
  "SINK-CDATA-TEXT on an octet sink: the section through the sink's own
   CDATA writer (the one cdata-section-elements uses, so `]]>' splits and an
   unrepresentable character is a reference outside the section), under
   the xml and xhtml methods (spec:xslt-40#generating-cdata “Generating CDATA Sections”: `The serialization method
   is xml or xhtml'). Ordinary text otherwise, and inside an element whose
   text is already CDATA or raw (a cdata-section-element; an html script
   or style), which the sink's own text event writes so."
  (let ((parent (first (cl-xml-vocabularies/dom::osink-stack sink))))
    (if (and (plusp (length string))
             (member (cl-xml-vocabularies/dom::osink-method sink) '(:xml :xhtml))
             (not (and parent (member (cl-xml-vocabularies/dom::oframe-text-mode parent)
                                      '(:cdata :raw)))))
        (progn
          (cl-xml-vocabularies/dom::%o-ensure-prologue sink)
          (when parent
            (cl-xml-vocabularies/dom::%o-close-start-tag sink parent)
            (setf (cl-xml-vocabularies/dom::oframe-has-content parent) t
                  (cl-xml-vocabularies/dom::oframe-saw-text parent) t))
          (cl-xml-vocabularies/dom::%o-cdata
           sink (cl-xml-vocabularies/dom::%o-normalized sink string)))
        (nav:%sink-text sink string))))

(defun append-text (builder text)
  "Append text content at the current insertion point. Per XSLT 2.0
   §5.7.1 @adjacent-text-merged, adjacent text nodes in the result tree are MERGED — rather
   than creating many small text children, we extend the current
   element's trailing text node if one exists. This matches what
   canonicalized serialization expects and makes assert-xml tests
   compare structurally.

   THE MERGE IS BUFFERED. It used to be
   `(setf (stp:data last) (concatenate 'string (stp:data last) text))`,
   which copies the whole accumulated run per append AND makes
   cxml-stp re-validate every character of it (XML-CHARACTERS-P) — so
   a template writing n values into one parent did O(total²) work.
   Measured on `//book[@price > 50]` over 2000 books: 51.6 ms, with
   XML-CHARACTERS-P at 31% of the profile and string allocation
   beneath it.

   So a run accumulates in an adjustable buffer and reaches stp ONCE,
   at the next insert, pop, or read. The node is created and inserted
   at the START of the run, so its position and identity are fixed
   from the first character.

   CLEARS the current sink's *PENDING-ATOMIC* entry: literal/copied
   text-node content is not an atomic contribution — an xsl:value-of
   immediately after an xsl:sequence gets no separator (both end up
   as merged text, per the probe matrix). APPEND-ATOMIC-TEXT calls
   this function for the actual text it emits too, but re-sets the
   entry itself AFTER that call returns, so the clear here never
   fights it — the entry's final state is always whatever the LAST
   caller (APPEND-TEXT here, or APPEND-ATOMIC-TEXT after it) left."
  (clear-pending-atomic)
  ;; A text node is an item of the raw result too (§26.1 separates
  ;; `any pair of items'); the top-level test inside makes an
  ;; element's own text content exempt.
  (when (and text (plusp (length text)))
    (separate-top-level-item builder))
  (when (and text
             (or (> (length text) 0)
                 ;; A collecting sink gets the zero-length text node
                 ;; too. `An xsl:text element may be empty, in which
                 ;; case the result of evaluating the instruction is a
                 ;; text node whose string value is the zero-length
                 ;; string' (XSLT 3.0 §11.4.2), and a text value
                 ;; template's result `is a (possibly zero-length) text
                 ;; node' (§5.6.2) — as an ITEM of a sequence it exists
                 ;; and is counted. Only when the sequence forms a
                 ;; node's content does §5.7.1 @empty-text-removed remove it, and that is
                 ;; its step 6, AFTER step 3 has joined `consecutive'
                 ;; strings: a zero-length text node between two
                 ;; atomics keeps them from being consecutive. Dropping
                 ;; it here for every sink cost a typed variable one
                 ;; item and put a separator between `|' and `'' in
                 ;; XSLT30TS on-empty-113a (the drop) while 113b (the
                 ;; text node is on the other side) showed the space
                 ;; the WG does expect. A tree sink still skips it:
                 ;; the CLEAR above is the whole of its contribution.
                 (nav:sink-collecting-items-p builder)))
    (ask-result-tree (+ xeval::+ledger-node+ (* xeval::+ledger-char+ (length text))))
    (cond (*cdata-text* (sink-cdata-text nav:*sink* text))
          (*disable-output-escaping* (nav:sink-raw-text text))
          (t (nav:sink-text text)))))

(defvar *document-content* nil
  "Where the content of a DOCUMENT node is being written: (SINK .
   OPEN-ELEMENT), the sink and its open element (NAV:SINK-OPEN-ELEMENT,
   NIL at a document's own level) when that content began. Bound by the
   constructors of a document node that XSLT 3.0 §5.7.1 governs — a
   temporary tree (EVALUATE-RTF, which xsl:document shares), xsl:copy of
   a document node, xsl:result-document — and read by
   REFUSE-DOCUMENT-CONTENT-NODE. An element opened inside changes the
   open element, and another sink (a sequence being collected, a detached
   attribute's scaffold) is not the one recorded, so only a node added AT
   the document's own level matches.")

(defun refuse-document-content-node (what name)
  "XSLT 3.0 §5.7.1 [ERR XTDE0420]: `the result sequence used to construct
   the content of a document node contains a namespace node or attribute
   node'. Asked where an attribute or namespace node is added; raises when
   *DOCUMENT-CONTENT* says the addition is at a document node's own level.
   Never raised until 2026-09-25: a temporary tree or xsl:document kept the
   node on its root (and dropped it), and an xsl:copy of a document node
   inside an element GAVE IT TO THAT ELEMENT — `<out><xsl:copy><xsl:attribute
   name='a'/></xsl:copy></out>' was `<out a=\"1\"/>' (XSLT30TS copy-1210,
   copy-4601, error-0420a/b; SaxonJ-HE 13.0 raises; found by the Rust
   tier, which raised it all along)."
  (let ((dc *document-content*))
    (when (and dc
               (eq (car dc) nav:*sink*)
               (eql (cdr dc) (nav:sink-open-element)))
      (xslt-error "XTDE0420 — ~a ~@[`~a' ~]in the content of a document node (XSLT 3.0 §5.7.1)"
                  what name))))

(defun refuse-final-result-top-node (what name)
  "SENR0001 when an attribute or namespace node is added at the TOP LEVEL of a final result
   tree being built — the principal result's own builder (*ITEM-SEPARATOR-SINK*) building a
   tree, not a sink collecting the raw sequence's items. spec:xslt-30#result-tree-construction (cites):
   “More specifically, the process raises a serialization error if any item in the raw result
   is an attribute node, a namespace node, or a function”, and Serialization 3.1's SENR0001:
   “It is an error if an item in S6 in sequence normalization is an attribute node or a
   namespace node.” Decision of 2026-12-07. A raw result delivered as it is (fn:transform's raw
   delivery: a SEQUENCE-SINK) keeps the node; a temporary tree, xsl:document and
   xsl:result-document refuse it first as XTDE0420 (REFUSE-DOCUMENT-CONTENT-NODE). Until
   internal record of 2026-12-07 the node was kept on the result document's root, which serializes no attribute
   and no namespace: dropped in silence (`<xsl:attribute name=\"a\"/>' alone serialized as
   nothing, and after `<e/>' as `<e/>')."
  (let ((sink nav:*sink*))
    (when (and sink
               (eq sink *item-separator-sink*)
               (not (nav:sink-collecting-items-p sink))
               (nav:sink-top-level-p sink))
      (xslt-error "SENR0001 — ~a ~@[`~a' ~]at the top level of the principal result cannot be ~
                   serialized (sequence normalization)"
                  what name))))

(defun refuse-late-attribute (what name)
  "XSLT 3.0 §5.7.1 @xtde0410 [ERR XTDE0410]: `the sequence used to construct the
   content of an element node contains a namespace node or attribute node
   that is preceded in the sequence by a node that is neither'. The sink
   knows whether its open element has a child yet
   (NAV:SINK-CONTENT-STARTED-P); zero-length text never reaches it
   (APPEND-TEXT drops it for a tree), which is §5.7.1's @order-of-operations order — removed
   BEFORE the check. Until 2026-09-19 the piece builder kept the attribute
   in a late-attribute side table and the transform went on (XSLT30TS
   attribute-0803/0804/0805, copy-4701/4702, error-0410a; SaxonJ-HE 13.0
   raises)."
  (when (nav:sink-content-started-p)
    (xslt-error "XTDE0410 — ~a ~@[`~a' ~]is added to an element after its content ~
                 has begun (XSLT 3.0 §5.7.1)"
                what name)))

(defun %constructed-attribute-value (namespace-uri local-name value)
  "VALUE, normalised when the attribute constructed is xml:id — XSLT 3.0
   §11.3: `If the name of a constructed attribute is xml:id, the processor
   must perform attribute value normalization by effectively applying the
   normalize-space function to the value of the attribute ... This applies
   whether the attribute is constructed using the xsl:attribute
   instruction or whether it is constructed using an attribute of a
   literal result element.' xsl:attribute kept the value as given until
   2026-10-07; a literal result element's was right only because the
   stylesheet's parser normalises xml:id (%XML-ID-NORMALIZED). A COPY does
   not come through here — §11.9.1 leaves it implementation-defined."
  ;; the NAME by its symbol (invariant I2, guard 26), built only for a
  ;; two-character local name
  (if (and (stringp value) (= (length local-name) 2)
           (eq (cl-xml-vocabularies/eqname:name-symbol
                (concatenate 'string "Q{" (or namespace-uri "") "}" local-name))
               (cl-xml-vocabularies/eqname:name-symbol
                "Q{http://www.w3.org/XML/1998/namespace}id")))
      (format nil "~{~a~^ ~}"
              (remove "" (uiop:split-string value :separator '(#\Space #\Tab #\Newline #\Return))
                      :test #'string=))
      value))

(defun append-attribute (builder namespace-uri local-name prefix value)
  "Add an attribute to the current element. Ends any pending atomic
   run — see APPEND-ELEMENT."
  (refuse-node-in-item-builder builder "an attribute")
  (when (text-builder-p builder)
    (xslt-error
      "attempted to create attribute `~A' where only text is allowed ~
       (err:XTDE0410)" local-name))
  (refuse-document-content-node "an attribute" local-name)
  (refuse-final-result-top-node "an attribute" local-name)
  (refuse-late-attribute "an attribute" local-name)
  (clear-pending-atomic)
  (let ((value (%constructed-attribute-value namespace-uri local-name value)))
    (ask-result-tree (+ xeval::+ledger-node+ (* xeval::+ledger-char+ (length value))))
    (nav:sink-attribute namespace-uri local-name prefix value)))

(defun copy-namespace-nodes (builder bindings own-prefix)
  "§11.9.1 / §6.6.1: a shallow copy carries the source element's
   namespace nodes — every in-scope BINDING except the one the copy's
   own NAME declares. Re-declaring that one is what STP rejects, and
   the only condition the per-binding path could raise; it is tested
   for rather than discharged, because a catch-all here would be one
   more the engine cannot account for. An undeclared default is no
   namespace node and is not carried: the copy inherits its new parent's
   (NAV:*STYLESHEET-NAMESPACE-NODES*).

   The piece builder takes the whole list at once (PB-DECLARE-
   NAMESPACES): BINDINGS from a scaffold is a shared scope object, and
   recording it as one object is what lets both the builder and the
   serialiser stop re-checking thirty bindings per element. Measured
   2026-08-18 on an identity transform of the 3 MB benchmark document: this loop and the
   emitter's mirror of it were 55% of the whole transform."
  (when bindings
    (let ((nav:*stylesheet-namespace-nodes* t))
      (nav:sink-namespaces bindings :skip-prefix own-prefix))))

(defun append-namespace (builder prefix uri)
  "Declare a namespace binding on the current element.

   PREFIX may be the empty string (default-namespace declaration) or a
   non-empty NCName. URI may be the empty string here — legal for the
   default prefix (un-declaring a default namespace via ordinary
   namespace fixup/copy) and, in this generic path, not policed for
   any other prefix either. XTDE0920/XTDE0930 are a DIFFERENT,
   NARROWER rule that belongs to the xsl:namespace INSTRUCTION
   specifically (a zero-length URI is illegal there regardless of
   prefix, including default) — EXEC-XSL-NAMESPACE checks it before
   ever calling this function, so it never reaches here.

   Declared through the sink (NAV:SINK-NAMESPACE): the binding becomes
   a namespace node of the current element, so serialization emits an
   `xmlns[:prefix]=URI` attribute without affecting any element's QName
   resolution; a conflicting redeclaration the sink answers NIL is
   refused here as XTDE0430."
  (refuse-node-in-item-builder builder "a namespace node")
  (when (text-builder-p builder)
    (xslt-error
      "xsl:namespace not allowed here (err:XTDE0410)"))
  ;; The sink answers NIL on a conflicting redeclaration; the code for
  ;; that is XSLT's (§11.7), so it is raised here and not in the sink.
  (refuse-document-content-node "a namespace node" (and prefix (plusp (length prefix)) prefix))
  (refuse-final-result-top-node "a namespace node" (and prefix (plusp (length prefix)) prefix))
  (refuse-late-attribute "a namespace node" (and prefix (plusp (length prefix)) prefix))
  (clear-pending-atomic)
  (unless (nav:sink-namespace prefix uri)
    (xslt-error "XTDE0430 — namespace ~:[(default)~;~:*~A~] cannot be ~
                 bound to ~S here: it conflicts with a declaration ~
                 already on the element"
                (and prefix (plusp (length prefix)) prefix) uri)))

(defun append-comment (builder text)
  "Ends any pending atomic run — see APPEND-ELEMENT."
  (refuse-node-in-item-builder builder "a comment")
  (when (text-builder-p builder)
    (xslt-error "comment not allowed here (err:XTDE0420)"))
  (clear-pending-atomic)
  (separate-top-level-item builder)
  (ask-result-tree (+ xeval::+ledger-node+ (* xeval::+ledger-char+ (length text))))
  (nav:sink-comment text))

(defun %adjust-pi-data (data)
  "DATA with every `?>` split by an inserted space. A processing-
   instruction's data cannot legally contain that sequence — it would
   terminate the instruction — so a value computed from an expression
   (unlike text deep-copied from a real, already-well-formed node,
   which can never contain it) must be adjusted before it becomes the
   node's actual string-value, not just at output time: XSLT30TS
   node-1906 asserts against the CONSTRUCTED node, via a structural
   tree compare, not against serialized text."
  (let ((pos (search "?>" data)))
    (if (null pos)
        data
        (with-output-to-string (out)
          (let ((start 0))
            (loop while pos
                  do (write-string data out :start start :end (1+ pos))
                     (write-char #\Space out)
                     (setf start (1+ pos))
                     (setf pos (search "?>" data :start2 start)))
            (write-string data out :start start))))))

(defun append-processing-instruction (builder target data)
  "Ends any pending atomic run — see APPEND-ELEMENT."
  (refuse-node-in-item-builder builder "a processing instruction")
  (when (text-builder-p builder)
    (xslt-error "processing-instruction not allowed here (err:XTDE0420)"))
  (clear-pending-atomic)
  (separate-top-level-item builder)
  (let ((data (%adjust-pi-data data)))
    (ask-result-tree (+ xeval::+ledger-node+ (* xeval::+ledger-char+ (+ (length target) (length data)))))
    (nav:sink-processing-instruction target data)))

(declaim (special *copy-namespaces*))   ; defvar below, referenced here

(defun append-copy-of (builder node)
  "Deep copy NODE into the result tree.

   - TEXT-BUILDER captures the string value.
   - Attribute nodes are ADDED as attributes to the current element
     (STP would reject them as children).
   - RTF fragments (docs rooted at `_xsl-rtf-fragment`) are unwrapped
     — their CHILDREN are copied, not the wrapper itself.
   - Everything else is deep-copied via the usual insert path.

   Ends any pending atomic run — see APPEND-ELEMENT. A copied node is
   never itself an atomic contribution, even when NODE happens to be
   an attribute or a text node copied by reference: it is EMIT-
   RESULT-SEQUENCE's job to route atomic ITEMS through APPEND-ATOMIC-
   TEXT before they ever reach here, so anything arriving at this
   function is already a real node."
  ;; Item and text sinks, and the piece builder (where a slice-node
  ;; subtree is THE BLIT), all answer this through the protocol. The
  ;; STP result-builder's copy is below, as its method.
  ;; A copied attribute or namespace node is content construction too
  ;; (copy-4702: copy-of @* after <child/>).
  ;; A namespace node copied into ELEMENT CONTENT is a namespace node of that
  ;; element: the door xsl:namespace and xsl:copy use (APPEND-NAMESPACE —
  ;; its placement checks, the fixup that renames a clashing element prefix
  ;; (XSLT 3.0 §5.7.3: `Namespace fixup may, if necessary to resolve
  ;; conflicts, change the namespace prefix contained in the QName value
  ;; that holds the name of an element'), and XTDE0430). The deep-copy
  ;; protocol below has no arm for it and dropped it in silence until
  ;; 2026-10-06 (XSLT30TS namespace-2001). A sink collecting ITEMS keeps the
  ;; node itself, through the protocol.
  (when (and (nav:node-p node) (eq (nav:node-type node) :namespace)
             (not (nav:sink-collecting-items-p nav:*sink*)))
    (return-from append-copy-of
      (append-namespace builder (or (nav:local-name node) "") (nav:string-value node))))
  (when (and (nav:node-p node) (member (nav:node-type node) '(:attribute :namespace)))
    (refuse-document-content-node (if (eq (nav:node-type node) :attribute) "an attribute" "a namespace node")
                                  (nav:local-name node))
    (refuse-final-result-top-node (if (eq (nav:node-type node) :attribute) "an attribute" "a namespace node")
                                  (nav:local-name node))
    (refuse-late-attribute (if (eq (nav:node-type node) :attribute) "an attribute" "a namespace node")
                           (nav:local-name node)))
  ;; A text node carrying the DISABLE-ESCAPING property (made by a d-o-e
  ;; instruction inside an `as=' sequence constructor) keeps it when added
  ;; to the result (XSLT 3.0 §26.2; XSLT30TS doe-0180..0186). Only one made
  ;; OUTSIDE temporary output state carries it, and nothing made there can
  ;; reach a variable body, so there is no state to test here.
  (when (nav:raw-text-node-p node)
    (return-from append-copy-of
      (let ((*disable-output-escaping* t))
        (append-text builder (nav:string-value node)))))
  (clear-pending-atomic)
  (separate-top-level-item builder)
  (let ((collecting (nav:sink-collecting-items-p nav:*sink*)))
    ;; a sink collecting items keeps the node itself: no copy to ask for
    (unless collecting
      (ask-result-tree (xeval::ledger-node-bytes node)))
    (let ((nav:*stylesheet-namespace-nodes* t))
      (nav:sink-copy node :copy-namespaces *copy-namespaces*))
    (when collecting (stamp-copied-item-base-uri nav:*sink* node))))

(defun stamp-copied-item-base-uri (sink origin &optional uri)
  "A PARENTLESS copy of ORIGIN — the item SINK, collecting a sequence,
   just received — takes ORIGIN's base URI, or URI when given. XSLT 3.0
   §11.9.1 (xsl:copy) / §11.9.2 (xsl:copy-of): `The base URI of a node is
   copied'; attached to a parent a copy inherits the parent's instead,
   which the tree already answers. Until 2026-09-29 a parentless copy's
   document had no base at all (XSLT30TS base-uri-024/053). A copy BY
   REFERENCE (a map's item sink pushes the node itself) is left alone."
  (when (and (nav:node-p origin)
             (member (nav:node-type origin) '(:element :document :processing-instruction)))
    (let ((copy (first (nav:item-sink-items sink))))
      (when (and copy (nav:node-p copy) (not (eq copy origin)))
        (setf (nav:base-uri copy)
              (or uri (cl-xml-vocabularies/fn::%effective-base-uri origin)))))))

;;; ===================================================================
;;; Internal helpers
;;; ===================================================================
(defvar *current-instruction* nil
  "The XSLT instruction currently executing, bound by
   execute-instruction.")

(defun make-qualified-name (prefix local-name)
  (if (and prefix (not (string= prefix "")))
      (concatenate 'string prefix ":" local-name)
      local-name))

;;; ===================================================================
;;; Cross-backend node copy
;;; ===================================================================
;;;
;;; Copies a node (element, text, attribute, comment, PI) from any
;;; navigator-supported backend into the result tree under construction
;;; (APPEND-COPY-OF: the piece builder blits a scaffold or piece subtree,
;;; or walks any other backend's; COPY-ANY-NODE-TO-STP in the optional
;;; xslt-stp system when the STP sink is the builder). Walks children
;;; recursively for elements.

(defvar *copy-namespaces* t
  "Whether a deep copy carries the source's namespace NODES.

   xsl:copy-of/@copy-namespaces and xsl:copy/@copy-namespaces, both
   defaulting to `yes`. With `no` only the namespaces needed by the
   element's and its attributes' own names survive — which is what
   naming the element with its prefix already gives us, so `no` is
   simply the absence of the extra declarations.

   A special rather than a parameter because the deep copy recurses
   through COPY-ANY-NODE-TO-STP from several call sites, and the
   setting applies to the whole subtree.")

(defun extract-prefix (qname)
  "Return the prefix portion of QNAME, or NIL."
  (when (and (stringp qname) (> (length qname) 0))
    (let ((colon (position #\: qname)))
      (when colon (subseq qname 0 colon)))))

;;; ===================================================================
;;; Whitespace-stripped source tree (xsl:strip-space / preserve-space)
;;; ===================================================================
;;;
;;; XSLT 2.0 §4.7 defines whitespace stripping as a pre-processing
;;; step on the source tree: whitespace-only text nodes are removed
;;; when their parent element is covered by xsl:strip-space. Ancestors
;;; with `xml:space="preserve"` override, keeping the subtree intact.
;;;
;;; We implement this by copying the navigator-polymorphic source into
;;; a piece document by one filtered blit, omitting stripped text nodes
;;; during the copy (STRIP-SOURCE-TREE; into cxml-stp until 2026-08-19).
;;; The result is then fed to the transform engine.

(defun whitespace-only-text-p (s)
  (every (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) s))

(defun element-strip-decision (elem rules)
  "Given an element and the stylesheet's strip-rules list — entries
   (KIND TEST SPECIFICITY PRECEDENCE) in declaration order — decide
   whether text children of ELEM should be stripped. Returns T for
   STRIP, NIL for PRESERVE (no rule matching is PRESERVE).

   The best match is §4.4.2's: a match of lower import precedence is
   ignored, then one of lower default priority (SPECIFICITY is that
   priority, rescaled); among what remains `the declaration that
   appears last in declaration order is used' — hence `>=' over the
   rules in order. Until 2026-09-19 precedence was not consulted at all
   and a tie went to preserve (SaxonJ-HE 13.0 arbitrated the
   precedence cells; the tie is the spec's own sentence)."
  (let ((best nil) (best-kind :preserve))
    (dolist (rule rules)
      (destructuring-bind (kind test spec &optional (precedence 0)) rule
        (when (and (rule-matches-element-p test elem)
                   (or (null best)
                       (> precedence (car best))
                       (and (= precedence (car best)) (>= spec (cdr best)))))
          (setf best (cons precedence spec) best-kind kind))))
    (eq best-kind :strip)))

(defun rule-matches-element-p (test elem)
  "TEST is one of PARSE-SPACE-TOKEN's shapes, prefixes already
   resolved to URIs at compile time: :any, a bare local-name string
   (an UNPREFIXED name, which matches elements in NO NAMESPACE — the
   default element namespace does not apply to strip-space's
   elements=, and neither does bare XPath's match-any-namespace
   leniency: XSLT30TS strip-space-018 declares `elements=\"a b c\"`
   under `xmlns=\"http://foo.uri/\"` and asserts the whitespace is
   KEPT), (:ns-wildcard uri), or (:qname uri local).

   Until 2026-09-18 the bare string matched any namespace, and this
   docstring called that deliberate. It is the same defect class as
   the descendant fast path's (naming truth table (A), closed the
   same day): an unprefixed name test is not a local-name test.

   Until 2026-08-19 :ns-wildcard was a documented placeholder always
   returning T (every element, any namespace) and :qname compared
   local name only, ignoring which namespace the prefix named
   entirely — see PARSE-SPACE-RULES's docstring for how the
   Swift/Saxon/CL differential found both."
  (cond
    ((eq test :any) t)
    ;; a name — bare (no namespace) or resolved — is EQ on ELEM's stored
    ;; NAME, the one name matcher's comparison (internal record of 2026-11-19); the wildcard
    ;; parts below compare a URI or a local part alone
    ((stringp test)
     (eq (nav:node-name-symbol elem) (nav:slice-name-test-symbol "" test)))
    ((and (consp test) (eq (car test) :ns-wildcard))
     (equal (or (nav:namespace-uri elem) "") (second test)))
    ((and (consp test) (eq (car test) :wildcard-local))
     (equal (nav:local-name elem) (second test)))
    ((and (consp test) (eq (car test) :qname))
     (eq (nav:node-name-symbol elem) (nav:slice-name-test-symbol (second test) (third test))))
    (t nil)))

(defun xml-space-preserve-p (elem)
  "T if ELEM has xml:space='preserve' — override for this subtree."
  (let ((a (xml-space-attribute elem)))
    (and a (equal (nav:string-value a) "preserve"))))

(defun xml-space-attribute (elem)
  "ELEM's xml:space attribute node, or NIL."
  (find-if (lambda (a)
             (and (equal (nav:local-name a) "space")
                  (equal (or (nav:namespace-uri a) "")
                         "http://www.w3.org/XML/1998/namespace")))
           (nav:attributes elem)))

(defun xml-space-preserving-p (elem)
  "T when ELEM's whitespace is kept by xml:space: §4.4.2 preserves a
   text node when `an ancestor element of the text node has an xml:space
   attribute with a value of preserve, and no closer ancestor element has
   xml:space with a value of default'. So the CLOSEST ancestor-or-self
   carrying xml:space decides (the navigator's ancestor axis is nearest
   first). Until 2026-09-19 any preserve anywhere above won, and an inner
   xml:space=\"default\" re-enabled nothing (XSLT30TS strip-space-022)."
  (let ((decider (find-if (lambda (a)
                            (and (eq (nav:node-type a) :element)
                                 (xml-space-attribute a)))
                          (nav:axis-ancestor-or-self elem))))
    (and decider (xml-space-preserve-p decider))))

(defun strip-input-annotations-per-stylesheet (source stylesheet)
  "XSLT 3.0 §4.4.1: SOURCE with its type annotations stripped when
   STYLESHEET declares input-type-annotations=\"strip\" — `the type
   annotation of every element node is set to xs:untyped ... every
   attribute node is set to xs:untypedAtomic' — and SOURCE itself
   otherwise. Read before the whitespace strip so the filtered blit
   copies the stripped column, never the typed one. A NIL SOURCE — a
   transform invoked with no global context item (streamable-147's
   initial template) — is NIL back.

   A stripped copy is a new document node: the dom's side tables follow it
   there (NAV:CARRY-STRIPPED-DOCUMENT-PROPERTIES), and fn's document URI
   (FN::*DOCUMENT-URIS*, which fn:doc records) here, so document-uri(/) of
   a stripped source answers what it answered before the strip (internal record of 2026-12-07,
   internal record of 2026-12-07 F3).
   spec:xslt-30#stripping-annotations (implements)"
  (if (and source
           (eq (xslt-stylesheet-input-type-annotations stylesheet) :strip)
           (eq (nav:node-type source) :document))
      (let ((stripped (nav:strip-input-annotations source))
            (uri (gethash source cl-xml-vocabularies/fn::*document-uris*)))
        (when (and uri (not (eq stripped source)))
          (setf (gethash stripped cl-xml-vocabularies/fn::*document-uris*) uri))
        stripped)
      source))

(defun simple-content-annotated-p (element)
  "Is ELEMENT annotated with a simple type, or a complex type with simple
   content? XSLT 3.0 §4.3: \"If an element in a source document has a
   type annotation that is a simple type or a complex type with simple
   content, then any whitespace text nodes among its children are
   preserved, regardless of any xsl:strip-space declarations.\" Not read
   by the strip until 2026-10-05: a validated source's firstName (simple)
   and familyName (simple content) lost their whitespace to
   strip-space elements=\"firstName familyName\" (XSLT30TS strip-space-008).
   An unvalidated element's xs:untyped resolves to no type: NIL."
  (let* ((ann (nav:type-annotation element))
         (type (and ann (xeval::%xsd-type-of-annotation (car ann) (cdr ann)))))
    (or (typep type 'xsd:xsd-simple-type)
        (and (typep type 'xsd:xsd-complex-type)
             (eq (xsd:xsd-complex-type-content-type type) :simple)))))

(defun strip-source-tree (source stylesheet)
  "Return SOURCE with whitespace-only text nodes stripped per
   STYLESHEET's strip-rules — as a PIECE document built by one filtered
   blit. If no rules apply, SOURCE itself, untouched and uncopied.

   ▶ Until 2026-08-19 this deep-copied the whole source INTO cxml-stp
   whenever any strip rule existed (COPY-TREE-STRIPPED, ~50 lines of
   node-by-node STP construction), so that `XSLT sees a consistent
   STP-backed input across all source backends`. That premise inverted
   the moment the result tree stopped being STP: the source became the
   LAST thing in a transform that was, and only when xsl:strip-space
   was in play. Now the strip is a KEEP-P over PB-FILTERED-BLIT — kept
   runs are blitted from the source octets, stripped text records are
   simply not emitted — and the answer navigates like any other piece
   document.

   The decision is unchanged and is made per text node: stripped iff
   whitespace-only, its parent's rule says :strip, and the closest
   ancestor (parent included) carrying xml:space does not say
   \"preserve\" (§4.4.2; XML-SPACE-PRESERVING-P).

   SOURCE may be NIL (context-item-enforcement-2026-08 stage 1: a
   transform invoked with no source document at all, per XSLT 3.0
   §2.3.2's initial-template-with-no-context-item form) — returned
   unchanged, there is nothing to strip."
  (when (null source)
    (return-from strip-source-tree nil))
  (let ((rules (xslt-stylesheet-strip-rules stylesheet)))
    ;; Fast path: no strip rules, and no whitespace that validation
    ;; emptied. Return source unchanged — every backend stays on its
    ;; native nodes and no copy is paid. An emptied node (XDM 3.1
    ;; const-psvi-text, then const-infoset-text) is no child of a
    ;; validated tree; the blit below drops it whatever the rules say.
    ;; Until 2026-10-06 a source the host had validated kept them as
    ;; children, and a built-in template copied their whitespace into
    ;; the result (XSLT30TS validation-0202: "  Brookline, MA, USA  ").
    (when (and (null rules)
               (not (and (nav:node-p source) (nav:emptied-whitespace-present-p source))))
      (return-from strip-source-tree source))
    (let ((builder (nav:make-piece-builder)))
      (nav:pb-filtered-blit
       builder source
       :keep-p (lambda (node)
                 (or (not (eq (nav:node-type node) :text))
                     (not (whitespace-only-text-p (nav:string-value node)))
                     (let ((parent (nav:parent-node node)))
                       (or (null parent)
                           (not (eq (nav:node-type parent) :element))
                           ;; preserved by the closest xml:space?
                           (xml-space-preserving-p parent)
                           ;; preserved by a simple-content type (§4.3)?
                           (simple-content-annotated-p parent)
                           ;; else: the parent's rule decides
                           (not (element-strip-decision parent rules)))))))
      (let ((doc (nav:piece-builder-root builder)))
        ;; The stripped copy is a NEW document: it keeps the source's
        ;; base URI, or fn:base-uri() / fn:document-uri() on its nodes
        ;; answer nothing (XSLT30TS evaluate-015, whose stylesheet
        ;; declares strip-space and asks base-uri(.) — 2026-09-07).
        (let ((base (nav:base-uri source)))
          (when base
            (setf (nav:base-uri doc) base)))
        ;; …and its unparsed entities: the stripped copy IS the source
        ;; document as far as the transformation can see.
        (nav:carry-unparsed-entities source doc)
        (if (eq (nav:node-type source) :document)
            doc
            (nav:document-element doc))))))

(defun %preprocessed-counterpart (node root copy)
  "NODE's counterpart in COPY, the preprocessed copy of ROOT (NODE's
   root), or NIL when preprocessing removed it. Found by descending from
   the roots in step: stripping removes only whitespace text nodes
   (§4.3), so a child of the original pairs with the copy's next child of
   the same kind (and, for text, the same value), and an original child
   with no partner was stripped. An attribute pairs by name and a
   namespace node by prefix."
  (let ((chain (loop for n = node then (nav:parent-node n)
                     until (or (null n) (eq n root))
                     collect n into up
                     finally (return (reverse up))))
        (o root)
        (c copy))
    (dolist (step chain c)
      (setf c
            (case (nav:node-type step)
              ;; by name IDENTITY (NAV:NAME, the interned symbol), I2
              (:attribute
               (find (nav:name step) (nav:attributes c) :key #'nav:name :test #'eq))
              (:namespace
               (find (nav:name step) (nav:axis-namespace c) :key #'nav:name :test #'eq))
              (t
               (let ((partners (nav:child-nodes c)))
                 (dolist (child (nav:child-nodes o) nil)
                   (let ((p (first partners)))
                     (when (and p (eq (nav:node-type p) (nav:node-type child))
                                (or (not (eq (nav:node-type child) :text))
                                    (equal (nav:string-value p) (nav:string-value child))))
                       (pop partners)
                       (when (eq child step) (return p))))))))
            o step)
      (unless c (return nil)))))

(defun preprocessed-node (node compiled &optional memo)
  "NODE as the transformation sees it after XSLT 3.0 §4.4's preprocessing
   (type-annotation stripping, then whitespace stripping) of the document
   containing it: \"The document containing the global context item if
   it is a node; Any documents containing a node present in the initial
   match selection\" — each document once (MEMO, root → preprocessed
   copy). NODE itself when nothing is stripped; NIL when NODE is a
   whitespace text node the rules strip — \"the behavior is as if this
   node had not been supplied\". Until 2026-10-06 only the supplied
   source was preprocessed: an initial match selection kept its
   whitespace (XSLT30TS mode-1802). PREPROCESSED-SELECTION is the caller;
   the global context item keeps TRANSFORM's own STRIP-SOURCE-TREE (a
   version through this function measured inert on the catalog and was
   removed). A non-node, or a node in a tree
   with no document at its root (no SOURCE DOCUMENT, §4.4's list), is
   returned as is."
  (if (not (and (nav:node-p node)
                (eq (nav:node-type (nav:root node)) :document)))
      node
      (let* ((root (nav:root node))
             (pre (or (and memo (gethash root memo))
                      (let ((p (strip-source-tree
                                (strip-input-annotations-per-stylesheet root compiled)
                                compiled)))
                        (when memo (setf (gethash root memo) p))
                        p))))
        (if (eq pre root)
            node
            (%preprocessed-counterpart node root pre)))))

(defun preprocessed-selection (items compiled)
  "ITEMS, a supplied initial match selection, with every node mapped
   through PREPROCESSED-NODE — one preprocessed copy per document, however
   many of its nodes are selected (§4.4: \"the preprocessing is only
   applied to that document once\") — and every node the stripping
   removed dropped, as if it had not been supplied."
  (let ((memo (make-hash-table :test 'eq)))
    (loop for item in items
          for mapped = (preprocessed-node item compiled memo)
          when mapped collect mapped)))
