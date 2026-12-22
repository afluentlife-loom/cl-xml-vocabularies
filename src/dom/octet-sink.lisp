;;;; octet-sink.lisp — the serialiser as an EVENT SINK.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; What this is
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; A sink (sink.lisp) whose nine %sink-* methods write XML octets.
;;;; Bind one as NAV:*SINK* and the transform SERIALISES AS IT RUNS: the
;;;; first byte leaves before the last template fires, and no result
;;;; tree exists unless something else asked for one. That is what
;;;; backlog_stream_sink wanted (first byte early, no result table per
;;;; HTTP request), and it was unreachable while the builder and the
;;;; tree were one thing. The sink protocol made it reachable; the
;;;; serialiser scope (docs/serialiser-scope.md) made it SMALL, because
;;;; every serialisation rule already existed in piece-xml.lisp and was
;;;; per-event — only the walk was tree-shaped.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; The frame — David's design, 2026-08-19
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; "A simple stack with the stack carrying enough context to write
;;;; attributes and namespaces and their values." One frame per open
;;;; element:
;;;;
;;;;   qname         for `</qname>`
;;;;   tag-closed?   has the `>` of the start tag been written
;;;;   has-content?  has any child event arrived — David's flag: "we
;;;;                 added an item above this on the stack"
;;;;   saw-text?     has a TEXT child arrived (indent only)
;;;;   text-mode     how this element's TEXT children are written:
;;;;                 :escape, :cdata (cdata-section-elements), or :raw
;;;;                 (html script/style). A property of the PARENT that
;;;;                 governs the child — read off the frame, so the text
;;;;                 method stays ignorant, exactly as piece-xml does it.
;;;;   inject-meta?  html/xhtml `head`: a Content-Type meta goes in as
;;;;                 the first child. Decided at start, acted on at the
;;;;                 first child event or the close.
;;;;
;;;; Namespaces and attributes are events ON the open element — the
;;;; protocol delivers them after start-element and before the first
;;;; child. An attribute is written straight into the still-open tag; a
;;;; namespace declaration is HELD on the frame until the tag's next
;;;; attribute or its close, and the held ones go out sorted by prefix,
;;;; as the tree and pieces writers write them (internal record of 2026-11-20, decision of 2026-11-20;
;;;; until then each was written at its event, in the order bound). The `>`
;;;; is DEFERRED to the first child event: that one-byte latency is
;;;; what decides `<a/>` against `<a></a>`, and it is the refinement on
;;;; the flag — the flag answers the question, but the answer must
;;;; arrive BEFORE the `>` is committed, so the `>` waits. Bytes leave
;;;; in the same order; one decision moves. XTDE0410 (an attribute
;;;; arriving after content) is `has-content?` — it falls out.
;;;;
;;;; INDENT is a MODE the sink is constructed in, known from xsl:output
;;;; before the first event. Absent — 91.5% of XT-Speedo, 17 of 17 on
;;;; the real workload, 97.1% of XSLT30TS — there is no lookahead
;;;; anywhere in this file. Present, it is "newline+depth before each
;;;; element child unless a text child has appeared", which differs
;;;; from the tree serialiser only in whitespace the spec leaves to the
;;;; processor's judgement.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; What is deliberately NOT here
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; A tree. If a consumer needs one — xsl:result-document validation,
;;;; fn:serialize on a subtree, schema annotation — it is a BINDING, not
;;;; a constraint: TEE-SINK forwards every event to several sinks, so
;;;; `(tee octet-sink piece-builder)` streams octets AND builds the tree
;;;; from one event stream. The piece builder is the shadow tree,
;;;; demoted from "the result" to "a listener".
;;;;
;;;; Character maps, cdata sections, DOCTYPE, the html void/boolean/
;;;; raw-text rules, the head meta injection: all here, all per-event,
;;;; all the same rules as piece-xml.lisp. Canonical XML is NOT here —
;;;; C14N sorts attributes and namespaces, which is a whole-element
;;;; lookahead by definition; PIECE-TO-C14N-OCTETS keeps that job.

(in-package #:cl-xml-vocabularies/dom)

;;; ===================================================================
;;; The frame
;;; ===================================================================

(defstruct (oframe (:constructor %make-oframe (qname local text-mode inject-meta no-indent)))
  (qname "" :type string)
  (local "" :type string)          ; for the html rules
  (tag-closed nil :type boolean)
  (has-content nil :type boolean)
  (saw-text nil :type boolean)
  (text-mode :escape :type keyword) ; :escape | :cdata | :raw
  (inject-meta nil :type boolean)
  ;; The html/xhtml indent rules (Serialization 3.1 §6.1.4, §7.4.3; the
  ;; tables and citations are piece-xml's): NO-INDENT — this element is
  ;; a formatted one (pre, script, style, title, textarea) or inside
  ;; one, inherited at construction, so nothing under it is indented;
  ;; LAST-INLINE — the most recent child element was an inline one, so
  ;; the next child's indent and the end tag's decline. The same
  ;; per-position rule PIECE-XML's %EMIT-RECORD applies, which is what
  ;; the tee differential holds the two serialisers to (2026-09-06).
  (no-indent nil :type boolean)
  (last-inline nil :type boolean)
  ;; LAST-ELEMENT — the most recent child was an element (the injected
  ;; meta counts): under html/xhtml whitespace is added only beside an
  ;; element (piece-xml's %BESIDE-ELEMENT-P, 2026-10-10).
  (last-element nil :type boolean)
  ;; A HELD frame (Serialization 3.1 §6.1.14 / §7.4.13): a `meta'
  ;; directly under an injecting `head' cannot be judged until its
  ;; attributes arrive, so its start bytes are queued on HELD as thunks
  ;; (most recent first, its attributes among them; its declarations
  ;; wait in HELD-DECLARATIONS below, as every element's do) and
  ;; replayed at the
  ;; first child or the end tag — unless an http-equiv
  ;; attribute said Content-Type, when DISCARD is set and the frame
  ;; leaves no bytes at all (2026-09-06, the meta-discard follow-up).
  (holding nil :type boolean)
  (held '() :type list)
  (discard nil :type boolean)
  ;; Namespace bindings declared on THIS element, so a child's
  ;; sink-namespaces (whole-scope) can be reduced to what is new.
  (bindings '() :type list)
  ;; A source scope LIST every binding of which is in force here —
  ;; the object handed to the last whole-scope SINK-NAMESPACES that
  ;; was accepted, inherited by children until one of them declares
  ;; something of its own. EQ against it is the whole test for the
  ;; next element copied from the same scope (see %SINK-NAMESPACES).
  (scope-object nil)
  ;; xsl:copy / xsl:element inherit-namespaces="no" (%O-MARK-NON-INHERITING)
  (non-inheriting nil :type boolean)
  ;; The default namespace node this element has of its OWN, for a child of a
  ;; non-inheriting one (%O-INHERITED-DEFAULT): its URI, "" for an element in
  ;; no namespace, or — read only when asked — the scope list it was given
  ;; whole (%SINK-NAMESPACES); NIL when it has only what it inherits.
  (own-default nil :type (or list string))
  ;; The default such a child has from its ancestors, where the text's scope
  ;; says another: ("" . URI), in force from its start tag on and written when
  ;; that closes, unless a default of its own arrives first and takes its
  ;; place — one tag never says xmlns twice (internal record of 2026-12-04).
  (inherited-default nil :type list)
  ;; THE HELD DECLARATIONS (internal record of 2026-11-20, decision of 2026-11-20): the namespace
  ;; declarations ((PREFIX . URI)) this open start tag has accepted and
  ;; not yet written, newest first, written SORTED BY PREFIX — as the tree
  ;; and pieces writers write them — at its next attribute or when it
  ;; closes (%O-WRITE-HELD-DECLARATIONS). Attributes are not held: their
  ;; bytes leave at their event, the latency the holdback pins (SW3).
  ;; A persistent list, pushed onto: a checkpoint's COPY-OFRAME holds it
  ;; as it was.
  (held-declarations '() :type list))

;;; ===================================================================
;;; The sink
;;; ===================================================================

(defconstant +osink-chunk+ 65536)

(defclass octet-sink ()
  ((out :initarg :out :initform nil :reader osink-out)
   ;; Every byte goes into BUF, a fixed simple octet vector; when it
   ;; fills, the chunk is written to OUT if OUT is a stream, else kept
   ;; on CHUNKS. No adjustable vector, no per-byte generic dispatch on
   ;; the stream — measured 2026-08-19 on VOL04 identity: growing one
   ;; 3.3 MB adjustable vector was 42% of the sink's time (GC zeroing
   ;; and unmapping the superseded copies).
   (buf :initform (make-array +osink-chunk+ :element-type '(unsigned-byte 8))
        :accessor osink-buf :type (simple-array (unsigned-byte 8) (*)))
   (fill :initform 0 :accessor osink-fill :type fixnum)
   (chunks :initform '() :accessor osink-chunks)
   ;; Loom L2's holdback (2026-10-19; see SINK-CHECKPOINT below): the
   ;; open HOLDS, newest first, and — writing to a stream — the chunks
   ;; HELD back from OUT while any is open, newest first. With no hold
   ;; open, HELD is empty and %O-FLUSH's one test of HOLDS is the whole
   ;; cost. WRITTEN counts the octets flushed or blitted, for
   ;; SINK-OUTPUT-POSITION.
   (holds :initform '() :accessor osink-holds)
   (held :initform '() :accessor osink-held)
   (written :initform 0 :accessor osink-written :type fixnum)
   (stack :initform '() :accessor osink-stack)
   (method :initarg :method :initform :xml :reader osink-method)
   (encoding :initarg :encoding :initform "UTF-8" :reader osink-encoding)
   (indent :initarg :indent :initform nil :reader osink-indent)
   (cdata-elements :initarg :cdata-elements :initform '() :reader osink-cdata-elements)
   (include-content-type :initarg :include-content-type :initform t
                         :reader osink-include-content-type)
   ;; Serialization 3.1 §7.4.13: the injected meta's content type;
   ;; NIL is text/html (parity with piece-xml's SER-OPTS, 2026-09-16).
   (media-type :initarg :media-type :initform nil :reader osink-media-type)
   ;; Serialization 3.1 §7.4.1 and Serialization 3.1 §3 (2026-09-16), as
   ;; piece-xml's keys.
   (html-version :initarg :html-version :initform nil :reader osink-html-version)
   ;; Serialization 4.0's rules where they differ from 3.1's — piece-xml's
   ;; SER-OPTS RULES-40, from the same caller's SERIALIZATION-40
   ;; (MAKE-OCTET-SINK): HTML5 processing instructions as comments
   ;; (%HTML5-PI-COMMENT-P), `<meta charset>' (%HTML5-META-CHARSET-FORM-P)
   ;; and the charset meta discarded (%DISCARDED-META-ATTRIBUTE-P), `<br/>'
   ;; under xhtml at 5.0 (%XHTML-VOID-CLOSE). afl-lz L7, 2026-10-15.
   (rules-40 :initarg :rules-40 :initform nil :reader osink-rules-40)
   (byte-order-mark :initarg :byte-order-mark :initform nil :reader osink-byte-order-mark)
   ;; Serialization 3.1 §7.4.12, Serialization 3.1 §5.1.9, Serialization 3.1 §7.4.3 (2026-09-16), as piece-xml's.
   (escape-uri-attributes :initarg :escape-uri-attributes :initform nil
                          :reader osink-escape-uri-attributes)
   (normalization-form :initarg :normalization-form :initform nil
                       :reader osink-normalization-form)
   (suppress-indentation :initarg :suppress-indentation :initform nil
                         :reader osink-suppress-indentation)
   ;; fully-normalized (internal record of 2026-10-30): the output position just after the last
   ;; character data written, so a text event that arrives there CONTINUES
   ;; a run of character data and does not begin a relevant construct
   ;; (%O-REFUSE-COMPOSING-START)
   (text-end :initform -1 :accessor osink-text-end :type fixnum)
   ;; spec:ser-40#XML_INDENT-UNIT “XML Output Method: indent-unit” indent-unit and spec:ser-40#XML_LINE-ENDING “XML Output Method: line-ending” line-ending, read by
   ;; piece-xml's owners (%SERIALIZATION-INDENT-UNIT, -LINE-ENDING); NIL is
   ;; the sink's own (three spaces per level) and LF. X40a, 2026-10-16.
   (indent-unit :initarg :indent-unit :initform nil :reader osink-indent-unit)
   (line-ending :initarg :line-ending :initform nil :reader osink-line-ending)
   ;; Serialization 3.1 §5.1.3, piece-xml's %ENCODING-REPERTOIRE over
   ;; this sink's encoding: NIL (everything) or a code-point predicate.
   (repertoire :initarg :repertoire :initform nil :reader osink-repertoire)
   ;; spec:ser-40#XML_CANONICAL “XML Output Method: canonical” and spec:ser-40#XHTML_CANONICAL “XHTML Output Method: canonical” canonical (X40a-5): the canonical
   ;; form of a document is known only when the document is complete, so
   ;; under it the sink BUFFERS (OUT is NIL) and OCTET-SINK-FINISH writes
   ;; CANONICAL-XML-OCTETS of the buffer to CANONICAL-OUT, the caller's
   ;; stream, or keeps it for OCTET-SINK-OCTETS.
   (canonical :initarg :canonical :initform nil :reader osink-canonical)
   (canonical-out :initarg :canonical-out :initform nil :reader osink-canonical-out)
   (canonicalized :initform nil :accessor osink-canonicalized)
   (character-map :initarg :character-map :initform nil :reader osink-character-map)
   ;; The XML declaration and DOCTYPE are written at the FIRST
   ;; start-element (the document element), which is the earliest
   ;; moment the doctype's root name is known. Until then: pending.
   (declaration :initarg :declaration :initform nil :reader osink-declaration)
   (doctype-public :initarg :doctype-public :initform nil :reader osink-doctype-public)
   (doctype-system :initarg :doctype-system :initform nil :reader osink-doctype-system)
   (started :initform nil :accessor osink-started)
   (doctype-owed :initform nil :accessor osink-doctype-owed)
   ;; The scope in force at the current insertion point, for reducing a
   ;; whole-scope SINK-NAMESPACES to the bindings that are new here.
   (scope :initform (list (cons "xml" "http://www.w3.org/XML/1998/namespace"))
          :accessor osink-scope))
  (:documentation "Writes XML octets as events arrive — to the binary
   stream OUT in 64 KB chunks, or, with no OUT, into chunks read back
   with OCTET-SINK-OCTETS. Call OCTET-SINK-FINISH to flush the last
   partial chunk to a stream."))

(defun make-octet-sink (&key out (method :xml) (encoding "UTF-8") indent
                             cdata-section-elements (include-content-type t)
                             character-map declaration doctype-public doctype-system
                             media-type html-version byte-order-mark
                             escape-uri-attributes normalization-form suppress-indentation
                             serialization-40 indent-unit line-ending canonical)
  "An OCTET-SINK writing to OUT (default: a fresh octet vector, read
   back with OCTET-SINK-OCTETS). DECLARATION is a plist (:version
   :standalone) or NIL for none. Keywords mirror PIECE-TO-XML-OCTETS —
   SERIALIZATION-40 included (2026-10-15): Serialization 4.0's rules, by
   the same owners the tree serializer asks, and the html and xhtml methods'
   default html-version of 5.0 (%EFFECTIVE-HTML-VERSION). CANONICAL as
   PIECE-TO-XML-OCTETS's: the xml and xhtml methods under their kept
   parameters alone, buffered, and canonicalized at OCTET-SINK-FINISH."
  (when (and canonical (member method '(:xml :xhtml)))
    (return-from make-octet-sink
      (make-instance 'octet-sink
                     :out nil :canonical t :canonical-out out
                     :method method
                     :media-type media-type
                     :include-content-type (or (eq method :xml) include-content-type)
                     :html-version (%effective-html-version
                                    method (and (eq method :xhtml) html-version) serialization-40)
                     :rules-40 (and serialization-40 t)
                     :normalization-form normalization-form
                     :indent-unit (%serialization-indent-unit nil)
                     :line-ending (%serialization-line-ending nil)
                     :repertoire (%encoding-repertoire "UTF-8"))))
  ;; the text method writes no markup: OCTET-TEXT-SINK (internal record of 2026-11-12)
  (make-instance (if (eq method :text) 'octet-text-sink 'octet-sink)
                 :out out
                 :method method :encoding encoding :indent indent
                 :cdata-elements cdata-section-elements
                 :include-content-type include-content-type
                 :media-type media-type
                 :html-version (%effective-html-version method html-version serialization-40)
                 :rules-40 (and serialization-40 t)
                 :byte-order-mark byte-order-mark
                 :escape-uri-attributes escape-uri-attributes
                 :normalization-form normalization-form
                 :suppress-indentation suppress-indentation
                 :indent-unit (%serialization-indent-unit indent-unit)
                 :line-ending (%serialization-line-ending line-ending)
                 :repertoire (%encoding-repertoire encoding)
                 :character-map character-map
                 :declaration declaration
                 :doctype-public doctype-public :doctype-system doctype-system))

(defun %o-flush (sink)
  "The current chunk out: to the stream, or onto CHUNKS — with Serialization
   4.0 spec:ser-40#XML_LINE-ENDING “XML Output Method: line-ending”'s line-ending applied to it (%LINE-ENDED, the one owner; a
   newline is one byte, so a chunk boundary never splits one). While a
   hold is open (SINK-CHECKPOINT) a chunk bound for the stream goes onto
   HELD instead, already line-ended, to be written at the last release."
  (let ((n (osink-fill sink)))
    (declare (type fixnum n))
    (when (plusp n)
      (let ((out (osink-out sink))
            (le (osink-line-ending sink)))
        (cond ((and out (null (osink-holds sink)))
               (if le
                   (write-sequence (%line-ended (subseq (osink-buf sink) 0 n) le) out)
                   (write-sequence (osink-buf sink) out :end n)))
              (out (push (%line-ended (subseq (osink-buf sink) 0 n) le) (osink-held sink)))
              (t (push (%line-ended (subseq (osink-buf sink) 0 n) le) (osink-chunks sink)))))
      (incf (osink-written sink) n))
    (setf (osink-fill sink) 0)))

(defun %osink-collected (sink)
  "The chunks SINK holds, in order, as one simple octet vector."
  (let* ((chunks (reverse (osink-chunks sink)))
         (total (loop for c in chunks sum (length c)))
         (result (make-array total :element-type '(unsigned-byte 8)))
         (pos 0))
    (dolist (c chunks result)
      (replace result c :start1 pos)
      (incf pos (length c)))))

(defun octet-sink-finish (sink)
  "Flush the last partial chunk. Returns SINK. Idempotent. Under
   canonical (X40a-5) the buffered document is then replaced by
   CANONICAL-XML-OCTETS of it, written to the caller's stream when there
   is one. Refused while a hold is open: its bytes are neither released
   nor discarded yet, and finishing would have to decide which."
  (when (osink-holds sink)
    (error "octet-sink-finish: ~d hold~:p still open — release or roll back first"
           (length (osink-holds sink))))
  (%o-flush sink)
  (when (and (osink-canonical sink) (not (osink-canonicalized sink)))
    (setf (osink-canonicalized sink) t)
    (let ((canonical (canonical-xml-octets (%osink-collected sink)))
          (out (osink-canonical-out sink)))
      (if out
          (progn (write-sequence canonical out) (setf (osink-chunks sink) '()))
          (setf (osink-chunks sink) (list canonical)))))
  sink)

(defun octet-sink-octets (sink)
  "The octets written so far, as one simple octet vector."
  (when (or (osink-out sink) (osink-canonical-out sink))
    (error "octet-sink-octets: this sink writes to a stream, not a vector"))
  (octet-sink-finish sink)
  (%osink-collected sink))

(defun octet-sink-string (sink)
  (cl-xml-vocabularies/text:decode-octets (octet-sink-octets sink)))

(defconstant +byte-space+ 32)

;;; ------------------------------------------------------------------
;;; Output primitives over the two OUT shapes
;;;
;;; %PUT / %PUT-LATIN / %PUT-UTF8 in piece-xml.lisp assume a vector.
;;; The sink may hold a binary STREAM — that is the streaming case —
;;; so these dispatch once per call. Vector is the measured path.

(declaim (inline %o-byte))
(defun %o-byte (sink b)
  (declare (type (unsigned-byte 8) b))
  (let ((fill (osink-fill sink)))
    (declare (type fixnum fill))
    (when (= fill +osink-chunk+)
      (%o-flush sink)
      (setf fill 0))
    (setf (aref (osink-buf sink) fill) b
          (osink-fill sink) (1+ fill))))

(defun %o-latin (sink string)
  (declare (type string string))
  (loop for c across string do (%o-byte sink (char-code c))))

(defun %o-blit (sink octets start end)
  "OCTETS[start,end) straight out — no escaping, no re-encoding, no
   per-byte loop. The buffer is flushed first so the range keeps its
   place in the stream, then the range goes out whole: to the stream in
   one WRITE-SEQUENCE, or onto the chunk list as one displaced copy.
   A range larger than the chunk size is the normal case here, which is
   exactly why it must not go through the 64 KB buffer."
  (declare (type fixnum start end))
  (when (< start end)
    (%o-flush sink)
    (let ((out (osink-out sink)))
      (cond ((and out (null (osink-holds sink)))
             (write-sequence octets out :start start :end end))
            (out (push (subseq octets start end) (osink-held sink)))
            (t (push (subseq octets start end) (osink-chunks sink)))))
    (incf (osink-written sink) (- end start))))

(defun %o-utf8 (sink string)
  "STRING as UTF-8, encoded in place — no intermediate octet vector."
  (declare (type string string))
  (loop for c across string
        for code = (char-code c)
        do (cond
             ((< code #x80) (%o-byte sink code))
             ((< code #x800)
              (%o-byte sink (logior #xC0 (ash code -6)))
              (%o-byte sink (logior #x80 (logand code #x3F))))
             ((< code #x10000)
              (%o-byte sink (logior #xE0 (ash code -12)))
              (%o-byte sink (logior #x80 (logand (ash code -6) #x3F)))
              (%o-byte sink (logior #x80 (logand code #x3F))))
             (t
              (%o-byte sink (logior #xF0 (ash code -18)))
              (%o-byte sink (logior #x80 (logand (ash code -12) #x3F)))
              (%o-byte sink (logior #x80 (logand (ash code -6) #x3F)))
              (%o-byte sink (logior #x80 (logand code #x3F)))))))

;;; ------------------------------------------------------------------
;;; Escaping — string-in, the same rules as %PUT-SLICE / %PUT-SLICE-MAPPED

(defun %o-escaped-char (sink c attributep repertoire)
  "One unmapped character escaped for text (or an attribute value when
   ATTRIBUTEP); outside REPERTOIRE, a character reference."
  (cond
    ((char= c #\&) (%o-latin sink "&amp;"))
    ((char= c #\<) (%o-latin sink "&lt;"))
    ((char= c #\>) (%o-latin sink "&gt;"))
    ((and attributep (char= c #\")) (%o-latin sink "&#34;"))
    ((and attributep (char= c #\Tab)) (%o-latin sink "&#9;"))
    ((and attributep (char= c #\Newline)) (%o-latin sink "&#10;"))
    ;; CR and LINE SEPARATOR in text too: Serialization 3.1 §7.1, as
    ;; PIECE-XML's %TEXT-DIRTY-P (K1, 2026-10-09)
    ((char= c #\Return) (%o-latin sink "&#13;"))
    ((= (char-code c) #x2028) (%o-latin sink "&#8232;"))
    ;; a non-whitespace control: a reference under XML 1.1, SERE0006 under
    ;; 1.0 (PIECE-XML's *OUTPUT-XML-VERSION*)
    ((%control-code-p (char-code c))
     (%o-latin sink (%control-reference-text (char-code c) (%o-xml-version sink))))
    ((< (char-code c) 128) (%o-byte sink (char-code c)))
    ;; Serialization 3.1 §5.1.3: outside the encoding's repertoire, a
    ;; character reference — and so a C1 control, always (PIECE-XML's
    ;; %C1-PAIR-P commentary).
    ((or (<= #x80 (char-code c) #x9F)
         (and repertoire (not (funcall repertoire (char-code c)))))
     (%o-latin sink (format nil "&#~d;" (char-code c))))
    (t (%o-utf8-char sink c))))

(defun %o-xml-version (sink)
  "The XML version SINK writes under, as %CONTROL-REFERENCE-TEXT asks it:
   its declaration's :VERSION, 1.0 without one, and NIL — no XML version —
   under the html method (PIECE-XML's *OUTPUT-XML-VERSION*; internal record of 2026-11-23:
   until then 1.0, so a C0 control under HTML5 was SERE0006)."
  (if (eq (osink-method sink) :html)
      nil
      (or (getf (osink-declaration sink) :version) "1.0")))

(defun %o-escaped (sink string attributep &optional no-map)
  "STRING escaped for text (or an attribute value when ATTRIBUTEP), in
   Serialization 3.1 §11's order — %PUT-MAPPED's: the character map is
   looked up on the ORIGINAL characters (unless NO-MAP: a URI attribute
   under URI escaping is not mapped); each unmapped run is normalized
   (the sink's form) and escaped, its characters judged by the
   repertoire; a mapped character's replacement is emitted RAW, and a
   character of it the encoding cannot hold is SERE0008."
  (let ((table (and (not no-map) (osink-character-map sink)))
        (repertoire (osink-repertoire sink))
        (form (%normalization-keyword (osink-normalization-form sink) (osink-method sink)))
        (start 0))
    (when table (%ask-character-map string table))
    (flet ((flush (end)
             (when (< start end)
               (let ((run (subseq string start end)))
                 (when form (setf run (cl-xml-vocabularies/text:owned-normalize run form)))
                 (loop for c across run do (%o-escaped-char sink c attributep repertoire))))))
      (loop for i from 0 below (length string)
            for r = (and table (gethash (char string i) table))
            when r
              do (flush i)
                 (%check-replacement-repertoire r repertoire)
                 (%o-utf8 sink r)
                 (setf start (1+ i)))
      (flush (length string)))))

(defun %o-utf8-char (sink c)
  (let ((code (char-code c)))
    (cond
      ((< code #x800)
       (%o-byte sink (logior #xC0 (ash code -6)))
       (%o-byte sink (logior #x80 (logand code #x3F))))
      ((< code #x10000)
       (%o-byte sink (logior #xE0 (ash code -12)))
       (%o-byte sink (logior #x80 (logand (ash code -6) #x3F)))
       (%o-byte sink (logior #x80 (logand code #x3F))))
      (t
       (%o-byte sink (logior #xF0 (ash code -18)))
       (%o-byte sink (logior #x80 (logand (ash code -12) #x3F)))
       (%o-byte sink (logior #x80 (logand (ash code -6) #x3F)))
       (%o-byte sink (logior #x80 (logand code #x3F)))))))

(defun %o-pi-data (sink string)
  "STRING as processing-instruction data: no character escaping of
   its own (`&` `<` `>` pass through raw, unlike text/attributes),
   but a literal `?>` inside it would terminate the instruction early
   on output, so each occurrence is split with an inserted space
   (XSLT #creating-processing-instructions) — the same rule
   piece-xml.lisp's %PUT-SLICE-PI applies for the piece-tree path."
  (declare (type string string))
  (loop for i from 0 below (length string)
        for c = (char string i)
        do (if (< (char-code c) 128)
               (%o-byte sink (char-code c))
               (%o-utf8-char sink c))
           (when (and (char= c #\?)
                      (< (1+ i) (length string))
                      (char= (char string (1+ i)) #\>))
             (%o-byte sink +byte-space+))))

(defun %o-cdata (sink string)
  "STRING as a CDATA section. A literal `]]>` inside would end the
   section early, so it is split across two — the same rule as
   %PUT-CDATA; and under a limited repertoire (Serialization 3.1 §5.1.5)
   the section is closed before a character the encoding cannot
   represent, which is written as a character reference, and reopened
   after it — %PUT-CDATA-REFS's rule. So too around a character
   %REFERENCE-ONLY-CODE-P names (spec:ser-31#xml-output — #x7F-#x9F `MUST
   always be escaped, regardless of the value of the version parameter' —
   and spec:xml-11#charsets), which a section cannot hold as a reference —
   %PUT-CDATA-STRING's rule; raw inside the section until internal record of 2026-11-11. And
   around a CR, written `&#13;' (%PUT-CDATA's rule, decision of 2026-11-12: the
   reader would make it a LF; spec:ser-31#xml-output; raw inside the
   section until internal record of 2026-11-12)."
  (let ((rep (osink-repertoire sink)) (open nil))
    (flet ((open-section () (unless open (%o-latin sink "<![CDATA[") (setf open t)))
           (close-section () (when open (%o-latin sink "]]>") (setf open nil))))
      (loop with i = 0 with n = (length string)
            while (< i n)
            do (let* ((c (char string i)) (code (char-code c)))
                 (cond ((%reference-only-code-p code)
                        (close-section)
                        (%o-latin sink (%control-reference-text code (%o-xml-version sink)))
                        (incf i))
                       ((= code 13)
                        (close-section)
                        (%o-latin sink "&#13;")
                        (incf i))
                       ((and rep (>= code 128) (not (funcall rep code)))
                        (close-section)
                        (%o-latin sink (format nil "&#~d;" code))
                        (incf i))
                       ((and (<= (+ i 3) n) (string= "]]>" string :start2 i :end2 (+ i 3)))
                        (open-section)
                        (%o-latin sink "]]]]><![CDATA[>")
                        (incf i 3))
                       (t (open-section)
                          (%o-utf8 sink (string c))
                          (incf i)))))
      (open-section)
      (close-section))))

(defun %o-xmlns (sink prefix uri)
  "One namespace declaration's bytes, ` xmlns:PREFIX=\"URI\"' (` xmlns=…'
   for the default namespace or its undeclaration)."
  (%o-byte sink +byte-space+)
  (if (plusp (length prefix))
      (progn (%o-latin sink "xmlns:") (%o-utf8 sink prefix))
      (%o-latin sink "xmlns"))
  (%o-latin sink "=\"")
  (%o-escaped sink uri t)
  (%o-byte sink +byte-quot+))

(defun %o-write-held-declarations (sink frame)
  "Write the namespace declarations FRAME's open start tag holds, SORTED
   BY PREFIX, the default first (SORT-DECLARATIONS-BY-PREFIX, the one
   order of the three writers; internal record of 2026-11-20, decision of 2026-11-20), and hold none.
   Called at the tag's next attribute and when it closes, so every
   declaration that arrives before the first attribute — an element's
   own, a literal result element's, a copy's whole scope — goes out in
   the tree and pieces writers' order. One that arrives after an
   attribute (%O-DECLARE-ATTRIBUTE-PREFIX's fixup for a second attribute)
   is written before the next attribute or the `>': the attribute before
   it has already left (internal record of 2026-11-20 R1)."
  (let ((declarations (oframe-held-declarations frame)))
    (when declarations
      (setf (oframe-held-declarations frame) '())
      (dolist (binding (sort-declarations-by-prefix (reverse declarations)))
        (%o-xmlns sink (car binding) (cdr binding))))))

;;; ------------------------------------------------------------------
;;; The deferred `>`

(defun %o-release-frame (sink frame)
  "FRAME's start tag finished, at its first child or its end tag. A HELD
   frame's verdict first: replay the queued start-tag bytes (oldest
   first) unless an http-equiv attribute said Content-Type — then nothing
   is written and DISCARD stays set for %SINK-END-ELEMENT to drop the
   frame whole (Serialization 3.1 §6.1.14 and Serialization 3.1 §7.4.13;
   the citation is %CONTENT-TYPE-META-P's in piece-xml). Then, unless
   discarded, the held declarations (%O-WRITE-HELD-DECLARATIONS; none
   once the tag is closed)."
  (when (oframe-holding frame)
    (setf (oframe-holding frame) nil)
    (unless (oframe-discard frame)
      (dolist (thunk (reverse (oframe-held frame)))
        (funcall thunk)))
    (setf (oframe-held frame) '()))
  (unless (oframe-discard frame)
    ;; no default of its own came: the one its ancestors give it
    ;; (%O-HOLD-INHERITED-DEFAULT)
    (when (oframe-inherited-default frame)
      (push (shiftf (oframe-inherited-default frame) nil) (oframe-held-declarations frame)))
    (%o-write-held-declarations sink frame)))

(defun %o-close-start-tag (sink frame)
  "Write the `>` of FRAME's start tag if it has not been written — the
   moment the first child arrives. Also the moment the html head meta
   goes in, since it must precede that child. The held declarations go
   out first, sorted, by %O-RELEASE-FRAME (internal record of 2026-11-20)."
  ;; a held meta with a child: it is kept (a meta with content is not
  ;; the Content-Type meta the REC discards), so replay before the `>'
  (when (oframe-holding frame)
    (setf (oframe-discard frame) nil))
  (%o-release-frame sink frame)
  (unless (oframe-tag-closed frame)
    (%o-byte sink +byte-gt+)
    (setf (oframe-tag-closed frame) t)
    (when (oframe-inject-meta frame)
      (setf (oframe-inject-meta frame) nil)
      (%o-indent-child sink frame)
      (%o-injected-meta sink)
      (setf (oframe-last-element frame) t))))

(defun %o-injected-meta (sink)
  "The html/xhtml Content-Type meta — Serialization 3.1 §7.4.13: `The
   content type MUST be set to the value given for the media-type
   parameter' (text/html when none was given), then the encoding — or,
   with HTML5 under Serialization 4.0 (%HTML5-META-CHARSET-FORM-P, the
   tree's judgment too), `<meta charset=\"ENC\">' (`\"/>' under xhtml), as
   piece-xml's %EMIT-INJECTED-META writes it (2026-10-15)."
  (when (%html5-meta-charset-form-p (osink-method sink) (osink-rules-40 sink)
                                    (%o-html4-p sink) (%o-prefix-normalization-p sink))
    (%o-latin sink "<meta charset=\"")
    (%o-latin sink (osink-encoding sink))
    (%o-latin sink (if (eq (osink-method sink) :html) "\">" "\"/>"))
    (return-from %o-injected-meta))
  (%o-latin sink "<meta http-equiv=\"Content-Type\" content=\"")
  ;; The content value through the character map (character-map-017).
  (let ((content (format nil "~a; charset=~a" (or (osink-media-type sink) "text/html")
                         (osink-encoding sink)))
        (table (osink-character-map sink)))
    (loop for c across content
          for r = (and table (gethash c table))
          do (if r (%o-utf8 sink r) (%o-utf8 sink (string c)))))
  (ecase (osink-method sink)
    (:html (%o-latin sink "\">"))
    ;; the space before `/>' is the REC's HTML-compatibility rule for
    ;; xhtml (piece-xml's %EMIT-INJECTED-META has the citation)
    (:xhtml (%o-latin sink "\" />"))))

(defun %o-indent-child (sink parent &optional child-inline (child-element t))
  "Newline + depth before a child of PARENT, when indenting and PARENT
   has seen no text child yet — and, for html/xhtml (Serialization 3.1 §6.1.4),
   not inside a formatted element, not before an inline child, not
   after one, and only beside an element: before one (CHILD-ELEMENT) or
   after one (%BESIDE-ELEMENT-P)."
  (when (and (osink-indent sink) (not (oframe-saw-text parent))
             (not (eq (oframe-text-mode parent) :cdata))
             (not (eq (oframe-text-mode parent) :raw))
             (not (oframe-no-indent parent))
             (not child-inline)
             (not (oframe-last-inline parent))
             (%beside-element-p (member (osink-method sink) '(:html :xhtml))
                                child-element (oframe-last-element parent)))
    (%o-byte sink +byte-lf+)
    (let ((unit (osink-indent-unit sink)))
      (if unit
          (loop repeat (length (osink-stack sink))
                do (loop for c across unit do (%o-byte sink (char-code c))))
          (loop repeat (* 3 (length (osink-stack sink))) do (%o-byte sink +byte-space+))))))

(defun %o-note-child (sink &optional child-inline child-element)
  "A child event has arrived for the current frame: close its start
   tag, mark content, indent if that is the mode. CHILD-INLINE says the
   arriving child is an inline html element (an element event only;
   comments and PIs are never inline), CHILD-ELEMENT that it is an
   element at all; both are remembered on the frame for the next
   child's and the end tag's indent decision."
  (let ((parent (first (osink-stack sink))))
    (when parent
      (%o-close-start-tag sink parent)
      (%o-indent-child sink parent child-inline child-element)
      (setf (oframe-has-content parent) t
            (oframe-last-inline parent) child-inline
            (oframe-last-element parent) (and child-element t)))))

;;; ------------------------------------------------------------------
;;; Document start — declaration and doctype at the first element

(defun %o-ensure-prologue (sink)
  "The XML declaration, at the FIRST event of any kind — a text-only
   result has no document element, and the piece serialiser writes the
   declaration for it too. The DOCTYPE, which needs the root name, is
   %O-ENSURE-STARTED's, at the first element."
  (unless (osink-started sink)
    (%o-ensure-started sink nil)))

(defun %o-ensure-started (sink root-qname &optional root-uri)
  "The prologue, at the first start-element — the same rules and the
   same byte order as PIECE-TO-XML-OCTETS, which the tee differential
   holds this to. In particular: html method NEVER gets an XML
   declaration (Serialization §7), and a DOCTYPE appears only when public/system
   was asked for — never implied by the method."
  (when (and (osink-started sink) root-qname (osink-doctype-owed sink))
    ;; Prologue already out (a comment or PI preceded the root); the
    ;; doctype was waiting for the root name — and may turn out to be
    ;; none (an html5 request over a non-html root).
    (setf (osink-doctype-owed sink) nil)
    (when (%o-doctype-kind sink root-qname root-uri)
      (%o-place-doctype sink root-qname root-uri)))
  (unless (osink-started sink)
    (setf (osink-started sink) t)
    (%o-byte-order-mark sink)
    (let* ((decl (and (not (eq (osink-method sink) :html)) (osink-declaration sink)))
           (pub (osink-doctype-public sink)) (sys (osink-doctype-system sink)))
      (when decl (%o-declaration sink decl))
      ;; A newline after the declaration only when indenting —
      ;; PIECE-TO-XML-OCTETS's rule (output-0721), which the tee
      ;; differential holds this to.
      (let ((decl-break (and decl (osink-indent sink))))
        (cond
          ((and root-qname (%o-doctype-kind sink root-qname root-uri))
           (when decl-break (%o-byte sink +byte-lf+))
           (%o-place-doctype sink root-qname root-uri))
          ((and (null root-qname) (or pub sys (osink-html-version sink)
                                      (eq (osink-method sink) :html)))
           ;; No root name yet: owe the doctype to the first element, which
           ;; decides the kind (%O-DOCTYPE-KIND may still say none).
           (setf (osink-doctype-owed sink) t)
           (when decl-break (%o-byte sink +byte-lf+)))
          (decl-break (%o-byte sink +byte-lf+)))))))

(defun %o-byte-order-mark (sink)
  "Serialization 3.1 §3: the Byte Order Mark first, when the encoding
   defines one (the Unicode encodings; piece-xml's %BOM-ENCODING-P is
   the same test). Split out of %O-ENSURE-STARTED with %O-DECLARATION
   for the complexity ratchet (2026-09-16)."
  (when (and (osink-byte-order-mark sink)
             (let ((e (osink-encoding sink)))
               (and e (>= (length e) 3) (string-equal "UTF" e :end2 3))))
    (%o-utf8 sink (string (code-char #xFEFF)))))

(defun %o-declaration (sink decl)
  "The XML declaration DECL (a plist :version :standalone) asks for."
  (%o-latin sink "<?xml version=\"")
  (%o-latin sink (or (getf decl :version) "1.0"))
  (%o-latin sink "\" encoding=\"")
  (%o-latin sink (osink-encoding sink))
  (%o-latin sink "\"")
  ;; :yes / :no keywords, as XSLT-OUTPUT-SPEC carries them and
  ;; %PUT-DECLARATION writes them; anything else is omitted.
  (case (getf decl :standalone)
    (:yes (%o-latin sink " standalone=\"yes\""))
    (:no  (%o-latin sink " standalone=\"no\"")))
  (%o-latin sink "?>"))

(defun %o-doctype-kind (sink root-qname &optional root-uri)
  "PIECE-XML's %DOCTYPE-KIND for this sink and the root's name: :IDS,
   :HTML5 or NIL (the tee differential holds the two to one answer).
   The sink carries no `version' parameter; html-version alone names
   the requested HTML version here."
  (let ((colon (position #\: root-qname)))
    (%doctype-kind
     (osink-method sink) (osink-doctype-public sink) (osink-doctype-system sink)
     (osink-html-version sink) nil
     (if colon (subseq root-qname (1+ colon)) root-qname)
     root-uri)))

(defun %o-doctype (sink root-qname &optional root-uri)
  "The DOCTYPE of the kind %O-DOCTYPE-KIND decided: identifiers as the
   parameters give them (html's public-only form included), or html5's
   bare `<!DOCTYPE html>'."
  (let ((pub (osink-doctype-public sink)) (sys (osink-doctype-system sink))
        (kind (%o-doctype-kind sink root-qname root-uri)))
    (%o-latin sink "<!DOCTYPE ")
    (%o-utf8 sink root-qname)
    (when (eq kind :ids)
      (let ((q (%system-literal-quote sys)))
        (cond (pub
               (%o-latin sink " PUBLIC \"") (%o-utf8 sink pub)
               (%o-latin sink "\"")
               ;; the system identifier only when there is one
               ;; (Serialization 3.1 §7.4.6; piece-xml's %PUT-DOCTYPE-DECL)
               (when sys
                 (%o-latin sink " ") (%o-latin sink q) (%o-utf8 sink sys) (%o-latin sink q)))
              (sys (%o-latin sink " SYSTEM ") (%o-latin sink q) (%o-utf8 sink sys) (%o-latin sink q)))))
    (%o-byte sink +byte-gt+)))

(defun %o-place-doctype (sink root-qname root-uri)
  "The DOCTYPE (%O-DOCTYPE), and a newline after it only when indenting:
   piece-xml's %PLACE-DOCTYPE's rule (internal record of 2026-12-04), spec:ser-40#HTML_DOCTYPE
   “HTML Output Method: doctype-system and doctype-public”, `immediately
   before the first element'. The sink wrote one always until i414."
  (%o-doctype sink root-qname root-uri)
  (when (osink-indent sink) (%o-byte sink +byte-lf+)))

;;; ===================================================================
;;; The nine events
;;; ===================================================================

(defun %o-inside-raw-p (sink)
  "Is the element about to open inside a script or style element — its
   parent frame, the top of the stack, writing raw text? Serialization 3.1
   §7.1: `The HTML output method MUST NOT perform escaping for any text node
   descendant, nor for any attribute of an element node descendant, of a
   script or style element' — piece-xml's SO-INSIDE-RAW, the same rule
   (2026-10-14)."
  (let ((parent (first (osink-stack sink))))
    (and parent (eq (oframe-text-mode parent) :raw))))

(defun %o-raw-text-p (sink local-name method)
  "Is the text of the element about to open written raw: a script or
   style element, or any element inside one (%O-INSIDE-RAW-P)?"
  (or (%o-inside-raw-p sink) (%html-raw-text-p local-name method)))

(defun %o-attribute-raw-p (sink)
  "Is the attribute being written on an element inside a script or style
   element — the element's PARENT frame writing raw text?"
  (let ((parent (second (osink-stack sink))))
    (and parent (eq (oframe-text-mode parent) :raw))))

(defun %o-open-frame (sink local-name qname &optional namespace-uri)
  "The OFRAME for an element about to start, and whether that element
   is an inline html one — %SINK-START-ELEMENT's bindings, split out
   for the complexity ratchet (2026-09-06). The html/xhtml indent rules
   are OFRAME's: inline decides the indent BEFORE this tag and is
   remembered on the parent; formatted, or a parent already inside one,
   switches indent off for everything under this element."
  (let* ((method (osink-method sink))
         (htmlish (member method '(:html :xhtml)))
         (text-mode (cond ((and (member (cons (or namespace-uri "") local-name) (osink-cdata-elements sink)
                                        :test #'equal)
                                ;; Serialization 3.1 §7.4.4: under the html
                                ;; method only in an XML island
                                ;; (piece-xml's %CDATA-ELEMENT-P)
                                (not (and (eq method :html)
                                          (%serialized-as-html-p namespace-uri (%o-html4-p sink)))))
                          :cdata)
                          ((and htmlish (%o-raw-text-p sink local-name method)) :raw)
                          (t :escape)))
         ;; …into a head the method RECOGNIZES as an HTML element:
         ;; Serialization 3.1 §6.1.14 says `a head element recognized
         ;; as an HTML element', and under the xhtml method with
         ;; html-version absent that means the XHTML NAMESPACE, not the
         ;; spelling (piece-xml's %XHTML-RECOGNIZED-P, the same rule).
         (inject (and htmlish (osink-include-content-type sink)
                      (%ascii-equal local-name "head")
                      (or (eq method :html)
                          (%xhtml-recognized-p (or namespace-uri "")
                                               (%o-prefix-normalization-p sink)))))
         (parent (first (osink-stack sink)))
         (no-indent (and (or (and parent (oframe-no-indent parent))
                             (and htmlish (%html-formatted-name-p local-name))
                             ;; Serialization 3.1 §7.4.3 suppress-indentation —
                             ;; the match is the tree serializer's owner's
                             (%suppress-indentation-match-p
                              (or namespace-uri "") local-name
                              (osink-suppress-indentation sink) method
                              (%o-prefix-normalization-p sink)))
                         t)))
    (values (%make-oframe qname local-name text-mode inject no-indent)
            (and htmlish (%html-inline-name-p local-name) t))))

(defun %o-hold-candidate-p (parent local-name)
  "Whether an element starting now must be HELD: a `meta' directly
   under a head the method is INJECTING into — whose author meta of
   that kind is then discarded (Serialization 3.1 §6.1.14 and
   Serialization 3.1 §7.4.13). Only the attributes can say which kind
   it is. Asking OFRAME-INJECT-META rather than re-deriving the head
   test keeps the discard tied to the injection: a head the xhtml
   method does not recognize gets neither (2026-09-22)."
  (and parent
       (oframe-inject-meta parent)
       (%ascii-equal local-name "meta")
       t))

(defun %o-prefix-normalization-p (sink)
  "Serialization 3.1 §6 prefix normalization is in force: the xhtml
   method with html-version 5.0 (piece-xml's SO-PREFIX-NORMALIZATION)."
  (%prefix-normalization-p (osink-method sink) (osink-html-version sink)))

(defun %o-html4-p (sink)
  "The html method's requested HTML version is given and below 5.0
   (piece-xml's SO-HTML4)."
  (and (eq (osink-method sink) :html)
       (%html-version-below-5-p (osink-html-version sink))))

(defun %o-frame-uri (sink frame)
  "FRAME's element's namespace URI, read back from the scope still in
   force at its end tag: the sink keeps no per-frame URI, and
   %SINK-END-ELEMENT unwinds the scope only AFTER it has decided.
   Read back rather than recorded because the frame is a defstruct in
   a live image — the URI is wanted at one place and the scope already
   holds it (prefix normalization dropped the prefix and bound the
   default namespace, so the lookup still answers the XHTML URI)."
  (let* ((qname (oframe-qname frame))
         (colon (position #\: qname))
         (prefix (if colon (subseq qname 0 colon) "")))
    (or (cdr (assoc prefix (osink-scope sink) :test #'string=)) "")))

(defun %o-mark-non-inheriting (sink)
  "Record on SINK's open element that its namespace nodes are not
   inherited by the elements written inside it — XSLT 3.0 §11.7,
   inherit-namespaces=\"no\". The piece builder records the same fact
   (PB-MARK-NON-INHERITING); this sink ignored it until 2026-10-05, so a
   serialised result kept the parent's default namespace in force for a
   prefixed child (XSLT30TS namespace-0913/0914)."
  (let ((frame (first (osink-stack sink))))
    (when frame (setf (oframe-non-inheriting frame) t))))

(defun %o-inherited-default (frames)
  "The default namespace an element written inside FRAMES, its open ancestors
   innermost first, has from them, or \"\": XSLT 3.0 §5.7.1's last rule, as the
   piece tree reads it (IN-SCOPE-NAMESPACE-BINDINGS) — the nearest one's that has
   one of its own, or that is in no namespace, and none where that one is
   non-inheriting."
  (dolist (frame frames "")
    (let ((own (oframe-own-default frame)))
      (when (listp own) ; a scope list, or NIL
        (setf own (cdr (find-if (lambda (b) (and (zerop (length (car b))) (plusp (length (cdr b)))))
                                own))))
      (when own
        (return (if (oframe-non-inheriting frame) "" own))))))

(defun %o-hold-inherited-default (sink frame parents)
  "FRAME, a PREFIXED element just opened inside PARENTS: under a non-inheriting
   one it has the default %O-INHERITED-DEFAULT says, which the text's scope may
   not. The difference is put in force and held (OFRAME-INHERITED-DEFAULT) until
   the start tag closes. An unprefixed child needs nothing here — its own
   binding is declared or undeclared by %SINK-START-ELEMENT's own-namespace
   rule — and a prefixed binding cannot be undeclared in XML 1.0, so the default
   is the whole of what serialisation can carry. Until internal record of 2026-12-04 xmlns=\"\" was
   declared at once: with the child's own default after it, twice on one tag."
  (when (and parents (oframe-non-inheriting (first parents)))
    (let ((inherited (%o-inherited-default parents)))
      (unless (string= inherited (%o-scope-default sink))
        (let ((binding (cons "" inherited)))
          (push binding (osink-scope sink))
          (push binding (oframe-bindings frame))
          (setf (oframe-inherited-default frame) binding
                (oframe-scope-object frame) nil))))))

(defun %o-own-default (sink frame uri)
  "The open element FRAME is given the default namespace URI of its own. One it
   was to have from its ancestors (OFRAME-INHERITED-DEFAULT) is withdrawn, and
   the scope is again what the text around the element says."
  (setf (oframe-own-default frame) uri)
  (let ((held (oframe-inherited-default frame)))
    (when held
      (flet ((without (list) ; its tail is shared: scopes are persistent
               (append (ldiff list (member held list :test #'eq))
                       (rest (member held list :test #'eq)))))
        (setf (osink-scope sink) (without (osink-scope sink))
              (oframe-bindings frame) (without (oframe-bindings frame))
              (oframe-inherited-default frame) nil)))))

(defmethod %sink-start-element ((sink octet-sink) namespace-uri local-name prefix)
  ;; Under prefix normalization an XHTML / SVG / MathML element is
  ;; written by its local name and binds the DEFAULT namespace.
  (let* ((normalized (and prefix (plusp (length prefix))
                          (%o-prefix-normalization-p sink)
                          (%html5-normalized-uri-p namespace-uri)))
         (prefix (if normalized "" prefix))
         (qname (if (and prefix (plusp (length prefix)))
                    (concatenate 'string prefix ":" local-name)
                    local-name)))
    (%o-refuse-composing-start sink qname "an element name" :normalize nil)
    (multiple-value-bind (frame inline-p) (%o-open-frame sink local-name qname namespace-uri)
      (let ((parent (first (osink-stack sink))))
        (cond
          ((%o-hold-candidate-p parent local-name)
           ;; Serialization 3.1 §6.1.14 / §7.4.13: a `meta' directly under
           ;; an injecting `head' is HELD until its attributes say whether
           ;; it is the author's Content-Type meta (OFRAME, %O-RELEASE-
           ;; FRAME). The parent's start tag closes NOW — the injected meta
           ;; must precede this child whether or not it survives — but the
           ;; indent and the `<meta' bytes wait with the frame.
           (%o-close-start-tag sink parent)
           (setf (oframe-holding frame) t)
           (push (lambda ()
                   (%o-indent-child sink parent nil)
                   (setf (oframe-has-content parent) t
                         (oframe-last-inline parent) nil)
                   (%o-byte sink +byte-lt+)
                   (%o-utf8 sink qname))
                 (oframe-held frame)))
          (t
           (%o-note-child sink inline-p t)
           (%o-ensure-started sink qname namespace-uri)
           (%o-byte sink +byte-lt+)
           (%o-utf8 sink qname)))
        ;; inherit the parent's whole-scope claim (see %SINK-NAMESPACES)
        (when parent (setf (oframe-scope-object frame) (oframe-scope-object parent)))
        (push frame (osink-stack sink))
        (if (plusp (length prefix))
            (%o-hold-inherited-default sink frame (rest (osink-stack sink)))
            (setf (oframe-own-default frame) (or namespace-uri "")))
        ;; The element's OWN namespace binding is declared here if it is not
        ;; already in force — a start-element in a namespace nobody has
        ;; declared is unserialisable otherwise. This is what STP's
        ;; make-element and the piece builder's %pb-declare-carriage both do
        ;; implicitly, and it is why COPY-NAMESPACE-NODES skips the element's
        ;; own prefix: it assumes the element carries it. Found by the tee
        ;; differential on 2026-08-19 — xsl:copy of a default-namespace root
        ;; came out with every binding but xmlns=… itself.
        (let ((p (or prefix "")) (u (or namespace-uri "")))
          (unless (equal (cdr (assoc p (osink-scope sink) :test #'string=)) u)
            ;; only when the element is actually IN a namespace, or is undeclaring one
            (when (or (plusp (length u))
                      (plusp (length (or (cdr (assoc "" (osink-scope sink) :test #'string=)) ""))))
              (%sink-namespace sink p u))))
        frame))))

(defun %o-island-p (sink frame)
  "Is FRAME's element an XML island under the html method — one it does
   not serialize as an HTML element (piece-xml's %SERIALIZED-AS-HTML-P)?
   Serialization 3.1 §7.1: `the HTML output method will not output an
   element differently from the XML output method unless the element is
   to be serialized as an HTML element.'"
  (and (eq (osink-method sink) :html)
       (not (%serialized-as-html-p (%o-frame-uri sink frame) (%o-html4-p sink)))))

(defmethod %sink-end-element ((sink octet-sink))
  (let* ((frame (pop (osink-stack sink)))
         (method (osink-method sink))
         (htmlish (member method '(:html :xhtml)))
         ;; EXPECTED TO BE EMPTY, which is not `has a void name': the
         ;; xhtml method recognizes an HTML element by its NAMESPACE
         ;; and reads the EMPTY-content-model table below html-version
         ;; 5.0 (piece-xml's %EXPECTED-EMPTY-P, the same rule for both
         ;; serialisers — the tee differential holds them to it).
         (void (and htmlish
                    (%expected-empty-p method (oframe-local frame)
                                       (%o-frame-uri sink frame)
                                       (%o-prefix-normalization-p sink)
                                       (%o-html4-p sink)))))
    ;; a HELD meta's verdict (see OFRAME): replayed now, or dropped whole
    (%o-release-frame sink frame)
    (cond
      ((oframe-discard frame)
       ;; the author's Content-Type meta: no bytes at all, only the
       ;; scope restore below
       nil)
      ;; Never opened by a child: the empty forms. The HTML families
      ;; split it three ways, and only the XML one is self-closing —
      ;; the same table as piece-xml's, for the same reasons.
      ((not (oframe-tag-closed frame))
       (cond
         ((oframe-inject-meta frame)
          ;; an empty <head> still gets its meta
          (%o-close-start-tag sink frame)
          (%o-latin sink "</") (%o-utf8 sink (oframe-qname frame)) (%o-byte sink +byte-gt+))
         ;; an XML island under the html method closes as XML does —
         ;; piece-xml's %PUT-EMPTY-HTML-CLOSE, the same rule (2026-10-14)
         ((%o-island-p sink frame) (%o-latin sink "/>"))
         ((and htmlish void (eq method :html)) (%o-byte sink +byte-gt+))
         ;; xhtml: the space before `/>' is the REC's HTML-compatibility
         ;; rule (piece-xml's %EMIT-RECORD cites it) — not with HTML5
         ;; under 4.0 (%XHTML-VOID-CLOSE, 2026-10-15)
         ((and htmlish void)
          (%o-latin sink (%xhtml-void-close (osink-rules-40 sink) (%o-prefix-normalization-p sink))))
         (htmlish (%o-byte sink +byte-gt+)
                  (%o-latin sink "</") (%o-utf8 sink (oframe-qname frame)) (%o-byte sink +byte-gt+))
         (t (%o-latin sink "/>"))))
      (t
       ;; the end tag's indent: the same refusals as %O-INDENT-CHILD's —
       ;; not inside a formatted element, not after an inline child
       (when (and (osink-indent sink) (not (oframe-saw-text frame))
                  (eq (oframe-text-mode frame) :escape)
                  (not (oframe-no-indent frame))
                  (not (oframe-last-inline frame))
                  (%beside-element-p htmlish nil (oframe-last-element frame)))
         (%o-byte sink +byte-lf+)
         (loop repeat (* 3 (length (osink-stack sink))) do (%o-byte sink +byte-space+)))
       (%o-latin sink "</") (%o-utf8 sink (oframe-qname frame)) (%o-byte sink +byte-gt+)))
    ;; Restore the namespace scope in force before this element.
    (setf (osink-scope sink)
          (nthcdr (length (oframe-bindings frame)) (osink-scope sink)))))

(defun %o-normalized (sink string)
  "STRING in the sink's normalization form (Serialization 3.1 §5.1.9),
   or itself; the streaming sink normalizes each text and attribute
   value as it arrives — the whole-result form piece-xml applies is out
   of a stream's reach."
  (let ((form (%normalization-keyword (osink-normalization-form sink) (osink-method sink))))
    (if form (cl-xml-vocabularies/text:owned-normalize string form) string)))

(defun %o-refuse-composing-start (sink string what &key table (normalize t))
  "The streaming half of fully-normalized (internal record of 2026-10-30): piece-xml's
   %REFUSE-COMPOSING-START over STRING, the start of a relevant construct
   WHAT, when the sink's form is fully-normalized — after the one door,
   %NORMALIZATION-KEYWORD, has refused the form for a method that does not
   support it. Character data (WHAT \"character data\") is judged only where
   it BEGINS a run: a text event at OSINK-TEXT-END, just after the last
   character data written, continues the run, as adjacent text nodes are
   one in the tree. The caller marks OSINK-TEXT-END after writing it."
  (let ((form (osink-normalization-form sink)))
    (when (%fully-normalized-form-p form)
      (%normalization-keyword form (osink-method sink))
      (unless (and (equal what "character data")
                   (= (osink-text-end sink) (sink-output-position sink)))
        (%refuse-composing-start string table what :normalize normalize)))))

(defun %o-attribute-value (sink local-name value)
  "(values VALUE-AS-WRITTEN URI-ATTRIBUTE-P): a URI attribute of the
   html families under escape-uri-attributes (Serialization 3.1 §7.4.12)
   has its non-ASCII characters percent-encoded as UTF-8 after NFC; the
   second value tells %O-ESCAPED not to map it (Serialization 3.1 §11). Normalization of
   an ordinary value is %O-ESCAPED's, run by run around the map."
  (let ((uri-p (and (osink-escape-uri-attributes sink)
                    (member (osink-method sink) '(:html :xhtml))
                    (%html-uri-attribute-p local-name)
                    t)))
    (values
     (if (and uri-p (some (lambda (c) (or (>= (char-code c) 128)
                                           ;; a space too, for the browser
                                           ;; profile (decision of 2026-11-29)
                                           (and *html-uri-escape-space* (char= c #\Space))))
                          value))
         (let ((octets (cl-xml-vocabularies/text:encode-string
                        (cl-xml-vocabularies/text:owned-normalize value :nfc))))
           (cl-xml-vocabularies/text:decode-octets (%uri-escape-octets octets 0 (length octets))
                                                   :encoding :latin-1))
         value)
     uri-p)))

(defun %o-refuse-html4-characters (sink string)
  "SERE0014 for a character of STRING, text or an attribute value, that
   %HTML4-FORBIDDEN-CODE-P names, when the sink writes the html method below
   HTML5 (%O-HTML4-P; spec:ser-31#HTML_CHARDATA) — the refusal XSLT's
   %CHECK-HTML-CONTENT makes over the tree before the character sink
   writes, made here as each value arrives. Raw text (script, style) and
   XML islands too, since that check walks every text node (internal record of 2026-11-12,
   decision of 2026-11-12; until then this sink wrote references, or the character
   itself in raw text)."
  (when (%o-html4-p sink)
    (let ((c (find-if (lambda (c) (%html4-forbidden-code-p (char-code c))) string)))
      (when c
        (error "err:SERE0014 — the html output method (version ~a) cannot write the control character #x~x"
               (osink-html-version sink) (char-code c))))))

(defmethod %sink-text ((sink octet-sink) string)
  (when (plusp (length string))
    (%o-refuse-html4-characters sink string)
    (%o-ensure-prologue sink)
    (let ((parent (first (osink-stack sink))))
      (when parent
        (%o-close-start-tag sink parent)
        (setf (oframe-has-content parent) t
              (oframe-saw-text parent) t))
      (case (and parent (oframe-text-mode parent))
        (:cdata (%o-refuse-composing-start sink string "character data")
                (%o-cdata sink (%o-normalized sink string)))
        (:raw (%o-utf8 sink string))
        ;; Normalization is %O-ESCAPED's, run by run around the map.
        (t (%o-refuse-composing-start sink string "character data"
                                      :table (osink-character-map sink))
           (%o-escaped sink string nil))))
    (setf (osink-text-end sink) (sink-output-position sink))))

(defmethod %sink-raw-text ((sink octet-sink) string)
  ;; disable-output-escaping (XSLT 3.0 §26.2): the characters as they are —
  ;; not escaped, and not in a CDATA section either (`CDATA is treated as
  ;; an alternative escaping mechanism, which is disabled by the
  ;; disable-output-escaping option')
  (when (plusp (length string))
    (%o-refuse-html4-characters sink string)
    (%o-ensure-prologue sink)
    (let ((parent (first (osink-stack sink))))
      (when parent
        (%o-close-start-tag sink parent)
        (setf (oframe-has-content parent) t
              (oframe-saw-text parent) t)))
    (%o-refuse-composing-start sink string "character data")
    (%o-utf8 sink string)
    (setf (osink-text-end sink) (sink-output-position sink))))

(defmethod %sink-content-started-p ((sink octet-sink))
  ;; The frame's HAS-CONTENT is exactly the fact: the start tag is closed.
  (let ((frame (first (osink-stack sink))))
    (and frame (oframe-has-content frame))))

(defmethod %sink-open-element-namespace ((sink octet-sink))
  ;; %SINK-START-ELEMENT puts the element's own binding in scope, so the
  ;; element's prefix, looked up there, is its namespace; an unprefixed
  ;; element with no default binding in force is in no namespace.
  (let ((frame (first (osink-stack sink))))
    (if frame
        (let* ((qname (oframe-qname frame))
               (colon (position #\: qname))
               (prefix (if colon (subseq qname 0 colon) "")))
          (values (or (cdr (assoc prefix (osink-scope sink) :test #'string=)) "") t))
        (values nil nil))))

(defmethod %sink-open-element ((sink octet-sink))
  ;; the open element's FRAME, or NIL at the document level
  (first (osink-stack sink)))

(defun %o-attribute-writer (sink prefix local-name value minimised)
  "A thunk writing one attribute's bytes into FRAME's start tag, decided
   NOW — the value as written (%O-ATTRIBUTE-VALUE) and whether it is
   written raw (%O-ATTRIBUTE-RAW-P reads the stack, which no longer has
   FRAME on top by a held meta's end tag) — called at once, or at a held
   meta's release (%SINK-ATTRIBUTE; split out of it in internal record of 2026-11-20).
   MINIMISED, %SINK-ATTRIBUTE's judgment (it compares the value with the
   name, so it stays where the I2 allowlist has it): an html boolean
   attribute written by its name alone, `checked=\"checked\"' → `checked'."
  (multiple-value-bind (v uri-p) (%o-attribute-value sink local-name value)
    (let ((raw (%o-attribute-raw-p sink)))
      (lambda ()
        (%o-byte sink +byte-space+)
        (cond
          (minimised (%o-utf8 sink local-name))
          (t
           (when (and prefix (plusp (length prefix)))
             (%o-utf8 sink prefix) (%o-byte sink 58))   ; #\:
           (%o-utf8 sink local-name)
           (%o-latin sink "=\"")
           ;; inside script or style, unescaped (%O-ATTRIBUTE-RAW-P)
           (if raw
               (%o-utf8 sink v)
               (%o-escaped sink v t uri-p))
           (%o-byte sink +byte-quot+)))))))

(defun %o-declare-attribute-prefix (sink prefix uri)
  "Declare a prefixed attribute's binding on the open element when it is
   not the one in force — the rule the pieces writer applies to every
   prefix a start tag USES (%EMIT-BINDINGS) and this sink applied only to
   the element's own name (%SINK-START-ELEMENT). The transform sends no
   namespace event for an xsl:attribute in a namespace not in scope, so
   until internal record of 2026-11-20 (H4) this sink wrote `<out z:x=\"1\"/>', which does not
   re-parse. Namespace fixup is the processor's (XSLT 3.0 §5.7.3); the
   declaration joins the held ones, written sorted with them just before
   the attribute (%O-WRITE-HELD-DECLARATIONS)."
  (when (and prefix (plusp (length prefix)) uri (plusp (length uri))
             (not (equal (cdr (assoc prefix (osink-scope sink) :test #'string=)) uri)))
    (%sink-namespace sink prefix uri)))

(defmethod %sink-attribute ((sink octet-sink) namespace-uri local-name prefix value)
  (let ((frame (first (osink-stack sink))))
    (unless frame (refuse sink :attribute))
    (when (oframe-has-content frame)
      ;; XTDE0410 in XSLT's words; the sink's fact is that the tag is
      ;; already closed and there is nowhere to write it.
      (refuse sink :attribute))
    (%o-refuse-composing-start sink (if (and prefix (plusp (length prefix)))
                                        (concatenate 'string prefix ":" local-name)
                                        local-name)
                               "an attribute name" :normalize nil)
    (%o-refuse-html4-characters sink value)
    ;; xml:space="preserve": nothing under this element is indented
    ;; (Serialization 3.1 §5.1.4; piece-xml's %XML-SPACE-PRESERVE-P, the
    ;; same per-element rule the tee differential holds both writers to)
    ;; only an attribute in a namespace can be xml:space; its name interned
    ;; once here, compared by identity there (invariant I2)
    (when (and namespace-uri (plusp (length namespace-uri))
               (%xml-space-preserve-attribute-p
                (cl-xml-vocabularies/eqname:name-symbol
                 (concatenate 'string "Q{" namespace-uri "}" local-name))
                value))
      (setf (oframe-no-indent frame) t))
    (%o-declare-attribute-prefix sink prefix namespace-uri)
    ;; a HELD meta (see OFRAME): this attribute may be the verdict —
    ;; piece-xml's judgment, the charset attribute too under 4.0
    ;; (%DISCARDED-META-ATTRIBUTE-P, 2026-10-15)
    (when (and (oframe-holding frame)
               (%discarded-meta-attribute-p local-name value (osink-rules-40 sink)))
      (setf (oframe-discard frame) t))
    ;; written NOW, after the declarations held so far, sorted
    ;; (%O-WRITE-HELD-DECLARATIONS; internal record of 2026-11-20) — or, for a held meta,
    ;; queued with them (see OFRAME)
    (let ((emit (%o-attribute-writer
                 sink prefix local-name value
                 ;; html boolean attributes minimise: `checked="checked"` → `checked`
                 (and (eq (osink-method sink) :html)
                      (%html-boolean-attribute-p (oframe-local frame) local-name :html)
                      (string-equal value local-name)))))
      (if (oframe-holding frame)
          (push (lambda () (%o-write-held-declarations sink frame) (funcall emit))
                (oframe-held frame))
          (progn (%o-write-held-declarations sink frame) (funcall emit))))))

(defmethod %sink-namespace ((sink octet-sink) prefix uri)
  (let ((frame (first (osink-stack sink)))
        (prefix (or prefix "")) (uri (or uri "")))
    (unless frame (refuse sink :namespace))
    (when (oframe-has-content frame) (refuse sink :namespace))
    (when (zerop (length prefix)) (%o-own-default sink frame uri))
    ;; Only what is NEW at this point — a redeclaration of the binding
    ;; already in force writes nothing, which is what keeps a copied
    ;; subtree from re-declaring its ancestors' namespaces at every
    ;; level. A CONFLICTING redeclaration is the caller's error (the
    ;; protocol says answer NIL); here it is written, since XML permits
    ;; it and the producer decides.
    (let ((in-force (cdr (assoc prefix (osink-scope sink) :test #'string=))))
      (unless (equal in-force uri)
        ;; HELD, to go out sorted by prefix at the tag's next attribute
        ;; or its close (%O-WRITE-HELD-DECLARATIONS; internal record of 2026-11-20) — a held
        ;; meta's too, after its replayed `<meta'; the scope is extended
        ;; now either way and %SINK-END-ELEMENT's restore unwinds it
        (push (cons prefix uri) (oframe-held-declarations frame))
        (push (cons prefix uri) (osink-scope sink))
        (push (cons prefix uri) (oframe-bindings frame))
        ;; a binding this frame adds may shadow one in the inherited
        ;; scope claim, so the claim no longer holds for descendants
        (setf (oframe-scope-object frame) nil)))
    t))

(defmethod %sink-namespaces ((sink octet-sink) bindings &key skip-prefix)
  "The whole in-scope set of a copied source element. THE FAST PATH IS
   THE POINT, exactly as for PB-DECLARE-NAMESPACES: BINDINGS from a
   scaffold is one shared list per source scope, and every element
   copied from the same scope presents the same object. If it is EQ to
   the claim in force at this frame, every binding is already declared
   and nothing is written — one EQ instead of thirty ASSOC-with-STRING=
   probes. Measured 2026-08-19 on VOL04 identity: 2,924,871 namespace
   events for 88,563 elements, 20% of the sink's time, before this
   method existed."
  (let ((frame (first (osink-stack sink))))
    (cond
      ((null bindings) t)
      ((and frame (eq bindings (oframe-scope-object frame)))
       ;; an unprefixed element's name has said its own
       (unless (stringp (oframe-own-default frame)) (setf (oframe-own-default frame) bindings))
       t)
      (t
       (let ((own (or skip-prefix ""))
             (normalize (%o-prefix-normalization-p sink)))
         (dolist (b bindings)
           (unless (or (equal (car b) own)
                       (undeclaration-no-node-p b)
                       ;; Serialization 3.1 §6: a declaration of one of
                       ;; the three namespaces is removed under prefix
                       ;; normalization.
                       (and normalize (%html5-normalized-uri-p (cdr b))))
             (%sink-namespace sink (car b) (cdr b))))
         ;; Record the claim only if it is TRUE: the skipped binding
         ;; must be what is in force for that prefix (start-element
         ;; declared the element's own namespace, which is normally
         ;; exactly this — but the caller decides what to skip).
         (when frame
           (let ((skipped (assoc own bindings :test #'string=)))
             (when (or (null skipped)
                       (equal (cdr (assoc own (osink-scope sink) :test #'string=))
                              (cdr skipped)))
               (setf (oframe-scope-object frame) bindings)))))
       t))))

(defun %o-refuse-comment-characters (sink string what)
  "PIECE-XML's %REFUSE-COMMENT-CHARACTERS over a comment's or PI's STRING
   under the sink's XML version (%O-XML-VERSION) — SERE0006 for a
   character a comment or PI cannot hold (spec:ser-31#XML_VERSION) — for
   the xml and xhtml methods, as %CHECK-COMMENT-SLICE asks it (internal record of 2026-11-12,
   decision of 2026-11-12; until then written literally)."
  (unless (eq (osink-method sink) :html)
    (%refuse-comment-characters string what (%o-xml-version sink))))

(defmethod %sink-comment ((sink octet-sink) string)
  (%o-refuse-comment-characters sink string "comment")
  (%o-ensure-prologue sink)
  (%o-note-child sink)
  (%o-latin sink "<!--") (%o-utf8 sink string) (%o-latin sink "-->"))

(defmethod %sink-processing-instruction ((sink octet-sink) target data)
  (%o-refuse-comment-characters sink data "processing instruction")
  (%o-ensure-prologue sink)
  (%o-refuse-composing-start sink target "a processing-instruction target" :normalize nil)
  (%o-note-child sink)
  (cond
    ;; spec:ser-40#HTML_COMMENTS_AND_PIS “Writing Comments and Processing Instructions”, HTML5: an HTML comment, `<!--?target
    ;; data?-->', adjacent hyphens separated (piece-xml's %EMIT-HTML5-PI;
    ;; the judgment is %HTML5-PI-COMMENT-P, 2026-10-15)
    ((%html5-pi-comment-p (osink-method sink) (osink-rules-40 sink) (%o-html4-p sink))
     (%o-latin sink "<!--?") (%o-utf8 sink (%hyphen-separated-string target))
     (when (plusp (length data))
       (%o-byte sink +byte-space+) (%o-utf8 sink (%hyphen-separated-string data)))
     (%o-latin sink "?-->"))
    (t
     (%o-latin sink "<?") (%o-utf8 sink target)
     (when (plusp (length data)) (%o-byte sink +byte-space+) (%o-pi-data sink data))
     ;; `>' under the html method (piece-xml's %PI-TERMINATOR)
     (%o-latin sink (%pi-terminator (osink-method sink))))))

(defun %o-blittable-p (sink &optional node)
  "Whether this sink may copy source octets verbatim — and, given NODE,
   the element whose content would go out, whether its document's source
   may.

   Each NIL here names a rule that would rewrite the copied content,
   which the source bytes predate:
     character-map        replaces characters in text (Serialization §11)
     cdata-section-elements  re-wraps text in CDATA per element name
     indent               inserts whitespace between element children
     method other than :xml  html/xhtml have their own escaping and
                          their own empty-element rules (`<br>`), so
                          source XML bytes are not valid output there
     normalization-form   normalizes text and attribute values, and
                          fully-normalized judges where they begin
                          (Serialization 3.1 §5.1.9; internal record of 2026-10-30: the blit
                          had carried the source's characters past both)
     version 1.1          a comment or PI the source held as XML 1.0 may
                          hold a C1 control the 1.1 output refuses
                          (%O-REFUSE-COMMENT-CHARACTERS; internal record of 2026-11-12: the
                          blit had carried it past the refusal)
     a source holding a character written as a reference
                          under 1.0 the source may hold #x7F-#x9F and
                          LINE SEPARATOR literally, which the text and
                          attribute writers write as references (internal record of 2026-11-11's
                          and internal record of 2026-11-11's rules): the reader's per-document
                          flag, read in O(1) (NODE-SOURCE-REFERENCES-P;
                          internal record of 2026-11-14, decisions 346-347). Until then a scan
                          of the range each copy, for #x80-#x9F only
                          (internal record of 2026-11-13, decision of 2026-11-12), and before that none:
                          the blit had carried them literally
   COPY-NAMESPACES and the scope are not among them, being questions about
   the insertion point rather than the sink: %O-BLIT-RANGE asks them
   (internal record of 2026-12-02)."
  (and (eq (osink-method sink) :xml)
       (string= (%o-xml-version sink) "1.0")
       (null (osink-character-map sink))
       (null (osink-cdata-elements sink))
       (null (osink-indent sink))
       (null (%normalization-keyword (osink-normalization-form sink) :xml))
       (not (and node (node-source-references-p node)))))

(defmethod sink-prefers-copy-p ((sink octet-sink)) t)

(defun %o-copy-text (sink node)
  "A copied text NODE as an event on SINK. A record carrying the
   DISABLE-ESCAPING property (XSLT 3.0 §26.2, RAW-TEXT-NODE-P) keeps it
   through the copy; in %SINK-COPY's walk it took that method past the
   complexity ratchet."
  (if (raw-text-node-p node)
      (%sink-raw-text sink (string-value node))
      (%sink-text sink (string-value node))))

(defun %o-in-scope-default (bindings)
  "The default namespace BINDINGS — an element's in-scope namespaces,
   nearest first, as IN-SCOPE-NAMESPACE-BINDINGS answers them — give it:
   its URI, or \"\" when it holds none (an undeclaration included)."
  (dolist (b bindings "")
    (let ((p (car b)))
      (when (or (null p) (zerop (length (string p))))
        (return (or (cdr b) ""))))))

(defun %o-scope-default (sink)
  "The default namespace the text written so far gives SINK's insertion
   point: its URI, or \"\"."
  (or (cdr (assoc "" (osink-scope sink) :test #'string=)) ""))

(defun %o-copy-undeclare-default (sink bindings parent-default memo)
  "In %SINK-COPY's walk, the element just started, whose in-scope
   namespaces are BINDINGS: returns its own default (%O-IN-SCOPE-DEFAULT,
   memoized in the cons MEMO by the identity of BINDINGS — one scaffold
   scope presents one list, so a copy's elements cost one EQ), the next
   level's PARENT-DEFAULT. When it is a DESCENDANT of the copied node
   (PARENT-DEFAULT given: its tree parent is the element walked before it),
   its default is compared with that parent's in the TREE, not with the
   scope the text inherits (internal record of 2026-12-02, decision of 2026-11-29): an element that holds
   no default under a parent that holds one — a copy made under XQuery 3.1
   §3.9.1.3's no-inherit — is written with xmlns=\"\", which XML 1.0 can say;
   Serialization 3.1 §5 permits a reconstructed tree extra namespace nodes
   only for a PREFIX the text could not undeclare (Serialization 3.1 §5.1.8). An unprefixed
   element needs nothing here: %SINK-START-ELEMENT's own-name rule writes its
   default either way. The copied node itself is the producer's: its
   inheritance at the insertion point is the producer's rule (XSLT 3.0
   §11.1.3's inherit-namespaces, %O-HOLD-INHERITED-DEFAULT)."
  (let ((own (if (eq (car memo) bindings)
                 (cdr memo)
                 (setf (car memo) bindings
                       (cdr memo) (%o-in-scope-default bindings))))
        (frame (first (osink-stack sink))))
    (when (and parent-default (zerop (length own)) (plusp (length parent-default))
               frame (find #\: (oframe-qname frame)))
      (%sink-namespace sink "" ""))
    own))

(defun %o-copy-namespaces (sink node prefix copy-namespaces parent-default memo)
  "In %SINK-COPY's walk, the namespaces of NODE's copy, just started and named
   with PREFIX; returns the default its children's are compared with
   (%O-COPY-UNDECLARE-DEFAULT, whose PARENT-DEFAULT and MEMO these are), or NIL.

   The whole source scope goes through the identity-keyed path — every
   element of one scaffold scope presents the same list, and after the first
   only EQ runs. (A per-binding dedupe here was 33×33 string compares per VOL04
   element: 147 → 358 ms. Measured 2026-08-19.) With none copied, what fixup
   makes is each element's own in a stylesheet's copy (PB-WALK-COPY's
   :WITHHELD; internal record of 2026-12-04). Out of %SINK-COPY for the complexity ratchet."
  (cond (copy-namespaces
         (let ((bindings (in-scope-namespace-bindings node)))
           (%sink-namespaces sink bindings :skip-prefix prefix)
           (%o-copy-undeclare-default sink bindings parent-default memo)))
        (*stylesheet-namespace-nodes*
         (%o-mark-non-inheriting sink)
         nil)))

(defun %o-blit-range (sink node &optional (copy-namespaces t))
  "The source octets of NODE's content as (values OCTETS START END) when
   SINK may write them verbatim — %O-BLITTABLE-P of the sink and of NODE's
   document (the reader's flag: a character its source holds that the 1.0
   writers write as a reference declines, internal record of 2026-11-14), then the range
   NODE-SOURCE-CONTENT-RANGE gives — or NIL. Out of %SINK-COPY's walk,
   which the range's question took past the complexity ratchet.

   The octets assume NODE's SOURCE scope, so they are written only where
   the text's scope at this point is that scope (internal record of 2026-12-02): the copy
   carries NODE's namespaces (COPY-NAMESPACES — without them a prefix the
   source declared on NODE is unbound in the text), and the default the
   text gives NODE's children is NODE's own — the start tag declares every
   binding NODE holds, but not the ABSENCE of a default the output scope
   holds, and a no-namespace child written verbatim under it re-parses into
   that namespace (Serialization 3.1 §5: the reconstructed tree is the
   result tree)."
  (and copy-namespaces
       (%o-blittable-p sink node)
       (string= (%o-scope-default sink)
                (%o-in-scope-default (in-scope-namespace-bindings node)))
       (node-source-content-range node)))

(defmethod %sink-copy ((sink octet-sink) node &key (copy-namespaces t))
  "Deep-copy NODE by walking it through the navigator and re-emitting it
   as events on THIS sink — except for the CONTENT of an element whose
   backend can hand over the source octets it was parsed from, which
   goes out verbatim in one WRITE-SEQUENCE (`the copy-of shortcut`,
   backlog_stream_sink). The element's own start tag is always
   re-emitted as events, which is what reconciles the copy's namespace
   scope with the insertion point — every binding the element holds, and,
   below the copied node, the absence of a default its tree parent holds
   (%O-COPY-UNDECLARE-DEFAULT); a default the insertion point holds and
   the copied node does not is the one thing a start tag cannot reconcile
   for verbatim content, and %O-BLIT-RANGE declines it (internal record of 2026-12-02). See
   NODE-SOURCE-CONTENT-RANGE."
  (let ((memo (cons nil nil)))
   (labels ((walk (n &optional parent-default)
             (case (node-type n)
               (:document (dolist (c (child-nodes n)) (walk c)))
               (:element
                (let* ((qn (qualified-name n))
                       (colon (and qn (position #\: qn)))
                       (prefix (if colon (subseq qn 0 colon) ""))
                       (own-default nil))
                  (%sink-start-element sink (or (namespace-uri n) "") (local-name n) prefix)
                  (setf own-default
                        (%o-copy-namespaces sink n prefix copy-namespaces parent-default memo))
                  (dolist (a (attributes n))
                    (let* ((aq (qualified-name a))
                           (ac (and aq (position #\: aq))))
                      (%sink-attribute sink (or (namespace-uri a) "") (local-name a)
                                       (if ac (subseq aq 0 ac) "") (string-value a))))
                  ;; ---- THE BLIT ----
                  ;; The element's own start tag has just gone out as
                  ;; events, so the scope its children inherit is the
                  ;; one we established; the source octets for those
                  ;; children can go out verbatim — where that scope is
                  ;; the source's (%O-BLIT-RANGE; internal record of 2026-12-02). NIL from
                  ;; either half and the walk continues unchanged.
                  (multiple-value-bind (octets start end)
                      (%o-blit-range sink n copy-namespaces)
                    (cond
                      (octets
                       ;; the same bookkeeping any child event does:
                       ;; close the start tag, mark content (so the end
                       ;; tag is written long-form, not `/>`)
                       (%o-note-child sink)
                       (%o-blit sink octets start end))
                      (t (dolist (c (child-nodes n)) (walk c own-default)))))
                  (%sink-end-element sink)))
               (:text (%o-copy-text sink n))
               (:comment (%sink-comment sink (string-value n)))
               (:processing-instruction
                (%sink-processing-instruction sink (or (local-name n) "") (string-value n)))
               (:attribute
                (%sink-attribute sink (or (namespace-uri n) "") (local-name n)
                                 (let* ((aq (qualified-name n)) (ac (and aq (position #\: aq))))
                                   (if ac (subseq aq 0 ac) ""))
                                 (string-value n))))))
     (walk node))))

;;; ===================================================================
;;; The text method (internal record of 2026-11-12, decision of 2026-11-12)
;;; ===================================================================

(defclass octet-text-sink (octet-sink) ()
  (:documentation "The octet sink under the text output method
   (MAKE-OCTET-SINK :method :text): the result's character data and nothing
   else, as PIECE-XML's %EMIT-TEXT-METHOD writes it — no markup, no
   escaping (`without any escaping', spec:ser-31#text-output), and a
   character the encoding cannot represent SERE0008
   (spec:ser-31#TEXT_ENCODING), so the two sinks refuse alike. Until
   internal record of 2026-11-12 the sink took :text and wrote the xml method's markup and
   references. Elements still push frames, so the protocol's refusals (an
   attribute after content) and the holdback's snapshots are the octet
   sink's own; %SINK-COPY walks through these methods (%O-BLITTABLE-P is
   the xml method's alone)."))

(defun %o-text-child (sink)
  "An event under the text method: the parent frame has content (so an
   attribute after it is still refused), and the byte order mark goes out
   with the first event, where %O-ENSURE-STARTED writes it for the markup
   methods."
  (unless (osink-started sink)
    (setf (osink-started sink) t)
    (%o-byte-order-mark sink))
  (let ((parent (first (osink-stack sink))))
    (when parent (setf (oframe-has-content parent) t))))

(defun %o-text-method (sink string)
  "STRING as the text method writes character data, by %EMIT-TEXT-METHOD's
   owners over a string: under a character map %PUT-MAPPED's order (each
   unmapped run normalized and judged, a replacement raw and judged);
   otherwise the string in the sink's normalization form, a character
   outside the encoding SERE0008 (%PUT-TEXT-STRING)."
  (let ((repertoire (osink-repertoire sink))
        (table (osink-character-map sink))
        (form (%normalization-keyword (osink-normalization-form sink) :text))
        (out (%xml-out (max 16 (length string)))))
    (if table
        (%put-mapped out string table nil (make-ser-opts :repertoire repertoire :normalization form) nil)
        (%put-text-string out (if form (cl-xml-vocabularies/text:owned-normalize string form) string) repertoire))
    (loop for b across out do (%o-byte sink b))))

(defmethod %sink-start-element ((sink octet-text-sink) namespace-uri local-name prefix)
  (declare (ignore namespace-uri prefix))
  (%o-text-child sink)
  (let ((frame (%make-oframe local-name local-name :escape nil nil)))
    (push frame (osink-stack sink))
    frame))

(defmethod %sink-end-element ((sink octet-text-sink))
  (pop (osink-stack sink)))

(defmethod %sink-attribute ((sink octet-text-sink) namespace-uri local-name prefix value)
  ;; nothing written; the octet sink's refusals kept
  (declare (ignore namespace-uri local-name prefix value))
  (let ((frame (first (osink-stack sink))))
    (when (or (null frame) (oframe-has-content frame))
      (refuse sink :attribute))))

(defmethod %sink-namespace ((sink octet-text-sink) prefix uri)
  (declare (ignore prefix uri))
  (let ((frame (first (osink-stack sink))))
    (when (or (null frame) (oframe-has-content frame))
      (refuse sink :namespace)))
  t)

(defmethod %sink-namespaces ((sink octet-text-sink) bindings &key skip-prefix)
  (declare (ignore bindings skip-prefix))
  t)

(defmethod %sink-comment ((sink octet-text-sink) string)
  ;; the text method writes no comment (%EMIT-TEXT-METHOD), so judges none
  (declare (ignore string))
  (%o-text-child sink))

(defmethod %sink-processing-instruction ((sink octet-text-sink) target data)
  (declare (ignore target data))
  (%o-text-child sink))

(defmethod %sink-text ((sink octet-text-sink) string)
  (when (plusp (length string))
    (%o-text-child sink)
    (%o-text-method sink string)
    (setf (osink-text-end sink) (sink-output-position sink))))

(defmethod %sink-raw-text ((sink octet-text-sink) string)
  ;; disable-output-escaping changes nothing where nothing is escaped
  (%sink-text sink string))

;;; ===================================================================
;;; Holdback — loom L2 (scoped 2026-08-21, built 2026-10-19)
;;; ===================================================================
;;;
;;; design_loom_builder's L2: `hold back the log suffix … flush on
;;; success, discard on rollback. Buffer the log, never the tree.' A
;;; SINK-CHECKPOINT opens a HOLD; SINK-ROLLBACK discards what came after
;;; it and SINK-RELEASE commits it. The two halves the design named:
;;;
;;;   COLLECTING (no OUT): nothing has left the sink, so a hold is a mark
;;;   on CHUNKS. Rollback truncates CHUNKS to it.
;;;
;;;   STREAMING (OUT): while any hold is open, %O-FLUSH and %O-BLIT push
;;;   onto HELD instead of writing OUT; rollback truncates HELD; the
;;;   release that leaves no hold open writes HELD to OUT in order.
;;;
;;; Either way the checkpoint first flushes the buffer, so a mark is
;;; always a chunk boundary and FILL is 0 at it; and it snapshots the
;;; SERIALIZER STATE that must rewind with the bytes: the element STACK
;;; (each frame's slots, restored IN PLACE — a frame is also the identity
;;; %SINK-OPEN-ELEMENT hands out), the namespace SCOPE, and STARTED /
;;; DOCTYPE-OWED, because the declaration and doctype are written lazily
;;; at the first event and must be written again, once, when the
;;; document element is re-emitted after a rollback. O(depth), as the
;;; piece builder's checkpoint is.
;;;
;;; HOLDS NEST. Every hold extends to the present, so the held region is
;;; everything after the OLDEST open hold's mark, and bytes reach OUT
;;; only when no hold is open. EXEC-TRY's holds nest by construction; a
;;; validator's (step S2) need not, so the order is not enforced on
;;; release: releasing a hold that is not the newest marks it, and it is
;;; popped when everything above it has gone. Rolling back a hold
;;; discards every hold opened after it with it — their bytes are after
;;; its mark — and a later release or rollback of one of those is a
;;; no-op on a spent token.

(defstruct (osink-hold (:constructor %make-osink-hold))
  (mark nil :type list)          ; the HELD or CHUNKS cons at the checkpoint
  (frames '() :type list)        ; ((FRAME . COPY) …) for the whole stack
  (stack '() :type list)
  (scope '() :type list)
  (started nil)
  (doctype-owed nil)
  (written 0 :type fixnum)
  (released nil :type boolean))

(defun %o-restore-frame (frame saved)
  "FRAME's slots set back to SAVED's, a COPY-OFRAME taken at a checkpoint."
  (dolist (slot (host:class-slots (class-of frame)) frame)
    (let ((name (host:slot-definition-name slot)))
      (setf (slot-value frame name) (slot-value saved name)))))

(defmethod sink-checkpoint ((sink octet-sink))
  (%o-flush sink)
  (let ((hold (%make-osink-hold
               :mark (if (osink-out sink) (osink-held sink) (osink-chunks sink))
               :frames (mapcar (lambda (f) (cons f (copy-oframe f))) (osink-stack sink))
               :stack (osink-stack sink)
               :scope (osink-scope sink)
               :started (osink-started sink)
               :doctype-owed (osink-doctype-owed sink)
               :written (osink-written sink))))
    (push hold (osink-holds sink))
    hold))

(defun %o-release-held (sink)
  "Pop the released holds off the top; with none left open, the held
   bytes go to OUT in the order they were accepted."
  (loop while (and (osink-holds sink) (osink-hold-released (first (osink-holds sink))))
        do (pop (osink-holds sink)))
  (when (and (null (osink-holds sink)) (osink-out sink) (osink-held sink))
    (dolist (chunk (reverse (osink-held sink)))
      (write-sequence chunk (osink-out sink)))
    (setf (osink-held sink) '())))

(defmethod sink-release ((sink octet-sink) token)
  (when (member token (osink-holds sink) :test #'eq)
    (setf (osink-hold-released token) t)
    (%o-release-held sink)))

(defmethod sink-rollback ((sink octet-sink) token)
  (let ((tail (member token (osink-holds sink) :test #'eq)))
    (when tail
      ;; this hold and every hold opened after it
      (setf (osink-holds sink) (rest tail))
      (if (osink-out sink)
          (setf (osink-held sink) (osink-hold-mark token))
          (setf (osink-chunks sink) (osink-hold-mark token)))
      (setf (osink-fill sink) 0
            (osink-written sink) (osink-hold-written token)
            (osink-stack sink) (osink-hold-stack token)
            (osink-scope sink) (osink-hold-scope token)
            (osink-started sink) (osink-hold-started token)
            (osink-doctype-owed sink) (osink-hold-doctype-owed token))
      (loop for (frame . saved) in (osink-hold-frames token)
            do (%o-restore-frame frame saved))
      ;; a hold below may have been released while this one was open
      (%o-release-held sink))))

(defmethod sink-reversible-p ((sink octet-sink))
  ;; collecting — and canonical, which buffers until the finish — keeps
  ;; every octet in the process; writing to a stream, an unheld octet
  ;; may already be gone (SINK-REVERSIBLE-P)
  (null (osink-out sink)))

(defmethod sink-output-position ((sink octet-sink))
  ;; every octet accepted: flushed or blitted, and in the buffer — what
  ;; makes EXEC-TRY's XTDE3530 answerable for this sink (XSLT 3.0 §13.2)
  ;; — and every declaration the open start tag HOLDS (internal record of 2026-11-20): each
  ;; was written at once before, so a try body that only adds one still
  ;; moves the position. Only the top frame can hold, and each held
  ;; declaration writes more than one octet when it goes out, so the
  ;; position never repeats.
  (let ((frame (first (osink-stack sink))))
    (+ (osink-written sink) (osink-fill sink)
       (if frame (length (oframe-held-declarations frame)) 0))))

(defun octet-sink-octets-released (sink)
  "The octets SINK has written to its stream: what LEFT it, never taken
   back (internal record of 2026-12-03, decision of 2026-12-03). Unlike SINK-OUTPUT-POSITION, which
   counts what was accepted — the buffer and what a hold keeps back
   included, and so steps back when a hold is rolled back — this only
   grows. A collecting sink (no stream) has released nothing until the
   caller reads it."
  (if (osink-out sink)
      (- (osink-written sink)
         (loop for chunk in (osink-held sink) sum (length chunk)))
      0))

;;; ===================================================================
;;; The tee
;;; ===================================================================
;;;
;;; David: "if we wanted validation on production we could be building
;;; a shadow tree in parallel — it could be non-blocking." Bind
;;; (make-tee-sink octet-sink piece-builder) and both see every event.
;;; Same thread, in order — the response is not HELD for the tree, and
;;; validation of the tree is a RESULT after the last byte, not a gate.
;;; A worker-thread variant is a later measurement.

(defclass tee-sink ()
  ((sinks :initarg :sinks :reader tee-sinks)))

(defun make-tee-sink (&rest sinks) (make-instance 'tee-sink :sinks sinks))

(macrolet ((tee (name lambda-list)
             `(defmethod ,name ((sink tee-sink) ,@lambda-list)
                (let (last)
                  (dolist (s (tee-sinks sink) last)
                    (setf last (,name s ,@(remove '&key (mapcar (lambda (p) (if (consp p) (car p) p)) lambda-list))))))))
             (tee-copy ()
               `(defmethod %sink-copy ((sink tee-sink) node &key (copy-namespaces t))
                  (let (last)
                    (dolist (s (tee-sinks sink) last)
                      (setf last (%sink-copy s node :copy-namespaces copy-namespaces)))))))
  (tee %sink-start-element (namespace-uri local-name prefix))
  (tee %sink-end-element ())
  (tee %sink-text (string))
  (tee %sink-attribute (namespace-uri local-name prefix value))
  (tee %sink-namespace (prefix uri))
  (tee %sink-comment (string))
  (tee %sink-processing-instruction (target data))
  (tee %sink-item (item))
  (tee-copy))

(defmethod sink-prefers-copy-p ((sink tee-sink))
  ;; Only if EVERY leg would rather have the subtree — one leg that
  ;; needs the events would otherwise be handed a copy it must walk
  ;; anyway, and the tee exists to keep the legs honest.
  (every #'sink-prefers-copy-p (tee-sinks sink)))

(defmethod %sink-namespaces ((sink tee-sink) bindings &key skip-prefix)
  (let (last)
    (dolist (s (tee-sinks sink) last)
      (setf last (%sink-namespaces s bindings :skip-prefix skip-prefix)))))

;;; The tee checkpoints only if EVERY leg can — one leg that cannot
;;; roll back would leave the legs disagreeing after a rollback, which
;;; is the one thing the tee exists to prevent. A leg that did open a
;;; hold before another refused has its hold released again, so a NIL
;;; leaves the legs exactly as they were. The token is the legs' tokens,
;;; in leg order (2026-10-19, loom L2).

(defmethod sink-checkpoint ((sink tee-sink))
  (let ((tokens '()))
    (dolist (s (tee-sinks sink) (nreverse tokens))
      (let ((token (sink-checkpoint s)))
        (unless token
          (loop for leg in (tee-sinks sink)
                for opened in (reverse tokens)
                do (sink-release leg opened))
          (return nil))
        (push token tokens)))))

(defmethod sink-rollback ((sink tee-sink) token)
  (loop for s in (tee-sinks sink) for leg-token in token
        do (sink-rollback s leg-token)))

(defmethod sink-release ((sink tee-sink) token)
  (loop for s in (tee-sinks sink) for leg-token in token
        do (sink-release s leg-token)))

(defmethod sink-reversible-p ((sink tee-sink))
  (every #'sink-reversible-p (tee-sinks sink)))

(defmethod sink-output-position ((sink tee-sink))
  ;; the legs' positions summed — each is monotonic while output is
  ;; accepted, so the sum moves iff one does; NIL if any leg cannot tell
  (let ((positions (mapcar #'sink-output-position (tee-sinks sink))))
    (and (every #'identity positions) (reduce #'+ positions))))
