;;;; sink.lisp — the event-sink protocol: what a tree BUILDER receives.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Why this file exists
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; A transform, a query constructor, an XInclude resolver, a SAX
;;;; adapter — every producer of a BUILT tree emits the same nine
;;;; events: start element, end element, text, attribute, namespace,
;;;; comment, processing instruction, copy-of-subtree, and item. What
;;;; CONSUMES those events is a choice: a piece document, a byte stream,
;;;; a text collector, an item collector, an STP tree, a channel to a
;;;; worker. Until 2026-08-18 the choice was made nine times over, by
;;;; nine `cond`s in src/xslt/builder.lisp dispatching on four struct
;;;; predicates — so adding a sink meant editing nine functions, and no
;;;; producer other than XSLT could target the sinks at all. XQuery's
;;;; node constructors built their trees separately, which is why the
;;;; same port had to be written twice.
;;;;
;;;; David, 2026-08-18: "we should have decoupled the result-builder
;;;; (event sink) from the parser — the architecture should make the
;;;; concept a relatively cheap experiment." And: "optimise for re-use
;;;; (and for swappable experiments like this)."
;;;;
;;;; So: nine generic functions, specialised on the sink. A sink is a
;;;; class with nine methods. It lives HERE, in src/dom beside the piece
;;;; builder, so that anything which builds a tree can target it — not
;;;; in src/xslt, which is one producer among several.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; What is deliberately NOT here
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; POLICY. "You cannot create an element inside xsl:attribute
;;;; (XTDE0420)" is an XSLT rule about an XSLT instruction, and it stays
;;;; in src/xslt where the instruction is. The protocol below is what a
;;;; sink DOES with an event it has been handed; whether the event was
;;;; legal to send is the producer's business. Keeping that split is
;;;; what lets a sink be reused by a producer with different rules.
;;;;
;;;; A sink that cannot accept an event kind — a text collector handed
;;;; an element — signals SINK-REFUSED, a plain condition carrying the
;;;; sink and the event, and the producer translates it into its own
;;;; vocabulary (XTDE0420, XPTY0004, whatever applies). The refusal is
;;;; the sink's; the error code is the producer's.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; The sinks defined here, and where the others live
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;;   piece-builder      this file (methods) + piece.lisp (the struct)
;;;;                      — the default tree sink; records into arrays.
;;;;   text-sink          this file — collects a string. XSLT 3.0 §5.7.2's
;;;;                      "content is text only" sink.
;;;;   item-sink          this file — collects a sequence of items.
;;;;                      XSLT 3.0's map/sequence content model.
;;;;
;;;;   stp result-builder src/xslt/stp-sink.lisp, in the optional
;;;;                      xslt-stp system (since 2026-08-18): loadable and
;;;;                      not automatically included; `:result-sink :tree'.
;;;;   byte-stream sink   backlog_stream_sink — nine methods that write
;;;;                      octets; unreachable while builder and tree
;;;;                      were one thing, reachable now.
;;;;   fragment/worker    the experiment that prompted this. A sink that
;;;;                      owns a piece document and hands its fill to a
;;;;                      worker; the parent blits at the join.

(in-package #:cl-xml-vocabularies/dom)

;;; ───────────────────────────────────────────────────────────────────
;;; Bound once, per environment — the second cut (2026-08-19)
;;; ───────────────────────────────────────────────────────────────────
;;;
;;; The first cut (2026-08-18) replaced a per-event `cond` with a
;;; per-event generic-function dispatch. Cheaper, but still a decision
;;; made 193,635 times on the identity transform when the answer was
;;; fixed before the first one. David: "is it used repeatedly for this
;;; purpose or just once at the point of implementation decision, at
;;; which point the implementation function could be bound for the
;;; execution environment?" — and then: "dynamic binding … per thread
;;; so the function instances should not be operating concurrently."
;;;
;;; So there are two layers with two spellings, on purpose:
;;;
;;;   *SINK*             one special. THE decision point: bind it and
;;;                      everything below emits into it. Nesting — a
;;;                      temporary tree, a text-only body, a secondary
;;;                      result document — is one rebind of one variable.
;;;
;;;   sink-start-element … sink-item
;;;                      the nine EMITTERS. Plain functions, no sink
;;;                      argument: they read *SINK* and call through.
;;;                      This is what a producer calls, 193,635 times.
;;;
;;;   %sink-start-element … %sink-item
;;;                      the nine GENERICS, specialised on the sink
;;;                      class. This is what a new sink DEFINES — nine
;;;                      methods, and nothing else in the world changes.
;;;
;;; ▶ Per-thread is the correctness argument, not a hazard. SBCL
;;; specials bound with LET are thread-local, so a worker gets its own
;;; *SINK* the moment it starts and nothing else in the transform can
;;; reach it. Two sink instances cannot operate concurrently, because
;;; each is reachable only from the thread whose environment binds it;
;;; the join back to the parent is an explicit copy when the worker
;;; returns. The transform already works this way — some thirty
;;; specials in src/xslt are bound per transform — so the sink is
;;; joining the mechanism, not inventing one.
;;;
;;; The generic-per-event cost that remains is one special read and one
;;; direct call per event, then ONE dispatch on the class of a value
;;; that does not change. PCL caches that; it is the same cost as a
;;; call through a struct slot, and it keeps "a sink is a class" — which
;;; is the reuse — without paying for it per event.

(defvar *sink* nil
  "The environment's event sink — the piece builder, text sink, item
   sink, or whatever a caller has bound. NIL outside any producer, so
   an emitter called with nothing bound fails on the first event rather
   than silently building into a stale sink from another environment.

   Bind with LET at the decision point. Never SETF: a SETF would leak
   the choice across the dynamic extent that made it, which is exactly
   what binding exists to prevent.")

;;; ===================================================================
;;; The refusal condition
;;; ===================================================================

(define-condition sink-refused (error)
  ((sink :initarg :sink :reader sink-refused-sink)
   (event :initarg :event :reader sink-refused-event
          :documentation "A keyword naming the event kind: :element,
           :attribute, :namespace, :comment, :processing-instruction,
           :text, :copy, :item."))
  (:report (lambda (c s)
             (format s "sink ~a does not accept ~a events"
                     (type-of (sink-refused-sink c))
                     (sink-refused-event c))))
  (:documentation
   "Signalled by a sink method that has been handed an event kind the
    sink cannot hold. Deliberately not an XSLT or XQuery error: the
    producer catches this and raises the code its own spec assigns."))

(defun refuse (sink event)
  (error 'sink-refused :sink sink :event event))

;;; ===================================================================
;;; The nine events
;;; ===================================================================
;;;
;;; Names are `sink-*` rather than `append-*` so the two layers read
;;; differently at a call site: `append-element` (in xslt) applies
;;; policy and then calls `sink-start-element`; nothing outside a
;;; sink's own methods should need to tell them apart, but a reader
;;; should.

(defgeneric %sink-start-element (sink namespace-uri local-name prefix)
  (:documentation "Open an element and make it the current parent."))

(defgeneric %sink-end-element (sink)
  (:documentation "Close the current element; its parent becomes current."))

(defgeneric %sink-text (sink string)
  (:documentation "Append text at the current insertion point. A sink
   that builds a tree MERGES adjacent runs (XSLT 3.0 §5.7.1) — that is the
   sink's job, not the producer's."))

(defgeneric %sink-raw-text (sink string)
  (:documentation "Append text with the DISABLE-ESCAPING property (XSLT 3.0
   §26.2, disable-output-escaping=\"yes\"): a sink that serializes writes
   it unescaped, a sink that builds a final result tree records the
   property. Any other sink appends it as ordinary text — the request is
   IGNORED there, as the section says it is for anything that is not a
   final result being serialized.")
  (:method (sink string) (%sink-text sink string)))

(defgeneric %sink-attribute (sink namespace-uri local-name prefix value)
  (:documentation "Add an attribute to the current element, REPLACING
   one of the same (namespace, local) in place."))

(defgeneric %sink-namespace (sink prefix uri)
  (:documentation "Declare PREFIX→URI on the current element. Returns T,
   or NIL when the declaration conflicts with one already there — the
   producer decides what a conflict means (XTDE0430 in XSLT)."))

(defgeneric %sink-namespaces (sink bindings &key skip-prefix)
  (:documentation "Declare a whole BINDINGS list at once, omitting
   SKIP-PREFIX. Exists because a copied element's in-scope scope is one
   shared object and recording it as one is what stops thirty bindings
   being re-checked per element (measured 55% of an identity transform
   before this existed). Default method loops over SINK-NAMESPACE."))

(defgeneric %sink-comment (sink string))

(defgeneric %sink-processing-instruction (sink target data))

(defgeneric %sink-copy (sink node &key copy-namespaces)
  (:documentation "Deep-copy NODE's subtree at the current insertion
   point. A tree sink over a parsed source may BLIT; the protocol does
   not care how."))

(defgeneric sink-checkpoint (sink)
  (:documentation "Mark SINK's current state for later SINK-ROLLBACK —
   xsl:try's rollback-output mechanism (XSLT 3.0 §8.3; try-catch-rollback-
   2026-08). Returns an opaque token, or NIL meaning \"this sink
   cannot checkpoint\" (the default method) — EXEC-TRY treats NIL as
   \"rollback unavailable here\" and runs the catch without one,
   exactly today's behaviour, rather than erroring: a caller-supplied
   sink is unknown territory the protocol cannot presume to
   checkpoint. Cheap by construction for every sink that DOES support
   it — see each :METHOD's own note on why.

   A checkpoint OPENS something that SINK-ROLLBACK or SINK-RELEASE
   closes, and every token is closed by exactly one of the two: the
   octet sink's checkpoint is a HOLD (loom L2, 2026-10-19) — the bytes
   after it are held back from the stream until the token is released.
   So this is an ACTION, never a question to ask a sink in passing.")
  (:method (sink) (declare (ignore sink)) nil))

(defgeneric sink-release (sink token)
  (:documentation "Commit everything SINK accepted since the SINK-CHECKPOINT
   that produced TOKEN: the token is spent, and nothing it covered can be
   rolled back through it any more. Loom L2's third generic (scoped
   2026-08-21, built 2026-10-19): `hold back the log suffix … flush on
   success, discard on rollback. Buffer the log, never the tree.'

   For a sink that only records — a piece builder, a text or item sink —
   there is nothing to commit, so the default does nothing. The octet
   sink, writing to a stream, flushes its held bytes when the last open
   hold is released (OCTET-SINK). The caller is whoever opened the hold:
   EXEC-TRY when its body completes, and — the generalisation step S of
   docs/backlog/streamed-validation.xhtml exists for — a validator when
   the obligation that covered the held output is discharged.

   Only ever called with a non-NIL TOKEN this sink itself produced.")
  (:method (sink token) (declare (ignore sink token)) nil))

(defgeneric sink-reversible-p (sink)
  (:documentation "T when nothing SINK accepts leaves the process before its
   caller hands the result on — so a failure found later (a validation
   violation: XSLT 3.0 §2.12 makes it `a dynamic error of the instruction
   that processes the entire input stream') is answered by discarding the
   result whole. NIL when what it accepts may already be gone: an octet
   sink writing to a stream. The default is NIL, the safe answer for a
   sink the protocol knows nothing about.

   Decided in streamed-validation step S (2026-10-19; the note's Layer S
   asked whether SINK-CHECKPOINT's NIL is enough): it is not, for two
   reasons. Asking SINK-CHECKPOINT is an ACTION — the octet sink's opens
   a hold — so it cannot be asked in passing. And the two questions part
   in both directions: a streaming octet sink CAN checkpoint (by holding)
   yet is irreversible unheld; an STP result builder CANNOT checkpoint,
   yet everything it accepts stays in the process. A caller meeting
   VALIDATION-HOLD-POLICY's :HOLD reads this (a reversible sink that cannot
   checkpoint is met by discarding its result whole).")
  (:method (sink) (declare (ignore sink)) nil))

(defmethod sink-reversible-p ((sink piece-builder)) t)

(defgeneric sink-output-position (sink)
  (:documentation "A cheap, comparable marker of how much output SINK
   has accepted — compared with EQL by the ONE caller that wants it
   (EXEC-TRY, asking \"has anything been written since the try
   started?\" for XSLT 3.0 §13.2's XTDE3530). NIL means \"cannot
   tell\", the default, and the caller reads that as \"assume not\" —
   never raising on a sink whose progress it cannot measure is the
   friendlier half of an implementation-dependent choice.

   Deliberately NOT SINK-CHECKPOINT: this is asked on the path where
   rollback was DECLINED (rollback-output=\"no\"), so paying
   checkpoint's O(depth) snapshot would reintroduce exactly the cost
   the stylesheet opted out of. A fixnum read is the whole budget.")
  (:method (sink) (declare (ignore sink)) nil))

(defgeneric sink-rollback (sink token)
  (:documentation "Undo every event SINK accepted since the matching
   SINK-CHECKPOINT that produced TOKEN, returning SINK to that exact
   state. Only ever called with a non-NIL TOKEN this sink itself
   produced — EXEC-TRY checks SINK-CHECKPOINT's return before ever
   calling this."))

(defgeneric sink-prefers-copy-p (sink)
  (:documentation "T when handing this sink a whole subtree through
   SINK-COPY beats emitting that subtree as events — a piece builder
   blits a record range, an octet sink blits source octets. A producer
   that has a verbatim-copy fast path asks THIS, not the sink's type:
   the tee is neither of those classes and was silently declining the
   fast path for both of its members until the question became a
   generic (2026-08-19).")
  (:method (sink) (declare (ignore sink)) nil))

(defgeneric %sink-item (sink item)
  (:documentation "Add ITEM — a map, an atomic, a node — as a sequence
   member. Only an item-collecting sink accepts this; the default
   method refuses."))

(defgeneric %sink-content-started-p (sink)
  (:documentation "True when the element open in SINK has already received a
   CHILD — a node that is neither an attribute nor a namespace node — so
   an attribute or namespace node now would follow content. A FACT the
   sink has, not a policy: XSLT turns it into XTDE0410 (XSLT 3.0 §5.7.1);
   XQuery's element constructors have their own code for the same fact. NIL when no element is open, and for a sink
   with no elements (the default).")
  (:method (sink) (declare (ignore sink)) nil))

(defgeneric %sink-open-element-namespace (sink)
  (:documentation "(values URI OPEN-P): the namespace URI of the element open in
   SINK (\"\" for no namespace) and T, or NIL NIL when no element is open or
   the sink has no elements (the default). A FACT the sink has, as
   %SINK-CONTENT-STARTED-P is: XSLT turns it into XTDE0440 (XSLT 3.0
   §5.7.1), a default namespace node on an element in no namespace.")
  (:method (sink) (declare (ignore sink)) (values nil nil)))

(defgeneric %sink-open-element (sink)
  (:documentation "The IDENTITY of the element open in SINK — an object
   compared with EQL, stable while that element stays open — or NIL when
   no element is open (the document level, or a sequence's top level) or
   the sink has no elements (the default). A FACT the sink has: XSLT reads
   it to tell a document node's own content from an element's (XTDE0420,
   XSLT 3.0 §5.7.1), recording it where a document node's content begins
   and comparing where an attribute or namespace node would be added.")
  (:method (sink) (declare (ignore sink)) nil))

;;; ===================================================================
;;; Defaults — a sink accepts what it defines and refuses the rest
;;; ===================================================================

(defmethod %sink-start-element (sink ns local prefix)
  (declare (ignore ns local prefix)) (refuse sink :element))
(defmethod %sink-end-element (sink) (refuse sink :element))
(defmethod %sink-text (sink string) (declare (ignore string)) (refuse sink :text))
(defmethod %sink-attribute (sink ns local prefix value)
  (declare (ignore ns local prefix value)) (refuse sink :attribute))
(defmethod %sink-namespace (sink prefix uri)
  (declare (ignore prefix uri)) (refuse sink :namespace))
(defmethod %sink-namespaces (sink bindings &key skip-prefix)
  ;; The one default with a body: any sink that can take ONE
  ;; namespace can take a list of them.
  (let ((own (or skip-prefix "")))
    (dolist (b bindings t)
      (unless (equal (car b) own)
        (%sink-namespace sink (car b) (cdr b))))))
(defmethod %sink-comment (sink string) (declare (ignore string)) (refuse sink :comment))
(defmethod %sink-processing-instruction (sink target data)
  (declare (ignore target data)) (refuse sink :processing-instruction))
(defmethod %sink-copy (sink node &key copy-namespaces)
  (declare (ignore node copy-namespaces)) (refuse sink :copy))
(defmethod %sink-item (sink item) (declare (ignore item)) (refuse sink :item))

;;; ===================================================================
;;; The nine emitters — what a producer calls
;;; ===================================================================
;;;
;;; No sink argument. Each reads *SINK* and calls the generic once.
;;; Inlined so the special read is the only cost a call site sees.

(declaim (inline sink-start-element sink-end-element sink-text
                 sink-attribute sink-namespace sink-namespaces
                 sink-comment sink-processing-instruction
                 sink-copy sink-item))

(defun sink-start-element (namespace-uri local-name prefix)
  (%sink-start-element *sink* namespace-uri local-name prefix))
(defun sink-end-element ()
  (%sink-end-element *sink*))
(defun sink-text (string)
  (%sink-text *sink* string))

(defun sink-raw-text (string)
  (%sink-raw-text *sink* string))

(defun sink-attribute (namespace-uri local-name prefix value)
  (%sink-attribute *sink* namespace-uri local-name prefix value))
(defun sink-namespace (prefix uri)
  (%sink-namespace *sink* prefix uri))
(defun sink-namespaces (bindings &key skip-prefix)
  (%sink-namespaces *sink* bindings :skip-prefix skip-prefix))
(defun sink-comment (string)
  (%sink-comment *sink* string))
(defun sink-processing-instruction (target data)
  (%sink-processing-instruction *sink* target data))
(defun sink-copy (node &key (copy-namespaces t))
  (%sink-copy *sink* node :copy-namespaces copy-namespaces))

(defgeneric %sink-carry-unparsed-entities (sink node)
  (:documentation "Give the document SINK is building the unparsed
   entities of NODE's document — what copying a document node does (see
   *DOCUMENT-UNPARSED-ENTITIES*). A sink that builds no document ignores
   it.")
  (:method (sink node)
    (declare (ignore sink node))
    nil))

(defun sink-carry-unparsed-entities (node)
  (%sink-carry-unparsed-entities *sink* node))

(defgeneric %sink-annotation (sink annotation attribute)
  (:documentation "The type annotation ANNOTATION, a (URI . LOCAL) pair as
   TYPE-ANNOTATION answers it, of the element open in SINK — or, when
   ATTRIBUTE (a (URI . LOCAL) name) is given, of that element's attribute.
   The sink protocol's annotation channel (docs/backlog/streamed-
   validation.xhtml, Layer S; W3a, 2026-10-21): a producer copying a node
   whose annotation is not in the events — a validated stream's provisional
   one — says it after the start tag and the attributes. A FACT about the
   node, not a request to validate. A sink with no type column keeps none,
   as a serializer keeps none: the default ignores it.")
  (:method (sink annotation attribute)
    (declare (ignore sink annotation attribute))
    nil))

(defun sink-annotation (annotation &optional attribute)
  "Say ANNOTATION of the element open in *SINK*, or of its ATTRIBUTE
   (%SINK-ANNOTATION)."
  (%sink-annotation *sink* annotation attribute))

(defun sink-item (item)
  (%sink-item *sink* item))

(defun sink-content-started-p ()
  "Has the element open in *SINK* already received a child?"
  (%sink-content-started-p *sink*))

(defun sink-open-element-namespace ()
  "(values URI OPEN-P) for the element open in *SINK*."
  (%sink-open-element-namespace *sink*))

(defun sink-open-element ()
  "The identity of the element open in *SINK*, or NIL — see
   %SINK-OPEN-ELEMENT."
  (%sink-open-element *sink*))

;;; ===================================================================
;;; piece-builder as a sink
;;; ===================================================================
;;;
;;; The struct and the pb-* functions are in piece.lisp and are the
;;; substrate; these methods are the protocol over them. Kept as thin
;;; forwarders on purpose — the pb-* names remain the thing a reader of
;;; piece.lisp sees, and a producer that KNOWS it has a piece builder
;;; may still call them directly.

(defmethod %sink-start-element ((sink piece-builder) ns local prefix)
  (pb-start-element sink prefix local ns))
(defmethod %sink-end-element ((sink piece-builder))
  (pb-end-element sink))
(defmethod %sink-text ((sink piece-builder) string)
  (pb-append-text sink string))

(defmethod %sink-raw-text ((sink piece-builder) string)
  (pb-append-raw-text sink string))

(defmethod %sink-attribute ((sink piece-builder) ns local prefix value)
  (pb-add-attribute sink prefix local ns value))

(defmethod %sink-content-started-p ((sink piece-builder))
  ;; The stack's bottom entry is the document; above it, each entry is an
  ;; open element as (RECORD . LAST-CHILD), LAST-CHILD -1 until a child
  ;; arrives (PB-APPEND-CHILD). Attributes are not children here.
  (let ((stack (pb-stack sink)))
    (and (rest stack) (/= (cdr (first stack)) -1))))

(defmethod %sink-open-element-namespace ((sink piece-builder))
  ;; The open element's record carries its interned (PREFIX LOCAL URI).
  (let ((stack (pb-stack sink)))
    (if (rest stack)
        (let ((doc (pb-document sink)))
          (values (or (third (aref (pd-qnames doc) (aref (pd-name-ids doc) (car (first stack))))) "")
                  t))
        (values nil nil))))

(defmethod %sink-open-element ((sink piece-builder))
  ;; the open element's RECORD index; the bottom entry is the document
  (let ((stack (pb-stack sink)))
    (and (rest stack) (car (first stack)))))

(defmethod %sink-namespace ((sink piece-builder) prefix uri)
  (pb-declare-namespace sink (or prefix "") (or uri "") :errorp nil))
(defmethod %sink-namespaces ((sink piece-builder) bindings &key skip-prefix)
  (pb-declare-namespaces sink bindings :skip-prefix skip-prefix))
(defmethod %sink-comment ((sink piece-builder) string)
  (pb-append-comment sink string))
(defmethod %sink-processing-instruction ((sink piece-builder) target data)
  (pb-append-processing-instruction sink target data))
(defmethod %sink-copy ((sink piece-builder) node &key (copy-namespaces t))
  ;; A copied DOCUMENT node brings its unparsed entities to the document
  ;; being built (XSLT30TS unparsed-entity-05/07/08; SaxonJ-HE 13.0).
  (when (eq (node-type node) :document)
    (carry-unparsed-entities node (piece-builder-root sink)))
  (pb-append-copy sink node :copy-namespaces copy-namespaces))

(defmethod %sink-carry-unparsed-entities ((sink piece-builder) node)
  (carry-unparsed-entities node (piece-builder-root sink)))

(defmethod %sink-annotation ((sink piece-builder) annotation attribute)
  ;; into the type column; dropped under a strip, as %PB-CARRY-ANNOTATION
  ;; drops a copied node's (XSLT 3.0 §25.4.1.1: under strip `Any previous
  ;; type annotation present on a contained element or attribute node … is
  ;; also replaced')
  (unless (or *copy-strips-annotations* *construction-strips-annotations*)
    (if attribute
        (annotate-current-attribute sink (car attribute) (cdr attribute)
                                    (car annotation) (cdr annotation))
        (annotate-current-element sink (car annotation) (cdr annotation)))))

(defmethod sink-prefers-copy-p ((sink piece-builder)) t)
;; sink-item: refused by default. A piece builder holds nodes, not maps.
(defmethod sink-checkpoint ((sink piece-builder))
  (pb-checkpoint sink))
(defmethod sink-rollback ((sink piece-builder) token)
  (pb-rollback sink token))
;; Record count + fresh-buffer fill, SUMMED — both monotonic during
;; construction, so the sum moves iff either does. The record count
;; alone (the loom cursor) has two FALSE NEGATIVES the post-commit
;; review probed into existence: text MERGED into an existing run and
;; an attribute REPLACED in place both append fresh bytes via
;; PD-APPEND-FRESH without adding a record — "PRELEAK+CAUGHT", the
;; leaked merge escaping XTDE3530, was the measured symptom. Known
;; residual, noted not chased: PB-DECLARE-NAMESPACE writes only a
;; hash entry (no record, no bytes), so a namespace declaration ALONE
;; between try entry and the error still evades this oracle.
(defmethod sink-output-position ((sink piece-builder))
  (let ((doc (pb-document sink)))
    (+ (pd-record-count doc)
       (fill-pointer (aref (pd-buffers doc) 0)))))

;;; ===================================================================
;;; text-sink — content that is text only
;;; ===================================================================

(defclass text-sink ()
  ((stream :initform (make-string-output-stream) :reader text-sink-stream))
  (:documentation "Collects text and nothing else. The sink for content
   models that are `text only` — XSLT's xsl:attribute / xsl:comment /
   xsl:processing-instruction bodies (XSLT 3.0 §5.7.2), XQuery's attribute and
   comment constructors. Any structural event is refused; the producer
   turns the refusal into its own error code."))

(defun make-text-sink () (make-instance 'text-sink))

(defun text-sink-value (sink)
  (get-output-stream-string (text-sink-stream sink)))

(defmethod sink-reversible-p ((sink text-sink)) t)

(defmethod %sink-text ((sink text-sink) string)
  (write-string string (text-sink-stream sink)))

(defmethod %sink-copy ((sink text-sink) node &key copy-namespaces)
  ;; A node copied into text-only content contributes its string value.
  (declare (ignore copy-namespaces))
  (write-string (string-value node) (text-sink-stream sink)))

;; SINK-CHECKPOINT/-ROLLBACK: STRING-OUTPUT-STREAM has no non-
;; destructive peek, so the token IS a drain — GET-OUTPUT-STREAM-
;; STRING both reads and empties the stream — immediately re-written
;; so the sink's visible content is unchanged by taking the
;; checkpoint. O(content-so-far) rather than the scope's guessed
;; O(1) "fill pointer" (TEXT-SINK turned out to be a CLOS stream
;; wrapper, not a fill-pointered vector); text-only content (xsl:
;; attribute / comment / processing-instruction bodies) is normally
;; short, so this is not the cost centre a nested try inside one
;; would create.
(defmethod sink-checkpoint ((sink text-sink))
  (let ((s (get-output-stream-string (text-sink-stream sink))))
    (write-string s (text-sink-stream sink))
    s))
(defmethod sink-rollback ((sink text-sink) token)
  (get-output-stream-string (text-sink-stream sink))
  (write-string token (text-sink-stream sink)))

;;; ===================================================================
;;; item-sink — content that is a sequence
;;; ===================================================================

(defclass item-sink ()
  ((items :initform '() :accessor item-sink-items))
  (:documentation "Collects ITEMS — maps, atomics, nodes — instead of
   building a tree. XSLT 3.0's map content model (§21.1) and any
   producer whose result is a sequence rather than a document. Text
   arrives as a string item; a node arrives as itself; a structural
   event (start-element, attribute…) is refused, because a node cannot
   be BUILT inside content that is a sequence of maps (XTDE0450 in
   XSLT's words). Items are kept in reverse and read through
   ITEM-SINK-VALUE."))

(defun make-item-sink () (make-instance 'item-sink))

(defun item-sink-value (sink) (reverse (item-sink-items sink)))

;; inherited by SEQUENCE-SINK, whose inner builder is in the process too
(defmethod sink-reversible-p ((sink item-sink)) t)

(defmethod %sink-item ((sink item-sink) item)
  (push item (item-sink-items sink)))
(defmethod %sink-text ((sink item-sink) string)
  (push string (item-sink-items sink)))

(defmethod %sink-copy ((sink item-sink) node &key copy-namespaces)
  (declare (ignore copy-namespaces))
  (push node (item-sink-items sink)))

;; SINK-CHECKPOINT/-ROLLBACK: ITEMS is a PUSHED list — the checkpoint
;; token is simply the CONS the slot points to right now. PUSH never
;; mutates an existing cons, only prepends a fresh one, so every item
;; appended after the checkpoint is unreachable garbage the moment
;; ROLLBACK restores the slot to the saved cons — genuinely O(1) at
;; both ends, cheaper than the scope's guessed O(1)-via-length (a
;; length would still need PUSH's count tracked; the persistent-list
;; structure needs nothing tracked at all).
(defmethod sink-checkpoint ((sink item-sink))
  (item-sink-items sink))
(defmethod sink-rollback ((sink item-sink) token)
  (setf (item-sink-items sink) token))

;;; ===================================================================
;;; sequence-sink — content that is a sequence AND may construct nodes
;;; ===================================================================

(defclass sequence-sink (item-sink)
  ((inner :initform nil :accessor sequence-sink-inner)
   (depth :initform 0   :accessor sequence-sink-depth))
  (:documentation "An ITEM-SINK that can also BUILD nodes.

   The distinction it exists for is XSLT 3.0 §11.4's @if-and-when: `If and when the
   sequence that results from evaluating a sequence constructor is used
   to form the content of a node ... adjacent text nodes in the
   sequence are merged. Within the sequence itself, however, they exist
   as distinct nodes.' A sequence constructor evaluated under an `as='
   is NOT forming the content of a node, so its atomics must stay
   distinct items and its nodes must arrive as themselves — but the
   instructions running inside it may still CONSTRUCT nodes, which a
   plain ITEM-SINK refuses (XTDE0450, correct for xsl:map and wrong
   here).

   So: a SUBCLASS of ITEM-SINK, inheriting the three things that are
   already right — an atomic pushed as an item, a copied node pushed BY
   REFERENCE, and O(1) checkpoint/rollback over the pushed list, which
   is what lets xsl:try roll back inside one of these. What it
   overrides is exactly the two the item sink gets wrong for this job:

   - TEXT. ITEM-SINK pushes the STRING, i.e. an atomic. Here a text
     event is a text NODE — xsl:value-of constructs one (XSLT 3.0 §11.4 @value-of-constructs-one), and
     a stylesheet asking `count($r)' after one must get 1 node, not 1
     string. Each event becomes its OWN text node: XSLT 3.0 §11.4's @distinct-text-nodes `distinct
     nodes' is the whole point, and the tree builder's adjacent-run
     coalescing is what must NOT happen.
   - STRUCTURE. A start-element opens a nested PIECE builder and every
     event until the matching end-element is delegated to it; when the
     depth returns to zero the completed node is pushed as ONE item.
     The other self-contained structural events (comment, PI,
     attribute, namespace) are materialised the same way through a
     one-shot builder, so there is a single rule — a structural event
     at depth zero is materialised, a structural event inside an open
     element is delegated — rather than a list of cases.

   DEPTH, not a stack of builders: the inner builder keeps its own
   insertion point, so nesting is ITS problem. This class only needs to
   know when the outermost element closes, which is a counter."))

(defun make-sequence-sink () (make-instance 'sequence-sink))

(defgeneric sink-top-level-p (sink)
  (:documentation "Is SINK's insertion point at the TOP level — no
   element open, the next append a child of the document node itself?
   The piece builder answers from its stack; every other sink NIL. What
   sequence normalization's item-separator needs (XSLT 3.0 §26.1 /
   Serialization 3.1 §2): only ITEMS of the raw result are separated,
   and an item is what arrives at the top level (2026-09-06).")
  (:method ((sink t)) nil)
  (:method ((sink piece-builder)) (null (rest (pb-stack sink)))))

(defgeneric sink-collecting-items-p (sink)
  (:documentation "Is SINK, RIGHT NOW, collecting a sequence of items
   rather than building the content of a node?

   The question every `is this an item sink?' test in the XSLT layer
   actually meant. For a plain ITEM-SINK the answer is always yes and
   the two questions coincide, which is why one predicate served until
   a second item sink existed. A SEQUENCE-SINK answers yes only while
   no element is open: inside `<a><xsl:copy-of .../></a>' the copy is
   that element's CONTENT, so the tree rules apply to it — adjacent
   text merges, a map is XTDE0450, a node is copied in — and the item
   rules do not.

   Measured: without this, an xsl:copy-of nested one element deep sent
   an ITEM event to the inner piece builder, which refuses one (`sink
   PIECE-BUILDER does not accept ITEM'). The dispatch was asking about
   the sink's TYPE where it needed to ask about its STATE.")
  (:method (sink) (declare (ignore sink)) nil))

(defmethod sink-collecting-items-p ((sink item-sink)) t)
(defmethod sink-collecting-items-p ((sink sequence-sink))
  (null (sequence-sink-inner sink)))

(defun %seq-open-p (sink) (sequence-sink-inner sink))

(defun open-piece-builder (sink)
  "The piece builder whose element is OPEN under SINK: SINK itself when
   it is one; a SEQUENCE-SINK's inner builder while an element is being
   built through it; NIL otherwise (an STP or text sink, a sequence sink
   between items). The annotation write ports — ANNOTATE-CURRENT-
   ATTRIBUTE, ANNOTATE-CURRENT-ELEMENT, MARK-CURRENT-ATTRIBUTE-ID-KIND
   — take THIS, not the ambient sink, and a caller that asked
   PIECE-BUILDER-P of the ambient sink was asking about its TYPE where
   it needed its STATE (the same misreading SINK-COLLECTING-ITEMS-P
   records above). Measured 2026-09-06: `<xsl:variable as=\"element()\">
   <e><e1><xsl:attribute name=\"id\" type=\"xs:integer\">' under a
   preserve scope built e through a sequence sink, the ambient sink was
   not a piece builder, and the attribute stayed untyped while the same
   body without `as=' answered attribute(*, xs:integer) (XSLT30TS
   import-schema-197/199)."
  (cond ((piece-builder-p sink) sink)
        ((typep sink 'sequence-sink) (sequence-sink-inner sink))
        (t nil)))

(defmacro %seq-materialise ((sink builder) &body body)
  "Run BODY against a fresh piece BUILDER and push each top-level node
   it produced as its own item. Used for the self-contained structural
   events; the element case cannot use it because its events span many
   calls. The builder's document is marked DETACHED-TOP-P: the items
   are parentless nodes, not children of a temporary document (XSLT
   3.0 §9.4; see PIECE-DOCUMENT)."
  (let ((b (gensym "B")))
    `(let ((,b (make-piece-builder)))
       (let ((,builder ,b)) ,@body)
       (setf (pd-detached-top-p (pb-document ,b)) t)
       ;; An attribute event at the top lands on the ROOT record's
       ;; attribute axis, not among its children — CHILD-NODES alone
       ;; yielded NOTHING for it, so an as="attribute()" variable fed by
       ;; xsl:copy-of or a deep-copy rule was XTTE0570 `got 0' (XSLT30TS
       ;; match-263, 2026-09-06).
       (dolist (n (append (attributes (piece-builder-root ,b))
                          (child-nodes (piece-builder-root ,b))))
         (push n (item-sink-items ,sink))))))

;; TEXT: a node, and its own node. See the class docstring.
(defmethod %sink-text ((sink sequence-sink) string)
  (if (%seq-open-p sink)
      (%sink-text (sequence-sink-inner sink) string)
      ;; PB-APPEND-TEXT-NODE, not the content rule: at depth zero a
      ;; zero-length text event is an ITEM (see its docstring).
      (%seq-materialise (sink b) (pb-append-text-node b string))))

;; RAW TEXT: the same node, carrying the DISABLE-ESCAPING property (XSLT 3.0
;; §26.2), so a text node an `as=' sequence constructor returns keeps it
;; when it is later added to the final result tree (XSLT30TS doe-0180..0186).
(defmethod %sink-raw-text ((sink sequence-sink) string)
  (if (%seq-open-p sink)
      (%sink-raw-text (sequence-sink-inner sink) string)
      (%seq-materialise (sink b) (pb-append-raw-text b string))))

;; ITEM: inherited from ITEM-SINK when nothing is open — an atomic
;; stays an atomic and a node arrives BY REFERENCE, which is what
;; xsl:sequence means — and delegated when an element is being built,
;; where it is content.
(defmethod %sink-item ((sink sequence-sink) item)
  (if (%seq-open-p sink)
      (%sink-item (sequence-sink-inner sink) item)
      (call-next-method)))

;; COPY: NOT inherited, and this is the one place a sequence sink must
;; disagree with its parent. ITEM-SINK pushes the node it is handed,
;; because for xsl:map a copy event cannot arise. Here it can, and the
;; EVENT MEANS COPY — `%SINK-COPY' is what APPEND-COPY-OF sends, and
;; APPEND-COPY-OF is how xsl:copy-of and xsl:copy construct a new node
;; (XSLT 3.0 §11.9.2: `construct a copy'). Inheriting the push made a copy
;; arrive as the SOURCE node: measured against Saxon-EE, an
;; xsl:copy-of nested inside an xsl:call-template returned six nodes
;; that WERE /cases/case where Saxon returns six that are not. So at
;; depth zero the node is materialised through a builder — the same
;; deep copy the tree route would make — and only the delegating arm
;; passes it along untouched, because inside an open element it is
;; that element's content and the inner builder will copy it.
(defmethod %sink-copy ((sink sequence-sink) node &key (copy-namespaces t))
  (cond
    ((%seq-open-p sink)
     (%sink-copy (sequence-sink-inner sink) node
                 :copy-namespaces copy-namespaces))
    ;; A DOCUMENT node copied at depth zero is a document node item —
    ;; the builder's record 0, the copy itself, not its children. The
    ;; children route lost the document (PB-APPEND-COPY's :document arm
    ;; copies children into whatever is open), which record 0's document
    ;; parent masked until DETACHED-TOP-P made those children parentless
    ;; and `$copy/root()` stopped being a document (XSLT30TS
    ;; sf-snapshot-0102, the spec's own fn:snapshot written in XSLT).
    ((eq (node-type node) :document)
     (let ((b (make-piece-builder)))
       (%sink-copy b node :copy-namespaces copy-namespaces)
       (push (piece-builder-root b) (item-sink-items sink))))
    (t
     (%seq-materialise (sink b)
       (%sink-copy b node :copy-namespaces copy-namespaces)))))

(defmethod %sink-start-element ((sink sequence-sink) ns local prefix)
  (unless (%seq-open-p sink)
    (setf (sequence-sink-inner sink) (make-piece-builder)
          (sequence-sink-depth sink) 0))
  (%sink-start-element (sequence-sink-inner sink) ns local prefix)
  (incf (sequence-sink-depth sink)))

(defmethod %sink-end-element ((sink sequence-sink))
  (let ((inner (sequence-sink-inner sink)))
    (unless inner (refuse sink :element))
    (%sink-end-element inner)
    (when (zerop (decf (sequence-sink-depth sink)))
      ;; The outermost element closed: harvest it as ONE item and go
      ;; back to collecting — a PARENTLESS item (XSLT 3.0 §9.4), see
      ;; %SEQ-MATERIALISE.
      (setf (pd-detached-top-p (pb-document inner)) t)
      (dolist (n (child-nodes (piece-builder-root inner)))
        (push n (item-sink-items sink)))
      (setf (sequence-sink-inner sink) nil))))

(defmethod %sink-attribute ((sink sequence-sink) ns local prefix value)
  (if (%seq-open-p sink)
      (%sink-attribute (sequence-sink-inner sink) ns local prefix value)
      (%seq-materialise (sink b) (%sink-attribute b ns local prefix value))))

(defmethod %sink-content-started-p ((sink sequence-sink))
  ;; Only while an element is being built; at the top level an attribute
  ;; is an item of the sequence, not content.
  (and (%seq-open-p sink)
       (%sink-content-started-p (sequence-sink-inner sink))))

(defmethod %sink-open-element-namespace ((sink sequence-sink))
  (if (%seq-open-p sink)
      (%sink-open-element-namespace (sequence-sink-inner sink))
      (values nil nil)))

(defmethod %sink-open-element ((sink sequence-sink))
  (and (%seq-open-p sink)
       (%sink-open-element (sequence-sink-inner sink))))

(defmethod %sink-namespace ((sink sequence-sink) prefix uri)
  ;; At the top level a namespace node is an ITEM of the sequence, parentless
  ;; (spec:xslt-30#creating-namespace-nodes), and the answer is T: nothing on an element
  ;; conflicts. Until internal record of 2026-12-07 it was declared on a
  ;; scratch builder's root — which %SEQ-MATERIALISE reads no namespace from, so no item
  ;; arrived — and the NIL that macro returns read as a conflict to APPEND-NAMESPACE
  ;; (XTDE0430 for fn:transform's raw delivery of a top-level xsl:namespace).
  (if (%seq-open-p sink)
      (%sink-namespace (sequence-sink-inner sink) prefix uri)
      (progn (push (make-namespace-node (or prefix "") (or uri "") nil) (item-sink-items sink))
             t)))

(defmethod %sink-comment ((sink sequence-sink) string)
  (if (%seq-open-p sink)
      (%sink-comment (sequence-sink-inner sink) string)
      (%seq-materialise (sink b) (%sink-comment b string))))

(defmethod %sink-processing-instruction ((sink sequence-sink) target data)
  (if (%seq-open-p sink)
      (%sink-processing-instruction (sequence-sink-inner sink) target data)
      (%seq-materialise (sink b) (%sink-processing-instruction b target data))))

(defvar *safety-reader* nil
  "A function of no arguments answering the evaluator's *SAFETY* in force
   where it is called, filled by the evaluator, which loads after dom; NIL
   in an image that loads only dom or xsd. CURRENT-SAFETY's door. Until
   internal record of 2026-12-04 (decision of 2026-12-04) the variable was looked up by name.")

;; CHECKPOINT/ROLLBACK: inherited from ITEM-SINK, and correct only
;; because a checkpoint is never taken with an element half-built —
;; xsl:try checkpoints around a whole sequence constructor, not inside
;; an element's content. The inner builder is therefore always NIL at
;; checkpoint time, so restoring the items cons restores everything.

;;; ===================================================================
;;; The hold policy — what a validator does with a sink, by failure mode
;;; ===================================================================
;;;
;;; Streamed-validation step S3 (2026-10-19) built it keyed by *SAFETY*;
;;; re-keyed 2026-10-20 (David, issue #30; docs/backlog/streamed-
;;; validation.xhtml, Layer S) to the FAILURE dial. Either way the key is
;;; an ARGUMENT. The note's §3: `The producer thread inherits no dynamic
;;; bindings, so the validator is constructed with it' — the consumer
;;; reads it and hands it over.

(defun current-safety ()
  "THE ONE READER of the engine's *SAFETY* (0-3, default 1:
   CL-XML-VOCABULARIES/EVAL::*SAFETY*, a DEFVAR in src/eval/eval.lisp, after
   CL's (optimize (safety N)); David, 2026-10-19). *SAFETY* means the
   engine checks ITSELF, and only that (David, 2026-10-20, issue #30): the
   level-3 dual runs — xsd's VALIDATE-INSTANCE beside its reference walk, fn's
   BLAKE3 beside its reference hash — and eval's BUILTIN-RESULT-DOOR. It is
   NOT the validation hold floor: VALIDATION-HOLD-POLICY is keyed by the
   failure mode. Every system that reads the level calls this, because dom
   loads before all of them. Read through *SAFETY-READER*, which the
   evaluator fills when it loads: an image that loads only dom or xsd has
   no evaluator, and the level is then the default, 1. Call it on the
   CONSUMER's thread and pass the level on: a producer thread sees the
   global value, not the consumer's binding."
  (if *safety-reader* (funcall *safety-reader*) 1))

(defun validation-hold-policy (sink failure-mode)
  "Whether a validator HOLDS SINK's output until it is pristine, or lets it
   STREAM and reports a violation as a condition — :HOLD or :STREAM — under
   FAILURE-MODE, issue #30's failure dial (refused otherwise):

     :ALL-OR-NOTHING              hold until pristine, whatever the sink;
     :RESTARTS, :COLLECT, :ROUTE  stream, the violation a condition. An
                                  irreversible sink under :RESTARTS still
                                  streams: the restarts are offered BEFORE
                                  the violating node flows (XSLT 3.0 §2.12's
                                  fail-early), so what flowed was valid.

   Decided by David, 2026-10-20 (issue #30, docs/backlog/streamed-
   validation.xhtml Layer S, which has the cells): hold-or-stream is the
   FAILURE dial, not *SAFETY*. The answer does not turn on SINK; SINK
   decides how the caller meets a :HOLD. It is opened with SINK-CHECKPOINT
   and closed by SINK-RELEASE when the covering obligation is discharged, or
   SINK-ROLLBACK when it fails. A sink whose SINK-CHECKPOINT answers NIL
   cannot be held: if it is reversible (SINK-REVERSIBLE-P, the STP builder)
   the hold is met by discarding its result whole; if not, the :HOLD is the
   caller's to refuse, never to stream silently (step W). FAILURE-MODE is an
   argument because a producer thread inherits no binding."
  (declare (ignore sink))
  (check-type failure-mode (member :all-or-nothing :restarts :collect :route))
  (ecase failure-mode
    (:all-or-nothing :hold)
    ((:restarts :collect :route) :stream)))
