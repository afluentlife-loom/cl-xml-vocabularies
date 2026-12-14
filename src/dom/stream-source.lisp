;;;; stream-source.lisp — PULL over the scanner, in a thread; the
;;;; stream-node backend of the navigator protocol.
;;;;
;;;; The scanner (scaffold.lisp) is a PUSH producer: SCAFFOLD-EMIT-EVENTS
;;;; owns the loop and calls the handler. A streamed XSLT executor wants
;;;; the other direction — the template that is running asks for the
;;;; next child when it is ready for it — and the executor's control
;;;; flow is the evaluator's own recursion, which cannot be turned inside
;;;; out without rewriting every instruction as a state machine.
;;;;
;;;; So the scanner runs unchanged in a producer thread, pushing events
;;;; in BATCHES into a bounded mailbox, and the consumer pulls. Memory is
;;;; the queue's capacity plus the open-element frames plus whatever the
;;;; stylesheet legitimately grounds; the 9x index is never built
;;;; (:index-p nil). Measured before a line of this was written
;;;; (narrative/streamed-execution-2026-09): the handoff costs 3 ms over
;;;; the records it carries on a 5 MB / 300k-event document.
;;;;
;;;; A STREAM-NODE is one frame of that stack: kind, interned name,
;;;; attributes (materialised, small), its own namespace declarations,
;;;; the parent chain, an ordinal (document order IS arrival order) and
;;;; a STATE — :open (subtree unread), :consuming, :done. The motionless
;;;; half of the protocol (name, attributes, ancestors, in-scope
;;;; namespaces) answers from the frame. The CONSUMING half (children,
;;;; string value, descendant axes) is NOT a list: it goes through the
;;;; doors below — STREAM-MAP-CHILDREN, STREAM-STRING-VALUE,
;;;; STREAM-MAP-EVENTS, STREAM-SKIP — each of which reads the subtree
;;;; ONCE and marks the node :done. A protocol call that would need the
;;;; subtree a second time signals STREAM-NAVIGATION-ERROR, naming the
;;;; node and the operation. That error is the falsifier of the XSLT 3.0
;;;; §19 analysis (src/xslt/streamability.lisp): if the analysis is right it
;;;; never fires on a stylesheet it certified.

(in-package #:cl-xml-vocabularies/dom)

;;; ------------------------------------------------------------------
;;; Events, as they cross the thread
;;; ------------------------------------------------------------------

(defstruct (stream-event (:conc-name sev-)
                         (:constructor %make-sev (kind &optional symbol prefix local uri
                                                        namespaces attributes text)))
  "One scan event. KIND is :start-document, :start, :end, :text,
   :comment, :pi, :end-document or :error. TEXT holds, for :text, either
   a STRING (content the scanner decoded — entities, CR normalisation,
   CDATA — copied out at the producer, because the decoded side buffer
   grows by VECTOR-PUSH-EXTEND and may move) or a (START . END) cons
   into the IMMUTABLE source buffer; for :comment a string; for :pi the
   data string with LOCAL the target; for :error the condition."
  kind symbol prefix local uri namespaces attributes text)

(defconstant +stream-batch-size+ 512
  "Events per queue item. The handoff cost is per BATCH, not per event,
   which is what makes it 4% rather than 400%.")

(defparameter *stream-queue-capacity* 8
  "Batches the producer may run ahead. Measured indistinguishable at 2
   and 8; bounded so a fast scanner cannot outrun a slow transform into
   the whole document.")

(defparameter *stream-producer-timeout* 120
  "Seconds the consumer waits for the producer's next batch before
   naming the silence as an error. The producer is a thread scanning an
   in-memory buffer; it is never legitimately silent this long.")

(define-condition stream-abandoned (condition) ()
  (:documentation "Signalled INSIDE the producer thread when the consumer
   closed the source; unwinds the scan."))

(define-condition stream-navigation-error (error)
  ((node :initarg :node :reader stream-navigation-error-node)
   (operation :initarg :operation :reader stream-navigation-error-operation))
  (:report
   (lambda (c stream)
     (let ((n (stream-navigation-error-node c)))
       (format stream
               "~A asked of a streamed ~(~A~) node~@[ <~A>~] whose subtree ~
                is ~(~A~): a streamed node's children are read ONCE, through ~
                a door (XSLT 3.0 §19); a second read means the streamability ~
                analysis admitted what it should have refused, or a door is ~
                missing."
               (stream-navigation-error-operation c)
               (stn-kind n) (stn-local n) (stn-state n)))))
  (:documentation
   "A consuming protocol call — CHILD-NODES, STRING-VALUE, a descendant
    axis — on a stream-node outside a door, or after its subtree was
    already read."))

;;; ------------------------------------------------------------------
;;; The source: producer thread, bounded queue, consumer cursor
;;; ------------------------------------------------------------------

(defstruct (stream-source (:conc-name ss-))
  thread mailbox slots
  (batch nil) (index 0)
  ;; Open-element depth AFTER the last event the consumer pulled: the
  ;; document node is depth 0, the document element's start makes it 1,
  ;; its end makes it 0 again. Every door decides "is this MY end event"
  ;; by depth, so a node consumed by one door and skipped by another
  ;; leave the cursor in the same place.
  (depth 0)
  (eof-p nil) (closed-p nil)
  (creation-order (incf *document-creation-counter*))
  (ordinals 0)
  document
  name
  ;; A function of an element stream-node answering T when whitespace-
  ;; only text children are to be stripped (xsl:strip-space, §4.4); NIL
  ;; keeps everything. Set by the XSLT door, consulted per text child.
  strip-decision
  ;; the prepared octets: the whole document, or a bounded source's head
  ;; (the prolog, the XML declaration's standalone among it)
  octets
  ;; Where the document's relative system identifiers resolve (XML 1.0
  ;; §4.2.2) — the producer's scan and any re-parse of OCTETS (XSLT's
  ;; snapshot of a streamed document) alike; NIL when it has none.
  location
  ;; The content marks of the element whose end event was pulled last,
  ;; when a DTD-MARKING-PRODUCER attached any (dtd-stream.lisp); the fold
  ;; tap driver hands them to TAP-MARKS at that element's :end.
  (end-marks nil)
  ;; The DTD's ATTLIST kinds ((element-name attribute-name kind) ...),
  ;; OLDEST first, as the door's prolog read found them before the first
  ;; start tag (%STREAM-PROLOG-UNPARSED-ENTITIES), when any declares an ID,
  ;; IDREF or IDREFS; NIL otherwise. A streamed attribute's is-id is decided
  ;; from them (%STREAM-ATTRIBUTE-ID-KIND; internal record of 2026-12-08).
  (id-declarations nil)
  ;; The TAPS on this cursor (STREAM-ADD-TAP), in registration order. A
  ;; slot, so an event with none costs one slot read: until 2026-10-19
  ;; they lived in a global synchronized weak hash table, looked up on
  ;; every event whether or not anything listened (afl-st ST1, measured
  ;; in instructions; docs/backlog/streamed-validation.xhtml §3,
  ;; "validation off costs the scan nothing").
  (taps '())
  ;; The taps that are also told of each text node the strip decision
  ;; drops (STREAM-ADD-TAP :STRIPPED): a validator judges the document as
  ;; written, before xsl:strip-space (%STN-STRIP-TEXT-P).
  (stripped-taps '())
  ;; NIL, or a function of the tree a whole-document snapshot re-parses
  ;; from OCTETS, answering the tree the snapshot is: a VALIDATED stream's
  ;; snapshot is the tree route's validated copy, not the unvalidated
  ;; re-parse (STREAM-SET-SNAPSHOT-VALIDATOR; W3b, 2026-10-21). The dom
  ;; layer cannot call the host's validation owner, so the slot is the seam.
  (snapshot-validator nil)
  ;; NIL, or a function of an element stream-node answering T when its
  ;; whitespace-only text children are emptied by PSVI construction and so
  ;; are no children (XDM 3.1 §6.7.4): a validating tap's, asked after
  ;; STRIP-DECISION by the same door (%STN-STRIP-TEXT-P;
  ;; STREAM-SET-EMPTY-DECISION; W3c, 2026-10-21).
  (empty-decision nil)
  ;; NIL, or a function of an element stream-node whose end is at hand,
  ;; answering the string of the text node PSVI construction gives it — its
  ;; declaration's default or fixed value, when it has neither element nor
  ;; character children (XDM 3.1 §6.2.4 Construction from a PSVI) — or NIL: a
  ;; validating tap's (STREAM-SET-DEFAULT-TEXT; internal record of 2026-12-04)
  (default-text nil)
  ;; NIL, or a function of an element stream-node answering T when its text
  ;; children are held back and DEFAULT-TEXT gives it its text at its end tag
  ;; instead: one whose [schema normalized value] PSVI construction gives (XDM
  ;; 3.1 §6.2.4 Construction from a PSVI), a validating tap's, asked by the
  ;; strip decision's door (%STN-STRIP-TEXT-P; STREAM-SET-TEXT-HELD; internal record of 2026-12-05)
  (text-held nil)
  ;; NIL, or the OCTET-WINDOW the producer's scan refills from: a bounded
  ;; source, whose OCTETS are only its prepared HEAD (G1, 2026-10-21)
  (window nil)
  ;; what was opened — re-read whole by a snapshot of a bounded source
  ;; (STREAM-SOURCE-DOCUMENT-OCTETS)
  (input nil))

(defclass stream-producer ()
  ((source :initarg :source :reader sp-source)
   (octets :initarg :octets :reader sp-octets)
   ;; Where the document came from, so the producer's SCAFFOLD-PARSE can
   ;; resolve an external parsed entity's system identifier (XML 1.0
   ;; §4.2.2) — without it every such reference read "its text could not
   ;; be read" on this route alone (the X11 queue's X0 census, 57 cases).
   (location :initarg :location :initform nil :reader sp-location)
   ;; the bounded reader the scan refills from, OCTETS its head; NIL for a
   ;; source read whole (G1, 2026-10-21)
   (window :initarg :window :initform nil :reader sp-window)
   (batch :initform (make-array +stream-batch-size+ :fill-pointer 0) :accessor sp-batch)
   ;; LOCAL -> ((URI . SYMBOL) ...): the attribute and PI names already
   ;; made symbols (%SP-NAME-SYMBOL), keyed EQ on the scan's EQ-unique
   ;; local-name strings, as %EVENT-SYMBOL keys the elements' (decision of 2026-11-19)
   (names :initform (make-hash-table :test 'eq) :reader sp-names))
  (:documentation "The scanner's handler in the producer thread."))

(defun %sp-flush (h)
  (let ((src (sp-source h)))
    (when (plusp (fill-pointer (sp-batch h)))
      ;; Wait for a free slot, then re-check: CLOSE-STREAM-DOCUMENT
      ;; signals the semaphore precisely so a blocked producer wakes
      ;; here and sees the flag.
      (host:wait-on-semaphore (ss-slots src))
      (when (ss-closed-p src) (signal 'stream-abandoned))
      (host:send-message (ss-mailbox src) (sp-batch h))
      (setf (sp-batch h) (make-array +stream-batch-size+ :fill-pointer 0)))))

(defun %sp-push (h ev)
  (vector-push ev (sp-batch h))
  (when (= (fill-pointer (sp-batch h)) +stream-batch-size+)
    (%sp-flush h)))

(defmethod xml-start-document ((h stream-producer))
  (%sp-push h (%make-sev :start-document)))

(defmethod xml-end-document ((h stream-producer))
  (%sp-push h (%make-sev :end-document)))

(defun %stream-name-symbol (uri local)
  "The expanded name (URI, LOCAL) as the symbol NAV:NAME answers for it —
   LOCAL interned in SCAFFOLD-NAMESPACE-PACKAGE of URI, the no-namespace
   home for \"\" or NIL: the default NAME method's derivation, done once
   where the stream makes the node rather than on every call (decision
   637, internal record of 2026-11-19)."
  (intern local (scaffold-namespace-package (or uri ""))))

(defun %sp-name-symbol (h uri local)
  "%STREAM-NAME-SYMBOL of (URI, LOCAL), made once per distinct name in
   producer H's document: looked up EQ on LOCAL (the scan's %EVENT-NAME
   gives one string per distinct name) and EQUAL on URI, which is not
   always one object (a URI declared inside an entity is decoded afresh).
   Measured 2026-11-19 (internal record of 2026-11-19 S2): an INTERN per attribute added 10%
   to the drain of a document of 400,000 attributes."
  (let* ((by-uri (gethash local (sp-names h)))
         (hit (assoc uri by-uri :test #'equal)))
    (if hit
        (cdr hit)
        (let ((symbol (%stream-name-symbol uri local)))
          (setf (gethash local (sp-names h)) (acons uri symbol by-uri))
          symbol))))

(defun %sp-attribute-symbols (h attributes)
  "ATTRIBUTES, the start event's fresh (PREFIX LOCAL URI VALUE) lists,
   each extended IN PLACE by its name's symbol, (PREFIX LOCAL URI VALUE
   SYMBOL): made in producer H's thread (%SP-NAME-SYMBOL) as the scan
   makes its elements', so a STREAM-ATTRIBUTE keeps its name as
   STN-SYMBOL keeps its element's. Every reader of the raw list
   destructures it by LOOP, which leaves the fifth element unread."
  (dolist (a attributes attributes)
    (nconc a (list (%sp-name-symbol h (third a) (second a))))))

(defmethod xml-start-element ((h stream-producer) prefix local uri namespaces attributes
                              &optional symbol)
  (%sp-push h (%make-sev :start symbol prefix local uri namespaces
                         (%sp-attribute-symbols h attributes))))

(defmethod xml-end-element ((h stream-producer) prefix local uri &optional symbol)
  (declare (ignore prefix local uri))
  (%sp-push h (%make-sev :end symbol)))

(defmethod xml-text-run ((h stream-producer) run)
  ;; A run over the SOURCE buffer is three words that stay valid for the
  ;; life of the document; a run over the decoded side buffer is copied
  ;; now — an offset without its buffer is half a pointer (the entity
  ;; stack's lesson, four times).
  (multiple-value-bind (buffer start end) (run-bytes run)
    (%sp-push h (%make-sev :text nil nil nil nil nil nil
                           (if (eq buffer (sp-octets h))
                               (cons start end)
                               (run-string run))))))

(defmethod xml-comment ((h stream-producer) string)
  (%sp-push h (%make-sev :comment nil nil nil nil nil nil string)))

(defmethod xml-processing-instruction ((h stream-producer) target data)
  ;; the target's symbol, in no namespace, made here as an element's is
  ;; by the scan (decision of 2026-11-19)
  (%sp-push h (%make-sev :pi (%sp-name-symbol h "" target) nil target nil nil nil data)))

(defun %stream-producer-main (h)
  "The producer thread's body: scan, flush, :eof. A scan error travels
   as an :error event so the CONSUMER signals it, in its own thread,
   where the transform's handlers are. Whatever happens — an error, a
   storage condition, an abandonment — the :eof marker is sent, without
   waiting for a slot, so the consumer can never block on a producer
   that is gone."
  (let ((src (sp-source h)) (eof-sent nil))
    (flet ((send-eof ()
             (unless eof-sent
               (setf eof-sent t)
               (host:send-message (ss-mailbox src) :eof))))
      (unwind-protect
           (handler-case
               (progn
                 (scaffold-parse (sp-octets h) :handler h :index-p nil :symbols t
                                 :location (sp-location h)
                                 ;; every stream's octets were prepared at the
                                 ;; door (OPEN-STREAM-DOCUMENT), and a validating
                                 ;; one's DTD recorded there. Preparing them
                                 ;; again gave the same bytes on every file
                                 ;; measured (SD2c, 2026-10-19), and notes
                                 ;; nothing: undeclared entities are noted by the
                                 ;; scan, not the preparation
                                 :prepared t
                                 ;; a bounded source's scan refills from its
                                 ;; reader between tokens (G1)
                                 :window (sp-window h))
                 (%sp-flush h))
             (stream-abandoned () nil)
             (serious-condition (c)
               (handler-case
                   (progn
                     (%sp-push h (%make-sev :error nil nil nil nil nil nil c))
                     (%sp-flush h))
                 (stream-abandoned () nil)
                 (serious-condition () nil))))
        (when (sp-window h) (close-octet-window (sp-window h)))
        (send-eof)))))

(defun %stream-prolog-unparsed-entities (doc octets base)
  "Give the streamed document DOC the unparsed entities its DTD declares,
   BEFORE the producer starts — XSLT 3.0 §18.3: unparsed entities must be
   available from the document node on (\"A processor might enable this
   by reading the DTD as soon as the document is opened\"). Waiting for
   the producer to reach the DOCTYPE was a race: a template matching `/'
   asks before any element is pulled (XSLT30TS sf-unparsed-entity-05).

   The same read keeps the DTD's ATTLIST kinds on DOC's source
   (SS-ID-DECLARATIONS), oldest first, when any declares an ID, IDREF or
   IDREFS: every streamed attribute arrives after them, and its is-id is
   decided from them (%STREAM-ATTRIBUTE-ID-KIND; internal record of 2026-12-08).
   spec:xslt-30#streamed-documents “4.6.1 Streamed Documents”: `Properties
   intrinsic to the node, such as its name, its base URI, its type
   annotation, and its is-id and is-idref properties.'

   Only the PROLOG is read, synchronously, and only when it has a
   DOCTYPE: its bytes up to the DOCTYPE's end, closed with a stand-in
   element so they form a document, through the ordinary scanner with
   BASE as the source the system identifiers resolve against."
  (let ((start (search #(60 33 68 79 67 84 89 80 69) octets)))   ; <!DOCTYPE
    (when start
      (let ((end (%doctype-end octets start)))
        (when end
          (let ((prolog (concatenate '(vector (unsigned-byte 8))
                                     (subseq octets 0 end) #(60 95 47 62)))   ; <_/>
                (declarations '()))
            (handler-case
                (let ((probe (let ((*dtd-id-declarations-sink*
                                     (lambda (d) (setf declarations d))))
                               (scaffold-scan (coerce prolog 'octets) nil
                                              (%dtd-source-path base)))))
                  (let ((entities (unparsed-entities probe)))
                    (when entities (setf (unparsed-entities doc) entities)))
                  (when (some #'third declarations)
                    (setf (ss-id-declarations (stn-source doc)) (reverse declarations))))
              ;; The producer will meet the same DTD and report any error
              ;; in its own, consumer-visible way.
              (error () nil))))))))

(defun %ss-refill (src)
  "Pull the next batch into the cursor; T when there is one. A producer
   silent for *STREAM-PRODUCER-TIMEOUT* seconds is an error here, named,
   rather than a consumer blocked for ever: the producer always sends
   :eof (see %STREAM-PRODUCER-MAIN), so silence means it is wedged."
  (unless (ss-eof-p src)
    (let ((item (host:receive-message (ss-mailbox src)
                                      :timeout *stream-producer-timeout*)))
      (cond ((null item)
             (error "stream source ~A: the producer sent nothing for ~D s"
                    (ss-name src) *stream-producer-timeout*))
            ((eq item :eof)
             (setf (ss-eof-p src) t)
             nil)
            (t
             (setf (ss-batch src) item (ss-index src) 0)
             ;; the slot is free again
             (host:signal-semaphore (ss-slots src))
             t)))))

(defun ss-peek (src)
  "The next event without consuming it, or NIL at end."
  (loop
    (let ((batch (ss-batch src)))
      (when (and batch (< (ss-index src) (fill-pointer batch)))
        (return (aref batch (ss-index src))))
      (unless (%ss-refill src)
        (return nil)))))

(defun ss-next (src)
  "Consume and return the next event, maintaining SS-DEPTH; NIL at end.
   An :error event re-signals the scanner's condition here, in the
   consumer's thread."
  (let ((ev (ss-peek src)))
    (when ev
      (incf (ss-index src))
      (case (sev-kind ev)
        (:start (incf (ss-depth src)))
        (:end (decf (ss-depth src))
         ;; an element end carries its content marks only under DTD
         ;; validation (DTD-MARKING-PRODUCER); otherwise TEXT is NIL. Set
         ;; at EVERY end, so the slot is always this end's and no tap has
         ;; to clear it (2026-10-19: a tap cleared it, which a second
         ;; reader of the marks could not survive)
         (setf (ss-end-marks src) (sev-text ev)))
        (:error (error (sev-text ev)))))
    ev))

;;; ------------------------------------------------------------------
;;; Nodes
;;; ------------------------------------------------------------------

(defstruct (stream-node (:conc-name stn-) (:print-object print-stream-node))
  source
  kind                                  ; :document :element :text :comment :processing-instruction
  parent
  (depth 0)
  (ordinal 0)
  symbol prefix local uri
  namespaces                            ; this element's OWN declarations, ((prefix . uri) ...)
  raw-attributes                        ; the event's (prefix local uri value) list
  (attributes :unbuilt)
  value                                 ; text: string or (start . end); comment/pi: string; element: cached string value once consumed
  (state :open)                         ; :open :consuming :done
  (child-count 0)
  (scope :unbuilt)                      ; cached in-scope bindings
  (strip :unknown))                     ; cached strip decision for THIS element's text children

(defun print-stream-node (n stream)
  (print-unreadable-object (n stream :type t)
    (format stream "~(~A~)~@[ ~A~] @~D ~(~A~)"
            (stn-kind n) (stn-local n) (stn-ordinal n) (stn-state n))))

(defstruct (stream-attribute (:conc-name sta-) (:print-object print-stream-attribute))
  ;; SYMBOL: the name as NAV:NAME answers it, made by the producer
  ;; (%SP-ATTRIBUTE-SYMBOLS) as its element's STN-SYMBOL is (decision of 2026-11-19)
  parent (ordinal 0) prefix local uri value symbol)

(defun print-stream-attribute (n stream)
  (print-unreadable-object (n stream :type t)
    (format stream "~A=~S" (sta-local n) (sta-value n))))

(defun %ss-ordinal (src &optional (count 1))
  "Allocate COUNT consecutive ordinals; return the first."
  (let ((n (ss-ordinals src)))
    (incf (ss-ordinals src) count)
    n))

(defun stream-add-tap (doc fn &key stripped)
  "Register FN (PHASE NODE) on DOC's source, after the taps already
   there (registration order is declaration order for the accumulators),
   and fire its :start for the document node, which is already open.
   Returns FN.

   A TAP is called for EVERY node the cursor passes — the ones a door
   hands over and the ones a skip drains alike — in document order:
   :start as the node's start event is pulled, :end as its end event is
   (a leaf gets both at once). Without a tap a skipped subtree builds no
   frames; with one it does — the cost P1 of
   narrative/streamed-fan-out-2026-09 measures. A FOLD TAP
   (STREAM-ADD-FOLD-TAP) is the structured kind; the taps live in the
   source's TAPS slot.

   With STRIPPED, FN is also called with PHASE :STRIPPED for each
   whitespace text node the strip decision drops, which no tap otherwise
   sees: a DTD validator judges the document as written, and under XML 1.0
   §3's Element Valid an EMPTY element has \"no content (not even entity
   references, comments, PIs or white space)\" (streamed validation SD2a)."
  (let ((src (stn-source doc)))
    (setf (ss-taps src) (append (ss-taps src) (list fn)))
    (when stripped
      (setf (ss-stripped-taps src) (append (ss-stripped-taps src) (list fn))))
    (funcall fn :start doc)
    fn))

(defun stream-set-snapshot-validator (doc fn)
  "Give DOC's source FN, the function a whole-document snapshot passes its
   re-parsed tree through (SS-SNAPSHOT-VALIDATOR): set by whoever installs
   a validating tap, so the snapshot of a validated stream is validated
   too (W3b, 2026-10-21). Returns FN."
  (setf (ss-snapshot-validator (stn-source doc)) fn))

(defun stream-set-empty-decision (doc fn)
  "Give DOC's source FN, the function of an element stream-node that
   answers T when PSVI construction empties its whitespace-only text
   children (SS-EMPTY-DECISION; XDM 3.1 §6.7.4): set by a validating tap
   that presents the PSVI (W3c, 2026-10-21). Returns FN."
  (setf (ss-empty-decision (stn-source doc)) fn))

(defun stream-set-default-text (doc fn)
  "Give DOC's source FN, the function of an element stream-node that answers the
   text PSVI construction gives it by default (SS-DEFAULT-TEXT): set by a
   validating tap that presents the PSVI, as STREAM-SET-EMPTY-DECISION is.
   Returns FN. internal record of 2026-12-04."
  (setf (ss-default-text (stn-source doc)) fn))

(defun stream-set-text-held (doc fn)
  "Give DOC's source FN, the function of an element stream-node that answers T
   when its text children are held back, its text the one SS-DEFAULT-TEXT gives at
   its end tag (SS-TEXT-HELD): set by a validating tap that presents the PSVI, as
   STREAM-SET-DEFAULT-TEXT is. Returns FN. internal record of 2026-12-05."
  (setf (ss-text-held (stn-source doc)) fn))

(defun %ss-taps (src)
  (ss-taps src))

(defvar *stream-tap-pending* '()
  "The taps not yet run for the event %SS-FIRE is firing.")

(defvar *stream-tap-event* nil
  "(PHASE . NODE) of the event %SS-FIRE is firing, NIL between events.")

(defun %ss-fire (src phase node &optional (taps (%ss-taps src)))
  "Fire the taps on SRC (or TAPS alone, some of them) for (PHASE NODE), in
   registration order — except
   that a tap may ask for another's answer first (STREAM-RUN-PENDING-TAP):
   the pending list is dynamic for the duration of the event."
  (when taps
    (let ((*stream-tap-pending* (copy-list taps))
          (*stream-tap-event* (cons phase node)))
      (loop while *stream-tap-pending*
            do (funcall (pop *stream-tap-pending*) phase node)))))

(defun stream-run-pending-tap (fn phase node)
  "Run tap FN now if it is still pending for the event (PHASE NODE) being
   fired — a tap whose answer depends on another tap's at the same node
   asks for it in order of NEED rather than of registration (an
   accumulator rule reading a second accumulator's value at the node it
   is stepping). T when FN ran here; NIL when it already ran, or the event
   is another — the caller's cycle, then."
  (when (and *stream-tap-event*
             (eq (car *stream-tap-event*) phase)
             (eq (cdr *stream-tap-event*) node)
             (member fn *stream-tap-pending*))
    (setf *stream-tap-pending* (remove fn *stream-tap-pending*))
    (funcall fn phase node)
    t))

;;; ------------------------------------------------------------------
;;; Fold taps — docs/backlog/streamed-validation.xhtml §2 Layer T
;;;
;;; A FOLD TAP is a stack-shaped fold over document order: TAP-OPEN as a
;;; node starts, given its parent's state; TAP-CLOSE as it ends, given
;;; its own; TAP-END-DOCUMENT when the root closes. One tap, two
;;; drivers: STREAM-ADD-FOLD-TAP fires it from the cursor (%SS-FIRE),
;;; TREE-DRIVE-FOLD-TAP walks a built tree making the same calls in the
;;; same order. Its frames are BOUNDED: a frame is dropped when its node
;;; closes unless it is pinned (TAP-PIN), or the tap's :RETAIN keeps it.
;;; TAP-BEFORE and TAP-AFTER read a frame while it is open or kept, and
;;; signal FOLD-TAP-UNREADABLE otherwise.
;;; ------------------------------------------------------------------

(defstruct (fold-frame (:conc-name ff-))
  "One node's frame in a FOLD-TAP: STATE from TAP-OPEN, AFTER from
   TAP-CLOSE (each '%FOLD-UNSET until its call has returned), and the
   count of PINS held on it. NODE is the node while the frame is open or
   strongly kept; a frame the collector holds (:RETAIN :REACHABLE) drops
   it, so the frame does not keep its own key alive."
  node (state '%fold-unset) (after '%fold-unset) (pins 0))

(defclass fold-tap ()
  ((stack :initform '() :accessor fold-tap-stack
          :documentation "The OPEN frames, innermost first: O(depth).")
   (kept :initform (make-hash-table :test 'eq) :reader fold-tap-kept
         :documentation "Closed frames held strongly — pinned, or every
          one under :RETAIN :ALL — node → frame.")
   (weak :initform nil :accessor fold-tap-weak
         :documentation "Under :RETAIN :REACHABLE, closed frames weak on
          their node; made on first use.")
   (retain :initarg :retain :initform :pinned :reader fold-tap-retain
           :documentation "What becomes of an UNPINNED frame at its close:
          :PINNED drops it; :ALL keeps it (a tree, which holds every node
          anyway, read in any order afterwards); :REACHABLE keeps it while
          something still holds its node — exactly when a reader can still
          ask for it (a node no one holds cannot be named in a read), so
          the pin is the node's own reachability and the collector
          discharges it.")
   (ended-p :initform nil :accessor fold-tap-ended-p
            :documentation "T once TAP-END-DOCUMENT has been called."))
  (:documentation
   "A fold over document order (docs/backlog/streamed-validation.xhtml §2
    Layer T). Subclass it and specialise TAP-OPEN and TAP-CLOSE (and
    TAP-END-DOCUMENT when the end of the document settles something); drive
    it with STREAM-ADD-FOLD-TAP or TREE-DRIVE-FOLD-TAP. A tap's state must
    be a function of document order alone: a fold, never a push."))

(defgeneric tap-open (tap node parent-state)
  (:documentation
   "NODE has started: return its STATE, the value TAP-BEFORE answers.
    PARENT-STATE is the state TAP-OPEN returned for NODE's parent (NIL for
    the root); a child reports to its parent by updating it, since the
    parent's close sees only its own state (no CHILD-STATES: holding them
    until the parent closes would break Bounded)."))

(defgeneric tap-close (tap node state)
  (:documentation
   "NODE's subtree has passed: return its AFTER-STATE, the value TAP-AFTER
    answers. STATE is what TAP-OPEN returned for NODE."))

(defgeneric tap-end-document (tap root-state)
  (:documentation
   "The root has closed, with ROOT-STATE its AFTER-STATE: what only the
    whole document settles (ID/IDREF) is settled here. Never called for a
    stream not read to its end (XSLT 3.0 §2.12: a transformation that reads
    only part of its input need not read on).")
  (:method ((tap fold-tap) root-state)
    (declare (ignore root-state))
    nil))

(defgeneric tap-marks (tap node marks)
  (:documentation
   "Element NODE's content held MARKS — what the events do not show and
    XML 1.0 §3's Element Valid turns on (:CDATA, :REFERENCE,
    :ENTITY-REFERENCE; %DTD-MODEL-MARK) — fired after NODE's last child and
    before its TAP-CLOSE, and only when MARKS is not NIL. Layer T's marks
    channel (docs/backlog/streamed-validation.xhtml, step D on T, afl-sw
    2026-10-19): an event kind, so TAP-CLOSE keeps its signature and a tap
    with no use for marks never sees them. The stream driver reads them
    from NODE's end event; the tree driver from its :MARKS function.")
  (:method ((tap fold-tap) node marks)
    (declare (ignore node marks))
    nil))

(defgeneric tap-stripped (tap node parent-state)
  (:documentation
   "NODE, a whitespace text node the strip decision drops (xsl:strip-space;
    %STN-STRIP-TEXT-P), has passed under the open element whose state is
    PARENT-STATE. Fired only for a tap registered with STREAM-ADD-FOLD-TAP
    :STRIPPED — a validator, which judges the document as written. NODE opens
    no frame: it is no node of the stripped document the fold is over, so
    TAP-BEFORE and TAP-AFTER never name it (afl-sm SM1, 2026-10-20). The tree
    driver never fires it: a tree keeps its white space, so what a stream
    strips is there a child, opened like any other.")
  (:method ((tap fold-tap) node parent-state)
    (declare (ignore node parent-state))
    nil))

(define-condition fold-tap-unreadable (error)
  ((tap :initarg :tap :reader fold-tap-unreadable-tap)
   (node :initarg :node :reader fold-tap-unreadable-node)
   (phase :initarg :phase :reader fold-tap-unreadable-phase)
   (reason :initarg :reason :reader fold-tap-unreadable-reason))
  (:report
   (lambda (c stream)
     (format stream "~(~A~) of ~A asked of fold tap ~A, ~A"
             (fold-tap-unreadable-phase c) (fold-tap-unreadable-node c)
             (type-of (fold-tap-unreadable-tap c))
             (ecase (fold-tap-unreadable-reason c)
               (:absent "which holds no frame for it: never opened, or closed and dropped (pin what is read after its close)")
               (:opening "inside its own TAP-OPEN: the state does not exist yet")
               (:open "before its close: the after-state does not exist yet")))))
  (:documentation
   "A TAP-BEFORE, TAP-AFTER or TAP-PIN the rules of Layer T refuse
    (docs/backlog/streamed-validation.xhtml §2): REASON :ABSENT, :OPENING or
    :OPEN; PHASE :BEFORE, :AFTER or :PIN."))

(defun fold-tap-enter (tap node)
  "Driver step: NODE starts. Its frame is pushed BEFORE TAP-OPEN runs, so
   TAP-OPEN may pin NODE and a read of NODE inside it is :OPENING, not
   :ABSENT; a TAP-OPEN that does not return leaves NODE unopened."
  (when (fold-tap-ended-p tap)
    (error "fold tap ~A: ~A opened after the end of the document" tap node))
  (let* ((parent (first (fold-tap-stack tap)))
         (frame (make-fold-frame :node node))
         (done nil))
    (push frame (fold-tap-stack tap))
    (unwind-protect
         (progn
           (setf (ff-state frame) (tap-open tap node (and parent (ff-state parent)))
                 done t)
           frame)
      (unless done
        (pop (fold-tap-stack tap))))))

(defun %fold-weak-table (tap)
  (or (fold-tap-weak tap)
      (setf (fold-tap-weak tap) (host:make-hash-table* :test 'eq :weakness :key))))

(defun %fold-keep-closed (tap node frame)
  "FRAME, NODE's, has closed or lost its last pin: keep it strongly when
   it is pinned or the tap keeps everything, weakly under :REACHABLE, and
   not at all otherwise — the Bounded rule."
  (let ((kept (fold-tap-kept tap)))
    (cond ((or (plusp (ff-pins frame)) (eq (fold-tap-retain tap) :all))
           (setf (ff-node frame) node
                 (gethash node kept) frame))
          (t
           (when (plusp (hash-table-count kept))
             (remhash node kept))
           (when (eq (fold-tap-retain tap) :reachable)
             (setf (ff-node frame) nil
                   (gethash node (%fold-weak-table tap)) frame))))))

(defun fold-tap-leave (tap node)
  "Driver step: NODE's subtree has passed. NODE must be the innermost open
   node — anything else is a driver out of step, refused by name. Its frame
   stays open (readable before, :OPEN after) while TAP-CLOSE runs, is then
   kept or dropped (%FOLD-KEEP-CLOSED), and when it was the root
   TAP-END-DOCUMENT follows."
  (let ((frame (first (fold-tap-stack tap))))
    (unless (and frame (eq (ff-node frame) node))
      (error "fold tap ~A desynchronised: ~A closed while ~A is the innermost open node"
             tap node (and frame (ff-node frame))))
    (setf (ff-after frame) (tap-close tap node (ff-state frame)))
    (pop (fold-tap-stack tap))
    (%fold-keep-closed tap node frame)
    (when (null (fold-tap-stack tap))
      (setf (fold-tap-ended-p tap) t)
      (tap-end-document tap (ff-after frame)))
    frame))

(defun %fold-frame-of (tap node)
  "NODE's frame in TAP and where it lives — :OPEN, :KEPT or :WEAK — or NIL."
  (let ((open (find node (fold-tap-stack tap) :key #'ff-node :test #'eq)))
    (cond (open (values open :open))
          (t (let ((kept (gethash node (fold-tap-kept tap))))
               (if kept
                   (values kept :kept)
                   (let ((weak (and (fold-tap-weak tap) (gethash node (fold-tap-weak tap)))))
                     (and weak (values weak :weak)))))))))

(defun %fold-unreadable-reason (frame phase)
  "Why FRAME (or its absence) cannot answer PHASE, or NIL when it can."
  (cond ((null frame) :absent)
        ((eq (ff-state frame) '%fold-unset) :opening)
        ((and (eq phase :after) (eq (ff-after frame) '%fold-unset)) :open)
        (t nil)))

(defun tap-readable-p (tap node phase)
  "T when (TAP-BEFORE TAP NODE) — PHASE :BEFORE — or (TAP-AFTER TAP NODE) —
   PHASE :AFTER — would answer rather than signal."
  (null (%fold-unreadable-reason (%fold-frame-of tap node) phase)))

(defun %fold-read (tap node phase)
  (let* ((frame (%fold-frame-of tap node))
         (reason (%fold-unreadable-reason frame phase)))
    (when reason
      (error 'fold-tap-unreadable :tap tap :node node :phase phase :reason reason))
    (if (eq phase :before) (ff-state frame) (ff-after frame))))

(defun tap-before (tap node)
  "NODE's STATE in TAP — what TAP-OPEN returned, XSLT 3.0 §18.2's
   accumulator-before — while NODE is open or its frame is kept;
   FOLD-TAP-UNREADABLE otherwise."
  (%fold-read tap node :before))

(defun tap-after (tap node)
  "NODE's AFTER-STATE in TAP — what TAP-CLOSE returned, XSLT 3.0 §18.2's
   accumulator-after — once NODE has closed, while its frame is kept;
   FOLD-TAP-UNREADABLE otherwise (:OPEN before the close)."
  (%fold-read tap node :after))

(defun tap-pin (tap node)
  "Hold NODE's frame past its close until a matching TAP-UNPIN: what will
   be read later, or what an obligation covers. Pins count. NODE must have
   a frame (open, or kept); a frame the collector held is made strong."
  (multiple-value-bind (frame where) (%fold-frame-of tap node)
    (unless frame
      (error 'fold-tap-unreadable :tap tap :node node :phase :pin :reason :absent))
    (incf (ff-pins frame))
    (when (eq where :weak)
      (remhash node (fold-tap-weak tap))
      (%fold-keep-closed tap node frame))
    node))

(defun tap-unpin (tap node)
  "Release one TAP-PIN on NODE. The last release of a CLOSED frame applies
   the Bounded rule the close deferred (%FOLD-KEEP-CLOSED); an open frame
   is decided at its close as usual. Unpinning a frame with no pin is an
   error — the pins would no longer count."
  (multiple-value-bind (frame where) (%fold-frame-of tap node)
    (unless (and frame (plusp (ff-pins frame)))
      (error "fold tap ~A: ~A unpinned without a pin" tap node))
    (decf (ff-pins frame))
    (when (and (zerop (ff-pins frame)) (eq where :kept))
      (%fold-keep-closed tap node frame))
    node))

(defun fold-tap-depth (tap)
  "How many of TAP's frames are open."
  (length (fold-tap-stack tap)))

(defun fold-tap-frame-count (tap)
  "Every frame TAP holds — open, kept and (under :REACHABLE) not yet
   collected: the Bounded rule's measure, O(depth + pinned)."
  (+ (length (fold-tap-stack tap))
     (hash-table-count (fold-tap-kept tap))
     (if (fold-tap-weak tap) (hash-table-count (fold-tap-weak tap)) 0)))

(defun stream-add-fold-tap (doc tap &key stripped)
  "The STREAM driver: register TAP on DOC's cursor (STREAM-ADD-TAP), so
   %SS-FIRE opens a frame at every node's :start and closes it at its :end
   — DOC's own :start at once, as STREAM-ADD-TAP fires it. An element whose
   end event carries content marks (SS-END-MARKS, set at every end) gets
   TAP-MARKS just before its close. With STRIPPED, each whitespace text node
   the strip decision drops reaches TAP-STRIPPED, under the innermost open
   frame's state — its parent's (STREAM-ADD-TAP :STRIPPED, afl-sm SM1). Returns
   the registered function, the one STREAM-RUN-PENDING-TAP takes."
  (stream-add-tap doc (lambda (phase node)
                        (case phase
                          (:start (fold-tap-enter tap node))
                          (:stripped
                           (let ((parent (first (fold-tap-stack tap))))
                             (tap-stripped tap node (and parent (ff-state parent)))))
                          (t
                           (when (eq (stn-kind node) :element)
                             (let ((marks (ss-end-marks (stn-source node))))
                               (when marks (tap-marks tap node marks))))
                           (fold-tap-leave tap node))))
                  :stripped stripped))

(defun tree-drive-fold-tap (tap root &key marks)
  "The TREE driver: walk the built tree under ROOT in document order making
   the calls the stream driver makes — open, the children (CHILD-NODES; no
   attributes, which the cursor does not fire either, XSLT 3.0 §18.2.3),
   TAP-MARKS when MARKS (a function of an element, NIL by default) answers
   any, close — and so end-document after ROOT. Never TAP-STRIPPED: a tree
   keeps its white space, so a text node a stream would strip is here a
   child, opened like any other. Returns TAP."
  (labels ((visit (node)
             (fold-tap-enter tap node)
             (dolist (child (child-nodes node))
               (visit child))
             (when marks
               (let ((m (and (eq (node-type node) :element) (funcall marks node))))
                 (when m (tap-marks tap node m))))
             (fold-tap-leave tap node)))
    (visit root))
  tap)

(defun %ss-element-node (src parent ev)
  "The stream-node for an element's start event EV under PARENT, :open;
   the taps see its :start here, so every element the cursor passes is
   announced once, whoever pulled it."
  (let* ((attrs (sev-attributes ev))
         (node (make-stream-node :source src :kind :element :parent parent
                                 :depth (ss-depth src)
                                 ;; the element, then its attributes, in
                                 ;; one reservation — an attribute is
                                 ;; after its element and before the
                                 ;; next sibling in document order
                                 :ordinal (%ss-ordinal src (1+ (length attrs)))
                                 :symbol (sev-symbol ev)
                                 :prefix (sev-prefix ev) :local (sev-local ev)
                                 :uri (or (sev-uri ev) "")
                                 :namespaces (sev-namespaces ev)
                                 :raw-attributes attrs)))
    (incf (stn-child-count parent))
    (%ss-fire src :start node)
    node))

(defun %ss-leaf-node (src parent kind ev)
  (incf (stn-child-count parent))
  (make-stream-node :source src :kind kind :parent parent
                    :depth (1+ (ss-depth src))
                    :ordinal (%ss-ordinal src)
                    :local (and (eq kind :processing-instruction) (sev-local ev))
                    :symbol (and (eq kind :processing-instruction) (sev-symbol ev))
                    :value (sev-text ev)
                    :state :done))

(defun %ss-leaf (src parent ev)
  "The child stream-node for a leaf event EV under PARENT — text,
   comment or processing instruction — or NIL for whitespace-only text
   the strip decision drops, which is no child at all. A leaf the taps
   see gets its :start and :end at once."
  (let* ((kind (ecase (sev-kind ev)
                 (:text :text) (:comment :comment) (:pi :processing-instruction)))
         (node (%ss-leaf-node src parent kind ev)))
    (if (and (eq kind :text) (%stn-strip-text-p parent node))
        nil
        (progn (%ss-fire src :start node)
               (%ss-fire src :end node)
               node))))

(defun %ss-default-leaf (node)
  "The text child PSVI construction gives the element NODE, whose end event has
   been pulled and whose :end is not yet fired, or NIL: its declaration's default
   or fixed value (SS-DEFAULT-TEXT). Every reader of an end event of a source that
   has one asks here before it closes the element, so a default is the element's
   last child at each door. It is no event of the source: a tap that judges the document as written
   (STREAM-ADD-TAP :STRIPPED, a validator) is not shown it, and every other tap — an
   accumulator's — is, as it is shown any leaf. internal record of 2026-12-04."
  (let* ((src (stn-source node))
         (text (and (eq (stn-kind node) :element)
                    (funcall (ss-default-text src) node))))
    (when (and text (plusp (length text)))
      (incf (stn-child-count node))
      (let ((leaf (make-stream-node :source src :kind :text :parent node
                                    :depth (1+ (stn-depth node))
                                    :ordinal (%ss-ordinal src)
                                    :value text :state :done))
            (taps (remove-if (lambda (tap) (member tap (ss-stripped-taps src))) (%ss-taps src))))
        (%ss-fire src :start leaf taps)
        (%ss-fire src :end leaf taps)
        leaf))))

(defun %ss-close (node)
  "NODE's end event has been pulled: :done, and the taps see its :end."
  (setf (stn-state node) :done)
  (%ss-fire (stn-source node) :end node)
  node)

(defun %ss-drain (node &optional text-out)
  "Consume NODE's remaining subtree, building the frame for every node
   in it so the taps see each :start and :end, and writing the text the
   strip decision keeps to TEXT-OUT when given (the string value). NODE
   ends :done, its :end fired. The frame-building sibling of the cheap
   skip loop, taken when a tap is listening or a string value is wanted."
  (let* ((src (stn-source node))
         (end-depth (%stn-end-depth node))
         (open (list node)))
    (loop
      (let ((ev (ss-next src)))
        (when (or (null ev) (eq (sev-kind ev) :end-document))
          (return))
        (ecase (sev-kind ev)
          (:start-document nil)
          (:start (push (%ss-element-node src (first open) ev) open))
          (:end
           ;; the element it ends is the innermost open, NODE at the last
           (let ((leaf (and (ss-default-text src) (%ss-default-leaf (first open)))))
             (when (and leaf text-out)
               (write-string (stn-value leaf) text-out)))
           (when (= (ss-depth src) end-depth) (return))
           (%ss-close (pop open)))
          ((:text :comment :pi)
           (let ((leaf (%ss-leaf src (first open) ev)))
             (when (and leaf text-out (eq (sev-kind ev) :text))
               (write-string (%stn-text-string leaf) text-out))))
          (:error (error (sev-text ev))))))
    (%ss-close node)))

(defun %stn-text-string (n)
  "The decoded text of a text/comment/pi node, decoding a source slice
   once and caching the string in its place."
  (let ((v (stn-value n)))
    (if (consp v)
        (setf (stn-value n)
              (cl-xml-vocabularies/text:decode-octets (ss-octets (stn-source n))
                                                      :start (car v) :end (cdr v) :errorp t))
        v)))

(defun %stn-whitespace-only-p (n)
  "Whitespace-only text without decoding: a source slice is checked byte
   by byte, a decoded string char by char."
  (let ((v (stn-value n)))
    (if (consp v)
        (let ((octets (ss-octets (stn-source n))))
          (loop for i from (car v) below (cdr v)
                always (let ((b (aref octets i)))
                         (or (= b 32) (= b 9) (= b 10) (= b 13)))))
        (every (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) v))))

;;; ------------------------------------------------------------------
;;; The navigator protocol — the motionless half answers from the frame
;;; ------------------------------------------------------------------

(defmethod node-p ((n stream-node)) t)
(defmethod node-p ((n stream-attribute)) t)

(defmethod node-type ((n stream-node)) (stn-kind n))
(defmethod node-type ((n stream-attribute)) :attribute)

(defmethod local-name ((n stream-node))
  (case (stn-kind n)
    ((:element :processing-instruction) (stn-local n))
    (t nil)))
(defmethod local-name ((n stream-attribute)) (sta-local n))

(defmethod namespace-uri ((n stream-node))
  (case (stn-kind n)
    (:element (stn-uri n))
    (:processing-instruction "")
    (t nil)))
(defmethod namespace-uri ((n stream-attribute)) (or (sta-uri n) ""))

(defmethod name ((n stream-node))
  ;; an element's symbol from the scan, a processing instruction's from
  ;; the producer (decision of 2026-11-19); the default for anything else
  (if (and (member (stn-kind n) '(:element :processing-instruction)) (stn-symbol n))
      (stn-symbol n)
      (call-next-method)))

(defmethod name ((n stream-attribute))
  ;; the producer's symbol (%SP-ATTRIBUTE-SYMBOLS); the default for an
  ;; attribute made without one
  (or (sta-symbol n) (call-next-method)))

(defmethod qualified-name ((n stream-node))
  (case (stn-kind n)
    (:element (let ((prefix (stn-prefix n)))
                (if (and prefix (plusp (length prefix)))
                    (concatenate 'string prefix ":" (stn-local n))
                    (stn-local n))))
    (:processing-instruction (stn-local n))
    (t nil)))

(defmethod qualified-name ((n stream-attribute))
  (let ((prefix (sta-prefix n)))
    (if (and prefix (plusp (length prefix)))
        (concatenate 'string prefix ":" (sta-local n))
        (sta-local n))))

(defmethod parent-node ((n stream-node)) (stn-parent n))
(defmethod parent-node ((n stream-attribute)) (sta-parent n))

(defmethod attributes ((n stream-node))
  (if (eq (stn-kind n) :element)
      (let ((built (stn-attributes n)))
        (if (eq built :unbuilt)
            (setf (stn-attributes n)
                  (loop for (prefix local uri value symbol) in (stn-raw-attributes n)
                        for ord from (1+ (stn-ordinal n))
                        collect (make-stream-attribute :parent n :ordinal ord
                                                       :prefix prefix :local local
                                                       :uri uri :value value
                                                       :symbol symbol)))
            built))
      nil))
(defmethod attributes ((n stream-attribute)) nil)

(defun %stream-attribute-id-kind (n)
  "The streamed attribute N's is-id / is-idrefs kind — :ID, :IDREF or NIL —
   from the DTD declarations its source's door read before the first start
   tag (SS-ID-DECLARATIONS), by DTD-DECLARED-ID-KIND, the rule the tree route
   marks a parsed attribute by (%MARK-DTD-ID-ATTRIBUTES). Asked of the
   attribute when a copy or fn:id wants it, not as it streams by: a
   document whose DTD declares no ID type pays nothing (internal record of 2026-12-08).
   spec:xslt-30#streamed-documents “4.6.1 Streamed Documents”: `The data
   model for nodes in a document that is being streamed is no different
   from the standard XDM data model'."
  (let* ((parent (sta-parent n))
         (ordered (ss-id-declarations (stn-source parent))))
    (and ordered
         (dtd-declared-id-kind ordered (qualified-name parent) (qualified-name n)))))

(defmethod node-id-kind ((n stream-attribute))
  (%stream-attribute-id-kind n))

(defmethod string-value ((n stream-node)) (stream-string-value n))
(defmethod string-value ((n stream-attribute)) (sta-value n))

(defmethod typed-value-of ((n stream-node))
  (or (annotation-typed-value n) (call-next-method)))
(defmethod typed-value-of ((n stream-attribute))
  (or (annotation-typed-value n) (call-next-method)))

(defmethod in-scope-namespace-bindings ((n stream-node))
  "Nearest declaration wins; built once per node from the parent's scope
   and this element's own declarations. The document node's scope is
   empty; a leaf's is its parent's."
  (let ((scope (stn-scope n)))
    (if (eq scope :unbuilt)
        (setf (stn-scope n)
              (let ((parent (stn-parent n)))
                (case (stn-kind n)
                  (:element
                   (let ((inherited (if parent (in-scope-namespace-bindings parent) '())))
                     (if (stn-namespaces n)
                         (append (stn-namespaces n)
                                 (remove-if (lambda (b) (assoc (car b) (stn-namespaces n)
                                                               :test #'string=))
                                            inherited))
                         inherited)))
                  (:document '())
                  (t (if parent (in-scope-namespace-bindings parent) '())))))
        scope)))

(defmethod namespace-uri-for-prefix ((n stream-node) prefix)
  "The generic's raw answer over the node's built scope: the nearest
   declaration, else \"\" for the default prefix and the XML and xmlns
   namespaces for xml and xmlns (RAW-NAMESPACE-URI-FOR-PREFIX). The ASSOC
   alone answered NIL for those three until internal record of 2026-11-10."
  (raw-namespace-uri-for-prefix prefix (in-scope-namespace-bindings n)))

(defmethod child-nodes ((n stream-node))
  ;; Never a list from the stream. A door reads the children once; a
  ;; node a degrade has SNAPSHOTTED answers from the copy
  ;; (*STREAM-SNAPSHOTS*); anyone else asking is the analysis's gap or
  ;; a door's.
  (let ((copy (stream-snapshot-of n)))
    (if copy
        (child-nodes copy)
        (error 'stream-navigation-error :node n :operation 'child-nodes))))

(defmethod document-element ((n stream-node))
  (let ((copy (stream-snapshot-of n)))
    (if copy
        (document-element copy)
        (error 'stream-navigation-error :node n :operation 'document-element))))

;;; ------------------------------------------------------------------
;;; Document order: arrival order
;;; ------------------------------------------------------------------

(defun %stream-namespace-order-key (ns)
  "(SOURCE . KEY) for NS, a namespace node of a streamed element E: a
   rational strictly between E's ordinal and its first attribute's (E's
   ordinal + 1, %SS-ORDINAL reserving one per attribute), in the order of
   E's namespace axis. XDM 3.1 §2.4 Document Order: `Namespace Nodes
   immediately follow the Element Node with which they are associated.
   The relative order of Namespace Nodes is stable but
   implementation-dependent.' Read from the start tag alone — the axis is
   E's in-scope bindings and attributes, never its children."
  (let* ((element (namespace-node-parent ns))
         (all (axis-namespace element))
         (j (or (position ns all :test #'eq) 0)))
    (cons (stn-source element)
          (+ (stn-ordinal element) (/ (1+ j) (+ 2 (length all)))))))

(defun stream-node-order-key (x)
  "The (SOURCE . KEY) of a stream node or attribute — its ordinal — or of
   a namespace node of a streamed element (%STREAM-NAMESPACE-ORDER-KEY),
   NIL otherwise. Until 2026-10-24 a streamed element's namespace nodes
   had none, so sorting `ancestor-or-self::*/namespace::*' fell to the
   index walk, which asks the root for its children: a template rule in a
   streamable mode raised STREAM-NAVIGATION-ERROR where the tree answered
   (intel-sf S2)."
  (cond ((stream-node-p x) (cons (stn-source x) (stn-ordinal x)))
        ((stream-attribute-p x) (cons (stn-source (sta-parent x)) (sta-ordinal x)))
        ((and (namespace-node-p x) (stream-node-p (namespace-node-parent x)))
         (%stream-namespace-order-key x))
        (t nil)))

;;; ------------------------------------------------------------------
;;; The doors
;;; ------------------------------------------------------------------

(defvar *stream-snapshots*
  (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "Stream node → the tree copy a DEGRADE took of its subtree (XSLT
   doors, src/xslt/streamed.lisp). Once a node's subtree has been read
   into a snapshot, the node answers the consuming half of the protocol
   FROM the snapshot instead of refusing: the degrade happened inside
   one instruction (an xsl:if test, say) and the instructions after it
   in the same body still hold the stream node as their context item.
   Before this a degrade in a test left the body's copy-of asking
   CHILD-NODES of a :done node (function-5003, 2026-09-09). Weak on the
   key, so a finished stream's nodes and copies are collected together.")

(defun stream-node-open-p (n)
  (and (stream-node-p n)
       (member (stn-kind n) '(:element :document))
       (eq (stn-state n) :open)))

(defun stream-snapshot-of (node)
  "The tree copy a degrade took of NODE's subtree, or NIL."
  (values (gethash node *stream-snapshots*)))

(defun (setf stream-snapshot-of) (copy node)
  (setf (gethash node *stream-snapshots*) copy))

(defvar *stream-has-children*
  (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "Stream node → whether it has a child, as STREAM-HAS-CHILDREN-P answered
   it while the node was open. F&O 3.1 §13.2 fn:has-children is a property
   of the node, fixed before its children are read; kept, it is answered
   again after a door has read them — the expression door asks it before
   walking a kernel beside it, and the rest of the expression asks it after
   (internal record of 2026-12-02 H6). Weak on the key, as *STREAM-SNAPSHOTS*.")

(defun stream-has-children-p (node)
  "Does NODE have a child? Answered by PEEKING at the next event of an
   open element or document node whose children are unread: its end
   means none; whitespace-only text the strip decision drops is looked
   past (consumed — it would never have been a child). fn:has-children
   is inspection in XSLT 3.0 §19.8.9, so the node stays :open and a door
   still reads the children once. A leaf has none. The answer is kept
   (*STREAM-HAS-CHILDREN*), and a node whose subtree is done answers from
   it (internal record of 2026-12-02 H6); any other state is a second read, refused."
  (cond
    ((not (member (stn-kind node) '(:element :document))) nil)
    ((and (not (eq (stn-state node) :open))
          (nth-value 1 (gethash node *stream-has-children*)))
     (values (gethash node *stream-has-children*)))
    (t
     (%stn-require-open node 'has-children)
     (setf (gethash node *stream-has-children*) (%stn-peek-child-p node)))))

(defun %stn-peek-child-p (node)
  "Does NODE, an open element or document node whose children are unread,
   have a child? STREAM-HAS-CHILDREN-P's peek: the next event, whitespace
   the strip decision drops looked past."
  (let ((src (stn-source node)))
    (loop
      (let ((ev (ss-peek src)))
        (when (null ev) (return nil))
        (case (sev-kind ev)
          ;; …but for the text PSVI construction gives an empty element
          ;; (%SS-DEFAULT-LEAF, which the door that reads it makes)
          (:end (return (and (ss-default-text src) (eq (stn-kind node) :element)
                             (plusp (length (funcall (ss-default-text src) node))))))
          (:end-document (return nil))
          (:start-document (ss-next src))
          (:text
           ;; a probe node, no ordinal and no child count: the real
           ;; child is made by the door that reads it
           (let ((probe (make-stream-node :source src :kind :text :parent node
                                          :value (sev-text ev) :state :done)))
             (if (%stn-strip-text-p node probe)
                 (ss-next src)
                 (return t))))
          (:error (error (sev-text ev)))
          (t (return t)))))))

(defun %stn-require-open (n operation)
  (unless (and (member (stn-kind n) '(:element :document))
               (eq (stn-state n) :open))
    (error 'stream-navigation-error :node n :operation operation)))

(defun %stn-end-depth (n)
  "SS-DEPTH after N's end event has been pulled."
  (1- (stn-depth n)))

(defun %stn-strip-text-p (parent text-node)
  "Is TEXT-NODE, a child of PARENT, whitespace the stylesheet strips — or
   whitespace PSVI construction empties, the source's EMPTY-DECISION (W3c,
   2026-10-21) — or text the source holds back, PARENT's text given at its end
   tag (TEXT-HELD, %STN-TEXT-HELD-P; internal record of 2026-12-05)? The one place the strip
   decision is taken, for both readers of a text event (%SS-LEAF, and
   STREAM-HAS-CHILDREN-P's probe, which consumes what it strips): a node it
   strips is shown to the source's stripped taps (STREAM-ADD-TAP :STRIPPED)
   here, and to no other tap."
  (let* ((src (stn-source parent))
         (decide (ss-strip-decision src))
         (empty (ss-empty-decision src)))
    (or (and (or decide empty)
             (eq (stn-kind parent) :element)
             (%stn-whitespace-only-p text-node)
             (let ((d (stn-strip parent)))
               (when (eq d :unknown)
                 (setf d (setf (stn-strip parent)
                               (if (or (and decide (funcall decide parent))
                                       (and empty (funcall empty parent)))
                                   :strip :preserve))))
               (when (eq d :strip)
                 (dolist (fn (ss-stripped-taps src))
                   (funcall fn :stripped text-node))
                 t)))
        (%stn-text-held-p src parent text-node))))

(defun %stn-text-held-p (src parent text-node)
  "Does SRC hold back TEXT-NODE, PARENT's text, to give PARENT its text at its
   end tag (SS-TEXT-HELD)? Shown to the stripped taps then — a validator reads
   the text it judges from them — and to no other: out of %STN-STRIP-TEXT-P for
   the complexity ratchet. internal record of 2026-12-05."
  (let ((held (ss-text-held src)))
    (when (and held (eq (stn-kind parent) :element) (funcall held parent))
      (dolist (fn (ss-stripped-taps src))
        (funcall fn :stripped text-node))
      t)))

(defun stream-map-children (node fn)
  "Read NODE's children once, in order, calling FN on each child node as
   it arrives. An element child is handed over :open; if FN returns
   without having read its subtree, the subtree is SKIPPED here, so the
   cursor is always at the next sibling when FN is called again. NODE
   ends :done, its :end fired for the taps."
  (%stn-require-open node 'child-nodes)
  (setf (stn-state node) :consuming)
  (let* ((src (stn-source node))
         (end-depth (%stn-end-depth node)))
    (loop
      (let ((ev (ss-next src)))
        (when (or (null ev) (eq (sev-kind ev) :end-document))
          (%ss-close node)
          (return))
        (ecase (sev-kind ev)
          (:start-document nil)
          (:end
           (unless (= (ss-depth src) end-depth)
             (error "stream desynchronised: end event at depth ~D inside ~A"
                    (ss-depth src) node))
           (let ((leaf (and (ss-default-text src) (%ss-default-leaf node))))
             (when leaf (funcall fn leaf)))
           (%ss-close node)
           (return))
          (:start
           (let ((child (%ss-element-node src node ev)))
             (funcall fn child)
             (unless (eq (stn-state child) :done)
               (stream-skip child))))
          ((:text :comment :pi)
           (let ((child (%ss-leaf src node ev)))
             (when child (funcall fn child))))
          (:error (error (sev-text ev))))))))

(defun stream-skip (node)
  "Drain NODE's remaining subtree without building anything — unless a
   tap is listening, in which case every node in it is built and
   announced (%SS-DRAIN). NODE ends :done, its :end fired."
  (when (member (stn-kind node) '(:element :document))
    (when (member (stn-state node) '(:open :consuming))
      (let ((src (stn-source node)))
        (if (%ss-taps src)
            (%ss-drain node)
            (let ((end-depth (%stn-end-depth node)))
              (loop
                (let ((ev (ss-next src)))
                  (when (or (null ev)
                            (eq (sev-kind ev) :end-document)
                            (and (eq (sev-kind ev) :end) (= (ss-depth src) end-depth)))
                    (return))))
              (%ss-close node)))))))

(defun stream-string-value (node)
  "The string value: a leaf's text; an element's or document's
   concatenated descendant text, read ONCE (through %SS-DRAIN, so the
   taps see the nodes and whitespace the strip decision drops is left
   out, as the stripped tree leaves it out) and cached — so a second
   STRING-VALUE answers the cache, while a second read of the CHILDREN
   is refused."
  (case (stn-kind node)
    ((:text :comment :processing-instruction) (%stn-text-string node))
    (t
     (let ((cached (stn-value node)))
       (cond
         ((stringp cached) cached)
         ((eq (stn-state node) :open)
          (setf (stn-state node) :consuming)
          (let ((out (make-string-output-stream)))
            (%ss-drain node out)
            (setf (stn-value node) (get-output-stream-string out))))
         ;; a degrade's snapshot answers for the subtree it took
         ((stream-snapshot-of node) (string-value (stream-snapshot-of node)))
         (t (error 'stream-navigation-error :node node :operation 'string-value)))))))

(defun stream-map-events (node fn)
  "Read NODE's subtree once as events, for a transducer (a copy into a
   result builder): FN is called with (:start child) on each descendant
   element's start — CHILD a stream-node carrying its name, attributes
   and declarations, which FN may inspect but not consume — with (:end
   child) on its end, and with (:text string), (:comment string),
   (:pi target data) for the leaves. NODE ends :done; the taps see every
   node's :start and :end as the events pass."
  (%stn-require-open node 'string-value)
  (setf (stn-state node) :consuming)
  (let* ((src (stn-source node))
         (end-depth (%stn-end-depth node))
         (open (list node)))
    (loop
      (let ((ev (ss-next src)))
        (when (or (null ev) (eq (sev-kind ev) :end-document))
          (return))
        (ecase (sev-kind ev)
          (:start-document nil)
          (:start
           (let ((child (%ss-element-node src (first open) ev)))
             ;; FN may inspect the child, not consume it: its subtree is
             ;; this transducer's to read
             (setf (stn-state child) :done)
             (push child open)
             (funcall fn :start child)))
          (:end
           (let ((leaf (and (ss-default-text src) (%ss-default-leaf (first open)))))
             (when leaf (funcall fn :text (stn-value leaf))))
           (when (= (ss-depth src) end-depth)
             (return))
           (let ((child (%ss-close (pop open))))
             (funcall fn :end child)))
          ((:text :comment :pi)
           (let ((leaf (%ss-leaf src (first open) ev)))
             (when leaf
               (ecase (sev-kind ev)
                 (:text (funcall fn :text (%stn-text-string leaf)))
                 (:comment (funcall fn :comment (%stn-text-string leaf)))
                 (:pi (funcall fn :pi (sev-local ev) (%stn-text-string leaf)))))))
          (:error (error (sev-text ev))))))
    (%ss-close node)))

;;; ------------------------------------------------------------------
;;; Opening and closing
;;; ------------------------------------------------------------------

(defun %stream-read-octets (input)
  (etypecase input
    (string (string-document-octets input))
    ((vector (unsigned-byte 8)) (coerce input 'octets))
    (pathname
     (with-open-file (in input :element-type '(unsigned-byte 8))
       (let ((buffer (make-array (file-length in) :element-type '(unsigned-byte 8))))
         (read-sequence buffer in)
         buffer)))))

(defun %stream-open-input (input location window-octets)
  "(values OCTETS WINDOW) for a stream of INPUT: a PATHNAME, or any input
   when WINDOW-OCTETS asks, is read through a bounded reader
   (OPEN-OCTET-WINDOW, refilled WINDOW-OCTETS or *STREAM-WINDOW-OCTETS* at
   a time) and OCTETS is its prepared head; a string or octet vector is
   already in memory, and is prepared whole (%PREPARE-DOCUMENT-OCTETS) with
   WINDOW NIL. Either way the octets pass through the door's own owners.
   docs/backlog/full-streaming.xhtml G1 (2026-10-21): until then every
   stream read its input whole, so memory was O(input) whatever streamed."
  (if (or window-octets (pathnamep input))
      (multiple-value-bind (window head)
          (open-octet-window (if (stringp input) (string-document-octets input) input)
                             :chunk (or window-octets *stream-window-octets*)
                             :source location)
        (values head window))
      (values (%prepare-document-octets (%stream-read-octets input) location) nil)))

(defun stream-source-document-octets (src)
  "The whole document SRC streams, prepared — what a snapshot of its
   document node re-parses. SRC's own octets when it was read whole; a
   bounded source holds only its head, so its input is read again, whole,
   here: the cost of the snapshot, a degrade that holds the document anyway,
   not of the stream. No *DTD-MODEL* records the second reading."
  (if (ss-window src)
      (let ((*dtd-model* nil))
        (%prepare-document-octets (%stream-read-octets (ss-input src)) (ss-location src)))
      (ss-octets src)))

(defun open-stream-document (input &key base-uri strip-decision name dtd-model window-octets)
  "Start streaming INPUT (a pathname, an octet vector or a string);
   return its DOCUMENT stream-node, :open. The scanner runs in a
   producer thread from here on; the first pull through any door starts
   consuming. Close with CLOSE-STREAM-DOCUMENT — always, under
   UNWIND-PROTECT, so an abandoned transform releases the producer
   rather than leaving it blocked on a full queue.

   A pathname is read through a BOUNDED window, as is any INPUT when
   WINDOW-OCTETS (the refill size) is given (%STREAM-OPEN-INPUT; G1,
   2026-10-21): memory then holds the prolog, the open elements' names and
   the longest token, not the document. A refusal the head does not reach
   (an encoding error deep in the input) arrives as the scan reaches it.

   An engine entry point (internal record of 2026-11-19): outside every engine scope it
   re-enters itself inside WITH-ENGINE-SCOPE."
  (enter-engine-scope open-stream-document
                      (open-stream-document input :base-uri base-uri :strip-decision strip-decision
                                                  :name name :dtd-model dtd-model
                                                  :window-octets window-octets))
  (let* ((base (or base-uri (and (pathnamep input) (namestring input))))
         ;; The DOCTYPE made whole at the door (dtd.lisp) HERE, where the
         ;; base is known: the producer's scaffold-parse sees octets only.
         ;; XML 1.1's NEL and LS line ends made LF here too
         ;; (%XML-1.1-LINE-ENDS), so the buffer the scanner indexes IS the
         ;; one the consumer holds: rewritten inside the producer's
         ;; SCAFFOLD-PARSE instead, every text run of such a document
         ;; arrived as a copied string rather than a slice (XML-TEXT-RUN's
         ;; EQ test) — the values right, the zero-copy path lost.
         (location (%dtd-source-path base))
         ;; Under DTD validation (DTD-MODEL), the rewrite records into the
         ;; model here and the scan in the producer's thread
         (window nil)
         (octets (let ((*dtd-model* (or dtd-model *dtd-model*)))
                   (multiple-value-bind (o w) (%stream-open-input input location window-octets)
                     (setf window w)
                     o)))
         (src (make-stream-source
               :window window
               :input input
               :mailbox (host:make-mailbox :name "stream-source")
               :slots (host:make-semaphore :count *stream-queue-capacity*)
               :name (or name (and (pathnamep input) (namestring input)))
               :strip-decision strip-decision
               :octets octets
               :location location))
         (doc (make-stream-node :source src :kind :document :depth 0
                                :ordinal (%ss-ordinal src)))
         (producer (make-instance (if dtd-model 'dtd-marking-producer 'stream-producer)
                                  :source src :octets octets :location location
                                  :window window)))
    (setf (ss-document src) doc)
    (when base-uri (setf (base-uri doc) base-uri))
    (%stream-prolog-unparsed-entities doc octets base)
    ;; The producer is another thread, where the caller's dynamic binding
    ;; of the undeclared-entity setting would not be seen: it is carried.
    ;; So is *TRUST-EXTERNAL* (internal record of 2026-10-29, 2026-10-29): bound NIL around the
    ;; open — the 4.0 default's door binds it so — it went unseen, and the
    ;; producer fetched the external entity the tree parse refuses.
    (let ((undeclared *undeclared-entities*) (strict *strict-readings*) (trust *trust-external*))
      (setf (ss-thread src)
            (host:make-thread (lambda ()
                                (let ((*undeclared-entities* undeclared)
                                      (*strict-readings* strict)
                                      (*trust-external* trust)
                                      ;; the validating scan's model
                                      ;; and marks, carried likewise
                                      (*dtd-model* dtd-model)
                                      (*dtd-mark-hook*
                                        (and dtd-model (lambda (mark) (%dmp-mark producer mark)))))
                                  (%stream-producer-main producer)))
                              :name "stream-source producer")))
    doc))

(defun close-stream-document (doc)
  "Stop the producer of DOC's source and reclaim its thread. Idempotent."
  (let ((src (stn-source doc)))
    (unless (ss-closed-p src)
      (setf (ss-closed-p src) t)
      ;; A producer blocked on a full queue wakes in %SP-FLUSH, sees the
      ;; flag and unwinds; one signal per possible waiter is plenty.
      (host:signal-semaphore (ss-slots src) (+ 2 *stream-queue-capacity*))
      (let ((thread (ss-thread src)))
        (when (and thread (host:thread-alive-p thread))
          (host:join-thread thread :default nil :timeout 10))))
    (setf (stn-state doc) :done)
    nil))

(defmacro with-stream-document ((var input &rest keys) &body body)
  "OPEN-STREAM-DOCUMENT bound to VAR around BODY, closed on exit."
  `(let ((,var (open-stream-document ,input ,@keys)))
     (unwind-protect (progn ,@body)
       (close-stream-document ,var))))
