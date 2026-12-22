;;;; http2/test/h8.lisp — H8: ONE STREAM'S STATES (RFC 9113 §5.1) as a
;;;; statechart, and the census of the one judgment it makes (internal record of 2026-12-19).
;;;;
;;;; data/http2-stream-states.scxml is the chart, written from RFC 9113
;;;; §5.1's own text, never from this code (decisions 927-929); the engine
;;;; runs it (scxml/). H8 holds the chart to the tracked RFC — every quote
;;;; found in the paragraph its pn names, every arrow of Figure 2 replayed —
;;;; proves the judgment's domain closed (the frame types mined from RFC 9113
;;;; §6 itself, each cell reaching a chart outcome), then arbitrates our
;;;; server (connection.lisp) and client (client.lisp) against it cell by
;;;; cell: a stream brought, through the endpoint's own surface, to each of
;;;; §5.1's states it can reach; one frame of each type (and one unknown)
;;;; sent at it, END_STREAM both ways where the type bears it; what the
;;;; endpoint did, read off its wire output and its stream, against what the
;;;; chart permits there. What the endpoint SENDS is held to the chart too:
;;;; each frame it writes on the stream is a send event, and one the chart
;;;; forbids is a divergence. A divergence is DECLARED (+H8-DECLARED+) with
;;;; its class (decision of 2026-11-25's three: missing information, a misreading of
;;;; the RFC or the chart, a program flaw) on a double ratchet: an undeclared
;;;; one fails, and so does a declared one that has stopped diverging.
;;;; Checking is falsification, never proof: an agreeing cell shows the
;;;; endpoint did not contradict the chart there, nothing more.
;;;; docs/census-targets/http2-stream-states.md is the census's target.

(in-package #:cl-selvedge-http2-test)

(defvar *stream-chart* nil
  "The chart while H8 runs, read once per run (STREAM-CHART).")

(defun stream-chart ()
  "data/http2-stream-states.scxml, read by the engine's SCXML reader."
  (or *stream-chart*
      (setf *stream-chart*
            (scxml:read-scxml-file (merge-pathnames "data/http2-stream-states.scxml"
                                                    (asdf:system-source-directory :cl-xml-vocabularies))))))

(defparameter +outcomes+
  '("conn-error-PROTOCOL_ERROR" "stream-error-STREAM_CLOSED"
    "closed-discretion" "send-forbidden" "send-invalid" "refused" "id-exhausted")
  "The chart's outcome states: a frame's consequence other than a state of
§5.1, each a state with no way out.")

(defun outcome-p (state)
  (and (stringp state) (member state +outcomes+ :test #'string=) t))

(defun chart-walk (events)
  "EVENTS sent in turn to a new session of the chart, each run to idle.
(values END TRAIL): END the atomic state it ends in, or (:HOLE EVENT STATE)
when an event finds no transition enabled there (SCXML 1.0 Appendix D's
selectTransitions, nothing taken) — the chart silent where the census needs
an answer; TRAIL each step's (STATE-BEFORE EVENT STATE-AFTER). An outcome
ends the walk: the events after it (a frame's END_STREAM) are not sent."
  (let* ((host (sc:make-statechart-host))
         (session (scxml:start-scxml host (stream-chart)))
         (trail '()))
    (sc:run-until-idle host)
    (flet ((here () (car (last (sc:session-active-ids session)))))
      (dolist (event events (values (here) (nreverse trail)))
        (when (outcome-p (here))
          (return (values (here) (nreverse trail))))
        (unless (let ((sc:*session* session))
                  (sc:select-transitions session (sc:make-event event :type "external")))
          (return (values (list :hole event (here)) (nreverse trail))))
        (let ((before (here)))
          (scxml:send-event session event)
          (sc:run-until-idle host)
          (push (list before event (here)) trail))))))

;;; ── The chart against the tracked RFC ──────────────────────────────

(defun rfc-9113 ()
  (selvedge-quic-test::spec-document 9113))

(defun normalise-space (text)
  "TEXT with each run of white space one space, trimmed (XPath's normalize-space)."
  (string-trim " " (cl-ppcre:regex-replace-all "\\s+" text " ")))

(defun chart-citations (&optional (document (nav-parse-file "data/http2-stream-states.scxml")))
  "Every element of the chart (DOCUMENT, parsed) that cites the RFC: (NAME
WHERE PN QUOTE FIGURE), WHERE its event or id, FIGURE \"2\" when Figure 2
draws it."
  (let ((rows (xpath "//*[@*:cite] ! string-join((local-name(), (@event, @id, '')[1], @*:cite, @*:quote, (@*:figure, '')[1]), '|')"
                     document)))
    (mapcar (lambda (row) (uiop:split-string row :separator "|")) (if (listp rows) rows (list rows)))))

(defun nav-parse-file (relative)
  "RELATIVE, a file of the tree, parsed by the engine."
  (cl-xml-vocabularies/dom:parse-xml
   (coerce (uiop:read-file-string (merge-pathnames relative (asdf:system-source-directory :cl-xml-vocabularies))
                                  :external-format :utf-8)
           '(simple-array character (*)))))

(defun rfc-paragraph (pn)
  "The text of RFC 9113's element whose pn is PN, white space normalised;
NIL when there is none."
  (let ((text (xpath (format nil "string((//*[@pn = ~a])[1])" (xpath-string pn)) (rfc-9113))))
    (and (stringp text) (plusp (length text)) (normalise-space text))))

(defun check-chart-quotes ()
  "Each quote the chart carries is in the paragraph its h2:cite names, in
the tracked RFC 9113 (src/net/quic/specs/rfc9113.xml)."
  (let ((citations (chart-citations)))
    (check "the chart cites the RFC at least 60 times (a mining floor)" t (>= (length citations) 60))
    (dolist (c citations)
      (destructuring-bind (name where pn quote &rest figure) c
        (declare (ignore figure))
        (let ((paragraph (rfc-paragraph pn)))
          (check (format nil "~a ~a: ~a's quote is in RFC 9113" name where pn)
                 t (and paragraph (search (normalise-space quote) paragraph) t)))))))

(defparameter +figure-2+
  '((("role.server.own" "promise.send") "reserved-local" "idle -send PP-> reserved (local)")
    (("role.client.peer" "promise.recv") "reserved-remote" "idle -recv PP-> reserved (remote)")
    (("role.client.own" "send.HEADERS") "open" "idle -send H-> open")
    (("role.server.peer" "recv.HEADERS") "open" "idle -recv H-> open")
    (("role.server.own" "promise.send" "send.HEADERS") "half-closed-remote" "reserved (local) -send H-> half-closed (remote)")
    (("role.server.own" "promise.send" "send.RST_STREAM") "closed-rst-sent" "reserved (local) -send R-> closed")
    (("role.server.own" "promise.send" "recv.RST_STREAM") "closed-rst-received" "reserved (local) -recv R-> closed")
    (("role.client.peer" "promise.recv" "recv.HEADERS") "half-closed-local" "reserved (remote) -recv H-> half-closed (local)")
    (("role.client.peer" "promise.recv" "send.RST_STREAM") "closed-rst-sent" "reserved (remote) -send R-> closed")
    (("role.client.peer" "promise.recv" "recv.RST_STREAM") "closed-rst-received" "reserved (remote) -recv R-> closed")
    (("role.server.peer" "recv.HEADERS" "recv.ES") "half-closed-remote" "open -recv ES-> half-closed (remote)")
    (("role.client.own" "send.HEADERS" "send.ES") "half-closed-local" "open -send ES-> half-closed (local)")
    (("role.server.peer" "recv.HEADERS" "send.RST_STREAM") "closed-rst-sent" "open -send R-> closed")
    (("role.server.peer" "recv.HEADERS" "recv.RST_STREAM") "closed-rst-received" "open -recv R-> closed")
    (("role.server.peer" "recv.HEADERS" "recv.ES" "send.ES") "closed-es" "half-closed (remote) -send ES-> closed")
    (("role.server.peer" "recv.HEADERS" "recv.ES" "send.RST_STREAM") "closed-rst-sent" "half-closed (remote) -send R-> closed")
    (("role.server.peer" "recv.HEADERS" "recv.ES" "recv.RST_STREAM") "closed-rst-received" "half-closed (remote) -recv R-> closed")
    (("role.client.own" "send.HEADERS" "send.ES" "recv.ES") "closed-es" "half-closed (local) -recv ES-> closed")
    (("role.client.own" "send.HEADERS" "send.ES" "send.RST_STREAM") "closed-rst-sent" "half-closed (local) -send R-> closed")
    (("role.client.own" "send.HEADERS" "send.ES" "recv.RST_STREAM") "closed-rst-received" "half-closed (local) -recv R-> closed"))
  "Figure 2 of RFC 9113 §5.1, each labelled arrow (a label with a slash is
an arrow per label): the events from idle that take it, and its target.")

(defun check-figure-2 ()
  "Each of Figure 2's labelled arrows replays in the engine to its drawn
target, and the chart marks exactly as many transitions h2:figure=\"2\"."
  (dolist (arrow +figure-2+)
    (destructuring-bind (events target label) arrow
      (check (format nil "Figure 2: ~a" label) target (chart-walk events))))
  (check "the chart's transitions marked as Figure 2's are as many as its labelled arrows"
         (length +figure-2+)
         (count-if (lambda (c) (and (string= (first c) "transition") (equal (fifth c) "2"))) (chart-citations))))

;;; ── The judgment's domain, closed ──────────────────────────────────

(defparameter +contexts+
  '(("idle-client-own" "role.client.own")
    ("idle-client-peer" "role.client.peer")
    ("idle-server-own" "role.server.own")
    ("idle-server-peer" "role.server.peer")
    ("reserved-local" "role.server.own" "promise.send")
    ("reserved-remote" "role.client.peer" "promise.recv")
    ("open" "role.server.peer" "recv.HEADERS")
    ("half-closed-local" "role.client.own" "send.HEADERS" "send.ES")
    ("half-closed-remote" "role.server.peer" "recv.HEADERS" "recv.ES")
    ("closed-es" "role.server.peer" "recv.HEADERS" "recv.ES" "send.HEADERS" "send.ES")
    ("closed-rst-sent" "role.server.peer" "recv.HEADERS" "send.RST_STREAM")
    ("closed-rst-received" "role.server.peer" "recv.HEADERS" "recv.RST_STREAM")
    ("closed-skipped" "role.server.peer" "skip"))
  "§5.1's state contexts and a path of events from unbound to each: idle by
role and initiator (§5.1-7.2.3.1, §5.1-7.2.4), closed by how it was entered
(§5.1-7.14.2, §5.1-7.14.4, §5.1-7.14.5, §5.1-7.2.3.5) — the distinctions
the text's judgment depends on.")

(defun section-6-types ()
  "RFC 9113 §6's frame types, mined from the tracked RFC: its subsections'
names; and those of them that define END_STREAM. (values TYPES ES-TYPES)."
  (flet ((strings (x) (if (listp x) x (list x))))
    (values (strings (xpath "//section[@pn = 'section-6']/section/name ! normalize-space()" (rfc-9113)))
            (strings (xpath "//section[@pn = 'section-6']/section[.//dt[starts-with(normalize-space(.), 'END_STREAM')]]/name ! normalize-space()"
                            (rfc-9113))))))

(defun census-cells ()
  "Every cell of the judgment's domain: a plist (:CONTEXT :DIRECTION :TYPE
:ES :EXPECTED), EXPECTED the chart's answer (CHART-WALK of the context's path
and the frame's events). The frames: §6's types and UNKNOWN, END_STREAM
both ways on those §6 gives it, sent and received; then a PUSH_PROMISE
promising this stream, sent and received (:TYPE \"PROMISED\"); then the
named resource bounds (:TYPE \"BOUND\")."
  (multiple-value-bind (types es-types) (section-6-types)
    (append
     (loop for (context . path) in +contexts+
           append (loop for direction in '("recv" "send")
                        append (loop for type in (append types '("UNKNOWN"))
                                     append (loop for es in (if (member type es-types :test #'string=) '(nil t) '(nil))
                                                  collect (list :context context :direction direction :type type :es es
                                                                :expected (chart-walk
                                                                           (append path
                                                                                   (list (format nil "~a.~a" direction type))
                                                                                   (and es (list (format nil "~a.ES" direction))))))))))
     (loop for (context . path) in +contexts+
           append (loop for direction in '("recv" "send")
                        collect (list :context context :direction direction :type "PROMISED" :es nil
                                      :expected (chart-walk (append path (list (format nil "promise.~a" direction)))))))
     (loop for (context event) in '(("idle-server-peer" "recv.HEADERS.atlimit")
                                     ("idle-client-own" "send.HEADERS.exhausted")
                                     ("idle-server-own" "send.HEADERS.exhausted"))
           collect (list :context context :direction (subseq event 0 4) :type "BOUND" :es nil :event event
                         :expected (chart-walk (append (cdr (assoc context +contexts+ :test #'string=)) (list event))))))))

(defun check-closure ()
  "The domain is closed and the chart answers every cell of it: §6 names
ten types, DATA and HEADERS bear END_STREAM; each context's path reaches
its context; 13 x 13 x 2 + 13 x 2 cells and 3 bounds; no cell a hole;
every outcome state of the chart reached by some cell."
  (multiple-value-bind (types es-types) (section-6-types)
    (check "RFC 9113 §6's frame types, mined" '("DATA" "HEADERS" "PRIORITY" "RST_STREAM" "SETTINGS" "PUSH_PROMISE"
                                                "PING" "GOAWAY" "WINDOW_UPDATE" "CONTINUATION")
           types)
    (check "the types §6 gives END_STREAM, mined" '("DATA" "HEADERS") es-types))
  (dolist (context +contexts+)
    (check (format nil "the path to ~a reaches it" (first context)) (first context) (chart-walk (rest context))))
  (let ((cells (census-cells)))
    (check "cells: 13 contexts x 13 frames x 2 directions + 13 x 2 promised + 3 bounds" 367 (length cells))
    (check "no cell is a hole in the chart" '()
           (loop for c in cells when (consp (getf c :expected)) collect c))
    (check "every outcome state is some cell's answer" '()
           (remove-if (lambda (o) (find o cells :key (lambda (c) (getf c :expected)) :test #'equal)) +outcomes+))
    cells))

(defun raw-frame (code flags stream payload)
  "A frame of type CODE, FLAGS, on STREAM, PAYLOAD its payload, written
octet by octet (RFC 9113 §4.1): for a type ENCODE-HTTP2-FRAME's layouts fix
to stream 0, or one no layout knows."
  (octets (selvedge-quic:integer-octets (length payload) 3) code flags
          (selvedge-quic:integer-octets stream 4) payload))

(defun probe-frame (type id es block &key (promised 2) (dependency 0))
  "One frame of TYPE (a §6 name, or \"UNKNOWN\": type 0xfa) on stream ID,
as a list for ENCODE-HTTP2-FRAME or as octets; END_STREAM set when ES (DATA
and HEADERS); BLOCK the field block a HEADERS, PUSH_PROMISE or CONTINUATION
carries; PROMISED a PUSH_PROMISE's Promised Stream ID; DEPENDENCY a
PRIORITY's."
  (cond ((string= type "DATA") (list :data :stream-identifier id :data (octets 1 2 3) :end_stream-flag (if es 1 0)))
        ((string= type "HEADERS") (list :headers :stream-identifier id :end_stream-flag (if es 1 0) :end_headers-flag 1
                                        :field-block-fragment block))
        ((string= type "PRIORITY") (list :priority :stream-identifier id :exclusive 0 :stream-dependency dependency :weight 15))
        ((string= type "RST_STREAM") (list :rst-stream :stream-identifier id :error-code 8))
        ((string= type "SETTINGS") (raw-frame #x04 0 id (octets)))
        ((string= type "PUSH_PROMISE") (list :push-promise :stream-identifier id :end_headers-flag 1
                                             :promised-stream-id promised :field-block-fragment block))
        ((string= type "PING") (raw-frame #x06 0 id (octets 0 0 0 0 0 0 0 0)))
        ((string= type "GOAWAY") (raw-frame #x07 0 id (octets 0 0 0 0 0 0 0 0)))
        ((string= type "WINDOW_UPDATE") (list :window-update :stream-identifier id :window-size-increment 1))
        ((string= type "CONTINUATION") (list :continuation :stream-identifier id :end_headers-flag 1 :field-block-fragment block))
        ((string= type "UNKNOWN") (raw-frame #xfa 0 id (octets 0 0 0 0)))
        (t (error "No frame type ~s." type))))

(defun frame-octets (frame)
  (if (listp frame) (apply #'encode-http2-frame frame) frame))

(defun wire-frames (octets)
  "What an endpoint wrote, each frame (TYPE STREAM ERROR-NAME END-STREAM),
TYPE a keyword (NIL unknown), ERROR-NAME a RST_STREAM's or GOAWAY's."
  (let ((at 0) (frames '()))
    (loop
      (multiple-value-bind (frame next) (decode-http2-frame octets :start at :max-frame-size 16777215)
        (unless frame (return (nreverse frames)))
        (setf at next)
        (let ((f (cddr frame)))
          (push (list (second frame) (getf f :stream-identifier)
                      (car (rassoc (getf f :error-code) +http2-errors+))
                      (eql (getf f :end_stream-flag) 1))
                frames))))))

(defun send-events (frames id)
  "The chart's send events FRAMES (WIRE-FRAMES) make on stream ID."
  (loop for (type stream nil es) in frames
        when (eql stream id)
          append (cons (format nil "send.~a" (substitute #\_ #\- (string-upcase (symbol-name type))))
                       (and es (list "send.ES")))))

(defun wire-outcome (frames id)
  "What FRAMES say became of the frame sent on stream ID: (:CONN NAME) for a
GOAWAY, (:STREAM NAME) for a RST_STREAM on ID, else NIL."
  (let ((goaway (find :goaway frames :key #'first))
        (reset (find-if (lambda (f) (and (eq (first f) :rst-stream) (eql (second f) id))) frames)))
    (cond (goaway (list :conn (third goaway)))
          (reset (list :stream (third reset))))))

(defun permitted (expected context)
  "What the chart's answer EXPECTED permits an endpoint to do, observed as
(:STATE S), (:CONN NAME) or (:STREAM NAME); CONTEXT the state the frame came
in. closed-discretion: discarded (still CONTEXT), or a connection error
STREAM_CLOSED (§5.1-7.14.3), or PROTOCOL_ERROR after a signal
(§5.1-7.14.6); refused: §5.1.2-3's two codes."
  (cond ((equal expected "conn-error-PROTOCOL_ERROR") '((:conn "PROTOCOL_ERROR")))
        ((equal expected "stream-error-STREAM_CLOSED") '((:stream "STREAM_CLOSED")))
        ((equal expected "closed-discretion")
         (list (list :state context) '(:conn "STREAM_CLOSED") '(:conn "PROTOCOL_ERROR")))
        ((equal expected "refused") '((:stream "REFUSED_STREAM") (:stream "PROTOCOL_ERROR")))
        (t (list (list :state expected)))))

(defparameter +server-contexts+
  '("idle-server-peer" "idle-server-own" "open" "half-closed-remote" "closed-es" "closed-rst-sent"
    "closed-rst-received" "closed-skipped")
  "The contexts a server reaches for a stream: never reserved (it does not
push) nor half-closed (local) (it answers a request only once it is whole),
nor a client's idle.")

(defun server-context (connection id)
  "Stream ID's state as the server holds it, named as the chart's."
  (let ((stream (selvedge-http2::find-stream connection id)))
    (if (null stream)
        (cond ((not (selvedge-http2::idle-p connection id)) "closed-skipped")
              ((oddp id) "idle-server-peer")
              (t "idle-server-own"))
        (ecase (selvedge-http2::h2-stream-state stream)
          (:open "open")
          (:half-closed-remote "half-closed-remote")
          (:half-closed-local "half-closed-local")
          (:closed (case (selvedge-http2::h2-stream-reset stream)
                     (:sent "closed-rst-sent")
                     (:received "closed-rst-received")
                     (t "closed-es")))))))

(defun server-at (context &key (settings nil settings-p))
  "A server's connection (STARTED) with stream 1 open, a carrier, and stream
ID in CONTEXT, reached through the server's own surface: 5, or 6 for its
own idle stream. (values PEER ID)."
  (let ((peer (if settings-p (started :settings settings) (started)))
        (id (if (string= context "idle-server-own") 6 5)))
    (flet ((headers (stream es &rest fields)
             (list :headers :stream-identifier stream :end_stream-flag (if es 1 0) :end_headers-flag 1
                   :field-block-fragment (apply #'request-block peer fields))))
      (exchange peer (headers 1 nil ":path" "/carrier"))
      (cond ((member context '("idle-server-peer" "idle-server-own") :test #'string=))
            ((string= context "open") (exchange peer (headers 5 nil ":path" "/")))
            ;; the answer, larger than the window, keeps it half-closed (remote)
            ((string= context "half-closed-remote") (exchange peer (headers 5 t ":path" "/big")))
            ((string= context "closed-es") (exchange peer (headers 5 t ":path" "/")))
            ;; a field name in upper case: the stream error PROTOCOL_ERROR (RFC 9113 §8.2.1)
            ((string= context "closed-rst-sent") (exchange peer (headers 5 nil ":path" "/" "X-Upper" "1")))
            ((string= context "closed-rst-received")
             (exchange peer (headers 5 nil ":path" "/") (list :rst-stream :stream-identifier 5 :error-code 8)))
            ((string= context "closed-skipped") (exchange peer (headers 7 nil ":path" "/")))
            (t (error "A server does not reach ~a." context)))
      (values peer id))))

(defun server-probe (context frame-for &key (settings nil settings-p))
  "A server brought to CONTEXT, then the frame FRAME-FOR makes of (PEER ID
BLOCK) sent at it. (values OBSERVED FRAMES ID), OBSERVED (:CONN NAME),
(:STREAM NAME) or (:STATE S); FRAMES what the server wrote back."
  (multiple-value-bind (peer id) (if settings-p (server-at context :settings settings) (server-at context))
    (let* ((connection (peer-connection peer))
           (block (if (member context '("idle-server-peer" "idle-server-own" "closed-skipped") :test #'string=)
                      (request-block peer ":path" "/")
                      (hpack-encode (peer-encoder peer) '(("x-trailer" . "1")))))
           (frame (funcall frame-for peer id block)))
      (http2-receive connection (frame-octets frame))
      (let ((frames (wire-frames (take-output connection))))
        (values (or (wire-outcome frames id) (list :state (server-context connection id))) frames id)))))

(defparameter +client-contexts+
  '("idle-client-own" "idle-client-peer" "open" "half-closed-local" "half-closed-remote" "closed-es"
    "closed-rst-sent" "closed-rst-received")
  "The contexts a client reaches for a stream: never reserved (it refuses
push in its first SETTINGS), nor a server's idle; never skipped (it opens
its streams in order).")

(defun client-class (state)
  "What a client's stream shows of a chart state: it keeps no state of §5.1,
only whether the server has ended its side (DONE) — a lossy observation.
:IDLE, :LIVE or :ENDED."
  (cond ((member state '("idle-client-own" "idle-client-peer") :test #'string=) :idle)
        ((member state '("open" "half-closed-local" "reserved-remote") :test #'string=) :live)
        (t :ended)))

(defun client-observed-class (client id)
  "CLIENT-CLASS's view of what CLIENT holds for stream ID."
  (let ((stream (gethash id (selvedge-http2::http2-client-streams client))))
    (cond ((null stream) :idle)
          ((selvedge-http2::client-stream-done stream) :ended)
          (t :live))))

(defun client-at (context)
  "A client that has sent its preface and a request on stream 1 (a carrier),
with stream ID in CONTEXT, reached through the client's own surface and a
server's frames: 3, or 4 for the server's idle stream. (values CLIENT
ENCODER ID), ENCODER the server's HPACK context."
  (let ((client (make-http2-client))
        (encoder (make-hpack-context))
        (id (if (string= context "idle-client-peer") 4 3))
        (body (make-array 70000 :element-type '(unsigned-byte 8) :initial-element 7)))
    (flet ((serve (&rest frames)
             (http2-client-receive client (apply #'octets (mapcar #'frame-octets frames))))
           (response (stream es)
             (list :headers :stream-identifier stream :end_stream-flag (if es 1 0) :end_headers-flag 1
                   :field-block-fragment (hpack-encode encoder '((":status" . "200"))))))
      (serve (list :settings :setting '()))
      (http2-request client "GET" "/carrier" "test")
      (cond ((member context '("idle-client-own" "idle-client-peer") :test #'string=))
            ;; a body past the server's window keeps it open
            ((string= context "open") (http2-request client "POST" "/" "test" :body body))
            ((string= context "half-closed-local") (http2-request client "GET" "/" "test"))
            ((string= context "half-closed-remote")
             (http2-request client "POST" "/" "test" :body body)
             (serve (response 3 t)))
            ((string= context "closed-es")
             (http2-request client "GET" "/" "test")
             (serve (response 3 t)))
            ;; a WINDOW_UPDATE of 0: the stream error PROTOCOL_ERROR (RFC 9113 §6.9),
            ;; while its body is still to send; then the connection's window
            ;; opened, so a stream window the probe opens would let DATA go
            ((string= context "closed-rst-sent")
             (http2-request client "POST" "/" "test" :body body)
             (serve (list :window-update :stream-identifier 3 :window-size-increment 0))
             (serve (list :window-update :stream-identifier 0 :window-size-increment 100000)))
            ((string= context "closed-rst-received")
             (http2-request client "GET" "/" "test")
             (serve (list :rst-stream :stream-identifier 3 :error-code 8)))
            (t (error "A client does not reach ~a." context)))
      (client-take-output client)
      (values client encoder id))))

(defun client-probe (context frame-for)
  "A client brought to CONTEXT, then the frame FRAME-FOR makes of (ENCODER ID
BLOCK) sent at it. (values OBSERVED FRAMES ID), OBSERVED (:CONN NAME),
(:STREAM NAME) or (:STATE CLASS) (CLIENT-CLASS), CLASS :ENDED-CHANGED when
the server had ended the stream and the frame still changed the response
its caller reads (its body or trailers): not discarded, which is what §5.1
permits on a closed stream (§5.1-7.14.5, §5.1-7.14.6)."
  (multiple-value-bind (client encoder id) (client-at context)
    (let* ((responded (member context '("half-closed-remote" "closed-es") :test #'string=))
           (block (hpack-encode encoder (if responded '(("x-trailer" . "1")) '((":status" . "200")))))
           (frame (funcall frame-for encoder id block)))
      ;; both readers: HTTP2-MESSAGE has the trailers, HTTP2-RESPONSE the body
      ;; even before any response's fields have come
      (flet ((response () (list (multiple-value-list (http2-message client id))
                                (multiple-value-list (http2-response client id)))))
        (let ((before (response))
              (ended-before (eq (client-observed-class client id) :ended)))
          (http2-client-receive client (frame-octets frame))
          (let* ((frames (wire-frames (client-take-output client)))
                 (class (client-observed-class client id))
                 (class (if (and ended-before (eq class :ended) (not (equalp before (response))))
                            :ended-changed
                            class)))
            (values (or (wire-outcome frames id) (list :state class)) frames id)))))))

(defun probe (endpoint context type es)
  "ENDPOINT (:SERVER or :CLIENT) brought to CONTEXT and sent one frame: TYPE
a §6 name or UNKNOWN (END_STREAM when ES); PROMISED, a PUSH_PROMISE on the
carrier, stream 1, promising this stream; BOUND, a HEADERS past the
server's concurrency limit of 1 (the carrier holds it); PRIORITY-SELF, a
PRIORITY making the stream depend on itself (a value of PRIORITY's, not a
type: RFC 9113 §5.3.1). (values OBSERVED FRAMES ID)."
  (flet ((frame-for (writer id block)
           (declare (ignore writer))
           (cond ((string= type "PROMISED") (probe-frame "PUSH_PROMISE" 1 nil block :promised id))
                 ((string= type "BOUND") (probe-frame "HEADERS" id nil block))
                 ((string= type "PRIORITY-SELF") (probe-frame "PRIORITY" id nil block :dependency id))
                 (t (probe-frame type id es block)))))
    (cond ((eq endpoint :client) (client-probe context #'frame-for))
          ((string= type "BOUND")
           (server-probe context #'frame-for :settings '(("SETTINGS_MAX_CONCURRENT_STREAMS" . 1))))
          (t (server-probe context #'frame-for)))))

(defun probe-events (type es)
  "The chart's events for the frame PROBE sends of TYPE."
  (cond ((string= type "PROMISED") (list "promise.recv"))
        ((string= type "BOUND") (list "recv.HEADERS.atlimit"))
        ((string= type "PRIORITY-SELF") (list "recv.PRIORITY"))
        (t (cons (format nil "recv.~a" type) (and es (list "recv.ES"))))))

(defun arbitrate (endpoint)
  "Every received cell ENDPOINT can be brought to, and PRIORITY-SELF in each
of its contexts: a plist each (:ENDPOINT :CONTEXT :TYPE :ES :EXPECTED
:OBSERVED :AGREE :SENT). AGREE when what it did is one the chart permits
(for the client, as CLIENT-CLASS sees states); SENT, when it agreed and the
chart left the stream in a state, the first frame it then wrote on the
stream that the chart forbids, as (STATE EVENT OUTCOME) — the send half of
the judgment, read off what it does."
  (let ((contexts (if (eq endpoint :server) +server-contexts+ +client-contexts+))
        (cells (append (remove "recv" (census-cells) :key (lambda (c) (getf c :direction)) :test-not #'string=)
                       (loop for (context . path) in +contexts+
                             collect (list :context context :type "PRIORITY-SELF" :es nil
                                           :expected (chart-walk (append path (list "recv.PRIORITY")))))))
        (rows '()))
    (dolist (cell cells (nreverse rows))
      (destructuring-bind (&key context type es expected &allow-other-keys) cell
        (when (and (member context contexts :test #'string=)
                   (or (string/= type "BOUND") (eq endpoint :server)))
          (multiple-value-bind (observed frames id) (probe endpoint context type es)
            ;; the endpoint answers inside the same exchange, so the state it is
            ;; seen in is the chart's after the frame AND what it then wrote on
            ;; the stream; a write the chart forbids is the send half's divergence
            (let* ((sends (if (outcome-p expected) '() (send-events frames id)))
                   (trail (nth-value 1 (chart-walk (append (rest (assoc context +contexts+ :test #'string=))
                                                           (probe-events type es) sends))))
                   (sent (find-if (lambda (step) (member (third step) '("send-forbidden" "send-invalid") :test #'equal))
                                  (last trail (length sends))))
                   (settled (cond ((outcome-p expected) expected)
                                  (sent (first sent))
                                  ((null sends) expected)
                                  (t (third (car (last trail))))))
                   ;; the client's view is CLIENT-CLASS's; a response it reads may
                   ;; change only when the chart moves the stream on
                   (allowed (loop for p in (permitted settled context)
                                  if (not (and (eq endpoint :client) (eq (first p) :state)))
                                    collect p
                                  else
                                    collect (list :state (client-class (second p)))
                                    and when (and (string/= (second p) context) (eq (client-class (second p)) :ended))
                                          collect '(:state :ended-changed)))
                   (agree (and (member observed allowed :test #'equal) (not sent) t)))
              (push (list :endpoint endpoint :context context :type type :es es :expected expected
                          :observed observed :agree agree :sent sent)
                    rows))))))))

(defun write-census-table (path)
  "The census as a table at PATH (internal record of 2026-12-19's tables): first every cell of
the domain and the chart's answer (CENSUS-CELLS), then every cell the
server and the client were arbitrated on (ARBITRATE), tab-separated, one a
line, in a fixed order."
  (let ((*stream-chart* nil) (*print-pretty* nil))
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (format out "leg	context	direction	type	es	expected	observed	verdict	sent~%")
      (dolist (c (census-cells))
        (format out "chart	~a	~a	~a	~:[-~;ES~]	~a	-	-	-~%"
                (getf c :context) (getf c :direction) (or (getf c :event) (getf c :type)) (getf c :es) (getf c :expected)))
      (dolist (endpoint '(:server :client))
        (dolist (r (arbitrate endpoint))
          (format out "~(~a~)	~a	recv	~a	~:[-~;ES~]	~a	~s	~:[diverge~;agree~]	~:[-~;~:*~s~]~%"
                  endpoint (getf r :context) (getf r :type) (getf r :es) (getf r :expected)
                  (getf r :observed) (getf r :agree) (getf r :sent)))))
    path))

(defparameter +h8-declared+
  '((:finding "F1" :class :missing-information :endpoint :server
     :contexts ("open" "half-closed-remote" "closed-rst-sent") :types ("SETTINGS" "PING" "GOAWAY")
     :observed (:conn "PROTOCOL_ERROR")
     :warrant "§6.5-7, §6.7-8, §6.8-11: a SETTINGS, PING or GOAWAY frame on a stream other than 0 is a connection error PROTOCOL_ERROR, which §5.1's open and closed paragraphs do not carry")
    (:finding "F1" :class :missing-information :endpoint :client
     :contexts ("open" "half-closed-local" "half-closed-remote" "closed-rst-sent") :types ("SETTINGS" "PING" "GOAWAY")
     :observed (:conn "PROTOCOL_ERROR")
     :warrant "§6.5-7, §6.7-8, §6.8-11, as for the server")
    (:finding "F2" :class :missing-information :endpoint :server
     :contexts ("open" "half-closed-remote" "closed-rst-sent") :types ("CONTINUATION")
     :observed (:conn "PROTOCOL_ERROR")
     :warrant "§6.10-8: a CONTINUATION frame not preceded by a HEADERS, PUSH_PROMISE or CONTINUATION frame without END_HEADERS is a connection error PROTOCOL_ERROR; §5.1-4 reads CONTINUATION only as part of the frame it follows")
    (:finding "F2" :class :missing-information :endpoint :client
     :contexts ("open" "half-closed-local" "half-closed-remote" "closed-rst-sent") :types ("CONTINUATION")
     :observed (:conn "PROTOCOL_ERROR")
     :warrant "§6.10-8, as for the server")
    (:finding "F3" :class :missing-information :endpoint :server
     :contexts ("open" "half-closed-remote" "closed-rst-sent") :types ("PUSH_PROMISE")
     :observed (:conn "PROTOCOL_ERROR")
     :warrant "§8.4-10: servers MUST treat the receipt of a PUSH_PROMISE frame as a connection error of type PROTOCOL_ERROR")
    (:finding "F3" :class :missing-information :endpoint :client
     :contexts ("open" "half-closed-local" "half-closed-remote" "closed-rst-sent")
     :types ("PUSH_PROMISE")
     :observed (:conn "PROTOCOL_ERROR")
     :warrant "§6.5.2-2.4: a client that set SETTINGS_ENABLE_PUSH to 0 (this one does, in its first SETTINGS) MUST treat a PUSH_PROMISE as a connection error PROTOCOL_ERROR")
    (:finding "F3" :class :missing-information :endpoint :client
     :contexts ("idle-client-peer") :types ("PROMISED")
     :observed (:conn "PROTOCOL_ERROR")
     :warrant "§6.5.2-2.4, as above: the promise that would reserve the idle stream is itself refused")
    (:finding "F4" :class :missing-information :endpoint :server
     :contexts ("open") :types ("HEADERS") :es nil
     :observed (:stream "PROTOCOL_ERROR")
     :warrant "§8.1-9: a HEADERS frame without END_STREAM after the one that opened a request makes it malformed, a stream error PROTOCOL_ERROR (§8.1.1); §5.1's open state permits any frame")
    (:finding "F5" :class :rfc-tension :endpoint :server
     :contexts ("closed-rst-received" "closed-skipped") :types ("DATA")
     :observed (:stream "STREAM_CLOSED")
     :warrant "§6.1-10 (DATA on a stream not open or half-closed (local): the stream error STREAM_CLOSED) against §5.1-7.14.3 (only PRIORITY may be sent on a closed stream; a frame received there MAY be a connection error STREAM_CLOSED): the RFC requires a RST_STREAM that §5.1 forbids sending")
    (:finding "F6" :class :program-flaw :endpoint :server
     :contexts ("closed-rst-received") :types ("HEADERS")
     :warrant "FRAME-ON-ENDED-STREAM answers HEADERS on a stream the peer reset with a stream error STREAM_CLOSED, a RST_STREAM on a closed stream that §5.1-7.14.3 forbids and no §6 sentence requires; §5.1 permits discarding it or a connection error STREAM_CLOSED. R1.")
    (:finding "F7" :class :misreading :endpoint :server
     :contexts ("idle-server-peer" "idle-server-own" "open" "half-closed-remote" "closed-es" "closed-rst-sent"
                "closed-rst-received" "closed-skipped")
     :types ("PRIORITY-SELF")
     :warrant "A PRIORITY making a stream depend on itself is answered with a stream error PROTOCOL_ERROR, cited as RFC 9113 §5.3.1; the rule is RFC 7540's, and RFC 9113 has no such sentence. RFC 9113 §6.3-7: sending or receiving a PRIORITY frame does not affect the state of any stream; §6.4-7: RST_STREAM MUST NOT be sent for an idle stream; RFC 9218 §2.1-5: a server sending SETTINGS_NO_RFC7540_PRIORITIES of 1 (this one does) will ignore RFC 7540's signals. R2."))
  "The divergences H8 declares, each a rule over the arbitrated cells, with
its finding in internal record of 2026-12-19's record, its class (decision of 2026-11-25: missing
information in the chart's source, an RFC tension, a program flaw or a
misreading of the RFC by the program) and its warrant, RFC 9113 by
paragraph. :MISSING-INFORMATION and :RFC-TENSION are on a double ratchet: a
matching cell must diverge with :OBSERVED, and fails when it stops. A
:PROGRAM-FLAW or :MISREADING cell is held to the chart and booked to its
open finding.")

(defun declared-rule (row)
  "The rule of +H8-DECLARED+ ROW (an ARBITRATE row) falls under, or NIL. A
rule's :ES, when it has one, is the END_STREAM it holds for."
  (find-if (lambda (d)
             (and (eq (getf d :endpoint) (getf row :endpoint))
                  (member (getf row :context) (getf d :contexts) :test #'string=)
                  (member (getf row :type) (getf d :types) :test #'string=)
                  (or (eq (getf d :es :any) :any) (eq (getf d :es) (getf row :es)))))
           +h8-declared+))

(defun check-arbitration (endpoint)
  "Each cell ENDPOINT was arbitrated on (ARBITRATE): it agrees with the
chart, or diverges exactly as +H8-DECLARED+ declares it (a double ratchet);
a cell under a program flaw or a misreading is held to the chart, a failure
booked to its finding. The rows returned."
  (let ((rows (arbitrate endpoint)))
    (dolist (row rows rows)
      (destructuring-bind (&key context type es expected observed agree sent &allow-other-keys) row
        (let ((d (declared-rule row))
              (name (format nil "~(~a~) ~a, ~a~:[~; END_STREAM~] received: the chart says ~a"
                            endpoint context type es expected))
              (got (if agree :agrees (list :diverges observed sent))))
          (cond ((and d (member (getf d :class) '(:missing-information :rfc-tension)))
                 (check (format nil "~a; declared ~a (~(~a~))" name (getf d :finding) (getf d :class))
                        (list :diverges (getf d :observed) nil) got))
                (d (let ((selvedge-quic-test:*booking* (format nil "internal record of 2026-12-19 ~a (~(~a~))" (getf d :finding) (getf d :class))))
                     (check name :agrees got)))
                (t (check name :agrees got))))))))

(defun check-declarations (rows)
  "No declaration outlives its reason: each rule of +H8-DECLARED+ covers
some arbitrated cell of ROWS, and a program flaw's or a misreading's rule
some cell that still diverges — once none does, the finding is closed and
its rule must go (the ledger guard)."
  (dolist (d +h8-declared+)
    (let ((cells (remove-if-not (lambda (row) (eq (declared-rule row) d)) rows)))
      (check (format nil "declaration ~a (~(~a~), ~(~a~)) covers some cell" (getf d :finding) (getf d :class)
                     (getf d :endpoint))
             t (and cells t))
      (when (member (getf d :class) '(:program-flaw :misreading))
        (check (format nil "declaration ~a (~(~a~)) still has a diverging cell" (getf d :finding) (getf d :endpoint))
               t (and (find nil cells :key (lambda (row) (getf row :agree))) t))))))

(defun planted-chart (old new)
  "The chart's text with OLD (which must occur once) replaced by NEW, read by
the engine: (values CHART DOCUMENT), DOCUMENT the text parsed."
  (let* ((path (merge-pathnames "data/http2-stream-states.scxml" (asdf:system-source-directory :cl-xml-vocabularies)))
         (text (uiop:read-file-string path :external-format :utf-8))
         (at (search old text)))
    (assert (and at (not (search old text :start2 (1+ at)))) () "~s is not once in the chart" old)
    (let ((planted (concatenate 'string (subseq text 0 at) new (subseq text (+ at (length old))))))
      (uiop:with-temporary-file (:stream out :pathname temp :type "scxml" :direction :output :keep t)
        (write-string planted out)
        (finish-output out)
        :close-stream
        (unwind-protect
             (values (scxml:read-scxml-file temp)
                     (cl-xml-vocabularies/dom:parse-xml (coerce planted '(simple-array character (*)))))
          (delete-file temp))))))

(defun check-planted-chart ()
  "The chart's checks can fail (a green instrument is untested): half-closed
(remote)'s last word on a received frame taken out, CENSUS-CELLS finds the
holes it leaves, and only there; a MUST in a quote made a MAY, the quote
check refuses exactly the two citations carrying it; open's send ES aimed
at half-closed (remote), Figure 2's arrow says so."
  (let ((*stream-chart* (planted-chart "<transition event=\"recv\" target=\"stream-error-STREAM_CLOSED\""
                                       "<transition event=\"recv.NOTHING\" target=\"stream-error-STREAM_CLOSED\"")))
    (let ((holes (remove-if-not (lambda (c) (consp (getf c :expected))) (census-cells))))
      (check "planted: half-closed (remote) silent on a received frame leaves holes, all there"
             '(t t) (list (and holes t)
                          (every (lambda (c) (equal (third (getf c :expected)) "half-closed-remote")) holes)))))
  (let* ((text (uiop:read-file-string (merge-pathnames "data/http2-stream-states.scxml"
                                                       (asdf:system-source-directory :cl-xml-vocabularies))
                                      :external-format :utf-8))
         (planted (cl-ppcre:regex-replace-all "it MUST respond with a stream error of type STREAM_CLOSED"
                                              text "it MAY respond with a stream error of type STREAM_CLOSED"))
         (citations (chart-citations (cl-xml-vocabularies/dom:parse-xml (coerce planted '(simple-array character (*))))))
         (refused (remove-if (lambda (c) (let ((paragraph (rfc-paragraph (third c))))
                                           (and paragraph (search (normalise-space (fourth c)) paragraph))))
                             citations)))
    (check "planted: a MUST made MAY in a quote is refused, at its two citations only"
           '("section-5.1-7.12.2" "section-5.1-7.12.2") (mapcar #'third refused)))
  (let ((*stream-chart* (planted-chart "<transition event=\"send.ES\" target=\"half-closed-local\""
                                       "<transition event=\"send.ES\" target=\"half-closed-remote\"")))
    (check "planted: open's send ES misdirected, Figure 2's arrow disagrees"
           "half-closed-remote" (chart-walk '("role.client.own" "send.HEADERS" "send.ES")))))

(defun run-h8 ()
  "H8: RFC 9113 §5.1's stream states as a statechart (the chart against the
tracked RFC, Figure 2, the domain closed, planted faults caught), and the
census of the judgment held to it at the server and the client. Return the
number passed and the number failed (a booked failure is neither)."
  (setf *results* '())
  (let ((*stream-chart* nil) (rows '()))
    (dolist (part (list #'check-chart-quotes #'check-figure-2 #'check-closure #'check-planted-chart
                        (lambda () (setf rows (append rows (check-arbitration :server))))
                        (lambda () (setf rows (append rows (check-arbitration :client))))
                        (lambda () (check-declarations rows))))
      (handler-case (funcall part)
        (error (e) (push nil *results*) (format t "~&  x  ~a~%" e)))))
  (let ((passed (count t *results*)) (failed (count nil *results*)) (booked (count :booked *results*)))
    (format t "~&H8: ~d tests: ~d passed, ~d failed, ~d booked~%" (+ passed failed booked) passed failed booked)
    (values passed failed)))
