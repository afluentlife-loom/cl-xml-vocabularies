;;;; scanner-source.lisp — an event source that actually streams.
;;;;
;;;; Until this file, `map-events` had three methods: a list, a
;;;; closure, and a MATERIALISED TREE. So the streaming executor's own
;;;; front door required the whole document in memory first, which is
;;;; the objection David raised at the top of this arc — *"are we
;;;; loading the source doc into memory all at once? doesn't that
;;;; defeat the purpose?"* For a list or a live feed the answer was
;;;; no; for a file on disk, which is the ordinary case, it was yes.
;;;;
;;;; This closes it. `scaffold-emit-events` scans the file and pushes
;;;; events as it goes, with `:index nil` so no tree is built — the
;;;; scanner is a PRODUCER, not a parser whose output we then walk.
;;;; Character data arrives as a borrowed DOM:TEXT-RUN, so the fold
;;;; can copy bytes without ever decoding them, which is what makes
;;;; the demand-routed typed delivery worth having.
;;;;
;;;; ══ THE BORROWED CONTRACT, STATED ONCE ══
;;;;
;;;; A run handed to `map-events`'s FN is valid ONLY for that call.
;;;; The buffer behind it is reused by the next event. This module
;;;; honours that in exactly two places and nowhere else:
;;;;
;;;;   - the fold copies run bytes into the capture's own buffer as
;;;;     they arrive (`capture-append`);
;;;;   - anything that RETAINS an event goes through
;;;;     `event-retainable`, which materialises the run to a string.
;;;;
;;;; A consumer writing its own FN gets the same deal and the same
;;;; escape hatch. This is not a caveat to be careful about; it is the
;;;; property that makes the source bounded, and the cost of it is one
;;;; named function.
;;;;
;;;; NAMES. The fold matches a name by EQ on its expanded name's symbol
;;;; (RUN-STREAM-QUERY's STEP-MATCHES-P, internal record of 2026-11-19), so the scan runs
;;;; with :SYMBOLS on and XML-START-ELEMENT below hands the scanner's own
;;;; symbol on (XEVENT-SYM), with its already-resolved URI. The scan
;;;; interns once per DISTINCT name (%EVENT-SYMBOL's cache): 3.4% on a
;;;; 4.8 MB drain (internal record of 2026-11-19 S1). backlog_scan_performance CLOSED-2
;;;; (2026-08-22) had measured an INTERN per element as a net loss
;;;; against STRING=, and the fold kept a string arm for this source
;;;; until internal record of 2026-11-19.

(in-package :cl-xml-vocabularies/xpath-stream)

(defstruct (scanner-event-source (:constructor %make-scanner-event-source (input)))
  input)

(defun make-scanner-event-source (input)
  "An event source over INPUT — a pathname, a string path, or a
   stream. Nothing is read until MAP-EVENTS runs, and nothing is
   retained after it."
  (%make-scanner-event-source input))

;;; The bridge handler. It receives the scanner's own event protocol
;;; (nav:xml-start-element / xml-text-run / xml-end-element) and
;;; re-emits this module's xevents. One xevent object is reused per
;;; kind: the fold reads what it needs during the call and never keeps
;;; the event unless it asked for :events, where EVENT-RETAINABLE
;;; copies it. Reuse is why a whole-document scan allocates no events
;;; at all.
(defstruct (scanner-bridge (:constructor make-scanner-bridge (fn)))
  fn
  (start (%make-xevent :start-element nil nil nil))
  (end (%make-xevent :end-element nil nil nil))
  (text (%make-xevent :text nil nil nil)))

(defmethod dom:xml-start-element ((h scanner-bridge) prefix local uri namespaces
                                  attributes &optional symbol)
  ;; SYMBOL is the element's expanded name as the scan interned it
  ;; (:SYMBOLS is on in MAP-EVENTS below, internal record of 2026-11-19): the one thing the
  ;; fold's name test compares. URI is NO LONGER discarded either: the
  ;; scanner has already resolved it (%EVENT-URI's own cost, paid
  ;; regardless).
  (declare (ignore prefix namespaces))
  (let ((ev (scanner-bridge-start h)))
    (setf (xevent-name ev) local
          (xevent-uri ev) uri
          (xevent-sym ev) symbol
          ;; The fold reads attribute LOCAL names and values. The
          ;; scanner's attribute list is rebuilt per element, so this
          ;; alist is fresh already; mapping it is the one allocation
          ;; per start element and it is the scanner's, not ours.
          ;; The scanner's attribute is (prefix local uri value); the
          ;; fold wants (local . value).
          (xevent-attrs ev)
          (loop for a in attributes
                collect (cons (second a) (or (fourth a) ""))))
    (funcall (scanner-bridge-fn h) ev)))

(defmethod dom:xml-end-element ((h scanner-bridge) prefix local uri &optional symbol)
  (declare (ignore prefix uri symbol))
  (let ((ev (scanner-bridge-end h)))
    (setf (xevent-name ev) local)
    (funcall (scanner-bridge-fn h) ev)))

(defmethod dom:xml-text-run ((h scanner-bridge) run)
  (let ((ev (scanner-bridge-text h)))
    ;; The run goes through BORROWED. Everything downstream that keeps
    ;; it copies it; see the contract above.
    (setf (xevent-text ev) run)
    (funcall (scanner-bridge-fn h) ev)))

(defmethod map-events ((source scanner-event-source) fn)
  (dom:scaffold-emit-events (scanner-event-source-input source)
                            (make-scanner-bridge fn)
                            :symbols t))
