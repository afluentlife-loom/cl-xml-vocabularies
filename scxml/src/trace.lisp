;;;; scxml/src/trace.lisp — the run trace written out: the vocabulary of
;;;; scxml/schema/scxml-trace.rnc, in one canonical serialization.
;;;;
;;;; A session's trace is a <trace> of <step>s, one per TRACE-ENTRY: its
;;;; event (name, type, sendid, origin, origintype, invokeid, data), the
;;;; transitions taken in the order their content ran (each by its source and
;;;; its place in document order), the states exited and entered in order,
;;;; the notes (raise, send, cancel, log, error, invoke) in the order they
;;;; were made, and the data model's new state when it changed. The text is a
;;;; pure function of the run: attributes in a fixed order, no time, no
;;;; address, no message an error printed, so two runs of one chart on one
;;;; host write the same bytes, and the golden corpus the ports are held to
;;;; can be pinned by its SHA-256 (internal record of 2026-11-25's build plan, stage 2).

(in-package #:cl-xml-vocabularies-scxml)

(defparameter +trace-namespace-uri+ "urn:cl-xml-vocabularies:scxml-trace"
  "The run trace's namespace.")

(defun trace-grammar-path ()
  "The trace vocabulary's RELAX NG schema (compact syntax)."
  (merge-pathnames "schema/scxml-trace.rnc" (asdf:system-source-directory "cl-xml-vocabularies-scxml")))

(defun escape-xml (string)
  "STRING with the characters markup gives meaning to escaped, for an
   attribute value or text."
  (with-output-to-string (out)
    (loop for c across string
          do (case c
               (#\& (write-string "&amp;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (#\" (write-string "&quot;" out))
               (#\Return (write-string "&#13;" out))
               (#\Tab (write-string "&#9;" out))
               (#\Newline (write-string "&#10;" out))
               (t (write-char c out))))))

(defun write-attributes (out pairs)
  "PAIRS (NAME VALUE …): each attribute whose VALUE is not NIL, in order."
  (loop for (name value) on pairs by #'cddr
        when value
          do (format out " ~a=\"~a\"" name (escape-xml (princ-to-string value)))))

(defun value-text (value)
  "An event's data as text: each node serialized, each other item as its
   string, in order."
  (with-output-to-string (out)
    (dolist (item (if (listp value) value (list value)))
      (write-string (if (and (nav:node-p item) (member (nav:node-type item) '(:element :document)))
                        (first (run-xpath "serialize($n)" (list (cons "n" item))))
                        (item-string item))
                    out))))

(defun write-event (out event)
  (format out "<event")
  (write-attributes out (list "name" (event-name event) "type" (event-type event)
                              "sendid" (event-sendid event) "origin" (event-origin event)
                              "origintype" (event-origintype event) "invokeid" (event-invokeid event)))
  (let ((data (event-data event)))
    (if data
        (format out "><data>~a</data></event>" (escape-xml (value-text data)))
        (format out "/>"))))

(defparameter +note-attributes+
  '((:raise "event" :event "type" :type)
    (:send "event" :event "target" :target "delay" :delay)
    (:cancel "sendid" :sendid)
    (:log "label" :label "text" :text)
    (:error "event" :event)
    (:invoke "invokeid" :invokeid))
  "Each note's element and the attributes it is written with, in order: an
   error's message is left out, since the engine's wording is not the run's.")

(defun write-note (out note)
  (destructuring-bind (kind &rest plist) note
    (let ((spec (cdr (assoc kind +note-attributes+))))
      (format out "<~(~a~)" kind)
      (write-attributes out (loop for (name key) on spec by #'cddr
                                  append (list name (getf plist key))))
      (format out "/>"))))

(defun write-step (out entry)
  (format out "<step n=\"~d\" kind=\"~(~a~)\">" (trace-entry-number entry) (trace-entry-kind entry))
  (when (trace-entry-event entry) (write-event out (trace-entry-event entry)))
  (dolist (tr (trace-entry-transitions entry))
    (format out "<transition source=\"~a\" order=\"~d\"/>"
            (escape-xml (state-id (transition-source tr))) (transition-order tr)))
  (dolist (id (trace-entry-exited entry)) (format out "<exit state=\"~a\"/>" (escape-xml id)))
  (dolist (id (trace-entry-entered entry)) (format out "<enter state=\"~a\"/>" (escape-xml id)))
  (dolist (note (trace-entry-notes entry)) (write-note out note))
  (when (trace-entry-datamodel entry)
    (format out "<datamodel>~a</datamodel>" (escape-xml (trace-entry-datamodel entry))))
  (format out "</step>~%"))

(defun session-trace-xml (session &key (declare-namespace t))
  "SESSION's run trace as a <trace> element's text."
  (with-output-to-string (out)
    (format out "<trace")
    (write-attributes out (list "xmlns" (and declare-namespace +trace-namespace-uri+)
                                "session" (session-id session)
                                "name" (chart-name (session-chart session))
                                "datamodel" (chart-datamodel-name (session-chart session))
                                "parent" (and (session-parent session) (session-id (session-parent session)))
                                "invokeid" (session-invokeid session)
                                "status" (string-downcase (symbol-name (session-status session)))
                                "outcome" (session-outcome session)))
    (format out ">~%")
    (dolist (entry (session-trace session)) (write-step out entry))
    (format out "</trace>~%")))

(defun host-trace-xml (host name)
  "Every session's trace on HOST, in creation order, as a <run> element
   named NAME, in no namespace declaration of its own (a <traces> document
   declares it)."
  (with-output-to-string (out)
    (format out "<run name=\"~a\">~%" (escape-xml name))
    (dolist (session (host-sessions host))
      (write-string (session-trace-xml session :declare-namespace nil) out))
    (format out "</run>~%")))
