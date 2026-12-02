;;;; serializer/meta-injector.lisp — auto-inject Content-Type meta.
;;;;
;;;; XSLT 2.0 Serialization §7.2 (html method) and §7.3 (xhtml method)
;;;; both REQUIRE the serializer to add a `<meta http-equiv="Content-Type"
;;;; content="text/html;charset=ENCODING"/>` element as the first child
;;;; of any `<head>` element in the output, UNLESS the head already
;;;; contains a meta whose http-equiv (case-insensitive) is "content-type".
;;;;
;;;; Implementation: stateful SAX proxy.
;;;;
;;;;   :outside              not inside any head — pass through unchanged
;;;;   :saw-head-start       just forwarded <head>; haven't decided yet.
;;;;                         Buffer events until we encounter (a) a meta
;;;;                         child with http-equiv="Content-Type" — emit
;;;;                         buffered events, transition to :in-head;
;;;;                         (b) any other element start, or </head> —
;;;;                         emit our injected meta first, then flush
;;;;                         the buffered events.
;;;;   :in-head              decision made — pass through.
;;;;
;;;; The buffer holds the events between <head> start and the decision
;;;; point. Events buffered: characters, comments, processing-instruction,
;;;; start/end of meta children that are NOT the marker.
;;;;
;;;; The meta-injector sits OUTSIDE empty-element-policy (closer to STP),
;;;; because empty-element-policy uses element nesting to decide
;;;; <tag></tag> vs <tag/>; injecting into the inner ring keeps the
;;;; nesting accounting honest.

(in-package #:cl-xml-vocabularies/xslt)

(defclass html-meta-injector (cxml:sax-proxy)
  ((encoding :initarg :encoding :accessor meta-injector-encoding
             :initform "UTF-8")
   (state :initform :outside :accessor meta-injector-state)
   ;; URI of the most recent head element opened — captured at
   ;; start-element so the synthesized meta carries the head's
   ;; namespace, not the child's (matters in mixed-namespace
   ;; documents and is a slightly more honest reading of the spec).
   (head-uri :initform "" :accessor meta-injector-head-uri)
   ;; Depth-counter under :saw-head-start so we ignore meta elements
   ;; that are nested inside other children (e.g. a meta inside a div
   ;; inside head — not the case Serialization §7.2 cares about).
   (depth :initform 0 :accessor meta-injector-depth)
   ;; Buffer of (event-keyword . args-list) pairs deferred while we're
   ;; in :saw-head-start state.
   (buffer :initform nil :accessor meta-injector-buffer))
  (:documentation
   "SAX proxy that injects an http-equiv=Content-Type meta as the first
    child of every <head> element, unless the head already contains
    one. Used by html and xhtml output methods."))

(defun ascii-equal-p (a b)
  "ASCII-only case-insensitive string equality. We can't use
   string-equal because it depends on locale; the spec specifies
   ASCII case-folding only."
  (and a b
       (= (length a) (length b))
       (every (lambda (c1 c2)
                (char= (char-downcase c1) (char-downcase c2)))
              a b)))

(defun head-element-p (lname)
  "T iff LNAME is the html `head` element by case-insensitive match.
   The serializer chain runs after namespace-fixup; we accept any
   namespace, since both the no-namespace HTML form and the XHTML
   namespace form are valid inputs to the html/xhtml output methods."
  (ascii-equal-p lname "head"))

(defun meta-element-p (lname)
  (ascii-equal-p lname "meta"))

(defun attrs-have-content-type-p (attrs)
  "T iff ATTRS contains an http-equiv attribute (any namespace,
   case-insensitive name) whose value is 'content-type'
   case-insensitively. Per §7.2 the value comparison uses Unicode
   simple-case-folding; ascii-equal-p is sufficient for the
   single-token 'content-type' literal."
  (some (lambda (a)
          (and (ascii-equal-p (sax:attribute-local-name a) "http-equiv")
               (ascii-equal-p (sax:attribute-value a) "content-type")))
        attrs))

(defun build-content-type-meta-attrs (encoding)
  (list (sax:make-attribute :qname "http-equiv"
                            :local-name "http-equiv"
                            :namespace-uri ""
                            :value "Content-Type"
                            :specified-p t)
        (sax:make-attribute :qname "content"
                            :local-name "content"
                            :namespace-uri ""
                            :value (format nil "text/html; charset=~A"
                                           encoding)
                            :specified-p t)))

(defun emit-injected-meta (h head-uri head-qname)
  "Emit the synthesized <meta http-equiv=Content-Type content=...>
   element through the chained handler. We mirror the head element's
   namespace so that XHTML output places the meta in the XHTML
   namespace and HTML output places it in no namespace — matching
   what the rest of the head's children would carry."
  (let* ((next (cxml:proxy-chained-handler h))
         (uri head-uri)
         ;; For XHTML, qname is "meta" (default ns); for HTML, also
         ;; "meta". We don't try to invent prefixes the head element
         ;; itself didn't use.
         (qname (if (and head-qname (find #\: head-qname))
                    (concatenate 'string
                                 (subseq head-qname 0
                                         (position #\: head-qname))
                                 ":meta")
                    "meta"))
         (attrs (build-content-type-meta-attrs
                 (meta-injector-encoding h))))
    (sax:start-element next uri "meta" qname attrs)
    (sax:end-element next uri "meta" qname)))

(defun flush-buffered-events (h)
  "Replay buffered events through the chained handler in order."
  (let ((next (cxml:proxy-chained-handler h)))
    (dolist (ev (nreverse (meta-injector-buffer h)))
      (apply (car ev) next (cdr ev)))
    (setf (meta-injector-buffer h) nil)))

(defun buffer-event (h fn &rest args)
  "Append (FN . ARGS) to the deferred-event buffer. FN is called as
   (FN next-handler . ARGS) at flush time."
  (push (cons fn args) (meta-injector-buffer h)))

;;; ===================================================================
;;; SAX events
;;; ===================================================================

(defmethod sax:start-element ((h html-meta-injector) uri lname qname attrs)
  (case (meta-injector-state h)
    (:outside
     (cond
       ((head-element-p lname)
        (setf (meta-injector-state h) :saw-head-start
              (meta-injector-depth h) 0
              (meta-injector-buffer h) nil
              (meta-injector-head-uri h) (or uri ""))
        ;; Emit the head start through; we'll inject between it and
        ;; whatever comes next.
        (call-next-method))
       (t (call-next-method))))
    (:saw-head-start
     (cond
       ;; Direct meta child with the magic http-equiv: emit pending
       ;; buffered events, emit this meta, transition to :in-head
       ;; (already-have-content-type → don't inject ours).
       ((and (zerop (meta-injector-depth h))
             (meta-element-p lname)
             (attrs-have-content-type-p attrs))
        (flush-buffered-events h)
        (setf (meta-injector-state h) :in-head)
        (incf (meta-injector-depth h))
        (call-next-method))
       (t
        ;; Any other start: emit our injected meta first (carrying
        ;; the head element's URI captured at its start-element),
        ;; then flush anything we buffered (e.g. characters/comments
        ;; before this element), then the original event.
        (emit-injected-meta h (meta-injector-head-uri h) "")
        (flush-buffered-events h)
        (setf (meta-injector-state h) :in-head)
        (incf (meta-injector-depth h))
        (call-next-method))))
    (:in-head
     (incf (meta-injector-depth h))
     (call-next-method))))

(defmethod sax:end-element ((h html-meta-injector) uri lname qname)
  (case (meta-injector-state h)
    (:saw-head-start
     ;; </head> with no children at all (or only buffered non-element
     ;; events): inject, flush, then forward the end-element.
     (cond
       ((head-element-p lname)
        (emit-injected-meta h (meta-injector-head-uri h) "")
        (flush-buffered-events h)
        (setf (meta-injector-state h) :outside)
        (call-next-method))
       (t (call-next-method))))
    (:in-head
     (cond
       ((zerop (decf (meta-injector-depth h)))
        (setf (meta-injector-state h) :outside)
        (call-next-method))
       (t (call-next-method))))
    (t (call-next-method))))

(defmethod sax:characters ((h html-meta-injector) data)
  (case (meta-injector-state h)
    (:saw-head-start
     ;; Buffer until we know whether to inject. Don't trigger injection
     ;; yet — whitespace/comments before the first child element are
     ;; allowed and shouldn't force a decision.
     (buffer-event h #'sax:characters data))
    (t (call-next-method))))

(defmethod sax:comment ((h html-meta-injector) data)
  (case (meta-injector-state h)
    (:saw-head-start (buffer-event h #'sax:comment data))
    (t (call-next-method))))

(defmethod sax:processing-instruction ((h html-meta-injector) target data)
  (case (meta-injector-state h)
    (:saw-head-start
     (buffer-event h #'sax:processing-instruction target data))
    (t (call-next-method))))
