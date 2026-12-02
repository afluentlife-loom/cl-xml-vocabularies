;;;; serializer/empty-element.lisp — <tag></tag> vs <tag/> policy.
;;;;
;;;; XML permits both forms interchangeably. HTML and XHTML do not:
;;;; HTML4 parsers treat `<div/>` as an unclosed `<div>`, which
;;;; silently breaks downstream tooling. The XHTML output method
;;;; (Serialization 3.1 §6) requires non-void empty elements to be
;;;; serialised with a full close tag; the HTML output method
;;;; (Serialization 3.1 §7.1, Markup for Elements) requires void
;;;; elements to appear WITHOUT a closing slash (`<br>` not `<br/>`
;;;; or `<br></br>`).
;;;;
;;;; Implementation: cxml's sink decides self-close-vs-open-close
;;;; purely by whether any `characters` event fired between start
;;;; and end. We exploit that: on end-element for a non-void empty
;;;; element, we fire an empty `characters` event just before the
;;;; end-element forwards through — flipping the sink into
;;;; open/close mode for just that one element.
;;;;
;;;; For HTML void elements (<br>, <img>, …) the trailing slash
;;;; issue is NOT solved here — that still needs a post-process
;;;; regex or a custom terminal-sink subclass. This proxy handles
;;;; the open-close case for everything else.

(in-package #:cl-xml-vocabularies/xslt)

(defclass empty-element-policy (cxml:sax-proxy)
  ((open-stack :initform nil :accessor empty-element-open-stack))
  (:documentation
   "SAX proxy that expands empty non-void elements into open/close
    pairs. Tracks element nesting so each end-element knows whether
    it saw content during its own scope.

    Parented on cxml:sax-proxy because cxml-stp emits via cxml's
    `sax:` generics; a fxml-packaged proxy would never be invoked."))

(defmethod sax:start-element ((h empty-element-policy)
                               uri lname qname attrs)
  (declare (ignore uri qname attrs))
  (push (cons lname nil) (empty-element-open-stack h))
  (call-next-method))

(defmethod sax:characters ((h empty-element-policy) data)
  (declare (ignore data))
  (let ((top (first (empty-element-open-stack h))))
    (when top (setf (cdr top) t)))
  (call-next-method))

(defmethod sax:start-cdata ((h empty-element-policy))
  (let ((top (first (empty-element-open-stack h))))
    (when top (setf (cdr top) t)))
  (call-next-method))

(defmethod sax:processing-instruction ((h empty-element-policy) target data)
  (declare (ignore target data))
  (let ((top (first (empty-element-open-stack h))))
    (when top (setf (cdr top) t)))
  (call-next-method))

(defmethod sax:comment ((h empty-element-policy) data)
  (declare (ignore data))
  (let ((top (first (empty-element-open-stack h))))
    (when top (setf (cdr top) t)))
  (call-next-method))

(defmethod sax:end-element ((h empty-element-policy) uri lname qname)
  (declare (ignore uri qname))
  (let* ((frame (pop (empty-element-open-stack h)))
         (content-seen (and frame (cdr frame)))
         (parent-frame (first (empty-element-open-stack h))))
    (unless (or content-seen (html-void-element-p lname))
      (sax:characters (cxml:proxy-chained-handler h) ""))
    (when parent-frame (setf (cdr parent-frame) t))
    (call-next-method)))
