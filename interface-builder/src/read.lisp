;;;; interface-builder/src/read.lisp — a storyboard or xib read into objects.
;;;;
;;;; Each element becomes an instance of its name's class in the document's
;;;; platform vocabulary, each attribute a slot of it (the class grown where
;;;; it lacks one), each comment an IB-COMMENT. The whitespace that only
;;;; formats the document is not kept, since the writer formats as Interface
;;;; Builder does; an element with text (a `string`) keeps all of its text
;;;; exactly.

(in-package #:cl-xml-vocabularies/interface-builder)

(defun read-ib-string (text &key pathname)
  "The IB-DOCUMENT TEXT holds, its platform from its root's type (or from
PATHNAME's extension when it has none)."
  (let* ((root (nav:document-element (nav:parse-xml text)))
         (type (find "type" (nav:attributes root)
                     :key #'nav:local-name :test #'string=))
         (platform (document-platform (and type (nav:string-value type)) pathname)))
    (make-instance 'ib-document
                   :platform platform
                   :root (read-element root (platform-vocabulary platform) '()))))

(defun read-ib-file (pathname)
  "The IB-DOCUMENT in the file at PATHNAME."
  (read-ib-string (uiop:read-file-string pathname :external-format :utf-8) :pathname pathname))

(defun text-node-p (node)
  (eq (nav:node-type node) :text))

(defun read-element (node vocabulary outer-bindings)
  "NODE, an element, as an instance of its class in VOCABULARY. OUTER-BINDINGS
are the namespaces in scope around it, so those it declares itself are told
apart."
  (let* ((bindings (nav:in-scope-namespace-bindings node))
         (declared (remove-if (lambda (binding)
                                (or (string= (car binding) "xml")
                                    (member binding outer-bindings :test #'equal)))
                              bindings))
         (class-symbol (intern (nav:local-name node) vocabulary))
         (attributes (loop for a in (nav:attributes node)
                           for uri = (nav:namespace-uri a)
                           collect (cons (intern (nav:local-name a)
                                                 (if (plusp (length uri)) (namespace-package uri) vocabulary))
                                         (nav:string-value a))))
         (nodes (nav:child-nodes node))
         ;; Text that is more than formatting: then every text node is kept.
         (texts (some (lambda (n) (and (text-node-p n) (not (nav:node-whitespace-only-p n)))) nodes)))
    (element-class class-symbol)
    (ensure-attribute-slots class-symbol (mapcar #'car attributes))
    (let ((element (make-instance class-symbol :namespaces declared)))
      (loop for (slot . value) in attributes
            do (setf (slot-value element slot) value))
      (setf (element-attribute-order element) (mapcar #'car attributes)
            (element-children element)
            (loop for n in nodes
                  for type = (nav:node-type n)
                  when (eq type :element)
                    collect (read-element n vocabulary bindings)
                  else when (eq type :comment)
                         collect (make-instance 'ib-comment :text (nav:string-value n))
                  else when (and (eq type :text) texts)
                         collect (nav:string-value n)))
      element)))
