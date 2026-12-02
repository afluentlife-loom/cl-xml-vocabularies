;;;; interface-builder/src/write.lisp — objects written as Interface Builder
;;;; writes them.
;;;;
;;;; Interface Builder's format: the declaration with double quotes, then the
;;;; root; four spaces an indent level; an element with no children closed in
;;;; place (`<x a="b"/>`); one with text written on one line with its text
;;;; exactly; a comment on a line of its own; a final newline. So a document
;;;; read and written back is the same bytes when Interface Builder wrote it,
;;;; and an element made in Lisp is written as Interface Builder would.

(in-package #:cl-xml-vocabularies/interface-builder)

(defun write-escaped (string stream attribute)
  "STRING with what XML needs escaped escaped; in an ATTRIBUTE value the
quote and the whitespace an attribute would otherwise lose too."
  (loop for char across string
        do (case char
             (#\& (write-string "&amp;" stream))
             (#\< (write-string "&lt;" stream))
             (#\> (write-string "&gt;" stream))
             (#\" (if attribute (write-string "&quot;" stream) (write-char char stream)))
             (#\Newline (if attribute (write-string "&#10;" stream) (write-char char stream)))
             (#\Return (write-string "&#13;" stream))
             (#\Tab (if attribute (write-string "&#9;" stream) (write-char char stream)))
             (t (write-char char stream)))))

(defun attribute-qname (slot element-vocabulary bindings)
  "The name SLOT is written under: its name in the element's vocabulary, else
prefixed as BINDINGS bind its namespace."
  (let ((package (symbol-package slot)))
    (if (eq package element-vocabulary)
        (symbol-name slot)
        (let ((binding (find (package-name package) bindings :key #'cdr :test #'string=)))
          (unless binding
            (error "No prefix is in scope for the namespace ~a of the attribute ~a."
                   (package-name package) (symbol-name slot)))
          (format nil "~a:~a" (car binding) (symbol-name slot))))))

(defun write-start-tag (element stream bindings)
  "ELEMENT's start tag without its closing `>`: its name, the namespaces it
declares, and its attributes in order. Return the bindings in scope inside it."
  (let ((bindings (append (element-namespaces element) bindings))
        (vocabulary (symbol-package (class-name (class-of element)))))
    (format stream "<~a" (element-name element))
    (loop for (prefix . uri) in (element-namespaces element)
          do (if (string= prefix "")
                 (write-string " xmlns=\"" stream)
                 (format stream " xmlns:~a=\"" prefix))
             (write-escaped uri stream t)
             (write-char #\" stream))
    (loop for (slot . value) in (element-attributes element)
          do (format stream " ~a=\"" (attribute-qname slot vocabulary bindings))
             (write-escaped value stream t)
             (write-char #\" stream))
    bindings))

(defun write-inline (node stream bindings)
  "NODE written with no formatting, inside an element that has text."
  (etypecase node
    (string (write-escaped node stream nil))
    (ib-comment (format stream "<!--~a-->" (comment-text node)))
    (ib-element
     (let ((inner (write-start-tag node stream bindings)))
       (if (null (element-children node))
           (write-string "/>" stream)
           (progn (write-char #\> stream)
                  (dolist (child (element-children node)) (write-inline child stream inner))
                  (format stream "</~a>" (element-name node))))))))

(defun write-node (node stream depth bindings)
  "NODE on lines of its own, indented DEPTH levels."
  (loop repeat (* 4 depth) do (write-char #\Space stream))
  (etypecase node
    (ib-comment (format stream "<!--~a-->~%" (comment-text node)))
    (ib-element
     (let ((inner (write-start-tag node stream bindings))
           (children (element-children node)))
       (cond ((null children) (format stream "/>~%"))
             ((some #'stringp children)
              (write-char #\> stream)
              (dolist (child children) (write-inline child stream inner))
              (format stream "</~a>~%" (element-name node)))
             (t (format stream ">~%")
                (dolist (child children) (write-node child stream (1+ depth) inner))
                (loop repeat (* 4 depth) do (write-char #\Space stream))
                (format stream "</~a>~%" (element-name node))))))))

(defun write-ib (document stream)
  "DOCUMENT written to STREAM as Interface Builder writes it."
  (format stream "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%")
  (write-node (document-root document) stream 0 '())
  document)

(defun ib-string (document)
  "DOCUMENT as Interface Builder would write it, a string."
  (with-output-to-string (out) (write-ib document out)))

(defun write-ib-file (document pathname)
  "DOCUMENT written to the file at PATHNAME, replacing it."
  (with-open-file (out pathname :direction :output :if-exists :supersede :external-format :utf-8)
    (write-ib document out))
  pathname)
