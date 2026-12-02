;;;; object-xml/src/write.lisp — an object's XML view written as XML text.
;;;;
;;;; Namespaces come from the view: each element's declarations, and where an
;;;; element or attribute is in a namespace nothing in scope binds, one
;;;; declared where it is needed (an element as the default namespace, an
;;;; attribute under a prefix made for it). With INDENT, an element whose
;;;; children are all elements and comments has them on lines of their own;
;;;; an element with text is written as it is.

(in-package #:cl-xml-vocabularies/object-xml)

(defun write-escaped-xml (string stream attribute)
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

(defvar *prefixes-made*)

(defun write-object-xml (object stream &key (declaration t) indent)
  "OBJECT's XML view written to STREAM: with DECLARATION an XML declaration
first; with INDENT (spaces a level) children of element-only content on
lines of their own."
  (let ((*prefixes-made* 0))
    (when declaration
      (format stream "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%"))
    (dolist (child (if (eq (xml-kind object) :document) (xml-children object) (list object)))
      (write-view-node child stream '(("" . "")) indent 0)
      (when (or indent declaration) (terpri stream))))
  object)

(defun object-xml-string (object &rest options)
  "OBJECT's XML view as a string (WRITE-OBJECT-XML's OPTIONS)."
  (with-output-to-string (out) (apply #'write-object-xml object out options)))

(defun write-view-node (object stream bindings indent depth)
  (ecase (xml-kind object)
    (:text (write-escaped-xml (xml-text object) stream nil))
    (:comment (format stream "<!--~a-->" (xml-text object)))
    (:processing-instruction (format stream "<?~a ~a?>" (xml-name object) (xml-text object)))
    (:element (write-view-element object stream bindings indent depth))))

(defun write-view-element (object stream bindings indent depth)
  (multiple-value-bind (local uri prefix) (xml-name object)
    (let* ((declared (copy-list (xml-namespace-declarations object)))
           (bindings (append declared bindings))
           (attributes '())
           (element-prefix nil))
      (flet ((bound (p) (cdr (assoc p bindings :test #'string=)))
             (declare-binding (p u)
               (setf declared (append declared (list (cons p u)))
                     bindings (cons (cons p u) bindings))))
        ;; the element's own name
        (cond (prefix
               (unless (equal (bound prefix) uri) (declare-binding prefix uri))
               (setf element-prefix (and (plusp (length prefix)) prefix)))
              ((equal (bound "") uri))
              ((setf element-prefix (and (plusp (length uri))
                                         (car (find uri bindings
                                                    :test (lambda (u b) (and (string= u (cdr b))
                                                                             (plusp (length (car b))))))))))
              (t (declare-binding "" uri)))
        ;; its attributes' names
        (dolist (spec (xml-attributes object))
          (destructuring-bind (a-local a-uri value &optional a-prefix) spec
            (let ((name (cond ((zerop (length a-uri)) a-local)
                              (t (let ((p (or (and a-prefix (equal (bound a-prefix) a-uri) a-prefix)
                                              (car (find a-uri bindings
                                                         :test (lambda (u b) (and (string= u (cdr b))
                                                                                  (plusp (length (car b))))))))))
                                   (unless p
                                     (setf p (or a-prefix (format nil "ns~d" (incf *prefixes-made*))))
                                     (declare-binding p a-uri))
                                   (format nil "~a:~a" p a-local))))))
              (push (cons name value) attributes)))))
      (let ((qname (if element-prefix (format nil "~a:~a" element-prefix local) local))
            (children (xml-children object)))
        (format stream "<~a" qname)
        (loop for (p . u) in declared
              do (if (string= p "") (write-string " xmlns=\"" stream) (format stream " xmlns:~a=\"" p))
                 (write-escaped-xml u stream t)
                 (write-char #\" stream))
        (loop for (name . value) in (nreverse attributes)
              do (format stream " ~a=\"" name)
                 (write-escaped-xml value stream t)
                 (write-char #\" stream))
        (cond ((null children) (write-string "/>" stream))
              ((and indent (notany #'stringp children))
               (write-char #\> stream)
               (dolist (child children)
                 (terpri stream)
                 (loop repeat (* indent (1+ depth)) do (write-char #\Space stream))
                 (write-view-node child stream bindings indent (1+ depth)))
               (terpri stream)
               (loop repeat (* indent depth) do (write-char #\Space stream))
               (format stream "</~a>" qname))
              (t (write-char #\> stream)
                 (dolist (child children) (write-view-node child stream bindings nil depth))
                 (format stream "</~a>" qname)))))))
