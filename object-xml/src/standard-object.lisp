;;;; object-xml/src/standard-object.lisp — the XML view any standard object
;;;; has without methods of its own, and reading one back.
;;;;
;;;; The mapping:
;;;;   the object       an element named by its class, in its class's
;;;;                    package's namespace (PACKAGE-NAMESPACE): the
;;;;                    package's own name when that is a URI, as this
;;;;                    repository's vocabularies are named, else
;;;;                    urn:x-common-lisp:package:NAME
;;;;   a slot holding   an attribute named by the slot, in no namespace.
;;;;   a value          Its text is the value itself when the slot is
;;;;                    declared a string and holds one, else the value as
;;;;                    Lisp prints it (standard syntax), so it reads back
;;;;                    the same: in an undeclared slot "Ada" is written
;;;;                    "\"Ada\"" and 42 is "42".
;;;;   a slot holding   a child element named by the slot, holding the
;;;;   objects          object's element, or each object's element in
;;;;                    order for a list (marked lisp:type="list", in
;;;;                    +LISP-NAMESPACE+, so a list of one reads back a list)
;;;;   an unbound slot  nothing
;;;; Names are the symbols' names, in lower case when they have no lower
;;;; case of their own (FIRST-NAME is first-name; |minValue| stays minValue).

(in-package #:cl-xml-vocabularies/object-xml)

(defparameter +lisp-namespace+ "urn:x-common-lisp"
  "The namespace of what the default view says about Lisp itself
(lisp:type=\"list\").")

(defparameter +package-namespace-prefix+ "urn:x-common-lisp:package:")

(defun package-namespace (package)
  "The namespace URI of PACKAGE's class names: its name when that is a URI
(it begins with a scheme, as urn:... or http://...), else
urn:x-common-lisp:package:NAME."
  (let ((name (package-name package)))
    (if (cl-ppcre:scan "^[A-Za-z][A-Za-z0-9+.-]*:" name)
        name
        (concatenate 'string +package-namespace-prefix+ name))))

(defun namespace-package (uri)
  "The package whose class names are in the namespace URI, or NIL."
  (if (uiop:string-prefix-p +package-namespace-prefix+ uri)
      (find-package (subseq uri (length +package-namespace-prefix+)))
      (find-package uri)))

(defun xml-local (symbol)
  "SYMBOL's name as an XML name: in lower case when it has no lower case."
  (let ((name (symbol-name symbol)))
    (if (some #'lower-case-p name) name (string-downcase name))))

(defun objects-p (value)
  "Does VALUE hold objects: a standard object, or a proper list of them?"
  (or (typep value 'standard-object)
      (and (consp value)
           (null (cdr (last value)))
           (every (lambda (v) (typep v 'standard-object)) value))))

(defun string-slot-p (slot)
  (let ((type (closer-mop:slot-definition-type slot)))
    (and (not (eq type t)) (subtypep type 'string))))

(defun slot-text (slot value)
  (if (and (stringp value) (string-slot-p slot))
      value
      (with-standard-io-syntax
        (let ((*print-readably* nil)) (prin1-to-string value)))))

(defun slot-from-text (slot text)
  (if (string-slot-p slot)
      text
      (with-standard-io-syntax
        (let ((*read-eval* nil)) (values (read-from-string text))))))

(defun object-slots (object)
  (let ((class (class-of object)))
    (closer-mop:ensure-finalized class)
    (closer-mop:class-slots class)))

;;; ── The view ────────────────────────────────────────────────────────

(defmethod xml-kind ((object standard-object)) :element)

(defmethod xml-name ((object standard-object))
  (let ((name (class-name (class-of object))))
    (values (xml-local name) (package-namespace (symbol-package name)) nil)))

(defmethod xml-attributes ((object standard-object))
  (loop for slot in (object-slots object)
        for name = (closer-mop:slot-definition-name slot)
        when (and (slot-boundp object name) (not (objects-p (slot-value object name))))
          collect (list (xml-local name) "" (slot-text slot (slot-value object name)) nil)))

(defstruct slot-element
  "A slot holding objects, in the default view: an element named by the slot."
  owner slot value)

(defmethod xml-children ((object standard-object))
  (loop for slot in (object-slots object)
        for name = (closer-mop:slot-definition-name slot)
        when (and (slot-boundp object name) (objects-p (slot-value object name)))
          collect (make-slot-element :owner object :slot name :value (slot-value object name))))

(defmethod xml-kind ((element slot-element)) :element)

(defmethod xml-name ((element slot-element))
  ;; In no namespace, as an attribute is: a slot's name is its class's
  ;; business, and a class named as a slot is never mistaken for it.
  (values (xml-local (slot-element-slot element)) "" nil))

(defmethod xml-attributes ((element slot-element))
  (and (listp (slot-element-value element))
       (list (list "type" +lisp-namespace+ "list" "lisp"))))

(defmethod xml-children ((element slot-element))
  (let ((value (slot-element-value element)))
    (if (listp value) value (list value))))

;;; ── Reading back ────────────────────────────────────────────────────

(defun find-slot (object local)
  (or (find local (object-slots object)
            :key (lambda (slot) (xml-local (closer-mop:slot-definition-name slot)))
            :test #'string=)
      (error "~a has no slot written ~a." (class-name (class-of object)) local)))

(defun read-object (node)
  "The standard object whose default view NODE (an element node) is: an
instance of the class it names (made with its initforms), each attribute its
slot's value, each child element its slot's object or list of objects."
  (let* ((package (namespace-package (nav:namespace-uri node)))
         (local (nav:local-name node))
         (symbol (and package (or (find-symbol local package) (find-symbol (string-upcase local) package))))
         (class (and symbol (find-class symbol nil))))
    (unless class
      (error "No class ~a in the namespace ~a." local (nav:namespace-uri node)))
    (let ((object (make-instance class)))
      (dolist (attribute (nav:attributes node))
        (when (string= (nav:namespace-uri attribute) "")
          (let ((slot (find-slot object (nav:local-name attribute))))
            (setf (slot-value object (closer-mop:slot-definition-name slot))
                  (slot-from-text slot (nav:string-value attribute))))))
      (dolist (child (nav:element-children node))
        (let ((slot (find-slot object (nav:local-name child)))
              (items (mapcar #'read-object (nav:element-children child)))
              (listp (find-if (lambda (a) (and (string= (nav:namespace-uri a) +lisp-namespace+)
                                               (string= (nav:local-name a) "type")
                                               (string= (nav:string-value a) "list")))
                              (nav:attributes child))))
          (setf (slot-value object (closer-mop:slot-definition-name slot))
                (if listp items (first items)))))
      object)))

(defun read-object-string (text)
  "The standard object whose default view TEXT is."
  (read-object (nav:document-element (nav:parse-xml text))))
