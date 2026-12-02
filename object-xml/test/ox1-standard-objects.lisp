;;;; object-xml/test/ox1-standard-objects.lisp — OX1: standard objects with
;;;; no methods of their own, as XML.
;;;;   XPath over them answers as over the XML they are written as;
;;;;   written and read back, they are the same objects (written the same);
;;;;   a graph with a cycle is refused, not walked forever.

(defpackage #:cl-xml-vocabularies/object-xml/test
  (:use #:cl #:cl-xml-vocabularies/object-xml)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom))
  (:export #:run))

(in-package #:cl-xml-vocabularies/object-xml/test)

(defvar *results* '())

(defun check (name expected thunk)
  (let ((got (handler-case (funcall thunk) (error (e) (list :error (princ-to-string e))))))
    (push (equal got expected) *results*)
    (format t "~&  ~:[x~;+~]  ~a~:[~%       expected ~s~%            got ~s~;~2*~]~%"
            (equal got expected) name (equal got expected) expected got)))

(defclass person ()
  ((name :initarg :name :type string)
   (age :initarg :age)
   (tags :initarg :tags)
   (friends :initarg :friends)
   (pet :initarg :pet)))

(defclass pet ()
  ((species :initarg :species :type string)))

(defun people ()
  (make-instance 'person :name "Ada" :age 36 :tags '(:maths :engines)
                         :pet (make-instance 'pet :species "cat")
                         :friends (list (make-instance 'person :name "Charles" :age 45)
                                        (make-instance 'person :name "Mary" :age 29))))

(defparameter +namespace+ "urn:x-common-lisp:package:CL-XML-VOCABULARIES/OBJECT-XML/TEST")

(defun strings (result)
  "An XPath result as strings: a node's string value, an atom printed."
  (mapcar (lambda (item) (if (nav:node-p item) (nav:string-value item) (princ-to-string item)))
          (if (listp result) result (list result))))

(defun run ()
  "OX1. Return the number passed and the number failed."
  (setf *results* '())
  (let ((ada (people))
        (ns `(("p" . ,+namespace+))))
    (check "a standard object's element: its class's name in its package's namespace"
           (list "person" +namespace+)
           (lambda () (let ((root (nav:document-element (object-document ada))))
                        (list (nav:local-name root) (nav:namespace-uri root)))))
    (check "XPath over the objects: the people, in document order"
           '("Ada" "Charles" "Mary")
           (lambda () (strings (object-xpath "//p:person/@name" ada :namespaces ns))))
    (check "a slot of an undeclared type holds the value as Lisp prints it"
           '("36" "(:MATHS :ENGINES)")
           (lambda () (strings (object-xpath "(/p:person/@age, /p:person/@tags)" ada :namespaces ns))))
    (check "objects in a slot are its element's children; a list is marked as one"
           '("Charles" "list")
           (lambda () (strings (object-xpath "(p:person/friends/p:person[1]/@name, p:person/friends/@*:type)"
                                             ada :namespaces ns))))
    (check "axes and predicates: the friends older than 40, and whose friends they are"
           '("Charles" "Ada")
           (lambda () (strings (object-xpath "(//p:person[@age > 40]/@name, //p:person[@age > 40]/../../@name)"
                                             ada :namespaces ns))))
    (check "a node of the view is the object it shows"
           t
           (lambda () (eq (node-object (first (object-xpath "//p:pet" ada :namespaces ns)))
                          (slot-value ada 'pet))))
    (let* ((text (object-xml-string ada))
           (back (read-object-string text)))
      (check "written and read back, the same objects"
             (list "Ada" 36 '(:maths :engines) "cat" '("Charles" "Mary") 'person)
             (lambda () (list (slot-value back 'name) (slot-value back 'age) (slot-value back 'tags)
                              (slot-value (slot-value back 'pet) 'species)
                              (mapcar (lambda (p) (slot-value p 'name)) (slot-value back 'friends))
                              (class-name (class-of back)))))
      (check "and written the same again" text (lambda () (object-xml-string back)))
      (check "XPath over the written text answers as over the objects"
             (strings (object-xpath "string-join(//p:person/@name, ',')" ada :namespaces ns))
             (lambda ()
               (strings (cl-xml-vocabularies/eval:evaluate-xpath
                         (coerce "string-join(//p:person/@name, ',')" '(simple-array character (*)))
                         :environment (cl-xml-vocabularies/eval:make-environment
                                       :context-item (nav:parse-xml text) :namespace-bindings ns))))))
    (let ((loop-person (make-instance 'person :name "Loop")))
      (setf (slot-value loop-person 'friends) (list loop-person))
      (check "a graph with a cycle is refused when the cycle is reached"
             :refused
             (lambda () (handler-case (progn (object-xpath "count(//*)" loop-person) :walked)
                          (object-graph-cycle () :refused))))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))
