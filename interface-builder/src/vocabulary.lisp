;;;; interface-builder/src/vocabulary.lisp — the platforms, their vocabularies,
;;;; and the classes grown in them.
;;;;
;;;; A storyboard and a xib are one grammar under two file names; what decides
;;;; the classes is the platform, which the root's `type` names
;;;; (com.apple.InterfaceBuilder3.CocoaTouch.Storyboard.XIB: CocoaTouch). Each
;;;; platform has its own vocabulary package, a symbol home named by its URI
;;;; (urn:x-cl-xml-vocabularies:interface-builder:cocoa-touch), so a UIKit
;;;; `slider` and an AppKit `slider` are different classes.
;;;;
;;;; There is no schema. A class is defined the first time its element is met,
;;;; and a slot is added to it the first time one of its elements carries a
;;;; new attribute; CLOS brings the instances made before up to date. So the
;;;; classes are what the documents read so far have shown, and grow as more
;;;; are read.

(in-package #:cl-xml-vocabularies/interface-builder)

(defparameter *platforms*
  '(("Cocoa" . "cocoa") ("CocoaTouch" . "cocoa-touch")
    ("AppleTV" . "apple-tv") ("WatchKit" . "watch-kit"))
  "The platforms a root's type names, each to its vocabulary's name.")

(defun document-platform (type &optional pathname)
  "The platform of a document whose root's type is TYPE, as its vocabulary
names it (\"cocoa-touch\"); one not listed in *PLATFORMS* in lower case. With
no type, from PATHNAME's extension (a .xib is Cocoa's, a .storyboard
CocoaTouch's), else \"unknown\"."
  (let ((name (and type (nth-value 1 (cl-ppcre:scan-to-strings
                                      "^com\\.apple\\.InterfaceBuilder3?\\.([A-Za-z]+)\\." type)))))
    (cond (name (or (cdr (assoc (aref name 0) *platforms* :test #'string=))
                    (string-downcase (aref name 0))))
          ((and pathname (equal (pathname-type pathname) "xib")) "cocoa")
          ((and pathname (equal (pathname-type pathname) "storyboard")) "cocoa-touch")
          (t "unknown"))))

(defun platform-vocabulary (platform)
  "The package PLATFORM's element and attribute names are interned in, made
the first time: a symbol home only, named by its URI, using nothing."
  (let ((name (format nil "urn:x-cl-xml-vocabularies:interface-builder:~a" platform)))
    (or (find-package name) (make-package name :use '()))))

(defun namespace-package (uri)
  "The package a namespaced attribute's name is interned in: its namespace's,
named by the URI, made the first time."
  (or (find-package uri) (make-package uri :use '())))

;;; ── The objects ─────────────────────────────────────────────────────

(defclass ib-node () ()
  (:documentation "Anything an element holds besides text: an element or a comment."))

(defclass ib-comment (ib-node)
  ((text :initarg :text :accessor comment-text))
  (:documentation "A comment, as Interface Builder writes one above each scene."))

(defclass ib-element (ib-node)
  ((%children :initarg :children :initform '() :accessor element-children
              :documentation "Its elements and comments in order, and its text
as strings when it has any (a `string` element's).")
   (%order :initform '() :accessor element-attribute-order
           :documentation "The slots of the attributes it has, in the order
they are written.")
   (%namespaces :initarg :namespaces :initform '() :accessor element-namespaces
                :documentation "The namespaces declared on it, (PREFIX . URI)
in order; PREFIX \"\" for a default namespace."))
  (:documentation "An element of an Interface Builder document. Each element
name is a subclass, named in its platform's vocabulary, whose slots are its
attributes."))

(defclass ib-document ()
  ((platform :initarg :platform :reader document-platform-of)
   (root :initarg :root :accessor document-root))
  (:documentation "A storyboard or xib: its platform and its root element."))

(defun element-name (element)
  "ELEMENT's element name, as written."
  (symbol-name (class-name (class-of element))))

;;; ── Growing the classes ─────────────────────────────────────────────

(defvar *class-attributes* (make-hash-table :test 'eq)
  "Each element class grown here, to its attribute slots in the order first met.")

(defvar *growth-lock* (sb-thread:make-mutex :name "interface-builder classes")
  "Held while a class is defined or redefined.")

(defun element-class (symbol)
  "The class named SYMBOL, an element name in a vocabulary: defined, with no
attribute slots, the first time it is met."
  (or (find-class symbol nil)
      (sb-thread:with-recursive-lock (*growth-lock*)
        (or (find-class symbol nil)
            (progn (setf (gethash symbol *class-attributes*) '())
                   (define-element-class symbol '()))))))

(defun define-element-class (symbol slots)
  "Define (or redefine) the element class SYMBOL with a slot for each of SLOTS."
  (sb-mop:ensure-class symbol :direct-superclasses '(ib-element)
                              :direct-slots (mapcar (lambda (slot) (list :name slot)) slots)))

(defun ensure-attribute-slots (class-symbol slots)
  "CLASS-SYMBOL's class with a slot for each of SLOTS (attribute names'
symbols): redefined with those it lacks, appended in the order given."
  (let ((new (remove-if (lambda (slot) (member slot (gethash class-symbol *class-attributes*))) slots)))
    (when new
      (sb-thread:with-recursive-lock (*growth-lock*)
        (let* ((known (gethash class-symbol *class-attributes*))
               (all (append known (remove-if (lambda (slot) (member slot known)) new))))
          (unless (equal all known)
            (setf (gethash class-symbol *class-attributes*) all)
            (define-element-class class-symbol all)))))))

(defun vocabulary-classes (platform)
  "The element classes grown in PLATFORM's vocabulary so far, by name."
  (let ((package (platform-vocabulary platform)))
    (sort (loop for symbol being the hash-keys of *class-attributes*
                when (eq (symbol-package symbol) package) collect symbol)
          #'string< :key #'symbol-name)))

(defun class-attributes (class-symbol)
  "The attribute slots CLASS-SYMBOL's class has grown, in the order first met."
  (gethash class-symbol *class-attributes*))

;;; ── Attributes ──────────────────────────────────────────────────────

(defun attribute-slot (element name &optional uri)
  "The slot symbol of ELEMENT's attribute NAME (a local name), in its
vocabulary, or with URI in that namespace's package; interned."
  (intern name (if (and uri (plusp (length uri)))
                   (namespace-package uri)
                   (symbol-package (class-name (class-of element))))))

(defun ib-attribute (element name &optional uri)
  "The value of ELEMENT's attribute NAME (in namespace URI, if given), or NIL
when it has none."
  (let ((slot (attribute-slot element name uri)))
    (and (slot-exists-p element slot) (slot-boundp element slot) (slot-value element slot))))

(defun (setf ib-attribute) (value element name &optional uri)
  "Give ELEMENT the attribute NAME (in namespace URI, if given) with VALUE, a
string; a new one is written after those it has, and grows its class."
  (let ((slot (attribute-slot element name uri)))
    (ensure-attribute-slots (class-name (class-of element)) (list slot))
    (unless (member slot (element-attribute-order element))
      (setf (element-attribute-order element) (append (element-attribute-order element) (list slot))))
    (setf (slot-value element slot) value)))

(defun remove-ib-attribute (element name &optional uri)
  "ELEMENT without its attribute NAME."
  (let ((slot (attribute-slot element name uri)))
    (setf (element-attribute-order element) (remove slot (element-attribute-order element)))
    (when (slot-exists-p element slot)
      (slot-makunbound element slot))
    element))

(defun element-attributes (element)
  "ELEMENT's attributes in order, as (SLOT . VALUE)."
  (loop for slot in (element-attribute-order element)
        collect (cons slot (slot-value element slot))))

(defun make-ib-element (platform name &key attributes children)
  "A new element NAME of PLATFORM's vocabulary, its class grown as needed:
ATTRIBUTES a list of (NAME . VALUE) in the order they are written, CHILDREN
its elements, comments and text."
  (let* ((class-symbol (intern name (platform-vocabulary platform)))
         (element (make-instance (element-class class-symbol) :children children)))
    (loop for (attribute . value) in attributes
          do (setf (ib-attribute element attribute) value))
    element))
