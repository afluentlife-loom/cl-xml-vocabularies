;;;; reader.lisp — Swift source → its code DOM, through swift-syntax.
;;;;
;;;; The XML is swift-xml-vocabularies' SwiftDocument.xml (SyntaxDOM.swift
;;;; states the shape): one element per syntax node, named by its friendly
;;;; tag or raw kind, @kind @start @end and the kind's attributes; `token'
;;;; elements holding their text; trivia beside its token, comments as
;;;; `comment' elements. string(/) is the file. Offsets count characters —
;;;; Unicode scalars, the code DOM's unit, which is what an SBCL string
;;;; index already is.
;;;;
;;;; A SNAPSHOT is one revision: the text, its XML, the XML parsed as a
;;;; scaffold document (what XPath runs over), and its elements in preorder
;;;; with the facts the editor needs — tag, attributes, range, parent.

(in-package #:cl-xml-vocabularies/swift-dom)

(defvar *swift-syntax-xml* nil
  "The swift-syntax-xml executable, as a pathname or namestring. NIL means
   discover it: $SWIFT_SYNTAX_XML, else the build products of the Swift
   package at $SWIFT_XML_VOCABULARIES or beside this system's root.")

(defun %swift-package-roots ()
  (remove nil
          (list (let ((e (uiop:getenv "SWIFT_XML_VOCABULARIES")))
                  (and e (plusp (length e)) (uiop:ensure-directory-pathname e)))
                (asdf:system-relative-pathname "cl-xml-vocabularies" "swift-xml-vocabularies/"))))

(defun swift-syntax-xml-program ()
  "The swift-syntax-xml executable to run, or an error naming where it was
   looked for and how to build it."
  (or (and *swift-syntax-xml* (probe-file *swift-syntax-xml*))
      (let ((e (uiop:getenv "SWIFT_SYNTAX_XML")))
        (and e (plusp (length e)) (probe-file e)))
      (loop for root in (%swift-package-roots)
            thereis (loop for config in '("release" "debug")
                          thereis (probe-file
                                   (merge-pathnames
                                    (format nil ".build/~A/swift-syntax-xml" config) root))))
      (error "swift-dom: no swift-syntax-xml executable. Build it in the Swift ~
              package (swift build --product swift-syntax-xml) and set ~
              $SWIFT_SYNTAX_XML or $SWIFT_XML_VOCABULARIES; looked under ~{~A~^, ~}"
             (mapcar #'namestring (%swift-package-roots)))))

(defun swift-xml (text &key path)
  "The canonical XML of Swift source TEXT, from swift-syntax-xml."
  (let ((args (list* (namestring (swift-syntax-xml-program))
                     (and path (list "--path" path)))))
    (multiple-value-bind (out err status)
        (with-input-from-string (in text)
          (uiop:run-program args :input in :output :string :error-output :string
                                 :ignore-error-status t
                                 :external-format :utf-8))
      ;; 0 a clean parse, 3 a recovered one (the XML carries the counts)
      (unless (member status '(0 3))
        (error "swift-dom: swift-syntax-xml exited ~D: ~A" status err))
      out)))

;;; ------------------------------------------------------------------
;;; The snapshot

(defstruct (selt (:constructor make-selt (tag kind start end attributes parent node)))
  "One element of a snapshot, by preorder index."
  tag kind start end
  attributes            ; ((name . value) ...) in document order, start/end excluded
  parent                ; element index, -1 for the file element
  node                  ; its scaffold node
  (children '()))

(defstruct (swift-snapshot (:conc-name snapshot-))
  text xml document
  (elements #() :type simple-vector)
  (index-of (make-hash-table :test 'eq))
  (missing 0) (unexpected 0))

(defun %attr (node name)
  (loop for a in (coerce (nav:attributes node) 'list)
        when (string= (nav:local-name a) name) return (nav:string-value a)))

(defun %element-p (node) (eq (nav:node-type node) :element))

(defun snapshot-from-xml (text xml)
  (let* ((doc (nav:parse-xml xml))
         (elements (make-array 64 :adjustable t :fill-pointer 0))
         (index-of (make-hash-table :test 'eq)))
    (labels ((walk (node parent)
               (let* ((attrs (loop for a in (coerce (nav:attributes node) 'list)
                                   for n = (nav:local-name a)
                                   unless (member n '("start" "end") :test #'string=)
                                     collect (cons n (nav:string-value a))))
                      (start (%attr node "start"))
                      (e (make-selt (nav:local-name node) (%attr node "kind")
                                    (parse-integer start) (parse-integer (%attr node "end"))
                                    attrs parent node))
                      (i (fill-pointer elements)))
                 (vector-push-extend e elements)
                 (setf (gethash node index-of) i)
                 (when (>= parent 0)
                   (push i (selt-children (aref elements parent))))
                 (loop for c in (coerce (nav:child-nodes node) 'list)
                       when (%element-p c) do (walk c i)))))
      (let ((root (find-if #'%element-p (coerce (nav:child-nodes doc) 'list))))
        (walk root -1)
        (let ((v (coerce elements 'simple-vector)))
          (loop for e across v do (setf (selt-children e) (nreverse (selt-children e))))
          ;; the parse's damage counts ride on the file element
          (let ((file (aref v 0)))
            (flet ((take (name)
                     (prog1 (parse-integer (cdr (assoc name (selt-attributes file) :test #'string=)))
                       (setf (selt-attributes file)
                             (remove name (selt-attributes file) :key #'car :test #'string=)))))
              (make-swift-snapshot :text text :xml xml :document doc :elements v
                                   :index-of index-of
                                   :missing (take "missing") :unexpected (take "unexpected")))))))))

(defun read-swift (text &key path)
  "Read Swift source TEXT as a snapshot. PATH becomes the file element's
   @path and @name, as written."
  (snapshot-from-xml text (swift-xml text :path path)))

(defun read-swift-file (pathname &key (path (file-namestring pathname)))
  (read-swift (uiop:read-file-string pathname :external-format :utf-8) :path path))

(defun swift-query (snapshot xpath)
  "XPath over SNAPSHOT's document: the result as the evaluator returns it."
  (xeval:evaluate-xpath xpath :environment
                        (xeval:make-environment :context-item (snapshot-document snapshot))))

;;; ------------------------------------------------------------------
;;; Element facts the span rules and the editor share

;; DECLARED, not derived: SB-EXT:*DERIVE-FUNCTION-TYPES* is NIL, so a
;; return type inferred here is not trusted by the files compiled after
;; this one. Without the declaration (MAKE-ARRAY (SNAPSHOT-COUNT ...))
;; cannot be shown to build a VECTOR — an undeclared dimension might be a
;; list of dimensions — which made editor.lisp's (COERCE ... 'SIMPLE-VECTOR)
;; a full WARNING, and a full WARNING is a COMPILE-FILE-ERROR here: the
;; system would not load at all from a cold cache.
(declaim (ftype (function (t) (values (integer 0) &optional)) snapshot-count))

(defun snapshot-count (s) (length (snapshot-elements s)))
(defun elt-at (s i) (aref (snapshot-elements s) i))
(defun elt-attr (s i name) (cdr (assoc name (selt-attributes (elt-at s i)) :test #'string=)))
(defun elt-tag (s i) (selt-tag (elt-at s i)))
(defun elt-kind (s i) (selt-kind (elt-at s i)))
(defun elt-start (s i) (selt-start (elt-at s i)))
(defun elt-end (s i) (selt-end (elt-at s i)))
(defun elt-parent (s i) (selt-parent (elt-at s i)))
(defun elt-children (s i) (selt-children (elt-at s i)))
(defun elt-token-p (s i) (string= (elt-tag s i) "token"))
(defun elt-comment-p (s i) (string= (elt-tag s i) "comment"))
(defun elt-syntax-children (s i)
  "I's children that are syntax nodes: neither tokens nor comments."
  (remove-if (lambda (k) (or (elt-token-p s k) (elt-comment-p s k))) (elt-children s i)))
