;;;; cxml-navigator.lisp — Navigator protocol methods for CXML DOM nodes.
;;;;
;;;; CXML and FXML have identical DOM APIs but separate class hierarchies
;;;; (dom:node ≠ fxml.dom:node). These methods delegate to native CXML
;;;; accessors so XPath evaluation works on either DOM implementation.
;;;;
;;;; Each method mirrors its FXML counterpart in navigator.lisp.

(defpackage #:cl-xml-vocabularies/dom/cxml
  (:use #:cl)
  (:local-nicknames
    (#:nav  #:cl-xml-vocabularies/dom)  ; our navigator generics
    (#:cdom #:dom)))                     ; CXML's DOM package

(in-package #:cl-xml-vocabularies/dom/cxml)

;;; ===================================================================
;;; Node identity
;;; ===================================================================

(defmethod nav:node-p ((x cdom:node)) t)

;;; ===================================================================
;;; Node type
;;; ===================================================================

(defmethod nav:node-type ((n cdom:document))              :document)
(defmethod nav:node-type ((n cdom:element))               :element)
(defmethod nav:node-type ((n cdom:attr))                  :attribute)
(defmethod nav:node-type ((n cdom:text))                  :text)
(defmethod nav:node-type ((n cdom:comment))               :comment)
(defmethod nav:node-type ((n cdom:processing-instruction)) :processing-instruction)
(defmethod nav:node-type ((n cdom:node))                  :unknown)

;;; ===================================================================
;;; Names and namespaces
;;; ===================================================================

(defmethod nav:local-name ((n cdom:node))
  (or (cdom:local-name n) (cdom:node-name n) ""))

(defmethod nav:local-name ((n cdom:document)) nil)
(defmethod nav:local-name ((n cdom:text))     nil)
(defmethod nav:local-name ((n cdom:comment))  nil)

(defmethod nav:namespace-uri ((n cdom:node))     (or (cdom:namespace-uri n) ""))
(defmethod nav:namespace-uri ((n cdom:document)) "")
(defmethod nav:namespace-uri ((n cdom:text))     "")
(defmethod nav:namespace-uri ((n cdom:comment))  "")

(defmethod nav:qualified-name ((n cdom:node)) (or (cdom:node-name n) ""))

;;; ===================================================================
;;; Tree structure
;;; ===================================================================

(defmethod nav:parent-node ((n cdom:node)) (cdom:parent-node n))
(defmethod nav:parent-node ((n cdom:attr)) (cdom:owner-element n))

(defun cdom-children-list (node)
  "Return child nodes of a CXML NODE as a CL list."
  (let ((children (cdom:child-nodes node))
        (result '()))
    (cdom:do-node-list (child children)
      (push child result))
    (nreverse result)))

(defmethod nav:child-nodes ((n cdom:element))  (cdom-children-list n))
(defmethod nav:child-nodes ((n cdom:document)) (list (cdom:document-element n)))
(defmethod nav:child-nodes ((n cdom:node))     nil)

(defmethod nav:document-element ((d cdom:document))
  (cdom:document-element d))

;;; ===================================================================
;;; Attributes
;;; ===================================================================

(defmethod nav:attributes ((n cdom:element))
  (let ((attrs (cdom:attributes n))
        (result '()))
    (when attrs
      (cdom:do-node-map (attr attrs)
        ;; Exclude xmlns declarations
        (unless (equal (cdom:namespace-uri attr)
                       "http://www.w3.org/2000/xmlns/")
          (push attr result))))
    (nreverse result)))

(defmethod nav:attributes ((n cdom:node)) nil)

;;; ===================================================================
;;; String value — XPath string-value of a node
;;; ===================================================================

(defmethod nav:string-value ((n cdom:element))
  (with-output-to-string (s)
    (labels ((collect (node)
               (cdom:do-node-list (child (cdom:child-nodes node))
                 (cond ((or (cdom:text-node-p child)
                            (cdom:cdata-section-p child))
                        (write-string (cdom:data child) s))
                       ((cdom:element-p child)
                        (collect child))))))
      (collect n))))

(defmethod nav:string-value ((n cdom:attr))                  (cdom:value n))
(defmethod nav:string-value ((n cdom:text))                  (cdom:data n))
(defmethod nav:string-value ((n cdom:comment))               (cdom:data n))
(defmethod nav:string-value ((n cdom:processing-instruction)) (cdom:data n))

(defmethod nav:string-value ((n cdom:document))
  (let ((root (cdom:document-element n)))
    (if root (nav:string-value root) "")))
