;;;; builtins.lisp — XSLT 2.0 built-in template rules (§6.6).
;;;;
;;;; When no user template matches a node, XSLT falls back to these
;;;; defaults:
;;;;   element / document  →  apply-templates to children, preserving mode
;;;;   text / attribute    →  copy the string value
;;;;   comment / PI        →  nothing
;;;;   namespace           →  nothing

(in-package #:cl-xml-vocabularies/xslt)

(defun apply-builtin-template (node ctx)
  ;; XSLT 3.0 §6.7: the built-in rule for an ATOMIC VALUE copies it to
  ;; the result. Everything below asks NODE-TYPE first, which has no
  ;; method for an integer — `<xsl:apply-templates select="1 to 10"/>`
  ;; with no matching template raised a no-applicable-method instead of
  ;; emitting `12345678910`. Unreachable until apply-templates started
  ;; selecting non-nodes, and then reachable by every such stylesheet
  ;; that leaves one item unmatched.
  (unless (nav:node-p node)
    (return-from apply-builtin-template
      (append-text (transform-context-builder ctx)
                   (cl-xml-vocabularies/fn::to-xpath-string node))))
  (ecase (nav:node-type node)
    ((:document :element)
     ;; A STREAMED node's children are read once, through the door
     ;; (streamed.lisp), positions counted as they arrive.
     (when (streamed-open-node-p node)
       (return-from apply-builtin-template
         (streamed-on-no-match node ctx (transform-context-mode ctx) :default)))
     ;; one runtime and one sub-context for the children's dispatches,
     ;; refilled per child (internal record of 2026-12-02 R1): the frame of this loop's depth,
     ;; which every loop at it shares, a one-child loop too (DISPATCH-FRAME,
     ;; internal record of 2026-12-02 R1)
     (let* ((children (nav:child-nodes node))
            (mode (transform-context-mode ctx))
            (size (length children))
            (frame (dispatch-frame)))
       (loop for child in children
             for pos from 1
             do (apply-template-to-node child ctx
                                        :mode mode
                                        :position pos
                                        :size size
                                        :frame frame))))
    ((:text :attribute)
     (append-text (transform-context-builder ctx)
                  (nav:string-value node)))
    ((:comment :processing-instruction :namespace :unknown)
     nil)))
