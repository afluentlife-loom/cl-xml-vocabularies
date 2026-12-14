;;;; scheme-xpointer.lisp — XPointer xpointer() scheme.
;;;;
;;;; The original W3C `xpointer()` scheme (Candidate Rec 2002) hosted
;;;; an XPath 1.0 subset with three XPointer-only additions:
;;;;
;;;;   - range-to() and friends → return RANGE items (deferred here)
;;;;   - here() / origin()      → linking-context functions (stubbed)
;;;;   - Element extension: id() can resolve via any host-language ID,
;;;;     not just DTD-typed IDs
;;;;
;;;; We host the body as **XPath 3.1** — a superset of 1.0 along every
;;;; axis that matters for navigation. Any expression that worked under
;;;; the 2002 Candidate Rec still works; users additionally get maps,
;;;; arrays, HOF, regex, datetime, etc.
;;;;
;;;; Range-typed results, here(), and origin() are deferred until a
;;;; workload surfaces them.

(in-package #:cl-xml-vocabularies/xpointer)

(defun resolve-xpointer-scheme (body doc-root namespace-bindings)
  "Evaluate BODY as an XPath 3.1 expression with context item set to
   DOC-ROOT's document node. NAMESPACE-BINDINGS is an alist of
   (prefix . URI) accumulated from preceding xmlns() scheme parts.

   Returns the result sequence (a list of XDM items: nodes, atomic
   values, etc.) or NIL when the expression evaluates to the empty
   sequence."
  ;; Threaded 2026-08-30. This was a TODO reading "once that surface is
  ;; exposed ... most workloads (including this one) don't need
  ;; element-name namespace prefixes inside xpointer bodies", and both
  ;; halves had expired:
  ;;
  ;;   the surface   ENVIRONMENT-NAMESPACE-BINDINGS is a setf-able place
  ;;                 that copies the static context, and EVAL threads it
  ;;                 to NAV:*STATIC-NAMESPACE-BINDINGS* for every name
  ;;                 test. Nothing had to be built.
  ;;   the workload  addressing any XHTML document by structure needs a
  ;;                 prefix, because its elements are IN a namespace.
  ;;                 Every W3C document in specs/ is XHTML, so the moment
  ;;                 an xpointer() was aimed at one — which is what
  ;;                 surfaced this — EVERY xmlns()xpointer() pointer
  ;;                 failed with XPST0081, including the trivial ones.
  ;;
  ;; Bindings from the pointer come FIRST so a prefix declared by an
  ;; xmlns() part wins over an ambient one of the same name: Framework
  ;; §3.4 makes the namespace binding context a property of the pointer.
  (let* ((doc (%document-of doc-root))
         (env (cl-xml-vocabularies/eval::env-with-context-item
                cl-xml-vocabularies/eval::*environment*
                doc)))
    (when namespace-bindings
      (setf (cl-xml-vocabularies/eval::environment-namespace-bindings env)
            (append namespace-bindings
                    (cl-xml-vocabularies/eval::environment-namespace-bindings env))))
    (handler-case
        ;; EVALUATE-XPATH admits a foreign DOC-ROOT (a cxml-stp or FXML
        ;; document) into a piece copy (internal record of 2026-11-19) and hands its result
        ;; back as the caller's own nodes (NAV:ORIGIN-VALUE, internal record of 2026-11-19),
        ;; so a pointer locates nodes of the CALLER's document with no
        ;; mapping of its own here (internal record of 2026-11-19: internal record of 2026-11-19's, removed,
        ;; moved no cell).
        (let ((result (eval-:evaluate-xpath body :environment env)))
          (cond
            ((null result) nil)
            ((listp result) result)
            (t (list result))))
      (error (c)
        (xpointer-syntax-error
          "xpointer() expression ~S failed: ~A" body c)))))

(defun %document-of (node)
  "Return the document containing NODE — the xpointer evaluation
   context item. Delegates to the model-owned dom:root (2026-06-12:
   was an independent parent-walk, found by the M1 derivation-clone
   audit as a fourth root reimplementation)."
  (dom:root node))
