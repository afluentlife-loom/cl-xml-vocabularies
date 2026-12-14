;;;; resolver.lisp — top-level XPointer dispatch.
;;;;
;;;; Resolution flow per the W3C XPointer Framework, §3.2 "Shorthand
;;;; Pointer" and §3.3 "Scheme-Based Pointer":
;;;;
;;;;   1. If the pointer is a shorthand pointer (bare NCName), resolve
;;;;      via the host-language ID rule (xml:id always; @id for the
;;;;      registered host-language namespaces — XHTML by default).
;;;;
;;;;   2. Otherwise, process scheme-based parts left to right:
;;;;       - xmlns() parts contribute (prefix . URI) bindings; they
;;;;         don't return a result.
;;;;       - The first non-xmlns part that yields a non-empty result
;;;;         wins; subsequent parts are not attempted.
;;;;
;;;; The Framework permits unknown schemes — they're a no-op for
;;;; resolution. We ignore them with a soft warning.

(in-package #:cl-xml-vocabularies/xpointer)

(defun resolve-pointer (pointer document)
  "Resolve a parsed POINTER (as returned by PARSE-POINTER) against
   DOCUMENT. Returns:

     - For a successful element/node match: the located node, or
       (for xpointer() schemes returning multiple items) a list.
     - NIL on no match.

   DOCUMENT is the target document (the result of fn:doc, cxml:parse,
   etc.); the dom: protocol is used to walk it."
  (let ((root (or (and (eq (dom:node-type document) :document)
                       (dom:document-element document))
                  document)))
    (case (first pointer)
      (:shorthand
       (or (find-element-by-id root (second pointer))
           ;; Framework §3.2: "If no element information item is
           ;; identified by a shorthand pointer's NCName, the pointer
           ;; is in error."
           (error 'xpointer-unresolved :pointer pointer
                  :message (format nil "shorthand pointer ~S identifies nothing"
                                   (second pointer)))))
      (:scheme-based
       (resolve-scheme-based (second pointer) root))
      (t (xpointer-syntax-error "unknown pointer kind ~S" (first pointer))))))

(defun resolve-pointer-string (string document)
  "Convenience: PARSE-POINTER then RESOLVE-POINTER."
  (resolve-pointer (parse-pointer string) document))

(defun resolve-scheme-based (parts doc-root)
  "Walk PARTS, accumulating namespace bindings from xmlns() schemes
   and trying each substantive scheme until one succeeds.

   Returns the first non-empty resolution. Signals XPOINTER-UNRESOLVED
   when no part identifies anything — Framework §3.3 @no-part-identifies: \"If no pointer
   part identifies subresources, it is an error.\"

   It returned NIL until 2026-08-30, and XPOINTER-UNRESOLVED had been
   defined and EXPORTED since the module was written without one line
   ever signalling it — the same dead-condition shape XINCLUDE-UNRESOLVED
   was in before its own repair, found the same way: by reading the
   specification against the code rather than the code against itself."
  (let ((bindings nil))
    (dolist (part parts
             (error 'xpointer-unresolved :pointer parts
                    :message "no pointer part identified any subresource"))
      (let* ((scheme (pointer-scheme part))
             (prefix (car scheme))
             (local  (cdr scheme))
             (body   (pointer-body part)))
        (cond
          ;; xmlns() — unprefixed scheme
          ((and (null prefix) (equal local "xmlns"))
           (push (parse-xmlns-scheme-body body) bindings))
          ;; element() — unprefixed scheme
          ((and (null prefix) (equal local "element"))
           (let ((r (resolve-element-scheme body doc-root)))
             (when r (return-from resolve-scheme-based r))))
          ;; xpointer() — unprefixed scheme
          ((and (null prefix) (equal local "xpointer"))
           ;; REVERSE, not NREVERSE (internal record of 2026-12-03): NREVERSE left BINDINGS
           ;; holding its last cell alone, so a part after one that
           ;; identified nothing lost every binding but the latest — the
           ;; Framework's §3.4 binds them for "all pointer parts to the
           ;; right".
           (let ((r (resolve-xpointer-scheme body doc-root
                                              (reverse bindings))))
             (when r
               (return-from resolve-scheme-based
                 (if (and (listp r) (null (rest r))) (first r) r)))))
          ;; Unknown scheme — log + continue. §3.3 @unknown-scheme-continues: "If the XPointer
          ;; processor does not support the scheme used in a pointer
          ;; part, it skips that pointer part."
          (t
           (warn "xpointer: unknown scheme ~A~@[:~A~] — skipping"
                 (or prefix local) (and prefix local))))))))
