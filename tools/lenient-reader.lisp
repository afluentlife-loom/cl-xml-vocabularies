;;;; lenient-reader.lisp — a non-interning, fault-tolerant s-expr reader.
;;;;
;;;; The CL reader is an INTERNER, not a parser: `pkg:sym` demands that
;;;; PKG exist and SYM be external, `#.` wants read-eval, etc. — so it
;;;; can only read code whose full environment is loaded, and one
;;;; unresolvable token aborts the whole form. That is why the source
;;;; substrate (source-forms) was blind to unloaded systems.
;;;;
;;;; Since 2026-10-02 this is a PROJECTION of cl-xml-vocabularies/
;;;; source-parse, the project's one lexical reader of Lisp source (spans,
;;;; comments at every depth, never interns), rather than a reader of its
;;;; own: three lexical readers had grown — this one, rev-uri's, and
;;;; source-parse — and this one now projects the third (narrative
;;;; citation-graph-on-edit-2026-10). The shape this file returns is
;;;; unchanged, and was held to the former implementation over every
;;;; tracked file before the switch: what source-forms (and through it
;;;; dead-code-guard, boundary-audit, derivation-clones) computes from it.
;;;;
;;;; Fidelity is scoped to what the code-map tools need: list structure,
;;;; operator names, parameter names, string literals, and #'/' quoting.
;;;; Atoms are STOKs (symbol tokens: package-string + name-string) or CL
;;;; strings. It is NOT a conforming reader.
;;;;
;;;;   (lr:read-forms text) => (values top-level-forms n-recoveries)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "CL-XML-VOCABULARIES/SOURCE-PARSE")
    (asdf:load-system "cl-xml-vocabularies/source-parse")))

(defpackage #:lenient-reader
  (:use #:cl)
  (:nicknames #:lr)
  (:local-nicknames (#:sp #:cl-xml-vocabularies/source-parse))
  (:export #:read-forms
           #:stok #:stok-p #:make-stok #:stok-name #:stok-package
           #:sym-name= #:stok-fqn))

(in-package #:lenient-reader)

(defstruct (stok (:constructor make-stok (name &optional package))
                 (:print-object %print-stok))
  (name "" :type string)
  (package nil))                       ; string | NIL (unqualified) | :keyword

(defun stok-fqn (s)
  "PKG:NAME rendering (package-qualified or bare), for id-shaped compares."
  (let ((p (stok-package s)))
    (cond ((eq p :keyword) (format nil ":~A" (stok-name s)))
          (p (format nil "~A:~A" p (stok-name s)))
          (t (stok-name s)))))

(defun %print-stok (s stream) (format stream "#t~A" (stok-fqn s)))

(defun sym-name= (tok name)
  "T iff TOK is a STOK whose name matches NAME (case-insensitive)."
  (and (stok-p tok) (string-equal (stok-name tok) name)))

;;; ── the projection ─────────────────────────────────────────────────

(defparameter +prefix-names+
  '((:quote . "QUOTE") (:backquote . "QUASIQUOTE") (:unquote . "UNQUOTE")
    (:unquote-splicing . "UNQUOTE-SPLICING") (:function . "FUNCTION"))
  "A reader-macro prefix → the operator its form is read as.")

(defun %code-children (node)
  (remove-if (lambda (c) (member (sp:node-kind c) '(:comment :block-comment)))
             (sp:node-children node)))

(defun %char-stok (node)
  "#\\x as an opaque STOK, never an operator: CHAR-<name> for a named or
alphabetic character (CHAR-Space, CHAR-a), else CHAR."
  (let ((name (or (sp:node-name node) "")))
    (if (and (plusp (length name)) (alpha-char-p (char name 0)))
        (make-stok (format nil "CHAR-~A"
                           (subseq name 0 (or (position-if-not
                                               (lambda (c) (or (alphanumericp c) (member c '(#\- #\_))))
                                               name :start 1)
                                              (length name)))))
        (make-stok "CHAR"))))

(defun %project (source node)
  "NODE as a lenient form: a list, a STOK, a string — or :SKIP for what the
reader leaves out (comments, a #n# reference, a stray close)."
  (case (sp:node-kind node)
    ((:list :vector)
     (loop for c in (%code-children node)
           for f = (%project source c)
           unless (eq f :skip) collect f))
    (:token (make-stok (sp:node-name node)
                       (let ((p (sp:node-package node)))
                         (if (eq p :uninterned) nil p))))
    (:string (sp:node-text node))
    (:char (%char-stok node))
    ((:quote :backquote :unquote :unquote-splicing :function)
     (let ((form (car (last (%code-children node)))))
       (list (make-stok (cdr (assoc (sp:node-kind node) +prefix-names+)))
             (if form (%project source form) (make-stok "")))))
    ;; #. #n= #S #P #nA: the form they govern; #+/#-: the form, its test dropped
    ((:read-eval :label :feature)
     (let ((form (car (last (%code-children node)))))
       (if form (%project source form) :skip)))
    (:dispatch
     (let ((form (car (last (%code-children node)))))
       (if form
           (%project source form)
           ;; #xFF #*101 #b1: the token after the #
           (make-stok (string-upcase (subseq (sp:node-source-text source node) 1))))))
    (t :skip)))

(defun read-forms (string)
  "Parse STRING into (values TOP-LEVEL-FORMS N-RECOVERIES). Never signals:
a stray close or a form the text ends inside counts as a recovery."
  (let* ((source (sp:parse-source string))
         (recover (if (sp:source-recovered-p source) 1 0))
         (forms '()))
    (dolist (n (sp:source-forms source))
      (cond ((member (sp:node-kind n) '(:comment :block-comment)))
            ((eq (sp:node-kind n) :error) (incf recover))
            (t (let ((f (%project source n)))
                 (if (eq f :skip) (incf recover) (push f forms))))))
    (values (nreverse forms) recover)))
