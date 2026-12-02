;;;; laws.lisp — one exhaustive checker for every algebra in the kernel.
;;;;
;;;; A law is (NAME ARITY FUNCTION): FUNCTION takes ARITY elements
;;;; (after an optional CONTEXT, such as the lattice or type system
;;;; being judged) and answers T when the law HOLDS for that tuple.
;;;; CHECK-LAWS walks every tuple of the given elements for every law
;;;; and returns the violations as (NAME . TUPLE), so a red result
;;;; names the law AND the witness.
;;;;
;;;; WHY A TABLE AND NOT A LOOP PER CHECKER. The first version of each
;;;; checker was one function with nine to fifteen laws inlined in
;;;; nested dolists — correct, exhaustive, and cc 21, 27 and 30 on
;;;; the complexity ratchet's first look (2026-09-07). A law per
;;;; function keeps each one readable in isolation and lets an
;;;; instantiation check its OWN algebra with the same driver.

(in-package #:cl-xml-vocabularies/typing-kernel)

(defun check-laws (laws elements &key context)
  "Every (NAME . TUPLE) for which a law in LAWS fails over ELEMENTS,
   exhaustively. CONTEXT, when given, is passed to each law before
   the tuple."
  (let ((violations '()))
    (dolist (law laws)
      (destructuring-bind (name arity fn) law
        (labels ((walk (k tuple)
                   (if (zerop k)
                       (let ((args (reverse tuple)))
                         (unless (apply fn (if context (cons context args) args))
                           (push (cons name args) violations)))
                       (dolist (e elements)
                         (walk (1- k) (cons e tuple))))))
          (walk arity '()))))
    (nreverse violations)))
