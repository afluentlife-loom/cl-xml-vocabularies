;;;; test/records-equivalence.lisp — one interface, two expansions, equal
;;;; behaviour. Every cell runs against a :RELEASE and a :DEV definition
;;;; of the same declaration; the dev-only cells measure the property the
;;;; dev mode exists for (a slot change in a live image).
;;;;
;;;;   (records-equivalence:run)  =>  (:pass N :fail M :failures (...))

(defpackage #:records-equivalence
  (:use #:cl #:cl-xml-vocabularies/records)
  (:export #:run))

(in-package #:records-equivalence)

(defmacro define-both (base options &rest slots)
  "BASE-R in :release, BASE-D in :dev, from ONE declaration."
  (flet ((n (suffix) (intern (format nil "~A-~A" base suffix))))
    `(progn
       (define-record (,(n "R") (:mode :release) ,@(subst-include options "R")) ,@slots)
       (define-record (,(n "D") (:mode :dev) ,@(subst-include options "D")) ,@slots))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun subst-include (options suffix)
    (mapcar (lambda (o)
              (if (and (consp o) (eq (car o) :include))
                  (list :include (intern (format nil "~A-~A" (cadr o) suffix)))
                  o))
            options)))

(define-both pt ()
  (x 0 :type integer)
  (y 0 :type integer)
  (label "" :type string)
  (id nil :read-only t)
  (cache nil :equality nil))

(define-both pt3 ((:include pt))
  (z 0 :type integer))

(defun kit (suffix)
  (flet ((f (fmt) (intern (format nil fmt suffix) :records-equivalence)))
    (list :make (fdefinition (f "MAKE-PT-~A"))
          :make3 (fdefinition (f "MAKE-PT3-~A"))
          :x (fdefinition (f "PT-~A-X"))
          :label (fdefinition (f "PT-~A-LABEL"))
          :cache (fdefinition (f "PT-~A-CACHE"))
          :set-x (fdefinition `(setf ,(f "PT-~A-X")))
          :set-cache (fdefinition `(setf ,(f "PT-~A-CACHE")))
          :id-setter (f "PT-~A-ID")
          :copy (fdefinition (f "COPY-PT-~A"))
          :p (fdefinition (f "PT-~A-P"))
          :type (f "PT-~A") :type3 (f "PT3-~A")
          :z (fdefinition (f "PT3-~A-Z"))
          :cmp (f "PT-~A=") :suffix suffix)))

(defun signals-type-error-p (thunk)
  (handler-case (progn (funcall thunk) nil) (type-error () t)))

(defun cells (k)
  (macrolet ((c (name form) `(cons ,name (lambda () ,form))))
    (let ((make (getf k :make)))
      (list
       (c "defaults" (let ((p (funcall make)))
                       (and (eql 0 (funcall (getf k :x) p))
                            (equal "" (funcall (getf k :label) p)))))
       (c "setf reader" (let ((p (funcall make :x 1)))
                          (funcall (getf k :set-x) 5 p)
                          (eql 5 (funcall (getf k :x) p))))
       (c "setf type check" (signals-type-error-p
                             (lambda () (funcall (getf k :set-x) "no" (funcall make)))))
       (c "constructor type check" (signals-type-error-p (lambda () (funcall make :x "no"))))
       (c "read-only has no writer" (not (fboundp `(setf ,(getf k :id-setter)))))
       (c "predicate" (and (funcall (getf k :p) (funcall make))
                           (not (funcall (getf k :p) 3))))
       (c "copy is independent" (let* ((p (funcall make :x 1)) (q (funcall (getf k :copy) p)))
                                  (funcall (getf k :set-x) 9 q)
                                  (and (eql 1 (funcall (getf k :x) p)) (not (eq p q)))))
       (c "record= same values" (record= (funcall make :x 1 :label "a")
                                         (funcall make :x 1 :label "a")))
       (c "record= differs" (not (record= (funcall make :x 1) (funcall make :x 2))))
       (c "record= is case-sensitive" (not (record= (funcall make :label "abc")
                                                    (funcall make :label "ABC"))))
       (c "record= ignores :equality nil" (record= (funcall make :cache 1)
                                                   (funcall make :cache 2)))
       (c "hash consistent" (= (record-hash (funcall make :x 1 :cache 1))
                               (record-hash (funcall make :x 1 :cache 2))))
       (c "record table" (let ((tb (make-record-table)))
                           (setf (gethash (funcall make :x 3 :label "k") tb) :found)
                           (eq :found (gethash (funcall make :x 3 :label "k") tb))))
       (c "include: child is parent" (typep (funcall (getf k :make3) :z 1) (getf k :type)))
       (c "include: parent reader on child" (eql 4 (funcall (getf k :x) (funcall (getf k :make3) :x 4))))
       (c "include: parent /= child" (not (record= (funcall make) (funcall (getf k :make3)))))
       (c "include: child reader" (eql 7 (funcall (getf k :z) (funcall (getf k :make3) :z 7))))
       (c "NAME= agrees with record=, both ways"
          (let ((cmp (getf k :cmp)))
            (loop for (a b) in (list (list (funcall make :x 1 :label "a") (funcall make :x 1 :label "a"))
                                     (list (funcall make :x 1) (funcall make :x 2))
                                     (list (funcall make :label "abc") (funcall make :label "ABC"))
                                     (list (funcall make :cache 1) (funcall make :cache 2)))
                  always (eq (not (funcall cmp a b)) (not (record= a b))))))
       (c "NAME= is inline in release, notinline in dev"
          (eq (sb-int:info :function :inlinep (getf k :cmp))
              (if (equal (getf k :suffix) "R") 'inline 'notinline)))
       ;; internal record of 2026-11-21: a caller may read a record by slot NAME — the Rust
       ;; stylesheet printer reads the compiled XSLT-STYLESHEET so — which a
       ;; release struct answers; a dev record's one slot is its table
       (c "slot-value reads a declared slot" (eql 1 (slot-value (funcall make :x 1) 'x)))
       (c "setf slot-value writes it, and the reader sees it"
          (let ((p (funcall make :x 1)))
            (setf (slot-value p 'x) 6)
            (eql 6 (funcall (getf k :x) p))))
       (c "slot-boundp of a declared slot" (slot-boundp (funcall make) 'x))
       (c "slot-value of an undeclared name signals"
          (handler-case (progn (slot-value (funcall make) 'no-such-slot) nil) (error () t)))
       (c "include: slot-value reads a parent slot on a child"
          (eql 4 (slot-value (funcall (getf k :make3) :x 4) 'x)))
       (c "print #S" (let ((s (prin1-to-string (funcall make :x 1))))
                       (and (string= "#S(" (subseq s 0 3)) (search ":X 1" s))))))))

(defun dev-redefinition-cells ()
  "The property the dev mode exists for: a slot change in THIS image."
  (let* ((*package* (find-package :records-equivalence))
         (form1 '(define-record (rd (:mode :dev)) (a 1) (b 2)))
         (form2 '(define-record (rd (:mode :dev)) (a 1) (c 3 :type integer) (d 4))))
    ;; form2 removes B and adds C and D: the slot COUNT changes too, so a
    ;; layout keyed on any slot property would be caught (an earlier
    ;; swap of B for C kept the count, and a per-slot-layout mutant
    ;; passed it — 2026-10-05).
    (eval form1)
    (let* ((old (funcall 'make-rd :a 10))
           (caller (compile nil '(lambda (x y) (rd= x y))))
           (redefined (handler-case (progn (eval form2) t) (error (e) e))))
      (list
       (cons "redefine with a changed slot set: no error" (lambda () (eq t redefined)))
       (cons "old instance reads the new slot's default" (lambda () (eql 3 (funcall 'rd-c old))))
       (cons "…and by SLOT-VALUE of its name (internal record of 2026-11-21)" (lambda () (eql 3 (slot-value old 'c))))
       (cons "a removed slot's name no longer answers SLOT-VALUE (internal record of 2026-11-21)"
             (lambda () (handler-case (progn (slot-value old 'b) nil) (error () t))))
       (cons "removed slot's reader is retired" (lambda () (not (fboundp 'rd-b))))
       (cons "old record= new" (lambda () (record= old (funcall 'make-rd :a 10))))
       (cons "old hash = new hash" (lambda () (= (record-hash old) (record-hash (funcall 'make-rd :a 10)))))
       (cons "record= sees the new slot" (lambda () (not (record= old (funcall 'make-rd :a 10 :c 4)))))
       (cons "a caller compiled against RD= BEFORE the change sees the new slot"
             ;; the property an INLINED dev comparator would break: CALLER
             ;; was compiled when RD had no C, and must still compare C
             (lambda () (not (funcall caller (funcall 'make-rd :a 10 :c 4) (funcall 'make-rd :a 10 :c 5)))))))))

(defun run ()
  (let ((pass 0) (failures '()))
    (flet ((tally (prefix cells)
             (loop for (name . thunk) in cells
                   for ok = (handler-case (funcall thunk) (error (e) (list :error (princ-to-string e))))
                   do (if (and ok (not (and (consp ok) (eq (car ok) :error))))
                          (incf pass)
                          (push (list prefix name ok) failures)))))
      (tally :release (cells (kit "R")))
      (tally :dev (cells (kit "D")))
      (tally :dev-only (dev-redefinition-cells)))
    (list :pass pass :fail (length failures) :failures (nreverse failures))))
