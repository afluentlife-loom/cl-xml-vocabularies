;;;; test/host-hash-tables-tests.lisp — the gate label host-hash-tables (internal record of 2026-12-11, decision
;;;; 2409): what host:make-hash-table* gives, run on EVERY Lisp the host layer has a backend
;;;; for. It needs cl-xml-vocabularies/host and nothing else, so CCL runs it too, before the
;;;; engine loads there (internal record of 2026-12-11 instruments/cells-ccl.lisp).
;;;;
;;;;   weak-key      a key-weak EQ table drops keys nothing else holds after full
;;;;                 collections, and keeps the one a live reference holds; on CCL,
;;;;                 making one has turned the ephemeral collector off (internal record of 2026-12-13);
;;;;   kinds         every :WEAKNESS kind (NIL :KEY :VALUE :KEY-AND-VALUE
;;;;                 :KEY-OR-VALUE), synchronized or not, on EQ, EQUAL and a test
;;;;                 named by host:define-hash-table-test, makes a table that
;;;;                 stores and finds;
;;;;   refused       a bogus kind is refused (on CCL with host:unsupported, the
;;;;                 backend's REFUSAL; on SBCL by SBCL itself);
;;;;   threads       4 threads x 5000 writes and reads on one synchronized EQUAL
;;;;                 table: every write reads back, in its thread and after all
;;;;                 have joined.
;;;;
;;;; Each cell is (LABEL OK DETAIL). RUN returns (values PASS FAIL SKIP).

(defpackage #:host-hash-tables-tests
  (:use #:cl)
  (:local-nicknames (#:host #:cl-xml-vocabularies/host))
  (:export #:run))

(in-package #:host-hash-tables-tests)

(defun ci-equal (a b)
  "A named test, as records.lisp's RECORD= is one: strings, case-blind."
  (and (stringp a) (stringp b) (string-equal a b)))

(defun ci-hash (x)
  "CI-EQUAL's hash."
  (sxhash (string-downcase x)))

(host:define-hash-table-test ci-equal ci-hash)

(defparameter *kinds* '(nil :key :value :key-and-value :key-or-value)
  "SBCL's weakness kinds, and NIL for none.")

(defun fill-with-dead-keys (table n)
  "Put N fresh conses into TABLE as keys, holding none of them after the return.
   NOTINLINE, so no caller's frame keeps one."
  (dotimes (i n) (setf (gethash (list i) table) i))
  (values))

(declaim (notinline fill-with-dead-keys))

(defun weak-key-cells ()
  "The weak-key cells."
  (let* ((table (host:make-hash-table* :test 'eq :weakness :key :synchronized t))
         (live (list :live)))
    (setf (gethash live table) :kept)
    (fill-with-dead-keys table 100)
    (let ((before (hash-table-count table)))
      (dotimes (i 3) (host:full-gc))
      ;; a weak table may count an entry until it is next touched
      (let ((after (let ((n 0)) (maphash (lambda (k v) (declare (ignore k v)) (incf n)) table) n)))
        (list (list "weak-key: dead keys dropped after full GCs"
                    (and (= before 101) (< after 10))
                    (format nil "~d entries before, ~d after three full GCs (100 dead keys, 1 live)"
                            before after))
              (list "weak-key: the live key stays"
                    (eq (gethash live table) :kept)
                    (format nil "~s" (gethash live table)))
              ;; CCL's key-weak table races the ephemeral collector of a kernel
              ;; without master's fix (internal record of 2026-12-13, internal record of 2026-12-13, internal record of 2026-12-13;
              ;; data/host-differences.sexp ccl-weak-key-table-gc-race): once one
              ;; is made, the collector is off there, and left as it was (on, in a
              ;; fresh image) where the kernel carries the fix
              #+ccl (multiple-value-bind (fixed why)
                        (funcall (find-symbol "%KERNEL-WEAK-FIX-P" "CL-XML-VOCABULARIES/HOST"))
                      (list (format nil "weak-key: on CCL, a key-weak table leaves the ephemeral collector ~
                                         on where the kernel carries the fix, else turns it off")
                            (if fixed (ccl:egc-enabled-p) (not (ccl:egc-enabled-p)))
                            (format nil "~a; egc-enabled-p ~s" why (ccl:egc-enabled-p)))))))))

(defun kind-cell (test weakness synchronized)
  "One kinds cell: the table made, a key stored and found by an equal key."
  (let ((label (format nil "kinds: ~(~s~) :weakness ~(~s~) :synchronized ~(~s~)"
                       test weakness synchronized)))
    (handler-case
        (let ((table (host:make-hash-table* :test test :weakness weakness
                                            :synchronized synchronized))
              (key (if (eq test 'eq) :key "Key"))
              (probe (if (eq test 'eq) :key (if (eq test 'ci-equal) "KEY" (copy-seq "Key")))))
          (setf (gethash key table) 1)
          (list label (eql (gethash probe table) 1)
                (format nil "~s -> ~s" probe (gethash probe table))))
      (error (e) (list label nil (format nil "~a: ~a" (type-of e) e))))))

(defun refused-cells ()
  "The refused cells."
  (let ((condition (handler-case (progn (host:make-hash-table* :test 'eq :weakness :bogus) nil)
                     (error (e) e))))
    (list (list "refused: :weakness :bogus signals an error"
                (typep condition 'error)
                (format nil "~a" (and condition (type-of condition))))
          (if (string= (lisp-implementation-type) "SBCL")
              (list "refused: on CCL, host:unsupported" :skip "SBCL refuses with its own error")
              (list "refused: on CCL, host:unsupported"
                    (typep condition 'host:unsupported)
                    (format nil "~a" condition))))))

(defun thread-cells (&key (threads 4) (writes 5000))
  "The threads cell: THREADS threads, each WRITES distinct keys written and read back."
  (let* ((table (host:make-hash-table* :test 'equal :synchronized t))
         (workers (loop for th below threads
                        collect (let ((th th))
                                  (host:make-thread
                                   (lambda ()
                                     (let ((misses 0))
                                       (dotimes (i writes)
                                         (let ((key (format nil "~d-~d" th i)))
                                           (setf (gethash key table) i)
                                           (unless (eql (gethash key table) i) (incf misses))))
                                       misses))
                                   :name (format nil "host-hash-tables ~d" th)))))
         (misses (loop for w in workers sum (or (host:join-thread w :default 1 :timeout 120) 1)))
         (after (loop for th below threads
                      sum (loop for i below writes
                                count (eql (gethash (format nil "~d-~d" th i) table) i)))))
    (list (list (format nil "threads: ~d x ~d writes on one synchronized EQUAL table all read back"
                        threads writes)
                (and (zerop misses) (= after (* threads writes))
                     (= (hash-table-count table) (* threads writes)))
                (format nil "~d misses in the threads, ~d of ~d read back after the joins, count ~d"
                        misses after (* threads writes) (hash-table-count table))))))

(defun cells ()
  "Every cell."
  (append (weak-key-cells)
          (loop for test in '(eq equal ci-equal)
                append (loop for weakness in *kinds*
                             append (loop for synchronized in '(t nil)
                                          collect (kind-cell test weakness synchronized))))
          (refused-cells)
          (thread-cells)))

(defun run (&key (stream *standard-output*) verbose)
  "Run every cell; print each failure (and each skip) with its detail, and with
   VERBOSE each pass too; return (values PASS FAIL SKIP)."
  (let ((pass 0) (fail 0) (skip 0))
    (dolist (c (cells))
      (destructuring-bind (label ok detail) c
        (cond ((eq ok :skip) (incf skip) (format stream "~&  SKIP ~a: ~a~%" label detail))
              (ok (incf pass)
                  (when verbose (format stream "~&  PASS ~a: ~a~%" label detail)))
              (t (incf fail) (format stream "~&  FAIL ~a: ~a~%" label detail)))))
    (format stream "~&host-hash-tables (~a ~a): pass ~d fail ~d skip ~d~%"
            (lisp-implementation-type) (lisp-implementation-version) pass fail skip)
    (values pass fail skip)))
