;;;; host.lisp — cl-xml-vocabularies/unicode's own host shim (internal record of 2026-12-12): the
;;;; three things the owned backend asked of the engine's host layer
;;;; (internal record of 2026-12-11 inventory: a synchronized EQUAL table, a weak EQ table, a
;;;; mutex), so the library depends on nothing in the engine. Each answers as
;;;; the engine's host layer did, per Lisp: on SBCL the very MAKE-HASH-TABLE
;;;; and SB-THREAD calls of src/host/facade.lisp; on CCL the mapping of
;;;; src/host/ccl.lisp (decision of 2026-12-11: :SYNCHRONIZED is CCL's :SHARED T
;;;; default; :WEAKNESS :KEY on an EQ table is :WEAK :KEY). Elsewhere a plain
;;;; table and no lock: correct for one thread, named here, not hidden.

(in-package #:cl-xml-vocabularies/unicode)

(defun %make-table (&key (test 'eql) weakness)
  "A hash table of TEST that any thread may read and write, weak on its keys
   when WEAKNESS is :KEY (an EQ table): what host:MAKE-HASH-TABLE* made with
   :SYNCHRONIZED T for the owned backend."
  #+sbcl (if weakness
             (make-hash-table :test test :weakness weakness :synchronized t)
             (make-hash-table :test test :synchronized t))
  #+ccl (if (and (eq weakness :key) (member test (list 'eq #'eq)))
            (make-hash-table :test test :weak :key :shared t)
            (make-hash-table :test test :shared t))
  #-(or sbcl ccl) (progn weakness (make-hash-table :test test)))

(defun %make-lock (name)
  "A mutex named NAME: SB-THREAD's on SBCL, CCL's lock on CCL; NIL elsewhere
   (%WITH-LOCK then holds nothing)."
  #+sbcl (sb-thread:make-mutex :name name)
  #+ccl (ccl:make-lock name)
  #-(or sbcl ccl) (progn name nil))

(defmacro %with-lock ((lock) &body body)
  "BODY with LOCK held, released however BODY exits."
  #+sbcl `(sb-thread:with-mutex (,lock) ,@body)
  #+ccl `(ccl:with-lock-grabbed (,lock) ,@body)
  #-(or sbcl ccl) `(progn ,lock ,@body))
