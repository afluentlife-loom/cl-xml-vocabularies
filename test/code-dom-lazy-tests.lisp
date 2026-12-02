;;;; code-dom-lazy-tests.lisp — the code DOM stays LAZY under `//'
;;;; (narrative code-dom-lazy-descendants-2026-10). A projected file makes
;;;; its text and comment nodes on the first NAV:CHILD-NODES of each node;
;;;; a query whose steps can match only elements must make none, and must
;;;; answer exactly what it answers when every node is made.
;;;;
;;;; CELLS
;;;;   Z0 floor        >= *FLOOR* files
;;;;   Z1 lazy         on a fresh document, the element-only battery makes 0
;;;;                   gap nodes — and finds something (non-vacuous)
;;;;   Z2 equivalent   on a sample, a wider battery (node(), text(),
;;;;                   comment(), positional, unions whose ORDER matters)
;;;;                   answers the same as the REFERENCE engine (lazy
;;;;                   answers and element-only paths off) — nodes compared
;;;;                   by identity, on the same tree
;;;; Each has a known-bad that turns it red (RUN).

(defpackage #:code-dom-lazy-tests
  (:use #:cl)
  (:local-nicknames (#:cd #:cl-xml-vocabularies/code-dom)
                    (#:nav #:cl-xml-vocabularies/dom)))

(in-package #:code-dom-lazy-tests)

(defparameter *floor* 300)
(defvar *root* (asdf:system-source-directory :cl-xml-vocabularies)
  "The checkout under test — what ASDF resolved.")

(defparameter +lazy-queries+
  '("count(//defun)" "//defun/@name" "(//defun/@name)[last()]" "//call[@name='ERROR']"
    "//defun/body/call" "/file/*" "count(//*)" "//slot/@name" "//*:defun"
    "count(descendant::call)" "//defun[.//call]" "//let/bindings/binding")
  "Every step here can match only elements (or attributes of elements).")

(defparameter +wide-queries+
  (append +lazy-queries+
          '("count(//node())" "count(//text())" "count(//comment())"
            "//defun[1]/@name" "(//defun)[2]/@name" "count(//*[text()])" "count(//body/node())"
            "(//text())[last()]"
            "string-join(for $n in (//defun | //defun/body | //defun/body/*[1]) return name($n), ' ')"
            "string-join((//comment())[position() lt 5], '')"
            "string-join(for $a in (//@name)[position() lt 60] return string($a), ' ')"
            "string-join(for $n in (//comment()/..)[position() lt 30] return name($n), ' ')"
            "string-join(for $n in (//defun/body/*[1] | //defun/params | //defun) return name($n), ' ')"
            ;; empty wrappers (no span of their own) among spanned nodes
            "string-join(for $n in (//defun/body | //defun/params | //defun | //let/bindings) return concat(name($n), count($n/node())), ' ')"
            "count(//body[not(node())])")))

(defun src-files ()
  (sort (directory (merge-pathnames "src/**/*.lisp" *root*)) #'string< :key #'namestring))

(defun sample (files)
  (remove-duplicates
   (append (loop for f in files for i from 0 when (zerop (mod i 10)) collect f)
           (list (merge-pathnames "src/dom/piece.lisp" *root*)
                 (merge-pathnames "src/code-dom/builder.lisp" *root*)))
   :test #'equal :key #'namestring))

(defun doc (path) (handler-bind ((warning #'muffle-warning)) (cd:file-document path)))

(defun query (doc x)
  (let ((r (cd:code-query doc x))) (if (listp r) r (list r))))

(defun made-gaps (doc)
  "How many nodes of DOC have made their text and comment children."
  (let ((n 0))
    (labels ((walk (x)
               (unless (eq (cd::node-xdm-children x) :unmade) (incf n))
               (mapc #'walk (cd:node-children x))))
      (walk doc))
    n))

(defmacro with-reference-engine (&body body)
  "The REFERENCE arm of Z2: the code DOM answering as any backend
   (CD::*LAZY-PATHS* NIL) AND the engine's element-only paths off
   (NAV:*ELEMENT-ONLY-PATHS* NIL — no wildcard fold, no element-only walk,
   no context rewrite). Both, because a known-bad in the ENGINE changes
   both arms of an A/B that varies only the backend, and they then agree
   (measured 2026-10-06: the first Z2 could not see an engine overreach)."
  `(let ((cd::*lazy-paths* nil) (nav:*element-only-paths* nil))
     ,@body))

(defun same-answer-p (a b)
  (and (= (length a) (length b))
       (every (lambda (x y) (if (nav:node-p x) (eq x y) (equal x y))) a b)))

(defstruct cell (pass 0) (fail 0) (examples '()))

(defun note (cells key ok &optional example)
  (let ((c (or (gethash key cells) (setf (gethash key cells) (make-cell)))))
    (if ok (incf (cell-pass c))
        (progn (incf (cell-fail c))
               (when (and example (< (length (cell-examples c)) 3)) (push example (cell-examples c)))))))

(defun run-oracle (&key (files (src-files)) (sample (sample files)) (floor *floor*))
  (let ((cells (make-hash-table)) (found 0))
    (note cells :z0-floor (>= (length files) floor) (list (length files) :floor floor))
    (dolist (f files)
      (let ((d (doc f)) (name (enough-namestring f *root*)))
        (handler-case
            (progn
              (dolist (q +lazy-queries+)
                (let ((r (query d q)))
                  (when (and r (not (equal r '(0)))) (incf found))))
              (note cells :z1-lazy (zerop (made-gaps d)) (list name :made (made-gaps d))))
          (error (e) (note cells :check-errors nil (list name (princ-to-string e)))))))
    (note cells :z1-non-vacuous (plusp found) (list :queries-with-answers found))
    (dolist (f sample)
      (let ((d (doc f)) (name (enough-namestring f *root*)))
        (handler-case
            (dolist (q +wide-queries+)
              (let ((lazy (query d q))
                    (eager (with-reference-engine (query d q))))
                (note cells :z2-equivalent (same-answer-p lazy eager)
                      (list name q :lazy (length lazy) :eager (length eager)))))
          (error (e) (note cells :check-errors nil (list name (princ-to-string e)))))))
    cells))

(defun red-cells (cells)
  (sort (loop for k being the hash-keys of cells using (hash-value c) when (plusp (cell-fail c)) collect k)
        #'string<))

(defun report (cells &optional (stream t) label)
  (format stream "~&=== ~a~%" (or label ""))
  (dolist (k (sort (loop for k being the hash-keys of cells collect k) #'string< :key #'symbol-name))
    (let ((c (gethash k cells)))
      (format stream "  ~22a pass ~6d  fail ~6d~%" k (cell-pass c) (cell-fail c))
      (dolist (x (reverse (cell-examples c))) (format stream "      e.g. ~s~%" x)))))

;;; ---- known-bads

(defmacro with-element-only-overreach (&body body)
  "NAV:ELEMENT-ONLY-TEST-P saying yes to EVERY test on the child and
   descendant axes — the wrong YES its docstring warns about: node(),
   text() and comment() steps walk elements only. (A first version said
   yes only to the bare :NODE keyword, which an explicit node() never is
   — a kind test — so the known-bad changed nothing and Z2 stayed green
   under it: the falsification caught its own no-op, 2026-10-06.)"
  `(let ((original (fdefinition 'nav:element-only-test-p)))
     (unwind-protect
          (progn (setf (fdefinition 'nav:element-only-test-p)
                       (lambda (test axis)
                         (or (and nav:*element-only-paths*
                                  (member axis '(:child :descendant :descendant-or-self)) t)
                             (funcall original test axis))))
                 ,@body)
       (setf (fdefinition 'nav:element-only-test-p) original))))

(defun falsifications ()
  "(name cell thunk): each thunk's cells must have CELL red."
  (let* ((few (list (merge-pathnames "src/dom/piece.lisp" *root*)
                    (merge-pathnames "src/code-dom/builder.lisp" *root*)))
         (run (lambda () (run-oracle :files few :sample few :floor 1))))
    `(("lazy answers off" :z1-lazy ,(lambda () (let ((cd::*lazy-paths* nil)) (funcall run))))
      ("element-only test says yes to every test" :z2-equivalent
       ,(lambda () (with-element-only-overreach (funcall run))))
      ("order key from the span END" :z2-equivalent
       ,(lambda () (let ((cd::*order-key-mutant* :end)) (funcall run))))
      ("order key without depth" :z2-equivalent
       ,(lambda () (let ((cd::*order-key-mutant* :no-depth)) (funcall run))))
      ("empty scan" :z0-floor ,(lambda () (run-oracle :files '() :sample '()))))))

;;; ---- the gate's suite

(defparameter +cells+ '(:z0-floor :z1-lazy :z1-non-vacuous :z2-equivalent))

(defun run ()
  (let ((pass 0) (failures '()))
    (flet ((check (name ok detail) (if ok (incf pass) (push (list name detail) failures))))
      (let ((cells (run-oracle)))
        (dolist (k +cells+)
          (let ((c (gethash k cells)))
            (check (format nil "~(~a~)" k) (and c (plusp (cell-pass c)) (zerop (cell-fail c)))
                   (if c (list :pass (cell-pass c) :fail (cell-fail c) :e.g. (cell-examples c)) :absent))))
        (let ((errs (gethash :check-errors cells)))
          (check "no file errored" (null errs) (and errs (cell-examples errs)))))
      (dolist (m (falsifications))
        (destructuring-bind (name cell thunk) m
          (let ((red (red-cells (funcall thunk))))
            (check (format nil "known-bad ~a turns ~(~a~) red" name cell) (member cell red) (list :red red))))))
    (list :pass pass :fail (length failures) :failures (nreverse failures))))
