;;;; test/relaxng/compact-driver.lisp — the RELAX NG compact-syntax test suite
;;;; (test/relaxng/compacttest.xml, from jing-trang; BSD, COPYING.jing-trang).
;;;;
;;;; A testCase holds a <compact> schema — <correct> (must TRANSLATE: the
;;;; suite is a syntax suite, and its correct cases include `foo` alone, an
;;;; undefined ref, and `x |= …` with no start) or <incorrect> (must be
;;;; rejected, by translation or by compilation) — and, for 56 of them, the
;;;; <xml> schema it must EQUAL. Equality is judged on the simplified form
;;;; (SCHEMA-SIGNATURE: §4 applied, element defines canonically renamed), so
;;;; prefix-versus-ns spelling and whitespace cannot matter. Its blind spot is
;;;; annotations, which simplification drops (§4.1): cases that use them are
;;;; COUNTED separately, never read as proof the mapping is right.
;;;;
;;;; A syntax case need not be a correct schema (`foo` alone), and then no
;;;; signature exists on EITHER side. Such a pair is compared on the parsed
;;;; IR before §4.18 — weaker (no §4.19 hoisting, no §4.20 normalization) —
;;;; and tallied apart as PARSE-EQUIVALENT, so the weaker proof is visible.


(defpackage #:relaxng-compacttest
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom) (#:rng #:cl-xml-vocabularies/relaxng))
  (:export #:run))

(in-package #:relaxng-compacttest)

(defun canon-any (x)
  "X with datatypes as (LIBRARY NAME) and value contexts (NODE . NS) as NS."
  (cond ((rng::dt-p x) (list (rng::dt-library x) (rng::dt-name x)))
        ((and (consp x) (not (listp (cdr x))) (not (stringp (car x))) (not (symbolp (car x)))) (cdr x))
        ((consp x) (cons (canon-any (car x)) (canon-any (cdr x))))
        (t x)))

(defun parse-signature (root)
  (handler-case (rng::with-schema-state
                  (canon-any (rng::parse-pattern root (rng::make-cx :ns "" :dl "" :base ""))))
    (error (e) (list :parse-rejected (princ-to-string e)))))

(defun elements (n) (remove-if-not (lambda (c) (eq (nav:node-type c) :element)) (nav:child-nodes n)))
(defun named (n name) (remove-if-not (lambda (c) (string= (nav:local-name c) name)) (elements n)))
(defun first-element (n) (first (elements n)))
(defun attr (n name)
  (let ((a (find name (nav:attributes n) :key #'nav:local-name :test #'string=))) (and a (nav:string-value a))))

(defun resources (side text-p)
  "Path -> compact text (TEXT-P) or element, for SIDE's <resource>s."
  (let ((map (make-hash-table :test 'equal)))
    (labels ((walk (n prefix)
               (dolist (c (elements n))
                 (cond ((string= (nav:local-name c) "resource")
                        (setf (gethash (concatenate 'string prefix (attr c "name")) map)
                              (if text-p (nav:string-value c) (first-element c))))
                       ((string= (nav:local-name c) "dir")
                        (walk c (concatenate 'string prefix (attr c "name") "/")))))))
      (walk side ""))
    map))

(defun resolver (map)
  (lambda (href base)
    (let ((abs (relaxng-spectest::normalize-path (rng::resolve-uri href base))))
      (values (gethash abs map) abs))))

(defun xml-side-resolver (xml-map compact-map)
  "The XML side's resources; an href it lacks that names X.rng is trang's
   translation of the compact side's X.rnc (compacttest 75 ships none)."
  (lambda (href base)
    (let ((abs (relaxng-spectest::normalize-path (rng::resolve-uri href base))))
      (cond ((gethash abs xml-map) (values (gethash abs xml-map) abs))
            ((and (> (length abs) 4) (string= ".rng" abs :start2 (- (length abs) 4)))
             (let ((text (gethash (concatenate 'string (subseq abs 0 (- (length abs) 4)) ".rnc") compact-map)))
               (values (and text (rng::compact-root text)) abs)))
            (t (values nil abs))))))

(defun annotated-p (text)
  "Does compact TEXT use §5 annotation syntax the signature cannot see?"
  (or (search "##" text) (search ">>" text)
      (loop for i = (position #\[ text) then (position #\[ text :start (1+ i)) while i thereis t)))

(defun run (&key (file (merge-pathnames "compacttest.xml" (make-pathname :name nil :type nil
                                                                            :defaults #.(or *compile-file-truename* *load-truename*))))
                 verbose)
  (let* ((doc (nav:parse-xml (uiop:read-file-string file :external-format :utf-8)))
         (cases (let ((out '())) (labels ((walk (n) (dolist (c (elements n))
                                                      (if (string= (nav:local-name c) "testCase") (push c out) (walk c)))))
                                   (walk doc)) (nreverse out)))
         (pass 0) (fail 0) (tally (make-hash-table :test 'equal)) (annotated 0) (k 0))
    (flet ((note (ok kind detail)
             (if ok (incf pass) (incf fail))
             (incf (gethash (cons kind ok) tally 0))
             (when (and verbose (not ok)) (format t "~&  FAIL case ~d ~a — ~a~%" k kind detail))))
      (dolist (tc cases)
        (incf k)
        (let* ((compact (first (named tc "compact")))
               (xml (first (named tc "xml")))
               (c-correct (first (named compact "correct")))
               (c-incorrect (first (named compact "incorrect")))
               (rng:*resolver* (rng::compact-resolver (resolver (resources compact t)))))
          (cond
            (c-incorrect
             (let ((r (handler-case (progn (rng::compile-compact (nav:string-value c-incorrect)) :accepted)
                        (rng:schema-error () :rejected)
                        (error (e) (list :crashed (princ-to-string e))))))
               (note (eq r :rejected) :incorrect r)))
            (c-correct
             (let* ((text (nav:string-value c-correct))
                    (root (handler-case (rng::compact-root text)
                            (error (e) (list :rejected (princ-to-string e))))))
               (when (annotated-p text) (incf annotated))
               (cond
                 ((and (consp root) (eq (first root) :rejected)) (note nil :correct (second root)))
                 ((null xml) (note t :correct nil))
                 (t (let* ((sig (handler-case (rng::schema-signature root)
                                  (error (e) (list :rejected (princ-to-string e)))))
                           (x-correct (first (named xml "correct")))
                           (xsig (let ((rng:*resolver* (xml-side-resolver (resources xml nil) (resources compact t))))
                                   (handler-case (rng::schema-signature (first-element x-correct))
                                     (error (e) (list :xml-rejected (princ-to-string e)))))))
                      (if (and (member (first sig) '(:rejected)) (member (first xsig) '(:xml-rejected)))
                          (let ((p (parse-signature root))
                                (xp (let ((rng:*resolver* (xml-side-resolver (resources xml nil) (resources compact t))))
                                      (parse-signature (first-element x-correct)))))
                            (note (and (equal p xp) (not (eq (first p) :parse-rejected))) :parse-equivalent
                                  (format nil "~s~%       vs ~s" p xp)))
                          (note (equal sig xsig) :equivalent
                                (if (equal sig xsig) nil (format nil "~s~%       vs ~s" sig xsig)))))))))))))
    (format t "~&~%  RELAX NG compact: ~d pass, ~d fail~%" pass fail)
    (dolist (kind '(:incorrect :correct :equivalent :parse-equivalent))
      (format t "~&    ~(~10a~) pass ~4d  fail ~4d~%" kind (gethash (cons kind t) tally 0) (gethash (cons kind nil) tally 0)))
    (format t "~&    ~d correct case~:p use annotations the signature cannot see~%" annotated)
    (values pass fail)))
