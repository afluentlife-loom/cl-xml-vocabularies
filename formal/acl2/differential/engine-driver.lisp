;;;; formal/acl2/differential/engine-driver.lisp — the engine's side of the
;;;; differential test of XN:RATIONAL-TO-FLOAT against the ACL2 model.
;;;;
;;;;   CORPUS=corpus.lsp MODEL_OUT=model.out DIFF_OUT=dir \
;;;;   CL_SOURCE_REGISTRY="$ROOT//:" sbcl --non-interactive \
;;;;     --load formal/acl2/differential/engine-driver.lisp
;;;;
;;;; Reads the corpus (the same file ACL2 read) and the model's vectors (one
;;;; line per rational, see model-vectors.lsp), runs the engine on each
;;;; rational, and compares. Checks, per rational R:
;;;;   bits-double / bits-single   RATIONAL-TO-FLOAT's IEEE bits = RTF-BITS
;;;;   value-double / value-single the host's decoding of the engine's float
;;;;                               (INTEGER-DECODE-FLOAT) = the model's value:
;;;;                               the unproved encoding step, tested
;;;;   promote-double / -single    PROMOTE-TO-FLOAT (with its integer fast
;;;;                               path) gives the same bits
;;;;   narrow                      the host's COERCE of the double to single
;;;;                               = the model's rounding of it (the key
;;;;                               model's assumption)
;;;; and, for the grouping property, on the pairs the corpus makes:
;;;;   eq-dec-dbl, eq-dec-flt, eq-flt-dbl   the engine's distinct-values
;;;;       equality (XPATH-VALUES-EQUAL-FOR-DISTINCT) says equal, as the
;;;;       model's promotion equality does
;;;;   keys-dec-dbl, keys-dec-flt, keys-flt-dbl   their engine keys
;;;;       (DISTINCT-VALUE-MEETING-KEYS) share one, as GROUPING-PARTITION
;;;;       proves the model's do
;;;;   edge-dec-inf   R whose double or float is INF, paired with that
;;;;       infinity: the model says equal and disjoint keys (the proved
;;;;       counterexample); the engine's two verdicts are counted as found.
;;;; Every disagreement is written verbatim to DIFF_OUT/disagreements.txt.

(require "asdf")
(asdf:load-system "cl-xml-vocabularies/xpath-fn")

(defpackage #:acl2-rounding-differential
  (:use #:cl)
  (:local-nicknames (#:xn #:cl-xml-vocabularies/xnum)
                    (#:fn #:cl-xml-vocabularies/fn)))

(in-package #:acl2-rounding-differential)

(defun env (name) (or (sb-ext:posix-getenv name) (error "~a is not set" name)))

(defun read-corpus (path)
  (with-open-file (s path)
    (with-standard-io-syntax
      (let ((*read-eval* nil))
        (let ((form (read s)))          ; (defconst *corpus* '(...))
          (second (third form)))))))

(defun bits-string (x)
  (cond ((eq x :+inf) "INF+")
        ((eq x :-inf) "INF-")
        ((and (typep x 'double-float) (sb-ext:float-infinity-p x)) (if (plusp x) "INF+" "INF-"))
        ((and (typep x 'single-float) (sb-ext:float-infinity-p x)) (if (plusp x) "INF+" "INF-"))
        ((typep x 'double-float)
         (princ-to-string (logior (ash (ldb (byte 32 0) (sb-kernel:double-float-high-bits x)) 32)
                                  (sb-kernel:double-float-low-bits x))))
        ((typep x 'single-float)
         (princ-to-string (ldb (byte 32 0) (sb-kernel:single-float-bits x))))
        (t (format nil "?~s" x))))

(defun value-string (x)
  "The float's value as C E with C odd and signed (0 0 for either zero), or INF INF."
  (if (or (keywordp x) (sb-ext:float-infinity-p x))
      "INF INF"
      (multiple-value-bind (m e sign) (integer-decode-float x)
        (if (zerop m)
            "0 0"
            (progn (loop while (evenp m) do (setf m (ash m -1)) (incf e))
                   (format nil "~d ~d" (* sign m) e))))))

(defun split (line)
  (let ((out '()) (start 0))
    (loop for i = (position #\Space line :start start)
          do (push (subseq line start i) out)
             (if i (setf start (1+ i)) (return)))
    (nreverse out)))

(defvar *counts* (make-hash-table :test 'equal))
(defvar *diffs* nil)
(defvar *diff-stream*)

(defun check (name r expected actual)
  (let ((cell (or (gethash name *counts*) (setf (gethash name *counts*) (list 0 0)))))
    (if (equal expected actual)
        (incf (first cell))
        (progn (incf (second cell))
               (format *diff-stream* "~a R=~d MODEL=~a ENGINE=~a~%" name r expected actual)))))

(defun keys-meet (a b)
  (and (intersection (fn::distinct-value-meeting-keys a) (fn::distinct-value-meeting-keys b)
                     :test #'equal)
       t))

(defun eq-verdict (a b) (if (fn::xpath-values-equal-for-distinct a b) t nil))

(defun float-inf (format sign)
  (if (eq format 'double-float)
      (if (plusp sign) sb-ext:double-float-positive-infinity sb-ext:double-float-negative-infinity)
      (if (plusp sign) sb-ext:single-float-positive-infinity sb-ext:single-float-negative-infinity)))

(defun run ()
  (let* ((corpus (read-corpus (env "CORPUS")))
         (out (env "DIFF_OUT"))
         (edge-found (make-hash-table :test 'equal)))
    (ensure-directories-exist (concatenate 'string out "/"))
    (with-open-file (*diff-stream* (concatenate 'string out "/disagreements.txt")
                                   :direction :output :if-exists :supersede)
      (with-open-file (m (env "MODEL_OUT"))
        (dolist (r corpus)
          (destructuring-bind (dbits sbits dc de sc se nbits) (split (read-line m))
            (let ((d (xn:rational-to-float r 'double-float))
                  (f (xn:rational-to-float r 'single-float)))
              (check "bits-double" r dbits (bits-string d))
              (check "bits-single" r sbits (bits-string f))
              (check "value-double" r (format nil "~a ~a" dc de) (value-string d))
              (check "value-single" r (format nil "~a ~a" sc se) (value-string f))
              (check "promote-double" r dbits (bits-string (xn:promote-to-float r 'double-float)))
              (check "promote-single" r sbits (bits-string (xn:promote-to-float r 'single-float)))
              ;; A zero double is narrowed by value: the model's value is a
              ;; rational and has no -0 (the first run counted the host's
              ;; -0.0 -> -0.0f as 626 disagreements against the model's +0);
              ;; the key function takes RATIONAL of the result, so the sign
              ;; of a zero cannot reach a key.
              (when (and (not (keywordp d)) (zerop d))
                (check "narrow-zero" r "0 0"
                       (value-string (coerce d 'single-float))))
              (unless (or (keywordp d) (zerop d))
                (check "narrow" r nbits
                       (bits-string (sb-int:with-float-traps-masked (:overflow :inexact :underflow)
                                      (coerce d 'single-float)))))
              ;; the grouping pairs
              (if (keywordp d)
                  (let ((inf (float-inf 'double-float (if (eq d :+inf) 1 -1))))
                    (incf (getf (gethash "edge-dec-inf-double" edge-found) (if (eq-verdict r inf) :equal :unequal) 0))
                    (incf (getf (gethash "edge-dec-inf-double" edge-found) (if (keys-meet r inf) :meet :apart) 0)))
                  (progn (check "eq-dec-dbl" r t (eq-verdict r d))
                         (check "keys-dec-dbl" r t (keys-meet r d))))
              (if (keywordp f)
                  (let ((inf (float-inf 'single-float (if (eq f :+inf) 1 -1))))
                    (incf (getf (gethash "edge-dec-inf-single" edge-found) (if (eq-verdict r inf) :equal :unequal) 0))
                    (incf (getf (gethash "edge-dec-inf-single" edge-found) (if (keys-meet r inf) :meet :apart) 0)))
                  (let ((fd (coerce f 'double-float)))
                    (check "eq-dec-flt" r t (eq-verdict r f))
                    (check "keys-dec-flt" r t (keys-meet r f))
                    (check "eq-flt-dbl" r t (eq-verdict f fd))
                    (check "keys-flt-dbl" r t (keys-meet f fd)))))))))
    (format t "~&corpus: ~d rationals~%" (length corpus))
    (let ((names (sort (loop for k being the hash-keys of *counts* collect k) #'string<))
          (bad 0))
      (dolist (k names)
        (destructuring-bind (agree disagree) (gethash k *counts*)
          (incf bad disagree)
          (format t "  ~16a ~7d agree ~7d disagree~%" k agree disagree)))
      (maphash (lambda (k v) (format t "  ~a (found, not compared): ~s~%" k v)) edge-found)
      (format t "~&~:[AGREE~;DISAGREE~]: ~d disagreement~:p~%" (plusp bad) bad)
      (sb-ext:exit :code (if (plusp bad) 2 0)))))

(run)
