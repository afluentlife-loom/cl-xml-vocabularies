;;; formal/acl2/heddle-utf8/differential/heddle-driver.lisp — heddle's own
;;; UTF-8 functions, loaded from its source, over the same buffers and in
;;; the same order as model-run.lsp computes the model's (the enumeration
;;; and the hashing are documented there). heddle is read, never changed.
;;;
;;;   HEDDLE_DIR=~/quicklisp/local-projects/heddle  (the default)
;;;   sbcl --script heddle-driver.lisp chunks FAMILY K0 K1 OUT [CORPUS]
;;;     one line per chunk K in [K0, K1): "FAMILY K NVALUES H1 H2"
;;;   sbcl --script heddle-driver.lisp details CHUNKS-FILE OUT [CORPUS]
;;;     for each "FAMILY K" line of CHUNKS-FILE, one line per buffer:
;;;     "FAMILY K : OCTETS... : VALUES..."
;;;
;;; The functions under test, in the operations of model-run.lsp:
;;;   A  %UTF8-CHAR-AT (simple octet vector), %UTF8-CHAR-AT* (adjustable)
;;;   B  %UTF8-STRING (simple), %DECODE-UTF8-INTO (adjustable, so its
;;;      generic loop), %DECODE-UTF8-OCTETS (simple)
;;;   C  %UTF8-CHAR-BEFORE (simple)
;;;   D  %UTF8-CHAR-COUNT, %UTF8-OCTET-AFTER (simple)

(require :asdf)

(defpackage #:heddle-utf8-differential (:use #:cl))
(in-package #:heddle-utf8-differential)

(defun env (name default)
  (let ((v (sb-ext:posix-getenv name)))
    (if (and v (plusp (length v))) v default)))

(let ((dir (env "HEDDLE_DIR" (namestring (merge-pathnames "quicklisp/local-projects/heddle/"
                                                          (user-homedir-pathname))))))
  (push (pathname (if (char= (char dir (1- (length dir))) #\/) dir (concatenate 'string dir "/")))
        asdf:*central-registry*)
  (let ((*error-output* (make-broadcast-stream)) (*standard-output* (make-broadcast-stream)))
    (asdf:load-system :heddle)))

(defmacro h (name) `(symbol-function (find-symbol ,(string name) "HEDDLE")))

(defparameter *char-at* (h %utf8-char-at))
(defparameter *char-at** (h %utf8-char-at*))
(defparameter *string* (h %utf8-string))
(defparameter *into* (h %decode-utf8-into))
(defparameter *octets* (h %decode-utf8-octets))
(defparameter *before* (h %utf8-char-before))
(defparameter *count* (h %utf8-char-count))
(defparameter *after* (h %utf8-octet-after))

;;; DIFF_PLANT=1 stands a wrong decoder in for %UTF8-CHAR-AT* in the
;;; driver only (heddle is untouched): every U+FFFD one octet wide, the
;;; mistake of reading a maximal subpart octet by octet. run.sh runs it once
;;; and requires the comparison to report it, so a clean run means the
;;; comparison could have seen a difference and did not.
(when (equal (env "DIFF_PLANT" "") "1")
  (let ((real *char-at**))
    (setf *char-at** (lambda (buffer i end)
                       (multiple-value-bind (c w) (funcall real buffer i end)
                         (values c (if (eql c (code-char #xFFFD)) 1 w)))))))

;;; ------------------------------------------------------------ the hashing

(defconstant +m+ 2147483647)
(declaim (type (integer 0 2147483646) *h1* *h2*) (type fixnum *n*))
(defvar *h1* 0)
(defvar *h2* 0)
(defvar *n* 0)
(defvar *record* nil)                   ; values, newest first, when recording

(defun val (v)
  "A value as the model's: a character is its code; NIL is NIL."
  (if (characterp v) (char-code v) v))

(declaim (inline acc))
(defun acc (v)
  (let ((x (let ((v (val v))) (if (integerp v) (+ v 1) 0))))
    (setf *h1* (mod (+ (* *h1* 1000003) x) +m+)
          *h2* (mod (+ (* *h2* 16807) x) +m+))
    (incf *n*)
    (when *record* (push x (cdr *record*)))))

;;; ------------------------------------------------------------ operations

(defun ends-for (i n)
  (let ((ends (loop for e from (1+ i) to (min n (+ i 4)) collect e)))
    (if (member n ends) ends (append ends (list n)))))

(defun floors-for (i)
  (let ((lo (max 0 (- i 4))))
    (if (= lo 0)
        (loop for f from 0 below i collect f)
        (cons 0 (loop for f from lo below i collect f)))))

(defun ops-full (simple adj n)
  ;; A
  (dotimes (i n)
    (dolist (e (ends-for i n))
      (multiple-value-bind (c w) (funcall *char-at* simple i e) (acc c) (acc w))
      (multiple-value-bind (c w) (funcall *char-at** adj i e) (acc c) (acc w))))
  ;; B
  (let ((s (funcall *string* simple 0 n)))
    (acc (length s))
    (loop for ch across s do (acc ch)))
  (let* ((scratch (make-string (max n 1)))
         (k (funcall *into* adj 0 n scratch)))
    (acc k)
    (dotimes (j k) (acc (schar scratch j))))
  (let* ((scratch (make-string (max n 1)))
         (k (funcall *octets* simple 0 n scratch)))
    (acc k)
    (dotimes (j k) (acc (schar scratch j))))
  ;; C
  (loop for i from 1 to n
        do (dolist (f (floors-for i))
             (multiple-value-bind (c j) (funcall *before* simple i f) (acc c) (acc j))))
  ;; D
  (dolist (s (if (> n 1) '(0 1) '(0)))
    (loop for from from s to n do (acc (funcall *count* simple s from n)))
    (loop for k from 0 to (1+ (funcall *count* simple s n n))
          do (acc (funcall *after* simple s n k)))))

(defun ops-x4 (simple)
  (multiple-value-bind (c w) (funcall *char-at* simple 0 4) (acc c) (acc w))
  (multiple-value-bind (c j) (funcall *before* simple 4 0) (acc c) (acc j)))

(defun run-buffer (family octets)
  (let* ((n (length octets))
         (simple (make-array n :element-type '(unsigned-byte 8) :initial-contents octets)))
    (if (eq family :x4)
        (ops-x4 simple)
        (let ((adj (make-array n :element-type '(unsigned-byte 8) :adjustable t
                                 :initial-contents octets)))
          (ops-full simple adj n)))))

;;; ------------------------------------------------------------ families

(defparameter *boundary-octets*
  '(#x00 #x41 #x7F #x80 #x81 #x8F #x90 #x9F #xA0 #xBF #xC0 #xC1 #xC2
    #xDF #xE0 #xE1 #xEC #xED #xEE #xEF #xF0 #xF1 #xF3 #xF4 #xF5 #xFF))
(defparameter *all-octets* (loop for o from 0 to 255 collect o))
(defparameter *continuations* (loop for o from #x80 to #xBF collect o))

(defun chunk-shape (family k)
  "The chunk's fixed prefix and the lists its remaining octets range over,
   the first outermost: as model-run.lsp's RUN-CHUNK and CHUNK-BUFS."
  (ecase family
    (:x1 (values '() (list *all-octets*)))
    (:x2 (values (list k) (list *all-octets*)))
    (:x3 (values (list k) (list *all-octets* *all-octets*)))
    (:x4 (values (list (floor k 256) (mod k 256)) (list *all-octets* *all-octets*)))
    (:w4 (values (list (+ #xF0 (floor k 64)) (+ #x80 (mod k 64)))
                 (list *continuations* *continuations*)))
    (:b4 (values (list (nth k *boundary-octets*))
                 (list *boundary-octets* *boundary-octets* *boundary-octets*)))
    (:r4 (values (list k) (list *boundary-octets* *boundary-octets* *boundary-octets*)))))

(defun map-chunk (fn family k corpora)
  "Call FN on each buffer of chunk K of FAMILY, in the model's order."
  (let ((corpus (cdr (assoc family corpora))))
    (if corpus
        (mapc fn (nth k corpus))
        (multiple-value-bind (pre xss) (chunk-shape family k)
          (labels ((walk (pre xss)
                     (if (null xss)
                         (funcall fn pre)
                         (dolist (x (first xss)) (walk (append pre (list x)) (rest xss))))))
            (walk pre xss))))))

(defun x4-chunk (k)
  "Family X4's chunk K, without consing a list per buffer."
  (let ((buf (make-array 4 :element-type '(unsigned-byte 8))))
    (setf (aref buf 0) (floor k 256) (aref buf 1) (mod k 256))
    (dotimes (x 256)
      (setf (aref buf 2) x)
      (dotimes (y 256)
        (setf (aref buf 3) y)
        (ops-x4 buf)))))

(defun read-corpora (file)
  "((:EDGE . chunks) (:RAND . chunks)) from gen-corpus.lisp's file."
  (when file
    (with-open-file (s file)
      (let ((*read-eval* nil))
        (loop for form = (read s nil nil)
              while form
              collect (cons (if (search "EDGE" (symbol-name (second form))) :edge :rand)
                            (second (third form))))))))

(defun family-key (name) (intern (string-upcase name) "KEYWORD"))

(defun run-chunks (family k0 k1 out corpora)
  (with-open-file (s out :direction :output :if-exists :supersede)
    (loop for k from k0 below k1
          do (setf *h1* 0 *h2* 0 *n* 0)
             (if (eq family :x4)
                 (x4-chunk k)
                 (map-chunk (lambda (b) (run-buffer family b)) family k corpora))
             (format s "~A ~D ~D ~D ~D~%" (symbol-name family) k *n* *h1* *h2*))))

(defun run-details (chunks-file out corpora)
  (with-open-file (s out :direction :output :if-exists :supersede)
    (with-open-file (in chunks-file)
      (loop for line = (read-line in nil nil)
            while line
            do (with-input-from-string (l line)
                 (let* ((family (family-key (read l)))
                        (k (read l)))
                   (map-chunk (lambda (b)
                                (let ((*record* (list :values)))
                                  (run-buffer family b)
                                  (format s "~A ~D :~{ ~D~} :~{ ~D~}~%" (symbol-name family) k
                                          b (reverse (cdr *record*)))))
                              family k corpora)))))))

(let ((args (rest sb-ext:*posix-argv*)))
  (handler-case
      (cond ((equal (first args) "chunks")
             (destructuring-bind (family k0 k1 out &optional corpus) (rest args)
               (run-chunks (family-key family) (parse-integer k0) (parse-integer k1) out
                           (read-corpora corpus))))
            ((equal (first args) "details")
             (destructuring-bind (chunks out &optional corpus) (rest args)
               (run-details chunks out (read-corpora corpus))))
            (t (format *error-output* "usage: chunks FAMILY K0 K1 OUT [CORPUS] | details CHUNKS OUT [CORPUS]~%")
               (sb-ext:exit :code 3)))
    (error (e)
      (format *error-output* "heddle-driver: ~A~%" e)
      (sb-ext:exit :code 3))))
