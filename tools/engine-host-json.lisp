;;;; tools/engine-host-json.lisp — the JSON the engine host speaks (internal record of 2026-11-18):
;;;; read by the MCP stdio server (tools/engine-host-mcp.lisp) and the gap
;;;; lister (tools/host-gaps.lisp), written by all three and by the host in
;;;; the image (tools/engine-host.lisp). No dependency beyond CL, so the two
;;;; scripts start under `sbcl --script' in a fraction of a second.
;;;;
;;;; THE REPRESENTATION. An object is (:OBJ (KEY . VALUE) ...), KEY a string;
;;;; an array a VECTOR (any other list is written as an array too); true,
;;;; false and null are :TRUE, :FALSE and :NULL; a number a number; a string
;;;; a string. RFC 8259 §7 Strings: \uXXXX escapes, surrogate pairs joined.

(defpackage #:engine-host-json
  (:use #:cl)
  (:export #:read-json #:write-json #:to-json #:getk))

(in-package #:engine-host-json)

(defun getk (object key &optional default)
  "The value of KEY in the JSON OBJECT (:OBJ ...), or DEFAULT."
  (let ((cell (and (consp object) (eq (first object) :obj)
                   (assoc key (rest object) :test #'string=))))
    (if cell (cdr cell) default)))

(defun skip-space (s i)
  "The index of the first non-blank character of S at or after I."
  (loop while (and (< i (length s)) (member (char s i) '(#\Space #\Tab #\Newline #\Return)))
        do (incf i))
  i)

(defun expect (s i char)
  "I past CHAR, which must be at I in S."
  (unless (and (< i (length s)) (char= (char s i) char))
    (error "JSON: expected ~s at ~d" char i))
  (1+ i))

(defun read-string-at (s i)
  "The JSON string whose opening quote is at I in S: (values STRING NEXT)."
  (let ((out (make-string-output-stream)) (i (1+ i)))
    (loop
      (when (>= i (length s)) (error "JSON: unterminated string"))
      (let ((c (char s i)))
        (cond ((char= c #\") (return (values (get-output-stream-string out) (1+ i))))
              ((char= c #\\)
               (let ((e (char s (1+ i))))
                 (incf i 2)
                 (case e
                   (#\n (write-char #\Newline out)) (#\t (write-char #\Tab out))
                   (#\r (write-char #\Return out)) (#\b (write-char #\Backspace out))
                   (#\f (write-char #\Page out))
                   (#\u (let ((code (parse-integer s :start i :end (+ i 4) :radix 16)))
                          (incf i 4)
                          (when (and (<= #xD800 code #xDBFF) (< (+ i 5) (length s))
                                     (char= (char s i) #\\) (char= (char s (1+ i)) #\u))
                            (let ((low (parse-integer s :start (+ i 2) :end (+ i 6) :radix 16)))
                              (when (<= #xDC00 low #xDFFF)
                                (setf code (+ #x10000 (ash (- code #xD800) 10) (- low #xDC00)))
                                (incf i 6))))
                          (write-char (code-char code) out)))
                   (t (write-char e out)))))
              (t (write-char c out) (incf i)))))))

(defun read-value-at (s i)
  "The JSON value at I in S (blanks skipped first): (values VALUE NEXT)."
  (let ((i (skip-space s i)))
    (when (>= i (length s)) (error "JSON: unexpected end"))
    (let ((c (char s i)))
      (cond
        ((char= c #\") (read-string-at s i))
        ((char= c #\{)
         (let ((pairs '()) (i (skip-space s (1+ i))))
           (if (char= (char s i) #\})
               (values (list :obj) (1+ i))
               (loop
                 (multiple-value-bind (key j) (read-string-at s (skip-space s i))
                   (multiple-value-bind (value k) (read-value-at s (expect s (skip-space s j) #\:))
                     (push (cons key value) pairs)
                     (let ((k (skip-space s k)))
                       (if (char= (char s k) #\,)
                           (setf i (1+ k))
                           (return (values (cons :obj (nreverse pairs)) (expect s k #\})))))))))))
        ((char= c #\[)
         (let ((items '()) (i (skip-space s (1+ i))))
           (if (char= (char s i) #\])
               (values (vector) (1+ i))
               (loop
                 (multiple-value-bind (value k) (read-value-at s i)
                   (push value items)
                   (let ((k (skip-space s k)))
                     (if (char= (char s k) #\,)
                         (setf i (1+ k))
                         (return (values (coerce (nreverse items) 'vector) (expect s k #\]))))))))))
        ((string= "true" s :start2 i :end2 (min (length s) (+ i 4))) (values :true (+ i 4)))
        ((string= "false" s :start2 i :end2 (min (length s) (+ i 5))) (values :false (+ i 5)))
        ((string= "null" s :start2 i :end2 (min (length s) (+ i 4))) (values :null (+ i 4)))
        (t (let ((end (or (position-if-not (lambda (ch) (find ch "+-0123456789.eE")) s :start i) (length s))))
             (values (let ((*read-default-float-format* 'double-float) (*read-eval* nil))
                       (read-from-string (substitute #\d #\e (substitute #\d #\E (subseq s i end)))))
                     end)))))))

(defun read-json (string)
  "The JSON value STRING holds."
  (values (read-value-at string 0)))

(defun write-json-string (string stream)
  "STRING as a JSON string on STREAM: the quote, the reverse solidus and
   every control character escaped, everything else written as itself."
  (write-char #\" stream)
  (loop for c across string
        do (case c
             (#\" (write-string "\\\"" stream))
             (#\\ (write-string "\\\\" stream))
             (#\Newline (write-string "\\n" stream))
             (#\Return (write-string "\\r" stream))
             (#\Tab (write-string "\\t" stream))
             (t (if (< (char-code c) 32)
                    (format stream "\\u~4,'0x" (char-code c))
                    (write-char c stream)))))
  (write-char #\" stream))

(defun write-json (value &optional (stream *standard-output*))
  "VALUE (the representation in this file's header) as JSON on STREAM, on
   one line. A keyword other than the three constants, or a symbol, is
   written as its name; a ratio or float as a decimal."
  (cond ((eq value :true) (write-string "true" stream))
        ((eq value :false) (write-string "false" stream))
        ((or (eq value :null) (null value)) (write-string "null" stream))
        ((eq value t) (write-string "true" stream))
        ((stringp value) (write-json-string value stream))
        ((integerp value) (format stream "~d" value))
        ((realp value) (format stream "~,6f" value))
        ((symbolp value) (write-json-string (symbol-name value) stream))
        ((and (consp value) (eq (first value) :obj))
         (write-char #\{ stream)
         (loop for (pair . more) on (rest value)
               do (write-json-string (string (car pair)) stream)
                  (write-char #\: stream)
                  (write-json (cdr pair) stream)
                  (when more (write-char #\, stream)))
         (write-char #\} stream))
        ((or (consp value) (vectorp value))
         (write-char #\[ stream)
         (let ((first t))
           (map nil (lambda (x)
                      (unless first (write-char #\, stream))
                      (setf first nil)
                      (write-json x stream))
                value))
         (write-char #\] stream))
        (t (write-json-string (princ-to-string value) stream))))

(defun to-json (value)
  "VALUE as a JSON string, on one line."
  (with-output-to-string (s) (write-json value s)))
