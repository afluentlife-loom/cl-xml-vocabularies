;;;; http/src/structured.lisp — Structured Field Values, the part HTTP's
;;;; priorities need: a Dictionary (RFC 9651 §3.2), parsed as
;;;; RFC 9651 §4.2.2 says and serialized as RFC 9651 §4.1.2 says. Its members
;;;; are Items or Inner Lists (RFC 9651 §3.1.1), each with Parameters
;;;; (RFC 9651 §3.1.2), and each bare item an Integer, a Decimal, a String,
;;;; a Token, a Byte Sequence or a Boolean (RFC 9651 §3.3).
;;;;
;;;; As Lisp data: a Dictionary is a list of (KEY VALUE . PARAMETERS) in
;;;; order, PARAMETERS an alist of (KEY . BARE-ITEM); a VALUE is a bare item
;;;; or (:INNER-LIST (BARE-ITEM . PARAMETERS) ...) with the list's own
;;;; parameters after the list in the member. An Integer is an integer, a
;;;; Decimal (:DECIMAL RATIONAL), a String a string, a Token (:TOKEN NAME),
;;;; a Byte Sequence (:BYTES BASE64-TEXT), its octets not decoded since
;;;; nothing here reads them, and a Boolean T or NIL.
;;;;
;;;; Dates and Display Strings (RFC 9651 §3.3.7, RFC 9651 §3.3.8) are not
;;;; read: a field holding one fails to parse, which a priority field's
;;;; reader takes as no signal at all (RFC 9218 §4).

(in-package #:cl-selvedge-http)

(defun sf-fail (text position control &rest arguments)
  "RFC 9651 §4.2: a field that does not parse fails whole."
  (malformed "the structured field ~s at ~d: ~a" text position (apply #'format nil control arguments)))

(defun sf-char (text i)
  "TEXT's character at I, or NIL at its end."
  (and (< i (length text)) (char text i)))

(defun sf-skip (text i characters)
  "I past any of CHARACTERS: SP (RFC 9651 §4.2), or OWS between members."
  (loop while (find (sf-char text i) characters) do (incf i))
  i)

(defun sf-key (text i)
  "RFC 9651 §4.2.3.3: a key, an lcalpha or \"*\" and then lcalpha, DIGIT,
\"_\", \"-\", \".\" or \"*\"."
  (flet ((lcalpha-p (c) (and c (char<= #\a c #\z))))
    (unless (or (lcalpha-p (sf-char text i)) (eql (sf-char text i) #\*))
      (sf-fail text i "a key must begin with a-z or *"))
    (let ((end (or (position-if-not (lambda (c) (or (lcalpha-p c) (digit-char-p c) (find c "_-.*"))) text :start i)
                   (length text))))
      (values (subseq text i end) end))))

(defun sf-number (text i)
  "RFC 9651 §4.2.4: an Integer of at most 15 digits, or a Decimal of at most
12 before its point and 1 to 3 after."
  (let* ((sign (if (eql (sf-char text i) #\-) -1 1))
         (start (if (= sign -1) (1+ i) i))
         (point nil)
         (end start))
    (unless (and (sf-char text start) (digit-char-p (sf-char text start)))
      (sf-fail text start "a number must have a digit"))
    (loop for c = (sf-char text end)
          while (and c (or (digit-char-p c) (and (char= c #\.) (not point))))
          do (when (char= c #\.)
               (when (> (- end start) 12)
                 (sf-fail text end "a Decimal of more than 12 digits before its point"))
               (setf point end))
             (incf end))
    (cond ((null point)
           (when (> (- end start) 15)
             (sf-fail text start "an Integer of more than 15 digits"))
           (values (* sign (parse-integer text :start start :end end)) end))
          ((not (<= 1 (- end point 1) 3))
           (sf-fail text point "a Decimal must have 1 to 3 digits after its point"))
          (t
           (values (list :decimal (* sign (+ (parse-integer text :start start :end point)
                                             (/ (parse-integer text :start (1+ point) :end end)
                                                (expt 10 (- end point 1))))))
                   end)))))

(defun sf-string (text i)
  "RFC 9651 §4.2.5: a String after its DQUOTE at I, printable ASCII, only
DQUOTE and \"\\\" escaped."
  (let ((out (make-string-output-stream)))
    (loop for j from (1+ i)
          for c = (sf-char text j)
          do (cond ((null c) (sf-fail text j "a String without its closing quote"))
                   ((char= c #\") (return (values (get-output-stream-string out) (1+ j))))
                   ((char= c #\\)
                    (let ((next (sf-char text (incf j))))
                      (unless (member next '(#\" #\\))
                        (sf-fail text j "only a quote or a backslash may be escaped"))
                      (write-char next out)))
                   ((not (char<= #\Space c #\~)) (sf-fail text j "a String holds only printable ASCII"))
                   (t (write-char c out))))))

(defun sf-bare-item (text i)
  "RFC 9651 §4.2.3.1: the bare item at I, chosen by its first character: a
number (RFC 9651 §4.2.4), a String (RFC 9651 §4.2.5), a Token (RFC 9651 §4.2.6:
ALPHA or \"*\", then tchar, \":\" or \"/\"), a Byte Sequence (RFC 9651 §4.2.7:
base64 between colons) or a Boolean (RFC 9651 §4.2.8: \"?\" and 0 or 1)."
  (let ((c (sf-char text i)))
    (cond ((null c) (sf-fail text i "an item expected"))
          ((or (char= c #\-) (digit-char-p c)) (sf-number text i))
          ((char= c #\") (sf-string text i))
          ((or (char= c #\*) (char<= #\a (char-downcase c) #\z))
           (let ((end (or (position-if-not (lambda (c) (or (tchar-p c) (find c ":/"))) text :start i) (length text))))
             (values (list :token (subseq text i end)) end)))
          ((char= c #\:)
           (let ((end (position #\: text :start (1+ i))))
             (unless end (sf-fail text i "a Byte Sequence without its closing colon"))
             (let ((base64 (subseq text (1+ i) end)))
               (unless (every (lambda (c) (or (digit-char-p c) (char<= #\a (char-downcase c) #\z) (find c "+/="))) base64)
                 (sf-fail text i "a Byte Sequence holds only base64"))
               (values (list :bytes base64) (1+ end)))))
          ((char= c #\?)
           (case (sf-char text (1+ i))
             (#\1 (values t (+ i 2)))
             (#\0 (values nil (+ i 2)))
             (t (sf-fail text i "a Boolean is ?0 or ?1"))))
          (t (sf-fail text i "no item begins with ~s" c)))))

(defun sf-set (alist key value)
  "ALIST with KEY's value VALUE: a key seen before keeps its place and takes
the later value (RFC 9651 §4.2.2, RFC 9651 §4.2.3.2)."
  (let ((old (assoc key alist :test #'string=)))
    (if old
        (substitute (cons key value) old alist)
        (append alist (list (cons key value))))))

(defun sf-parameters (text i)
  "RFC 9651 §4.2.3.2: each \";\" key [\"=\" bare-item] from I, a key alone
true."
  (let ((parameters '()))
    (loop while (eql (sf-char text i) #\;)
          do (multiple-value-bind (key next) (sf-key text (sf-skip text (1+ i) " "))
               (setf i next)
               (if (eql (sf-char text i) #\=)
                   (multiple-value-bind (value next) (sf-bare-item text (1+ i))
                     (setf parameters (sf-set parameters key value) i next))
                   (setf parameters (sf-set parameters key t)))))
    (values parameters i)))

(defun sf-member-value (text i)
  "RFC 9651 §4.2.1.1: an Item (RFC 9651 §4.2.3), or an Inner List
(RFC 9651 §4.2.1.2), its items apart by SP, in parentheses: (values VALUE
PARAMETERS NEXT)."
  (if (eql (sf-char text i) #\()
      (let ((items '()))
        (loop
          (setf i (sf-skip text (1+ i) " "))
          (when (eql (sf-char text i) #\))
            (multiple-value-bind (parameters next) (sf-parameters text (1+ i))
              (return (values (cons :inner-list (reverse items)) parameters next))))
          (multiple-value-bind (item next) (sf-bare-item text i)
            (multiple-value-bind (parameters next) (sf-parameters text next)
              (push (cons item parameters) items)
              (setf i next)))
          (unless (member (sf-char text i) '(#\Space #\)))
            (sf-fail text i "an Inner List's items are apart by spaces"))
          (when (eql (sf-char text i) #\))
            (decf i))))
      (multiple-value-bind (item next) (sf-bare-item text i)
        (multiple-value-bind (parameters next) (sf-parameters text next)
          (values item parameters next)))))

(defun parse-dictionary (text)
  "TEXT, a field's value (its lines combined, RFC 9651 §4.2), as a Dictionary
(RFC 9651 §4.2.2): members apart by OWS, a comma and OWS, each a key and
\"=\" and its value, or a key and parameters, true; nothing after the last
comma, and nothing left over. Empty, the empty Dictionary. A value that
does not parse is an HTTP-MESSAGE-ERROR."
  (let ((dictionary '())
        (i (sf-skip text 0 " ")))
    (loop while (< i (length text))
          do (multiple-value-bind (key next) (sf-key text i)
               (multiple-value-bind (value parameters next)
                   (if (eql (sf-char text next) #\=)
                       (sf-member-value text (1+ next))
                       (multiple-value-bind (parameters next) (sf-parameters text next)
                         (values t parameters next)))
                 (setf dictionary (sf-set dictionary key (cons value parameters))
                       i (sf-skip text next '(#\Space #\Tab)))))
             (when (< i (length text))
               (unless (eql (sf-char text i) #\,)
                 (sf-fail text i "members are apart by commas"))
               (setf i (sf-skip text (1+ i) '(#\Space #\Tab)))
               (when (= i (length text))
                 (sf-fail text i "a comma after the last member"))))
    dictionary))

(defun write-parameters (parameters out)
  "RFC 9651 §4.1.1.2: each parameter as \";\" and its key, and \"=\" and its
value unless that is true."
  (loop for (key . value) in parameters
        do (format out ";~a" key)
           (unless (eq value t)
             (write-char #\= out)
             (write-bare-item value '() out))))

(defun write-bare-item (item parameters out)
  "RFC 9651 §4.1.3: ITEM, as RFC 9651 §4.1.4 - §4.1.9 write each type (a
Decimal rounded to three places, RFC 9651 §4.1.5), then its PARAMETERS
(RFC 9651 §4.1.1.2), a true one by its key alone."
  (cond ((eq item t) (write-string "?1" out))
        ((null item) (write-string "?0" out))
        ((integerp item) (format out "~d" item))
        ((stringp item)
         (write-char #\" out)
         (loop for c across item do (when (find c "\"\\") (write-char #\\ out)) (write-char c out))
         (write-char #\" out))
        ((eq (first item) :token) (write-string (second item) out))
        ((eq (first item) :bytes) (format out ":~a:" (second item)))
        ((eq (first item) :decimal)
         ;; ROUND halves to even, as RFC 9651 §4.1.5 rounds
         (multiple-value-bind (whole thousandths) (floor (round (abs (second item)) 1/1000) 1000)
           (let ((fraction (string-right-trim "0" (format nil "~3,'0d" thousandths))))
             (format out "~:[~;-~]~d.~a" (minusp (second item)) whole (if (string= fraction "") "0" fraction)))))
        (t (error "Not a bare item: ~s" item)))
  (write-parameters parameters out))

(defun serialize-dictionary (dictionary)
  "RFC 9651 §4.1.2: DICTIONARY as a field's value, its members apart by a
comma and a space: a key, and \"=\" and its value unless that is true, an
Inner List (RFC 9651 §4.1.1.1) its items apart by spaces in parentheses;
then the member's parameters."
  (with-output-to-string (out)
    (loop for ((key value . parameters) . more) on dictionary
          do (write-string key out)
             (cond ((and (consp value) (eq (first value) :inner-list))
                    (write-string "=(" out)
                    (loop for ((item . item-parameters) . others) on (rest value)
                          do (write-bare-item item item-parameters out)
                             (when others (write-char #\Space out)))
                    (write-char #\) out)
                    (write-parameters parameters out))
                   ((eq value t) (write-parameters parameters out))
                   (t (write-char #\= out) (write-bare-item value parameters out)))
             (when more (write-string ", " out)))))
