;;;; http/test/m2.lisp — M2: priorities (RFC 9218) and the Structured
;;;; Fields they are written in (RFC 9651), against their own text read from
;;;; the semantic forms (quic/specs/semantic/rfc9218.xml, rfc9651.xml): every
;;;; Dictionary example of RFC 9651 §3.2 and every Priority field of
;;;; RFC 9218, each figure's line rebuilt from its statement (name, the
;;;; derivation and value, "=" between, as the line was split); then the
;;;; rules the two state in prose, and the order a server sends in.

(in-package #:cl-selvedge-http-test)

(defun figure-fields (rfc figures &optional (statements "true()"))
  "Each figure FIGURES, an XPath, selects in RFC's semantic form, as the value
of the field its statements (those STATEMENTS, a predicate, keeps) write,
its lines combined with a comma (RFC 9651 §4.2): each statement's line
rebuilt, then the field's name, before its first \": \" or the first
\"=\", dropped."
  (let ((value (xpath (format nil "for $f in ~a
                                   return string-join(for $s in $f/statement[~a]
                                                      return string-join(($s/@name, $s/@derivation, $s/@value), '='), '|')"
                              figures statements)
                      (semantic rfc))))
    (loop for figure in (if (listp value) value (list value))
          collect (format nil "~{~a~^, ~}"
                          (loop for line in (uiop:split-string figure :separator "|")
                                collect (let ((colon (search ": " line)))
                                          (if colon (subseq line (+ colon 2)) (subseq line (1+ (position #\= line))))))))))

(defun check-dictionaries ()
  (let ((examples (figure-fields 9651 "//section[@number = '3.2']/figure")))
    (check "RFC 9651 §3.2: the section's six Dictionary examples are read from it, the last two lines of one field"
           6 (length examples))
    (check "RFC 9651 §3.2: each example parses to what its prose says it holds: a String and a Byte Sequence; false, then true twice, one with a Token parameter; a Decimal and an Inner List of Tokens; Inner Lists, Integers, parameters; two Integers, on one line or two"
           '((("en" "Applepie") ("da" (:bytes "w4ZibGV0w6ZydGU=")))
             (("a" nil) ("b" t) ("c" t ("foo" :token "bar")))
             (("rating" (:decimal 3/2)) ("feelings" (:inner-list ((:token "joy")) ((:token "sadness")))))
             (("a" (:inner-list (1) (2))) ("b" 3) ("c" 4 ("aa" :token "bb")) ("d" (:inner-list (5) (6)) ("valid" . t)))
             (("foo" 1) ("bar" 2))
             (("foo" 1) ("bar" 2)))
           (mapcar #'parse-dictionary examples))
    (check "RFC 9651 §4.1.2: each, serialized and parsed again, is what it was; RFC 9651 §4.1.1.2: written without the space after \";\""
           (append (mapcar #'parse-dictionary examples) (list "a=?0, b, c;foo=bar"))
           (append (mapcar (lambda (e) (parse-dictionary (serialize-dictionary (parse-dictionary e)))) examples)
                   (list (serialize-dictionary (parse-dictionary (second examples))))))
    (check "RFC 9651 §4.2.2: a key seen twice keeps its place and takes the later value; RFC 9651 §4.2: empty, an empty Dictionary"
           '((("a" 3) ("b" 2)) ())
           (list (parse-dictionary "a=1, b=2, a=3") (parse-dictionary "")))
    (check "RFC 9651 §4.2: a field that does not parse fails whole: a comma last, ?2, an upper-case key, an Inner List or a String not closed, members not apart by a comma, 16 digits, a Decimal of 4 places, an escape of another character"
           '(:refused :refused :refused :refused :refused :refused :refused :refused :refused)
           (mapcar (lambda (text) (refused (lambda () (parse-dictionary text))))
                   '("a=1," "a=?2" "A=1" "a=(1 2" "a=\"x" "a=1 b=2" "a=1234567890123456" "a=1.2345" "a=\"\\x\"")))))

(defun figure-message (section figure)
  "The fields of figure FIGURE of RFC 9218's SECTION, each statement a field
line, its name and value rebuilt: (NAME . VALUE)."
  (let ((lines (xpath (format nil "for $s in //section[@number = '~a']/figure[@n = ~d]/statement
                                   return string-join(($s/@name, $s/@derivation, $s/@value), '=')"
                              section figure)
                      (semantic 9218))))
    (loop for line in lines
          for at = (position #\= line :start 1)
          collect (cons (subseq line 0 at) (subseq line (1+ at))))))

(defun message-request (fields)
  "A request of FIELDS, its pseudo-header fields its method, scheme,
authority and path."
  (flet ((pseudo (name) (cdr (assoc name fields :test #'string=))))
    (make-request :method (pseudo ":method") :scheme (pseudo ":scheme") :authority (pseudo ":authority")
                  :path (pseudo ":path") :fields (remove #\: fields :key (lambda (f) (char (car f) 0))))))

(defun check-priorities ()
  (let ((fields (figure-fields 9218 "//figure[statement/@name = 'priority']" "@name = 'priority'")))
    (check "RFC 9218: its four Priority fields are read from it (RFC 9218 §4.1, RFC 9218 §4.2, and RFC 9218 §8's request and response)"
           4 (length fields))
    (check "RFC 9218 §4.1, RFC 9218 §4.2: each reads as its prose says: urgency 0; urgency 5, incremental; the same; urgency 1, the incremental parameter left at its default"
           '((0 nil) (5 t) (5 t) (1 nil))
           (mapcar #'field-priority fields))
    (check "RFC 9218 §5: each, written again as a Priority field's value, is what the RFC writes"
           fields
           (mapcar (lambda (f) (priority-field-value (field-priority f))) fields))
    (let* ((request (message-request (figure-message "8" 1)))
           (response (make-response :status 200
                                    :fields (remove #\: (figure-message "8" 2) :key (lambda (f) (char (car f) 0))))))
      (check "RFC 9218 §8: the server's urgency 1 over the client's 5, the client's incremental kept as the server leaves it out"
             '((5 t) (1 t))
             (list (request-priority request) (response-priority (request-priority request) response))))
    (check "RFC 9218 §4: no field, the defaults; a parameter not known, out of range or of another type ignored; a field that does not parse no signal"
           '((3 nil) (3 nil) (2 nil) (3 nil) (3 nil) (3 nil) (3 nil) (6 nil) (2 nil) (3 nil) (3 nil))
           (mapcar #'field-priority
                   '(nil "" "x=5, u=2" "u=8" "u=-1" "u=1.5" "i=1" "u=2, u=6" "u=2;x=?1" "u=2," "i=?1 u=1")))
    (check "RFC 9218 §5: the defaults written as no field; urgency 0 alone; incremental alone"
           '(nil "u=0" "i")
           (mapcar #'priority-field-value '((3 nil) (0 nil) (3 t))))))

(defun send-order (responses)
  "The order NEXT-TO-SEND sends RESPONSES in, each (ID URGENCY INCREMENTAL
PARTS), a part at a time: the IDs as sent."
  (let ((left (mapcar #'copy-list responses))
        (order '()))
    (loop for id = (next-to-send (mapcar (lambda (r) (subseq r 0 3)) left) (first order))
          while id
          do (push id order)
             (let ((response (assoc id left)))
               (when (zerop (decf (fourth response)))
                 (setf left (remove response left)))))
    (reverse order)))

(defun check-scheduling ()
  (check "RFC 9218 §10: the more urgent first; at one urgency the responses not incremental one by one, the lowest ID first; then the incremental ones sharing, a part each in turn"
         '(9 9 1 1 3 3 5 7 5 7 5 11)
         (send-order '((1 3 nil 2) (3 3 nil 2) (5 5 t 3) (7 5 t 2) (9 0 nil 2) (11 6 t 1))))
  (check "RFC 9218 §10: with none to send, none; one response alone sent whatever its priority"
         '(nil 4)
         (list (next-to-send '()) (next-to-send '((4 7 t)) 4))))

(defun run-m2 ()
  "M2: priorities and Structured Fields. Return the number passed and the
number failed."
  (setf *results* '())
  (dolist (part (list #'check-dictionaries #'check-priorities #'check-scheduling))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&M2: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))
