;;;; http/src/priority.lisp — HTTP's extensible priorities, apart from the
;;;; version that carries them (RFC 9218): the urgency and incremental
;;;; parameters (RFC 9218 §4), read from a Priority field (RFC 9218 §5) or
;;;; from what a PRIORITY_UPDATE frame carries (RFC 9218 §7), a server's
;;;; signal merged over a client's (RFC 9218 §8), and the order a server
;;;; sends its responses in (RFC 9218 §10). HTTP/2 and HTTP/3 each carry the
;;;; signal in their own frames and ask NEXT-TO-SEND which stream goes next.
;;;;
;;;; A priority is a list (URGENCY INCREMENTAL): an integer 0 to 7, the
;;;; smaller sent first (RFC 9218 §4.1), and true when the response is of use
;;;; in parts as it arrives (RFC 9218 §4.2).

(in-package #:cl-selvedge-http)

(defparameter +default-priority+ '(3 nil)
  "RFC 9218 §4.1, RFC 9218 §4.2: urgency 3, not incremental.")

(defun field-priority (value &optional (base +default-priority+))
  "The priority VALUE, a Priority field's value or a PRIORITY_UPDATE's, sets
over BASE: u an Integer 0 to 7, i a Boolean (RFC 9218 §4.1, RFC 9218 §4.2);
a parameter not known, out of range or of another type ignored, and a
value that does not parse as a Dictionary none at all (RFC 9218 §4). NIL
VALUE, no field, sets nothing. BASE is the defaults for a request
(RFC 9218 §4) and for a PRIORITY_UPDATE (RFC 9218 §7); for a response's
field it is the client's priority, which a parameter the server leaves out
keeps (RFC 9218 §8)."
  (let ((dictionary (and value (handler-case (parse-dictionary value)
                                 (http-message-error () '()))))
        (urgency (first base))
        (incremental (second base)))
    (let ((u (second (assoc "u" dictionary :test #'string=)))
          (i (assoc "i" dictionary :test #'string=)))
      (when (and (integerp u) (<= 0 u 7))
        (setf urgency u))
      (when (and i (member (second i) '(t nil)))
        (setf incremental (second i))))
    (list urgency incremental)))

(defun request-priority (request)
  "REQUEST's priority, from its Priority field (RFC 9218 §5), the defaults
for what that leaves out (RFC 9218 §4)."
  (field-priority (field-value (request-fields request) "priority")))

(defun response-priority (priority response)
  "PRIORITY, the client's, with what RESPONSE's Priority field sets over it:
the server's value preferred, a parameter it leaves out the client's
(RFC 9218 §8)."
  (field-priority (field-value (response-fields response) "priority") priority))

(defun priority-field-value (priority)
  "PRIORITY as a Priority field's value (RFC 9218 §5), each parameter at
its default left out, which the receiver takes as the default (RFC 9218 §4):
NIL when both are."
  (destructuring-bind (urgency incremental) priority
    (let ((dictionary (append (unless (= urgency (first +default-priority+)) (list (list "u" urgency)))
                              (when incremental (list (list "i" t))))))
      (and dictionary (serialize-dictionary dictionary)))))

(defun next-to-send (candidates &optional last)
  "Of CANDIDATES, each (ID URGENCY INCREMENTAL) for a response with
something to send now, the ID to send a part of next (RFC 9218 §10): the
smallest urgency first; at it a response not incremental first, the lowest
ID, whole, before the next; else the incremental ones in turn, the one
after LAST (the ID sent before), so they share the connection. NIL when
there are none."
  (let* ((urgency (loop for (nil u) in candidates minimize u))
         (level (remove urgency candidates :key #'second :test-not #'eql))
         (whole (remove t level :key #'third :test #'eq))
         (ids (sort (mapcar #'first (or whole level)) #'<)))
    (cond ((null candidates) nil)
          (whole (first ids))
          (t (or (find-if (lambda (id) (and last (> id last))) ids) (first ids))))))
