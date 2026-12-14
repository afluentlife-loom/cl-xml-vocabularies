;;;; xforms/src/form-functions.lisp — the XForms 1.1 Function Library (XForms
;;;; 1.1 §7.5 – §7.11) for the in-process FormModel (XF1, 2026-10-17).
;;;;
;;;; THE DOOR. A FormModel evaluates every expression through FM-EVAL
;;;; (form-model.lisp), which binds EVAL:*DECLARED-FUNCTION-PROVIDERS* to the
;;;; engine's providers plus ONE more, made here by XFORMS-FUNCTION-PROVIDER for
;;;; that evaluation's site. So these functions exist only inside a FormModel's
;;;; evaluation: nothing is registered globally, and an image's other XPath —
;;;; XSLT, XQuery, the compiler's own stylesheets — never sees an XForms
;;;; avg() where it wrote fn:avg(). XForms 1.1 §7.5: "The XForms Function
;;;; Library includes the entire [XPath 1.0] Core Function Library"; the
;;;; additions are UNPREFIXED names, which the engine's call IR carries as a
;;;; bare string (`(:call "instance" …)', measured 2026-10-17), so the
;;;; resolver claims a string name only — `fn:avg' stays fn's.
;;;;
;;;; Arguments are converted by the ENGINE's own string(), number() and
;;;; boolean() (ARG-STRING, ARG-NUMBER, ARG-BOOLEAN evaluate the call IR around
;;;; the argument), so the XPath 1.0 conversions have one owner. NaN is the
;;;; engine's :NAN; a boolean its :TRUE / :FALSE.
;;;;
;;;; XForms 1.1 §7.5: "If an error occurs in an XPath function, then an 4.5.2
;;;; The xforms-compute-exception Event or 4.5.1 The xforms-binding-exception
;;;; Event occurs" — a function here raises XFORMS-FUNCTION-ERROR, and FM-EVAL's
;;;; caller decides which of the two the expression's position makes it.
;;;;
;;;; if() (XForms 1.1 §7.8.1, deprecated) is NOT here: `if(' is XPath 2.0's
;;;; conditional keyword, so parse-xpath refuses the call (XPST0003) before any
;;;; provider is asked. That is the engine's XPath-compat gap, named for the
;;;; engine queue in REPORT.md (XF2), not a FormModel function.
;;;;
;;;; ENGINE INTERNALS REACHED HERE (`pkg::name'):
;;;;   eval::eval-xpath-ir — an argument IR's value in the call's environment

(in-package #:cl-xml-vocabularies-xforms)

(define-condition xforms-function-error (error)
  ((function :initarg :function :reader xforms-function-error-function)
   (message :initarg :message :reader xforms-function-error-message))
  (:report (lambda (c s)
             (format s "XForms function ~a(): ~a"
                     (xforms-function-error-function c) (xforms-function-error-message c))))
  (:documentation
   "An error in an XForms function (XForms 1.1 §7.5): which exception it
    becomes is the evaluating expression's business (FM-EVAL's caller)."))

(defun function-error (name format-control &rest args)
  (error 'xforms-function-error :function name
                                :message (apply #'format nil format-control args)))

(defstruct (xpath-site (:constructor make-xpath-site
                           (form-model &key current context event model)))
  "What an XForms function needs of the expression calling it: the FormModel;
   CURRENT, the context node the evaluation began with (XForms 1.1 §7.10.2
   current()); CONTEXT, the in-scope evaluation context node of the element
   holding the expression (XForms 1.1 §7.10.4 context()); EVENT, the
   context information of the event whose handler holds the expression, an
   alist (XForms 1.1 §7.11.2 event()), NIL outside an action; MODEL, the
   FM-MODEL whose default instance instance() with no argument names."
  form-model current context event model)

;;; ── Argument conversion: the engine's own functions ──────────────────

(defun arg-value (ir env) (cl-xml-vocabularies/eval::eval-xpath-ir ir env))

(defun arg-string (ir env)
  "IR's value as by XPath string()."
  (let ((v (arg-value (list :call "string" ir) env)))
    (if (consp v) (car v) v)))

(defun arg-number (ir env)
  "IR's value as by XPath number(): a double, or :NAN."
  (let ((v (arg-value (list :call "number" ir) env)))
    (if (consp v) (car v) v)))

(defun arg-boolean (ir env)
  "IR's value as by XPath boolean(), as a Lisp boolean."
  (let ((v (arg-value (list :call "boolean" ir) env)))
    (eq (if (consp v) (car v) v) :true)))

(defun arg-nodes (ir env)
  (let ((v (arg-value ir env)))
    (remove-if-not #'nav:node-p (if (listp v) v (list v)))))

(defun xpath-boolean (b) (if b :true :false))

(defun node-number-string (string)
  "STRING as an XPath 1.0 number (XPath 1.0's Number: an optional minus,
   digits with at most one point): a double, or :NAN. The one reading of a
   node's number for the XForms functions and the range control."
  (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) string)))
    (or (and (cl-ppcre:scan "^-?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)$" s)
             (let ((neg (char= (char s 0) #\-))
                   (body (string-left-trim "-" s)))
               (let* ((dot (position #\. body))
                      (int (if dot (subseq body 0 dot) body))
                      (frac (if dot (subseq body (1+ dot)) ""))
                      (v (+ (if (plusp (length int)) (parse-integer int) 0)
                            (if (plusp (length frac)) (/ (parse-integer frac) (expt 10 (length frac))) 0))))
                 (coerce (if neg (- v) v) 'double-float))))
        :nan)))

(defun node-number (node)
  "A node's string-value as an XPath 1.0 number: a double, or :NAN."
  (node-number-string (nav:string-value node)))

;;; ── 7.6 Boolean, 7.7 Number functions ────────────────────────────────

(defun fn-boolean-from-string (site env s)
  "XForms 1.1 §7.6.1: true for \"true\" or \"1\", case-insensitively; false
   otherwise."
  (declare (ignore site))
  (let ((v (arg-string s env)))
    (xpath-boolean (or (string-equal v "true") (string= v "1")))))

(defun luhn-p (digits)
  (let ((sum 0))
    (loop for i from 0
          for c across (reverse digits)
          for d = (digit-char-p c)
          do (incf sum (if (oddp i) (let ((x (* 2 d))) (if (> x 9) (- x 9) x)) d)))
    (zerop (mod sum 10))))

(defun fn-is-card-number (site env &optional s)
  "XForms 1.1 §7.6.2: the card-number pattern (XForms 1.1 §5.2.7,
   [0-9]{12,19}), then the Luhn formula; the string-value of the context node
   when the argument is omitted."
  (let ((v (if s (arg-string s env) (nav:string-value (xpath-site-current site)))))
    (xpath-boolean (and (<= 12 (length v) 19) (every #'digit-char-p v) (luhn-p v)))))

(defun node-numbers (name ir env)
  "The numbers of IR's nodes, or :NAN when it is empty or any is NaN — the
   rule avg(), min() and max() share (XForms 1.1 §7.7.1 – §7.7.3: \"If the
   parameter is an empty node-set, or if any of the nodes evaluate to NaN,
   the return value is NaN\")."
  (declare (ignore name))
  (let ((ns (mapcar #'node-number (arg-nodes ir env))))
    (if (or (null ns) (member :nan ns)) :nan ns)))

(defun fn-avg (site env ir)
  "XForms 1.1 §7.7.1."
  (declare (ignore site))
  (let ((ns (node-numbers "avg" ir env)))
    (if (eq ns :nan) :nan (/ (reduce #'+ ns) (length ns)))))

(defun fn-min (site env ir)
  "XForms 1.1 §7.7.2."
  (declare (ignore site))
  (let ((ns (node-numbers "min" ir env))) (if (eq ns :nan) :nan (reduce #'min ns))))

(defun fn-max (site env ir)
  "XForms 1.1 §7.7.3."
  (declare (ignore site))
  (let ((ns (node-numbers "max" ir env))) (if (eq ns :nan) :nan (reduce #'max ns))))

(defun fn-count-non-empty (site env ir)
  "XForms 1.1 §7.7.4: nodes whose string-value is not empty."
  (declare (ignore site))
  (coerce (count-if (lambda (n) (plusp (length (nav:string-value n)))) (arg-nodes ir env))
          'double-float))

(defun fn-index (site env ir)
  "XForms 1.1 §7.7.5: the repeat index of the repeat whose id is the
   argument; NaN when it identifies no repeat."
  (let ((i (repeat-index-by-id (xpath-site-form-model site) (arg-string ir env))))
    (if i (coerce i 'double-float) :nan)))

(defun fn-power (site env base exponent)
  "XForms 1.1 §7.7.6: NaN when the result is not a real number."
  (declare (ignore site))
  (let ((b (arg-number base env)) (e (arg-number exponent env)))
    (if (or (eq b :nan) (eq e :nan) (not (realp b)) (not (realp e)))
        :nan
        (let ((r (handler-case (expt b e) (error () :nan))))
          (if (realp r) (coerce r 'double-float) :nan)))))

(defun fn-random (site env &optional seed)
  "XForms 1.1 §7.7.7: [0.0, 1.0); random(true) reseeds first. The generator
   is the form's, seeded by the host at model creation (MAKE-FORM-MODEL's
   RANDOM-SEED, decision of 2026-11-14); random(true) reseeds it from its own next
   draw, so a host's fixed seed fixes every value the form draws."
  (let ((fm (xpath-site-form-model site)))
    (when (and seed (arg-boolean seed env))
      (setf (form-model-random-state fm)
            (sb-ext:seed-random-state (random (expt 2 64) (form-model-random-state fm)))))
    (random 1d0 (form-model-random-state fm))))

;;; ── 7.8 String functions ─────────────────────────────────────────────

(defun qname-but-not-ncname-p (s)
  (let ((colon (position #\: s)))
    (and colon (plusp colon) (< colon (1- (length s))) (not (find #\: s :start (1+ colon))))))

(defun fn-property (site env ir)
  "XForms 1.1 §7.8.2: version 1.1, conformance-level full; any other NCName
   is reserved (\"Their use results in an exception\"); a QName that is not
   an NCName is implementation-specific, here unsupported: empty string."
  (declare (ignore site))
  (let ((name (arg-string ir env)))
    (cond ((string= name "version") "1.1")
          ((string= name "conformance-level") "full")
          ((qname-but-not-ncname-p name) "")
          (t (function-error "property" "reserved property name ~s" name)))))

(defun digest-algorithm (name algorithm)
  "The ironclad digest XForms 1.1 §7.8.3 / §7.8.4 names ALGORITHM: MD5,
   SHA-1, SHA-256, SHA-384, SHA-512. \"Any other NCName — Reserved. Their use
   results in an exception\"; a QNameButNotNCName names an
   implementation-specific algorithm, and none is supported here: \"If the
   implementation does not support the indicated hash algorithm, then an
   exception occurs\"."
  (or (cdr (assoc algorithm '(("MD5" . :md5) ("SHA-1" . :sha1) ("SHA-256" . :sha256)
                              ("SHA-384" . :sha384) ("SHA-512" . :sha512))
                  :test #'string=))
      (function-error name "unsupported hash algorithm ~s" algorithm)))

(defun base64 (octets)
  "OCTETS in the base64 encoding of XML Schema's base64Binary (RFC 2045's
   alphabet, `=' padding, no line breaks)."
  (let ((alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
    (with-output-to-string (s)
      (loop for i from 0 below (length octets) by 3
            for n = (- (min (+ i 3) (length octets)) i)
            for word = (logior (ash (aref octets i) 16)
                               (if (> n 1) (ash (aref octets (+ i 1)) 8) 0)
                               (if (> n 2) (aref octets (+ i 2)) 0))
            do (loop for k from 0 below 4
                     do (write-char (if (<= k n) (char alphabet (ldb (byte 6 (- 18 (* 6 k))) word)) #\=) s))))))

(defun encode-octets (name octets encoding)
  "OCTETS encoded as XForms 1.1 §7.8.3 says: \"hex\" (lower case) or
   \"base64\", the default; \"Any other string value given for the encoding
   method results in an exception\"."
  (cond ((or (null encoding) (string= encoding "base64")) (base64 octets))
        ((string= encoding "hex") (string-downcase (ironclad:byte-array-to-hex-string octets)))
        (t (function-error name "unknown encoding method ~s" encoding))))

(defun utf-8 (s) (sb-ext:string-to-octets s :external-format :utf-8))

(defun fn-digest (site env data algorithm &optional encoding)
  "XForms 1.1 §7.8.3: DATA serialized as UTF-8, hashed, encoded."
  (declare (ignore site))
  (let ((digest (digest-algorithm "digest" (arg-string algorithm env)))
        (encoding (and encoding (arg-string encoding env))))
    ;; the encoding is judged before the hash is computed, so a bad one is
    ;; the exception whatever the data
    (encode-octets "digest" (ironclad:digest-sequence digest (utf-8 (arg-string data env)))
                   encoding)))

(defun fn-hmac (site env key data algorithm &optional encoding)
  "XForms 1.1 §7.8.4: KEY and DATA serialized as UTF-8, HMAC with the named
   hash, encoded."
  (declare (ignore site))
  (let* ((digest (digest-algorithm "hmac" (arg-string algorithm env)))
         (encoding (and encoding (arg-string encoding env)))
         (mac (ironclad:make-hmac (utf-8 (arg-string key env)) digest)))
    (ironclad:update-hmac mac (utf-8 (arg-string data env)))
    (encode-octets "hmac" (ironclad:hmac-digest mac) encoding)))

;;; ── 7.9 Date and time functions ──────────────────────────────────────

(defun parse-date-parts (s &key time)
  "S as a lexical xsd:date (TIME NIL) or xsd:dateTime (TIME T):
   (values year month day hour minute second tz-minutes-or-nil), or NIL."
  (let* ((rx (if time
                 "^(-?\\d{4,})-(\\d{2})-(\\d{2})T(\\d{2}):(\\d{2}):(\\d{2}(?:\\.\\d+)?)(Z|[+-]\\d{2}:\\d{2})?$"
                 "^(-?\\d{4,})-(\\d{2})-(\\d{2})(Z|[+-]\\d{2}:\\d{2})?$")))
    (multiple-value-bind (m groups) (cl-ppcre:scan-to-strings rx s)
      (when m
        (let* ((y (parse-integer (aref groups 0))) (mo (parse-integer (aref groups 1)))
               (d (parse-integer (aref groups 2)))
               (h (if time (parse-integer (aref groups 3)) 0))
               (mi (if time (parse-integer (aref groups 4)) 0))
               (sec (if time (let ((*read-default-float-format* 'double-float))
                               (read-from-string (aref groups 5)))
                        0))
               (tz (aref groups (if time 6 3))))
          (when (and (<= 1 mo 12) (<= 1 d (days-in-month y mo))
                     (or (and (< h 24) (< mi 60) (< sec 60)) (and (= h 24) (zerop mi) (zerop sec))))
            (values y mo d h mi sec (tz-minutes tz))))))))

(defun tz-minutes (tz)
  (cond ((null tz) nil)
        ((string= tz "Z") 0)
        (t (* (if (char= (char tz 0) #\-) -1 1)
              (+ (* 60 (parse-integer tz :start 1 :end 3)) (parse-integer tz :start 4 :end 6))))))

(defun leap-year-p (y) (and (zerop (mod y 4)) (or (plusp (mod y 100)) (zerop (mod y 400)))))

(defun days-in-month (y m)
  (if (= m 2) (if (leap-year-p y) 29 28) (nth (1- m) '(31 28 31 30 31 30 31 31 30 31 30 31))))

(defun days-from-civil (y m d)
  "Days from 1970-01-01 to the proleptic Gregorian date Y-M-D."
  (let* ((y (if (<= m 2) (1- y) y))
         (era (floor y 400))
         (yoe (- y (* era 400)))
         (doy (+ (floor (+ (* 153 (+ m (if (> m 2) -3 9))) 2) 5) (1- d)))
         (doe (+ (* yoe 365) (floor yoe 4) (- (floor yoe 100)) doy)))
    (+ (* era 146097) doe -719468)))

(defun civil-from-days (z)
  "The (values year month day) of the day Z days from 1970-01-01."
  (let* ((z (+ z 719468))
         (era (floor z 146097))
         (doe (- z (* era 146097)))
         (yoe (floor (- doe (floor doe 1460) (- (floor doe 36524)) (floor doe 146096)) 365))
         (y (+ yoe (* era 400)))
         (doy (- doe (- (+ (* 365 yoe) (floor yoe 4)) (floor yoe 100))))
         (mp (floor (+ (* 5 doy) 2) 153))
         (d (1+ (- doy (floor (+ (* 153 mp) 2) 5))))
         (m (if (< mp 10) (+ mp 3) (- mp 9))))
    (values (if (<= m 2) (1+ y) y) m d)))

(defun date-time-seconds (y mo d h mi sec tz)
  "Seconds from 1970-01-01T00:00:00Z, normalized to UTC (no timezone: UTC)."
  (- (+ (* 86400 (days-from-civil y mo d)) (* 3600 h) (* 60 mi) sec) (* 60 (or tz 0))))

(defun fn-days-from-date (site env ir)
  "XForms 1.1 §7.9.4: whole days from 1970-01-01 of a lexical xsd:date or
   xsd:dateTime \"(normalized to UTC)\"; an xsd:date's timezone is ignored;
   NaN otherwise."
  (declare (ignore site))
  (let ((s (string-trim " " (arg-string ir env))))
    (multiple-value-bind (y mo d) (parse-date-parts s)
      (if y
          (coerce (days-from-civil y mo d) 'double-float)
          (multiple-value-bind (y mo d h mi sec tz) (parse-date-parts s :time t)
            (if y
                (coerce (floor (date-time-seconds y mo d h mi sec tz) 86400) 'double-float)
                :nan))))))

(defun round-half-up (x) (floor (+ x 1/2)))

(defun fn-days-to-date (site env ir)
  "XForms 1.1 §7.9.5: the number rounded, as an xsd:date; NaN gives \"\"."
  (declare (ignore site))
  (let ((n (arg-number ir env)))
    (if (not (realp n))
        ""
        (multiple-value-bind (y m d) (civil-from-days (round-half-up (rational n)))
          (format nil "~4,'0d-~2,'0d-~2,'0d" y m d)))))

(defun fn-seconds-from-date-time (site env ir)
  "XForms 1.1 §7.9.6: seconds from 1970-01-01T00:00:00Z of a lexical
   xsd:dateTime, UTC when it has no timezone; NaN otherwise."
  (declare (ignore site))
  (multiple-value-bind (y mo d h mi sec tz) (parse-date-parts (string-trim " " (arg-string ir env)) :time t)
    (if y (coerce (date-time-seconds y mo d h mi sec tz) 'double-float) :nan)))

(defun format-date-time (seconds &optional (tz 0))
  "SECONDS from the epoch as a lexical xsd:dateTime in timezone TZ minutes."
  (multiple-value-bind (days rem) (floor (+ seconds (* 60 tz)) 86400)
    (multiple-value-bind (y m d) (civil-from-days days)
      (multiple-value-bind (h r) (floor rem 3600)
        (multiple-value-bind (mi s) (floor r 60)
          (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0d~a" y m d h mi (floor s)
                  (if (zerop tz) "Z"
                      (multiple-value-bind (th tm) (floor (abs tz) 60)
                        (format nil "~a~2,'0d:~2,'0d" (if (minusp tz) "-" "+") th tm)))))))))

(defun fn-seconds-to-date-time (site env ir)
  "XForms 1.1 §7.9.7: the number rounded, as a UTC xsd:dateTime; NaN gives
   \"\"."
  (declare (ignore site))
  (let ((n (arg-number ir env)))
    (if (realp n) (format-date-time (round-half-up (rational n))) "")))

(defun local-tz-minutes (site)
  "The local timezone, minutes east of UTC: the one the host gave the form
   at model creation (MAKE-FORM-MODEL's TIMEZONE, by default UTC — decision
   460), never the image's."
  (form-model-timezone (xpath-site-form-model site)))

(defun fn-adjust-date-time-to-timezone (site env ir)
  "XForms 1.1 §7.9.8: a lexical xsd:dateTime adjusted to the local timezone;
   with no timezone, the local one is attached; \"\" otherwise."
  (let ((s (string-trim " " (arg-string ir env))))
    (multiple-value-bind (y mo d h mi sec tz) (parse-date-parts s :time t)
      (cond ((null y) "")
            ((null tz) (format nil "~a~a" s (subseq (format-date-time 0 (local-tz-minutes site)) 19)))
            (t (format-date-time (date-time-seconds y mo d h mi sec tz) (local-tz-minutes site)))))))

(defun parse-duration (s)
  "S as a lexical xsd:duration: (values sign years months days hours minutes
   seconds), or NIL."
  (multiple-value-bind (m g)
      (cl-ppcre:scan-to-strings
       "^(-)?P(?:(\\d+)Y)?(?:(\\d+)M)?(?:(\\d+)D)?(?:T(?:(\\d+)H)?(?:(\\d+)M)?(?:(\\d+(?:\\.\\d+)?)S)?)?$" s)
    (when (and m (string/= s "P") (string/= s "-P") (not (cl-ppcre:scan "T$" s)))
      (flet ((n (i) (let ((x (aref g i))) (if x (let ((*read-default-float-format* 'double-float))
                                                  (read-from-string x))
                                              0))))
        (values (if (aref g 0) -1 1) (n 1) (n 2) (n 3) (n 4) (n 5) (n 6))))))

(defun fn-seconds (site env ir)
  "XForms 1.1 §7.9.9: a duration's days, hours, minutes and seconds as
   seconds, signed; years and months ignored; NaN otherwise."
  (declare (ignore site))
  (multiple-value-bind (sign y mo d h mi s) (parse-duration (string-trim " " (arg-string ir env)))
    (declare (ignore y mo))
    (if sign (coerce (* sign (+ s (* 60 mi) (* 3600 h) (* 86400 d))) 'double-float) :nan)))

(defun fn-months (site env ir)
  "XForms 1.1 §7.9.10: a duration's years and months as months, signed; NaN
   otherwise."
  (declare (ignore site))
  (multiple-value-bind (sign y mo) (parse-duration (string-trim " " (arg-string ir env)))
    (if sign (coerce (* sign (+ mo (* 12 y))) 'double-float) :nan)))

(defun now-seconds ()
  (- (get-universal-time) (encode-universal-time 0 0 0 1 1 1970 0)))

(defun fn-now (site env)
  "XForms 1.1 §7.9.3: the current UTC dateTime."
  (declare (ignore site env))
  (format-date-time (now-seconds)))

(defun fn-local-date-time (site env)
  "XForms 1.1 §7.9.2: now(), in the local timezone."
  (declare (ignore env))
  (format-date-time (now-seconds) (local-tz-minutes site)))

(defun fn-local-date (site env)
  "XForms 1.1 §7.9.1: the local date, with its timezone."
  (declare (ignore env))
  (let ((dt (format-date-time (now-seconds) (local-tz-minutes site))))
    (concatenate 'string (subseq dt 0 10) (subseq dt 19))))

;;; ── 7.10 Node-set, 7.11 Object functions ─────────────────────────────

(defun fn-instance (site env &optional ir)
  "XForms 1.1 §7.10.1: no argument or \"\", the default instance's root
   element in the model of the current context node; else the root element
   of the instance with that id IN THE SAME MODEL, and an empty node-set in
   all other cases."
  (let ((id (if ir (arg-string ir env) ""))
        (model (xpath-site-model site)))
    (let ((instance (if (string= id "")
                        (first (fm-model-instances model))
                        (find id (fm-model-instances model) :key #'fm-instance-id :test #'equal))))
      (if (and instance (fm-instance-document instance))
          (list (nav:document-element (fm-instance-document instance)))
          '()))))

(defun fn-current (site env)
  "XForms 1.1 §7.10.2: the context node the expression's evaluation began
   with."
  (declare (ignore env))
  (let ((c (xpath-site-current site))) (if c (list c) '())))

(defun fn-context (site env)
  "XForms 1.1 §7.10.4: the in-scope evaluation context node of the element
   holding the expression."
  (declare (ignore env))
  (let ((c (or (xpath-site-context site) (xpath-site-current site)))) (if c (list c) '())))

(defun idrefs (ir env)
  "The IDREFs XForms 1.1 §7.10.3's object parameter gives: each node's
   string-value, or a string's space-separated tokens."
  (let ((v (arg-value ir env)))
    (loop for item in (if (listp v) v (list v))
          append (cl-ppcre:split "\\s+" (string-trim " " (if (nav:node-p item) (nav:string-value item)
                                                             (arg-string (list :literal (princ-to-string item)) env)))))))

(defun fn-id (site env object &optional nodes)
  "XForms 1.1 §7.10.3: the elements, in the instance documents of NODES (else
   the context node's), with an ID that is one of OBJECT's IDREFs — an xml:id,
   or an attribute or the element's content that the type model item property,
   xsi:type or the model's schema makes an xsd:ID (ELEMENT-IDS; the schema
   since internal record of 2026-12-04)."
  (let* ((fm (xpath-site-form-model site))
         (ids (idrefs object env))
         (roots (remove-duplicates
                 (mapcar #'node-document-root (or (and nodes (arg-nodes nodes env))
                                                  (list (xpath-site-current site)))))))
    (loop for root in roots
          for model = (node-model fm root)
          for schema = (and model (document-schema-ids fm model root))
          append (loop for e in (subtree-elements root)
                       when (intersection (element-ids fm model e schema) ids :test #'equal)
                         collect e))))

(defun fn-choose (site env test a b)
  "XForms 1.1 §7.11.1: both objects evaluated, the chosen one returned as it
   is."
  (declare (ignore site))
  (let ((ta (arg-boolean test env)) (va (arg-value a env)) (vb (arg-value b env)))
    (if ta va vb)))

(defun fn-event (site env ir)
  "XForms 1.1 §7.11.2: the property of the event whose handler holds the
   expression; \"If invoked for any other XPath expression … this function
   returns the empty string\"; an absent property is an empty node-set."
  (let ((name (arg-string ir env)))
    (cond ((null (xpath-site-event site)) "")
          (t (let ((hit (assoc name (xpath-site-event site) :test #'string=)))
               (if hit (cdr hit) '()))))))

;;; ── The provider ─────────────────────────────────────────────────────

(defparameter +xforms-functions+
  '(("boolean-from-string" 1 1 fn-boolean-from-string)
    ("is-card-number" 0 1 fn-is-card-number)
    ("avg" 1 1 fn-avg) ("min" 1 1 fn-min) ("max" 1 1 fn-max)
    ("count-non-empty" 1 1 fn-count-non-empty)
    ("index" 1 1 fn-index) ("power" 2 2 fn-power) ("random" 0 1 fn-random)
    ("property" 1 1 fn-property) ("digest" 2 3 fn-digest) ("hmac" 3 4 fn-hmac)
    ("local-date" 0 0 fn-local-date) ("local-dateTime" 0 0 fn-local-date-time)
    ("now" 0 0 fn-now) ("days-from-date" 1 1 fn-days-from-date)
    ("days-to-date" 1 1 fn-days-to-date)
    ("seconds-from-dateTime" 1 1 fn-seconds-from-date-time)
    ("seconds-to-dateTime" 1 1 fn-seconds-to-date-time)
    ("adjust-dateTime-to-timezone" 1 1 fn-adjust-date-time-to-timezone)
    ("seconds" 1 1 fn-seconds) ("months" 1 1 fn-months)
    ("instance" 0 1 fn-instance) ("current" 0 0 fn-current) ("id" 1 2 fn-id)
    ("context" 0 0 fn-context) ("choose" 3 3 fn-choose) ("event" 1 1 fn-event))
  "The XForms 1.1 functions (XForms 1.1 §7.6 – §7.11) beyond XPath 1.0's:
   (NAME MIN-ARITY MAX-ARITY FUNCTION). compare() is fn:compare, which answers
   as XForms 1.1 §7.7.8 does; if() is the engine's gap (see the header).")

(defun xforms-function-entry (name arity)
  (and (stringp name)
       (let ((row (assoc name +xforms-functions+ :test #'string=)))
         (and row (<= (second row) arity (third row)) row))))

(defun xforms-function-provider (site)
  "The declared-function provider row for one evaluation at SITE: (KEY
   RESOLVER APPLIER) as EVAL:*DECLARED-FUNCTION-PROVIDERS* holds it. The
   resolver claims an unprefixed XForms function name; the applier calls its
   function with SITE, the environment and the argument IRs."
  (list :xforms-1.1
        (lambda (name arity)
          (let ((row (xforms-function-entry name arity)))
            (when row (values row t))))
        (lambda (row arg-irs env)
          (apply (fourth row) site env arg-irs))))
