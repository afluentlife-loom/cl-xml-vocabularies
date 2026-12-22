;;;; http2/test/h1.lisp — H1: HPACK against RFC 7541's own text, read from
;;;; its semantic form (quic/specs/semantic/rfc7541.xml): the static table
;;;; and Huffman code the source holds against Appendix A and B, the
;;;; integer examples of Appendix C.1, and every header block of C.2-C.6
;;;; decoded and encoded byte for byte, with the dynamic table after each.

(in-package #:cl-selvedge-http2-test)

(defun hpack-spec (expression)
  "EXPRESSION, an XPath, over RFC 7541's semantic form: its values, a list."
  (let ((value (xpath expression (semantic 7541))))
    (if (listp value) value (list value))))

(defun check-tables ()
  (check "RFC 7541 Appendix A: the static table the source holds is Table 1, all 61 entries"
         (hpack-spec "for $r in //section[@number = 'a']/table[head/cell = 'Index']/row
                      return concat($r/cell[1], ' ', $r/cell[2], ' ', $r/cell[3])")
         (loop for index from 1 for (name . value) across +static-table+
               collect (format nil "~d ~a ~a" index name value)))
  (check "RFC 7541 Appendix B: the Huffman code the source holds is the RFC's, each symbol's code and length, its bits the code's"
         (hpack-spec "for $c in //section[@number = 'b']/code
                      return concat($c/@sym, ' ', $c/@hex, ' ', $c/@len, ' ', $c/@bits)")
         (loop for symbol from 0 for (code . length) across +huffman-codes+
               collect (format nil "~d ~(~x~) ~d ~v,'0b" symbol code length length code))))

(defun check-integers ()
  "RFC 7541 Appendix C.1: each example's value and prefix from its title
(an octet boundary an 8-bit prefix), its octets from the bits drawn, the
prefix's unused bits (X) zero."
  (dolist (number '("c.1.1" "c.1.2" "c.1.3"))
    (let* ((section (format nil "//section[@number = '~a']" number))
           (title (first (hpack-spec (format nil "string(~a/@title)" section))))
           (text (first (hpack-spec (format nil "string(~a/text)" section))))
           (value (parse-integer (cl-ppcre:scan-to-strings "\\d+" title :start (search "Encoding" title))))
           (prefix (or (cl-ppcre:register-groups-bind (bits) ("(\\d+)-Bit Prefix" title) (parse-integer bits)) 8))
           (drawn (let ((rows '()))
                    (cl-ppcre:do-register-groups (bits) ("(?m)^\\s*\\|((?: [X01] \\|){8})" text)
                      (push (parse-integer (remove #\| (remove #\Space (substitute #\0 #\X bits))) :radix 2) rows))
                    (coerce (nreverse rows) 'octets))))
      (check (format nil "RFC 7541 §5.1, Appendix ~a: ~a, ~a" (string-upcase number) title
                     (octets-hex drawn))
             (list drawn value)
             (list (encode-hpack-integer value prefix)
                   (decode-hpack-integer drawn 0 prefix))))))

(defun example-fields (section part)
  "The fields of PART (encode or decoded) of SECTION's example, each (NAME
. VALUE)."
  (mapcar (lambda (pair) (let ((tab (position #\Tab pair))) (cons (subseq pair 0 tab) (subseq pair (1+ tab)))))
          (hpack-spec (format nil "for $f in //section[@number = '~a']/example/~a/field
                                   return concat($f/@name, codepoints-to-string(9), $f/@value)" section part))))

(defun check-examples ()
  "RFC 7541 Appendix C.2-C.6: each group's examples in order on one
connection (C.2's each on its own), a decoder and an encoder each keeping
its dynamic table. The table's size from the group's text
(SETTINGS_HEADER_TABLE_SIZE, else RFC 9113 §6.5.2's 4096); Huffman coding
when the group's title says so; a C.2 field's representation from its
example's title."
  (dolist (group '("c.2" "c.3" "c.4" "c.5" "c.6"))
    (let* ((path (format nil "//section[@number = '~a']" group))
           (title (first (hpack-spec (format nil "string(~a/@title)" path))))
           (text (cl-ppcre:regex-replace-all "\\s+" (first (hpack-spec (format nil "string(~a/text)" path))) " "))
           (size (or (cl-ppcre:register-groups-bind (n) ("SETTINGS_HEADER_TABLE_SIZE is set to the value of (\\d+)" text)
                       (parse-integer n))
                     4096))
           (huffman (and (search "with Huffman" title) t))
           (decoder (make-hpack-context :max-size size))
           (encoder (make-hpack-context :max-size size)))
      ;; an HTML RFC's sections are flat: a group's examples are those
      ;; numbered under it
      (dolist (section (hpack-spec (format nil "for $s in //section[example][starts-with(@number, '~a.')]
                                                return string($s/@number)" group)))
        (let* ((example (format nil "//section[@number = '~a']/example" section))
               (heading (first (hpack-spec (format nil "string(//section[@number = '~a']/@title)" section))))
               (how (cond ((search "without Indexing" heading) :without-indexing)
                          ((search "Never Indexed" heading) :never-indexed)
                          (t :incremental)))
               (block (hex-octets (first (hpack-spec (format nil "string(~a/octets/@hex)" example)))))
               (table (hpack-spec (format nil "for $e in ~a/dynamic-table/entry
                                               return concat($e/@size, ' ', $e/@name, ': ', $e/@value)" example)))
               (table-size (parse-integer (first (hpack-spec (format nil "string(~a/dynamic-table/@size)" example)))))
               (encode (example-fields section "encode")))
          (when (string= group "c.2")
            (setf decoder (make-hpack-context :max-size size)
                  encoder (make-hpack-context :max-size size)))
          (let ((decoded (hpack-decode decoder block))
                (encoded (hpack-encode encoder (mapcar (lambda (f) (if (eq how :incremental) f (list (car f) (cdr f) how)))
                                                       encode)
                                       :huffman huffman)))
            (check (format nil "RFC 7541 Appendix ~a, ~a: decoded to the RFC's header list, the dynamic table after as the RFC's (~d octets), and encoded to the same ~d octets"
                           (string-upcase section) heading table-size (length block))
                   (list (example-fields section "decoded") encode table table-size block)
                   (list decoded decoded
                         (mapcar (lambda (e) (format nil "~d ~a: ~a" (field-size (car e) (cdr e)) (car e) (cdr e)))
                                 (hpack-context-entries decoder))
                         (hpack-context-size decoder)
                         encoded))))))))

(defun hpack-refusal (thunk)
  ":REFUSED when THUNK signals an HPACK-ERROR, else :NONE."
  (handler-case (progn (funcall thunk) :none)
    (hpack-error () :refused)))

(defun check-refusals ()
  (let ((a (huffman-encode (octets (char-code #\a)))))
    (check "RFC 7541 §5.2: \"a\" Huffman coded is its five bits and three of padding; refused with an octet more of padding (eleven bits), with padding not all ones, and with EOS coded inside"
           (list :none :refused :refused :refused)
           (list (hpack-refusal (lambda () (huffman-decode a)))
                 (hpack-refusal (lambda () (huffman-decode (octets a #xff))))
                 (hpack-refusal (lambda () (huffman-decode (octets (logand (aref a 0) #xf8)))))
                 (hpack-refusal (lambda () (huffman-decode (hex-octets "ffffffff")))))))
  (check "RFC 7541 §6.1, RFC 7541 §2.3.3: index 0 refused, and one past the static and dynamic tables; 61, the static table's last, taken"
         (list :refused :refused :none)
         (list (hpack-refusal (lambda () (hpack-decode (make-hpack-context) (octets #x80))))
               (hpack-refusal (lambda () (hpack-decode (make-hpack-context) (octets #xbe))))
               (hpack-refusal (lambda () (hpack-decode (make-hpack-context) (octets #xbd))))))
  (check "RFC 7541 §4.2, RFC 7541 §6.3: a size update above the decoder's limit refused, and one after a header field; one first and within it taken, and the table evicted to fit"
         (list :refused :refused :none)
         (list (hpack-refusal (lambda () (hpack-decode (make-hpack-context :max-size 256) (encode-hpack-integer 257 5 #x20))))
               (hpack-refusal (lambda () (hpack-decode (make-hpack-context) (octets #x82 (encode-hpack-integer 0 5 #x20)))))
               (hpack-refusal (lambda () (hpack-decode (make-hpack-context) (octets (encode-hpack-integer 0 5 #x20) #x82))))))
  (check "RFC 7541 §5.1, RFC 7541 §5.2: an integer cut short refused, an integer longer than this decoder takes, and a string longer than its block"
         (list :refused :refused :refused)
         (list (hpack-refusal (lambda () (hpack-decode (make-hpack-context) (octets #xff #x80))))
               (hpack-refusal (lambda () (hpack-decode (make-hpack-context) (octets #xff (make-array 10 :initial-element #xff) 1))))
               (hpack-refusal (lambda () (hpack-decode (make-hpack-context) (octets #x40 #x05 #x61))))))
  (let ((context (make-hpack-context :max-size 100)))
    (hpack-decode context (hpack-encode (make-hpack-context :max-size 100) '(("a" . "b") ("cc" . "dd"))))
    (hpack-decode context (octets (encode-hpack-integer 40 5 #x20)))
    (check "RFC 7541 §4.3, RFC 7541 §4.4: a table of two entries (34 and 36 octets) cut to 40 keeps the newer; an entry larger than the table empties it and is not added"
           (list '(("cc" . "dd")) 36 '() 0)
           (list (hpack-context-entries context) (hpack-context-size context)
                 (progn (hpack-decode context (hpack-encode (make-hpack-context :max-size 40)
                                                            (list (cons "x" (make-string 20 :initial-element #\y)))))
                        (hpack-context-entries context))
                 (hpack-context-size context)))))

(defun run-h1 ()
  "H1: HPACK. Return the number passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-tables #'check-integers #'check-examples #'check-refusals
                      ;; every RFC section http2/src cites leads to its text (Q1's check)
                      (lambda () (selvedge-quic-test::check-citations "cl-xml-vocabularies/net-http2"))))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&H1: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))
