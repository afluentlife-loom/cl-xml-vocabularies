;;;; octets.lisp — cl-xml-vocabularies/text: the engine's ONE meet between
;;;; octets and strings (internal record of 2026-12-10; decisions 2380, 2375, 2377).
;;;;
;;;; TEXT:DECODE-OCTETS and TEXT:ENCODE-STRING. Every SB-EXT:OCTETS-TO-STRING
;;;; and SB-EXT:STRING-TO-OCTETS of src/ came through here at internal record of 2026-12-10
;;;; (internal record of 2026-12-10): the same answer on every
;;;; implementation, decided by the specifications and not by a host's codec.
;;;;
;;;; UTF-8 IS READ STRICTLY. An ill-formed sequence is never read as a
;;;; character. By default each MAXIMAL SUBPART of it reads as one U+FFFD
;;;; (decision 2375, David: "as a strict UTF-8 decoder does"), the practice
;;;; the Unicode Standard describes in its 3.9.6 (tracked as
;;;; specs/unicode-18-ch03.xml since internal record of 2026-12-10).
;;;;
;;;; SOURCE. The Unicode Consortium. The Unicode Standard, Version 18.0.0,
;;;; (South San Francisco: The Unicode Consortium, 2026. ISBN
;;;; 978-1-936213-36-8) https://www.unicode.org/versions/Unicode18.0.0/ —
;;;; chapter 3: 3.9.6, definition D93b (spec:unicode-18-ch03#G66453) and
;;;; the practice's two steps (spec:unicode-18-ch03#G66754,
;;;; spec:unicode-18-ch03#G66755); 3.9.3, Table 3-7 (spec:unicode-18-ch03#G31703).
;;;;   https://www.unicode.org/versions/Unicode18.0.0/core-spec/chapter-3/#G66453
;;;;   https://www.unicode.org/versions/Unicode18.0.0/core-spec/chapter-3/#G31703
;;;;
;;;; IN OUR WORDS. Where the octets stop forming a character, take the
;;;; longest run from that point that could still open some well-formed
;;;; sequence (a lone byte when nothing longer could); emit a single U+FFFD
;;;; for the whole run; resume at the first byte past it. The Standard offers
;;;; this as a practice and leaves conformance free of it (until internal record of 2026-12-10
;;;; this comment called it "recommended", which 18.0.0 does not); the WHATWG
;;;; Encoding Standard's decoder, which 3.9.6 names as where implementations
;;;; are heading, is what makes it a requirement. What is well formed: after
;;;; a lead byte the first continuation byte is held to a narrower range in
;;;; four cases — E0 to A0-BF, ED to 80-9F (no surrogates), F0 to 90-BF, F4
;;;; to 80-8F (nothing past U+10FFFF) — and C0, C1 and F5-FF never occur in
;;;; UTF-8 at all.
;;;;
;;;; CAUTION. This description is ours, not the source's text: to
;;;; understand, check or improve this code, read the cited source itself.
;;;; (Its own words for each point are kept, and verified against the
;;;; tracked copy, in the development tree's docs/restricted-quotations/,
;;;; which is not published: decision of 2026-12-10, docs/contributing/citing-sources.md.)
;;;;
;;;; This reading is heddle 45c3757's %UTF8-DECODE (src/charset.lisp),
;;;; written again here, not called.
;;;;
;;;; :ERRORP T SIGNALS instead, OCTET-DECODING-ERROR or OCTET-ENCODING-ERROR,
;;;; for a caller a specification obliges to refuse: the XML reader (XML 1.0
;;;; §4.3.3, "it is a fatal error if an entity encoded in UTF-8 contains any
;;;; ill-formed code unit sequences"), the serializer's output (Serialization
;;;; 3.1, SERE0008). The census names the mode of every site.
;;;;
;;;; THE ENCODINGS. UTF-8, UTF-16LE, UTF-16BE (and UTF-16 unmarked, read
;;;; big-endian), ISO-8859-1 and US-ASCII are this file's own code. Any other
;;;; name is babel's (already a dependency), whose single- and double-byte
;;;; tables the serializer's encoding parameter can name; a name neither
;;;; knows is UNKNOWN-ENCODING (Serialization 3.1's SESU0007 for its caller).
;;;;
;;;; SBCL's codecs signal on every ill-formed sequence by default, and with
;;;; a replacement give one U+FFFD per octet of a sequence cut off at the
;;;; end; CCL's give one U+FFFD per sequence and signal past U+10FFFF;
;;;; babel's join subparts. None is the strict reading, so none is asked
;;;; (data/host-differences.sexp, engine-octets-meet).

(in-package #:cl-xml-vocabularies/text)

(deftype octet-vector ()
  "A simple vector of octets: what DECODE-OCTETS reads fast and what
   ENCODE-STRING returns."
  '(simple-array (unsigned-byte 8) (*)))

(define-condition octet-coding-error (error)
  ((encoding :initarg :encoding :initform nil :reader octet-coding-error-encoding)
   (position :initarg :position :initform nil :reader octet-coding-error-position))
  (:documentation "An octet that cannot be read, or a character that cannot be
   written, in ENCODING, at POSITION: an octet index when decoding, a character
   index when encoding."))

(define-condition octet-decoding-error (octet-coding-error)
  ((octets :initarg :octets :initform nil :reader octet-decoding-error-octets))
  (:report (lambda (c stream)
             (format stream "ill-formed ~a: octets ~{~2,'0X~^ ~} at octet ~d"
                     (octet-coding-error-encoding c)
                     (coerce (or (octet-decoding-error-octets c) #()) 'list)
                     (octet-coding-error-position c))))
  (:documentation "Octets that are not a character in the encoding, signalled
   by DECODE-OCTETS with :ERRORP T. OCTETS is the ill-formed sequence (its
   maximal subpart), POSITION the index of its first octet."))

(define-condition octet-encoding-error (octet-coding-error)
  ((code :initarg :code :initform nil :reader octet-encoding-error-code))
  (:report (lambda (c stream)
             (format stream "U+~4,'0X has no encoding in ~a (character ~d)"
                     (octet-encoding-error-code c)
                     (octet-coding-error-encoding c)
                     (octet-coding-error-position c))))
  (:documentation "A character the encoding cannot write, signalled by
   ENCODE-STRING with :ERRORP T: a surrogate in a Unicode encoding (a
   character only SBCL has), a code past the encoding's repertoire in any
   other."))

(define-condition unknown-encoding (error)
  ((name :initarg :name :reader unknown-encoding-name))
  (:report (lambda (c stream)
             (format stream "no encoding is named ~s" (unknown-encoding-name c))))
  (:documentation "An encoding name neither this file nor babel knows."))

(defun canonical-encoding (name)
  "The encoding NAME (a string or a symbol, any case) names: :UTF-8,
   :UTF-16LE, :UTF-16BE, :LATIN-1 or :ASCII, read by this file's own code, or
   a babel encoding's keyword. Unmarked UTF-16 is :UTF-16BE (RFC 2781 4.3: big
   endian without a byte order mark). SHIFT_JIS is babel's CP932, its superset
   (internal record of 2026-12-10 REPORT); EUC-JP is babel's EUCJP. A name neither knows is
   UNKNOWN-ENCODING. Nothing is interned."
  (let ((s (string-upcase (string name))))
    (flet ((is (&rest names) (member s names :test #'string=)))
      (cond ((is "UTF-8" "UTF8") :utf-8)
            ((is "UTF-16" "UTF16" "UTF-16BE" "UTF16BE") :utf-16be)
            ((is "UTF-16LE" "UTF16LE") :utf-16le)
            ((is "ISO-8859-1" "ISO8859-1" "ISO_8859-1" "LATIN-1" "LATIN1" "L1") :latin-1)
            ((is "US-ASCII" "ASCII" "ANSI_X3.4-1968" "ISO646-US") :ascii)
            ((is "SHIFT_JIS" "SHIFT-JIS" "SJIS") :cp932)
            ((is "EUC-JP" "EUCJP") :eucjp)
            (t (let* ((key (find-symbol s :keyword))
                      (encoding (and key (ignore-errors
                                          (babel-encodings:get-character-encoding key)))))
                 (unless encoding
                   (error 'unknown-encoding :name name))
                 ;; an alias of babel's for one of this file's own
                 (case (babel-encodings:enc-name encoding)
                   (:utf-8 :utf-8)
                   ((:utf-16 :utf-16be) :utf-16be)
                   (:utf-16le :utf-16le)
                   (:iso-8859-1 :latin-1)
                   (:ascii :ascii)
                   (t (babel-encodings:enc-name encoding)))))))))

(declaim (inline %utf8-at %utf16-at))

(defun %utf8-at (v i end)
  "(values CODE WIDTH): the scalar value the UTF-8 octets of V beginning at I
   (reading nothing at or past END) spell, and how many octets it takes; or
   CODE -1 and the width of the MAXIMAL SUBPART there, at least 1, when they
   begin an ill-formed sequence. I is below END."
  (declare (type octet-vector v) (type fixnum i end) (optimize speed))
  (let ((b (aref v i)))
    (flet ((next (k lo hi)
             ;; the octet K past I when it lies in [LO, HI], else NIL
             (let ((j (+ i k)))
               (and (< j end) (<= lo (aref v j) hi) (aref v j)))))
      (declare (inline next))
      (cond ((< b #x80) (values b 1))
            ;; a continuation octet, or C0 and C1, which begin only overlong forms
            ((< b #xC2) (values -1 1))
            ((< b #xE0)
             (let ((b1 (next 1 #x80 #xBF)))
               (if b1
                   (values (logior (ash (logand b #x1F) 6) (logand b1 #x3F)) 2)
                   (values -1 1))))
            ((< b #xF0)
             ;; E0 past the overlong forms, ED short of the surrogates
             (let ((b1 (next 1 (if (= b #xE0) #xA0 #x80) (if (= b #xED) #x9F #xBF))))
               (if (null b1)
                   (values -1 1)
                   (let ((b2 (next 2 #x80 #xBF)))
                     (if (null b2)
                         (values -1 2)
                         (values (logior (ash (logand b #x0F) 12) (ash (logand b1 #x3F) 6)
                                         (logand b2 #x3F))
                                 3))))))
            ((< b #xF5)
             ;; F0 past the overlong forms, F4 short of U+110000
             (let ((b1 (next 1 (if (= b #xF0) #x90 #x80) (if (= b #xF4) #x8F #xBF))))
               (if (null b1)
                   (values -1 1)
                   (let ((b2 (next 2 #x80 #xBF)))
                     (if (null b2)
                         (values -1 2)
                         (let ((b3 (next 3 #x80 #xBF)))
                           (if (null b3)
                               (values -1 3)
                               (values (logior (ash (logand b #x07) 18) (ash (logand b1 #x3F) 12)
                                               (ash (logand b2 #x3F) 6) (logand b3 #x3F))
                                       4))))))))
            ;; F5 to FF begin nothing
            (t (values -1 1))))))

(defun %utf16-at (v i end big-endian-p)
  "(values CODE WIDTH): the scalar value the UTF-16 code units of V beginning
   at I spell (a surrogate pair is one), and its width in octets; or CODE -1
   and the width of what is ill-formed there: a lone surrogate's two octets,
   or one octet left over at END. I is below END."
  (declare (type octet-vector v) (type fixnum i end) (optimize speed))
  (flet ((unit (j)
           (if big-endian-p
               (logior (ash (aref v j) 8) (aref v (1+ j)))
               (logior (ash (aref v (1+ j)) 8) (aref v j)))))
    (declare (inline unit))
    (if (>= (+ i 1) end)
        (values -1 1)
        (let ((u (unit i)))
          (cond ((<= #xD800 u #xDBFF)
                 (let ((low (and (< (+ i 3) end) (unit (+ i 2)))))
                   (if (and low (<= #xDC00 low #xDFFF))
                       (values (+ #x10000 (ash (- u #xD800) 10) (- low #xDC00)) 4)
                       (values -1 2))))
                ((<= #xDC00 u #xDFFF) (values -1 2))
                (t (values u 2)))))))

(defun %octet-slice (octets start end)
  "(values V S E): OCTETS[START, END) as a simple octet vector V and its
   bounds S, E there — OCTETS itself when it is one (no copy), else a copy of
   the slice (an adjustable or fill-pointered buffer, a general vector)."
  (if (typep octets 'octet-vector)
      (values octets start end)
      (values (coerce (subseq octets start end) 'octet-vector) 0 (- end start))))

(defun decode-octets (octets &key (encoding :utf-8) (start 0) end errorp
                                  (replacement (code-char #xFFFD)))
  "A fresh simple string of the characters OCTETS[START, END) spell in
   ENCODING (a name CANONICAL-ENCODING knows; UTF-8 by default). OCTETS is
   any vector of octets; a simple one is read where it lies.

   What is not a character in ENCODING reads as REPLACEMENT (U+FFFD), one for
   each maximal subpart of an ill-formed UTF-8 sequence (The Unicode Standard,
   Version 18.0.0, 3.9.6, spec:unicode-18-ch03#G66754: our description and
   its caution are in the file's header), one for each lone
   surrogate or left-over octet in UTF-16, one for each octet past 7F in
   US-ASCII; ISO-8859-1 reads every octet. With ERRORP true the first such
   sequence signals OCTET-DECODING-ERROR instead, for a caller a
   specification obliges to refuse it (XML 1.0 §4.3.3). Any other encoding
   is babel's, its ERRORP the same."
  (let ((end (or end (length octets)))
        (encoding (canonical-encoding encoding)))
    (unless (<= 0 start end (length octets))
      (error "decode-octets: [~d, ~d) is not within ~d octets" start end (length octets)))
    (multiple-value-bind (v s e) (%octet-slice octets start end)
      (declare (type octet-vector v) (type fixnum s e))
      (flet ((ill (i width)
               (error 'octet-decoding-error :encoding encoding :position (+ start (- i s))
                                            :octets (subseq v i (min e (+ i width))))))
        (macrolet ((two-pass (step)
                     ;; STEP, a form of I, gives (values CODE WIDTH), CODE -1
                     ;; where the octets are ill-formed: counted, then filled
                     `(let ((n 0) (i s))
                        (declare (type fixnum n i))
                        (loop while (< i e)
                              do (multiple-value-bind (code width) ,step
                                   (declare (type fixnum code width))
                                   (when (and errorp (< code 0)) (ill i width))
                                   (incf i width)
                                   (incf n)))
                        (let ((string (make-string n)))
                          (setf i s)
                          (dotimes (k n string)
                            (multiple-value-bind (code width) ,step
                              (declare (type fixnum code width))
                              (setf (schar string k) (if (< code 0) replacement (code-char code)))
                              (incf i width)))))))
          (case encoding
            (:utf-8 (two-pass (let ((b (aref v i)))
                                (if (< b #x80) (values b 1) (%utf8-at v i e)))))
            (:utf-16be (two-pass (%utf16-at v i e t)))
            (:utf-16le (two-pass (%utf16-at v i e nil)))
            (:latin-1 (two-pass (values (aref v i) 1)))
            (:ascii (two-pass (let ((b (aref v i))) (values (if (< b #x80) b -1) 1))))
            (t (handler-case (babel:octets-to-string v :start s :end e :encoding encoding
                                                       :errorp errorp)
                 (babel-encodings:character-coding-error (c)
                   (let ((p (babel-encodings:character-coding-error-position c)))
                     (error 'octet-decoding-error :encoding encoding
                                                  :position (and p (+ start (- p s))))))))))))))

(defun %babel-encode (string start end encoding errorp replacement)
  "STRING[START, END) in babel's ENCODING: whole when every character has an
   encoding there; otherwise a character at a time, one that has none
   signalling OCTET-ENCODING-ERROR (ERRORP) or written as REPLACEMENT (`?')."
  (handler-case (babel:string-to-octets string :start start :end end :encoding encoding :errorp t)
    (babel-encodings:character-coding-error ()
      (let ((rep (string (or replacement #\?))))
        (coerce (loop for k from start below end
                      append (coerce (handler-case
                                         (babel:string-to-octets string :start k :end (1+ k)
                                                                        :encoding encoding :errorp t)
                                       (babel-encodings:character-coding-error ()
                                         (if errorp
                                             (error 'octet-encoding-error :encoding encoding :position k
                                                                          :code (char-code (char string k)))
                                             (babel:string-to-octets rep :encoding encoding :errorp nil))))
                                     'list))
                'octet-vector)))))

(defun %replacement-code (replacement limit)
  "The code ENCODE-STRING writes for a character it cannot write under LIMIT
   (#x10FFFF, #xFF or #x7F): REPLACEMENT's, by default U+FFFD in the Unicode
   encodings and `?' in the others; `?' when REPLACEMENT is itself past LIMIT
   or a surrogate."
  (let ((r (char-code (or replacement
                          (if (= limit #x10FFFF) (code-char #xFFFD) #\?)))))
    (if (or (> r limit) (<= #xD800 r #xDFFF)) 63 r)))

(declaim (inline %encodable-code))

(defun %encodable-code (string k limit encoding errorp rcode)
  "The code ENCODE-STRING writes for STRING's character K: its own, or for
   one past LIMIT or a surrogate, RCODE — OCTET-ENCODING-ERROR with ERRORP
   true."
  (declare (simple-string string) (type fixnum k limit rcode))
  (let ((c (char-code (schar string k))))
    (if (or (> c limit) (<= #xD800 c #xDFFF))
        (if errorp
            (error 'octet-encoding-error :encoding encoding :position k :code c)
            rcode)
        c)))

(defun %encode-utf8 (string start end limit encoding errorp rcode)
  "ENCODE-STRING's UTF-8: STRING[START, END) counted, then written."
  (declare (simple-string string) (type fixnum rcode limit start end))
  (flet ((code (k) (%encodable-code string k limit encoding errorp rcode)))
    (declare (inline code))
    (let ((n 0))
      (declare (type fixnum n))
      (loop for k of-type fixnum from start below end
            do (let ((c (code k)))
                 (incf n (cond ((< c #x80) 1) ((< c #x800) 2) ((< c #x10000) 3) (t 4)))))
      (let ((out (make-array n :element-type '(unsigned-byte 8))) (j 0))
        (declare (type fixnum j))
        (loop for k of-type fixnum from start below end
              do (let ((c (code k)))
                   (declare (type (integer 0 #x10FFFF) c))
                   (cond ((< c #x80)
                          (setf (aref out j) c)
                          (incf j))
                         ((< c #x800)
                          (setf (aref out j) (logior #xC0 (ash c -6))
                                (aref out (+ j 1)) (logior #x80 (logand c #x3F)))
                          (incf j 2))
                         ((< c #x10000)
                          (setf (aref out j) (logior #xE0 (ash c -12))
                                (aref out (+ j 1)) (logior #x80 (logand (ash c -6) #x3F))
                                (aref out (+ j 2)) (logior #x80 (logand c #x3F)))
                          (incf j 3))
                         (t
                          (setf (aref out j) (logior #xF0 (ash c -18))
                                (aref out (+ j 1)) (logior #x80 (logand (ash c -12) #x3F))
                                (aref out (+ j 2)) (logior #x80 (logand (ash c -6) #x3F))
                                (aref out (+ j 3)) (logior #x80 (logand c #x3F)))
                          (incf j 4)))))
        out))))

(defun %encode-utf16 (string start end limit encoding errorp rcode)
  "ENCODE-STRING's UTF-16 (ENCODING :UTF-16BE or :UTF-16LE, no byte order
   mark): STRING[START, END) counted, then written, a character past FFFF as
   a surrogate pair."
  (declare (simple-string string) (type fixnum rcode limit start end))
  (flet ((code (k) (%encodable-code string k limit encoding errorp rcode)))
    (declare (inline code))
    (let ((n 0) (big (eq encoding :utf-16be)))
      (declare (type fixnum n))
      (loop for k of-type fixnum from start below end
            do (incf n (if (< (code k) #x10000) 2 4)))
      (let ((out (make-array n :element-type '(unsigned-byte 8))) (j 0))
        (declare (type fixnum j))
        (flet ((put (u)
                 (setf (aref out (if big j (1+ j))) (ash u -8)
                       (aref out (if big (1+ j) j)) (logand u #xFF))
                 (incf j 2)))
          (loop for k of-type fixnum from start below end
                do (let ((c (code k)))
                     (if (< c #x10000)
                         (put c)
                         (let ((c (- c #x10000)))
                           (put (logior #xD800 (ash c -10)))
                           (put (logior #xDC00 (logand c #x3FF))))))))
        out))))

(defun %encode-octet-per-character (string start end limit encoding errorp rcode)
  "ENCODE-STRING's ISO-8859-1 and US-ASCII: one octet per character of
   STRING[START, END)."
  (declare (simple-string string) (type fixnum rcode limit start end))
  (let ((out (make-array (- end start) :element-type '(unsigned-byte 8))))
    (loop for k of-type fixnum from start below end
          do (setf (aref out (- k start)) (%encodable-code string k limit encoding errorp rcode)))
    out))

(defun encode-string (string &key (encoding :utf-8) (start 0) end errorp replacement)
  "A fresh simple octet vector of STRING[START, END) written in ENCODING (a
   name CANONICAL-ENCODING knows; UTF-8 by default).

   A character ENCODING cannot write — a surrogate in UTF-8 or UTF-16 (only
   SBCL has such characters), a code past FF in ISO-8859-1 or past 7F in
   US-ASCII, one babel's table lacks — is written as REPLACEMENT: U+FFFD in
   the Unicode encodings, `?' in the others. With ERRORP true it signals
   OCTET-ENCODING-ERROR instead, for a caller a specification obliges to
   refuse it (Serialization 3.1 SERE0008)."
  (let* ((end (or end (length string)))
         (encoding (canonical-encoding encoding))
         (string (if (simple-string-p string) string (coerce string 'simple-string)))
         (limit (case encoding
                  ((:utf-8 :utf-16be :utf-16le) #x10FFFF)
                  (:latin-1 #xFF)
                  (:ascii #x7F))))
    (declare (simple-string string))
    (unless (<= 0 start end (length string))
      (error "encode-string: [~d, ~d) is not within ~d characters" start end (length string)))
    (if (null limit)
        (%babel-encode string start end encoding errorp replacement)
        (let ((rcode (%replacement-code replacement limit)))
          (case encoding
            (:utf-8 (%encode-utf8 string start end limit encoding errorp rcode))
            ((:utf-16be :utf-16le) (%encode-utf16 string start end limit encoding errorp rcode))
            (t (%encode-octet-per-character string start end limit encoding errorp rcode)))))))
