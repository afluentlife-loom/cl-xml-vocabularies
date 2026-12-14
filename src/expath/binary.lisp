;;;; binary.lisp — EXPath Binary 4.0 (draft) and 1.0 (EXPath Module, 3
;;;; December 2013, http://expath.org/spec/binary/1.0) as an OPTIONAL system,
;;;; cl-xml-vocabularies/expath-binary (docs/backlog/expath-extensions.xhtml,
;;;; intel-ex E2, 2026-10-23).
;;;;
;;;; LOADING IS THE SWITCH. The last form registers the module's namespace,
;;;; http://expath.org/ns/binary, through EVAL:REGISTER-FUNCTION-LIBRARY —
;;;; the door the engine's own function tables are reached by — so a loaded
;;;; module's functions are in the static context exactly as a built-in's
;;;; are, with their declared signatures enforced (arity XPST0017, argument
;;;; types XPTY0004 under the function conversion rules). Not loaded, a call
;;;; is XPST0017 and the message names this system (E1).
;;;;
;;;; WHAT IS BUILT. TWO VERSIONS behind one seam (*BINARY-VERSION*, set by
;;;; REGISTER only; intel-e40 X1, 2026-10-24):
;;;;   - "4.0", THE DEFAULT: EXPath Binary 4.0, the QT4 CG editor's draft of
;;;;     22 October 2026 (https://qt4cg.org/specifications/expath-binary-40/),
;;;;     the draft the QT4 corpus tests — its 33 functions (1.0's 26 and
;;;;     bin:to-base64url, from-base64url, infer-encoding, rotate,
;;;;     is-bit-set, set-bits, count-bits-set), its changed rules
;;;;     (separators, the octal adjustment, xs:unsignedByte octets and the
;;;;     enum octet order as XPTY0004, empty optional arguments, byte order
;;;;     marks) and its Appendix B's eight codes (+BINARY-40-ERROR-CODES+);
;;;;   - "1.0", selectable with (REGISTER :VERSION "1.0"): the 26 functions
;;;;     of the 2013 module's sections 5-9 at every arity it declares,
;;;;     raising only its Appendix B's eight codes (+BINARY-ERROR-CODES+).
;;;; BIN-ERROR refuses a code the registered version does not define.
;;;;
;;;; THE CARRIERS ARE THE ENGINE'S. xs:base64Binary is XT:BASE64-BINARY over
;;;; an (unsigned-byte 8) vector, exactly what xs:base64Binary(…) builds, so
;;;; no copy or conversion stands between this module and the rest of the
;;;; engine (the module's 2.3: "such casting in-process should not involve
;;;; data copying"). xs:double is a DOUBLE-FLOAT or :+INF / :-INF / :NAN,
;;;; xs:float a SINGLE-FLOAT or a :float typed-value round those keywords —
;;;; the engine's own representation (see APPLY-XS-CONSTRUCTOR).
;;;;
;;;; LIBRARIES. Text encodings through babel (MIT), already in the engine's
;;;; graph, by the name table fn:unparsed-text uses
;;;; (FN:BABEL-ENCODING-FOR-NAME). IEEE bit patterns through SBCL's
;;;; SB-KERNEL float accessors, as the engine's other float code does. No
;;;; new dependency.
;;;;
;;;; Citations name the module and its section number in words ("EXPath
;;;; Binary 1.0, 8.3"): the module is not a registered specification of
;;;; spec-cohesion, so a section-sign citation would be attributed to none.
;;;; Since internal record of 2026-12-10 (decision of 2026-12-10) both versions are tracked,
;;;; specs/expath-binary-10.xml and expath-binary-40.xml, so a fragment
;;;; citation (spec: then KEY#ID and a curly-quoted title) is checked
;;;; against the text; the error-code lists below are anchored so, and every code a
;;;; raise site here names is checked against its version's Appendix B by
;;;; internal record of 2026-12-10.

;;; The namespace's symbol home: a package named by the URI, registered
;;; with the namespace table (the repository's URI-as-package convention,
;;; EQNAME:SCAFFOLD-NAMESPACE-PACKAGE). REGISTER installs each
;;; implementation BIN-<local> as the function of <local> in it.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl-xml-vocabularies/eqname:scaffold-namespace-package "http://expath.org/ns/binary"))

(defpackage #:cl-xml-vocabularies/expath-binary
  (:use #:cl)
  ;; the coded raise (src/vocab/error-kind.lisp, internal record of 2026-12-01)
  (:import-from #:cl-xml-vocabularies/error-kind #:coded-error)
  (:local-nicknames (#:xt #:cl-xml-vocabularies/types)
                    (#:xn #:cl-xml-vocabularies/xnum)
                    (#:fno #:cl-xml-vocabularies/fn)
                    (#:eval #:cl-xml-vocabularies/eval)
                    (#:xm #:cl-xml-vocabularies/xdm-map)
                    (#:host #:cl-xml-vocabularies/host))
  (:export #:+binary-namespace+ #:+binary-error-codes+ #:+binary-signatures+
           #:+binary-40-error-codes+ #:+binary-40-signatures+ #:+binary-versions+
           #:registered-version
           #:register #:bin-error #:octets-of #:make-binary))

(in-package #:cl-xml-vocabularies/expath-binary)

(defparameter +binary-namespace+ "http://expath.org/ns/binary"
  "EXPath Binary 1.0, 2.1: the namespace of the module's functions AND of
   its error codes.")

(defparameter +binary-error-codes+
  '("differing-length-arguments" "index-out-of-range" "negative-size"
    "octet-out-of-range" "non-numeric-character" "unknown-encoding"
    "conversion-error" "unknown-significance-order")
  "EXPath Binary 1.0, Appendix B, Summary of error conditions: the eight
   codes, verbatim. BIN-ERROR raises nothing else.
   spec:expath-binary-10#errors “Summary of error conditions”")

(defparameter +binary-40-error-codes+
  '("conversion-error" "differing-length-arguments" "index-out-of-range"
    "integer-too-large" "invalid-encoding" "negative-size"
    "non-numeric-character" "unknown-encoding")
  "EXPath Binary 4.0 (editor's draft of 22 October 2026), Appendix B, Error
   summary: the eight codes, verbatim. 1.0's octet-out-of-range and
   unknown-significance-order are gone — an octet is an xs:unsignedByte and
   an order an enum, so a bad one is XPTY0004 (the draft's Appendix F, 2) —
   and integer-too-large and invalid-encoding are new. This processor's
   integers are unbounded, so integer-too-large is never raised.
   spec:expath-binary-40#error-summary “Error summary”")

(defparameter +binary-versions+ '("4.0" "1.0")
  "The versions of the module REGISTER can put in the static context, the
   DEFAULT FIRST: \"4.0\", the editor's draft of 22 October 2026
   (https://qt4cg.org/specifications/expath-binary-40/, the draft the QT4
   corpus tests — David, 2026-10-23: the 4.0 drafts as the same optional
   systems), and \"1.0\", the module of 3 December 2013, still selectable
   with (REGISTER :VERSION \"1.0\") for a query written against it.")

(defvar *binary-version* (first +binary-versions+)
  "THE VERSION SEAM: the version of the module now registered, one of
   +BINARY-VERSIONS+. SET BY REGISTER ONLY, in the same act that enters
   that version's signatures, so what a call is admitted by and what it
   does cannot name two versions; to change it call (REGISTER :VERSION V),
   never bind it. Read by every rule the 4.0 draft changed (BINARY-40-P).")

(defun registered-version ()
  "The version of EXPath Binary REGISTER last put in the static context."
  *binary-version*)

(defun binary-40-p ()
  "True when the 4.0 draft's rules apply (the default)."
  (string= *binary-version* "4.0"))

;;; ------------------------------------------------------------------
;;; Errors, carriers, arguments

(defun bin-error (code fmt &rest args)
  "Raise the module error CODE (a local name of the registered version's
   Appendix B, +BINARY-ERROR-CODES+ or +BINARY-40-ERROR-CODES+) as EXPath
   Binary 1.0, 2.2 requires (4.0, 1.1, in the same words): \"a dynamic
   error is thrown, with the corresponding error code (as if the standard
   XPath function error() had been called)\" — fn:error's condition, the
   QName in the module's namespace, so `catch bin:index-out-of-range' and
   the corpus's Q{http://expath.org/ns/binary}index-out-of-range both name
   it. A code the registered version does not define is refused here, so
   4.0 can never raise 1.0's octet-out-of-range."
  (unless (member code (if (binary-40-p) +binary-40-error-codes+ +binary-error-codes+)
                  :test #'string=)
    (error "bin-error: ~s is not an EXPath Binary ~a error code" code *binary-version*))
  (error 'fno:xpath-user-error
         :code (fno:make-xpath-qname +binary-namespace+ code "bin")
         :description (format nil "bin:~a: ~?" code fmt args)))

(defun bin-type-error (fmt &rest args)
  "XPTY0004, the type error EXPath Binary 4.0 puts where 1.0 had a module
   code (its Appendix F, 2: \"invalid values for these arguments will now
   result in a type error [err:XPTY0004]\"). Raised by the module rather
   than by the signature: the draft's xs:unsignedByte needs
   spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”'s relabeling, which XPath 3.1 §3.1.5.2 does not have (measured
   2026-10-24; the 3.1 refusal is the spec's, afl-lead E2), so the rows declare xs:integer and the module makes the
   refusal the draft's type would. The enum octet order's refusal is the
   call door's since 2026-10-08 (afl-lead E1)."
  (coded-error "err:XPTY0004 — ~?" fmt args))

(defun make-binary (octets)
  "An xs:base64Binary over OCTETS (a sequence of integers 0-255)."
  (xt:make-base64-binary (coerce octets '(simple-array (unsigned-byte 8) (*)))))

(defun octets-of (value)
  "The octet vector of a binary argument VALUE: an xs:base64Binary (or
   xs:hexBinary — the same octets, the module's 2.3), or the lexical form
   an untypedAtomic argument arrives as once the signature admitted it."
  (let ((v (xt:unwrap value)))
    (cond ((or (xt:base64-binary-p v) (xt:hex-binary-p v)) (xt:binary-octets v))
          ((stringp v)
           (let ((b (xt:parse-base64-binary v)))
             (if b (xt:binary-octets b) (error "err:FORG0001 — ~s is not an xs:base64Binary" v))))
          (t (coded-error "err:XPTY0004 — ~s is not an xs:base64Binary" v)))))

(defun integer-of (value)
  "An xs:integer argument VALUE as a CL integer (the :integer convention
   has already done the conversion; the box is all that is left)."
  (let ((v (xt:unwrap value)))
    (if (integerp v) v (coded-error "err:XPTY0004 — ~s is not an xs:integer" v))))

(defun string-of (value)
  (let ((v (xt:unwrap value)))
    (if (stringp v) v (princ-to-string v))))

(defun octet-order (order)
  "EXPath Binary 1.0, 8.1 / 4.0, 7.1.1: :LITTLE for least-significant-first,
   little-endian or LE; :BIG for most-significant-first, big-endian or BE
   (the default: ORDER omitted, or — 4.0's (:default-on-empty:) — the empty
   sequence); compared exactly. Any other value is 1.0's
   bin:unknown-significance-order. Under 4.0 none reaches here: the
   parameter is enum('least-significant-first', 'little-endian', 'LE',
   'most-significant-first', 'big-endian', 'BE'), and the call door makes
   any other value its XPTY0004 (checked since 2026-10-08, afl-lead E1)."
  (cond ((null order) :big)
        ((member (string-of order) '("least-significant-first" "little-endian" "LE") :test #'string=)
         :little)
        ((member (string-of order) '("most-significant-first" "big-endian" "BE") :test #'string=)
         :big)
        (t (bin-error "unknown-significance-order" "~s is not an octet order" (string-of order)))))

(defun octet-of (value)
  "An octet argument (bin:from-octets, bin:pad-left / -right's $octet) as
   an integer 0-255. Out of range it is 1.0's bin:octet-out-of-range
   (5.5, 6.5) and 4.0's XPTY0004 — 4.0, 4.5: \"supplying an out-of-range
   integer value is now a type error with the standard error code
   XPTY0004, rather than the custom error code bin:octet-out-of-range
   previously used\"."
  (let ((o (integer-of value)))
    (cond ((<= 0 o 255) o)
          ((binary-40-p) (bin-type-error "~d is not an xs:unsignedByte" o))
          (t (bin-error "octet-out-of-range" "~d is not an octet" o)))))

(defun check-range (octets offset &optional size)
  "The module's offset/size door, in the order its error conditions are
   listed: bin:index-out-of-range for a negative OFFSET, bin:negative-size
   for a negative SIZE, bin:index-out-of-range for OFFSET (+ SIZE) beyond
   the data. Returns the end index."
  (let ((len (length octets)))
    (when (minusp offset)
      (bin-error "index-out-of-range" "offset ~d is negative" offset))
    (when (and size (minusp size))
      (bin-error "negative-size" "size ~d is negative" size))
    (let ((end (+ offset (or size 0))))
      (when (or (> offset len) (> end len))
        (bin-error "index-out-of-range" "offset ~d~@[ + size ~d~] exceeds the ~d octets of the data"
                   offset size len))
      (if size end len))))

(defun integer-octets (n size order)
  "The low SIZE octets of N's two's complement, in ORDER."
  (let ((v (loop for i from (1- size) downto 0 collect (ldb (byte 8 (* 8 i)) n))))
    (if (eq order :little) (nreverse v) v)))

(defun octets-integer (octets start end order)
  "The unsigned integer OCTETS[START, END) denote in ORDER."
  (let ((n 0))
    (if (eq order :little)
        (loop for i from (1- end) downto start do (setf n (logior (ash n 8) (aref octets i))))
        (loop for i from start below end do (setf n (logior (ash n 8) (aref octets i)))))
    n))

;;; ------------------------------------------------------------------
;;; 5 Defining 'constants' and conversions

(defun digit-string (in)
  "The digits of a bin:hex / bin:bin / bin:octal argument. 4.0 (4.1-4.3,
   PR 1753): \"Any whitespace and underscore characters are stripped from
   $value\" — the formal equivalent's replace(., '[_\\s]', ''), \\s being
   space, tab, carriage return and line feed. 1.0 strips nothing."
  (let ((s (string-of in)))
    (if (binary-40-p)
        (remove-if (lambda (c) (member c '(#\_ #\Space #\Tab #\Return #\Newline))) s)
        s)))

(defun octal-40-bits (n bits)
  "The length of an octal bit string of BITS bits denoting N once 4.0's
   rule 3 has run (4.3: \"A maximum of two leading zero digits are
   stripped\", before bin:bin pads to whole octets): '0' is one bit, so
   bin:hex('00'); '377' eight, bin:hex('FF'); '0377' ten, bin:hex('00FF').
   Under 1.0 the nine bits of '000' made two octets."
  (- bits (min 2 (- bits (integer-length n)))))

(defun digits-binary (in radix bits-per-digit what)
  "EXPath Binary 1.0, 5.1-5.3 / 4.0, 4.1-4.3: IN's digits in RADIX as
   octets — the digits' bit string, BITS-PER-DIGIT each, padded on the left
   to a multiple of eight (1.0: \"effectively zero-padded from the left to
   generate an integral number of octets\"). Under 4.0 whitespace and
   underscores are stripped first (PR 1753, DIGIT-STRING) and an octal bit
   string loses up to two leading zeros before the padding (OCTAL-40-BITS).
   The empty string is the empty binary; a character outside the radix is
   bin:non-numeric-character."
  (let* ((s (digit-string in))
         (n 0))
    (loop for c across s
          ;; ASCII only: DIGIT-CHAR-P alone admits other scripts' digits
          for d = (and (< (char-code c) 128) (digit-char-p c radix))
          do (if d
                 (setf n (+ (* n radix) d))
                 (bin-error "non-numeric-character" "~s is not a ~a string" s what)))
    (let ((bits (* bits-per-digit (length s))))
      (when (and (= radix 8) (binary-40-p))
        (setf bits (octal-40-bits n bits)))
      (make-binary (integer-octets n (ceiling bits 8) :big)))))

(defun bin-hex (in)
  "bin:hex($in as xs:string?) as xs:base64Binary? — EXPath Binary 1.0, 5.1."
  (and in (digits-binary in 16 4 "hexadecimal")))

(defun bin-bin (in)
  "bin:bin($in as xs:string?) as xs:base64Binary? — EXPath Binary 1.0, 5.2."
  (and in (digits-binary in 2 1 "binary")))

(defun bin-octal (in)
  "bin:octal($in as xs:string?) as xs:base64Binary? — EXPath Binary 1.0, 5.3."
  (and in (digits-binary in 8 3 "octal")))

(defun bin-to-octets (in)
  "bin:to-octets($in as xs:base64Binary) as xs:integer* — EXPath Binary 1.0,
   5.4. 4.0, 4.4: \"The result type is changed from xs:integer to
   xs:unsignedByte\", so under 4.0 each octet is an xs:unsignedByte."
  ;; an item an octet, asked for first (internal record of 2026-11-22; the port's bin:to-octets)
  (cl-xml-vocabularies/dom:meter-ask (* 16 (length (octets-of in))) "bin:to-octets")
  (let ((octets (coerce (octets-of in) 'list)))
    (if (binary-40-p)
        (mapcar (lambda (o) (xt:make-typed-value :type :unsignedbyte :value o)) octets)
        octets)))

(defun bin-from-octets (in)
  "bin:from-octets($in as xs:integer*) as xs:base64Binary — EXPath Binary
   1.0, 5.5 (4.0, 4.5: $values as xs:unsignedByte*); an octet outside
   0-255 is refused by OCTET-OF."
  (make-binary (mapcar #'octet-of (if (listp in) in (list in)))))

(defun bin-to-base64url (in)
  "bin:to-base64url($value as (xs:hexBinary | xs:base64Binary)?) as
   xs:string? — EXPath Binary 4.0, 4.6 (new in 4.0, issue 2909): the
   canonical xs:base64Binary lexical form with + as -, / as _ and the
   trailing = padding removed (RFC 4648 section 5, unpadded)."
  (when in
    (string-right-trim "="
                       (substitute #\_ #\/ (substitute #\- #\+ (xt:base64-binary-to-string
                                                                (xt:make-base64-binary (octets-of in))))))))

(defun bin-from-base64url (in)
  "bin:from-base64url($value as xs:string?) as xs:base64Binary? — EXPath
   Binary 4.0, 4.7 (new in 4.0, issue 2909): whitespace stripped, trailing
   = removed, - as + and _ as /, padded to a multiple of four and cast.
   bin:conversion-error \"if, after whitespace and padding have been
   stripped, $value contains characters other than [A-Za-z0-9_-], or if
   the resulting string is not a valid lexical representation of
   xs:base64Binary\" — so the standard alphabet's + and / are refused."
  (when in
    (let* ((s (string-right-trim "=" (remove-if (lambda (c) (member c '(#\Space #\Tab #\Return #\Newline)))
                                                (string-of in))))
           (b (and (every (lambda (c) (or (and (< (char-code c) 128) (alphanumericp c)) (member c '(#\- #\_)))) s)
                   (xt:parse-base64-binary
                    (concatenate 'string (substitute #\/ #\_ (substitute #\+ #\- s))
                                 (subseq "===" 0 (mod (- 4 (mod (length s) 4)) 4)))))))
      (or b (bin-error "conversion-error" "~s is not a Base64url string" (string-of in))))))

;;; ------------------------------------------------------------------
;;; 6 Basic operations

(defun bin-length (in)
  "bin:length($in as xs:base64Binary) as xs:integer — EXPath Binary 1.0, 6.1."
  (length (octets-of in)))

(defun bin-part (in offset &optional size)
  "bin:part($in as xs:base64Binary?, $offset as xs:integer[, $size as
   xs:integer]) as xs:base64Binary? — EXPath Binary 1.0, 6.2. 4.0, 5.2's
   $size is xs:integer? := (): \"If $size is absent or empty, all remaining
   data from $offset is returned\" (1.0's signature admits no empty $size,
   so the one rule serves both)."
  (when in
    (let* ((octets (octets-of in))
           (offset (integer-of offset))
           (end (check-range octets offset (and size (integer-of size)))))
      (make-binary (subseq octets offset end)))))

(defun bin-join (in)
  "bin:join($in as xs:base64Binary*) as xs:base64Binary — EXPath Binary 1.0, 6.3."
  (make-binary (apply #'concatenate 'vector
                      (mapcar #'octets-of (if (listp in) in (list in))))))

(defun bin-insert-before (in offset extra)
  "bin:insert-before($in as xs:base64Binary?, $offset as xs:integer,
   $extra as xs:base64Binary?) as xs:base64Binary? — EXPath Binary 1.0,
   6.4: bin:index-out-of-range for a negative offset or one beyond the
   data; $in returned as it is when $extra is empty."
  (when in
    (let ((octets (octets-of in))
          (offset (integer-of offset)))
      (check-range octets offset)
      (if (null extra)
          in
          (make-binary (concatenate 'vector (subseq octets 0 offset) (octets-of extra)
                                    (subseq octets offset)))))))

(defun pad (in size octet side)
  "EXPath Binary 1.0, 6.5 / 6.6 (4.0, 5.5 / 5.6): SIZE octets of OCTET
   (default 0 — under 4.0 also for an empty $octet, (:default-on-empty:))
   on SIDE of IN; bin:negative-size, and OCTET-OF's refusal."
  (when in
    (let ((size (integer-of size)))
      (when (minusp size) (bin-error "negative-size" "size ~d is negative" size))
      ;; the padding and the padded copy asked for first (internal record of 2026-11-22; the
      ;; port's bin:pad-left and bin:pad-right): a vector slot an octet, twice
      (cl-xml-vocabularies/dom:meter-ask (* 16 (+ size (length (octets-of in))))
                                         (if (eq side :left) "bin:pad-left" "bin:pad-right"))
      (let ((padding (make-array size :initial-element (if octet (octet-of octet) 0))))
        (make-binary (if (eq side :left)
                         (concatenate 'vector padding (octets-of in))
                         (concatenate 'vector (octets-of in) padding)))))))

(defun bin-pad-left (in size &optional octet)
  "bin:pad-left($in as xs:base64Binary?, $size as xs:integer[, $octet as
   xs:integer]) as xs:base64Binary? — EXPath Binary 1.0, 6.5."
  (pad in size octet :left))

(defun bin-pad-right (in size &optional octet)
  "bin:pad-right($in as xs:base64Binary?, $size as xs:integer[, $octet as
   xs:integer]) as xs:base64Binary? — EXPath Binary 1.0, 6.6."
  (pad in size octet :right))

(defun bin-find (in offset search)
  "bin:find($in as xs:base64Binary?, $offset as xs:integer, $search as
   xs:base64Binary) as xs:integer? — EXPath Binary 1.0, 6.7: the first
   location at or after $offset, zero-based; $offset itself for an empty
   $search; the empty sequence when not found."
  (when in
    (let ((octets (octets-of in))
          (offset (integer-of offset))
          (pattern (octets-of search)))
      (check-range octets offset)
      (if (zerop (length pattern))
          offset
          (search pattern octets :start2 offset)))))

;;; ------------------------------------------------------------------
;;; 7 Text decoding and encoding

(defun encoding-of (name)
  "The babel encoding EXPath Binary 1.0, 7.1 / 7.2's $encoding names — \"the
   same rules as for the encoding attribute in an XML declaration\", UTF-8
   when omitted — or bin:unknown-encoding. The name table is
   fn:unparsed-text's (FN:BABEL-ENCODING-FOR-NAME)."
  (if (null name)
      :utf-8
      (or (fno:babel-encoding-for-name (string-of name))
          (bin-error "unknown-encoding" "~s is not an encoding this processor supports"
                     (string-of name)))))

(defun decode-octets (octets start end enc name)
  "OCTETS[START, END) decoded in the babel encoding ENC (NAME, the
   $encoding as given, for the message); any failure is
   bin:conversion-error."
  (handler-case
      (babel:octets-to-string octets :start start :end end :encoding enc :errorp t)
    ;; ANY failure of the decoder is malformed input: babel signals
    ;; CHARACTER-DECODING-ERROR for an invalid sequence but fails its
    ;; own assertion, or indexes past END, for one cut short — an odd
    ;; UTF-16 length, a UTF-8 sequence truncated at $size (QT4
    ;; bin-decode-string-032..050, measured 2026-10-23). The handler
    ;; holds the decoder call alone, so no module error is caught here.
    (error ()
      (bin-error "conversion-error" "the octets are not well-formed ~a" (or name "utf-8")))))

(defun decode-string-10 (in encoding offset size)
  "EXPath Binary 1.0, 7.1: bin:unknown-encoding, bin:index-out-of-range,
   bin:negative-size, and bin:conversion-error for malformed input. No byte
   order mark is interpreted: it decodes as U+FEFF."
  (let* ((enc (encoding-of encoding))
         (octets (octets-of in))
         (start (if offset (integer-of offset) 0))
         (end (check-range octets start (and size (integer-of size)))))
    (decode-octets octets start end enc encoding)))

(defun infer-encoding-of (octets encoding)
  "(VALUES NAME START): EXPath Binary 4.0, 6.1's effective encoding and
   start position for OCTETS and the $encoding ENCODING (NIL when absent or
   empty). The six rules are FN:INFER-OCTETS-ENCODING's, the one owner
   EXPath File 4.0's file:read-text shares (it invokes bin:infer-encoding by
   its own words, without loading this module; moved there 2026-10-24,
   intel-e40 X2); the refusal is this module's: a $encoding this processor
   does not support is bin:unknown-encoding."
  (when encoding (encoding-of encoding))
  (fno:infer-octets-encoding octets (and encoding (string-of encoding))))

(defun bin-infer-encoding (in &optional encoding)
  "bin:infer-encoding($value as (xs:hexBinary | xs:base64Binary), $encoding
   as xs:string? := ()) as record(encoding as xs:string, offset as
   xs:integer) — EXPath Binary 4.0, 6.1 (new in 4.0): INFER-ENCODING-OF's
   answer as the record { \"encoding\": …, \"offset\": … }."
  (multiple-value-bind (name start) (infer-encoding-of (octets-of in) encoding)
    (xm:map-from-pairs (list (cons "encoding" name) (cons "offset" start)))))

(defun decode-string-40 (in encoding offset size)
  "EXPath Binary 4.0, 6.2: \"If $offset or $size is non-empty, the
   effective value is computed by invoking bin:part($value, $offset
   otherwise 0, $size). Otherwise, it is $value. … The effective encoding
   and start position is determined by invoking bin:infer-encoding with the
   effective value and $encoding.\" So a byte order mark counts only at the
   start of the effective value: '40 EFBBBF 41 42' from offset 1 is \"AB\",
   from offset 0 \"@\\uFEFFAB\" (QT4 bin-decode-string-017/018)."
  (let* ((all (octets-of in))
         (octets (if (or offset size)
                     (let ((start (if offset (integer-of offset) 0)))
                       (subseq all start (check-range all start (and size (integer-of size)))))
                     all)))
    (multiple-value-bind (name start) (infer-encoding-of octets encoding)
      (decode-octets octets start (length octets) (encoding-of name) name))))

(defun bin-decode-string (in &optional encoding offset size)
  "bin:decode-string($in as xs:base64Binary?[, $encoding as xs:string[,
   $offset as xs:integer[, $size as xs:integer]]]) as xs:string? —
   EXPath Binary 1.0, 7.1; under 4.0 (6.2, PR 2222) every parameter after
   the first is optional and may be empty, and a byte order mark selects
   the encoding (DECODE-STRING-40). An omitted argument arrives as NIL, as
   an empty one does: 1.0's signatures admit no empty argument here, so
   NIL is always \"not given\"."
  (when in
    (if (binary-40-p)
        (decode-string-40 in encoding offset size)
        (decode-string-10 in encoding offset size))))

(defun bin-encode-string (in &optional encoding)
  "bin:encode-string($in as xs:string?[, $encoding as xs:string]) as
   xs:base64Binary? — EXPath Binary 1.0, 7.2: bin:unknown-encoding, and
   bin:conversion-error for a character the encoding cannot represent.
   4.0, 6.3 (PR 1765) makes the choice below the rule — \"The encoding
   UTF-16 is interpreted as UTF-16BE … The function does not add a byte
   order mark to the data\" — and its $encoding is xs:string?
   (:default-on-empty:) := 'UTF-8', so an empty one is UTF-8 (NIL here,
   as omitted)."
  (when in
    ;; UTF-16 is written most-significant-first with NO byte order mark.
    ;; EXPath Binary 1.0 fixes neither (7.2 requires utf-16 to be
    ;; recognised, nothing more), so this is a choice, and it is the one
    ;; the module's own tests make: "This is UTF-16" is 0054 0068 …,
    ;; U+011E is 011e (QT4 EXPath-binary-encode-string-005/006). babel's
    ;; :UTF-16 encoder writes the other byte order (measured 2026-10-23).
    (let ((enc (let ((e (encoding-of encoding))) (if (eq e :utf-16) :utf-16be e))))
      (handler-case
          (make-binary (babel:string-to-octets (string-of in) :encoding enc :errorp t))
        (babel-encodings:character-encoding-error ()
          (bin-error "conversion-error" "~s cannot be encoded in ~a" (string-of in) encoding))))))

;;; ------------------------------------------------------------------
;;; 8 Packing and unpacking of encoded numeric values

(defun double-bits (value)
  "The 64 bits EXPath Binary 1.0, 8.3 packs for the xs:double VALUE: IEEE
   754 double precision, INF 0x7ff0…, -INF 0xfff0…, the one NaN as the
   quiet 0x7ff8 0000 0000 0000, negative zero as itself. VALUE arrives as
   the :numeric convention leaves it (an integer or decimal promoted by
   the signature but not converted), so it is made a double here."
  (let ((v (xt:unwrap value)))
    (cond ((or (eq v :nan) (and (floatp v) (host:float-nan-p v))) #x7FF8000000000000)
          ((or (eq v :+inf) (and (floatp v) (host:float-infinity-p v) (plusp v))) #x7FF0000000000000)
          ((or (eq v :-inf) (and (floatp v) (host:float-infinity-p v))) #xFFF0000000000000)
          ;; a rational rounded by the engine, INF past the range (internal record of 2026-12-08)
          (t (let ((d (cl-xml-vocabularies/xnum:promote-to-float v 'double-float)))
               (if (keywordp d)
                   (double-bits d)
                   (logior (ash (ldb (byte 32 0) (host:double-float-high-bits d)) 32)
                           (host:double-float-low-bits d))))))))

(defun float-bits (value)
  "The 32 bits EXPath Binary 1.0, 8.3 packs for the xs:float VALUE: INF
   0x7f80 0000, -INF 0xff80 0000, NaN the quiet 0x7fc0 0000."
  (let ((v (xt:unwrap value)))
    (cond ((or (eq v :nan) (and (floatp v) (host:float-nan-p v))) #x7FC00000)
          ((or (eq v :+inf) (and (floatp v) (host:float-infinity-p v) (plusp v))) #x7F800000)
          ((or (eq v :-inf) (and (floatp v) (host:float-infinity-p v))) #xFF800000)
          ;; a rational rounded by the engine, INF past the range (internal record of 2026-12-08)
          (t (let ((f (cl-xml-vocabularies/xnum:promote-to-float v 'single-float)))
               (if (keywordp f)
                   (float-bits f)
                   (ldb (byte 32 0) (host:single-float-bits f))))))))

(defun bin-pack-double (in &optional octet-order)
  "bin:pack-double($in as xs:double[, $octet-order as xs:string]) as
   xs:base64Binary — EXPath Binary 1.0, 8.4."
  (make-binary (integer-octets (double-bits in) 8 (octet-order octet-order))))

(defun bin-pack-float (in &optional octet-order)
  "bin:pack-float($in as xs:float[, $octet-order as xs:string]) as
   xs:base64Binary — EXPath Binary 1.0, 8.5."
  (make-binary (integer-octets (float-bits in) 4 (octet-order octet-order))))

(defun bin-pack-integer (in size &optional octet-order)
  "bin:pack-integer($in as xs:integer, $size as xs:integer[, $octet-order
   as xs:string]) as xs:base64Binary — EXPath Binary 1.0, 8.6: the low $size
   octets of the two's complement, excess high-order bits discarded;
   bin:negative-size, bin:unknown-significance-order."
  (let ((order (octet-order octet-order))
        (size (integer-of size)))
    (when (minusp size) (bin-error "negative-size" "size ~d is negative" size))
    (make-binary (integer-octets (integer-of in) size order))))

(defun bits-double (bits)
  "The xs:double the 64 BITS denote (EXPath Binary 1.0, 8.3): INF and -INF
   as such, every NaN — signalling or quiet, any payload — as the one NaN."
  (let ((exponent (ldb (byte 11 52) bits))
        (mantissa (ldb (byte 52 0) bits)))
    (cond ((and (= exponent #x7FF) (zerop mantissa)) (if (logbitp 63 bits) :-inf :+inf))
          ((= exponent #x7FF) :nan)
          (t (let ((hi (ldb (byte 32 32) bits)))
               (host:make-double-float (if (logbitp 31 hi) (- hi (ash 1 32)) hi)
                                       (ldb (byte 32 0) bits)))))))

(defun bits-float (bits)
  "The xs:float the 32 BITS denote, specials as the engine boxes them."
  (let ((exponent (ldb (byte 8 23) bits))
        (mantissa (ldb (byte 23 0) bits)))
    (cond ((and (= exponent #xFF) (zerop mantissa))
           (xt:make-typed-value :type :float :value (if (logbitp 31 bits) :-inf :+inf)))
          ((= exponent #xFF) (xt:make-typed-value :type :float :value :nan))
          (t (host:make-single-float (if (logbitp 31 bits) (- bits (ash 1 32)) bits))))))

(defun unpack-bits (in offset size octet-order)
  "The unsigned integer SIZE octets of IN from OFFSET denote, after the
   order and range doors (EXPath Binary 1.0, 8.7-8.10)."
  (let* ((order (octet-order octet-order))
         (octets (octets-of in))
         (offset (integer-of offset))
         (end (check-range octets offset size)))
    (octets-integer octets offset end order)))

(defun bin-unpack-double (in offset &optional octet-order)
  "bin:unpack-double($in as xs:base64Binary, $offset as xs:integer[,
   $octet-order as xs:string]) as xs:double — EXPath Binary 1.0, 8.7."
  (bits-double (unpack-bits in offset 8 octet-order)))

(defun bin-unpack-float (in offset &optional octet-order)
  "bin:unpack-float($in as xs:base64Binary, $offset as xs:integer[,
   $octet-order as xs:string]) as xs:float — EXPath Binary 1.0, 8.8."
  (bits-float (unpack-bits in offset 4 octet-order)))

(defun bin-unpack-integer (in offset size &optional octet-order)
  "bin:unpack-integer($in as xs:base64Binary, $offset as xs:integer, $size
   as xs:integer[, $octet-order as xs:string]) as xs:integer — EXPath
   Binary 1.0, 8.9: sign-extended; a $size of zero is 0."
  (let* ((size (integer-of size))
         (n (unpack-bits in offset size octet-order)))
    (if (and (plusp size) (logbitp (1- (* 8 size)) n))
        (- n (ash 1 (* 8 size)))
        n)))

(defun bin-unpack-unsigned-integer (in offset size &optional octet-order)
  "bin:unpack-unsigned-integer($in as xs:base64Binary, $offset as
   xs:integer, $size as xs:integer[, $octet-order as xs:string]) as
   xs:integer — EXPath Binary 1.0, 8.10."
  (unpack-bits in offset (integer-of size) octet-order))

;;; ------------------------------------------------------------------
;;; 9 Bitwise operations

(defun bitwise (a b op name)
  "EXPath Binary 1.0, 9.1-9.3: OP octet by octet; the empty sequence when
   either argument is; bin:differing-length-arguments."
  (when (and a b)
    (let ((x (octets-of a)) (y (octets-of b)))
      (unless (= (length x) (length y))
        (bin-error "differing-length-arguments" "bin:~a of ~d and ~d octets" name (length x) (length y)))
      (make-binary (map 'vector op x y)))))

(defun bin-or (a b)
  "bin:or($a as xs:base64Binary?, $b as xs:base64Binary?) as xs:base64Binary? — EXPath Binary 1.0, 9.1."
  (bitwise a b #'logior "or"))

(defun bin-xor (a b)
  "bin:xor($a as xs:base64Binary?, $b as xs:base64Binary?) as xs:base64Binary? — EXPath Binary 1.0, 9.2."
  (bitwise a b #'logxor "xor"))

(defun bin-and (a b)
  "bin:and($a as xs:base64Binary?, $b as xs:base64Binary?) as xs:base64Binary? — EXPath Binary 1.0, 9.3."
  (bitwise a b #'logand "and"))

(defun bin-not (in)
  "bin:not($in as xs:base64Binary?) as xs:base64Binary? — EXPath Binary 1.0, 9.4."
  (when in
    (make-binary (map 'vector (lambda (o) (logxor o #xFF)) (octets-of in)))))

(defun bin-shift (in by)
  "bin:shift($in as xs:base64Binary?, $by as xs:integer) as
   xs:base64Binary? — EXPath Binary 1.0, 9.5: a logical shift of the whole
   bit string, left for positive $by, right for negative, big-endian across
   octet boundaries, the result the same length as $in."
  (when in
    (let* ((octets (octets-of in))
           (len (length octets))
           (bits (* 8 len))
           (n (octets-integer octets 0 len :big)))
      (make-binary (integer-octets (ldb (byte bits 0) (ash n (integer-of by))) len :big)))))

(defun bin-rotate (in by)
  "bin:rotate($value as (xs:hexBinary | xs:base64Binary)?, $by as
   xs:integer) as xs:base64Binary? — EXPath Binary 4.0, 8.6 (new in 4.0, PR
   2662): the bit string rotated $by places left (right when negative),
   \"cyclic modulo the bit-length of $value\", big-endian across octet
   boundaries like bin:shift; the same length as $value."
  (when in
    (let* ((octets (octets-of in))
           (len (length octets))
           (bits (* 8 len)))
      (if (zerop bits)
          (make-binary octets)
          (let ((n (octets-integer octets 0 len :big))
                (r (mod (integer-of by) bits)))
            (make-binary (integer-octets (ldb (byte bits 0) (logior (ash n r) (ash n (- r bits))))
                                         len :big)))))))

(defun bit-index (octets index)
  "INDEX (an xs:integer argument) as a bit position of OCTETS, numbered as
   EXPath Binary 4.0, 8.7 numbers them — \"index 0 is the most significant
   bit of the first octet, index 7 its least significant bit\" — or
   bin:index-out-of-range when \"negative or not less than the number of
   bits\". Returns (VALUES OCTET-INDEX BIT-WITHIN-OCTET), the latter as
   LOGBITP counts."
  (let ((i (integer-of index)))
    (unless (< -1 i (* 8 (length octets)))
      (bin-error "index-out-of-range" "bit ~d is outside the ~d bits of the data" i (* 8 (length octets))))
    (values (floor i 8) (- 7 (mod i 8)))))

(defun bin-is-bit-set (in index)
  "bin:is-bit-set($value as (xs:hexBinary | xs:base64Binary)?, $index as
   xs:integer) as xs:boolean? — EXPath Binary 4.0, 8.7 (new in 4.0, PR
   2662)."
  (when in
    (let ((octets (octets-of in)))
      (multiple-value-bind (octet bit) (bit-index octets index)
        (if (logbitp bit (aref octets octet)) :true :false)))))

(defun bin-set-bits (in indices set)
  "bin:set-bits($value as (xs:hexBinary | xs:base64Binary)?, $indices as
   xs:integer*, $set as xs:boolean) as xs:base64Binary? — EXPath Binary
   4.0, 8.8 (new in 4.0, PR 2662): each bit of $indices set to 1 when $set
   is true, else 0; order and repetition insignificant; every index checked
   by BIT-INDEX."
  (when in
    (let ((octets (copy-seq (octets-of in)))
          (on (and (member (xt:unwrap set) '(:true t)) t)))
      (dolist (index (if (listp indices) indices (list indices)))
        (multiple-value-bind (octet bit) (bit-index octets index)
          (setf (ldb (byte 1 bit) (aref octets octet)) (if on 1 0))))
      (make-binary octets))))

(defun bin-count-bits-set (in)
  "bin:count-bits-set($value as (xs:hexBinary | xs:base64Binary)?) as
   xs:integer? — EXPath Binary 4.0, 8.9 (new in 4.0, PR 2662): the number
   of one-bits, the population count."
  (when in
    (reduce #'+ (octets-of in) :key #'logcount)))

;;; ------------------------------------------------------------------
;;; The library: signatures, conventions, registration

(defparameter +binary-signatures+
  '(("hex" ("xs:string?") "xs:base64Binary?")
    ("bin" ("xs:string?") "xs:base64Binary?")
    ("octal" ("xs:string?") "xs:base64Binary?")
    ("to-octets" ("xs:base64Binary") "xs:integer*")
    ("from-octets" ("xs:integer*") "xs:base64Binary")
    ("length" ("xs:base64Binary") "xs:integer")
    ("part" ("xs:base64Binary?" "xs:integer") "xs:base64Binary?")
    ("part" ("xs:base64Binary?" "xs:integer" "xs:integer") "xs:base64Binary?")
    ("join" ("xs:base64Binary*") "xs:base64Binary")
    ("insert-before" ("xs:base64Binary?" "xs:integer" "xs:base64Binary?") "xs:base64Binary?")
    ("pad-left" ("xs:base64Binary?" "xs:integer") "xs:base64Binary?")
    ("pad-left" ("xs:base64Binary?" "xs:integer" "xs:integer") "xs:base64Binary?")
    ("pad-right" ("xs:base64Binary?" "xs:integer") "xs:base64Binary?")
    ("pad-right" ("xs:base64Binary?" "xs:integer" "xs:integer") "xs:base64Binary?")
    ("find" ("xs:base64Binary?" "xs:integer" "xs:base64Binary") "xs:integer?")
    ("decode-string" ("xs:base64Binary?") "xs:string?")
    ("decode-string" ("xs:base64Binary?" "xs:string") "xs:string?")
    ("decode-string" ("xs:base64Binary?" "xs:string" "xs:integer") "xs:string?")
    ("decode-string" ("xs:base64Binary?" "xs:string" "xs:integer" "xs:integer") "xs:string?")
    ("encode-string" ("xs:string?") "xs:base64Binary?")
    ("encode-string" ("xs:string?" "xs:string") "xs:base64Binary?")
    ("pack-double" ("xs:double") "xs:base64Binary")
    ("pack-double" ("xs:double" "xs:string") "xs:base64Binary")
    ("pack-float" ("xs:float") "xs:base64Binary")
    ("pack-float" ("xs:float" "xs:string") "xs:base64Binary")
    ("pack-integer" ("xs:integer" "xs:integer") "xs:base64Binary")
    ("pack-integer" ("xs:integer" "xs:integer" "xs:string") "xs:base64Binary")
    ("unpack-double" ("xs:base64Binary" "xs:integer") "xs:double")
    ("unpack-double" ("xs:base64Binary" "xs:integer" "xs:string") "xs:double")
    ("unpack-float" ("xs:base64Binary" "xs:integer") "xs:float")
    ("unpack-float" ("xs:base64Binary" "xs:integer" "xs:string") "xs:float")
    ("unpack-integer" ("xs:base64Binary" "xs:integer" "xs:integer") "xs:integer")
    ("unpack-integer" ("xs:base64Binary" "xs:integer" "xs:integer" "xs:string") "xs:integer")
    ("unpack-unsigned-integer" ("xs:base64Binary" "xs:integer" "xs:integer") "xs:integer")
    ("unpack-unsigned-integer" ("xs:base64Binary" "xs:integer" "xs:integer" "xs:string") "xs:integer")
    ("or" ("xs:base64Binary?" "xs:base64Binary?") "xs:base64Binary?")
    ("xor" ("xs:base64Binary?" "xs:base64Binary?") "xs:base64Binary?")
    ("and" ("xs:base64Binary?" "xs:base64Binary?") "xs:base64Binary?")
    ("not" ("xs:base64Binary?") "xs:base64Binary?")
    ("shift" ("xs:base64Binary?" "xs:integer") "xs:base64Binary?"))
  "Every signature of EXPath Binary 1.0, sections 5-9, one row per arity:
   (LOCAL (PARAMETER-TYPE …) RETURN-TYPE), the types verbatim from the
   module's signature blocks.")

(defparameter +binary-40-signatures+
  '(("hex" ("xs:string?") "xs:base64Binary?")
    ("bin" ("xs:string?") "xs:base64Binary?")
    ("octal" ("xs:string?") "xs:base64Binary?")
    ("to-octets" ("(xs:hexBinary | xs:base64Binary)") "xs:unsignedByte*")
    ("from-octets" ("xs:integer*") "xs:base64Binary")
    ("to-base64url" ("(xs:hexBinary | xs:base64Binary)?") "xs:string?")
    ("from-base64url" ("xs:string?") "xs:base64Binary?")
    ("length" ("(xs:hexBinary | xs:base64Binary)") "xs:integer")
    ("part" ("(xs:hexBinary | xs:base64Binary)?" "xs:integer") "xs:base64Binary?")
    ("part" ("(xs:hexBinary | xs:base64Binary)?" "xs:integer" "xs:integer?") "xs:base64Binary?")
    ("join" ("(xs:hexBinary | xs:base64Binary)*") "xs:base64Binary")
    ("insert-before" ("(xs:hexBinary | xs:base64Binary)?" "xs:integer" "(xs:hexBinary | xs:base64Binary)?") "xs:base64Binary?")
    ("pad-left" ("(xs:hexBinary | xs:base64Binary)?" "xs:integer") "xs:base64Binary?")
    ("pad-left" ("(xs:hexBinary | xs:base64Binary)?" "xs:integer" "xs:integer?") "xs:base64Binary?")
    ("pad-right" ("(xs:hexBinary | xs:base64Binary)?" "xs:integer") "xs:base64Binary?")
    ("pad-right" ("(xs:hexBinary | xs:base64Binary)?" "xs:integer" "xs:integer?") "xs:base64Binary?")
    ("find" ("(xs:hexBinary | xs:base64Binary)?" "xs:integer" "(xs:hexBinary | xs:base64Binary)") "xs:integer?")
    ("infer-encoding" ("(xs:hexBinary | xs:base64Binary)") "record(encoding as xs:string, offset as xs:integer)")
    ("infer-encoding" ("(xs:hexBinary | xs:base64Binary)" "xs:string?") "record(encoding as xs:string, offset as xs:integer)")
    ("decode-string" ("(xs:hexBinary | xs:base64Binary)?") "xs:string?")
    ("decode-string" ("(xs:hexBinary | xs:base64Binary)?" "xs:string?") "xs:string?")
    ("decode-string" ("(xs:hexBinary | xs:base64Binary)?" "xs:string?" "xs:integer?") "xs:string?")
    ("decode-string" ("(xs:hexBinary | xs:base64Binary)?" "xs:string?" "xs:integer?" "xs:integer?") "xs:string?")
    ("encode-string" ("xs:string?") "xs:base64Binary?")
    ("encode-string" ("xs:string?" "xs:string?") "xs:base64Binary?")
    ("pack-double" ("xs:double") "xs:base64Binary")
    ("pack-double" ("xs:double" "enum('least-significant-first', 'little-endian', 'LE', 'most-significant-first', 'big-endian', 'BE')?") "xs:base64Binary")
    ("pack-float" ("xs:float") "xs:base64Binary")
    ("pack-float" ("xs:float" "enum('least-significant-first', 'little-endian', 'LE', 'most-significant-first', 'big-endian', 'BE')?") "xs:base64Binary")
    ("pack-integer" ("xs:integer" "xs:integer") "xs:base64Binary")
    ("pack-integer" ("xs:integer" "xs:integer" "enum('least-significant-first', 'little-endian', 'LE', 'most-significant-first', 'big-endian', 'BE')?") "xs:base64Binary")
    ("unpack-double" ("(xs:hexBinary | xs:base64Binary)" "xs:integer") "xs:double")
    ("unpack-double" ("(xs:hexBinary | xs:base64Binary)" "xs:integer" "enum('least-significant-first', 'little-endian', 'LE', 'most-significant-first', 'big-endian', 'BE')?") "xs:double")
    ("unpack-float" ("(xs:hexBinary | xs:base64Binary)" "xs:integer") "xs:float")
    ("unpack-float" ("(xs:hexBinary | xs:base64Binary)" "xs:integer" "enum('least-significant-first', 'little-endian', 'LE', 'most-significant-first', 'big-endian', 'BE')?") "xs:float")
    ("unpack-integer" ("(xs:hexBinary | xs:base64Binary)" "xs:integer" "xs:integer") "xs:integer")
    ("unpack-integer" ("(xs:hexBinary | xs:base64Binary)" "xs:integer" "xs:integer" "enum('least-significant-first', 'little-endian', 'LE', 'most-significant-first', 'big-endian', 'BE')?") "xs:integer")
    ("unpack-unsigned-integer" ("(xs:hexBinary | xs:base64Binary)" "xs:integer" "xs:integer") "xs:integer")
    ("unpack-unsigned-integer" ("(xs:hexBinary | xs:base64Binary)" "xs:integer" "xs:integer" "enum('least-significant-first', 'little-endian', 'LE', 'most-significant-first', 'big-endian', 'BE')?") "xs:integer")
    ("or" ("(xs:hexBinary | xs:base64Binary)?" "(xs:hexBinary | xs:base64Binary)?") "xs:base64Binary?")
    ("xor" ("(xs:hexBinary | xs:base64Binary)?" "(xs:hexBinary | xs:base64Binary)?") "xs:base64Binary?")
    ("and" ("(xs:hexBinary | xs:base64Binary)?" "(xs:hexBinary | xs:base64Binary)?") "xs:base64Binary?")
    ("not" ("(xs:hexBinary | xs:base64Binary)?") "xs:base64Binary?")
    ("shift" ("(xs:hexBinary | xs:base64Binary)?" "xs:integer") "xs:base64Binary?")
    ("rotate" ("(xs:hexBinary | xs:base64Binary)?" "xs:integer") "xs:base64Binary?")
    ("is-bit-set" ("(xs:hexBinary | xs:base64Binary)?" "xs:integer") "xs:boolean?")
    ("set-bits" ("(xs:hexBinary | xs:base64Binary)?" "xs:integer*" "xs:boolean") "xs:base64Binary?")
    ("count-bits-set" ("(xs:hexBinary | xs:base64Binary)?") "xs:integer?"))
  "Every signature of EXPath Binary 4.0 (editor's draft of 22 October 2026),
   one row per admitted arity — the draft writes optional parameters
   (\"$x as T? := default\"), the table one row for each arity they admit,
   as the engine's F&O 4.0 rows do. The types are the draft's, its CHOICE
   item type (xs:hexBinary | xs:base64Binary) (spec:xpath-40#id-choice-item-types “Choice Item Types” Choice Item
   Types) and its octet order's enum('least-significant-first', …, 'BE')
   (spec:xpath-40#id-enumeration-types “Enumeration Types”) checked at the call door — until
   2026-10-08 the door checked neither (afl-lead E1, EVAL::FN-SEQ-TYPE-IR),
   so they were written xs:base64Binary and xs:string — but for one
   spelling (measured 2026-10-24 on a urn:intel-e40 test library):
   - xs:unsignedByte (from-octets, $octet) is written xs:integer, and
     OCTET-OF makes the draft's XPTY0004 for 256. The rule that admits 1
     as an xs:unsignedByte is spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”'
     relabeling (\"the xs:integer value 3 can be relabeled as an instance
     of xs:unsignedByte\"), applied under 4.0 only (EVAL::CONVERT-FN-ITEM);
     XPath 3.1 §3.1.5.2 Function Conversion Rules has promotion and no
     relabeling, so a 3.1 query is RIGHT to refuse 1 there (afl-lead E2,
     2026-10-25). One table serves both callers' versions, and under 4.0
     xs:integer then OCTET-OF answers every argument as xs:unsignedByte
     would (a whole-number xs:decimal relabels to either), so the row keeps a 3.1 query able to
     call the module.")

(defparameter +binary-conventions+
  '(("hex" :atomic) ("bin" :atomic) ("octal" :atomic)
    ("to-octets" :atomic) ("from-octets" :anyatomic*) ("length" :atomic)
    ("part" :atomic :integer :integer) ("join" :anyatomic*)
    ("insert-before" :atomic :integer :atomic)
    ("pad-left" :atomic :integer :integer) ("pad-right" :atomic :integer :integer)
    ("find" :atomic :integer :atomic)
    ("decode-string" :atomic :atomic :integer :integer) ("encode-string" :atomic :atomic)
    ("pack-double" :numeric :atomic) ("pack-float" :numeric :atomic)
    ("pack-integer" :integer :integer :atomic)
    ("unpack-double" :atomic :integer :atomic) ("unpack-float" :atomic :integer :atomic)
    ("unpack-integer" :atomic :integer :integer :atomic)
    ("unpack-unsigned-integer" :atomic :integer :integer :atomic)
    ("or" :atomic :atomic) ("xor" :atomic :atomic) ("and" :atomic :atomic)
    ("not" :atomic) ("shift" :atomic :integer)
    ;; the 4.0 draft's new functions
    ("to-base64url" :atomic) ("from-base64url" :atomic) ("infer-encoding" :atomic :atomic)
    ("rotate" :atomic :integer) ("is-bit-set" :atomic :integer)
    ("set-bits" :atomic :anyatomic* :atomic) ("count-bits-set" :atomic))
  "Per-position argument conventions (EVAL:COERCE-FN-ARG-STRICT's
   vocabulary): a sequence parameter (xs:integer*, xs:base64Binary*) is
   :ANYATOMIC*, so it arrives whole; xs:integer :INTEGER; xs:double and
   xs:float :NUMERIC.")

(defun register (&key (version (first +binary-versions+)))
  "Put EXPath Binary VERSION in the static context — \"4.0\", the draft,
   unless \"1.0\" is asked for (+BINARY-VERSIONS+). Sets *BINARY-VERSION*
   and registers that version's signature rows in the one act, so the rules
   a call is admitted by and the rules it runs under are one version's.
   Each function of the version's table is installed as the function of its
   symbol in the namespace package — the implementation BIN-<local> of this
   package — and a function the version lacks (1.0 has no bin:rotate) is
   made unbound there, so it is XPST0017 as in a 1.0 processor; then the
   library is registered through EVAL:REGISTER-FUNCTION-LIBRARY. The
   implementations carry ordinary names so the structure editors and the
   call-graph tools can address them: a defun named bin::|decode-string|
   was refused by lisp-patch-form (2026-10-23). Called when this file
   loads; callable again after an unregister, or to change the version."
  (unless (member version +binary-versions+ :test #'equal)
    (error "register: EXPath Binary ~s is not one of ~{~a~^, ~}" version +binary-versions+))
  ;; The home is the namespace's REGISTERED package, never the package a
  ;; URI's spelling names (internal record of 2026-11-06: the registration is the only way a
  ;; URI finds a package; internal record of 2026-11-06 S3)
  (let ((home (or (cl-xml-xmlns:find-namespace-package +binary-namespace+)
                  (error "register: no namespace home is registered for ~a" +binary-namespace+)))
        (rows (if (string= version "4.0") +binary-40-signatures+ +binary-signatures+)))
    (setf *binary-version* version)
    (dolist (local (remove-duplicates (mapcar #'first +binary-40-signatures+) :test #'string=))
      (let ((sym (intern local home)))
        (if (find local rows :key #'first :test #'string=)
            (setf (symbol-function sym)
                  (symbol-function (find-symbol (format nil "BIN-~:@(~a~)" local)
                                                '#:cl-xml-vocabularies/expath-binary)))
            (fmakunbound sym))))
    (eval:register-function-library +binary-namespace+ (package-name home)
                                    :signatures rows
                                    :conventions +binary-conventions+
                                    :system "cl-xml-vocabularies/expath-binary")))

(register)
