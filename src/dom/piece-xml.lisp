;;;; piece-xml.lisp — a piece document leaves the system as OCTETS.
;;;;
;;;; Tier 1 of the dependency-free core: no cxml, no cxml-stp, no fxml.
;;;; Well-formed XML, correct escaping, namespace declarations. NOT the
;;;; XSLT serialiser — no output methods, no character maps, no DOCTYPE
;;;; policy. That is tier 2 and it is a different, much larger job.
;;;;
;;;; WHY IT PAYS. The existing exit is PIECE-RECORD-TO-STP, which walks
;;;; the records building cxml-stp instances. Measured on the 3 MB
;;;; benchmark document's transform: the piece builder itself is 1.7x FASTER than STP
;;;; (1,871 ms against 3,148), while that conversion costs 25,694 ms —
;;;; fourteen times the whole transform. The substrate was never the
;;;; problem; the boundary crossing was.
;;;;
;;;; WHY ZERO-COPY IS AVAILABLE HERE and is thrown away by the STP
;;;; route. A piece document is byte-native: PD-BUFFERS holds octet
;;;; buffers — buffer 0 for fresh bytes, the others scaffold sources
;;;; REGISTERED at first blit and copied never, because a scaffold does
;;;; not mutate after its scan — and a record's content is a SLICE into
;;;; one of them. Going through strings decodes every slice and encodes
;;;; it again. Here a clean slice is REPLACEd straight into the output.
;;;;
;;;; ESCAPING IS WHY IT IS A SCAN AND NOT A BLIT. Piece content is
;;;; DECODED text — the scaffold resolves entities during its scan — so
;;;; serialising must RE-escape. Each slice is scanned for the few
;;;; bytes that matter; a clean slice (the overwhelming majority) is
;;;; blitted whole, and only a dirty one is copied byte at a time.

(in-package #:cl-xml-vocabularies/dom)

;; defined in size-contracts.lisp, which loads after the stream layer
(declaim (ftype function check-serializer-size-contract))

(defconstant +byte-amp+ 38)             ; &
(defconstant +byte-lt+ 60)              ; <
(defconstant +byte-gt+ 62)              ; >
(defconstant +byte-quot+ 34)            ; "
(defconstant +byte-tab+ 9)
(defconstant +byte-lf+ 10)
(defconstant +byte-cr+ 13)
(defconstant +byte-question+ 63)        ; ?

(defun %xml-out (&optional (capacity 4096))
  (make-array capacity :element-type '(unsigned-byte 8)
                       :adjustable t :fill-pointer 0))

(deftype growing-vector ()
  "An array with a header of its own: %XML-OUT's buffer, adjustable with a
   fill pointer, and a piece document's growing columns and buffers."
  '(and vector (not simple-array)))

(declaim (inline %octet-data %out-room %copy-octets))

(declaim (inline %put))

(defun %octet-data (buffer)
  "The octet vector behind BUFFER, its element K BUFFER's element K, or NIL
   when there is none: a buffer of another element type, or a displaced one.
   Two type tests where SB-KERNEL:WITH-ARRAY-DATA on a vector of unknown type
   is a call; every buffer a piece document holds (a scaffold's source, the
   growing buffers) has one (internal record of 2026-12-02)."
  (cond ((typep buffer 'octets) buffer)
        ((and (typep buffer 'growing-vector)
              (not (host:%array-displaced-p buffer))
              (typep (host:%array-data buffer) 'octets))
         (the octets (host:%array-data buffer)))))

(defun %grow-out (out end)
  "OUT, %XML-OUT's buffer, with room for END octets: at least twice what it
   had."
  (declare (type growing-vector out) (type fixnum end))
  (adjust-array out (max (* 2 (array-dimension out 0)) end)))

(defun %out-room (out n)
  "(values DATA AT): N more octets of OUT, %XML-OUT's buffer, to be stored in
   its simple data vector DATA from AT on; OUT's fill pointer is past them
   already. THE ONE WAY INTO THE BUFFER: every writer below asks once for a
   run and stores it, where each octet was a VECTOR-PUSH-EXTEND, 12% to 18% of
   a markup-heavy result's serialisation (internal record of 2026-12-02 R1)."
  (declare (type growing-vector out) (type (and fixnum unsigned-byte) n))
  (let* ((at (fill-pointer out)) (end (+ at n)))
    (declare (type (and fixnum unsigned-byte) at end))
    (when (< (array-dimension out 0) end) (%grow-out out end))
    (setf (fill-pointer out) end)
    (values (the octets (host:%array-data out)) at)))

(defun %copy-octets (from start to at n)
  "FROM's N octets from START on, stored in TO from AT on: a loop for a run
   as short as most names and values are, REPLACE for a longer one."
  (declare (type octets from to) (type (and fixnum unsigned-byte) start at n))
  (if (< n 24)
      (dotimes (k n) (setf (aref to (+ at k)) (aref from (+ start k))))
      (replace to from :start1 at :start2 start :end2 (+ start n))))

(defun %blit (out buffer off len)
  "Append BUFFER's LEN octets from OFF on to OUT, as they are."
  (declare (type (and fixnum unsigned-byte) off len))
  (let ((from (%octet-data buffer)))
    (multiple-value-bind (data at) (%out-room out len)
      (if from
          (%copy-octets from off data at len)
          (replace data buffer :start1 at :start2 off :end2 (+ off len))))))

(defun %put (out byte)
  (multiple-value-bind (data at) (%out-room out 1)
    (setf (aref data at) byte)))

(defun %put-octets (out octets)
  (%blit out octets 0 (length (the vector octets))))

(defun %put-latin (out string)
  "Push STRING, which must be ASCII — used only for markup we emit
   ourselves (`<`, `xmlns:`, the character references)."
  (declare (type string string))
  (let ((n (length string)))
    (multiple-value-bind (data at) (%out-room out n)
      (declare (type (and fixnum unsigned-byte) at))
      (macrolet ((store ()
                   '(dotimes (k n) (setf (aref data (+ at k)) (char-code (char string k))))))
        ;; one loop compiled for each string a literal or a FORMAT makes
        (typecase string
          ((simple-array character (*)) (store))
          (simple-base-string (store))
          (t (store)))))))

(defun %put-utf8 (out string)
  (%put-octets out (cl-xml-vocabularies/text:encode-string string)))

;;; ------------------------------------------------------------------
;;; Escaping
;;;
;;; THE C1 CONTROLS. Serialization 3.1 §5.1 (the xml method, and xhtml
;;; and html through it): `the non-whitespace control characters #x1
;;; through #x1F and #x7F through #x9F in text nodes and attribute nodes
;;; MUST be output as character references'. In the UTF-8 slices these
;;; writers blit, #x80-#x9F is the pair C2 80..C2 9F — so the dirty tests
;;; below flag the lead byte C2 when its follower is in that range, and
;;; %PUT-SLICE writes the pair as `&#N;' (XSLT30TS output-0102e/0103b,
;;; `accesskey=\"&#150;\"'; output-0195a/0195b under html). #x7F and the
;;; C0 controls are not written here. A CDATA section cannot hold a
;;; reference, so the CDATA writers close it around one
;;; (%REFERENCE-ONLY-CODE-P; until internal record of 2026-11-11 they wrote the C1 range raw
;;; inside the section, under 1.0 and 1.1 alike).

(defvar *output-xml-version* "1.0"
  "The XML version being serialized (the `version' parameter; PIECE-TO-
   XML-OCTETS binds it, the octet sink reads its own declaration). It
   decides what a C0 control in a text or attribute value becomes —
   Serialization 3.1 §2: `if the version parameter has the value 1.0, and
   the instance of the data model contains a non-whitespace control
   character in the range #x1 to #x1F, a serialization error [err:SERE0006]
   results'; under 1.1 a character reference (%CONTROL-REFERENCE-TEXT).
   NIL under the html method, whose `version' is HTML's (internal record of 2026-11-23).")

(defun %control-reference-text (code version)
  "The character reference a control CODE is written as under XML VERSION,
   or SERE0006 for a C0 control under 1.0. One rule for both serializers.
   VERSION NIL is the html method, which has no XML version: its `version'
   is the requested HTML version (spec:ser-40#HTML_PARAMS “Serialization
   Parameters for the HTML Output Method”), so SERE0006 is not its error;
   below HTML5 such a character was already refused SERE0014
   (%HTML4-FORBIDDEN-CODE-P), and from HTML5 on it is written as a
   reference, as the xml method writes one (QT4 serialize-html-008;
   internal record of 2026-11-23: until then the html method was asked under XML 1.0)."
  (when (and version (< code 32) (string/= version "1.1"))
    (error "err:SERE0006 — U+~4,'0X, a control character, cannot be serialized as XML ~A"
           code version))
  (format nil "&#~d;" code))

(declaim (inline %control-code-p))

(defun %control-code-p (code)
  "Is CODE a non-whitespace control character a text or attribute value
   must carry as a reference: #x1-#x8, #xB, #xC, #xE-#x1F, or #x7F
   (Serialization 3.1 §5.1: `the non-whitespace control characters #x1
   through #x1F and #x7F through #x9F ... MUST be output as character
   references'; #x80-#x9F is %C1-PAIR-P's)? A byte below #x80 is its own
   code, so this tests bytes too."
  (or (< 0 code 9) (= code 11) (= code 12) (< 13 code 32) (= code 127)))

(declaim (inline %c1-pair-p))
(defun %c1-pair-p (buffer k end)
  "Do BUFFER[K] and BUFFER[K+1] (K+1 < END) encode a C1 control?"
  (and (= (aref buffer k) #xC2)
       (< (1+ k) end)
       (<= #x80 (aref buffer (1+ k)) #x9F)))

(defun %reference-only-code-p (code)
  "Must the character CODE be written as a character reference wherever
   it is written as text or an attribute value? Serialization 3.1
   (spec:ser-31#xml-output): `the non-whitespace control characters in
   the ranges #x1 through #x1F and #x7F through #x9F MUST always be
   escaped, regardless of the value of the version parameter', and NEL
   with them. XML 1.1 is why the version does not enter: there
   `[#x7F-#x84] | [#x86-#x9F]' are RestrictedChar (spec:xml-11#charsets),
   which a document may hold only as references, and #x85 is a line end
   its parser turns into #xA (spec:xml-11#sec-line-ends). The CDATA
   writers ask it (%PUT-CDATA-STRING, the octet sink's %O-CDATA; %PUT-CDATA
   reads the same set from UTF-8 bytes), since a section cannot hold a
   reference (internal record of 2026-11-11)."
  (or (%control-code-p code) (<= #x80 code #x9F)))

(defun %comment-forbidden-code-p (code version)
  "Is CODE a character a comment or processing instruction cannot hold
   under XML VERSION? Serialization 3.1 §5.1.1 (spec:ser-31#XML_VERSION):
   `if the version parameter has the value 1.0, and the instance of the
   data model contains a non-whitespace control character in the range #x1
   to #x1F, a serialization error [err:SERE0006] results. If the version
   parameter has the value 1.1 and a comment node in the instance of the
   data model contains a non-whitespace control character in the range #x1
   to #x1F or a control character other than NEL in the range #x7F to
   #x9F, a serialization error [err:SERE0006] results.' A processing
   instruction likewise: XML 1.1 admits a RestrictedChar only as a
   reference (spec:xml-11#charsets), and neither a comment nor a PI has a
   reference syntax, so where text writes a reference these cannot write
   the character at all. NEL stays, a Char of both versions (internal record of 2026-11-12,
   decision of 2026-11-12)."
  (or (and (< code 32) (/= code 9) (/= code 10) (/= code 13))
      (and (string= version "1.1") (<= #x7F code #x9F) (/= code #x85))))

(defun %refuse-comment-characters (string what version)
  "SERE0006 for the first character of STRING, the content of a WHAT
   (\"comment\", \"processing instruction\"), that %COMMENT-FORBIDDEN-CODE-P
   names under XML VERSION. One refusal for both serializers: PIECE-XML's
   %CHECK-COMMENT-SLICE and the octet sink's %O-REFUSE-COMMENT-CHARACTERS
   (internal record of 2026-11-12; until then such a character was written literally)."
  (let ((c (find-if (lambda (c) (%comment-forbidden-code-p (char-code c) version)) string)))
    (when c
      (error "err:SERE0006 — U+~4,'0X cannot be written in a ~a under XML ~a: there is no character reference there"
             (char-code c) what version))))

(defun %check-comment-slice (buffer off len what opts)
  "%REFUSE-COMMENT-CHARACTERS over the UTF-8 slice of a comment's or PI's
   content under *OUTPUT-XML-VERSION*, for the xml and xhtml methods: no
   XML version governs the html method's (its `version' is HTML's), and
   the text method writes neither. The slice is decoded only when a byte
   could begin such a character — a C0 control, #x7F, or #xC2, the lead
   byte of #x80-#x9F."
  (when (and (not (eq (so-method opts) :html))
             (loop for k from off below (+ off len)
                   for b = (aref buffer k)
                   thereis (or (< b 32) (= b 127) (= b #xC2))))
    (%refuse-comment-characters (%slice-string buffer off len) what *output-xml-version*)))

(defun %html4-forbidden-code-p (code)
  "Is CODE a character the html method may not write below HTML5?
   Serialization 3.1 §7.3 (spec:ser-31#HTML_CHARDATA): `the control
   characters #x7F-#x9F ... and the control characters #x1-#x8, #xB, #xC
   and #xE-#x1F ... none of these is permitted in HTML prior to HTML5. It
   is a serialization error [err:SERE0014] to use the HTML output method if
   such characters appear in the instance of the data model and the value
   of the requested HTML version is less than 5.0.' Asked of every text and
   attribute value by XSLT's %CHECK-HTML-CONTENT, over the tree before the
   character sink writes, and by the octet sink's
   %O-REFUSE-HTML4-CHARACTERS as each arrives (internal record of 2026-11-12, decision of 2026-11-12)."
  (or (<= #x7F code #x9F)
      (and (< code #x20) (/= code 9) (/= code 10) (/= code 13))))

(defun %piece-holds-pi-p (node)
  "Does NODE's piece document hold a processing instruction, anywhere in it:
   one pass over the kinds column, no node made. XSLT's %CHECK-HTML-CONTENT
   asks before it walks a tree for SERE0015 (internal record of 2026-12-02 R5)."
  (and (find +kind-pi+ (pd-kinds (pn-document node))) t))

(declaim (inline %ls-triple-p))
(defun %ls-triple-p (buffer k end)
  "Do BUFFER[K..K+2] (K+2 < END) encode U+2028 LINE SEPARATOR (E2 80 A8)?"
  (and (= (aref buffer k) #xE2)
       (< (+ k 2) end)
       (= (aref buffer (1+ k)) #x80)
       (= (aref buffer (+ k 2)) #xA8)))

(defun %escape-octet-table (extra)
  "A 256-bit table, 1 for each byte that may start something an escape scan
   must report: & < > CR, a non-whitespace control (%CONTROL-CODE-P), #xC2
   (a C1 control's lead, %C1-PAIR-P decides) and #xE2 (LINE SEPARATOR's,
   %LS-TRIPLE-P decides); and the bytes of EXTRA."
  (let ((table (make-array 256 :element-type 'bit :initial-element 0)))
    (dolist (b (list* +byte-amp+ +byte-lt+ +byte-gt+ +byte-cr+ #xC2 #xE2 extra))
      (setf (sbit table b) 1))
    (dotimes (b 128 table)
      (when (%control-code-p b) (setf (sbit table b) 1)))))

(defparameter +text-escape-octets+ (%escape-octet-table '())
  "The bytes that may start what text content escapes (%ESCAPE-SCAN-P;
   %ESCAPE-OCTET-TABLE). internal record of 2026-11-30 R10.")

(defparameter +attribute-escape-octets+
  (%escape-octet-table (list +byte-quot+ +byte-tab+ +byte-lf+))
  "The bytes that may start what an attribute value escapes: text's, and
   \" TAB LF (%ESCAPE-SCAN-P). internal record of 2026-11-30 R10.")

(declaim (inline %unclean-word-p))

(defun %unclean-word-p (w)
  "Might one of the eight octets of the word W be marked in an escape table?
   NIL only when none of them is, in either table: none is past ASCII, below
   space, #x7F, & or \" (one octet apart, by bit 2), or < or > (by bit 1).
   True of some words that hold none, a TAB's or a LF's in text: the caller
   then asks the table. The tests are the word-at-a-time ones: an octet of X
   is zero, or below N, when the subtraction borrows into its high bit."
  (declare (type (unsigned-byte 64) w))
  (flet ((zero-octet (x)
           (declare (type (unsigned-byte 64) x))
           (logand (ldb (byte 64 0) (- x #x0101010101010101)) (lognot x))))
    (declare (inline zero-octet))
    (logtest #x8080808080808080
             (logior w
                     (ldb (byte 64 0) (+ (logand w #x7F7F7F7F7F7F7F7F) #x0101010101010101))
                     (logand (ldb (byte 64 0) (- w #x2020202020202020)) (lognot w))
                     (zero-octet (logxor (logior w #x0404040404040404) #x2626262626262626))
                     (zero-octet (logxor (logior w #x0202020202020202) #x3E3E3E3E3E3E3E3E))))))

(defun %escape-position (v s e table)
  "The first index in [S, E) of the octets V where TABLE's escape context
   must escape something, or NIL: a word of eight octets at a time past those
   that hold nothing to ask about (%UNCLEAN-WORD-P), an octet at a time off
   TABLE through the others and through the ends that are not whole words,
   #xC2 and #xE2 decided by %C1-PAIR-P and %LS-TRIPLE-P. Words are read at
   their own alignment in V, so no read leaves it."
  (declare (type octets v) (type (and fixnum unsigned-byte) s e) (type simple-bit-vector table)
           (optimize speed))
  (let ((k s))
    (declare (type (and fixnum unsigned-byte) k))
    (loop
      (when (and (zerop (logand k 7)) (<= (+ k 8) e))
        (let ((w (ash k -3)) (last (ash e -3)))
          (declare (type (and fixnum unsigned-byte) w last))
          (loop while (and (< w last) (not (%unclean-word-p (host:%vector-raw-bits v w))))
                do (incf w))
          (setf k (ash w 3))))
      (when (>= k e) (return nil))
      ;; to the next word, or to E
      (loop with stop of-type fixnum = (min e (+ 8 (logandc2 k 7)))
            while (< k stop)
            do (let ((b (aref v k)))
                 (when (and (= 1 (sbit table b))
                            (case b
                              (#xC2 (%c1-pair-p v k e))
                              (#xE2 (%ls-triple-p v k e))
                              (t t)))
                   (return-from %escape-position k)))
               (incf k)))))

(defun %escape-scan-p (buffer off len table)
  "Does BUFFER[OFF, OFF+LEN) hold anything TABLE's escape context must
   escape — T or NIL — or :GENERIC when BUFFER has no octet vector behind it
   (%OCTET-DATA), for the caller's own loop. One bit read a byte, on the typed
   data vector: a byte TABLE marks is the answer, but for #xC2 and #xE2,
   which only lead the C1 and LINE SEPARATOR sequences %C1-PAIR-P and
   %LS-TRIPLE-P decide. The scans asked every byte seven to ten compares
   and two helpers on an untyped buffer (7a9f51ec5 added the control
   test): 30% to 80% of a serialise (internal record of 2026-11-30 R10; escaping by a table a
   context, as internal record of 2026-11-29's functional description, section 8, has it).
   A slice of 24 octets or more goes by words (%ESCAPE-POSITION): the scan
   was still 21% of serialising a result that is mostly text (internal record of 2026-12-02 R3).
   A shorter one, most of them, costs less read here."
  (declare (type simple-bit-vector table) (type (and fixnum unsigned-byte) off len))
  (let ((v (%octet-data buffer)) (e (+ off len)))
    (declare (type (and fixnum unsigned-byte) e))
    ;; a slice past the vector's end is the caller's loop's to refuse, so the
    ;; one below reads without asking again
    (cond ((or (null v) (> e (length v)) (/= 256 (length table))) :generic)
          ((< len 24)
           (loop for k of-type (and fixnum unsigned-byte) from off below e
                 for b of-type (unsigned-byte 8) = (locally (declare (optimize speed (safety 0))) (aref v k))
                 thereis (and (= 1 (locally (declare (optimize speed (safety 0))) (sbit table b)))
                              (case b
                                (#xC2 (%c1-pair-p v k e))
                                (#xE2 (%ls-triple-p v k e))
                                (t t)))))
          (t (and (%escape-position v off e table) t)))))

(defun %text-dirty-p (buffer off len)
  "Does this slice contain anything text content must escape? CR and LINE
   SEPARATOR among them: Serialization 3.1 §7.1, `CR, NEL and LINE
   SEPARATOR characters in text nodes MUST be output respectively as
   \"&#xD;\", \"&#x85;\", and \"&#x2028;\", or their equivalents' (NEL is
   %C1-PAIR-P's). Written raw until 2026-10-09 (K1; QT3 Serialization-json-55).
   Read off +TEXT-ESCAPE-OCTETS+ by %ESCAPE-SCAN-P (internal record of 2026-11-30 R10); the
   loop below is the answer for a buffer that is not an octet vector."
  (let ((answer (%escape-scan-p buffer off len +text-escape-octets+)))
    (unless (eq answer :generic)
      (return-from %text-dirty-p answer)))
  (loop with end = (+ off len)
        for k of-type fixnum from off below end
        for b = (aref buffer k)
        thereis (or (= b +byte-amp+) (= b +byte-lt+) (= b +byte-gt+) (= b +byte-cr+)
                    (%c1-pair-p buffer k end) (%ls-triple-p buffer k end)
                    (%control-code-p b))))

(defun %attr-dirty-p (buffer off len)
  "Does this slice contain anything an attribute value must escape? Read
   off +ATTRIBUTE-ESCAPE-OCTETS+ by %ESCAPE-SCAN-P (internal record of 2026-11-30 R10); the
   loop is the answer for a buffer that is not an octet vector."
  (let ((answer (%escape-scan-p buffer off len +attribute-escape-octets+)))
    (unless (eq answer :generic)
      (return-from %attr-dirty-p answer)))
  (loop with end = (+ off len)
        for k of-type fixnum from off below end
        for b = (aref buffer k)
        thereis (or (= b +byte-amp+) (= b +byte-lt+) (= b +byte-gt+)
                    (= b +byte-quot+) (= b +byte-tab+)
                    (= b +byte-lf+) (= b +byte-cr+)
                    (%c1-pair-p buffer k end) (%ls-triple-p buffer k end)
                    (%control-code-p b))))

(defun %put-slice-c14n (out buffer off len attributep)
  "Canonical XML 1.0 escaping, which is NOT the ordinary escaping.

   Text: `&`, `<`, `>`, and CR as `&#xD;`. Attribute values: `&`, `<`,
   `\"`, and tab / LF / CR as `&#x9;` / `&#xA;` / `&#xD;` — HEX
   character references, where the plain serialiser above emits
   decimal. `>` is NOT escaped in an attribute value, and `'` is never
   escaped. These differences are the reason canonical output cannot
   reuse the plain path's table."
  (loop for k of-type fixnum from off below (+ off len)
        for b = (aref buffer k)
        do (cond ((= b +byte-amp+) (%put-latin out "&amp;"))
                 ((= b +byte-lt+) (%put-latin out "&lt;"))
                 ((and (not attributep) (= b +byte-gt+)) (%put-latin out "&gt;"))
                 ((and attributep (= b +byte-quot+)) (%put-latin out "&quot;"))
                 ((and attributep (= b +byte-tab+)) (%put-latin out "&#x9;"))
                 ((and attributep (= b +byte-lf+)) (%put-latin out "&#xA;"))
                 ((= b +byte-cr+) (%put-latin out "&#xD;"))
                 (t (%put out b)))))

(defun %plain-run-end (buffer k end attributep)
  "Where the run of BUFFER's octets from K on that need no escape ends: END,
   or the next octet to escape in an attribute value (ATTRIBUTEP) or in text.
   The octet at K is not one. K + 1 for a buffer with no octet vector behind
   it, which is then written an octet at a time."
  (declare (type (and fixnum unsigned-byte) k end))
  (let ((v (%octet-data buffer)))
    (if v
        (or (%escape-position v (1+ k) end (if attributep +attribute-escape-octets+ +text-escape-octets+))
            end)
        (1+ k))))

(defun %put-slice (out buffer off len dirty-p attributep)
  "Append the slice, escaping only if it needs it.

   The clean path is a single copy (%BLIT) — no per-byte dispatch, no
   string, no decode. That is the whole point of the file."
  (cond
    ((zerop len))
    ((not dirty-p) (%blit out buffer off len))
    (t
     (loop with end = (+ off len)
           with k of-type fixnum = off
           while (< k end)
           do (let ((b (aref buffer k)))
                (cond ((= b +byte-amp+) (%put-latin out "&amp;"))
                      ((= b +byte-lt+) (%put-latin out "&lt;"))
                      ((= b +byte-gt+) (%put-latin out "&gt;"))
                      ;; `"' as a CHARACTER reference, like tab/LF/CR beside
                      ;; it: Serialization 3.1 leaves the form open, and
                      ;; XSLT30TS output-0102c/0103c accept only &#34; or
                      ;; &#x22; (2026-09-29; no catalog assertion needs
                      ;; &quot;). Canonical XML keeps &quot; (%PUT-SLICE-C14N).
                      ((and attributep (= b +byte-quot+)) (%put-latin out "&#34;"))
                      ((and attributep (= b +byte-tab+)) (%put-latin out "&#9;"))
                      ((and attributep (= b +byte-lf+)) (%put-latin out "&#10;"))
                      ;; CR in text as well as in an attribute value (Serialization 3.1 §7.1,
                      ;; %TEXT-DIRTY-P), and LINE SEPARATOR in both
                      ((= b +byte-cr+) (%put-latin out "&#13;"))
                      ((%c1-pair-p buffer k end)
                       (%put-char-reference out (aref buffer (1+ k)))
                       (incf k))
                      ((%ls-triple-p buffer k end)
                       (%put-latin out "&#8232;")
                       (incf k 2))
                      ((%control-code-p b)
                       (%put-latin out (%control-reference-text b *output-xml-version*)))
                      ;; nothing to escape here: the run it begins, whole
                      (t (let ((run-end (%plain-run-end buffer k end attributep)))
                           (%blit out buffer k (- run-end k))
                           (setf k (1- run-end))))))
              (incf k)))))

(defun %pi-data-dirty-p (buffer off len)
  "Does this processing-instruction data slice contain the two-byte
   sequence `?>`? Constructing a PI whose content includes it must
   not reproduce it verbatim — the literal bytes would terminate the
   instruction early on output — so each occurrence is split with an
   inserted space (XSLT #creating-processing-instructions)."
  (loop for k of-type fixnum from off below (1- (+ off len))
        thereis (and (= (aref buffer k) +byte-question+)
                     (= (aref buffer (1+ k)) +byte-gt+))))

(defun %put-slice-pi (out buffer off len dirty-p)
  "Append a processing-instruction data slice. Unlike text or
   attribute content, PI data has NO character escaping of its own —
   `&` `<` `>` pass through raw — only a literal `?>` is special, and
   only because it would end the instruction; DIRTY-P (from
   %PI-DATA-DIRTY-P) says whether this slice has one."
  (cond
    ((zerop len))
    ((not dirty-p) (%blit out buffer off len))
    (t
     (loop for k of-type fixnum from off below (+ off len)
           for b = (aref buffer k)
           do (%put out b)
              (when (and (= b +byte-question+)
                         (< (1+ k) (+ off len))
                         (= (aref buffer (1+ k)) +byte-gt+))
                (%put out 32))))))

;;; ------------------------------------------------------------------
;;; Character maps
;;;
;;; The one output-spec feature that kept the fxml proxy serialiser
;;; alive after everything else had moved (docs/serialiser-scope.md).
;;; A map is keyed by CHARACTER — the spec's own examples map € and
;;; U+00A0 — so this cannot be a byte lookup over the UTF-8 slice; the
;;; slice must be decoded. Two things keep that off the fast path:
;;;
;;;   1. %MAP-MIGHT-APPLY-P: a byte scan against the LEAD-byte set of
;;;      the map's keys, done alongside the escape scan. A slice with no
;;;      lead byte of any mapped character is emitted exactly as before.
;;;   2. Only when it might apply is the slice decoded, walked by
;;;      character, and re-encoded — the same cost shape as the dirty
;;;      escape path.
;;;
;;; ▶ Replacements are emitted RAW. The spec (Serialization 3.1 §11)
;;; says a mapped character's replacement string is output as-is, NOT
;;; subject to escaping — that is the whole point of a character map,
;;; which exists to let a stylesheet emit markup-ish text the escaper
;;; would otherwise mangle. The proxy-chain implementation this
;;; replaces admitted in its own header that it got this wrong ("we
;;; pass replacement strings through as normal characters, accepting
;;; that they'll be re-escaped"). This one does not.

(defun %map-lead-bytes (table)
  "A 256-element bit-vector: 1 at each UTF-8 lead byte of a key in
   TABLE. NIL for an empty table."
  (when (and table (plusp (hash-table-count table)))
    (let ((bits (make-array 256 :element-type 'bit :initial-element 0)))
      (maphash (lambda (ch v)
                 (declare (ignore v))
                 (let ((oct (cl-xml-vocabularies/text:encode-string (string ch))))
                   (setf (sbit bits (aref oct 0)) 1)))
               table)
      bits)))

(declaim (inline %map-might-apply-p))
(defun %map-might-apply-p (lead-bytes buffer off len)
  (and lead-bytes
       (loop for k of-type fixnum from off below (+ off len)
             thereis (= 1 (sbit lead-bytes (aref buffer k))))))

(defun %check-replacement-repertoire (replacement repertoire)
  "Serialization 3.1 §11: `A serialization error [err:SERE0008] occurs
   if character mapping causes the output of a string containing a
   character that cannot be represented in the encoding' — a
   replacement is raw, so a reference cannot stand in."
  (when repertoire
    (loop for c across replacement
          when (and (>= (char-code c) 128) (not (funcall repertoire (char-code c))))
            do (error "err:SERE0008 — a character map replacement contains U+~4,'0X, which the output encoding cannot represent"
                      (char-code c)))))

(defun %put-text-string (out string repertoire)
  "STRING for the text output method: no markup, no escaping; a
   character outside REPERTOIRE is [err:SERE0008] (Serialization 3.1
   §8.1.3)."
  (when repertoire
    (loop for c across string
          when (and (>= (char-code c) 128) (not (funcall repertoire (char-code c))))
            do (error "err:SERE0008 — the text output method cannot represent U+~4,'0X in the output encoding"
                      (char-code c))))
  (%put-utf8 out string))

(defun %ask-character-map (text table)
  "Ask the host's ledger (METER-ASK) for the characters character map TABLE's
   replacements expand TEXT to, 4 bytes each, before any is written: a map
   may replace one character by many, so the output a serialization's own
   bound sees (6 characters for each of its input's) is not this one's
   (internal record of 2026-12-17). With no ledger, one test. %PUT-MAPPED and %O-ESCAPED ask it."
  (meter-ask (* 4 (loop for c across text
                        for r = (gethash c table)
                        when r sum (length r)))
             "a character map"))

(defun %put-mapped (out text table attributep opts escape-p)
  "TEXT under character map TABLE, in Serialization 3.1 §11's order:
   `Character mapping is applied to the characters that actually
   appear … before any other serialization operations such as escaping
   or Unicode Normalization … If a character is mapped, then it is not
   subjected to XML or HTML escaping, nor to Unicode Normalization.'
   So the map is looked up on the ORIGINAL characters; each unmapped
   RUN between mapped characters is then normalized (OPTS' form),
   escaped (ESCAPE-P; not for the text method) and judged by the
   repertoire; a mapped character's replacement goes out raw, and a
   character of it the encoding cannot hold is SERE0008."
  (let ((repertoire (and opts (so-repertoire opts)))
        (form (and opts (so-normalization opts)))
        (start 0))
    (%ask-character-map text table)
    (flet ((flush (end)
             (when (< start end)
               (let ((run (subseq text start end)))
                 (when form (setf run (cl-xml-vocabularies/text:owned-normalize run form)))
                 (if escape-p
                     (%put-escaped-string out run attributep repertoire)
                     (%put-text-string out run repertoire))))))
      (loop for i from 0 below (length text)
            for r = (gethash (char text i) table)
            when r
              do (flush i)
                 (%check-replacement-repertoire r repertoire)
                 (%put-utf8 out r)                        ; RAW, by Serialization 3.1 §11
                 (setf start (1+ i)))
      (flush (length text)))))

(defun xml-attribute-value-text (value &optional table)
  "VALUE as the XML output method writes an attribute's value between
   its quotation marks: escaped as an attribute value
   (%PUT-ESCAPED-STRING), under the character map TABLE when there is
   one (%PUT-MAPPED). For a caller that writes an attribute with no
   element to hold it — Serialization 3.1 §10: `An attribute or
   namespace node is serialized as if it had a containing element
   node.'"
  (let ((out (%xml-out (max 16 (length value)))))
    (if table
        (%put-mapped out value table t nil t)
        (%put-escaped-string out value t nil))
    (cl-xml-vocabularies/text:decode-octets out)))

(defun %put-slice-mapped (out buffer off len table attributep &optional opts)
  "Emit the slice with TABLE's substitutions applied and everything
   else escaped as %PUT-SLICE would — run-wise since 2026-09-16
   (%PUT-MAPPED), so the normalization form and the encoding's
   repertoire apply to what is NOT mapped. Decodes the slice; called
   only when %MAP-MIGHT-APPLY-P said it might matter."
  (%put-mapped out (cl-xml-vocabularies/text:decode-octets buffer :start off :end (+ off len))
               table attributep opts t))

(defun %put-slice-mapped-text (out buffer off len table &optional opts)
  "TEXT method's own mapped emitter — NOT %PUT-SLICE-MAPPED, which
   also XML-escapes (&lt; &amp; ...). Text output (section 20.4) has
   NO markup and NO escaping at all; a character-map substitution
   applies over that same raw content, not instead of it. Sharing
   %PUT-SLICE-MAPPED here would silently start escaping < & > in text
   output the moment any character map was in force — a second, worse
   bug hiding behind the fix for the first. The same run-wise shape
   (%PUT-MAPPED, ESCAPE-P nil): unmapped runs normalized and judged."
  (%put-mapped out (cl-xml-vocabularies/text:decode-octets buffer :start off :end (+ off len))
               table nil opts nil))

(defun %piece-kind (node)
  "What NAV:NODE-TYPE answers for the piece node NODE, read off its record:
   the writers hold nothing but piece nodes, and asked the generic function
   three or four times a node (internal record of 2026-12-02 R6)."
  (svref #(:document :element :attribute :text :comment :processing-instruction)
         (aref (the octets (%octet-data (pd-kinds (pn-document node)))) (pn-live-index node))))

(defun %piece-children (node)
  "What NAV:CHILD-NODES answers for the piece node NODE, its two link columns
   read through their simple data vectors: a light document's are simple
   (PD-MAKE-LIGHT), a growing one's have a header (internal record of 2026-12-02 R6)."
  (flet ((data (column)
           (if (typep column 'record-index-simple)
               column
               (the record-index-simple (host:%array-data (the growing-vector column))))))
    (declare (inline data))
    (let* ((doc (pn-document node))
           (next (data (pd-next-siblings doc)))
           (out '()))
      (loop for c = (aref (data (pd-first-children doc)) (pn-live-index node)) then (aref next c)
            while (/= c -1)
            do (push (piece-node-at doc c) out))
      (nreverse out))))

(defun %piece-attributes (node)
  "What NAV:ATTRIBUTES answers for the piece node NODE, an element. A
   document that holds no type annotation (no column, no tree-wide element
   type) has every element xs:untyped, and *DEFAULT-ATTRIBUTE-MATERIALIZER*
   adds nothing to one; any other goes through the generic function and its
   :AROUND method (internal record of 2026-12-02 R6)."
  (let ((doc (pn-document node)))
    (if (or (pd-type-ids doc) (pd-element-type doc))
        (attributes node)
        (pn-attributes node))))

(defun %record-slice (pd index)
  "(values buffer off len) for a record's content."
  (let ((b (aref (pd-content-buffers pd) index)))
    (values (aref (pd-buffers pd) b)
            (aref (pd-content-offs pd) index)
            (aref (pd-content-lens pd) index))))

(defparameter +html5-normalized-namespaces+
  '("http://www.w3.org/1999/xhtml"
    "http://www.w3.org/2000/svg"
    "http://www.w3.org/1998/Math/MathML")
  "Serialization 3.1 §6, verbatim: `During prefix normalization, any
   element node in the instance of the data model that is to be
   serialized that is in one of the XHTML namespace, the SVG namespace
   or the MathML namespace has its name replaced by the local part of
   its name. Such an element node is given a default namespace node
   whose value is the element's namespace URI. Any namespace node for
   any of those three namespaces that was previously present on any
   element node in the instance of the data model is also removed,
   unless the prefix that that namespace node declared is used as the
   prefix on the name of an attribute on that element or an ancestor of
   that element.' Applied `If the value of the html-version
   serialization parameter is 5.0'.")

(defun %html5-normalized-uri-p (uri)
  (and uri (member uri +html5-normalized-namespaces+ :test #'string=) t))

(defun %element-name-octets (pd index cache opts)
  "The name to WRITE for the element record INDEX: its QName, or — under
   prefix normalization (Serialization 3.1 §6, OPTS) for an element in
   one of +HTML5-NORMALIZED-NAMESPACES+ — its local part alone. Cached
   per QNAME ID like %QNAME-OCTETS, under the id's negative for the
   normalized spelling."
  (multiple-value-bind (prefix local uri) (%qname-parts pd index)
    (if (and (so-prefix-normalization opts)
             (plusp (length prefix))
             (%html5-normalized-uri-p uri))
        (let ((key (- -1 (aref (pd-name-ids pd) index))))
          (or (gethash key cache)
              (setf (gethash key cache)
                    (cl-xml-vocabularies/text:encode-string local))))
        (%qname-octets pd index cache))))

(defun %qname-octets (pd index cache)
  "The record's serialised name — `prefix:local` or `local` — as
   octets, cached per QNAME ID.

   PD-QNAMES is already deduplicated to one entry per distinct name, so
   this encodes once per NAME rather than once per record. On a 3 MB
   WordprocessingML document that is hundreds of encodings instead of hundreds of
   thousands."
  (let ((id (aref (pd-name-ids pd) index)))
    (or (gethash id cache)
        (setf (gethash id cache)
              (let* ((name (aref (pd-qnames pd) id))
                     (prefix (first name))
                     (local (second name)))
                (cl-xml-vocabularies/text:encode-string
                 (if (plusp (length prefix))
                     (concatenate 'string prefix ":" local)
                     (or local ""))))))))

;;; ------------------------------------------------------------------
;;; The walk

(defun %qname-parts (pd index)
  "(values prefix local uri) for a record's name."
  (let ((name (aref (pd-qnames pd) (aref (pd-name-ids pd) index))))
    (values (or (first name) "") (or (second name) "") (or (third name) ""))))

;; Asked once an attribute by each writer, and by the canonical sort's
;; comparator more than once: inline, as the record reads they replaced were
;; (internal record of 2026-12-04 measured the canonical writer 1.06x with them called).
(declaim (inline %attribute-parts %attribute-octets))

(defun %attribute-parts (pd attribute)
  "(values prefix local uri) of ATTRIBUTE, one of the attributes an element's
   %PIECE-ATTRIBUTES answers: a record's, as %QNAME-PARTS reads it; or that of a
   DEFAULT-ATTRIBUTE-NODE, which is no record. A tree typed in place has its
   schema's defaults made at each reading of the attribute axis
   (*DEFAULT-ATTRIBUTE-MATERIALIZER*), and they are written as any attribute is:
   XDM 3.1 §6.2.4 Construction from a PSVI, `Default and fixed attributes
   provided by XML Schema processing are added to the [attributes] and are
   therefore included in the data model attributes of an element'. Its prefix
   is the one the materializer chose (XSD 1.1 Part 1 §3.4.5.1 Attribute Default
   Value), \"\" for none. Every attribute walker of this file asks this; until
   internal record of 2026-12-04 each asked PN-INDEX, and a TYPE-ERROR was the answer."
  (if (default-attribute-node-p attribute)
      (values (or (default-attribute-node-prefix attribute) "")
              (default-attribute-node-local attribute)
              (default-attribute-node-uri attribute))
      (%qname-parts pd (pn-index attribute))))

(defun %attribute-octets (pd attribute cache)
  "(values name buffer off len) of ATTRIBUTE as %EMIT-ATTRIBUTES writes it: the
   octets of its name, then its value as %RECORD-SLICE answers a record's. A
   record's are %QNAME-OCTETS' and %RECORD-SLICE's; a DEFAULT-ATTRIBUTE-NODE's,
   no record (%ATTRIBUTE-PARTS), are made from its QUALIFIED-NAME and its value,
   and each escaper of %EMIT-ATTRIBUTES then reads them as it reads a record's
   (internal record of 2026-12-04)."
  (if (default-attribute-node-p attribute)
      (let ((value (cl-xml-vocabularies/text:encode-string (default-attribute-node-value attribute))))
        (values (cl-xml-vocabularies/text:encode-string (qualified-name attribute))
                value 0 (length value)))
      (let ((i (pn-index attribute)))
        (multiple-value-bind (buffer off len) (%record-slice pd i)
          (values (%qname-octets pd i cache) buffer off len)))))

(defun %uri-attribute-p (pd attribute cache opts)
  "Is ATTRIBUTE's name one of the html families' URI attributes
   (escape-uri-attributes)? A record's is looked up once a name
   (%HTML-NAME-CLASS-P); a DEFAULT-ATTRIBUTE-NODE's, no record, by its local
   name (internal record of 2026-12-04)."
  (if (default-attribute-node-p attribute)
      (%html-uri-attribute-p (default-attribute-node-local attribute))
      (%html-name-class-p :uri-attribute pd (pn-index attribute) cache opts)))

(defun %in-scope-p (scope prefix uri)
  (let ((hit (assoc prefix scope :test #'string=)))
    (and hit (string= (cdr hit) uri))))

(defun %emit-binding (out prefix uri &optional canonical)
  "Write the namespace declaration of PREFIX (\"\" for the default) to URI.

   The URI is an attribute value and is ESCAPED as one, by the escaper of
   its path: CANONICAL's %PUT-SLICE-C14N — Canonical XML 1.1 §2.3,
   `Namespace Nodes- ... process the namespace node N in the same way as
   an attribute node', and for those `The string value of the node is
   modified by replacing all ampersands (&) with &amp;, all open angle
   brackets (<) with &lt;, all quotation mark characters with &quot;, and
   the whitespace characters #x9, #xA, and #xD, with character
   references' — which is how the event canonicalizer already writes a
   namespace node (%C14N-ESCAPE); else the plain serializer's attribute escaping
   (%PUT-SLICE). Written raw until 2026-10-17 (X41e): `xmlns:a=\"u&v\"'
   was not well-formed, and the two canonicalizers disagreed on it. A URI
   with nothing to escape — every one so far measured — is written as
   before, with no octet copy."
  (if (plusp (length prefix))
      (progn (%put-latin out " xmlns:") (%put-utf8 out prefix))
      (%put-latin out " xmlns"))
  (%put-latin out "=\"")
  (if (notany (lambda (c)
                (let ((k (char-code c)))
                  (or (< k 32) (<= 127 k 159) (= k #x2028)
                      (char= c #\&) (char= c #\<) (char= c #\>) (char= c #\"))))
              uri)
      (%put-utf8 out uri)
      (let ((octets (cl-xml-vocabularies/text:encode-string uri)))
        (if canonical
            (%put-slice-c14n out octets 0 (length octets) t)
            (%put-slice out octets 0 (length octets) t t))))
  (%put-latin out "\""))

(defun %element-binding (prefix uri opts)
  "(values PREFIX URI), the binding an element written with PREFIX in URI must have
   in scope: under prefix normalization (Serialization 3.1 §6) an
   element of the three namespaces is written unprefixed and needs the
   DEFAULT namespace bound to its URI."
  (if (and (so-prefix-normalization opts) (%html5-normalized-uri-p uri))
      (values "" uri)
      (values prefix uri)))

(defun %normalized-declaration-p (binding opts)
  "Is BINDING, a recorded (prefix . uri) declaration, one prefix
   normalization removes — a declaration of the XHTML, SVG or MathML
   namespace (Serialization 3.1 §6)?"
  (and (so-prefix-normalization opts)
       (%html5-normalized-uri-p (or (cdr binding) ""))))

(defun sort-declarations-by-prefix (declarations)
  "DECLARATIONS — a list of (PREFIX . URI), in the order found, that the
   caller owns — in the order every writer of an element's namespace
   declarations writes them: stably SORTED BY PREFIX under STRING<, the
   default namespace (\"\"), or its undeclaration, first. THE ONE
   ORDERING PREDICATE of the three writers (internal record of 2026-11-20, decision of 2026-11-20): the
   pieces sink (%EMIT-SORTED-BINDINGS), the tree sink
   (STP-ELEMENT-DECLARATIONS) and the octet sink
   (%O-WRITE-HELD-DECLARATIONS), so one stylesheet's start tag is one byte
   string whichever writes it, and SaxonC-HE 12.9's (internal record of 2026-11-19, decisions
   656 and 659). Declarations are a set (XDM 3.1 §6.2.3; Namespaces in XML
   1.0 §3: attribute order is not significant), so the order is the
   engine's to choose. Destructive, as SORT is; a list of one is answered
   as it is."
  (if (cdr declarations)
      (stable-sort declarations #'string< :key #'car)
      declarations))

(defun %emit-sorted-bindings (out pending)
  "Write PENDING — the (prefix . uri) declarations one start tag needs,
   the last found first — SORTED BY PREFIX, the default namespace (\"\")
   first: internal record of 2026-11-20, decision of 2026-11-20. The order found is the stylesheet
   backend's reader order (internal record of 2026-11-19: cxml-stp and the scaffold answer one
   element's declarations in opposite orders), so writing it made one
   stylesheet's bytes depend on what parsed it; sorted, they are a function
   of its text, and are SaxonC-HE 12.9's. The order is
   SORT-DECLARATIONS-BY-PREFIX's, the one the tree and octet sinks write
   too (internal record of 2026-11-20). One declaration — the common start tag — is written
   with no sort and no copy."
  (dolist (binding (sort-declarations-by-prefix (if (cdr pending) (reverse pending) pending)))
    (%emit-binding out (car binding) (cdr binding))))

;; asked twice an element, of a table nearly always empty
(declaim (inline %scope-broken-p))

(defun %scope-broken-p (pd index)
  "Is the element at INDEX at a break in its tree's namespace inheritance: its
   parent keeps bindings from its children, or it is a scope root itself (the
   marks of PD-NON-INHERITING)? Elsewhere an element without a declaration of
   its own has its parent's default in the tree as in the text."
  (let ((marks (pd-non-inheriting pd)))
    (and (plusp (hash-table-count marks))
         (or (gethash (aref (pd-parents pd) index) marks)
             (member (gethash index marks) '(:root :local-root)))
         t)))

(defun %tree-default (pd index)
  "The default namespace the tree gives the element at INDEX, or \"\"."
  (or (cdr (assoc "" (in-scope-namespace-bindings (piece-node-at pd index)) :test #'string=))
      ""))

(defun %tree-default-withheld-p (pd index)
  "Is the element at INDEX at a break in the tree's inheritance
   (%SCOPE-BROKEN-P) and without a default namespace there?"
  (and (%scope-broken-p pd index) (string= (%tree-default pd index) "")))

(defun %settled-bindings-key (pd index attribute-nodes opts)
  "The key under which %EMIT-BINDINGS-UNLESS-SETTLED notes, in the serialisation's cache,
   the output scope in which the element at INDEX had nothing to declare; or
   NIL when that depends on more than its name and the scope. The name
   decides it alone when the element has no recorded declaration, no prefixed
   attribute, is at no break in the tree's inheritance (%SCOPE-BROKEN-P), and is
   not under undeclare-prefixes, which compares the scope
   with each element's own bindings. The key is the name's id above every key
   %QNAME-OCTETS and %ELEMENT-NAME-OCTETS use (internal record of 2026-12-02 R7)."
  (and (not (so-undeclare-prefixes opts))
       (not (%scope-broken-p pd index))
       (null (gethash index (pd-ns-declarations pd)))
       (loop for a in attribute-nodes never (plusp (length (%attribute-parts pd a))))
       (+ (ash 1 40) (aref (pd-name-ids pd) index))))

(defun %emit-bindings (out pd index attribute-nodes scope cache &optional (opts (make-ser-opts)))
  "Emit the namespace declarations this element needs, and return the
   scope its children inherit.

   TWO JOBS, and the first cut did neither. It re-emitted every
   RECORDED declaration at every element, which on the 3 MB benchmark document is
   ~30 namespaces restated on ~88,000 elements — 209 MB of output for
   a 3.3 MB document. And it emitted ONLY recorded declarations, so an
   element whose own prefix was bound by an ancestor STP had
   synthesised for it came out with an undeclared prefix: malformed.

   So: a declaration is emitted only when it is not already in scope,
   and a binding is required for every prefix actually USED — the
   element's own name and each prefixed attribute's — not merely those
   the builder happened to record. Unprefixed attributes need nothing:
   they are in no namespace, never the default one.

   The ORDER is not the order found: the declarations are gathered and
   written sorted by prefix (%EMIT-SORTED-BINDINGS; internal record of 2026-11-20), then any
   undeclarations undeclare-prefixes asks for."
  (let ((extended scope)
        ;; what this start tag declares, gathered and written SORTED BY
        ;; PREFIX once all three sources are in (%EMIT-SORTED-BINDINGS)
        (pending '()))
    (flet ((need (prefix uri)
             ;; ("" . "") is THE UNDECLARE, the one case a non-empty
             ;; URI cannot express: written only when a non-empty
             ;; default is in scope. An unprefixed element in no
             ;; namespace needs it (its own binding below) or it
             ;; re-parses into that default — octet-sink's
             ;; %SINK-START-ELEMENT has had this branch since
             ;; 2026-08-19, this writer since the rung-3 review
             ;; (2026-08-22). A RECORDED undeclaration needs it too: the
             ;; one a deep copy records on a prefixed element
             ;; (PB-WALK-COPY) is no name's need (namespace-0914,
             ;; 2026-10-05). Both now come through here.
             (if (plusp (length uri))
                 (unless (%in-scope-p extended prefix uri)
                   (let ((binding (cons prefix uri)))
                     (push binding pending)
                     (push binding extended)))
                 (let ((current (cdr (assoc "" extended :test #'string=))))
                   (when (and (zerop (length prefix)) current (plusp (length current))
                              ;; not over one this start tag declares: a
                              ;; normalized prefix's (Serialization 3.1 §6)
                              (not (assoc "" pending :test #'string=)))
                     (let ((binding (cons "" "")))
                       (push binding pending)
                       (push binding extended)))))))
      (multiple-value-bind (prefix local uri) (%qname-parts pd index)
        (declare (ignore local))
        ;; Prefix normalization (Serialization 3.1 §6 @prefix-normalization, html-version 5.0):
        ;; an XHTML / SVG / MathML element is written unprefixed, so the
        ;; binding it needs is the DEFAULT namespace, not its prefix.
        (multiple-value-bind (prefix uri) (%element-binding prefix uri opts)
          (need prefix uri)))
      ;; The recorded declarations, with a memo keyed by IDENTITY. A
      ;; copy from a scaffold records ONE shared list object on every
      ;; element under a declaring ancestor (PB-DECLARE-NAMESPACES),
      ;; and SCOPE lists are persistent — pushed onto, never mutated —
      ;; so if this exact list under this exact scope contributed
      ;; nothing last time, it contributes nothing now. That turns
      ;; ~30 ASSOC/STRING= probes per element into one EQ pair; before
      ;; it, this loop was 23% of an identity transform of the benchmark document.
      (let ((declared (gethash index (pd-ns-declarations pd))))
        (when declared
          (let ((memo (gethash :bindings-memo cache)))
            (unless (and memo (eq (car memo) declared) (eq (cdr memo) extended))
              (let ((before extended))
                (dolist (binding declared)
                  ;; …and a recorded declaration OF one of the three
                  ;; namespaces is removed (Serialization 3.1 §6 @redundant-binding-removed); an attribute that uses
                  ;; the prefix brings it back in the loop below.
                  (unless (%normalized-declaration-p binding opts)
                    (need (or (car binding) "") (or (cdr binding) ""))))
                (when (eq extended before)
                  (setf (gethash :bindings-memo cache) (cons declared before))))))))
      ;; Each prefixed attribute's binding, and what the TREE gives the
      ;; element that the text does not (%TREE-BINDINGS-UNWRITTEN;
      ;; internal record of 2026-12-02) — NEED keeps either from being written twice.
      (dolist (binding (nconc (%attribute-bindings pd attribute-nodes)
                              (%tree-bindings-unwritten pd index extended opts)))
        (need (car binding) (cdr binding)))
      (%emit-sorted-bindings out pending))
    (if (so-undeclare-prefixes opts)
        (%emit-undeclarations out pd index extended attribute-nodes)
        extended)))

(defun %emit-bindings-unless-settled (out pd index attribute-nodes scope cache opts)
  "%EMIT-BINDINGS, not asked again for an element whose name an earlier one
   had UNDER THIS VERY SCOPE with nothing to declare: nor has this one
   (%SETTLED-BINDINGS-KEY says when the name and the scope decide it). Scopes
   are persistent, so identity is equality here, as for %EMIT-BINDINGS' memo
   of the recorded declarations. Not noted where the scope holds the default
   namespace undeclared: there the TREE may give an element a default its name
   does not say (%TREE-BINDINGS-UNWRITTEN). internal record of 2026-12-02 R7."
  (let ((settled (%settled-bindings-key pd index attribute-nodes opts)))
    (if (and settled (eq scope (gethash settled cache)))
        scope
        (let ((extended (%emit-bindings out pd index attribute-nodes scope cache opts)))
          (when (and settled (eq extended scope) (not (%scope-default-undeclared-p scope)))
            (setf (gethash settled cache) scope))
          extended))))

(defun %attribute-bindings (pd attribute-nodes)
  "The (prefix . uri) binding each PREFIXED attribute of ATTRIBUTE-NODES
   needs, in order. Unprefixed attributes need nothing: they are in no
   namespace, never the default one. Out of %EMIT-BINDINGS, which the
   tree's bindings (internal record of 2026-12-02) took past the complexity ratchet."
  (let ((out '()))
    (dolist (attribute attribute-nodes (nreverse out))
      (multiple-value-bind (prefix local uri) (%attribute-parts pd attribute)
        (declare (ignore local))
        (when (plusp (length prefix)) (push (cons prefix uri) out))))))

(defun %scope-default-undeclared-p (scope)
  "Does SCOPE, the output scope %EMIT-BINDINGS extends (nearest first),
   hold the default namespace as an undeclaration (xmlns=\"\")?"
  (dolist (b scope nil)
    (when (zerop (length (car b)))
      (return (zerop (length (cdr b)))))))

(defun %tree-bindings-unwritten (pd index scope opts)
  "The in-scope namespaces of the element at INDEX that the TREE gives it
   and the text written so far does not — the declaration decided against
   the element's own in-scope namespaces, not only the inherited
   serialization context (internal record of 2026-12-02, decision of 2026-11-29). Serialization 3.1 §5:
   `The result of serialization MUST be such that the reconstructed tree is
   the same as the result tree', the one namespace difference permitted
   being additional nodes where a prefix was not undeclared (Serialization
   3.1 §5.1.8).
   %EMIT-BINDINGS declares a name's, an attribute's and a RECORDED binding;
   a piece tree derives the rest from the element's ancestors, so the text
   carries them by inheritance — except past an element whose text
   undeclared one, or past one that keeps its own to itself. Such cases, each
   read only when it can arise: the DEFAULT, when SCOPE holds it undeclared (a
   no-namespace ancestor wrote xmlns=\"\", and XQuery 3.1 §3.9.1.3 has a
   no-preserve copy inherit the constructed element's past it) or when the
   element is at a break in the tree's inheritance (%SCOPE-BROKEN-P), where it
   may be one to declare or, having none, one to undeclare — XSLT 3.0 §11.1.3,
   XSLT 3.0 §11.2 and XSLT 3.0 §11.9.1 foresee it for
   inherit-namespaces=\"no\": `This may result
   in namespace undeclarations (such as xmlns=\"\" …) appearing on the child
   elements'; until internal record of 2026-12-04 none was written and the text gave the child
   what the tree withheld — and under undeclare-prefixes every binding (the
   text undeclares what an element lacks, and a descendant may hold it again).
   An undeclared default is (\"\" . \"\"), and under undeclare-prefixes an
   element at such a break that lists none is written so too, which %EMIT-UNDECLARATIONS leaves
   to this: until internal record of 2026-12-05 the text of an XQuery no-inherit copy without a
   default had its parent's there, and not in XML 1.0. The XML binding is
   never written (Namespaces in XML 1.0 §3), nor one prefix normalization
   removes (Serialization 3.1 §6, %NORMALIZED-DECLARATION-P)."
  (remove-if
   (lambda (b) (%normalized-declaration-p b opts))
   (cond
     ((so-undeclare-prefixes opts)
      (let ((own (in-scope-namespace-bindings (piece-node-at pd index))))
        (nconc (remove-if (lambda (b) (or (string= (car b) "xml") (%in-scope-p scope (car b) (cdr b))))
                          own)
               ;; …and the default namespace it has not, XML 1.0's xmlns=""
               (when (and (%scope-broken-p pd index) (not (assoc "" own :test #'string=)))
                 (list (cons "" ""))))))
     ((or (%scope-default-undeclared-p scope) (%scope-broken-p pd index))
      (list (cons "" (%tree-default pd index)))))))

(defun %emit-undeclarations (out pd index scope attribute-nodes)
  "Under undeclare-prefixes (Serialization 3.1 §5.1.8; the 1.0 case is
   SEPM0010 before serialization starts): `For the undeclaring prefix of
   the child element node, if the undeclare-prefixes parameter has one of
   the values yes, true or 1, the output method is XML or XHTML, and the
   version parameter value is greater than 1.0, the serializer MUST
   undeclare its namespace.' A prefix the output SCOPE binds that the
   element at INDEX does not have among its in-scope namespaces is written
   xmlns:p=\"\". Returns SCOPE extended with each undeclaration. The
   element's own bindings are its in-scope namespaces and those its
   ATTRIBUTE-NODES' prefixes need: a default a schema gives in a namespace
   bound to no prefix has one namespace fixup invents, which XSD 1.1 Part 1
   §3.4.5.1 Attribute Default Value adds to the element's [in-scope
   namespaces] and its piece record does not hold (internal record of 2026-12-04)."
  (let ((own (append (in-scope-namespace-bindings (piece-node-at pd index))
                     (%attribute-bindings pd attribute-nodes)))
        (seen '()))
    (dolist (binding scope scope)
      (let ((prefix (car binding)))
        ;; `xml' is bound by XML itself and never declared or undeclared
        (unless (or (zerop (length prefix)) (string= prefix "xml")
                    (member prefix seen :test #'string=))
          (push prefix seen)
          (when (and (plusp (length (cdr binding)))
                     (not (assoc prefix own :test #'string=)))
            (%emit-binding out prefix "")
            (push (cons prefix "") scope)))))))

(defun %emit-attributes (out pd attribute-nodes cache
                         &optional canonical element-local (method :xml)
                                   (opts (make-ser-opts)))
  (dolist (attribute attribute-nodes)
    ;; a record's octets, or those of an attribute a schema gives by default,
    ;; which is none (%ATTRIBUTE-OCTETS; internal record of 2026-12-04)
    (multiple-value-bind (name buffer off len) (%attribute-octets pd attribute cache)
      (%put out 32)                     ; space
      (%put-octets out name)
      (let* ((attr-local (and (not canonical)
                              (nth-value 1 (%attribute-parts pd attribute))))
             ;; The value first: almost none is its attribute's own name,
             ;; and the name's look-up among the boolean attributes was an
             ;; eighth of prettyprint's serialisation (internal record of 2026-12-02 R4).
             (minimise (and attr-local
                            (eq method :html)
                            (%slice-equals-ascii-ci buffer off len
                                                    attr-local)
                            (%html-boolean-attribute-p element-local
                                                       attr-local method)))
             (uri-attr (and (so-escape-uri-attributes opts)
                            (member method '(:html :xhtml))
                            (%uri-attribute-p pd attribute cache opts))))
        ;; The minimised form is the WHOLE attribute: no `=`, no
        ;; quotes, nothing to escape.
        (unless minimise
          (%put-latin out "=\"")
          (cond
            (canonical (%put-slice-c14n out buffer off len t))
            ;; Serialization 3.1 §7.4.12 / Serialization 3.1 §6.1.13: a URI attribute's
            ;; non-ASCII characters percent-encoded (escape-uri-attributes).
            ((and uri-attr (%slice-wants-uri-escape-p buffer off len))
             (let ((v (%uri-escape-octets buffer off len)))
               (%put-slice out v 0 (length v) t t)))
            ;; Serialization 3.1 §11: character mapping is not applied
            ;; `to characters in attribute values that are subject to
            ;; URI escaping' (character-map-009).
            ((and (not uri-attr)
                  (%map-might-apply-p (so-map-lead-bytes opts) buffer off len))
             (%put-slice-mapped out buffer off len (so-character-map opts) t opts))
            ((and (or (so-repertoire opts) (so-normalization opts))
                  (%slice-has-high-byte-p buffer off len))
             (%put-slice-refs out buffer off len t opts))
            ;; Serialization 3.1 §7.2 (and 4.0's): `The HTML output method
            ;; MUST NOT escape a & character occurring in an attribute value
            ;; immediately followed by a { character' (QT3 html-11)
            ;; an attribute of an element inside script or style: `MUST NOT
            ;; perform escaping … for any attribute of an element node
            ;; descendant' (Serialization 3.1 §7.1; SO-INSIDE-RAW)
            ((so-inside-raw opts) (%put-slice out buffer off len nil t))
            ((and (eq method :html) (%slice-amp-brace-p buffer off len))
             (%put-slice-html-attribute out buffer off len))
            (t (%put-slice out buffer off len
                           (%attr-dirty-p buffer off len) t)))
          (%put-latin out "\""))))))

(defun %slice-amp-brace-p (buffer off len)
  "Does the slice hold `&' immediately followed by `{'?"
  (loop for k from off below (1- (+ off len))
        thereis (and (= (aref buffer k) +byte-amp+) (= (aref buffer (1+ k)) 123))))

(defun %put-slice-html-attribute (out buffer off len)
  "An HTML-method attribute value: escaped as any attribute value
   (%PUT-SLICE), except that an `&' immediately followed by `{' is written
   as it is — Serialization 3.1 §7.2: `The HTML output method MUST NOT
   escape a & character occurring in an attribute value immediately
   followed by a { character'."
  (let ((start off) (end (+ off len)))
    (loop for k from off below (1- end)
          when (and (= (aref buffer k) +byte-amp+) (= (aref buffer (1+ k)) 123))
            do (%put-slice out buffer start (- k start) (%attr-dirty-p buffer start (- k start)) t)
               (%put out +byte-amp+)
               (setf start (1+ k)))
    (%put-slice out buffer start (- end start) (%attr-dirty-p buffer start (- end start)) t)))

(defun %sort-attributes (pd attribute-nodes)
  "C14N 1.0: attributes sorted with namespace URI as primary key and
   local name as secondary. Note this puts NO-NAMESPACE attributes
   first, since the empty URI sorts least — not the order a reader
   expects, and exactly why the rule has to be written down."
  (sort (copy-list attribute-nodes)
        (lambda (a b)
          (multiple-value-bind (pa la ua) (%attribute-parts pd a)
            (declare (ignore pa))
            (multiple-value-bind (pb lb ub) (%attribute-parts pd b)
              (declare (ignore pb))
              (or (string< ua ub)
                  (and (string= ua ub) (string< la lb))))))))

(defun %emit-bindings-c14n (out pd index attribute-nodes scope)
  "C14N 1.0 namespace rendering: declarations come BEFORE attributes,
   sorted by prefix with the default namespace least, and one already
   in scope with the same value is omitted.

   The plain path emits declarations in whatever order it meets them;
   canonical form exists precisely so that choice stops mattering.

   And the one declaration that binds nothing: Canonical XML 1.1 §2.3
   (Namespace Axis), `generate a space followed by xmlns=\"\" if and only
   if the following conditions are met: the element E that owns the axis
   is in the node-set The nearest ancestor element of E in the node-set
   has a default namespace node in the node-set' — an element whose
   default namespace is empty under an ancestor that rendered a non-empty
   one (QT4 serialize-xml-canonical-3's e8; X40a-5, 2026-10-16)."
  (let ((needed '()) (extended scope)
        ;; what the tree withholds no declaration says
        (default-empty (%tree-default-withheld-p pd index)))
    (flet ((want (prefix uri)
             (when (and (plusp (length uri))
                        (not (%in-scope-p extended prefix uri))
                        (not (assoc prefix needed :test #'string=)))
               (push (cons prefix uri) needed))))
      (multiple-value-bind (prefix local uri) (%qname-parts pd index)
        (declare (ignore local))
        (when (and (zerop (length prefix)) (zerop (length uri))) (setf default-empty t))
        (want prefix uri))
      (dolist (binding (gethash index (pd-ns-declarations pd)))
        (when (and (zerop (length (or (car binding) ""))) (zerop (length (or (cdr binding) ""))))
          (setf default-empty t))
        (want (or (car binding) "") (or (cdr binding) "")))
      (dolist (attribute attribute-nodes)
        (multiple-value-bind (prefix local uri) (%attribute-parts pd attribute)
          (declare (ignore local))
          (when (plusp (length prefix)) (want prefix uri)))))
    (when (and default-empty
               (plusp (length (or (cdr (assoc "" extended :test #'string=)) ""))))
      (%emit-binding out "" "")
      (push (cons "" "") extended))
    (dolist (binding (sort needed #'string< :key #'car))
      (%emit-binding out (car binding) (cdr binding) t)
      (push binding extended))
    extended))

;;; ------------------------------------------------------------------
;;; Serialisation options (TIER 2)
;;;
;;; A STRUCT rather than more &optional args: %EMIT-RECORD already
;;; threaded two positional flags and this adds three more, at which
;;; point call sites stop being readable.
;;;
;;; PLAIN KEYWORDS, NOT AN XSLT-OUTPUT-SPEC, and that is a layering
;;; decision rather than a style one. XSLT-OUTPUT-SPEC lives in
;;; src/xslt/ir.lisp; accepting it here would make the DOM layer depend
;;; on the XSLT layer, which is the exact direction the dependency-free
;;; split exists to reverse. The XSLT layer translates its spec into
;;; these keywords (see SERIALIZE-PIECE-RESULT); this file never learns
;;; what an `xsl:output` is.
;;;
;;; WHAT IS DELIBERATELY ABSENT. `html` and `xhtml` are not here, and
;;; neither are character maps. The 590-line proxy-chain serialiser
;;; under src/xslt/serializer/ owns those rules — void elements, meta
;;; injection, HTML escaping — and reimplementing them here would give
;;; the engine two serialisers to keep in step, of which this would be
;;; the less-read one. What IS here is placement and bracketing:
;;; declaration, DOCTYPE, CDATA sections, indentation, and the text
;;; method's concatenation. Those are thin, and none of them duplicates
;;; a method-specific escaping table.

(defstruct (ser-opts (:conc-name so-))
  (canonical nil)
  (with-comments nil)
  (cdata-elements nil :type list)   ; local-name strings
  (indent nil)
  ;; spec:ser-40#XML_INDENT-UNIT “XML Output Method: indent-unit”: the string per level of indentation
  ;; (%SERIALIZATION-INDENT-UNIT); NIL is the implementation's, two spaces
  ;; (X40a, 2026-10-16).
  (indent-unit nil)
  (depth 0 :type fixnum)
  (method :xml)                     ; :xml | :html | :xhtml
  (include-content-type t)
  (encoding "UTF-8")
  ;; Serialization 3.1 §7.4.13: the injected meta's content type "MUST
  ;; be set to the value given for the media-type parameter"; NIL is
  ;; the method's default (text/html). Added 2026-09-16.
  (media-type nil)
  ;; The DOCTYPE owed to the document's first element child: (name-octets
  ;; kind public system), written by %EMIT-RECORD "immediately before
  ;; the first element" (Serialization 3.1 §5.1.7, §7.4.6) — AFTER a
  ;; comment or PI that precedes it (output-0233). NIL once written.
  (pending-doctype nil)
  ;; Serialization 3.1 §6 prefix normalization, in force under the xhtml
  ;; method with html-version 5.0 (2026-09-16): elements in the XHTML,
  ;; SVG and MathML namespaces are written by their local name in the
  ;; default namespace; see %ELEMENT-NAME-OCTETS and %EMIT-BINDINGS.
  (prefix-normalization nil)
  ;; The html method's requested HTML version is given and BELOW 5.0
  ;; (%HTML-VERSION-BELOW-5-P): Serialization 3.1 §7.1 then reads the
  ;; EMPTY-content-model list and takes an XHTML-namespace element for
  ;; an XML island (%SERIALIZED-AS-HTML-P). Added 2026-10-10.
  (html4 nil)
  ;; Serialization 4.0's rules where they differ from 3.1's (the H2 queue,
  ;; 2026-10-14): set by the caller that knows the language version
  ;; (PIECE-TO-XML-OCTETS's SERIALIZATION-40), for this layer does not.
  (rules-40 nil)
  ;; Inside a script or style element under the html method: Serialization
  ;; 3.1 §7.1, `The HTML output method MUST NOT perform escaping for any text
  ;; node descendant, nor for any attribute of an element node descendant, of
  ;; a script or style element' — set on the CHILD options of one, so it holds
  ;; for every descendant (%CHILD-SER-OPTS; the H2 queue, 2026-10-14).
  (inside-raw nil)
  ;; Serialization 3.1 §7.4.12 / Serialization 3.1 §6.1.13: URI attribute values of the
  ;; html families percent-encode their non-ASCII characters.
  ;; Serialization 3.1 §7.4.3:
  ;; no whitespace added in the content of an element whose expanded
  ;; name is in SUPPRESS-INDENTATION, a list of (uri . local).
  (escape-uri-attributes nil)
  (suppress-indentation nil)
  ;; Serialization 3.1 §5.1.3: the REPERTOIRE of the output encoding —
  ;; NIL when it holds every character (the Unicode encodings), else a
  ;; predicate on a code point; a character outside it is written as a
  ;; character reference in text and attribute values, and splits a
  ;; CDATA section (Serialization 3.1 §5.1.5). See %ENCODING-REPERTOIRE
  ;; (2026-09-16).
  (repertoire nil)
  ;; …and the normalization form as a keyword, applied to a slice BEFORE
  ;; the repertoire decides what to reference: a decomposed ü under
  ;; Latin-1 with NFC must come out `ü', not `u&#776;' — the
  ;; whole-result pass in %FINISH-OCTETS cannot compose a reference
  ;; (normalize-unicode-010/012, 2026-09-16).
  (normalization nil)
  ;; Serialization 3.1 §5.1.8 (XML 1.1 output): write xmlns:p="" where an
  ;; element lacks a prefix its parent binds (%EMIT-UNDECLARATIONS).
  (undeclare-prefixes nil)
  ;; XSLT character maps (Serialization §11, XSLT 3.0 §26.1): a
  ;; hash-table CHARACTER → replacement STRING, applied to text and
  ;; attribute values, with the replacement emitted RAW — it is
  ;; already serialised output and is NOT escaped. NIL when none.
  ;; The caller resolves the named maps from the stylesheet into
  ;; this table; this file never learns what an xsl:character-map is.
  (character-map nil)
  ;; The 256-entry byte set of the map's keys' UTF-8 LEAD bytes, so a
  ;; slice can be tested for "might contain a mapped character" in the
  ;; same pass as the escape test — decoding only when it might.
  (map-lead-bytes nil))

;;; ------------------------------------------------------------------
;;; HTML and XHTML
;;;
;;; ADDED 2026-08-18, having been scoped OUT of Tier 2 the day before
;;; on the grounds that duplicating rules is how two serialisers start
;;; to drift. That reasoning still holds; what changed is the evidence.
;;; The Tier 2 parity cases found four defects in the proxy serialiser
;;; and this path was right in all four, so the duplication argument
;;; had stopped describing the actual risk. The mitigation is parity
;;; cases per rule with SaxonC-HE arbitrating, not abstention.

(defparameter *html-void-element-names*
  '("area" "base" "br" "col" "embed" "hr" "img" "input" "keygen" "link"
    "meta" "param" "source" "track" "wbr")
  "HTML5 void elements. Deliberately a SECOND copy of the list in
   src/xslt/serializer/base.lisp rather than a reference to it: this
   file is in src/dom and must not depend on src/xslt, which is the
   whole point of the dependency-free path. Fifteen stable strings
   (Serialization 3.1 §6's list; keygen joined both copies 2026-10-09)
   from a W3C spec is the cheapest thing in this design to duplicate,
   and the parity cases fail loudly if the two ever disagree.")

(defun %downcases-to-p (name lower)
  "Is LOWER what STRING-DOWNCASE makes of NAME? Compared character by
   character with CHAR-DOWNCASE, as STRING-DOWNCASE maps them, and no copy
   made (internal record of 2026-11-30 R5)."
  (let ((name (string name)))
    (and (= (length name) (length lower))
         (loop for k of-type fixnum below (length name)
               always (char= (char-downcase (char name k)) (char lower k))))))

(defun %member-downcased (name names)
  "(member (string-downcase NAME) NAMES :test #'string=), NAMES lower-case
   simple strings, without the downcased copy: the HTML serialiser's name
   classes asked it of every element and attribute it wrote, several
   classes an element, each a fresh string and a STRING= per entry — 17% of
   xsltmark-prettyprint's serialise (internal record of 2026-11-30 R5). One loop: an entry of
   another length is passed at once, and one of NAME's length compared
   character by character with CHAR-DOWNCASE, as STRING-DOWNCASE maps them."
  (let* ((name (string name))
         (n (length name)))
    (declare (type fixnum n))
    (loop for tail on names
          for lower of-type simple-string = (car tail)
          when (and (= n (length lower))
                    (loop for k of-type fixnum below n
                          always (char= (char-downcase (char name k)) (schar lower k))))
            return tail)))

(defun %html-void-name-p (local)
  (and local (%member-downcased local *html-void-element-names*)))

(defparameter *html-empty-content-model-names*
  '("area" "base" "basefont" "br" "col" "embed" "frame" "hr" "img"
    "input" "isindex" "link" "meta" "param")
  "The elements with an EMPTY content model, which is NOT the void list
   above and differs from it in both directions: basefont, frame and
   isindex are EMPTY but not void; keygen, source, track and wbr are
   void but not EMPTY. Serialization 3.1 §6, verbatim: `The following
   XHTML elements have an EMPTY content model: area, base, br, col,
   embed, hr, img, input, link, meta, basefont, frame, isindex, and
   param.' Serialization 3.1 §7.1 gives the same fourteen names for
   HTML 4.0. THIS is the list the xhtml method uses when the
   html-version parameter is absent or below 5.0; the void list is for
   5.0 alone (%EXPECTED-EMPTY-P).")

(defun %html-empty-model-name-p (local)
  (and local (%member-downcased local *html-empty-content-model-names*)))

(defun %xhtml-recognized-p (uri html5-p)
  "Serialization 3.1 §6 @xhtml-output, verbatim: `An element node is
   recognized as an HTML element by the XHTML output method if the
   element node is in the XHTML namespace, regardless of the value of
   the html-version serialization parameter or if the html-version
   serialization parameter is absent; or the value of the html-version
   serialization parameter is 5.0, the element has a null namespace
   URI, and the local part of the name is equal to the name of an
   element defined by HTML5 [HTML5], making the comparison without
   regard to case.' HTML5-P is that html-version test, already made;
   the caller's own table supplies the HTML5-name clause.

   NAMESPACE, not spelling, is what this turns on, and that is the
   whole point: with html-version absent a no-namespace `br' is not an
   HTML element at all, so it serializes `<br></br>' like any other XML
   element, and a no-namespace `head' gets no Content-Type meta.
   SaxonJ-HE 13.0 agrees on both (scratchpad/xh, 2026-09-22); this
   engine had been reading the local name alone."
  (or (string= uri "http://www.w3.org/1999/xhtml")
      (and html5-p (zerop (length uri)))))

(defun %serialized-as-html-p (uri html4-p)
  "Serialization 3.1 §7.1, the html method: `An element node is
   serialized as an HTML element if the expanded QName of the element
   has a null namespace URI, regardless of the value of the requested
   HTML version, or the value of the requested HTML version is 5.0 or
   greater, and the element node is in the XHTML namespace.' Any other
   element is an XML island, which the method `will not output …
   differently from the XML output method'. HTML4-P: a requested
   version was given and is below 5.0 (SO-HTML4); with none given this
   engine's is 5.0 (%EXPECTED-EMPTY-P)."
  (or (null uri) (zerop (length uri))
      ;; the XHTML namespace, as %XHTML-RECOGNIZED-P knows it
      (and (not html4-p) (%xhtml-recognized-p uri nil))))

(defun %expected-empty-p (method local uri html5-p &optional html4-p)
  "Whether a childless element is EXPECTED TO BE EMPTY — written with
   the minimized tag syntax (`<br />', or `<br>' under the html method)
   rather than expanded (`<br></br>'). One function because the two
   serialisers must not drift on it, and because the answer is two
   conditions and TWO TABLES, not one list of names:

   Serialization 3.1 §6, the xhtml method, verbatim: `An element node
   is expected to be empty if it is recognized as an HTML element
   [%XHTML-RECOGNIZED-P] and if either the html-version serialization
   parameter is absent or has a value less than 5.0 and the content
   model is EMPTY, or the html-version serialization parameter has the
   value 5.0 and the element is a void element.' So an XHTML-namespace
   `basefont' is `<basefont />' with html-version absent, while an
   XHTML-namespace `wbr' — void, but not EMPTY — is `<wbr></wbr>'.

   Serialization 3.1 §7.1, the html method: `The HTML output method
   MUST NOT output an end-tag for an empty element if the element type
   has an empty content model, and the value of the requested HTML
   version is less than 5.0, or the element is a void element and the
   value of the requested HTML version is 5.0.' Its two conditions turn
   on the REQUESTED HTML VERSION — html-version, or, absent, version.
   HTML4-P says one was given and is below 5.0: the EMPTY list, so
   `frame' and `isindex' lose their end tags (QT3 Serialization-html-1,
   -45). Otherwise the void list: at 5.0, and with no version given,
   whose default XSLT 3.0 §26 leaves IMPLEMENTATION-DEFINED. This
   engine's is 5.0, which is what it has always written; SaxonJ-HE
   13.0's is 5.0 too (its html method answers the same bytes with and
   without html-version=5.0). At 5.0 whether basefont, frame and
   isindex are void is itself `implementation-defined' (Serialization
   3.1 §7.1) — not void here, which means the end tag, the
   conservative side, where Saxon omits it.

   And only for an element the html method serializes AS an HTML
   element (%SERIALIZED-AS-HTML-P): an `area' in the XHTML namespace
   under version 4.0, or in any other namespace at any version, is an
   XML island and keeps its end tag (QT3 Serialization-html-3).

   The xhtml method reads no default: Serialization 3.1 §6 @no-default-version tests `the html-version
   serialization parameter' by name, so absent is absent."
  (case method
    (:html (and (%serialized-as-html-p uri html4-p)
                (if html4-p
                    (%html-empty-model-name-p local)
                    (%html-void-name-p local))
                t))
    (:xhtml (and (%xhtml-recognized-p uri html5-p)
                 (if html5-p
                     (%html-void-name-p local)
                     (%html-empty-model-name-p local))
                 t))
    (t nil)))

(defparameter *html-inline-element-names*
  '(;; the union of the XHTML 1.0 DTDs' %inline — special.pre, fontstyle,
    ;; phrase, inline.forms and misc.inline (where script sits)
    "a" "abbr" "acronym" "applet" "b" "basefont" "bdo" "big" "br" "button"
    "cite" "code" "dfn" "em" "font" "i" "iframe" "img" "input" "kbd" "label"
    "map" "object" "q" "s" "samp" "script" "select" "small" "span" "strike"
    "strong" "sub" "sup" "textarea" "tt" "u" "var"
    ;; ins and del "if they are used as inline elements (i.e., if they
    ;; do not contain element children)" — inline UNCONDITIONALLY here:
    ;; adding no whitespace is always within the MAY, and the streaming
    ;; octet sink has written the tag before it can see a child.
    "ins" "del"
    ;; the HTML5 phrasing elements the DTDs do not have (those that are
    ;; phrasing only under a condition — meta, link, area — stay out)
    "audio" "bdi" "canvas" "data" "datalist" "embed" "mark" "meter"
    "output" "picture" "progress" "ruby" "time" "video" "wbr")
  "Elements the html and xhtml output methods must not indent BESIDE
   when indent=yes: a newline before or after one changes what a user
   agent renders. Both serialisers consult this table so the tee
   differential holds; the XSLT30TS driver keeps its own DTD-derived
   copy on purpose. Added 2026-09-06 (validation-0201: we indented
   `<p><a>…</a></p>' into three lines).
   spec:ser-31#XHTML_INDENT (implements) “Whitespace MUST NOT be added or removed adjacent to an inline element.”
   spec:ser-31#HTML_INDENT (implements) “Whitespace MUST NOT be added or removed adjacent to an inline element.”")

(defparameter *html-formatted-element-names*
  '("pre" "script" "style" "title" "textarea")
  "Elements INSIDE which the html and xhtml output methods add no
   whitespace at all — their content, and their descendants', is data.
   spec:ser-31#XHTML_INDENT (implements) “Whitespace MUST NOT be added or removed inside a formatted element, the formatted elements being those recognized as HTML elements with local names pre, script, style, title, and textarea.”")

(defun %html-inline-name-p (local)
  (and local (%member-downcased local *html-inline-element-names*)))

(defun %html-formatted-name-p (local)
  (and local (%member-downcased local *html-formatted-element-names*)))

(defparameter *html-raw-text-element-names* '("script" "style")
  "Elements whose CONTENT the html output method must not escape
   (Serialization §7.3). A browser reads `if (a &lt; b)` literally, so escaping here
   does not merely look wrong — it ships broken JavaScript and CSS.

   HTML ONLY. The xhtml method serialises as XML and escapes normally;
   that was confirmed against SaxonC-HE rather than assumed, because
   getting it backwards would corrupt every XHTML script instead.")

;;; ---- Boolean attributes (Serialization §7.2 minimised form) ----
;;;
;;; `checked="checked"` is written `checked`. THE TABLE IS KEYED BY
;;; (ELEMENT, ATTRIBUTE), not by attribute alone, and that is not a
;;; refinement — it is the difference between right and wrong. Probed
;;; against SaxonC-HE before any of this was written:
;;;
;;;     input checked   MINIMISED      div checked      kept
;;;     script defer    MINIMISED      input defer      kept
;;;     img ismap       MINIMISED      input ismap      kept
;;;     area nohref     MINIMISED      a nohref         kept
;;;     script async    MINIMISED      script nomodule  kept
;;;     iframe seamless MINIMISED      iframe allowfullscreen  kept
;;;
;;; An attribute-only rule would have minimised all twelve. The two
;;; right-hand surprises — `nomodule` and `allowfullscreen` are HTML5
;;; boolean attributes that Saxon does NOT minimise — are also why the
;;; table is the PROBED set rather than the spec's list.
;;;
;;; VALUE MUST EQUAL NAME, case-insensitively: `checked="CHECKED"`
;;; minimises, `checked="true"` and `checked=""` do not. Verified.
;;;
;;; ERR TOWARD KEEPING. A pair missing from this table is serialised in
;;; full, which is verbose and correct; a pair wrongly in it DESTROYS
;;; the value. So only probed pairs are here, and extending it means
;;; probing, not reading a spec list.
;;;
;;; HTML ONLY — in XHTML a valueless attribute is not well-formed.

(defparameter *html-boolean-global-attributes* '("hidden")
  "Minimised on ANY element. `hidden` on div, p and input all
   minimised under Saxon, which is what makes it global rather than
   another table row.")

(defparameter *html-boolean-attributes*
  '(("area"     "nohref")
    ("audio"    "autoplay" "controls" "loop" "muted")
    ("button"   "autofocus" "disabled" "formnovalidate")
    ("details"  "open")
    ("dialog"   "open")
    ("dir"      "compact")
    ("dl"       "compact")
    ("fieldset" "disabled")
    ("form"     "novalidate")
    ("frame"    "noresize")
    ("hr"       "noshade")
    ("iframe"   "seamless")
    ("img"      "ismap")
    ("input"    "autofocus" "checked" "disabled" "formnovalidate"
                "multiple" "readonly" "required")
    ("menu"     "compact")
    ("object"   "declare")
    ("ol"       "compact" "reversed")
    ("optgroup" "disabled")
    ("option"   "disabled" "selected")
    ("script"   "async" "defer")
    ("select"   "disabled" "multiple" "required")
    ("style"    "scoped")
    ("td"       "nowrap")
    ("textarea" "autofocus" "disabled" "readonly" "required")
    ("th"       "nowrap")
    ("track"    "default")
    ("ul"       "compact")
    ("video"    "autoplay" "controls" "loop" "muted"))
  "(element attribute…), every row probed against SaxonC-HE.")

(defparameter *html-uri-attribute-names*
  '("action" "archive" "background" "cite" "classid" "codebase" "data"
    "formaction" "href" "longdesc" "manifest" "poster" "profile" "src"
    "usemap")
  "The HTML attributes whose values are URIs — HTML 4.01's %URI-typed
   attributes, plus HTML5's formaction, manifest and poster — the ones
   Serialization 3.1 §7.4.12 / Serialization 3.1 §6.1.13 escape when escape-uri-attributes
   is yes.")

(defun %html-uri-attribute-p (attr-local)
  (and attr-local
       (%member-downcased attr-local *html-uri-attribute-names*)
       t))

(defun %slice-has-high-byte-p (buffer off len)
  (loop for i from off below (+ off len)
        thereis (>= (aref buffer i) 128)))

(defvar *html-uri-escape-space* nil
  "Whether the html and xhtml methods' URI attributes, under
   escape-uri-attributes, %-escape a space (%20) beside their non-ASCII
   characters, as libxslt's html method writes them — XSLT 1.0 §16.2: `The
   html output method should escape non-ASCII characters in URI attribute
   values using the method recommended in Section B.2.1 of the HTML 4.0
   Recommendation', which libxslt reads as escaping every character a URI
   may not hold. NIL, the default, is Serialization 3.1 §7.4.12's `This
   escaping is deliberately confined to non-ASCII characters'; the browser
   profile (XSLT:+HOST-PROFILES+' :browser, decision of 2026-11-29) binds it true.
   Read by %URI-ESCAPE-OCTETS, the two sinks' shared escaper,
   %SLICE-WANTS-URI-ESCAPE-P (the piece serializer's test) and the octet
   sink's %O-ATTRIBUTE-VALUE.")

(defun %slice-wants-uri-escape-p (buffer off len)
  "Does the URI attribute value in the slice hold an octet
   %URI-ESCAPE-OCTETS escapes: a non-ASCII one, or a space under
   *HTML-URI-ESCAPE-SPACE*?"
  (loop for i from off below (+ off len)
        for b = (aref buffer i)
        thereis (or (>= b 128) (and *html-uri-escape-space* (= b 32)))))

(defun %uri-escape-octets (buffer off len)
  "The slice with every non-ASCII octet written as %XX — Serialization
   3.1 §7.4.12: `This escaping is deliberately confined to non-ASCII
   characters'; the ASCII octets pass through to the attribute escaper
   unchanged, so a relative URI stays relative. The value is first put
   in Normalization Form C (HTML 4.01 B.2.1's recipe, and what the
   XSLT30TS catalogue expects: `a%CC%8Ar' for a decomposed å is wrong,
   `%C3%A5r' right — output-0101/0164)."
  (let* ((nfc (cl-xml-vocabularies/text:encode-string
               (cl-xml-vocabularies/text:owned-normalize
                (cl-xml-vocabularies/text:decode-octets buffer :start off :end (+ off len))
                :nfc)))
         (buffer nfc) (off 0) (len (length nfc))
         (out (make-array (* 3 len) :element-type '(unsigned-byte 8) :fill-pointer 0)))
    (loop for i from off below (+ off len)
          for b = (aref buffer i)
          do (if (and (< b 128) (not (and *html-uri-escape-space* (= b 32))))
                 (vector-push b out)
                 (progn (vector-push (char-code #\%) out)
                        (vector-push (char-code (char "0123456789ABCDEF" (ash b -4))) out)
                        (vector-push (char-code (char "0123456789ABCDEF" (logand b 15))) out))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defvar *suppress-indentation-case-warned*
  (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "NAMES lists (a serialization's suppress-indentation value) already
   warned of, each mapped to the members warned: one
   SUPPRESS-INDENTATION-CASE-READING per serialization and member, not one
   per element. Weak on the list, so a finished serialization's entry goes.")

(defun %warn-suppress-indentation-case-reading (names name uri local)
  "Signal SUPPRESS-INDENTATION-CASE-READING for the member NAME of the
   suppress-indentation list NAMES matching Q{URI}LOCAL by case alone —
   once per list and member (*SUPPRESS-INDENTATION-CASE-WARNED*)."
  (unless (member name (gethash names *suppress-indentation-case-warned*) :test #'eq)
    (push name (gethash names *suppress-indentation-case-warned*))
    (warn 'suppress-indentation-case-reading :name name :element (cons uri local))))

(defun %suppress-indentation-match-p (uri local names method html5)
  "THE ONE OWNER of `does this element's expanded QName (URI, LOCAL) match
   a member of NAMES, a suppress-indentation list of (uri . local)' — the
   tree serializer (%SUPPRESSED-INDENTATION-P) and the octet sink
   (%O-OPEN-FRAME) both ask it. METHOD is the output method; HTML5 is true
   when the requested HTML version is 5.0 under html or xhtml (the gate
   prefix normalization already computes, %PREFIX-NORMALIZATION-P).

   Serialization 3.1 §7.4.3 (html) and §6.1.4 (xhtml), 4.0 the same: `The
   expanded QName of an element node is considered to match a member of
   the list of expanded QNames if: the two expanded QNames are equal; the
   expanded QNames both have null namespace URIs, and the local parts of
   the two QNames are equal without regard to case; or the value of the
   html-version serialization parameter is 5.0, the local parts of the
   two QNames are equal without regard to case and one QName has a null
   namespace URI and the namespace URI of the other is equal to the XHTML
   namespace URI.' Under any other method (xml), the first clause alone.

   So by the REC the comparison is case-insensitive ONLY between
   no-namespace names (any html-version) or a no-namespace and an XHTML
   name (5.0), and an SVG or MathML element is matched exactly. ONE
   READING BEYOND IT (David, 2026-10-16): at 5.0, a member in the element's
   own other namespace matches without regard to case too — QT3/QT4
   Serialization-html-57's `math:MROW' for mrow — with a
   SUPPRESS-INDENTATION-CASE-READING warning, and refused under
   *STRICT-READINGS* (readings.lisp). cdata-section-elements is not this rule's — `not
   applicable to the HTML output method, except in the case of XML
   Islands', the XML method's under xhtml — and stays exact. Nothing here
   changes a NAME: an element is written as the tree spells it (David's D1,
   2026-10-15: permissive reading, conventional writing)."
  (and names
       (or (member (cons uri local) names :test #'equal)
           (and (member method '(:html :xhtml))
                (let ((xhtml "http://www.w3.org/1999/xhtml"))
                  (or (some (lambda (name)
                              (let ((nuri (car name)))
                                (and (string-equal (cdr name) local)
                                     (or (and (zerop (length nuri)) (zerop (length uri)))
                                         (and html5
                                              (or (and (zerop (length nuri)) (string= uri xhtml))
                                                  (and (zerop (length uri)) (string= nuri xhtml))))))))
                            names)
                      ;; THE READING BEYOND THE REC (David, 2026-10-16, D1's
                      ;; last case): at html-version 5.0, a member in the
                      ;; element's own namespace — not XHTML, not none —
                      ;; whose local part differs only in case. QT3/QT4
                      ;; Serialization-html-57 expects `math:MROW' to match
                      ;; MathML's mrow, which the sentence above does not
                      ;; give. Applied with a warning; *STRICT-READINGS*
                      ;; refuses it (no error is defined: the REC's answer
                      ;; is no match).
                      (and html5 (not *strict-readings*)
                           (plusp (length uri)) (string/= uri xhtml)
                           (let ((name (find-if (lambda (name)
                                                  (and (string= (car name) uri)
                                                       (string-equal (cdr name) local)))
                                                names)))
                             (when name
                               (%warn-suppress-indentation-case-reading names name uri local)
                               t)))))))
       t))

(defun %suppressed-indentation-p (pd index opts)
  "Serialization 3.1 §7.4.3: `Whitespace characters MUST NOT be added in
   the content of an element whose expanded QName matches a member of
   the list of expanded QNames in the value of the suppress-indentation
   parameter.' The match is %SUPPRESS-INDENTATION-MATCH-P's."
  (let ((names (so-suppress-indentation opts)))
    (and names
         (multiple-value-bind (prefix local uri) (%qname-parts pd index)
           (declare (ignore prefix))
           (%suppress-indentation-match-p uri local names (so-method opts)
                                          (so-prefix-normalization opts))))))

(defun %xml-space-preserve-attribute-p (name value)
  "Is the attribute whose expanded name is the symbol NAME xml:space, with
   value preserve (Serialization 3.1 §5.1.4)? NAME is compared by
   IDENTITY against the xml namespace's own symbol (invariant I2: never a
   name as text). The one test both serializers make: %XML-SPACE-
   PRESERVE-P over an element's attribute nodes, the octet sink's
   %SINK-ATTRIBUTE as each arrives."
  (and (eq name (load-time-value
                 (cl-xml-vocabularies/eqname:name-symbol
                  "Q{http://www.w3.org/XML/1998/namespace}space")))
       (equal (string-trim '(#\Space #\Tab #\Return #\Newline) value) "preserve")))

(defun %xml-space-preserve-p (attribute-nodes)
  "Serialization 3.1 §5.1.4: `Whitespace characters MUST NOT be added,
   elided or replaced in a part of the result document that is controlled
   by an xml:space attribute with value preserve' — so an element carrying
   xml:space=\"preserve\" switches indentation off for its subtree, as a
   suppress-indentation name does (QT3 K2-Serialization-40, -41). An inner
   xml:space=\"default\" does not switch it back on: the subtree stays
   unindented, which adds no whitespace and so breaks no MUST. The octet
   sink asks the same of each attribute as it arrives
   (%XML-SPACE-PRESERVE-ATTRIBUTE-P).

   THE NAME FIRST. The value is decoded only for the attribute that IS
   xml:space: asking STRING-VALUE of every attribute decoded each one
   (PN-CONTENT) for an answer its name had already given — 16.5% of the
   samples serialising the 3.3 MB WordprocessingML benchmark document's identity result, serialise
   105 -> 90 ms (2026-10-22, narrative nonmoving-record-store)."
  (some (lambda (a)
          (let ((name (name a)))
            (and (eq name (load-time-value
                           (cl-xml-vocabularies/eqname:name-symbol
                            "Q{http://www.w3.org/XML/1998/namespace}space")))
                 (%xml-space-preserve-attribute-p name (string-value a)))))
        attribute-nodes))

(defun %html-boolean-attribute-p (element-local attr-local method)
  (and (eq method :html)
       element-local attr-local
       (or (%member-downcased attr-local *html-boolean-global-attributes*)
           (let ((row (assoc element-local *html-boolean-attributes* :test #'%downcases-to-p)))
             (and row (%member-downcased attr-local (rest row)))))
       t))

(defun %slice-equals-ascii-ci (buffer off len string)
  "Does the slice equal STRING, ASCII case folded? Compared as BYTES —
   decoding to compare against a known ASCII name would be the one
   allocation on this path."
  (and (= len (length string))
       (loop for k of-type fixnum from 0 below len
             for b = (aref buffer (+ off k))
             for c = (char-code (char-downcase (char string k)))
             always (= (if (<= 65 b 90) (+ b 32) b) c))))

(defun %html-raw-text-p (local method)
  "Is the text content of an element named LOCAL written unescaped under
   METHOD — a script or style element's? (Any element's inside one is too:
   SO-INSIDE-RAW, the octet sink's %O-INSIDE-RAW-P.)"
  (and (eq method :html)
       local
       (%member-downcased local *html-raw-text-element-names*)))

(defun %html-name-class-p (class pd index cache opts)
  "Is the name of the record INDEX, an element's or an attribute's, of CLASS
   under the html or xhtml method of OPTS: :INLINE, :FORMATTED, :VOID
   (%EXPECTED-EMPTY-P), :RAW-TEXT (a script or style element; not SO-INSIDE-RAW,
   which is the place's) or :URI-ATTRIBUTE? Each class is decided by the name
   and by options that hold for the whole serialisation, so all five are
   looked up once a name and kept in its CACHE as bits, under the name's id
   above %SETTLED-BINDINGS-KEY's. Searching the lists at every element and
   attribute was 16% of prettyprint's serialisation (internal record of 2026-12-02 R8)."
  (let* ((key (+ (ash 2 40) (aref (pd-name-ids pd) index)))
         (classes (or (gethash key cache)
                      (setf (gethash key cache)
                            (multiple-value-bind (prefix local uri) (%qname-parts pd index)
                              (declare (ignore prefix))
                              (let ((method (so-method opts)))
                                (logior (if (%html-inline-name-p local) 1 0)
                                        (if (%html-formatted-name-p local) 2 0)
                                        (if (%expected-empty-p method local uri (so-prefix-normalization opts)
                                                               (so-html4 opts))
                                            4 0)
                                        (if (%html-raw-text-p local method) 8 0)
                                        (if (%html-uri-attribute-p local) 16 0))))))))
    (declare (type fixnum classes))
    (logtest classes (ecase class (:inline 1) (:formatted 2) (:void 4) (:raw-text 8) (:uri-attribute 16)))))

(defun %raw-text-content-p (htmlish pd index cache opts)
  "Is the text content of the element at INDEX written unescaped: anywhere
   inside a script or style element (SO-INSIDE-RAW), or, under the html
   families (HTMLISH), in one by its name?"
  (or (so-inside-raw opts)
      (and htmlish (%html-name-class-p :raw-text pd index cache opts))))

(defun %ascii-equal (a b)
  (and a b (string-equal a b)))

(defun %discarded-meta-attribute-p (local value charset-too)
  "THE ONE JUDGMENT of whether an attribute (local name LOCAL, value VALUE)
   of a `meta' child of `head' makes it the author's meta the html and
   xhtml methods discard once they add their own: an http-equiv whose value,
   trimmed and compared without regard to case, is Content-Type
   (Serialization 3.1 §6.1.14, §7.4.13) — or, with CHARSET-TOO (Serialization
   4.0's rules), a charset attribute, spec:ser-40#XHTML_INCLUDE-CONTENT-TYPE “XHTML Output Method: include-content-type” / spec:ser-40#HTML_INCLUDE-CONTENT-TYPE “HTML Output Method:include-content-type”:
   `any existing meta element child of the head element having a charset
   attribute or an http-equiv attribute with the value \"Content-Type\"' (the
   H2 queue, 2026-10-14). Asked by the tree (%CONTENT-TYPE-META-P) and the
   octet sink (its held meta) alike; split out 2026-10-15 (afl-lz L7)."
  (or (and charset-too (%ascii-equal local "charset"))
      (and (%ascii-equal local "http-equiv")
           (string-equal (string-trim '(#\Space #\Tab #\Newline #\Return) value)
                         "Content-Type"))))

(defun %content-type-meta-p (pd node &optional charset-too)
  "T iff NODE is a `meta' element with an http-equiv attribute whose
   value, trimmed and compared without regard to case, is Content-Type —
   the author's meta the html and xhtml methods DISCARD once they have
   added their own (Serialization 3.1 §6.1.14, §7.4.13). Until
   2026-09-06 this predicate's ancestor (%HEAD-NEEDS-META-P) answered
   the opposite question and declined to inject when any meta with an
   http-equiv was present, so a stale charset from the author won.
   spec:ser-31#XHTML_INCLUDE-CONTENT-TYPE (implements) “any existing meta element child of the head element having an http-equiv attribute with the value \"Content-Type\", making the comparison without regard to case after first stripping leading and trailing spaces from the value of the attribute solely for the purposes of comparison, MUST be discarded”"
  (and (eq (node-type node) :element)
       (multiple-value-bind (prefix local) (%qname-parts pd (pn-index node))
         (declare (ignore prefix))
         (%ascii-equal local "meta"))
       (some (lambda (a)
               (multiple-value-bind (ap al) (%attribute-parts pd a)
                 (declare (ignore ap))
                 (%discarded-meta-attribute-p al (string-value a) charset-too)))
             (attributes node))))

(defun %emit-injected-meta (out method encoding &optional media-type table charset-form)
  "The Content-Type meta the html and xhtml methods add to `head',
   including the space after the semicolon and the html/xhtml
   difference in the close — and, for xhtml, the space before the
   trailing `/>' that the REC's HTML-compatibility rule requires
   (validation-0201, 2026-09-06: Saxon writes `<meta … />', we wrote
   `<meta …/>'). MEDIA-TYPE is the media-type parameter's value when
   one was given; text/html otherwise (until 2026-09-16 the meta said
   text/html whatever the parameter — XSLT30TS result-document-0223).
   spec:ser-31#XHTML_INCLUDE-CONTENT-TYPE (implements) “the XHTML output method MUST add a meta element as the first child element of the head element, specifying the character encoding actually used”
   spec:ser-31#HTML_INCLUDE-CONTENT-TYPE (implements) “The content type MUST be set to the value given for the media-type parameter.”
   spec:ser-31#xhtml-output (implements) “the serializer MUST include a space before the trailing />”"
  ;; CHARSET-FORM, spec:ser-40#HTML_INCLUDE-CONTENT-TYPE “HTML Output Method:include-content-type” / spec:ser-40#XHTML_INCLUDE-CONTENT-TYPE “XHTML Output Method: include-content-type”: `With HTML5, the
  ;; generated meta element must take the form shown below (again assuming
  ;; encoding EUC-JP): <head> <meta charset="EUC-JP">' — `<meta
  ;; charset="EUC-JP"/>' for the xhtml method (the H2 queue, 2026-10-14)
  (when charset-form
    (%put-latin out "<meta charset=\"")
    (%put-latin out (or encoding "UTF-8"))
    (%put-latin out (if (eq method :html) "\">" "\"/>"))
    (return-from %emit-injected-meta))
  (%put-latin out "<meta http-equiv=\"Content-Type\" content=\"")
  ;; The content value goes through the character map — what the
  ;; XSLT30TS catalogue asserts (character-map-017: `te[X]t/html;
  ;; [C]harset'), Saxon's reading of Serialization 3.1 §11.
  (let ((content (format nil "~a; charset=~a" (or media-type "text/html") (or encoding "UTF-8"))))
    (if table
        (loop for c across content
              for r = (gethash c table)
              do (if r (%put-utf8 out r) (%put-utf8 out (string c))))
        (%put-latin out content)))
  (%put-latin out (if (eq method :html) "\">" "\" />")))

(defun %html5-pi-comment-p (method rules-40 html4)
  "THE ONE JUDGMENT of whether a processing instruction is written as an
   HTML comment, `<!--?target data?-->': spec:ser-40#HTML_COMMENTS_AND_PIS “Writing Comments and Processing Instructions” (RULES-40),
   the html method, HTML5 (not HTML4). Asked by the tree
   (%EMIT-PROCESSING-INSTRUCTION) and the octet sink alike (afl-lz L7,
   2026-10-15)."
  (and rules-40 (eq method :html) (not html4) t))

(defun %html5-meta-charset-form-p (method rules-40 html4 prefix-normalization)
  "THE ONE JUDGMENT of whether the injected meta takes Serialization 4.0's
   HTML5 form, `<meta charset=\"…\">' (spec:ser-40#HTML_INCLUDE-CONTENT-TYPE “HTML Output Method:include-content-type” for html,
   spec:ser-40#XHTML_INCLUDE-CONTENT-TYPE “XHTML Output Method: include-content-type” for xhtml), from the facts either serializer carries: RULES-40 (Serialization
   4.0's rules in force), HTML4 (the html method asked a version below 5.0)
   and PREFIX-NORMALIZATION (html-version 5.0 under xhtml or html). The
   tree asks it through %HTML5-META-CHARSET-P, the octet sink through its
   own slots (afl-lz L7, 2026-10-15: the sink had no 4.0 switch)."
  (and rules-40
       (if (eq method :html)
           (not html4)
           prefix-normalization)
       t))

(defun %html5-meta-charset-p (method opts)
  "Is the injected meta the HTML5 `<meta charset>' one? Under Serialization
   4.0 only (SO-RULES-40), with HTML5: the html method unless a version
   below 5.0 was asked (SO-HTML4), the xhtml method when its html-version is
   5.0 (SO-PREFIX-NORMALIZATION, set exactly then). The tree's door to
   %HTML5-META-CHARSET-FORM-P, which the octet sink asks too."
  (%html5-meta-charset-form-p method (so-rules-40 opts) (so-html4 opts)
                              (so-prefix-normalization opts)))

(defun %cdata-element-p (pd index opts)
  "Serialization 3.1 §5.1.4: text in an element whose EXPANDED QName is
   in cdata-section-elements — a list of (uri . local), as
   %SUPPRESSED-INDENTATION-P's — is written as CDATA. Under the html
   method only in an XML island, an element it does not serialize as an
   HTML element (%SERIALIZED-AS-HTML-P) — Serialization 3.1 §7.4.4:
   `The cdata-section-elements parameter is not applicable to the HTML
   output method, except in the case of XML Islands.'"
  (let ((names (so-cdata-elements opts)))
    (and names
         (multiple-value-bind (prefix local uri) (%qname-parts pd index)
           (declare (ignore prefix))
           (and (member (cons (or uri "") local) names :test #'equal)
                (not (and (eq (so-method opts) :html)
                          (%serialized-as-html-p uri (so-html4 opts))))
                t)))))

(defun %encoding-repertoire (encoding)
  "What ENCODING can represent, as a predicate on a code point — or NIL
   for the Unicode encodings, which represent everything, so the
   writers pay nothing. US-ASCII and ISO-8859-1 are decided by code
   point; any other encoding the meet knows (TEXT:ENCODE-STRING, through
   babel) is asked directly: a character it refuses to write, with
   :ERRORP T, has no representation there (internal record of 2026-12-10; it was SBCL's
   external format, asked whether the character came back as `?').
   Memoized per code point. An encoding no one knows is
   TEXT:UNKNOWN-ENCODING, at the first character past ASCII, as SBCL's
   undefined external format was."
  (let ((name (string-upcase (or encoding "UTF-8"))))
    (cond
      ((and (>= (length name) 3) (string= "UTF" name :end2 3)) nil)
      ((member name '("US-ASCII" "ASCII" "ANSI_X3.4-1968" "ISO646-US") :test #'string=)
       (lambda (code) (< code 128)))
      ((member name '("ISO-8859-1" "ISO8859-1" "LATIN-1" "LATIN1" "L1") :test #'string=)
       (lambda (code) (< code 256)))
      (t
       (let ((memo (make-hash-table)))
         (lambda (code)
           (multiple-value-bind (known hit) (gethash code memo)
             (if hit
                 known
                 (setf (gethash code memo)
                       (or (< code 128)
                           (let ((char (code-char code)))
                             (and char
                                  (handler-case
                                      (progn (cl-xml-vocabularies/text:encode-string
                                              (string char) :encoding name :errorp t)
                                             t)
                                    (cl-xml-vocabularies/text:octet-encoding-error () nil))))))))))))))

(defun %slice-string (buffer off len &optional opts)
  "The slice decoded — and, when OPTS carries a normalization form, in
   that form, so a reference is decided on the normalized text."
  (let ((s (cl-xml-vocabularies/text:decode-octets buffer :start off :end (+ off len))))
    (if (and opts (so-normalization opts))
        (cl-xml-vocabularies/text:owned-normalize s (so-normalization opts))
        s)))

(defun %put-char-reference (out code)
  (%put-latin out (format nil "&#~d;" code)))

(defun %put-slice-refs (out buffer off len attributep opts)
  "%PUT-SLICE's escaping, character by character, for a slice under a
   limited REPERTOIRE: a character the encoding cannot represent is
   written as a character reference — Serialization 3.1 §5.1.3: `if the
   character occurs in a context where XML recognizes character
   references (that is, in the value of an attribute node or text
   node), then the character MUST be output as a character reference'."
  (%put-escaped-string out (%slice-string buffer off len opts) attributep
                       (so-repertoire opts)))

(defun %put-escaped-string (out string attributep repertoire)
  "STRING escaped for text (or an attribute value when ATTRIBUTEP),
   character by character; a code point outside REPERTOIRE (when one
   is in force) as a character reference."
  (loop for c across string
        for code = (char-code c)
        do (cond ((char= c #\&) (%put-latin out "&amp;"))
                 ((char= c #\<) (%put-latin out "&lt;"))
                 ((char= c #\>) (%put-latin out "&gt;"))
                 ((and attributep (char= c #\")) (%put-latin out "&#34;"))
                 ((and attributep (char= c #\Tab)) (%put-latin out "&#9;"))
                 ((and attributep (char= c #\Newline)) (%put-latin out "&#10;"))
                 ;; CR and LINE SEPARATOR in text too (Serialization 3.1 §7.1, %TEXT-DIRTY-P)
                 ((char= c #\Return) (%put-latin out "&#13;"))
                 ((= code #x2028) (%put-latin out "&#8232;"))
                 ((%control-code-p code)
                  (%put-latin out (%control-reference-text code *output-xml-version*)))
                 ((or (<= #x80 code #x9F)
                      (and repertoire (>= code 128) (not (funcall repertoire code))))
                  (%put-char-reference out code))
                 (t (%put-utf8 out (string c))))))

(defun %put-text-slice (out buffer off len opts canonical)
  "A text node's slice, by the path its situation needs: canonical
   form; a character map that might apply; a limited repertoire or a
   normalization form over a slice with a non-ASCII byte (the
   character-by-character writer); else the escaping blit. Split out of
   %EMIT-RECORD for the complexity ratchet (2026-09-16)."
  (cond
    (canonical (%put-slice-c14n out buffer off len nil))
    ((%map-might-apply-p (so-map-lead-bytes opts) buffer off len)
     (%put-slice-mapped out buffer off len (so-character-map opts) nil opts))
    ((and (or (so-repertoire opts) (so-normalization opts))
          (%slice-has-high-byte-p buffer off len))
     (%put-slice-refs out buffer off len nil opts))
    (t (%put-slice out buffer off len (%text-dirty-p buffer off len) nil))))

(defun %put-cdata-refs (out buffer off len opts)
  "%PUT-CDATA under a limited REPERTOIRE — Serialization 3.1 §5.1.5: `the
   currently open CDATA section MUST be closed before such characters,
   the characters MUST be output using character references or entity
   references, and a new CDATA section MUST be opened for any further
   characters in the text node'; a literal `]]>' still splits as before."
  (%put-cdata-string out (%slice-string buffer off len opts) (so-repertoire opts)))

(defun %put-cdata-string (out s repertoire)
  "String S as CDATA, %PUT-CDATA-REFS's rule: closed around a character
   REPERTOIRE (when non-NIL) cannot represent, split at a literal `]]>'.
   Closed too around a character %REFERENCE-ONLY-CODE-P names, written as
   a reference (or SERE0006: %CONTROL-REFERENCE-TEXT) — raw inside the
   section until internal record of 2026-11-11 — and around a CR, written `&#13;' (%PUT-CDATA's
   rule, decision of 2026-11-12; raw inside the section until internal record of 2026-11-12)."
  (let ((open nil))
    (flet ((open-section () (unless open (%put-latin out "<![CDATA[") (setf open t)))
           (close-section () (when open (%put-latin out "]]>") (setf open nil))))
      (loop with i = 0 with n = (length s)
            while (< i n)
            do (let* ((c (char s i)) (code (char-code c)))
                 (cond ((%reference-only-code-p code)
                        (close-section)
                        (%put-latin out (%control-reference-text code *output-xml-version*))
                        (incf i))
                       ((= code 13)
                        (close-section)
                        (%put-char-reference out 13)
                        (incf i))
                       ((and repertoire (>= code 128) (not (funcall repertoire code)))
                        (close-section)
                        (%put-char-reference out code)
                        (incf i))
                       ((and (<= (+ i 3) n) (string= "]]>" s :start2 i :end2 (+ i 3)))
                        (open-section)
                        (%put-latin out "]]]]><![CDATA[>")
                        (incf i 3))
                       (t (open-section)
                          (%put-utf8 out (string c))
                          (incf i)))))
      (open-section)
      (close-section))))

(defun %put-cdata (out buffer off len)
  "Text as a CDATA section, unescaped. A literal `]]>` in the content
   would end the section early, so it is split across two — the only
   escape mechanism CDATA has, and the reason this cannot be a blit.

   A character %REFERENCE-ONLY-CODE-P names — a non-whitespace C0
   control, #x7F, or the pair C2 80..C2 9F these UTF-8 bytes hold for
   #x80-#x9F — must be a character reference, which a section cannot
   hold: the section is closed before it, the reference written, and a
   new one opened for what follows, as Serialization 3.1 §5.1.5 does for
   a character the encoding cannot hold
   (spec:ser-31#XML_CDATA-SECTION-ELEMENTS; %PUT-CDATA-STRING's rule).
   Written raw inside the section until internal record of 2026-11-11.

   So too a CR (decision of 2026-11-12, internal record of 2026-11-12): the reader's end-of-line
   handling makes one inside a section a LF (XML 1.0 §2.11), and text
   must write it `as \"&#xD;\" ... or their equivalents'
   (spec:ser-31#xml-output) — here `&#13;', as every reference this
   writer makes is decimal. Written raw inside the section until
   internal record of 2026-11-12.

   Explicit index rather than LOOP's own stepper: the split consumes
   three bytes at once, and mutating a LOOP iteration variable is not
   something to rely on."
  (let ((k off) (end (+ off len)) (open nil))
    (declare (type fixnum k end))
    (flet ((open-section () (unless open (%put-latin out "<![CDATA[") (setf open t)))
           (close-section () (when open (%put-latin out "]]>") (setf open nil))))
      (loop while (< k end)
            do (let ((b (aref buffer k)))
                 (cond ((and (<= (+ k 3) end)
                             (= b 93)                         ; ]
                             (= (aref buffer (+ k 1)) 93)     ; ]
                             (= (aref buffer (+ k 2)) +byte-gt+))
                        (open-section)
                        (%put-latin out "]]]]><![CDATA[>")
                        (incf k 3))
                       ((= b +byte-cr+)
                        (close-section)
                        (%put-char-reference out 13)
                        (incf k))
                       ((%c1-pair-p buffer k end)
                        (close-section)
                        (%put-char-reference out (aref buffer (1+ k)))
                        (incf k 2))
                       ((%control-code-p b)
                        (close-section)
                        (%put-latin out (%control-reference-text b *output-xml-version*))
                        (incf k))
                       (t (open-section)
                          (%put out b)
                          (incf k)))))
      (open-section)
      (close-section))))

(defun %put-cdata-slice (out buffer off len opts)
  "A text slice as CDATA: around a character the encoding cannot hold
   (Serialization 3.1 §5.1.5) or under normalization by %PUT-CDATA-REFS,
   else by %PUT-CDATA's byte loop."
  (if (and (or (so-repertoire opts) (so-normalization opts))
           (%slice-has-high-byte-p buffer off len))
      (%put-cdata-refs out buffer off len opts)
      (%put-cdata out buffer off len)))

(defun %put-cdata-run (out pd children opts)
  "Consecutive text CHILDREN of a cdata-section-element as ONE section:
   every text node child is written as CDATA (Serialization 3.1 §5.1.4),
   and a run of several (an XSLT 4.0 cdata=\"yes\" record beside its
   neighbours, PB-APPEND-CDATA-TEXT) is still one text node's worth of
   characters to the reader — XSLT40TS text-018 — so a `]]>' spanning
   two records still splits."
  (if (null (rest children))
      (multiple-value-bind (buffer off len) (%record-slice pd (pn-index (first children)))
        (%put-cdata-slice out buffer off len opts))
      (let ((s (apply #'concatenate 'string
                      (mapcar (lambda (c)
                                (multiple-value-bind (buffer off len) (%record-slice pd (pn-index c))
                                  (%slice-string buffer off len)))
                              children))))
        (%put-cdata-string out
                           (if (so-normalization opts)
                               (cl-xml-vocabularies/text:owned-normalize s (so-normalization opts))
                               s)
                           (so-repertoire opts)))))

(defun %cdata-run-child-p (pd child cdata)
  "Is CHILD, of an element CDATA says is a cdata-section-element, text
   written as CDATA? Every text child is, except one whose escaping is
   disabled (PD-RAW-TEXT; XSLT 3.0 §26.2)."
  (and cdata
       (eq (%piece-kind child) :text)
       (not (gethash (pn-index child) (pd-raw-text pd)))))

(defun %cdata-text-p (pd index opts)
  "Is text record INDEX one PB-APPEND-CDATA-TEXT marked, being written
   where a CDATA section means something? spec:xslt-40#generating-cdata “Generating CDATA Sections”: the attribute
   `is likely to have effect only' when `The serialization method is xml
   or xhtml'; and canonical XML writes no CDATA sections."
  (let ((marks (pd-cdata-text pd)))
    (and (plusp (hash-table-count marks))
         (gethash index marks)
         (not (so-canonical opts))
         (member (so-method opts) '(:xml :xhtml))
         t)))

(defun %indentable-p (children)
  "Indent only ELEMENT-ONLY content. Adding whitespace around a text
   node changes the data — the one rule that makes `indent` safe, and
   the reason this is a property of the children rather than a flag."
  (and children
       (notany (lambda (c) (eq (%piece-kind c) :text)) children)))

(defun %put-newline-indent (out depth &optional opts)
  "A newline and DEPTH levels of indentation: OPTS's indent-unit per level
   (spec:ser-40#XML_INDENT-UNIT “XML Output Method: indent-unit”, `the value of indent-unit repeated once for
   each level of nesting that encloses the item'), two spaces when none."
  (%put out +byte-lf+)
  (let ((unit (and opts (so-indent-unit opts))))
    (if unit
        (dotimes (i depth) (loop for c across unit do (%put out (char-code c))))
        (dotimes (i (* 2 depth)) (%put out 32)))))

(defun %xhtml-void-close (rules-40 prefix-normalization)
  "The close of a childless void element under the xhtml method: `/>' with
   HTML5 under Serialization 4.0's rules (RULES-40 and PREFIX-NORMALIZATION,
   html-version 5.0), else ` />' — spec:ser-40#xhtml-output “XHTML Output Method”: `If the
   html-version serialization parameter has a value less than 5.0, the
   serializer must include a space before the trailing />'. 3.1 keeps the
   space throughout. Asked by the tree (%PUT-EMPTY-HTML-CLOSE) and the octet
   sink alike (afl-lz L7, 2026-10-15)."
  (if (and rules-40 prefix-normalization) "/>" " />"))

(defun %put-empty-html-close (out name method void &optional opts uri)
  "The close of a childless element under the html families, which
   split it three ways where XML has one:
     html  void      <br>        no slash at all (Serialization §7.1 @void-no-slash)
     xhtml void      <br />      with the space the REC's HTML-compatibility
                                 rule requires (§6; cited at %EMIT-INJECTED-META)
     either non-void <div></div> expanded (Serialization §7.1 @non-void-expanded) — HTML4
                                 parsers read `<div/>` as an unclosed `<div>`
   Split out of %EMIT-RECORD for the complexity ratchet (2026-09-06)."
  ;; With HTML5 under Serialization 4.0 the space is not required: `If the
  ;; html-version serialization parameter has a value less than 5.0, the
  ;; serializer must include a space before the trailing />' (§6) — so it
  ;; is written only then (QT4 Serialization-xhtml-71, `<br/>'; the H2
  ;; queue, 2026-10-14). 3.1 keeps the space throughout.
  (cond ((and (eq method :html) uri (not (%serialized-as-html-p uri (and opts (so-html4 opts)))))
         ;; an XML island — an element the html method does not serialize
         ;; as HTML (%SERIALIZED-AS-HTML-P), which it `will not output …
         ;; differently from the XML output method' (Serialization 3.1
         ;; §7.1): closed as XML closes an empty element (QT3
         ;; Serialization-html-5, -6; the H2 queue, 2026-10-14)
         (%put-latin out "/>"))
        ((and void (eq method :html)) (%put out +byte-gt+))
        (void (%put-latin out (%xhtml-void-close (and opts (so-rules-40 opts))
                                                 (and opts (so-prefix-normalization opts)))))
        (t (%put out +byte-gt+)
           (%put-latin out "</")
           (%put-octets out name)
           (%put out +byte-gt+))))

(defun %pi-terminator (method)
  "What ends a processing instruction under METHOD — Serialization 3.1
   §7.3: `The HTML output method MUST terminate processing instructions
   with > rather than ?>.' Both serialisers ask here."
  (if (eq method :html) ">" "?>"))

(defun %beside-element-p (htmlish element-p previous-element-p)
  "Whether whitespace may be added at a position between two children
   (or a child and its parent's tag): under the html and xhtml methods
   only where the node after it (ELEMENT-P) or before it
   (PREVIOUS-ELEMENT-P) is an element — Serialization 3.1 §7.4.3:
   `Whitespace MUST NOT be added other than before or after an element,
   or adjacent to an existing whitespace character.' So `<p><?pi d></p>'
   stays as it is, and a comment between two elements is still set on
   its own line. The xml method has no such rule. Both serialisers ask
   here (the octet sink's %O-INDENT-CHILD)."
  (or (not htmlish) element-p previous-element-p))

(defun %child-ser-opts (opts formatted indent-here raw-text)
  "The options an element's children are written with: indent off under a
   formatted element (Serialization 3.1 §6.1.4: its descendants are inside
   it too), one level deeper when indenting here, and — inside a script or
   style element — SO-INSIDE-RAW for every descendant. OPTS itself when
   none applies. Out of %EMIT-RECORD for the cc ratchet (2026-10-14)."
  (let ((indent-off (and formatted (so-indent opts)))
        (deeper (and indent-here (not (and formatted (so-indent opts)))))
        (raw (and raw-text (not (so-inside-raw opts)))))
    (if (or indent-off deeper raw)
        (let ((o (copy-ser-opts opts)))
          (when indent-off (setf (so-indent o) nil))
          (when deeper (setf (so-depth o) (1+ (so-depth opts))))
          (when raw (setf (so-inside-raw o) t))
          o)
        opts)))

(defun %emit-element-children (out pd children cache scope opts child-opts
                               indent-here htmlish cdata raw-text
                               &optional discard-content-type-meta)
  "The children of an element, in order — %EMIT-RECORD's loop, split
   out for the complexity ratchet (2026-09-06). Returns whether the
   LAST child was an inline html element, which decides the end tag's
   indent. Serialization 3.1 §6.1.4: no whitespace ADJACENT to an
   inline element — a child is indented only when neither it nor the
   child before it is inline; the same per-position rule the streaming
   octet sink applies (it cannot see the children ahead), which is
   what keeps the tee differential holding.

   DISCARD-CONTENT-TYPE-META is T for a `head' the method has just
   given its own Content-Type meta: the author's is then skipped whole
   (Serialization 3.1 §6.1.14 / §7.4.13, %CONTENT-TYPE-META-P)."
  (let ((previous-inline nil)
        ;; the injected meta, when there is one, is the element before
        ;; the first child
        (previous-element (and discard-content-type-meta t))
        ;; the text children of a cdata-section-element not yet written,
        ;; newest first: a run of them is one section (%PUT-CDATA-RUN)
        (cdata-run '()))
    (dolist (child (if discard-content-type-meta
                       (remove-if (lambda (c) (%content-type-meta-p pd c (so-rules-40 opts))) children)
                       children))
      (when (and cdata-run (not (%cdata-run-child-p pd child cdata)))
        (%put-cdata-run out pd (nreverse cdata-run) opts)
        (setf cdata-run '()))
      (let* ((element-p (eq (%piece-kind child) :element))
             (child-inline
               (and htmlish
                    element-p
                    (%html-name-class-p :inline pd (pn-index child) cache opts))))
        (when (and indent-here (not child-inline) (not previous-inline)
                   (%beside-element-p htmlish element-p previous-element))
          (%put-newline-indent out (1+ (so-depth opts)) opts))
        (setf previous-inline child-inline
              previous-element element-p))
      ;; A text child of a cdata-section-element is emitted HERE rather
      ;; than by recursing with a flag: whether text is bracketed is a
      ;; property of its PARENT, and reading it off the parent is what
      ;; keeps the :text branch from needing to know.
      (cond
        ;; ... except text whose escaping is disabled: `CDATA is treated as
        ;; an alternative escaping mechanism, which is disabled by the
        ;; disable-output-escaping option' (XSLT 3.0 §26.2) — %EMIT-RECORD
        ;; writes it as it is
        ((%cdata-run-child-p pd child cdata) (push child cdata-run))
        ;; Same shape as the CDATA case above and for the same reason:
        ;; whether a text node is escaped is its PARENT's business, so
        ;; the parent answers it and the :text branch stays ignorant.
        ((and raw-text (eq (%piece-kind child) :text))
         (multiple-value-bind (buffer off len)
             (%record-slice pd (pn-index child))
           (%put-slice out buffer off len nil nil)))
        (t (%emit-record out pd child cache scope child-opts))))
    (when cdata-run
      (%put-cdata-run out pd (nreverse cdata-run) opts))
    ;; the end tag's indent declines after an inline child, and after a
    ;; last child that is no element at all (%BESIDE-ELEMENT-P)
    (or previous-inline
        (not (%beside-element-p htmlish nil previous-element)))))

(defun %emit-document-c14n (out pd children cache scope opts)
  "A document node's CHILDREN in canonical form — Canonical XML 1.1 §2.3,
   Root Node: `The result of processing each of its child nodes that is in
   the node-set in document order. The root node does not generate a byte
   order mark, XML declaration, nor anything from within the document type
   declaration.' And the one place a canonical form writes white space of
   its own, for PIs (`a trailing #xA is rendered after the closing PI symbol
   for PI children of the root node with a lesser document order than the
   document element, and a leading #xA is rendered before the opening PI
   symbol of PI children of the root node with a greater document order
   than the document element') and comments, the same `for comment children
   of the root node' — so only for a comment that is written (canonical XML
   with comments). QT4 serialize-xml-canonical-1, X40a-5 (2026-10-16)."
  (let ((after-element nil))
    (dolist (child children)
      (case (%piece-kind child)
        (:element (%emit-record out pd child cache scope opts)
                  (setf after-element t))
        ((:processing-instruction :comment)
         (when (or (eq (%piece-kind child) :processing-instruction) (so-with-comments opts))
           (when after-element (%put out +byte-lf+))
           (%emit-record out pd child cache scope opts)
           (unless after-element (%put out +byte-lf+))))
        ;; `Whitespace outside of the root document element MUST be
        ;; discarded' (Canonical XML 1.1 §2.1)
        (t nil)))))

(defun %emit-record (out pd node cache scope opts)
  (let ((i (pn-index node))
        (canonical (so-canonical opts)))
    (ecase (%piece-kind node)
      (:document
       (let ((children (%piece-children node)))
         (when canonical
           (return-from %emit-record (%emit-document-c14n out pd children cache scope opts)))
         (loop for child in children
               for first = t then nil
               do (when (and (so-indent opts) (not first))
                    (%put out +byte-lf+))
                  (when (and (so-pending-doctype opts)
                             (eq (%piece-kind child) :element))
                    (%put-pending-doctype out opts))
                  (%emit-record out pd child cache scope opts))))
      (:element
       (let* ((name (%element-name-octets pd i cache opts))
              (children (%piece-children node))
              (attribute-nodes (let ((a (%piece-attributes node)))
                                 (if canonical (%sort-attributes pd a) a)))
              (cdata (%cdata-element-p pd i opts))
              (method (so-method opts))
              (htmlish (member method '(:html :xhtml)))
              (local (nth-value 1 (%qname-parts pd i)))
              ;; The element's NAMESPACE decides whether the html
              ;; families recognize it at all (%XHTML-RECOGNIZED-P):
              ;; with html-version absent a no-namespace `br' is not an
              ;; HTML element, and SO-PREFIX-NORMALIZATION IS the
              ;; html-version-5.0 test — Serialization 3.1 §6 applies
              ;; prefix normalization exactly when the method is xhtml
              ;; and html-version is 5.0, so no second slot records it.
              (uri (nth-value 2 (%qname-parts pd i)))
              (html5-p (so-prefix-normalization opts))
              ;; Serialization 3.1 §6.1.4 @indent-rule / §7.4.3 @no-whitespace-inside: no whitespace INSIDE
              ;; a formatted element (pre, script, style, title,
              ;; textarea) — nor inside its descendants, which is why
              ;; the child opts below carry indent=NIL down.
              ;; …or one suppress-indentation names (Serialization 3.1 §7.4.3 @suppress-indentation),
              ;; which switches indent off for its subtree the
              ;; same way.
              ;; …or one under xml:space="preserve" (%XML-SPACE-PRESERVE-P).
              (formatted (or (and htmlish (%html-name-class-p :formatted pd i cache opts))
                             (%suppressed-indentation-p pd i opts)
                             (%xml-space-preserve-p attribute-nodes)))
              (indent-here (and (so-indent opts)
                                (not canonical)
                                (not cdata)
                                (not formatted)
                                (%indentable-p children)))
              (void (and htmlish (%html-name-class-p :void pd i cache opts)))
              ;; Raw text is a property of this element's CONTENT, not
              ;; of the element — its own attributes escape normally.
              (raw-text (and (not canonical) (%raw-text-content-p htmlish pd i cache opts)))
              ;; Serialization 3.1 §6.1.14 / §7.4.13: inject into `head` as
              ;; the first child; an author's Content-Type meta among the
              ;; children is then DISCARDED (%EMIT-ELEMENT-CHILDREN skips
              ;; it). Computed BEFORE the tag is written because it decides
              ;; whether an empty head can self-close.
              ;; …and only into a head the method RECOGNIZES: the spec
              ;; says `a head element recognized as an HTML element',
              ;; so a no-namespace head under the xhtml method with
              ;; html-version absent gets nothing (SaxonJ-HE 13.0
              ;; agrees; scratchpad/xh c8 vs c9, 2026-09-22).
              (inject-meta (and htmlish
                                (so-include-content-type opts)
                                (%ascii-equal local "head")
                                (or (eq method :html)
                                    (%xhtml-recognized-p uri html5-p)))))
         (%put out +byte-lt+)
         (%put-octets out name)
         (let ((inner (if canonical
                          (%emit-bindings-c14n out pd i attribute-nodes scope)
                          (%emit-bindings-unless-settled out pd i attribute-nodes scope cache opts))))
           (%emit-attributes out pd attribute-nodes cache canonical local method opts)
           (cond
             ;; C14N 1.0 has no empty-element syntax: every element is
             ;; a start tag and an end tag.
             ;;
             ;; The HTML families split the empty case three ways, and
             ;; only the XML one is self-closing:
             ;;   html  void      <br>        no slash at all (Serialization §7.1 @void-no-slash)
             ;;   xhtml void      <br />      with the space the REC's
             ;;                               HTML-compatibility rule
             ;;                               requires (§6 @space-before-slash; cited at
             ;;                               %EMIT-INJECTED-META)
             ;;   either non-void <div></div> expanded (Serialization §7.1 @non-void-expanded) — HTML4
             ;;                               parsers read `<div/>` as
             ;;                               an unclosed `<div>`
             ((and (null children) (not canonical) (not inject-meta) htmlish)
              (%put-empty-html-close out name method void opts uri))
             ((and (null children) (not canonical) (not inject-meta))
              (%put-latin out "/>"))
             (t (%put out +byte-gt+)
                (when inject-meta
                  (when indent-here
                    (%put-newline-indent out (1+ (so-depth opts)) opts))
                  (%emit-injected-meta out method (so-encoding opts)
                                       (so-media-type opts) (so-character-map opts)
                                       (%html5-meta-charset-p method opts)))
                ;; The child opts: one level deeper when indenting here;
                ;; indent OFF for everything under a formatted element
                ;; (its descendants are inside it too, Serialization 3.1 §6.1.4 @descendants-inside-too).
                (let* ((child-opts (%child-ser-opts opts formatted indent-here raw-text))
                       (last-inline (%emit-element-children
                                     out pd children cache inner opts child-opts
                                     indent-here htmlish cdata raw-text
                                     inject-meta)))
                  ;; the end tag's indent: not after an inline last child
                  (when (and indent-here (not last-inline))
                    (%put-newline-indent out (so-depth opts) opts)))
                (%put-latin out "</")
                (%put-octets out name)
                (%put out +byte-gt+))))))
      (:text (%emit-text-record out pd i opts canonical))
      (:comment
       (when (or (not canonical) (so-with-comments opts))
         (%put-latin out "<!--")
         (multiple-value-bind (buffer off len) (%record-slice pd i)
           (%check-comment-slice buffer off len "comment" opts)
           (%put-slice out buffer off len nil nil))
         (%put-latin out "-->")))
      (:processing-instruction (%emit-processing-instruction out pd i cache opts))
      ((:attribute :namespace) nil))))

(defun %emit-text-record (out pd i opts canonical)
  "Text record I: raw when its escaping is disabled (XSLT 3.0 §26.2,
   PD-RAW-TEXT: `the normal action of the serializer to escape special
   characters such as & and < is suppressed'), a CDATA section when an XSLT
   4.0 cdata request marked it (%CDATA-TEXT-P), else escaped. Its own
   function so %EMIT-RECORD's dispatch stays one call per node kind (the cc
   ratchet, 2026-10-22)."
  (multiple-value-bind (buffer off len) (%record-slice pd i)
    (cond ((gethash i (pd-raw-text pd))
           (%put-slice out buffer off len nil nil))
          ((%cdata-text-p pd i opts)
           (%put-cdata-slice out buffer off len opts))
          (t (%put-text-slice out buffer off len opts canonical)))))

(defun %emit-processing-instruction (out pd i cache opts)
  "A processing instruction by the method's rule: as an HTML comment under
   the html method with HTML5 and Serialization 4.0 (%EMIT-HTML5-PI), else
   as XML writes one (%EMIT-PI-NODE). Its own function so %EMIT-RECORD's
   dispatch stays one call per node kind (the cc ratchet, 2026-10-14)."
  (if (%html5-pi-comment-p (so-method opts) (so-rules-40 opts) (so-html4 opts))
      (%emit-html5-pi out pd i cache)
      (%emit-pi-node out pd i cache opts)))

(defun %emit-pi-node (out pd i cache opts)
  "A processing instruction as XML writes one, with the html method's
   terminator below HTML5 (%PI-TERMINATOR)."
       (%put-latin out "<?")
       (%put-octets out (%qname-octets pd i cache))
       (multiple-value-bind (buffer off len) (%record-slice pd i)
         (%check-comment-slice buffer off len "processing instruction" opts)
         (when (plusp len)
           (%put out 32)
           (%put-slice-pi out buffer off len (%pi-data-dirty-p buffer off len))))
       (%put-latin out (%pi-terminator (so-method opts))))

(defun %emit-html5-pi (out pd i cache)
  "A processing instruction under the HTML method with HTML5, by
   spec:ser-40#HTML_COMMENTS_AND_PIS “Writing Comments and Processing Instructions”: `With HTML5, a processing instruction must be
   written as an HTML comment, in the form <!--?target data?-->. Here
   target is the name of the processing instruction, and data is its
   string value; they are separated by a single space, but this omitted in
   the case where data is zero-length. If either the name or the string
   value of the processing instruction contains two adjacent hyphens, they
   must be separated in the output by a single space.'"
  (%put-latin out "<!--?")
  (%put-hyphen-separated out (%qname-octets pd i cache))
  (multiple-value-bind (buffer off len) (%record-slice pd i)
    (when (plusp len)
      (%put out 32)
      (%put-hyphen-separated out (subseq buffer off (+ off len)))))
  (%put-latin out "?-->"))

(defun %put-hyphen-separated (out octets)
  "OCTETS, with a space written between every two adjacent hyphens."
  (loop for k from 0 below (length octets)
        for b = (aref octets k)
        do (%put out b)
           (when (and (= b 45) (< (1+ k) (length octets)) (= (aref octets (1+ k)) 45))
             (%put out 32))))

(defun %hyphen-separated-string (string)
  "STRING with a space written between every two adjacent hyphens — the rule
   %PUT-HYPHEN-SEPARATED applies to a record's octets, for the octet sink,
   whose processing instructions arrive as strings. spec:ser-40#HTML_COMMENTS_AND_PIS “Writing Comments and Processing Instructions”:
   `If either the name or the string value of the processing instruction
   contains two adjacent hyphens, they must be separated in the output by a
   single space.' (afl-lz L7, 2026-10-15)"
  (with-output-to-string (s)
    (loop for k from 0 below (length string)
          for c = (char string k)
          do (write-char c s)
             (when (and (char= c #\-) (< (1+ k) (length string)) (char= (char string (1+ k)) #\-))
               (write-char #\Space s)))))

(defun %emit-text-method (out pd node character-map map-lead-bytes &optional opts)
  "The `text` output method (Serialization §8): the character data of the result,
   concatenated, with no markup and no escaping. Everything else in
   the tree contributes nothing.

   CHARACTER-MAP still applies to text output — section 20's character
   maps are a substitution over serialised CONTENT, not a markup rule,
   and text method still serialises content (it is markup, doctype,
   and indentation the method has none of). Confirmed against the
   XSLT30TS corpus: character-map-012's own stylesheet comment is
   \"test character maps with method='text'\", asserting a substituted
   answer. MAP-LEAD-BYTES gates the same way the XML branch's
   attribute/text emission does, via %MAP-MIGHT-APPLY-P — the common
   case (no character-map, or one that doesn't cover this slice's
   bytes) keeps the zero-copy %PUT-SLICE path."
  (ecase (%piece-kind node)
    ((:document :element)
     (dolist (child (%piece-children node))
       (%emit-text-method out pd child character-map map-lead-bytes opts)))
    (:text
     (multiple-value-bind (buffer off len) (%record-slice pd (pn-index node))
       (cond
         ;; Serialization 3.1 §11 (spec:ser-31#character-maps): a mapped
         ;; character is not output, its replacement is — `A serialization
         ;; error [err:SERE0008] occurs if character mapping causes the
         ;; output of a string containing a character that cannot be
         ;; represented in the encoding'. %PUT-MAPPED judges each
         ;; replacement and each unmapped run, so the slice's ORIGINAL
         ;; characters are not judged first (internal record of 2026-11-13, decision of 2026-11-12: they
         ;; were, and a map replacing an unencodable character was SERE0008
         ;; here while the octet sink's text method wrote it).
         ((%map-might-apply-p map-lead-bytes buffer off len)
          (%put-slice-mapped-text out buffer off len character-map opts))
         (t
          ;; Serialization 3.1 §8.1.3: text has no character references —
          ;; `the serializer MUST signal a serialization error [err:SERE0008]'.
          (let ((repertoire (and opts (so-repertoire opts))))
            (when (and repertoire (%slice-has-high-byte-p buffer off len))
              (loop for c across (%slice-string buffer off len opts)
                    when (and (>= (char-code c) 128) (not (funcall repertoire (char-code c))))
                      do (error "err:SERE0008 — the text output method cannot represent U+~4,'0X in the output encoding"
                                (char-code c)))))
          (cond
            ;; Serialization 3.1 §8.1.9: the form applies to text output too.
            ((and opts (so-normalization opts) (%slice-has-high-byte-p buffer off len))
             (%put-utf8 out (%slice-string buffer off len opts)))
            (t (%put-slice out buffer off len nil nil)))))))
    ((:comment :processing-instruction :attribute :namespace) nil)))

(defun %document-element-name (pd node cache)
  "The QName octets of NODE's document element, for the DOCTYPE. NIL
   when there is no element to name — a DOCTYPE without one would be
   ill-formed, so the declaration is simply not written."
  (let ((elem (if (eq (node-type node) :element)
                  node
                  (find :element (child-nodes node) :key #'node-type))))
    (and elem (%qname-octets pd (pn-index elem) cache))))

(defun %put-declaration (out version encoding standalone)
  (%put-latin out "<?xml version=\"")
  (%put-latin out (or version "1.0"))
  (%put-latin out "\" encoding=\"")
  (%put-latin out (or encoding "UTF-8"))
  (%put out +byte-quot+)
  (case standalone
    (:yes (%put-latin out " standalone=\"yes\""))
    (:no  (%put-latin out " standalone=\"no\"")))
  (%put-latin out "?>"))

(defun %document-element (node)
  "NODE's document element: NODE itself when it is one, else its first
   element child; NIL when there is none."
  (if (eq (node-type node) :element)
      node
      (find :element (child-nodes node) :key #'node-type)))

(defun %html-version-5-p (s)
  "Is S, a decimal as written, the value 5.0? `5', `5.0', `5.00', `+5'
   all are (Serialization 3.1 §7.4.1: the requested HTML version has
   the lexical form of a decimal); NIL for NIL and for anything else."
  (when s
    (let* ((s (string-trim " " s))
           (s (if (and (plusp (length s)) (char= (char s 0) #\+)) (subseq s 1) s))
           (dot (position #\. s))
           (int (string-left-trim "0" (if dot (subseq s 0 dot) s)))
           (frac (if dot (subseq s (1+ dot)) "")))
      (and (equal int "5")
           (every (lambda (c) (char= c #\0)) frac)))))

(defun %html-version-below-5-p (s)
  "Is S, a decimal as written, a value below 5.0 — `4.0', `4.01', `4',
   `3.2'? NIL for NIL (no version given) and for anything that is not
   a decimal's digits. Serialization 3.1 §7.1's `the value of the
   requested HTML version is less than 5.0'."
  (when s
    (let* ((s (string-trim " " s))
           (s (if (and (plusp (length s)) (char= (char s 0) #\+)) (subseq s 1) s))
           (dot (position #\. s))
           (int (if dot (subseq s 0 dot) s)))
      (and (plusp (length int))
           (every #'digit-char-p int)
           (every #'digit-char-p (if dot (subseq s (1+ dot)) ""))
           (< (parse-integer int) 5)))))

(defun %doctype-kind (method public system html-version version local &optional uri)
  "Which DOCTYPE the document with element LOCAL gets under METHOD:
   :IDS (public and/or system identifiers), :HTML5 (`<!DOCTYPE html>'),
   or NIL. Serialization 3.1 §5.1.7 (xml; §6.1.7 @xhtml-routes-here sends xhtml here
   otherwise): `The doctype-public parameter MUST be ignored unless the
   doctype-system parameter is specified.' Serialization 3.1 §7.4.6
   (html): `If the
   doctype-public or doctype-system parameters are specified, then the
   HTML output method MUST output a document type declaration … If the
   value of the requested HTML version is 5.0, the doctype-public and
   doctype-system serialization parameters are both absent, the first
   element node child of the document node … is to be serialized as an
   HTML element, the local part of the QName of which is equal to the
   string HTML, without regard to case … MUST output a document type
   declaration, with no public or system identifier.' Serialization
   3.1 §6.1.7 @xhtml-doctype (xhtml):
   `If the value of the html-version serialization parameter is 5.0,
   the doctype-system serialization parameter is absent, [and the
   element is html] … MUST output a document type declaration
   immediately before the first element, with no public or system
   identifier.' Serialization 3.1 §7.4.1: the requested version is
   html-version, else
   version — the html method alone reads version this way.

   URI, the element's namespace when the caller knows it, is the
   `recognized as an HTML element' half of both rules: an `html' in an
   alien namespace is no HTML element and gets no DOCTYPE (XSLT30TS
   output-0214/0215). For the xhtml method that is %XHTML-RECOGNIZED-P
   (html-version is 5.0 here); for html, the no-namespace or XHTML
   element Serialization 3.1 §7.1 serializes as HTML."
  (let ((html-p (and local (%ascii-equal local "html"))))
    (case method
      (:html (cond ((or public system) :ids)
                   ((and html-p (%html-version-5-p (or html-version version))
                         (or (null uri) (zerop (length uri))
                             (string= uri "http://www.w3.org/1999/xhtml")))
                    :html5)))
      (:xhtml (cond ((and html-p (null system) (%html-version-5-p html-version)
                          (or (null uri) (%xhtml-recognized-p uri t)))
                     :html5)
                    (system :ids)))
      (t (and system :ids)))))

(defun %system-literal-quote (system)
  "The quote a SystemLiteral for SYSTEM takes — XML 1.0 §2.3 [11]: \"…\"
   holds no `\"', '…' no `''. A value with a double quote goes in single
   quotes (XSLT30TS output-0311, `ABC\"DEF')."
  (if (find #\" (or system "")) "'" "\""))

(defun %put-doctype-decl (out name kind public system)
  "The DOCTYPE of KIND (%DOCTYPE-KIND) for the element named NAME."
  (%put-latin out "<!DOCTYPE ")
  (%put-octets out name)
  (ecase kind
    (:html5)
    (:ids
     (let ((q (%system-literal-quote system)))
       (cond
         ;; Serialization 3.1 §7.4.6 (html): `if the doctype-system
         ;; parameter is also specified, it MUST also output the
         ;; specified system identifier following the public
         ;; identifier' — and nothing after it otherwise. Only the html
         ;; method comes here with a public identifier alone
         ;; (%DOCTYPE-KIND).
         (public (%put-latin out " PUBLIC \"")
                 (%put-utf8 out public)
                 (%put-latin out "\"")
                 (when system
                   (%put-latin out " ")
                   (%put-latin out q)
                   (%put-utf8 out system)
                   (%put-latin out q)))
         (t (%put-latin out " SYSTEM ")
            (%put-latin out q)
            (%put-utf8 out system)
            (%put-latin out q))))))
  (%put out +byte-gt+))

(defun %put-byte-order-mark (out byte-order-mark encoding)
  "Serialization 3.1 §3: `whether the serialized sequence of octets is
   to be preceded by a Byte Order Mark' — U+FEFF as UTF-8 here; a
   non-UTF-8 Unicode target re-encodes it with the rest."
  (when (and byte-order-mark (%bom-encoding-p encoding))
    (%put out #xEF) (%put out #xBB) (%put out #xBF)))

(defun %effective-html-version (method html-version serialization-40
                                &optional version)
  "HTML-VERSION as given, or the default where Serialization 4.0 sets one:
   spec:ser-40#xhtml-output “XHTML Output Method”, `The default value of the html-version serialization parameter for
   this method is 5.0' (Issue 1889: `The default HTML version is now 5') —
   the xhtml method under 4.0's rules with html-version absent is HTML5:
   its DOCTYPE, prefix normalization and void elements follow (QT4
   Serialization-xhtml-71, -74; the H2 queue, 2026-10-14). And the html
   method's: spec:ser-40#html-output “HTML Output Method”, `The requested
   HTML version is the value of the html-version serialization parameter if
   present; otherwise the value of the version serialization parameter if
   present; otherwise 5.0' (internal record of 2026-12-04; QT4 Serialization-html-64).
   VERSION is the version parameter. The octet sink has none: its html-version
   is the requested version, so absent it is 5.0 there too, and the two
   serializers write one answer (i414; the sink kept no default until then)."
  (if (and serialization-40 (null html-version)
           (or (eq method :xhtml)
               (and (eq method :html) (null version))))
      "5.0"
      html-version))

(defun %requested-html-version (method html-version version)
  "Serialization 3.1 §7.4.1, the html method: `If the html-version
   serialization parameter is not absent, the requested HTML version is
   the value of the html-version serialization parameter; otherwise, it
   is the value of the version serialization parameter.' The xhtml
   method reads html-version alone (Serialization 3.1 §6), and for it
   VERSION is XML's."
  (if (eq method :html) (or html-version version) html-version))

(defun %prefix-normalization-p (method html-version)
  "Serialization 3.1 §6: prefix normalization applies under the xhtml
   method when html-version is 5.0 — and Serialization 3.1 §7.1 asks the same of the html
   method: `if the requested HTML version is 5.0, any element node that
   has a prefix and is in the XHTML namespace, MathML namespace, or SVG
   namespace MUST be serialized with an unprefixed element name'
   (XSLT30TS output-0602a/0602b/0603a; html-version is what both
   serializers carry)."
  (and (member method '(:xhtml :html)) (%html-version-5-p html-version)))

(defun %place-doctype (out opts owed now-p)
  "OWED, the DOCTYPE (name kind public system) or NIL: written at once
   when NOW-P (the node serialized IS the element), else held in OPTS
   for %EMIT-RECORD's document loop to write immediately before the
   first element child. A newline after it only when indenting:
   spec:ser-40#HTML_DOCTYPE “HTML Output Method: doctype-system and
   doctype-public”, `it must be serialized immediately before the first
   element', and the XML and XHTML methods' sections the same (internal record of 2026-12-04; the
   octet sink's %O-PLACE-DOCTYPE the same, and the XML declaration's newline is
   the same rule's)."
  (cond ((null owed))
        (now-p (destructuring-bind (name kind public system) owed
                 (%put-doctype-decl out name kind public system)
                 (when (so-indent opts) (%put out +byte-lf+))))
        (t (setf (so-pending-doctype opts) owed))))

(defun %put-pending-doctype (out opts)
  "Write and clear the DOCTYPE OPTS owes to the first element, a newline
   after it only when indenting (%PLACE-DOCTYPE)."
  (destructuring-bind (name kind public system) (so-pending-doctype opts)
    (%put-doctype-decl out name kind public system)
    (when (so-indent opts) (%put out +byte-lf+))
    (setf (so-pending-doctype opts) nil)))

(defun %bom-encoding-p (encoding)
  "Serialization 3.1 §3: the byte-order-mark parameter `is ignored' when
   `the encoding defines no Byte Order Mark' — the Unicode encodings
   define one, nothing else here does."
  (and encoding (>= (length encoding) 3)
       (string-equal "UTF" encoding :end2 3)))

(defun piece-to-xml-octets (node &key declaration
                                      (method :xml)
                                      (omit-xml-declaration nil omitp)
                                      version
                                      (encoding "UTF-8")
                                      standalone
                                      character-map
                                      doctype-public
                                      doctype-system
                                      cdata-section-elements
                                      indent
                                      (include-content-type t)
                                      declared-encoding
                                      media-type
                                      html-version
                                      byte-order-mark
                                      escape-uri-attributes
                                      normalization-form
                                      suppress-indentation
                                      undeclare-prefixes
                                      serialization-40
                                      indent-unit
                                      line-ending)
  "NODE and its subtree serialised, as a simple octet vector.

   DECLARED-ENCODING, when given, is the name written into the XML
   declaration and the html/xhtml Content-Type meta while ENCODING
   still decides the bytes — for the caller that wants a STRING
   (SERIALIZE-PIECE-RESULT) but whose xsl:output named an encoding the
   eventual byte stream will use (validation-0201, 2026-09-06). Absent,
   ENCODING is declared, as before.

   No cxml, no cxml-stp, no fxml — a piece document can leave the
   system without loading a boundary library.

   TIER 2 PARAMETERS. METHOD is :XML or :TEXT. :HTML and :XHTML are
   NOT accepted and signal: their rules (void elements, meta
   injection, HTML escaping) live in the proxy-chain serialiser under
   src/xslt/serializer/, and answering to them here would give the
   engine two serialisers to keep in step. Refusing is the honest
   answer — a caller who needs HTML has SERIALIZE-RESULT.

   CHARACTER-MAP is a hash table (character -> replacement string),
   pre-resolved by the caller — this file never learns what an
   xsl:character-map element is or how `use-character-maps` names one;
   XSLT-OUTPUT-SPEC and stylesheet lookup are SERIALIZE-PIECE-RESULT's
   job, one layer up. Applies to both :XML and :TEXT output.

   DECLARATION is the pre-Tier-2 spelling of (NOT OMIT-XML-DECLARATION)
   and still works; OMIT-XML-DECLARATION wins where both are supplied.
   The default remains NO declaration, because the original ask was
   for data rather than a document and existing callers depend on it.

   ENCODING other than UTF-8 costs the zero-copy property: the buffer
   is decoded and re-encoded once at the end. Stated here rather than
   discovered — everything upstream is byte-native precisely to avoid
   that round trip.

   Comment and PI content is emitted UNESCAPED, which is correct: XML
   has no escape mechanism inside either, and the values are already
   constrained (no `--` in a comment, no `?>` in a PI) by whatever put
   them there.

   Serialization 4.0's canonical is PIECE-TO-CANONICAL-XML-OCTETS's."
  (setf html-version (%effective-html-version method html-version serialization-40 version))
  ;; at *SAFETY* 2, the size contract between the piece builder and here
  (check-serializer-size-contract node)
  (let* ((out (%xml-out))
         ;; the html method's `version' is HTML's, not XML's: no XML
         ;; version (NIL) governs it (%CONTROL-REFERENCE-TEXT)
         (*output-xml-version* (if (eq method :html) nil (or version "1.0")))
         (pd (pn-document node))
         (cache (make-hash-table :test 'eql))
         (utf8-p (or (null encoding) (string-equal encoding "UTF-8")))
         ;; Serialization 3.1 §5.1.3: what the DECLARED encoding can hold
         ;; decides the character references (the bytes may be UTF-8 for
         ;; a caller that wants a string; the document still claims the
         ;; declared encoding, and a reader will decode it as that).
         (repertoire (%encoding-repertoire (or declared-encoding encoding))))
    (%put-byte-order-mark out byte-order-mark (or declared-encoding encoding))
    (if (eq method :text)
        ;; No markup, so no declaration, no DOCTYPE, no indentation —
        ;; every other parameter here describes markup this method does
        ;; not produce. CHARACTER-MAP is the one exception: it is a
        ;; content substitution, not a markup rule, and still applies.
        (%emit-text-method out pd node character-map (%map-lead-bytes character-map)
                           (make-ser-opts :repertoire repertoire
                                          :normalization (%normalization-keyword normalization-form method)))
        (let ((emit-decl (and
                          ;; Serialization §7: an HTML4 document must not start with
                          ;; an XML declaration, whatever the spec says.
                          (not (eq method :html))
                          (if omitp
                              (not omit-xml-declaration)
                              declaration))))
          (when emit-decl
            (%put-declaration out version (or declared-encoding encoding) standalone))
          ;; A newline after the declaration only when indenting: no
          ;; sentence asks for one, and the XSLT30TS catalogue's one
          ;; strict pattern (output-0721, `<\?xml[^<]+><test>') forbids it;
          ;; every other pattern around a declaration tolerates either.
          (when (and emit-decl indent) (%put out +byte-lf+))
          ;; The DOCTYPE (%DOCTYPE-KIND: identifiers, or html5's bare
          ;; one) goes `immediately before the first element' — owed to
          ;; %EMIT-RECORD's document loop, so a comment or PI before the
          ;; element precedes it (output-0233); written here at once
          ;; when NODE is itself the element.
          (let* ((elem (%document-element node))
                 (opts (make-ser-opts :cdata-elements cdata-section-elements
                                      :indent indent
                                      :indent-unit (%serialization-indent-unit indent-unit)
                                      :method method
                                      :include-content-type include-content-type
                                      :media-type media-type
                                      :encoding (or declared-encoding encoding "UTF-8")
                                      :character-map character-map
                                      :map-lead-bytes (%map-lead-bytes character-map)
                                      :prefix-normalization
                                      (%prefix-normalization-p
                                       method (%requested-html-version method html-version version))
                                      :html4
                                      (and (eq method :html)
                                           (%html-version-below-5-p
                                            (%requested-html-version method html-version version)))
                                      :escape-uri-attributes escape-uri-attributes
                                      :suppress-indentation suppress-indentation
                                      :undeclare-prefixes undeclare-prefixes
                                      :rules-40 serialization-40
                                      :repertoire repertoire
                                      :normalization (%normalization-keyword normalization-form method)))
                 ;; The DOCTYPE names the element AS WRITTEN — `html', not
                 ;; `h:html', under prefix normalization (output-0211).
                 (name (and elem (%element-name-octets pd (pn-index elem) cache opts)))
                 (kind (and name (multiple-value-bind (prefix local uri)
                                     (%qname-parts pd (pn-index elem))
                                   (declare (ignore prefix))
                                   (%doctype-kind method doctype-public doctype-system
                                                  html-version version local uri))))
                 (owed (and kind (list name kind doctype-public doctype-system))))
            ;; Serialization's fully-normalized: NFC (OPTS' keyword, from the
            ;; one door) and no relevant construct beginning with a composing
            ;; character — judged over the tree before a byte of it is written
            (when (%fully-normalized-form-p normalization-form)
              (%refuse-composing-starts node character-map))
            (%place-doctype out opts owed (eq node elem))
            ;; The starting scope is the `xml` prefix, which XML binds
            ;; permanently and which must never be declared.
            (%emit-record out pd node cache
                          (list (cons "xml" "http://www.w3.org/XML/1998/namespace"))
                          opts))))
    ;; spec:ser-40#XML_LINE-ENDING “XML Output Method: line-ending” line-ending, on the UTF-8 bytes before the
    ;; encoding is applied (%LINE-ENDED, the one owner)
    (let ((octets (%line-ended (coerce out '(simple-array (unsigned-byte 8) (*)))
                               (%serialization-line-ending line-ending))))
      (%finish-octets octets utf8-p encoding normalization-form))))

(defun %serialization-indent-unit (value &optional (fail (lambda (m) (error "err:~A" m))))
  "THE ONE READER of the indent-unit serialization parameter (Serialization
   4.0 spec:ser-40#XML_INDENT-UNIT “XML Output Method: indent-unit”, and the table of parameters): VALUE as the string written per
   level of indentation, or NIL when VALUE is NIL (absent). `The indent unit
   is either a sequence of zero or more space characters (U+0020 (SPACE))
   or a sequence of zero or more tabs (U+0009 (TAB)). For readability, a tab
   can be expressed using the two-character sequence \\t' — so spaces only,
   or tabs and `\\t' only; anything else is [err:SEPM0016], `if a parameter
   value is invalid for the given parameter'."
  (when value
    (if (every (lambda (c) (char= c #\Space)) value)
        value
        (with-output-to-string (o)
          (loop with i = 0 while (< i (length value))
                do (cond ((char= (char value i) #\Tab) (write-char #\Tab o) (incf i))
                         ((and (char= (char value i) #\\) (< (1+ i) (length value))
                               (char= (char value (1+ i)) #\t))
                          (write-char #\Tab o) (incf i 2))
                         (t (funcall fail (format nil "SEPM0016 — indent-unit ~S is neither spaces nor tabs (spec:ser-40#XML_INDENT-UNIT “XML Output Method: indent-unit”)" value))
                            (return))))))))

(defun %serialization-line-ending (value &optional (fail (lambda (m) (error "err:~A" m))))
  "THE ONE READER of the line-ending serialization parameter (Serialization
   4.0 spec:ser-40#XML_LINE-ENDING “XML Output Method: line-ending”): VALUE as the line-end string, or NIL when absent. The table
   of parameters: one of LF, CR LF and CR, `Each of these may be written
   either literally or using the two-character escapes \\n and \\r'; anything
   else is [err:SEPM0016]."
  (when value
    (let ((crlf (coerce '(#\Return #\Newline) 'string)))
      (cond ((member value (list (string #\Newline) "\\n") :test #'string=) (string #\Newline))
            ((member value (list (string #\Return) "\\r") :test #'string=) (string #\Return))
            ((member value (list crlf "\\r\\n") :test #'string=) crlf)
            (t (funcall fail (format nil "SEPM0016 — line-ending ~S is not LF, CR LF or CR (spec:ser-40#XML_LINE-ENDING “XML Output Method: line-ending”)" value)))))))

(defun %line-ended (octets line-ending)
  "OCTETS (UTF-8, or a string) with every U+000A replaced by LINE-ENDING (a
   string from %SERIALIZATION-LINE-ENDING, or NIL for no change).
   spec:ser-40#XML_LINE-ENDING “XML Output Method: line-ending”: `every newline character (U+000A (NEWLINE))
   that the serializer would otherwise emit, including newline characters
   that occur in the content being serialized, must be replaced by this
   string' — after character mapping and escaping (`A U+000A (NEWLINE) in
   an attribute value, serialized as &#xA;, [is] not affected, since
   escaping precedes end-of-line adjustment'). So a raw newline in a
   serializer's finished output is exactly such a newline: THE ONE OWNER,
   applied once to each serializer's final output (the tree serializer, the
   octet sink's chunks, the JSON and adaptive methods' strings)."
  (cond
    ((or (null line-ending) (string= line-ending (string #\Newline))) octets)
    ((stringp octets)
     (if (not (find #\Newline octets))
         octets
         (with-output-to-string (o)
           (loop for c across octets
                 do (if (char= c #\Newline) (write-string line-ending o) (write-char c o))))))
    ((not (find 10 octets)) octets)
    (t
     (let* ((le (map '(vector (unsigned-byte 8)) #'char-code line-ending))
            (out (make-array (+ (length octets) (* (1- (length le)) (count 10 octets)))
                             :element-type '(unsigned-byte 8)))
            (k 0))
       (loop for b across octets
             do (if (= b 10)
                    (loop for x across le do (setf (aref out k) x) (incf k))
                    (progn (setf (aref out k) b) (incf k))))
       out))))

(defun %normalization-keyword (form &optional (method :xml))
  "THE ONE DOOR for the normalization-form parameter: FORM (NFC, NFD, NFKC,
   NFKD, fully-normalized, none) under output METHOD as
   TEXT:OWNED-NORMALIZE's keyword (the owned Unicode, internal record of 2026-12-08); NIL for none; `[err:SESU0011]'
   for a form the serializer does not support. Every path that reads the
   parameter asks here — PIECE-TO-XML-OCTETS, the octet sink, XSLT's
   CHECK-SERIALIZATION-PARAMETERS (xsl:output, xsl:result-document,
   fn:serialize, a query's output declarations), the JSON and CSV writers —
   so no second list of forms exists (internal record of 2026-10-30).

   fully-normalized is Serialization's, not F&O's: NFC, and then a CHECK
   that %FULLY-NORMALIZED-FORM-P switches on and %REFUSE-COMPOSING-START
   makes. It is NOT TEXT:FULLY-NORMALIZE, whose prepended space would
   satisfy the very condition whose failure is the error. Serialization
   defines it for the xml method, and for xhtml by reference (Serialization
   3.1 §6.1.9, spec:ser-40#XHTML_NORMALIZATION-FORM “XHTML Output Method: normalization-form”); the html, text, json and csv sections require
   only `The values NFC and none', so there it is a form this serializer
   does not support. The rule is the same sentence in Serialization 3.1
   §5.1.9 `XML Output Method: the normalization-form Parameter' and
   spec:ser-40#XML_NORMALIZATION-FORM “XML Output Method: normalization-form” `XML Output Method: normalization-form', apart
   from MUST signaled / must raised:
   spec:ser-31#XML_NORMALIZATION-FORM (implements) “If this condition is not satisfied, a serialization error [err:SERE0012] MUST be signaled.”
   spec:ser-40#XML_NORMALIZATION-FORM (implements) “If this condition is not satisfied, a serialization error [err:SERE0012] must be raised.”"
  (let ((f (and form (string-upcase (string-trim " " form)))))
    (cond ((or (null f) (equal f "NONE")) nil)
          ((equal f "NFC") :nfc) ((equal f "NFD") :nfd)
          ((equal f "NFKC") :nfkc) ((equal f "NFKD") :nfkd)
          ((and (equal f "FULLY-NORMALIZED") (member method '(:xml :xhtml))) :nfc)
          (t (error "err:SESU0011 — the ~A normalization form is not supported~@[ by the ~(~A~) output method~]"
                    form (and (equal f "FULLY-NORMALIZED") method))))))

(defun %fully-normalized-form-p (form)
  "Is FORM Serialization's fully-normalized, whose check
   (%REFUSE-COMPOSING-START) follows %NORMALIZATION-KEYWORD's NFC?"
  (and form (string-equal (string-trim " " form) "fully-normalized")))

(defun %refuse-composing-start (string table what &key (normalize t))
  "THE JUDGMENT behind fully-normalized, shared by both writers (the tree's
   %REFUSE-COMPOSING-STARTS, the octet sink's %O-REFUSE-COMPOSING-START):
   `[err:SERE0012]' when STRING, the start of a relevant construct (WHAT
   names it), begins with a composing character AS WRITTEN — after
   character map TABLE and, when NORMALIZE, NFC; before escaping, so a
   composing character the encoding forces out as a reference is still
   refused (XML 1.1 §2.13 judges `after character references are
   expanded'). A first character TABLE maps is not judged: Serialization
   3.1 §11 says `If a character is mapped, then it is not subjected to …
   Unicode Normalization', and the rule's note that `the serializer does
   not check whether any character escape generated using character maps
   represents a composing character'. The composing character is
   TEXT:COMPOSING-CHARACTER-P's (XML 1.1 appendix B's definition, which F&O
   repeats).
   spec:ser-31#XML_NORMALIZATION-FORM (implements) “If the value of the parameter is fully-normalized, then no relevant construct of the parsed entity created by the serializer may start with a composing character.”
   spec:ser-40#XML_NORMALIZATION-FORM (implements) “The term relevant construct has the meaning defined in section 2.13 of [XML11].”"
  (when (and (plusp (length string))
             (not (and table (gethash (char string 0) table))))
    (let* ((end (or (and table (position-if (lambda (c) (gethash c table)) string))
                    (length string)))
           (run (if normalize
                    (cl-xml-vocabularies/text:owned-normalize (subseq string 0 end) :nfc)
                    string)))
      (when (and (plusp (length run))
                 (cl-xml-vocabularies/text:composing-character-p (char-code (char run 0))))
        (error "err:SERE0012 — normalization-form=\"fully-normalized\": ~A begins with the composing character U+~4,'0X"
               what (char-code (char run 0)))))))

(defun %refuse-composing-starts (node table)
  "fully-normalized over the tree NODE, before a byte is written: every
   relevant construct the serializer will start (XML 1.1 §2.13's list:
   `CData, CharData, content, Name, Nmtoken', and the replacement text of
   the parsed entity) judged by %REFUSE-COMPOSING-START. Character data
   starts at the beginning of the result and after every tag, comment and
   processing instruction, so in the tree it is a text node with no text
   node before it — CDATA section content is a text node too; the Names are
   element and attribute names and processing-instruction targets, which
   are written unmapped and unnormalized. Not judged, because XML 1.1 §2.13
   does not list them: attribute values (AttValue; their NMTOKEN typing is not
   the serializer's to know), comment text, processing-instruction data."
  (labels ((name (n what)
             (%refuse-composing-start (or (qualified-name n) "") nil what :normalize nil))
           (walk (children)
             (loop for previous = nil then child
                   for child in children
                   do (case (node-type child)
                        (:text
                         (unless (and previous (eq (node-type previous) :text))
                           (%refuse-composing-start (string-value child) table "character data")))
                        (:element
                         (name child "an element name")
                         (dolist (a (attributes child)) (name a "an attribute name"))
                         (walk (child-nodes child)))
                        (:processing-instruction
                         (%refuse-composing-start (or (local-name child) "") nil
                                                  "a processing-instruction target" :normalize nil))))))
    (if (eq (node-type node) :document)
        (walk (child-nodes node))
        (walk (list node)))))

(defun %finish-octets (octets utf8-p encoding normalization-form)
  "The serializer's UTF-8 OCTETS as the caller's: transcoded when the
   encoding is not UTF-8. NORMALIZATION-FORM is validated here (its
   keyword is what the writers used — [err:SESU0011] for a form the
   serializer lacks) but NOT applied to the whole result: Serialization
   3.1 §5.1.9's form is applied to CONTENT — text, attribute values,
   CDATA — slice by slice, before the encoding's repertoire decides a
   character reference. A first cut normalized the finished result and
   decomposed the attribute NAMES too, which no catalogue case accepts
   (normalize-unicode-011/013), and could not compose a reference it
   had already written (010/012)."
  (%normalization-keyword normalization-form)
  (if utf8-p
      octets
      ;; the meet (internal record of 2026-12-10): UTF-16, which Serialization 3.1 requires and
      ;; SBCL has no external format for, big-endian; a character the
      ;; encoding cannot write signals (SERE0008's ground), as SBCL's did
      (cl-xml-vocabularies/text:encode-string
       (cl-xml-vocabularies/text:decode-octets octets)
       :encoding encoding :errorp t)))

(defun piece-to-c14n-octets (node &key with-comments)
  "NODE in Canonical XML 1.0 form, as a simple octet vector.

   The point of a canonical form is that two documents which are
   EQUIVALENT serialise identically — so it is the right differential
   between two result builders that are each free to place equivalent
   namespace declarations and attributes differently. Byte comparison
   of ordinary output is too strict for that pair; counting elements
   and names is too loose.

   Implemented rather than borrowed. cxml DOES have a `:canonical`
   sink mode, and it strips the declaration and expands empty elements
   correctly, but its ordering is lexicographic by QUALIFIED NAME —
   `a=\"2\" b:k=\"3\" xmlns:a=… xmlns:b=… z=\"1\"` — where C14N puts
   namespace declarations FIRST, sorted by prefix, then attributes
   sorted by (namespace URI, local name). So it is a useful partial
   cross-check and not an oracle.

   WITH-COMMENTS selects the with-comments variant; the default is
   Canonical XML without comments.

   NOT IMPLEMENTED, and it matters for general use: no DTD default
   attributes (a piece document has no DTD), and no document-subset
   support — this canonicalises a whole subtree, not an XPath
   node-set, so it is not sufficient for XML Signature's
   `<Reference URI=\"#id\">` case."
  (let ((out (%xml-out))
        (pd (pn-document node))
        (cache (make-hash-table :test 'eql)))
    (%emit-record out pd node cache
                  (list (cons "xml" "http://www.w3.org/XML/1998/namespace"))
                  (make-ser-opts :canonical t :with-comments with-comments))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun piece-to-c14n-string (node &key with-comments)
  (cl-xml-vocabularies/text:decode-octets (piece-to-c14n-octets node :with-comments with-comments)))

(defun %refuse-relative-namespace-uris (document)
  "SERE0024 when any namespace declaration in DOCUMENT binds a relative
   URI — Canonical XML 1.1 §2.1, `implementations of XML canonicalization
   MUST report an operation failure on documents containing relative
   namespace URIs'. Relative is RFC 3986's: no `scheme \":\"' prefix
   (RFC 3986 §3.1, scheme = ALPHA *( ALPHA / DIGIT / \"+\" / \"-\" / \".\" )). An
   undeclaration (the empty string) binds nothing."
  (labels ((absolute-p (uri)
             (let ((colon (position #\: uri)))
               (and colon (plusp colon)
                    (alpha-char-p (char uri 0))
                    (every (lambda (c) (or (alphanumericp c) (find c "+-.")))
                           (subseq uri 0 colon)))))
           (walk (node)
             (when (eq (node-type node) :element)
               (dolist (binding (gethash (pn-index node) (pd-ns-declarations (pn-document node))))
                 (let ((uri (or (cdr binding) "")))
                   (when (and (plusp (length uri)) (not (absolute-p uri)))
                     (error "err:SERE0024 — canonical: the namespace URI ~S is relative ~
                             (Canonical XML 1.1 §2.1)" uri)))))
             (dolist (child (child-nodes node))
               (when (eq (node-type child) :element) (walk child)))))
    (walk document)))

(defun canonical-xml-octets (octets)
  "OCTETS — what the xml or xhtml method wrote under canonical's kept
   parameters — in canonical form: spec:ser-40#XML_CANONICAL “XML Output Method: canonical”, `The
   serializer must serialize the normalized sequence according to the rules
   specified at [Canonical XML 1.1], with the octet stream created by the
   encoding phase of serialization (4 Phases of Serialization) as the first
   parameter, and the second parameter (whether comments should be
   included) set to true.' So the octets are READ, as
   Canonical XML 1.1 §2.1 reads its octet input (`The input octet stream MUST contain a
   well-formed XML document'), and the document is written by
   PIECE-TO-C14N-OCTETS with comments — for a whole document, Canonical XML
   1.1 and 1.0 write the same octets (1.1's changes are to document subsets'
   xml: attributes). `A serialization error [err:SERE0024] results if any
   error is raised during the canonicalization process': octets that are
   not a well-formed document (QT4 serialize-xml-151, two elements), and,
   by Canonical XML 1.1 §2.1, `implementations of XML canonicalization MUST report an
   operation failure on documents containing relative namespace URIs'
   (serialize-xml-150's `local.ns'). The one owner for every door —
   PIECE-TO-XML-OCTETS and the octet sink. X40a-5, 2026-10-16."
  (let ((document (handler-case (pd-from-scaffold (scaffold-parse octets))
                    (error (e)
                      (error "err:SERE0024 — canonical: the serialized output is not a ~
                              well-formed XML document (~A)" e)))))
    (%refuse-relative-namespace-uris document)
    (piece-to-c14n-octets document :with-comments t)))

(defun piece-to-canonical-xml-octets (node &key (method :xml) normalization-form media-type
                                                html-version (include-content-type t)
                                                serialization-40)
  "NODE under Serialization 4.0's canonical, for the xml and xhtml methods
   (spec:ser-40#XML_CANONICAL “XML Output Method: canonical”, spec:ser-40#XHTML_CANONICAL “XHTML Output Method: canonical”): `If the value is true then all parameters except the
   following are ignored: normalization-form and media-type' — the xhtml
   method keeps `normalization-form, html-version, media-type, and
   include-content-type' — so NODE is written by PIECE-TO-XML-OCTETS under
   those alone, and the octets go to CANONICAL-XML-OCTETS. The tree
   serializer's door (SERIALIZE-PIECE-RESULT); the octet sink's is
   MAKE-OCTET-SINK's CANONICAL. X40a-5, 2026-10-16."
  (canonical-xml-octets
   (piece-to-xml-octets node :method method :omit-xml-declaration t
                             :normalization-form normalization-form
                             :media-type media-type
                             :html-version (and (eq method :xhtml) html-version)
                             :include-content-type (or (eq method :xml) include-content-type)
                             :serialization-40 serialization-40)))

(defun piece-to-xml-string (node &rest args &key &allow-other-keys)
  "PIECE-TO-XML-OCTETS decoded. For callers that want text; the octet
   form is the primitive and the one that avoids a round trip.

   Every PIECE-TO-XML-OCTETS keyword passes through, ENCODING
   included — which for a string result is a round trip in each
   direction and almost certainly not what the caller meant. It is
   accepted rather than filtered because refusing one keyword out of
   nine is a worse surprise than honouring it."
  (cl-xml-vocabularies/text:decode-octets (apply #'piece-to-xml-octets node args)))
