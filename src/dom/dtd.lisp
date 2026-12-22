;;;; dtd.lisp — the DTD made whole before the scanner reads it
;;;;
;;;; SCAFFOLD-SCAN reads an internal subset: general entities (internal
;;;; and external), ATTLIST defaults and ID types, NDATA. What it cannot
;;;; read is everything that makes a DTD larger than one literal subset —
;;;; an EXTERNAL subset (XML 1.0 §2.8), PARAMETER entities (§4.1
;;;; PEReference, both between declarations and inside them), and
;;;; conditional sections (§3.4). This file supplies exactly that, as a
;;;; REWRITE AT THE DOOR: the DOCTYPE declaration is replaced by an
;;;; equivalent one with no external identifier and no parameter entity
;;;; in it — the internal subset's declarations, then the external
;;;; subset's, every `%name;' expanded and every IGNORE section gone —
;;;; and the scanner reads that with the code it already has.
;;;;
;;;; The same idiom as %TO-UTF8's transcode: one conversion at the door
;;;; beats a second DTD reader inside a 1,300-line scanner. Order is the
;;;; semantics: §2.8 has the internal subset "considered to occur before
;;;; the external subset", and §4.2 binds the FIRST declaration of a name,
;;;; so concatenating in that order is the precedence rule, and the
;;;; scanner's own first-binding does the rest.
;;;;
;;;; WHAT IS NOT DONE is refused by NOT REWRITING: an external subset
;;;; that is not a local file, that cannot be read, or that uses a
;;;; parameter entity nobody declared leaves the bytes exactly as they
;;;; were, and the scanner's own posture applies — an external subset it
;;;; does not read, and the refusals it names for entity declarations and
;;;; defaults alongside one. §4.4.3 lets a non-validating processor not
;;;; read an external subset; what it may not do is read HALF of one.

(in-package #:cl-xml-vocabularies/dom)

(define-condition dtd-not-rewritten (error)
  ((reason :initarg :reason :reader dtd-not-rewritten-reason))
  (:report (lambda (c s) (format s "DTD not rewritten: ~a" (dtd-not-rewritten-reason c))))
  (:documentation "Signalled inside %DTD-FLATTEN for everything that
   stops the rewrite; caught there, and the original bytes stand."))

(defparameter *dtd-expansion-limit* (* 8 1024 1024)
  "Characters of parameter-entity replacement text one DOCTYPE may
   expand into. The same concern as a general-entity bomb (§4.1's
   'billion laughs' shape works through `%' as well as `&'): past this,
   the rewrite is abandoned.")

(defun %dtd-refuse (fmt &rest args)
  (error 'dtd-not-rewritten :reason (apply #'format nil fmt args)))

(define-condition dtd-malformed (error)
  ((reason :initarg :reason :reader dtd-malformed-reason))
  (:report (lambda (c s) (format s "DTD not well-formed: ~a" (dtd-malformed-reason c))))
  (:documentation "Signalled inside %DTD-FLATTEN when the DTD it READ is
   not well-formed, as distinct from DTD-NOT-REWRITTEN, which says it could
   not read it (an unreachable or undecodable external subset, a parameter
   entity nobody declared). The two used to be one condition, so a
   malformed but readable external subset fell back to the original bytes
   and the scanner — which does not read an external subset — accepted the
   document (narrative scaffold-wellformedness-2026-10). %DTD-FLATTEN turns
   this one into a SCAFFOLD-ERROR at the DOCTYPE."))

(defun %dtd-malformed (fmt &rest args)
  (error 'dtd-malformed :reason (apply #'format nil fmt args)))

(defvar *df-internal-frame* nil
  "The bottom frame of %DF-RUN while it reads the INTERNAL subset, else
   NIL. XML 1.0 §2.8, WFC: PEs in Internal Subset — \"In the internal DTD
   subset, parameter-entity references MUST NOT occur within markup
   declarations\" — so a reference read inside a declaration from THIS
   frame is refused, while one read from a parameter entity's own text
   (included between declarations) is not. A special rather than a
   DTD-FLATTENER slot: the flattener is per call and the run is one
   dynamic extent.")

(defvar *df-standalone* nil
  "True while %DTD-FLATTEN rewrites the DOCTYPE of a document whose XML
   declaration says standalone='yes'. XML 1.0 §4.1, WFC: Entity Declared —
   \"In a document without any DTD, a document with only an internal DTD
   subset which contains no parameter entity references, or a document
   with \"standalone='yes'\", for an entity reference that does not occur
   within the external subset or a parameter entity, the Name given in the
   entity reference MUST match that in an entity declaration that does not
   occur within the external subset or a parameter entity\" — so the
   rewrite leaves out a general entity declared in either
   (%DF-ENTITY-DECL), and a reference to one is refused as undeclared
   (W3C not-wf-sa03, ibm32n09, ibm68n06).")

(defun %doctype-end (octets start)
  "The index just past the `>' that closes the DOCTYPE declaration at
   START in OCTETS, stepping over quoted literals, comments and the
   internal subset's brackets — or NIL if it never closes."
  (let ((n (length octets)) (i (+ start 9)) (depth 0))
    (loop while (< i n)
          do (let ((b (aref octets i)))
               (cond ((or (= b 34) (= b 39))
                      (let ((close (position b octets :start (1+ i))))
                        (unless close (return nil))
                        (setf i close)))
                     ((and (= b 60) (< (+ i 3) n)
                           (= (aref octets (1+ i)) 33) (= (aref octets (+ i 2)) 45)
                           (= (aref octets (+ i 3)) 45))
                      (let ((close (search #(45 45 62) octets :start2 (+ i 4))))
                        (unless close (return nil))
                        (setf i (+ close 2))))
                     ((= b 91) (incf depth))
                     ((= b 93) (decf depth))
                     ((and (= b 62) (<= depth 0)) (return (1+ i)))))
             (incf i))))

(defun %prolog-open-at (bytes i n)
  "What opens at I in BYTES below N, for %PROLOG-WALK: :COMMENT (`<!--'),
   :DOCTYPE (`<!DOCTYPE') or :PI (`<?', the XML declaration among them);
   :PENDING when BYTES end at I or part-way through one of those openers,
   so it is not yet known to be anything else; NIL for anything else —
   the end of the prolog. Split from the walk (2026-10-21) when the
   pending answer, the bounded reader's, took it over the complexity
   threshold."
  (let ((pending nil))
    (loop for (s . kind) in '(("<!--" . :comment) ("<!DOCTYPE" . :doctype) ("<?" . :pi))
          for len = (min (length s) (- n i))
          when (loop for k below len always (= (aref bytes (+ i k)) (char-code (char s k))))
            do (if (= len (length s))
                   (return-from %prolog-open-at kind)
                   (setf pending :pending)))
    pending))

(defun %prolog-walk (bytes)
  "Walk BYTES' prolog — a byte-order mark, then white space, comments, PIs
   (the XML declaration among them) and a DOCTYPE, XML 1.0 §2.8 [22]-[28] —
   and answer (values DOCTYPE-START DOCTYPE-END PROLOG-END): the first
   DOCTYPE's span (NIL NIL when there is none; START and a NIL END when it
   never closes), and the offset of the first thing that is none of those —
   the document element's `<', or whatever stands in its place — or NIL when
   BYTES end inside the prolog.

   ONE WALK for two questions: %PROLOG-DOCTYPE-SPAN's (where is the DOCTYPE
   to rewrite) and the bounded reader's (OPEN-OCTET-WINDOW, 2026-10-21: is
   the prolog whole yet, so the head it prepares holds the DOCTYPE entire)."
  (let ((n (length bytes)) (i 0) (dstart nil) (dend nil))
    (flet ((skip-past (s)
             (let ((p (search (map 'vector #'char-code s) bytes :start2 i)))
               (setf i (if p (+ p (length s)) nil)))))
      (when (and (>= n 3) (= (aref bytes 0) #xEF) (= (aref bytes 1) #xBB) (= (aref bytes 2) #xBF))
        (setf i 3))
      (loop
        (loop while (and (< i n) (member (aref bytes i) '(32 9 10 13))) do (incf i))
        (case (%prolog-open-at bytes i n)
          (:comment (skip-past "-->"))
          (:doctype
           (let ((end (%doctype-end bytes i)))
             (unless dstart (setf dstart i dend end))
             (setf i end)))
          (:pi (skip-past "?>"))
          ;; BYTES end inside an opener, or at I: not yet known
          (:pending (setf i nil))
          (t (return (values dstart dend i))))
        (unless i (return (values dstart dend nil)))))))

(defun %prolog-doctype-span (bytes)
  "(values START END) of the DOCTYPE declaration in BYTES' prolog —
   past a byte-order mark, the XML declaration, comments, PIs and white
   space — or NIL when the prolog has none. Stops at the first thing
   that is none of those, so a document without a DOCTYPE costs a few
   bytes of looking. The walk is %PROLOG-WALK's."
  (multiple-value-bind (start end) (%prolog-walk bytes)
    (and start end (values start end))))

(defun %dtd-absolute-path-p (path)
  "Is PATH one %READ-EXTERNAL-TEXT reads without guessing — absolute, or
   with a scheme it will refuse by name? A relative one would be read
   against the process's directory, which is no document's."
  ;; absolute by the one rule: on Windows C:/… too (internal record of 2026-12-16, E2)
  (or (%uri-scheme-p path) (native-absolute-path-string-p path)))

(defun %normalize-line-ends (s)
  "S with every CR LF and lone CR made LF (XML 1.0 §2.11) — done once on
   each text the rewrite reads, so nothing after it meets a CR."
  (if (not (find #\Return s))
      s
      (with-output-to-string (out)
        (loop with n = (length s)
              for k from 0 below n
              for c = (char s k)
              do (cond ((char/= c #\Return) (write-char c out))
                       (t (write-char #\Newline out)
                          (when (and (< (1+ k) n) (char= (char s (1+ k)) #\Newline))
                            (incf k))))))))

(defun %dtd-source-path (source)
  "SOURCE — a pathname, a native path or a file: URI — as the pathname
   system identifiers resolve against; NIL for anything that is not on
   the local file system."
  (cond ((null source) nil)
        ((pathnamep source) source)
        ((not (stringp source)) nil)
        ((and (> (length source) 5) (string-equal "file:" source :end2 5))
         (let ((rest (subseq source 5)))
           ;; the path by the one rule: on Windows file:///C:/d is C:/d
           ;; (internal record of 2026-12-16, E2; a drive path, no longer a scheme, falls to
           ;; the last clause)
           (pathname (file-uri-local-path-string
                      (if (and (> (length rest) 2) (string= "//" rest :end2 2)) (subseq rest 2) rest)))))
        ((%uri-scheme-p source) nil)
        (t (pathname source))))

;;; ── The reader: a stack of texts, innermost first ───────────────────

(defstruct (dtd-frame (:conc-name dfr-))
  (text "" :type simple-string)
  (pos 0 :type fixnum)
  base          ; pathname the text's system identifiers resolve against
  name)         ; the parameter entity this text is the replacement of

(defstruct (dtd-flattener (:conc-name df-))
  (frames '())
  ;; NAME -> (:internal REPLACEMENT BASE) | (:external PATH)
  (pes (make-hash-table :test 'equal))
  (external-texts (make-hash-table :test 'equal))
  (out (make-string-output-stream))
  (include-depth 0 :type fixnum)
  (expanded 0 :type fixnum))

(defun %df-frame (df)
  "The current frame, popping every exhausted one above the bottom."
  (loop for f = (first (df-frames df))
        while (and f (>= (dfr-pos f) (length (dfr-text f))) (rest (df-frames df)))
        do (pop (df-frames df))
        finally (return f)))

(defun %df-origin (frame)
  "Where a declaration whose `<' is read in FRAME (a DTD-FRAME) was read,
   for *DTD-MODEL* (dtd-model.lisp): :INTERNAL in the internal subset's
   own text, (:PARAMETER-ENTITY NAME) in a parameter entity's replacement
   text — XML 1.0 §2.9: an external markup declaration is one \"occurring
   in the external subset or in a parameter entity (external or internal,
   the latter being included because non-validating processors are not
   required to read them)\" — else :EXTERNAL-SUBSET."
  (cond ((and *df-internal-frame* (eq frame *df-internal-frame*)) :internal)
        ((dfr-name frame) (list :parameter-entity (dfr-name frame)))
        (t :external-subset)))

(defun %df-peek (df)
  (let ((f (%df-frame df)))
    (and f (< (dfr-pos f) (length (dfr-text f))) (char (dfr-text f) (dfr-pos f)))))

(defun %df-advance (df &optional (k 1))
  (incf (dfr-pos (%df-frame df)) k))

(defun %df-at (df s)
  "Does the current frame continue with S? Markup does not straddle a
   parameter entity's boundary (§4.4.8's proper-nesting VC), so one frame
   is where to look."
  (let* ((f (%df-frame df)) (text (dfr-text f)) (p (dfr-pos f)))
    (and (<= (+ p (length s)) (length text))
         (string= s text :start2 p :end2 (+ p (length s))))))

(defun %dtd-space-p (c)
  (and c (member c '(#\Space #\Tab #\Newline #\Return))))

(defun %df-require-pe-in-declaration-allowed (df)
  "Refuse a parameter-entity reference met INSIDE a markup declaration
   when it is read from the internal subset's own text (*DF-INTERNAL-FRAME*)
   — XML 1.0 §2.8, WFC: PEs in Internal Subset."
  (when (and *df-internal-frame* (eq (%df-frame df) *df-internal-frame*))
    (%dtd-malformed "parameter-entity reference inside a markup declaration in the internal subset (XML 1.0 §2.8, WFC: PEs in Internal Subset)")))

(defun %df-skip-ws (df &key (expand t))
  "Past white space — and, with EXPAND, past parameter-entity
   references too, which inside a declaration are white-space-padded
   text (§4.4.8) and so may begin with more of it."
  (loop for c = (%df-peek df)
        do (cond ((%dtd-space-p c) (%df-advance df))
                 ((and expand (eql c #\%) (%df-pe-ref-p df))
                  (%df-require-pe-in-declaration-allowed df)
                  (%df-push-pe df (%df-pe-ref df)))
                 (t (return)))))

(defun %df-pe-ref-p (df)
  "Is the `%' at point a reference — followed by a name, not white space?"
  (let* ((f (%df-frame df)) (text (dfr-text f)) (p (1+ (dfr-pos f))))
    (and (< p (length text))
         (not (%dtd-space-p (char text p)))
         (position #\; text :start p))))

(defun %df-pe-ref (df)
  "The NAME of the `%NAME;' at point, read past."
  (let* ((f (%df-frame df)) (text (dfr-text f))
         (semi (position #\; text :start (dfr-pos f))))
    (unless semi (%dtd-malformed "unterminated parameter-entity reference"))
    (prog1 (subseq text (1+ (dfr-pos f)) semi)
      (setf (dfr-pos f) (1+ semi)))))

(defun %df-read-name (df)
  (let* ((f (%df-frame df)) (text (dfr-text f)) (start (dfr-pos f))
         (end (or (position-if (lambda (c) (or (%dtd-space-p c) (find c ">\"'%[")))
                               text :start start)
                  (length text))))
    (when (= start end) (%dtd-malformed "a name expected in the DTD"))
    ;; [5] Name ::= NameStartChar (NameChar)* (XML 1.0 §2.3) — the names
    ;; this rewrite consumes (a parameter entity's, o-p72fail4 `% .pe')
    ;; never reach the scanner's %REQUIRE-XML-NAME.
    (unless (and (cl-xml-vocabularies/xml-names:name-start-char-p (char text start))
                 (every #'cl-xml-vocabularies/xml-names:name-char-p (subseq text (1+ start) end)))
      (%dtd-malformed "~s is not a Name (XML 1.0 §2.3 [5])" (subseq text start end)))
    (setf (dfr-pos f) end)
    (subseq text start end)))

(defun %df-read-literal (df)
  "The quoted literal at point, delimiters stripped, read past. A literal
   lies inside one text (§4.4.8 again)."
  (let* ((f (%df-frame df)) (text (dfr-text f)) (p (dfr-pos f))
         (q (and (< p (length text)) (char text p))))
    (unless (member q '(#\" #\')) (%dtd-malformed "a quoted literal expected in the DTD"))
    (let ((end (position q text :start (1+ p))))
      (unless end (%dtd-malformed "unterminated literal in the DTD"))
      (setf (dfr-pos f) (1+ end))
      (subseq text (1+ p) end))))

(defun %df-external-text (df path)
  "The text of the external entity or subset at PATH, line ends
   normalised, read once per rewrite."
  (or (gethash path (df-external-texts df))
      (setf (gethash path (df-external-texts df))
            (let ((octets (handler-case
                              (%read-external-text path
                                                   (lambda (m) (%dtd-refuse "~a" m))
                                                   "external DTD entity"
                                                   (lambda (m) (%dtd-malformed "~a" m)))
                            (dtd-not-rewritten (c) (error c))
                            (dtd-malformed (c) (error c))
                            ;; fatal across entities (XML 1.1 §4.3.4): not
                            ;; an unreadable subset, so not a fallback
                            (xml-version-violation (c) (error c))
                            (error (e) (%dtd-refuse "~a: ~a" path e)))))
              (coerce (%normalize-line-ends
                       (handler-case (cl-xml-vocabularies/text:decode-octets octets :errorp t)
                         (error () (%dtd-refuse "~a is not UTF-8" path))))
                      'simple-string)))))

(defun %df-pe-text (df name)
  "(values REPLACEMENT BASE INTERNALP) of the parameter entity NAME."
  (let ((pe (gethash name (df-pes df))))
    (case (first pe)
      (:internal (values (second pe) (third pe) t))
      (:external
       ;; relative: refused by name, not a fallback (internal record of 2026-11-22)
       (refuse-unbased-system-id (second pe))
       (unless (%dtd-absolute-path-p (second pe))
         (%dtd-refuse "parameter entity %~a; has nowhere to resolve against" name))
       (values (%df-external-text df (second pe)) (pathname (second pe)) nil))
      (t (%dtd-refuse "parameter entity %~a; is not declared" name)))))

(defun %df-push-pe (df name)
  "Continue reading in NAME's replacement text, padded with a space each
   side (§4.4.8 Included as PE). WFC No Recursion is asked of the frames
   open, which are exactly the chain of references being read."
  (when (find name (df-frames df) :key #'dfr-name :test #'equal)
    (%dtd-malformed "recursive parameter entity %~a; (XML 1.0 §4.1, WFC: No Recursion)" name))
  (multiple-value-bind (text base internalp) (%df-pe-text df name)
    (when (> (incf (df-expanded df) (length text)) *dtd-expansion-limit*)
      (%dtd-refuse "parameter entities expand past ~d characters" *dtd-expansion-limit*))
    ;; An INTERNAL entity's text is read where it is referenced. XML 1.0
    ;; §4.2.2: relative URIs "are relative to the location of the resource
    ;; within which the entity declaration occurs. This is defined to be
    ;; the external entity containing the '<' which starts the
    ;; declaration, at the point when it is parsed as a declaration." —
    ;; for a declaration in an internal entity's text, the external
    ;; entity being read at the REFERENCE, not the one that declared it
    ;; (W3C rmt-e2e-18, 2nd-edition erratum E18).
    (push (make-dtd-frame :text (coerce (concatenate 'string " " text " ") 'simple-string)
                          :base (if internalp (dfr-base (%df-frame df)) base) :name name)
          (df-frames df))))

;;; ── Replacement text and its re-quoting ───────────────────────────

(defun %dtd-char-ref (text start end)
  "The character `&#…;' between START (at `&') and END (at `;') names."
  (let* ((hex (char-equal (char text (+ start 2)) #\x))
         (code (ignore-errors
                (parse-integer text :start (+ start (if hex 3 2)) :end end
                                    :radix (if hex 16 10)))))
    (unless (and code (< code char-code-limit))
      (%dtd-malformed "bad character reference in the DTD"))
    (code-char code)))

(defun %df-replacement (df text start end out active)
  "Write to OUT the replacement text of the entity value TEXT[START,END)
   (§4.5): character references resolved, general-entity references
   BYPASSED (left as written), parameter-entity references INCLUDED
   (§4.4.5). An internal parameter entity's replacement text is final
   already; an external one's is read the same way, recursively, with
   ACTIVE the names being included.

   A `&' or `%' that begins no reference is refused (EntityValue, §2.3):
   %DTD-QUOTE-VALUE writes both as character references, so a bare one
   let through here reaches the scanner looking like `&#38;' and passes
   its own EntityValue check unseen."
  (loop with k = start
        while (< k end)
        do (let ((c (char text k)))
             (cond
               ((and (char= c #\&) (< (1+ k) end) (char= (char text (1+ k)) #\#))
                (let ((semi (position #\; text :start k :end end)))
                  (unless semi (%dtd-malformed "unterminated character reference in the DTD"))
                  (write-char (%dtd-char-ref text k semi) out)
                  (setf k (1+ semi))))
               ((char= c #\&)
                (let ((semi (position #\; text :start k :end end)))
                  (unless (and semi (> semi (1+ k))
                               (not (find-if (lambda (x) (or (%dtd-space-p x) (find x "&%<\"'")))
                                             text :start (1+ k) :end semi)))
                    (%dtd-malformed "`&' in an entity value that begins no reference (XML 1.0 §2.3)"))
                  (write-char c out) (incf k)))
               ((char= c #\%)
                (let* ((semi (or (and (< (1+ k) end) (not (%dtd-space-p (char text (1+ k))))
                                      (position #\; text :start k :end end))
                                 (%dtd-malformed "`%' in an entity value that begins no parameter-entity reference (XML 1.0 §2.3)")))
                       (name (subseq text (1+ k) semi)))
                  (when (member name active :test #'string=)
                    (%dtd-malformed "recursive parameter entity %~a; (XML 1.0 §4.1, WFC: No Recursion)" name))
                  (multiple-value-bind (pe-text base internalp) (%df-pe-text df name)
                    (declare (ignore base))
                    (when (> (incf (df-expanded df) (length pe-text)) *dtd-expansion-limit*)
                      (%dtd-refuse "parameter entities expand past ~d characters"
                                   *dtd-expansion-limit*))
                    (if internalp
                        (write-string pe-text out)
                        (%df-replacement df pe-text 0 (length pe-text) out (cons name active))))
                  (setf k (1+ semi))))
               (t (write-char c out) (incf k))))))

(defun %dtd-quote-value (replacement)
  "REPLACEMENT as an EntityValue literal whose replacement text, read by
   SCAFFOLD-SCAN's READ-ENTITY-LITERAL, is REPLACEMENT again: `&', `%'
   and the delimiter as character references — `&#38;' resolves at
   declaration time to the `&' that then begins a bypassed reference, as
   it must — and line ends as references too, so the rewritten DOCTYPE
   holds none of its own (%DTD-FLATTEN pads them back)."
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for c across replacement
          do (case c
               (#\& (write-string "&#38;" out))
               (#\% (write-string "&#37;" out))
               (#\" (write-string "&#34;" out))
               (#\Newline (write-string "&#10;" out))
               (#\Return (write-string "&#13;" out))
               ;; Controls as references too (XML 1.1 §2.2): a C0 or
               ;; #x7F-#x9F is a RestrictedChar a 1.1 document may hold
               ;; only as a reference, and the rewritten DOCTYPE must read
               ;; back as what the external subset said (X11, 2026-10-15).
               (t (if (let ((code (char-code c)))
                        (or (< code #x20) (<= #x7F code #x9F)))
                      (format out "&#~D;" (char-code c))
                      (write-char c out)))))
    (write-char #\" out)))

(defun %dtd-quote-plain (s)
  (if (find #\" s) (format nil "'~a'" s) (format nil "\"~a\"" s)))

;;; ── Declarations ──────────────────────────────────────────────────

(defun %df-external-id (df)
  "(values SYSTEM PUBLIC) of the ExternalID at point (§4.2.2), read past.
   A NOTATION's PUBLIC may stand alone (§4.7), hence the optional system
   literal."
  (cond ((%df-at df "SYSTEM")
         (%df-advance df 6) (%df-skip-ws df)
         (values (%df-read-literal df) nil))
        ((%df-at df "PUBLIC")
         (%df-advance df 6) (%df-skip-ws df)
         (let ((public (%df-read-literal df)))
           (%require-pubid-literal public (lambda (m) (%dtd-malformed "~a" m)))
           (%df-skip-ws df)
           (values (and (member (%df-peek df) '(#\" #\')) (%df-read-literal df)) public)))
        (t (%dtd-malformed "a quoted value, SYSTEM or PUBLIC expected in an entity declaration"))))

(defun %decl-has-pe-reference-p (text)
  "Does the declaration TEXT hold a parameter-entity REFERENCE outside its
   quoted literals — a `%' other than a PEDecl's own marker (`<!ENTITY' S
   `%' S)?"
  (let* ((marker (let ((k (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                                           text :start 8)))
                   (and k (char= (char text k) #\%) (< (1+ k) (length text))
                        (member (char text (1+ k)) '(#\Space #\Tab #\Newline #\Return))
                        k)))
         (quote nil))
    (loop for k from 0 below (length text)
          for c = (char text k)
          do (cond (quote (when (char= c quote) (setf quote nil)))
                   ((member c '(#\" #\')) (setf quote c))
                   ;; [69] PEReference ::= '%' Name ';' — a `%' that does
                   ;; not open one (`<!ENTITY %pe …>', o-p72fail2) is a
                   ;; grammar error for the grammar check to report.
                   ((and (char= c #\%) (not (eql k marker))
                         (let ((semi (position-if (lambda (d) (member d '(#\; #\Space #\Tab #\Newline #\Return #\" #\' #\>)))
                                                  text :start (1+ k))))
                           (and semi (> semi (1+ k)) (char= (char text semi) #\;))))
                    (return t))))))

(defun %df-model-entity (frame name pe-p unwritten value resolved public notation)
  "An ENTITY declaration the rewrite has read in FRAME, for *DTD-MODEL*
   (nothing when it is NIL): a parameter entity, which the rewrite
   consumes, and a general one it reads and does not write (UNWRITTEN) are
   recorded HERE, as the only reader that sees them; one it writes is the
   scanner's to record, and gets its origin in the queue the scanner takes
   from (%DTD-MODEL-ORIGIN)."
  (when *dtd-model*
    (let ((origin (%df-origin frame)))
      (cond (pe-p
             (%dtd-model-note :parameter-entity
                              (make-dtd-entity-decl :name name :parameter-p t :value value :system resolved
                                                    :public public :origin origin)))
            (unwritten
             (%dtd-model-note :entity
                              (make-dtd-entity-decl :name name :value value :system resolved :public public
                                                    :notation notation :origin origin :written nil)))
            (t (push origin (dm-origins *dtd-model*)))))))

(defun %df-entity-decl (df)
  "`<!ENTITY …>' at point (§4.2). A parameter entity is RECORDED — it is
   what the rewrite consumes; a general one is WRITTEN, internal ones as
   their replacement text re-quoted, external ones with the system
   identifier made absolute against where the declaration was read, so
   the scanner's own resolution cannot take it for the document's."
  ;; The declaration's SHAPE (%DECL-GRAMMAR-ENTITY, the scanner's own
  ;; owner) when it is written whole in one frame; one assembled from
  ;; parameter-entity references is the grammar's after their inclusion
  ;; (§2.8), which this rewrite performs as it reads.
  (let* ((f (%df-frame df))
         (text (%decl-text (dfr-text f) (dfr-pos f) ">")))
    (when (and text (not (%decl-has-pe-reference-p text)))
      (%decl-grammar-entity text (lambda (m) (%dtd-malformed "~a" m)))))
  (%df-advance df 8)
  (%df-skip-ws df)
  (let ((pe-p (and (eql (%df-peek df) #\%) (not (%df-pe-ref-p df))))
        ;; declared in the external subset or a parameter entity, under
        ;; standalone='yes': read, not written (*DF-STANDALONE*)
        (unwritten (and *df-standalone* (not (eq (%df-frame df) *df-internal-frame*))))
        ;; where it was read, by the same frame (*DTD-MODEL*)
        (frame (%df-frame df)))
    (when pe-p (%df-advance df) (%df-skip-ws df))
    (let ((name (%df-read-name df)) value system public notation base)
      (%df-skip-ws df)
      (if (member (%df-peek df) '(#\" #\'))
          (let* ((f (%df-frame df)) (p (dfr-pos f)) (literal (%df-read-literal df)))
            ;; WFC: PEs in Internal Subset — a reference inside the
            ;; literal is inside the declaration (§2.8).
            (when (and (eq f *df-internal-frame*) (find #\% literal))
              (%dtd-malformed "parameter-entity reference inside an entity value in the internal subset (XML 1.0 §2.8, WFC: PEs in Internal Subset)"))
            (setf value (with-output-to-string (out)
                          (%df-replacement df (dfr-text f) (1+ p) (1- (dfr-pos f)) out '()))
                  base (dfr-base f)))
          (progn
            (setf base (dfr-base (%df-frame df)))
            (multiple-value-setq (system public) (%df-external-id df))
            (unless system (%dtd-malformed "entity ~a: PUBLIC without a system literal" name))
            (%df-skip-ws df)
            (when (%df-at df "NDATA")
              (%df-advance df 5) (%df-skip-ws df)
              (setf notation (%df-read-name df)))))
      (%df-skip-ws df)
      (unless (eql (%df-peek df) #\>) (%dtd-malformed "unterminated entity declaration ~a" name))
      (%df-advance df)
      (let ((resolved (and system (%resolve-system-id system base))))
        (%df-model-entity frame name pe-p unwritten value resolved public notation)
        (cond
          (pe-p
           (unless (gethash name (df-pes df))
             (setf (gethash name (df-pes df))
                   (if value (list :internal value base) (list :external resolved)))))
          (unwritten nil)
          (value (format (df-out df) "<!ENTITY ~a ~a>" name (%dtd-quote-value value)))
          (t (format (df-out df) "<!ENTITY ~a ~:[SYSTEM~;PUBLIC ~:*~a~] ~a~@[ NDATA ~a~]>"
                     name (and public (%dtd-quote-plain public))
                     (%dtd-quote-plain resolved) notation)))))))

(defun %df-pair-group (groups c frame)
  "GROUPS — (:ELEMENT frame-of-each-open-parenthesis …), innermost first
   after the marker — with the parenthesis C read in FRAME applied: an
   opening one pushed, a closing one popped and, read in another frame
   than its partner, noted (XML 1.0 §3.2.1 VC: Proper Group/PE Nesting)."
  (if (char= c #\()
      (list* :element frame (rest groups))
      (let ((open (second groups)))
        (when (and open (not (eq open frame)))
          (%dtd-model-nesting "vc-PEinGroup"
                              "a parenthesised group's `(' and `)' are in different replacement texts (XML 1.0 §3.2.1, VC: Proper Group/PE Nesting)"))
        (list* :element (cddr groups)))))

(defun %df-copy-decl (df)
  "An ATTLIST, ELEMENT or NOTATION declaration at point, copied through
   to its `>': parameter-entity references expanded, white space
   collapsed to one space, literals verbatim but for their line ends —
   a newline in an attribute default normalises to a space anyway
   (§3.3.3), so writing it as one changes nothing the scanner reports.

   Under *DTD-MODEL*, an ELEMENT declaration's parentheses are paired by
   the frame each was read in (GROUPS): XML 1.0 §3.2.1 VC: Proper
   Group/PE Nesting, \"if either of the opening or closing parentheses in
   a choice, seq, or Mixed construct is contained in the replacement text
   for a parameter entity, both MUST be contained in the same replacement
   text.\""
  (let ((out (df-out df)) (spaced nil)
        (groups (and *dtd-model* (%df-at df "<!ELEMENT") (list :element))))
    (loop
      (let ((c (%df-peek df)))
        (cond
          ((null c) (%dtd-malformed "unterminated markup declaration"))
          ((%dtd-space-p c) (%df-advance df) (setf spaced t))
          ((and (char= c #\%) (%df-pe-ref-p df))
           (%df-require-pe-in-declaration-allowed df)
           (%df-push-pe df (%df-pe-ref df)))
          (t
           (when spaced (write-char #\Space out) (setf spaced nil))
           (when (and groups (member c '(#\( #\))))
             (setf groups (%df-pair-group groups c (%df-frame df))))
           (cond
             ((member c '(#\" #\'))
              (let ((literal (%df-read-literal df)))
                (write-char c out)
                (write-string (substitute #\Space #\Newline literal) out)
                (write-char c out)))
             ((char= c #\>) (write-char c out) (%df-advance df) (return))
             (t (write-char c out) (%df-advance df)))))))))

(defun %df-copy-pi (df)
  "A processing instruction at point, copied through to its `?>' with each
   line end written as a space (the rewrite keeps the DOCTYPE's line ends
   at its end, and the DTD's PIs are not reported). Copied rather than
   skipped so that its grammar is the scanner's to judge (%DTD-PI), one
   owner whichever subset it came from — skipped, an XML declaration
   arriving through a parameter entity or later in an external subset
   passed as a PI (not-wf-not-sa-002, ibm30n01, ibm79n01/02)."
  (let ((out (df-out df)))
    (write-char #\Space out)
    (loop
      (let ((c (%df-peek df)))
        (cond ((null c) (%dtd-malformed "unterminated ?> in the DTD"))
              ((%df-at df "?>") (write-string "?>" out) (%df-advance df 2) (return))
              (t (write-char (if (member c '(#\Newline #\Return)) #\Space c) out)
                 (%df-advance df)))))))

(defun %df-note-conditional-nesting (open frame)
  "For *DTD-MODEL*: a conditional section opened (`<![') in OPEN has a
   `[' or `]]>' read in FRAME; when they differ, note XML 1.0 §3.4 VC:
   Proper Conditional Section/PE Nesting — if any of the `<![', `[' or
   `]]>' of a conditional section \"is contained in the replacement text
   for a parameter-entity reference, all of them MUST be contained in the
   same replacement text.\""
  (unless (eq open frame)
    (%dtd-model-nesting "condsec-nesting"
                        "a conditional section's `<![', `[' and `]]>' are not all in one replacement text (XML 1.0 §3.4, VC: Proper Conditional Section/PE Nesting)")))

(defun %df-conditional (df)
  "`<![ INCLUDE [' opens a section read as though its brackets were not
   there; `<![ IGNORE [' is skipped to its matching `]]>', nested
   sections counted (§3.4). The keyword may come from a parameter
   entity — the reason conditional sections exist.

   Under *DTD-MODEL*, the frames the `<![', the `[' and the `]]>' are read
   in are compared (%DF-NOTE-CONDITIONAL-NESTING): an INCLUDE section's
   opening frame waits on DM-CONDITIONALS for its `]]>' in %DF-RUN."
  (let ((open (%df-frame df)))
    (%df-advance df 3)
    (%df-skip-ws df)
    (cond ((%df-at df "INCLUDE") (%df-advance df 7) (%df-skip-ws df)
           (unless (eql (%df-peek df) #\[) (%dtd-malformed "`[' expected after INCLUDE"))
           (when *dtd-model*
             (%df-note-conditional-nesting open (%df-frame df))
             (push open (dm-conditionals *dtd-model*)))
           (%df-advance df)
           (incf (df-include-depth df)))
          ((%df-at df "IGNORE") (%df-advance df 6) (%df-skip-ws df)
           (unless (eql (%df-peek df) #\[) (%dtd-malformed "`[' expected after IGNORE"))
           (when *dtd-model* (%df-note-conditional-nesting open (%df-frame df)))
           (%df-advance df)
           (let ((depth 1))
             (loop while (plusp depth)
                   do (cond ((null (%df-peek df)) (%dtd-malformed "unterminated IGNORE section"))
                            ((%df-at df "<![") (incf depth) (%df-advance df 3))
                            ((%df-at df "]]>")
                             (decf depth)
                             (when (and *dtd-model* (zerop depth))
                               (%df-note-conditional-nesting open (%df-frame df)))
                             (%df-advance df 3))
                            (t (%df-advance df))))))
          (t (%dtd-malformed "INCLUDE or IGNORE expected in a conditional section")))))

(defun %df-skip-past (df s)
  (loop until (or (null (%df-peek df)) (%df-at df s)) do (%df-advance df))
  (unless (%df-peek df) (%dtd-malformed "unterminated ~a in the DTD" s))
  (%df-advance df (length s)))

(defun %df-note-declaration-nesting (df frame)
  "For *DTD-MODEL*: a markup declaration begun in FRAME has just been read;
   if it ended inside the replacement text of a parameter entity referenced
   within it — a frame pushed above FRAME with text still to read — note
   XML 1.0 §2.8 VC: Proper Declaration/PE Nesting: \"if either the first
   character or the last character of a markup declaration (markupdecl
   above) is contained in the replacement text for a parameter-entity
   reference, both MUST be contained in the same replacement text.\" The
   other direction — begun in such text, ended outside it — is the WFC
   %DF-WITHIN-ONE-ENTITY refuses. A frame whose text is spent is popped
   when next read, and every replacement text is padded with a space
   (%DF-PUSH-PE), so the `>' read inside one leaves it unspent."
  (let ((inner (find-if (lambda (f) (< (dfr-pos f) (length (dfr-text f))))
                        (ldiff (df-frames df) (member frame (df-frames df))))))
    (when inner
      (%dtd-model-nesting "vc-PEinMarkupDecl"
                          "a markup declaration ends inside the replacement text of %~a;, where it did not begin (XML 1.0 §2.8, VC: Proper Declaration/PE Nesting)"
                          (dfr-name inner)))))

(defun %df-within-one-entity (df reader)
  "Call READER on DF to read one markup declaration, comment or PI, and
   refuse when it began in a parameter entity's replacement text and ended
   outside it — the frame it began in is gone from DF-FRAMES once the read
   ran past that text's end (%DF-FRAME pops an exhausted frame, the bottom
   one never). XML 1.0 §2.8, WFC: PE Between Declarations — the
   replacement text of a reference in a DeclSep MUST match extSubsetDecl,
   so whatever it opens it closes. A reference INSIDE the declaration
   pushes a frame above, which leaves the starting one in place: that is
   the Proper Declaration/PE Nesting VC, a validity matter, not asked."
  (let ((frame (%df-frame df)))
    (funcall reader df)
    (unless (member frame (df-frames df))
      (%dtd-malformed "markup begun in parameter entity %~a; ends outside it (XML 1.0 §2.8, WFC: PE Between Declarations)"
                      (dfr-name frame)))
    (when *dtd-model* (%df-note-declaration-nesting df frame))))

(defun %df-run (df text base &key internal)
  "Read the subset TEXT (resolving against BASE) to its end. INTERNAL: it
   is the internal subset, where a parameter-entity reference inside a
   declaration is refused (*DF-INTERNAL-FRAME*)."
  (setf (df-frames df)
        (list (make-dtd-frame :text (coerce text 'simple-string) :base base)))
  (let ((*df-internal-frame* (and internal (first (df-frames df)))))
    (loop
      (%df-skip-ws df :expand nil)
      (let ((c (%df-peek df)))
        (cond ((null c) (return))
              ((and (char= c #\%) (%df-pe-ref-p df)) (%df-push-pe df (%df-pe-ref df)))
              ((%df-at df "<!--") (%df-within-one-entity df (lambda (df) (%df-skip-past df "-->"))))
              ((%df-at df "<?") (%df-within-one-entity df #'%df-copy-pi))
              ((%df-at df "<![") (%df-conditional df))
              ((and (%df-at df "]]>") (plusp (df-include-depth df)))
               (when *dtd-model*
                 (%df-note-conditional-nesting (pop (dm-conditionals *dtd-model*)) (%df-frame df)))
               (%df-advance df 3) (decf (df-include-depth df)))
              ((%df-at df "<!ENTITY") (%df-within-one-entity df #'%df-entity-decl))
              ((or (%df-at df "<!ATTLIST") (%df-at df "<!ELEMENT") (%df-at df "<!NOTATION"))
               (write-char #\Space (df-out df))
               (when *dtd-model* (push (%df-origin (%df-frame df)) (dm-origins *dtd-model*)))
               (%df-within-one-entity df #'%df-copy-decl))
              (t (%dtd-malformed "unrecognised markup in the DTD at ~s"
                                 (subseq (dfr-text (%df-frame df)) (dfr-pos (%df-frame df))
                                         (min (length (dfr-text (%df-frame df)))
                                              (+ 20 (dfr-pos (%df-frame df))))))))))))

;;; ── The door ──────────────────────────────────────────────────────

(defun %dtd-flatten-doctype (text source)
  "The DOCTYPE declaration TEXT rewritten, or NIL when it needs nothing:
   no external identifier and no `%' in its internal subset."
  (let* ((df (make-dtd-flattener))
         (head-end (or (position-if (lambda (c) (find c "[>")) text) (length text)))
         (subset-start (and (< head-end (length text)) (char= (char text head-end) #\[)
                            (1+ head-end)))
         (subset-end (and subset-start (position #\] text :from-end t)))
         (subset (if subset-start (subseq text subset-start subset-end) ""))
         (head (make-dtd-frame :text (coerce (subseq text 9 head-end) 'simple-string)))
         name system public-id)
    ;; the head's SHAPE, as the scanner asks it (%DECL-GRAMMAR-DOCTYPE-HEAD)
    (let ((whole (%decl-text text 0 "[>")))
      (when whole
        (%decl-grammar-doctype-head (string-right-trim ">" whole)
                                    (lambda (m) (%dtd-malformed "~a" m)))))
    (setf (df-frames df) (list head))
    (%df-skip-ws df :expand nil)
    (setf name (%df-read-name df))
    (%df-skip-ws df :expand nil)
    (when (member (%df-peek df) '(#\S #\P))
      (multiple-value-bind (s public) (%df-external-id df)
        (setf system s public-id public)
        (when *dtd-model* (setf (dm-external-id *dtd-model*) (list s public)))))
    (unless (or system (find #\% subset))
      (return-from %dtd-flatten-doctype nil))
    ;; The TAIL of a DOCTYPE this rewrites, `']' S? '>'' ([28]): the
    ;; rewrite ends the declaration `]>' itself, so what sat between them
    ;; would otherwise never be read (not-wf-sa-164, `] %e; >'). One left
    ;; alone is the scanner's (SCAN-DOCTYPE-DECLARATION), which states the
    ;; same rule.
    (when (and subset-end
               (string/= ">" (string-left-trim '(#\Space #\Tab #\Newline #\Return)
                                               (subseq text (1+ subset-end)))))
      (%dtd-malformed "`>' expected to end the document type declaration (XML 1.0 §2.8 [28])"))
    (let ((path (%dtd-source-path source)))
      (%df-run df subset path :internal t)
      (when system
        (let ((resolved (%resolve-system-id system path)))
          ;; relative: refused by name, not a fallback (internal record of 2026-11-22) — but
          ;; under one of HTML's listed public identifiers the literal is
          ;; never what supplies the declarations (the table does): it is
          ;; the unread subset an http: literal is, nothing opened at any
          ;; trust (internal record of 2026-11-24, decision of 2026-11-22)
          (unless (html-entity-public-id-p public-id)
            (refuse-unbased-system-id resolved))
          (unless (%dtd-absolute-path-p resolved)
            (%dtd-refuse "external subset ~s has nowhere to resolve against" system))
          (%df-run df (%df-external-text df resolved) (pathname resolved))))
      (unless (zerop (df-include-depth df)) (%dtd-malformed "unterminated INCLUDE section"))
      ;; the origins, in the order the scanner will read what was written
      (when *dtd-model*
        (setf (dm-origins *dtd-model*) (reverse (dm-origins *dtd-model*))
              (dm-rewritten *dtd-model*) t))
      (format nil "<!DOCTYPE ~a [~a~a]>"
              name (get-output-stream-string (df-out df))
              (make-string (count #\Newline text) :initial-element #\Newline)))))

(defun %dtd-flatten (bytes source)
  "BYTES (UTF-8, as the door leaves them) with the prolog's DOCTYPE
   rewritten into an internal subset that needs neither an external
   subset nor a parameter entity to read — see this file's header. BYTES
   untouched when there is no DOCTYPE, when it needs no rewrite, and when
   the rewrite is refused (DTD-NOT-REWRITTEN): an unreadable or non-local
   external subset, an undeclared parameter entity. A DTD read and found
   MALFORMED (DTD-MALFORMED) is a SCAFFOLD-ERROR at the DOCTYPE instead —
   until 2026-10-02 it fell back too, and the scanner accepted it.

   The rewritten declaration holds as many line ends as the original, all
   at its end, so every line after it keeps its number."
  (multiple-value-bind (start end) (%prolog-doctype-span bytes)
    (if (null start)
        bytes
        (let ((rewritten
                (handler-case
                    (let ((*df-standalone* (%declared-standalone-p (coerce bytes 'octets))))
                      (%dtd-flatten-doctype
                       (%normalize-line-ends
                        (cl-xml-vocabularies/text:decode-octets bytes :start start :end end :errorp t))
                       source))
                  (dtd-not-rewritten (c)
                    (when *dtd-model* (%dtd-model-unread (dtd-not-rewritten-reason c)))
                    nil)
                  ;; READ and found malformed: not a fallback. The scanner
                  ;; reads no external subset and would accept what this
                  ;; refused (scaffold-wellformedness-2026-10).
                  (dtd-malformed (c)
                    (error 'scaffold-error :message (dtd-malformed-reason c)
                                           :position start :source source)))))
          (if (null rewritten)
              bytes
              (let* ((middle (cl-xml-vocabularies/text:encode-string rewritten))
                     (result (make-array (+ start (length middle) (- (length bytes) end))
                                         :element-type '(unsigned-byte 8))))
                (replace result bytes :end2 start)
                (replace result middle :start1 start)
                (replace result bytes :start1 (+ start (length middle)) :start2 end)
                result))))))
