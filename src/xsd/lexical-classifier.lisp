;;;; lexical-classifier.lisp — which built-in types could a lexical
;;;; form BE, decided in one pass over its bytes.
;;;;
;;;; WHY THIS SHAPE, AND WHY IT LIVES HERE.
;;;;
;;;; The obvious way to answer "what type is this value" is to try each
;;;; candidate in turn — parse as date, else as time, else as integer —
;;;; re-reading the bytes from the start on every failure. That is
;;;; guess-then-backtrack, and it makes the cost proportional to how
;;;; unlucky the ordering is.
;;;;
;;;; David's framing (2026-08-20) is the better one: PARSING IS ENTROPY
;;;; REDUCTION, and a wrong guess should never require a restart. Carry
;;;; a bitmask of still-viable types; each byte can only CLEAR bits;
;;;; entropy over the type space falls monotonically as the value is
;;;; consumed, and when the mask empties we stop early having PROVEN
;;;; nothing matches. Every candidate is tracked in parallel in one
;;;; machine word, so five cost exactly what one costs.
;;;;
;;;; MEASURED (2026-08-20, cold SBCL, 936,793 text runs from
;;;; test/XT-Speedo/data, two rounds each, all above a 282 ms baseline
;;;; that walks the events and classifies nothing):
;;;;
;;;;   baseline (no classification)   282 ms
;;;;   sequential / backtracking      335 ms    → 53 ms of work
;;;;   one pass / bitmask             295 ms    → 13 ms of work
;;;;
;;;; So the classification itself costs about a quarter of what trying
;;;; the candidates in turn costs, on the same runs producing the same
;;;; 85,202 typed answers.
;;;;
;;;; That parallelism settled a design question by removing it. An
;;;; earlier experiment learned a per-element-name PRIOR — measured
;;;; 98.9% predictive on the W3C corpora and 99.8% on real documents,
;;;; converging after a SINGLE observation (see narrative
;;;; streamed-executor-2026-08). Against the backtracking parser that
;;;; prior was worth ~7.6%, by skipping restarts. Against THIS parser
;;;; it measured SLOWER than not having it at all — 272 ms against 261
;;;; on that experiment's file subset — because narrowing a candidate
;;;; set that costs one AND per byte to carry buys nothing, while the
;;;; lookup and the table update cost something, and a wrong prior
;;;; reintroduces the restart the design exists to avoid. The
;;;; experience table was never solving a problem the parser had; it
;;;; was compensating for a parser that backtracked.
;;;;
;;;; A SCHEMA is the prior that still earns its place, and not for
;;;; speed. `classify-lexical` takes an initial mask, so a declared
;;;; type starts it at a single bit — and then the same machine is
;;;; doing VALIDATION rather than inference, because a value that
;;;; clears that bit is an error to report rather than a type to
;;;; discover. Same code, different initial entropy: schema zero,
;;;; experience low, nothing full, and only the zero case changes what
;;;; the answer means.
;;;;
;;;; STATUS: not yet wired into VALIDATE-INSTANCE, which today reaches
;;;; the built-in types through the facet compiler per declared type.
;;;; This is the fast pre-filter that path would consult first; it is
;;;; kept because it is measured, verified against an independent
;;;; implementation, and small.
;;;;
;;;; SCOPE: the five built-ins whose lexical spaces are cheap to
;;;; separate bytewise — xs:integer, xs:decimal, xs:date, xs:time,
;;;; xs:boolean. It is deliberately NOT the whole type hierarchy: no
;;;; facets, no derived types, no leading sign, no exponent, no
;;;; timezone offset, no xs:duration. It answers "which of these five
;;;; could this be", and a NIL answer means "none of them", never
;;;; "invalid".

(in-package #:cl-xml-vocabularies/xsd)

(defconstant +lex-integer+ 1)
(defconstant +lex-decimal+ 2)
(defconstant +lex-date+    4)
(defconstant +lex-time+    8)
;;; xs:boolean's lexical space has TWO literals, and they get a bit
;;; EACH rather than sharing one. A single shared bit forces the
;;; per-byte test to ask "does this byte match true OR false here",
;;; which accepts the mixtures — "trus" takes t,r,u from `true` and s
;;; from `false` and passes. Splitting them is the design's own answer:
;;; a candidate that can be eliminated independently is its own bit,
;;; and two more bits in the same machine word cost nothing.
(defconstant +lex-true+    16)
(defconstant +lex-false+   32)
(defconstant +lex-boolean+ 48
  "Either boolean literal — the union, so a caller may pass it as an
   xs:boolean prior without knowing which literal to expect.")
(defconstant +lex-any+     63
  "The no-knowledge prior: every candidate still viable.")

(defun classify-lexical (buffer start end &optional (mask +lex-any+))
  "The still-viable type mask for BUFFER[START,END).

   MASK is the PRIOR. +LEX-ANY+ means infer from the bytes alone; a
   single bit means a schema declared the type and this call is
   validating it. Returns the surviving mask — zero for `none of
   these`.

   One pass, no backtracking: a byte may only clear bits, and the loop
   exits as soon as the mask empties."
  (declare (type fixnum start end mask) (optimize (speed 3) (safety 1)))
  (let ((pos 0) (dots 0) (digits 0) (n (- end start)))
    (declare (type fixnum pos dots digits n))
    (when (zerop n) (return-from classify-lexical 0))
    (loop for i of-type fixnum from start below end
          until (zerop mask)
          do (let ((c (aref buffer i)))
               (cond
                 ((<= 48 c 57)                  ; digit
                  (incf digits)
                  (setf mask (logandc2 mask +lex-boolean+)) ; both literals
                  ;; A digit where a separator belongs kills that shape.
                  (when (or (= pos 4) (= pos 7))
                    (setf mask (logandc2 mask +lex-date+)))
                  (when (or (= pos 2) (= pos 5))
                    (setf mask (logandc2 mask +lex-time+))))
                 ((= c 46)                      ; .
                  (setf mask (logand mask +lex-decimal+))
                  (when (> (incf dots) 1) (setf mask 0)))
                 ((= c 45)                      ; -
                  (setf mask (logand mask +lex-date+))
                  (unless (or (= pos 4) (= pos 7)) (setf mask 0)))
                 ((= c 58)                      ; :
                  (setf mask (logand mask +lex-time+))
                  (unless (or (= pos 2) (= pos 5)) (setf mask 0)))
                 (t
                  ;; Only a boolean literal survives a letter, and each
                  ;; literal is eliminated on its OWN bit against its
                  ;; own expected byte for this position. Two bugs were
                  ;; found here, both by differential rather than by
                  ;; reading the code (2026-08-20): without any
                  ;; positional check every non-numeric byte kept
                  ;; boolean alive, so four spaces classified as boolean
                  ;; (5,800 of 744,979 corpus runs); and with ONE shared
                  ;; bit tested against either literal, the mixtures
                  ;; passed — "trus", "talse" and 13 more, invisible to
                  ;; the corpus and caught by the exhaustive test.
                  (setf mask (logand mask +lex-boolean+))
                  (unless (and (< pos 4) (= c (char-code (char "true" pos))))
                    (setf mask (logandc2 mask +lex-true+)))
                  (unless (and (< pos 5) (= c (char-code (char "false" pos))))
                    (setf mask (logandc2 mask +lex-false+)))))
               (incf pos)))
    ;; Obligations only checkable once the length is known.
    (unless (= n 10) (setf mask (logandc2 mask +lex-date+)))
    (unless (= n 8)  (setf mask (logandc2 mask +lex-time+)))
    (unless (= n 4) (setf mask (logandc2 mask +lex-true+)))
    (unless (= n 5) (setf mask (logandc2 mask +lex-false+)))
    (when (zerop dots) (setf mask (logandc2 mask +lex-decimal+)))
    ;; Both numeric lexical spaces require at least one DIGIT: XSD's
    ;; xs:decimal is (\+|-)?([0-9]+(\.[0-9]*)?|\.[0-9]+), so a lone
    ;; "." is not a decimal. Missing this admitted "." 303 times in the
    ;; corpora — and neither the exhaustive differential nor a reading
    ;; caught it, because LEXICAL-TYPE-REFERENCE shares the mistake.
    ;; See the oracle note below: a differential finds disagreements,
    ;; never a shared misconception.
    (when (zerop digits)
      (setf mask (logandc2 mask (logior +lex-integer+ +lex-decimal+))))
    mask))

(defun lexical-type (buffer start end &optional (mask +lex-any+))
  "The most specific surviving type keyword, or NIL for none.

   Ordered most-constrained first: a value satisfying xs:date's
   lexical space cannot also satisfy xs:integer's, but the ordering is
   what makes the answer deterministic when a prior admitted several."
  (let ((m (classify-lexical buffer start end mask)))
    (cond ((logtest m +lex-date+)    :date)
          ((logtest m +lex-time+)    :time)
          ((logtest m +lex-boolean+) :boolean)
          ((logtest m +lex-integer+) :integer)
          ((logtest m +lex-decimal+) :decimal)
          (t nil))))

(defun lexical-type-of-string (string)
  "STRING's type keyword — the convenience entry for callers holding a
   string rather than a byte range. The byte form is the real one; this
   exists so a test or a REPL probe need not build octets by hand."
  (let ((octets (sb-ext:string-to-octets string :external-format :utf-8)))
    (lexical-type octets 0 (length octets))))

;;; ------------------------------------------------------------------
;;; The reference implementation, kept as an ORACLE rather than deleted.
;;;
;;; Backtracking, obvious, and slow — which is exactly what makes it
;;; worth keeping: it fails differently from the bitmask version, so a
;;; differential between them checks the fast one against something
;;; that shares none of its cleverness.
;;;
;;; It has now paid for itself twice, and the two payments say
;;; different things about coverage — and its LIMIT was found the same
;;; day (see the digit obligation above): both implementations called a
;;; lone "." a decimal, so the differential was silent. What caught it
;;; was a THIRD implementation with independent lineage, the engine's
;;; production XNUM:PARSE-XNUM, disagreeing on real corpus data. A
;;; differential finds disagreements; it cannot find a misconception
;;; both authors share, because the same author wrote both. Over the real corpora — 936,793
;;; text runs from test/XT-Speedo/data — it caught the whitespace bug
;;; and now agrees 936,793/936,793. But the SHARED-BIT boolean bug was
;;; invisible there, because no real document contains "trus"; it took
;;; the exhaustive sweep in test/xsd/lexical-classifier-tests.lisp
;;; (every string to length 5 over the branch alphabet, 1,118,481 of
;;; them) to surface 15 disagreements. A large real corpus is not a
;;; substitute for a small exhaustive one.

(defun lexical-type-reference (buffer start end)
  "The same question answered by trying each candidate in turn."
  (let ((n (- end start)))
    (flet ((all-digits-p (skip)
             (loop for i from start below end
                   always (or (member i skip) (<= 48 (aref buffer i) 57)))))
      (cond
        ((and (= n 10) (= (aref buffer (+ start 4)) 45)
              (= (aref buffer (+ start 7)) 45)
              (all-digits-p (list (+ start 4) (+ start 7))))
         :date)
        ((and (= n 8) (= (aref buffer (+ start 2)) 58)
              (= (aref buffer (+ start 5)) 58)
              (all-digits-p (list (+ start 2) (+ start 5))))
         :time)
        ((and (or (= n 4) (= n 5))
              (let ((s (map 'string #'code-char (subseq buffer start end))))
                (member s '("true" "false") :test #'string=)))
         :boolean)
        ((and (plusp n) (all-digits-p '())) :integer)
        ((let ((dots 0) (digits 0))
           (and (plusp n)
                (loop for i from start below end
                      always (cond ((<= 48 (aref buffer i) 57) (incf digits) t)
                                   ((= (aref buffer i) 46) (= 1 (incf dots)))
                                   (t nil)))
                (= dots 1)
                (plusp digits)))
         :decimal)
        (t nil)))))
