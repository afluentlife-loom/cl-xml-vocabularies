;;;; reject-machine.lisp — the COMPLETE half of typed delivery.
;;;;
;;;; Stage B of docs/reject-machine-scope.md. NOT WIRED — nothing calls
;;;; DEFINITELY-NOT-P yet; stage C wires it into CAPTURE-TYPED's
;;;; fallback. The table is verified before a caller can depend on it,
;;;; the same order the typed-delivery arc used.
;;;;
;;;; ══ THE ARROW ══
;;;;
;;;; typed-delivery.lisp's accept machine is SOUND:
;;;;
;;;;     machine accepts  ==>  slow path accepts
;;;;
;;;; so its DECLINE means "unsure", and the slow path must still run.
;;;; That is why the previous arc's pre-registered miss-cost collapse
;;;; FAILED: soundness cannot skip anything.
;;;;
;;;; This machine is COMPLETE, the exact converse:
;;;;
;;;;     slow path accepts  ==>  machine accepts
;;;;
;;;; Contrapositive, which is the whole point: MACHINE REJECTS ==> THE
;;;; SLOW PATH WOULD HAVE DECLINED. So a rejection is a definitive
;;;; absence and the slow path is SKIPPED — no string built, no parse
;;;; attempted.
;;;;
;;;; The danger inverts with the arrow. For the accept machine, too
;;;; WIDE is the bug (it would return a value the slow path would not).
;;;; Here, too NARROW is the bug: rejecting something the slow path
;;;; accepts produces a WRONG ABSENCE — an item silently missing from
;;;; a query result. Wider is free; narrower is a correctness failure.
;;;; That is why the completeness differential, not the measurement,
;;;; is the guarantee.
;;;;
;;;; ══ WHAT THE SLOW PATH ACTUALLY IS ══
;;;;
;;;; STRING->ATOMIC dispatches on AS in exactly three ways, and this
;;;; file must model that dispatch, not the XSD type system:
;;;;
;;;;   as = xs:boolean/boolean   -> bare STRING= against "true"/"false"
;;;;   as = xs:date/date         -> DT:PARSE-DATE
;;;;   ANYTHING ELSE, incl. NIL  -> XNUM:PARSE-XNUM
;;;;
;;;; The third line is measured, not assumed: `as="xs:duration"` on
;;;; "42" ACCEPTS, returning the integer 42, because STRING->ATOMIC's
;;;; COND has no duration branch and falls through to the numeric one.
;;;; So an unrecognised demand gets the NUMERIC table — modelling it
;;;; as "no fast path, therefore reject nothing" would have been the
;;;; intuitive choice and would have been wrong in the safe direction
;;;; only by luck.

(in-package :cl-xml-vocabularies/xpath-stream)

(defun reject-family (as)
  "Which STRING->ATOMIC branch AS will take. See the header: every
   unrecognised demand — and NIL — lands on PARSE-XNUM."
  (cond
    ((and as (or (string= as "xs:boolean") (string= as "boolean"))) :boolean)
    ((and as (or (string= as "xs:date") (string= as "date"))) :date)
    (t :numeric)))

(defun %make-byte-set (bytes)
  (let ((v (make-array 128 :element-type 'bit :initial-element 0)))
    (dolist (b bytes v) (setf (aref v b) 1))))

(defun %chars (string) (map 'list #'char-code string))

(defparameter +numeric-alphabet+
  (%make-byte-set (append (%chars "+-.0123456789EFINae")
                          '(9 10 13 32)))     ; TAB LF CR SPACE — trimmed
  "Every ASCII byte that can appear in ANY string XNUM:PARSE-XNUM
   accepts. Measured through the slow path (exhaustive ASCII to
   length 3, structured sweep to 5, targeted keyword forms), never
   derived from the XSD grammar.

   The letters are CASE-EXACT and that is load-bearing: \"INF\" and
   \"NaN\" accept, \"inf\"/\"Inf\"/\"nan\"/\"NAN\" all decline — so the
   set is {E F I N a e}, not the alphabet a reasonable person would
   write down. Whitespace is present because PARSE-XNUM trims both
   ends (\" 42\" accepts); it is NOT present in the boolean set below,
   because that branch is a bare STRING= and \" true \" declines.
   Two branches of one function, two different whitespace rules.")

(defparameter +numeric-required+
  (%make-byte-set (%chars "0123456789IN"))
  "At least one of these must appear, or the run is definitively not
   numeric. Every accepted numeric contains a digit, or is INF (I) or
   NaN (N).

   This is what rejects an ALL-WHITESPACE run — the common case in
   indented XML. Whitespace is in the alphabet, so membership alone
   would pass \"   \" through to the slow path; the required-byte test
   is what makes it a definitive absence. PARSE-XNUM trims \"   \" to
   \"\" and declines, so rejecting it is complete.")

(defparameter +boolean-alphabet+
  (%make-byte-set (%chars "aeflrstu"))
  "The letters of `true` and `false`, and nothing else — no
   whitespace, no case variants. Measured: \" true\", \"true \",
   \"TRUE\", \"True\" all DECLINE, because this branch of
   STRING->ATOMIC is a bare STRING= against the two literals.")

(defparameter +boolean-required+
  (%make-byte-set (%chars "e"))
  "Both `true` and `false` contain `e`. A run of only {a f l r s t u}
   cannot be either.")

(defparameter +date-alphabet+
  (%make-byte-set (%chars "+-0123456789:Z"))
  "Measured through DT:PARSE-DATE (2026-08-20, after the trailing-
   content fix — see below). A run containing any byte outside this
   set cannot be a valid xs:date.")

(defparameter +date-required+
  (%make-byte-set (%chars "0123456789"))
  "Every valid date contains at least one digit.")

;;; ══ WHY THIS TABLE COULD NOT EXIST UNTIL 2026-08-20 ══
;;;
;;; DT:PARSE-DATE used to IGNORE ALL TRAILING CONTENT after the date
;;; it parsed — "2026-08-20XYZZY", "2026-08-20/../../etc/passwd", and
;;; the dateTime "2026-08-20T10:30:00" all ACCEPTED as dates. Found
;;; here, by this arc's stage B; fixed in its own commit (e1a1173)
;;; because PARSE-DATE has callers beyond this module and the fix
;;; needed its own gate run.
;;;
;;; While that defect stood, ANY byte could legally follow a valid
;;; prefix, so no byte's PRESENCE could ever prove the slow path would
;;; decline — a complete reject table could reject NOTHING. Fixed now,
;;; membership is sound again: this table is deliberately WEAKER than
;;; full structural validation (it does not catch a wrong-shaped-but-
;;; alphabet-valid string like an impossible day count spelled in
;;; digits, or a doubled timezone) — those fall through to the middle
;;; zone and the slow path decides, correctly. Under-rejecting is
;;; always safe; only over-rejecting would violate completeness.

(declaim (inline definitely-not-p))
(defun definitely-not-p (buffer start end &optional as)
  "T when STRING->ATOMIC CANNOT accept BUFFER[START,END) under demand
   AS — a definitive absence, so the caller may skip the slow path
   entirely. NIL means UNSURE, and the caller must run it.

   Never signals, never allocates, reads the bytes in place.

   RETURNING NIL IS ALWAYS SAFE. Every uncertainty resolves to NIL: a
   non-ASCII byte (PARSE-XNUM accepts Arabic-Indic digits — \"٤٢\" ->
   42, measured, so a high byte proves nothing), an empty range, or a
   run that passes its alphabet and required-byte tests but is
   structurally invalid in a way membership cannot see (the date
   table's deliberate under-rejection — see its own comment). Only
   positive knowledge returns T."
  (declare (type fixnum start end) (optimize (speed 3) (safety 1)))
  (let* ((family (reject-family as))
         (alphabet (ecase family
                     (:boolean +boolean-alphabet+)
                     (:numeric +numeric-alphabet+)
                     (:date +date-alphabet+)))
         (required (ecase family
                     (:boolean +boolean-required+)
                     (:numeric +numeric-required+)
                     (:date +date-required+))))
    (let ((saw-required nil))
      (declare (type simple-bit-vector alphabet required))
      (loop for i of-type fixnum from start below end
            do (let ((b (aref buffer i)))
                 (declare (type (unsigned-byte 8) b))
                 (when (>= b 128)
                   ;; UNSURE, not reject — the slow path may still
                   ;; accept this (Arabic-Indic digits do).
                   (return-from definitely-not-p nil))
                 (when (zerop (aref alphabet b))
                   ;; A byte that appears in NO accepted string.
                   ;; Definitive, and the early exit that makes this
                   ;; cheap on prose: most English text hits one
                   ;; within a character or two.
                   (return-from definitely-not-p t))
                 (when (= 1 (aref required b)) (setf saw-required t))))
      ;; Every byte was admissible. Definitive only if no required
      ;; byte ever appeared (all-whitespace, or boolean letters
      ;; without an `e`).
      (not saw-required))))
