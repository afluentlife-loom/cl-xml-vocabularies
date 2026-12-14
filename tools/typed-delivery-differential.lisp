;;;; typed-delivery-differential.lisp — do the PATTERNS accept exactly
;;;; what typed delivery may accept?
;;;;
;;;; Stage B of docs/typed-delivery-stepper-scope.md. Written and run
;;;; BEFORE any wiring, against the EXISTING slow path, so the pattern
;;;; table is a verified claim before a single caller depends on it.
;;;;
;;;; ══ THE TWO COMPARISONS, AND WHY THEY ARE DIFFERENT ══
;;;;
;;;; 1. SOUNDNESS, against STRING->ATOMIC (the slow path). One-
;;;;    directional and NON-NEGOTIABLE:
;;;;
;;;;        pattern accepts  ==>  slow path accepts
;;;;
;;;;    The converse is NOT required and must not be asserted. The
;;;;    fast path declines a sign, a leading space, an exponent and an
;;;;    Arabic-Indic digit, all of which the slow path accepts —
;;;;    declining is always safe, because the caller then runs the slow
;;;;    path and gets the right answer slowly. A harness that demanded
;;;;    two-way acceptance parity here would fail on correct code and
;;;;    teach everyone to ignore it.
;;;;
;;;; 2. DROP-IN PARITY, against CLASSIFY-LEXICAL. Two-directional, but
;;;;    a FINDING rather than a failure:
;;;;
;;;;        pattern accepts  <==>  classifier accepts
;;;;
;;;;    Stage C replaces the classifier with these patterns, so a
;;;;    difference either way changes which values take the fast path.
;;;;    Pattern-wider-than-classifier is a soundness risk (caught by
;;;;    (1) if it escapes the slow path too); pattern-narrower is a
;;;;    hit-rate regression. Both are reported with examples; neither
;;;;    is silently tolerated.
;;;;
;;;;    ONE WIDER-THAN-CLASSIFIER FINDING IS EXPECTED AND NOT A BUG:
;;;;    "2026-08-20"/xs:date. XSD:+LEX-PATTERNS+ knows :date; D6 of the
;;;;    scope brief keeps CLASSIFY-LEXICAL untouched, and it has no
;;;;    date bit at all, by design — that gap is exactly what stage C
;;;;    is closing. This shows up ONLY on the hand-picked date
;;;;    adversary, never once across 43,038 real corpus runs in either
;;;;    the CORPUS or BYTES-DIFFERENTIAL passes, which is the evidence
;;;;    it is not a broader drift.
;;;;
;;;; ══ THE ORACLE'S PROVENANCE ══
;;;;
;;;; STRING->ATOMIC routes numerics to XNUM:PARSE-XNUM, which was
;;;; written for a different purpose by a different pass and knows
;;;; nothing about these patterns. That independence is the whole
;;;; point: the 2026-08 lone-dot bug survived an EXHAUSTIVE
;;;; differential because the classifier and its purpose-written
;;;; oracle shared one misconception. An oracle that can only be wrong
;;;; in the same way as its subject is a mirror, not a test.
;;;;
;;;; ══ CAN THIS HARNESS FAIL? ══
;;;;
;;;; Yes, and it is made to prove it on every run rather than on
;;;; request. RUN seeds a SPEC-SHAPED boolean pattern — `true|false|1|0`,
;;;; which is what XSD Part 2 actually says — and requires it to be
;;;; reported UNSOUND, because the slow path refuses "1". If the seed
;;;; passes, the harness announces its own vacuity and fails. This is
;;;; guard 15's lesson applied at construction: a check nobody has
;;;; watched fail is a check nobody has tested.

;; CORPUS-CACHE:CORPUS-ROOT below must be readable: this file is LOADed,
;; not a component of a system that could declare the dependency.

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  ;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a
  ;; system loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/corpora"))

(defpackage #:typed-delivery-differential
  (:use #:cl)
  (:local-nicknames (:re #:heddle)
                    (:xsd #:cl-xml-vocabularies/xsd)
                    (:xs #:cl-xml-vocabularies/xpath-stream))
  (:export #:run #:exhaustive #:corpus #:seed-check))

(in-package #:typed-delivery-differential)

;;; ===================================================================
;;; Demands: which tags a given `as` may produce, mirroring DEMAND-MASK
;;; ===================================================================

(defparameter *demands*
  ;; STAGE C (2026-08-20): generated FROM XS:DEMAND-TAGS rather than
  ;; hand-duplicated — this list used to be an independent restatement
  ;; of DEMAND-MASK's table, which is exactly the two-copies-of-one-
  ;; fact shape this codebase distrusts. Now there is one place the
  ;; demand table can drift from: XS:DEMAND-TAGS itself. Adding
  ;; "xs:date" here is what made the date branch's soundness checkable
  ;; at all — it was absent from stage B's version because DEMAND-TAGS
  ;; did not exist yet.
  (mapcar (lambda (as) (cons as (xs:demand-tags as)))
          '(nil "xs:integer" "xs:decimal" "xs:double" "xs:boolean" "xs:date"))
  "The demand -> admissible-tag map, read from XS:DEMAND-TAGS. See
   that function's docstring for the two deliberate asymmetries
   (decimal admits an integer lexical form; NIL infers numerics only,
   never boolean — the 14-violation lesson).")

(defun tags-for (as) (cdr (assoc as *demands* :test #'equal)))

;;; ===================================================================
;;; Subject and oracle
;;; ===================================================================

(defun compile-table (table)
  (let ((re:*regex-backend* :thompson))
    (re:compile-tagged-alternation table)))

(defun pattern-tags (machine s)
  "Tags the pattern table assigns to S. The whole-string query; the
   stepper's incremental agreement with it is already pinned by
   guards 13 and 14, so re-asserting it here would be theatre."
  (let ((re:*regex-backend* :thompson))
    (re:match-tagged-all machine s)))

(defun pattern-accepts-p (machine s as)
  "Does the table accept S UNDER THE DEMAND — the question stage C
   asks. A tag outside the demand is not an acceptance."
  (let ((admissible (tags-for as)))
    (some (lambda (tag) (member tag admissible)) (pattern-tags machine s))))

(defun slow-accepts-p (s as)
  (multiple-value-bind (v ok) (ignore-errors (xs::string->atomic s as))
    (declare (ignore v))
    (and ok t)))

(defun classifier-accepts-p (s as)
  (let ((bytes (handler-case (sb-ext:string-to-octets s :external-format :utf-8)
                 (error () nil))))
    (and bytes
         (plusp (xsd:classify-lexical bytes 0 (length bytes)
                                      (xs::demand-mask as))))))

;;; ===================================================================
;;; The comparison
;;; ===================================================================

(defstruct (report (:conc-name rp-))
  (checked 0 :type fixnum)
  (unsound '())            ; pattern accepts, slow path does not
  (wider '())              ; pattern accepts, classifier does not
  (narrower '()))          ; classifier accepts, pattern does not

(defun compare-one (machine s as report)
  (incf (rp-checked report))
  (let ((p (pattern-accepts-p machine s as))
        (c (classifier-accepts-p s as)))
    (when p
      (unless (slow-accepts-p s as)
        (when (< (length (rp-unsound report)) 12)
          (push (list s as) (rp-unsound report)))))
    (cond ((and p (not c))
           (when (< (length (rp-wider report)) 12)
             (push (list s as) (rp-wider report))))
          ((and c (not p))
           (when (< (length (rp-narrower report)) 12)
             (push (list s as) (rp-narrower report)))))))

;;; ===================================================================
;;; Input generation
;;; ===================================================================
;;;
;;; ▶ TWO WRONG ESTIMATES, BOTH MINE, RECORDED BECAUSE THE SECOND
;;; NEARLY COST COVERAGE. The stage-A brief promised "every ASCII
;;; string of length 0-4 (~17M — cheap at stepper speed)". The count
;;; is wrong: length 4 alone is 128^4 = 268M strings, x5 demands =
;;; 1.34B comparisons. Writing this file I corrected that to "three
;;; days at ~1 us each — not cheap", dropped to length 3, and wrote a
;;; paragraph justifying the retreat.
;;;
;;; Then it was MEASURED instead of estimated: ~10.6M comparisons/sec,
;;; so the full length-4 sweep is 2m12s, not three days. Both
;;; estimates were guesses dressed as arithmetic — the first optimistic
;;; about the count, the second pessimistic about the rate by an order
;;; of magnitude, and the second is the dangerous one because it
;;; argued for LESS testing and sounded rigorous doing it.
;;;
;;; The full length-4 sweep HAS been run: 1,403,527,160 comparisons,
;;; zero divergences of any kind (2026-08-20). MAX-LEN defaults to 3
;;; (~61M, 7 s) so this is cheap enough to run on every change, with
;;; :MAX-LEN 4 as the periodic deep pass. That is a cost decision,
;;; made with a number; it is not a claim that length 4 is unaffordable.
;;;
;;; What runs:
;;;
;;;   - FULL ASCII, length 0-MAX-LEN. Every byte value that can appear,
;;;     controls and the high-ASCII boundary included. This is where
;;;     the short edge cases live: "", ".", "-", "5.", ".5", "00".
;;;   - A STRUCTURED ALPHABET, length 4-5. Every character that can
;;;     appear in any lexical space here, plus nearby confusables:
;;;     digits, `.`, `+`, `-`, `e`, `E`, `:`, space, and the letters
;;;     of true/false.
;;;   - HAND-PICKED ADVERSARIES, the cases a uniform sweep reaches
;;;     only by luck: the lone dot, multi-dot, sign placement,
;;;     Arabic-Indic digits, "trus"/"fals", the 2^53 boundary.

(defparameter *structured-alphabet* "0123456789.+-eE: truefals")

(defparameter *adversaries*
  '("" "." ".." "..." "-" "+" "-." ".-" "0." ".0" "-0" "+0"
    "1.2.3" "1..2" "..1" "1.." "0x10" "1_0" " " "  " "	"
    "true" "false" "TRUE" "False" "trus" "fals" "truee" "tru"
    "1" "0" "01" "00" "007" "-42" "+42" " 42" "42 " "4 2"
    "1e5" "1E5" "1e" "e5" "NaN" "INF" "-INF" "nan" "inf"
    "9007199254740992" "9007199254740993" "0.1" "00.10"
    "12345678901234567890" "1.7976931348623157e308"
    "٤٢" "１２" "42.0" "42." ".42" "2026-08-20" "2026-8-20")
  "Cases chosen because a uniform sweep finds them only by accident.
   The lone dot heads the list on purpose — it is the bug this whole
   discipline exists because of.")

(defun map-strings-of-length (alphabet len fn)
  (let ((n (length alphabet))
        (buf (make-string len)))
    (labels ((rec (i)
               (if (= i len)
                   (funcall fn (copy-seq buf))
                   (dotimes (k n)
                     (setf (char buf i) (char alphabet k))
                     (rec (1+ i))))))
      (rec 0))))

(defun full-ascii ()
  (coerce (loop for c from 0 below 128 collect (code-char c)) 'string))

;;; ===================================================================
;;; Passes
;;; ===================================================================

(defun exhaustive (&key (table xsd:+lex-patterns+) (verbose t) (max-len 3))
  "Full-ASCII sweep to MAX-LEN, then the structured alphabet to 5,
   then the adversaries — each under every demand."
  (let ((machine (compile-table table))
        (report (make-report))
        (ascii (full-ascii)))
    (flet ((check (s)
             (dolist (d *demands*)
               (compare-one machine s (car d) report))))
      (loop for len from 0 to max-len
            do (map-strings-of-length ascii len #'check))
      (loop for len from 4 to 5
            do (map-strings-of-length *structured-alphabet* len #'check))
      (mapc #'check *adversaries*))
    (when verbose (print-report "exhaustive" report))
    report))

(defun bytes-differential (&key (verbose t) files)
  "END-TO-END soundness: XS:BYTES->ATOMIC's OWN answer against
   XS:STRING->ATOMIC, over real corpus text runs, for every demand.

   Added stage C, and NOT redundant with EXHAUSTIVE/CORPUS above.
   Those two check the RAW PATTERN TABLE's tag acceptance, which is
   the right question for :integer/:decimal/:true/:false (lexical
   acceptance and successful construction are the same fact for all
   four) but the WRONG question for :date, where DT:PARSE-DATE can
   still decline a lexically-matching string (a calendar-invalid date
   like \"2023-04-31\"). This function asks what the CALLER actually
   sees — BYTES->ATOMIC's return value — which is the only claim
   typed-delivery.lisp's governing invariant is actually about."
  (let ((runs (harvest-runs (or files (default-corpus))))
        (checked 0) (unsound '()) (agree-on-value 0) (value-mismatch '()))
    (loop for s across runs
          do (dolist (d *demands*)
               (let ((as (car d)))
                 (incf checked)
                 (let* ((bytes (sb-ext:string-to-octets s :external-format :utf-8))
                        (b-ok nil) (b-val nil) (s-ok nil) (s-val nil))
                   (multiple-value-setq (b-val b-ok)
                     (xs:bytes->atomic bytes 0 (length bytes) as))
                   (multiple-value-setq (s-val s-ok) (xs::string->atomic s as))
                   (cond
                     ((and b-ok (not s-ok))
                      (when (< (length unsound) 12) (push (list s as) unsound)))
                     ((and b-ok s-ok)
                      (if (or (equal b-val s-val)
                              ;; xs:date values are structs; XS:BYTES->
                              ;; ATOMIC and XS:STRING->ATOMIC both go
                              ;; through DT:PARSE-DATE, so EQUALP over
                              ;; the struct's fields is the right
                              ;; comparison, not EQUAL/EQ identity.
                              (equalp b-val s-val))
                          (incf agree-on-value)
                          (when (< (length value-mismatch) 12)
                            (push (list s as b-val s-val) value-mismatch)))))))))
    (when verbose
      (format t "~&  bytes-differential: ~:d comparisons (~:d distinct runs)~%"
              checked (length runs))
      (format t "    UNSOUND (bytes accepts, slow declines): ~a~%"
              (or (mapcar (lambda (e) (format nil "~s/~a" (first e) (second e)))
                          (reverse unsound))
                  "none"))
      (format t "    value mismatches on double-accept: ~a~%"
              (or (mapcar (lambda (e) (format nil "~s/~a: ~s vs ~s"
                                              (first e) (second e) (third e) (fourth e)))
                          (reverse value-mismatch))
                  "none"))
      (format t "    agreed on value where both accepted: ~:d~%" agree-on-value))
    (and (null unsound) (null value-mismatch))))

(defun corpus (&key (table xsd:+lex-patterns+) (verbose t) files)
  "Every text run of the standing corpora, under every demand."
  (let ((machine (compile-table table))
        (report (make-report))
        (runs (harvest-runs (or files (default-corpus)))))
    (loop for s across runs
          do (dolist (d *demands*)
               (compare-one machine s (car d) report)))
    (when verbose
      (format t "~&  (~:d distinct text runs)~%" (length runs))
      (print-report "corpus" report))
    report))

(defun default-corpus ()
  (remove-if-not #'probe-file
                 ;; were #P"test/XT-Speedo/…": relative to the CURRENT DIRECTORY,
                 ;; and silently empty elsewhere (probe-file)
                 (list (corpus-cache:corpus-root :xt-speedo "data/xmark-tests/xmark4.xml")
                       (corpus-cache:corpus-root :xt-speedo "data/xsltmark-tests/db10000.xml"))))

(defun harvest-runs (files)
  (let ((seen (make-hash-table :test 'equal))
        (out (make-array 0 :adjustable t :fill-pointer 0)))
    (dolist (f files)
      (let ((h (make-instance 'run-harvester :seen seen :out out)))
        (funcall (find-symbol "SCAFFOLD-EMIT-EVENTS" "CL-XML-VOCABULARIES/DOM")
                 f h)))
    out))

(defclass run-harvester ()
  ((seen :initarg :seen :reader rh-seen)
   (out :initarg :out :reader rh-out)))

(defmethod cl-xml-vocabularies/dom:xml-start-element
    ((h run-harvester) p l u ns at &optional s)
  (declare (ignore p l u ns at s)))
(defmethod cl-xml-vocabularies/dom:xml-end-element
    ((h run-harvester) p l u &optional s)
  (declare (ignore p l u s)))
(defmethod cl-xml-vocabularies/dom:xml-text-run ((h run-harvester) run)
  (let ((s (cl-xml-vocabularies/dom:run-string run)))
    (unless (gethash s (rh-seen h))
      (setf (gethash s (rh-seen h)) t)
      (vector-push-extend s (rh-out h)))))

;;; ===================================================================
;;; The seed — proof the harness can fail
;;; ===================================================================

(defun seed-check (&key (verbose t))
  "The SPEC-SHAPED boolean table, which XSD Part 2 endorses and the
   slow path refuses. This MUST be reported unsound. Returns T when
   the harness correctly caught it."
  (let* ((spec-table
           `((:integer . ,xsd:+lex-pattern-integer+)
             (:decimal . ,xsd:+lex-pattern-decimal+)
             ;; `1` and `0` are valid xs:boolean per the SPEC — and
             ;; STRING->ATOMIC declines them, so accepting them here
             ;; would make a byte-backed source answer differently
             ;; from a string-backed one.
             (:true    . "^(?:true|1)$")
             (:false   . "^(?:false|0)$")))
         (machine (compile-table spec-table))
         (report (make-report)))
    (dolist (s '("1" "0" "true" "false"))
      (compare-one machine s "xs:boolean" report))
    (let ((caught (and (rp-unsound report) t)))
      (when verbose
        (format t "~&  seed (spec-shaped boolean): ~a~%"
                (if caught
                    (format nil "correctly reported UNSOUND on ~{~s~^, ~}"
                            (mapcar #'first (rp-unsound report)))
                    "PASSED — the harness is VACUOUS")))
      caught)))

;;; ===================================================================
;;; Reporting
;;; ===================================================================

(defun print-report (label report)
  (format t "~&  ~a: ~:d comparisons~%" label (rp-checked report))
  (flet ((show (name items)
           (if (null items)
               (format t "    ~a: none~%" name)
               (format t "    ~a: ~{~s~^, ~}~%" name
                       (mapcar (lambda (e) (format nil "~a/~a" (first e)
                                                   (or (second e) "infer")))
                               (reverse items))))))
    (show "UNSOUND (pattern accepts, slow path declines)" (rp-unsound report))
    (show "wider than classifier" (rp-wider report))
    (show "narrower than classifier" (rp-narrower report))))

(defun run ()
  "Stages B and C's whole claim in one call. Returns T when the raw
   pattern table is sound, the END-TO-END BYTES->ATOMIC path is sound
   (stage C's addition — this is the one that actually matters for
   :date), and the harness is proven able to fail."
  (format t "~&=== typed-delivery pattern differential ===~%")
  (let* ((seed-ok (seed-check))
         (ex (exhaustive))
         (co (corpus))
         (bd (bytes-differential))
         (sound (and (null (rp-unsound ex)) (null (rp-unsound co)) bd)))
    (format t "~&=== verdict: ~a ===~%"
            (cond ((not seed-ok) "VACUOUS HARNESS — seed did not fail")
                  ((not sound)   "UNSOUND")
                  (t "sound end-to-end, and the harness is proven able to fail")))
    (and seed-ok sound)))
