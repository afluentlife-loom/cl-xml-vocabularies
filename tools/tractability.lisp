;;;; tools/tractability.lisp — which remaining conformance failures are
;;;; tractable for which instrument.
;;;;
;;;; ===================================================================
;;;; WHAT THIS IS AND IS NOT
;;;; ===================================================================
;;;;
;;;; It is a CLASSIFIER, not a fixer, and deliberately only half
;;;; automatic. The mechanical half — screening harness noise, spotting
;;;; absent features, clustering ~4,700 individual failures into the far
;;;; smaller set of MECHANISMS behind them, ranking those by mass — is
;;;; work a program should do and a person should not. The other half —
;;;; deciding that a mechanism is tractable for the declared-table or
;;;; the structural instrument — is a judgment, and this file's job is
;;;; to make that judgment EXPLICIT AND CHECKABLE rather than to fake
;;;; it.
;;;;
;;;; THE TWO INSTRUMENTS being tested for reach:
;;;;
;;;;   DECLARED TABLE (design_declared_domain_tables; the XQuery context
;;;;     arc): the spec enumerates a finite domain; the table lives as
;;;;     engine data with a reader citation per row; a cell matrix
;;;;     arbitrates both directions; a guard checks table-vs-code
;;;;     agreement. Catches a missing / wrong / silently-defaulted CELL.
;;;;
;;;;   STRUCTURAL (the accumulator-scope-oracle arc): the judgment is
;;;;     computable a SECOND way over a tree — XQueryX for queries, the
;;;;     stylesheet tree for XSLT — a corpus runs both, and disagreement
;;;;     is the oracle. Catches a judgment that DRIFTS between two
;;;;     implementations.
;;;;
;;;; ===================================================================
;;;; WHY CLUSTERING BY MECHANISM IS THE WHOLE POINT
;;;; ===================================================================
;;;;
;;;; The scoping draft for this survey proposed classifying ~4,700
;;;; failures and reported bucket totals over them. The review probed
;;;; that and found the denominator wrong: 506 "code mismatches"
;;;; collapse to 72 distinct (expected, raised) pairs, and 256 of them —
;;;; half — raise XTDE0000, which is one mechanism (an untyped raise
;;;; scraped by `error-code-qname`'s last-resort fallback) seen 256
;;;; times. Fixing one thing moves 256 rows.
;;;;
;;;; So: TRACTABILITY IS A PROPERTY OF MECHANISMS, NOT OF FAILURES, and
;;;; a per-failure count is the wrong unit to plan with. MECHANISM-KEY
;;;; below is the function that makes the collapse happen, and it is the
;;;; part most worth attacking: a key that is too coarse merges
;;;; unrelated defects and overstates tractability; too fine and nothing
;;;; collapses, leaving 4,700 "mechanisms" and no plan.
;;;;
;;;; ===================================================================
;;;; THE RULE, IN ORDER, AND WHY THE ORDER IS LOAD-BEARING
;;;; ===================================================================
;;;;
;;;;   0. H — harness. The DRIVER's failure, not the engine's. Screened
;;;;      FIRST and removed from the denominator entirely.
;;;;   1. N — neither. The feature is absent. Building, not measuring.
;;;;   2. T1 — declared table.
;;;;   3. T2 — structural.
;;;;   4. T3 — both.
;;;;
;;;; H runs first because harness noise does not stay in its own bucket.
;;;; Measured 2026-08-27: 356 failures read `unbound variable: $uri`
;;;; (plainly harness), and a FURTHER 98 sat in the code-mismatch bucket
;;;; wearing an engine-defect label — the case expected FODC0002, the
;;;; harness never bound $uri, the engine raised unbound-variable, and
;;;; because the corpus admits *an* error the case scored as "expected X,
;;;; raised Y". One driver gap, two buckets, and the second one invisible
;;;; unless the screen runs across all of them. Fixing it (19b8bc7)
;;;; converted 253 + 82 of exactly those. A tractability percentage
;;;; computed before that screen would have been fiction.
;;;;
;;;; ===================================================================
;;;; THE CONSTRAINT THAT MAKES A CLAIM FALSIFIABLE
;;;; ===================================================================
;;;;
;;;; A classification of T1 or T2 is a CLAIM, and this file refuses to
;;;; record one that cannot be checked:
;;;;
;;;;   T1 requires NAMED-ENUMERATION      — what does the spec enumerate?
;;;;   T2 requires NAMED-SECOND-IMPL      — what is the other implementation,
;;;;                                        and over what corpus?
;;;;
;;;; CLASSIFY signals an error when either is missing. That is the
;;;; review's requirement made structural: "if you cannot name the
;;;; enumeration or the second implementation, it is not tractable — it
;;;; is a wish", enforced by the constructor rather than by discipline.
;;;; A survey whose only question is "is this tractable?" will discover
;;;; that everything is; this is the guard against that, and the
;;;; MUST-CLASSIFY-N controls in the self-test are the other half.

(defpackage #:cl-xml-vocabularies/tractability
  (:nicknames #:tract)
  (:use #:cl)
  (:export #:failure #:make-failure #:failure-corpus #:failure-set
           #:failure-case #:failure-reason
           #:mechanism-key #:cluster-failures
           #:harness-p #:absent-p
           #:classify #:classification #:classification-bucket
           #:classification-named-enumeration
           #:classification-named-second-impl
           #:load-qt3-failures #:load-xslt-failures #:parse-qt3-transcript
           #:case-family #:report #:self-test #:coverage #:*qt3-classified*
           #:*xslt-classified* #:*needs-expression* #:datasheet #:count-drift))

(in-package #:cl-xml-vocabularies/tractability)

(defstruct (failure (:constructor make-failure (corpus set case reason)))
  corpus set case reason)

;;; -------------------------------------------------------------------
;;; Step 0 — the harness screen.
;;;
;;; These are signatures of the DRIVER failing to set a case up, not the
;;; engine failing to conform. Each one is here because it was traced to
;;; a driver cause, not because it looked like noise.

(defparameter +harness-signatures+
  '(("unbound variable"
     . "environment <param> not bound. Root-caused 2026-08-27 to
        MAKE-ENVIRONMENT storing :variables keys verbatim while
        ENVIRONMENT-LOOKUP interned them (19b8bc7). 253 of these
        converted; a residue remains and is a DIFFERENT cause.")
    ("SET UNREADABLE"
     . "the driver could not read the test-set file at all.")
    ("set-level error"
     . "the driver threw before any case ran."))
  "(SUBSTRING . WHY) — reasons that indicate the harness, not the
   engine. Substring matching is crude on purpose: this screen must
   OVER-catch rather than under-catch, because a harness failure left
   in the denominator inflates every tractability percentage computed
   from it. Anything it wrongly screens shows up as a suspiciously
   small mechanism and can be put back.")

(defun harness-p (reason)
  "Is REASON the driver's failure rather than the engine's?"
  (and reason
       (some (lambda (e) (search (car e) reason)) +harness-signatures+)))

;;; -------------------------------------------------------------------
;;; Step 1 — absent features.

(defparameter +absent-signatures+
  '("is undefined"                    ; no such function in the image
    "not implemented"
    "unsupported instruction"
    "no applicable method")
  "Reasons meaning the feature does not exist. These are bucket N: an
   instrument that FINDS defects has nothing to find, because nothing
   is there to be wrong. Building is the only move.

   NOTE the trap this list does NOT cover, and cannot: a feature that
   IS implemented and answers wrongly looks nothing like this, and a
   LOW PASS RATE is not evidence of absence. `notation` passed 1 of 23
   and was classified N on that basis in review; its captured reasons
   read `[FORG0001] cast as ...nota: value :NAN violates :ENUMERATION`
   — implemented, and producing :NAN where a NOTATION value belongs,
   which is a cast-matrix CELL. Classification from pass rates is
   guessing; only reasons are measurement.")

(defun absent-p (reason)
  (and reason (some (lambda (s) (search s reason)) +absent-signatures+)))

(defparameter +namespace-package-prefixes+
  '(("com.afluentlife.fn"    . "fn")
    ("com.afluentlife.math"  . "math")
    ("com.afluentlife.map"   . "map")
    ("com.afluentlife.array" . "array"))
  "Symbol-home package name -> the conventional XDM prefix. This
   project maps XML namespaces to packages named by their FQDN
   (CLAUDE.md), so an undefined-function report prints
   `|com.afluentlife.fn|:|transform|` where a reader — and this
   sheet's own hand-written rows — say `fn:transform`. Rendering the
   prefix is therefore translation, not prettification. An unlisted
   package keeps its full name rather than being guessed at.")

(defun %bar-delimited (s)
  "Every |…| substring of S, in order, with the bars removed.

   The printed form of an undefined-function QName is
   `|package|::|local|`, and reading it by SPLITTING on #\| was wrong
   twice — both found by running this over the XSLT corpus after
   designing it on QT3, which is the whole argument for running an
   instrument over every corpus in its domain rather than the one it
   was written against:

     1. `::` not `:` — an INTERNAL symbol. A split leaves the
        separator as its own fragment.
     2. The reason WRAPS. `The function\n   |…|::|…|\n   is
        undefined.` puts a newline where the naive reader expects a
        space, so the trailing fragment after the last bar was
        non-empty whitespace and became the `local` name — yielding
        the key `absent -> map:` with a newline in it.

   Scanning for bar PAIRS has neither problem: whatever is outside the
   bars, in any amount, is not part of the name."
  (let ((out '()) (i 0) (n (length s)))
    (loop
      (let* ((a (position #\| s :start i))
             (b (and a (position #\| s :start (1+ a)))))
        (unless b (return (nreverse out)))
        (push (subseq s (1+ a) b) out)
        (setf i (1+ b))
        (when (>= i n) (return (nreverse out)))))))

(defun %absent-subject (reason)
  "WHAT is absent in REASON, as a key fragment, or NIL if it does not
   say.

   ONE ROW PER THING TO BUILD is the whole point. Keyed as a single
   lump, `absent` would be a BUCKET wearing a mechanism's name — the
   exact failure MECHANISM-KEY's missing-refusal arm already records
   paying for (554 records reading `missing refusal`, useless to plan
   with). Split by function it is one row per build item, which is
   what an N row is FOR.

   Only the `is undefined` signature carries a subject; the other three
   in +ABSENT-SIGNATURES+ do not, and fall back to the scrubbed reason
   rather than to a lump. Measured 2026-08-28: 435 of 435 QT3 frontier
   absent rows matched `is undefined`, and 178 of 178 XSLT ones."
  (let ((p (search "The function" reason)))
    (when p
      (let* ((rest (subseq reason (+ p 12)))
             (end (search "is undefined" rest)))
        (when end
          (let ((bars (%bar-delimited (subseq rest 0 end))))
            (when bars
              (let* ((local (car (last bars)))
                     (pkg (and (cdr bars) (first bars)))
                     (prefix (or (cdr (assoc pkg +namespace-package-prefixes+
                                             :test #'equal))
                                 pkg)))
                (if prefix (format nil "~a:~a" prefix local) local)))))))))

;;; -------------------------------------------------------------------
;;; Mechanism clustering.

(defun %scrub (s)
  "Replace case-specific detail with placeholders so two failures of
   ONE mechanism produce ONE key. Digits, quoted literals, braced URIs
   and $names are detail; the surrounding shape is the mechanism."
  (let ((out (make-string-output-stream))
        (i 0) (n (length s)))
    (loop while (< i n)
          for c = (char s i)
          do (cond
               ((char= c #\") ; quoted literal -> "S"
                (let ((j (position #\" s :start (1+ i))))
                  (write-string "\"S\"" out)
                  (setf i (if j (1+ j) n))))
               ((and (char= c #\Q) (< (1+ i) n) (char= (char s (1+ i)) #\{))
                (let ((j (position #\} s :start i)))
                  (write-string "Q{U}" out)
                  (setf i (if j (1+ j) n))))
               ((char= c #\$)
                (write-string "$V" out)
                (incf i)
                (loop while (and (< i n) (or (alphanumericp (char s i))
                                             (char= (char s i) #\-)))
                      do (incf i)))
               ((digit-char-p c)
                (write-char #\N out)
                (loop while (and (< i n) (or (digit-char-p (char s i))
                                             (char= (char s i) #\.)))
                      do (incf i)))
               (t (write-char c out) (incf i))))
    (get-output-stream-string out)))

(defparameter +non-discriminating+
  '("assert-true" "assert-false" "assert-string-value" "assert-eq"
    "assert-deep-eq" "assert-count" "assert-empty" "assert-xml"
    "text differs at character" "expected " "assert /")
  "Reason shapes that carry NO mechanism content — only the values that
   differed. `assert-true (got :FALSE)` is the extreme: two identical
   failures of two unrelated defects produce byte-identical text.

   Keying these on the reason is what produced the census's three
   largest QT3 pseudo-mechanisms (105 + 81 + 69 = 255 rows under three
   keys) and the XSLT 160-row serialization lump across 44 sets. The
   fix is not a cleverer scrub — there is nothing in the string to
   scrub TOWARD. It is to key on the most specific IDENTITY available,
   which the corpora hand over for free: QT3 names cases after the
   function under test (fn-element-with-id-3), and the XSLT capture
   carries the set.")

(defun %non-discriminating-p (reason)
  (and reason
       (some (lambda (sig) (search sig reason)) +non-discriminating+)
       ;; an error code IS mechanism content, even inside an assertion
       (not (search "expected error" reason))))

(defun case-family (case-name)
  "The mechanism family a QT3 case name denotes: fn-element-with-id-3
   and fn-element-with-id-5 are one defect in fn:element-with-id.

   Drops trailing numeric segments and any trailing digits, which is
   the corpus's own naming convention rather than a guess:
   fn-element-with-id-1, format-date-007a, K2-NodeTest-22,
   nodeexpression12 all reduce correctly."
  (when case-name
    (let* ((parts (loop with start = 0
                        for pos = (position #\- case-name :start start)
                        collect (subseq case-name start (or pos (length case-name)))
                        while pos do (setf start (1+ pos))))
           (kept (loop for tail on parts
                       unless (and (plusp (length (car tail)))
                                   (digit-char-p (char (car tail) 0))
                                   (every (lambda (p) (and (plusp (length p))
                                                           (digit-char-p (char p 0))))
                                          tail))
                         collect (car tail))))
      (let ((joined (format nil "~{~a~^-~}" (or kept parts))))
        (string-right-trim "0123456789" joined)))))

(defun mechanism-key (reason &optional failure)
  "The mechanism REASON belongs to.

   FAILURE, when supplied, lets a non-discriminating reason fall back
   to identity — see +NON-DISCRIMINATING+. Without it the old
   text-only behaviour is kept, which is what the self-test exercises
   for the discriminating shapes.

   Spec ERROR CODES are kept verbatim and everything else is scrubbed,
   because the code is the mechanism's identity in the largest clusters
   here: `expected error (X), raised XTDE0000` is one KEY whatever X
   was. A key that scrubbed the code too would merge every mis-raise
   into a single useless bucket.

   BUT ONE KEY IS NOT NECESSARILY ONE MECHANISM, and this docstring
   used to say the 256 rows sharing that key were ONE FIX. Measured
   2026-08-28: they are not. `XTDE0000` is ERROR-CODE-QNAME's
   last-resort fallback for a condition outside the engine's error
   hierarchy, so the key records what the REPORTER could not determine.
   160 of the frontier's 204 turned out to be UNDEFINED-FUNCTION —
   absent features, bucket N — and 44 the untyped-raise defect the row
   claimed. The distinguishing datum is the CONDITION CLASS, which the
   transcript did not carry; test/qt3-driver.lisp now prints it.

   The lesson is about this function rather than that row: a key built
   from a code is only as good as the code's meaning, and a FALLBACK
   code has no meaning to be good. Where a key can be a fallback, the
   cluster it names is a QUESTION, not an answer.

   (There were TWO docstrings here until 2026-08-28 — the second dead,
   evaluated and discarded, and carrying the sentence corrected above.
   Merged, so a correction to this text is one a reader can actually
   reach.)"
  (let ((r (or reason "")))
    (cond
      ;; identity fallback FIRST: a reason with no mechanism content
      ;; cannot be keyed on its text however it is scrubbed.
      ((and failure (%non-discriminating-p r))
       (let ((id (or (case-family (failure-case failure))
                     (failure-set failure))))
         (if id
             (format nil "~a: value/shape mismatch" id)
             "value/shape mismatch (unattributed)")))
      ;; STEP 1 OF THIS FILE'S OWN RULE, and it has to sit HERE — above
      ;; the raise-path arm — or it does not screen anything. An absent
      ;; feature reported through the code-mismatch path reads `expected
      ;; error (X), raised XTDE0000 [UNDEFINED-FUNCTION: …]`, and the
      ;; arm below would key it by the CODE. That is how 160 absent
      ;; functions spent a fortnight inside this sheet's largest T1 row
      ;; (see the XTDE0000 classification and commit 99bf486): the rule
      ;; said "applied in order", ABSENT-P existed, was exported, was
      ;; self-tested — and was called from nowhere but SELF-TEST.
      ;;
      ;; MERGING IS THE POINT, not a side effect. The same missing
      ;; function produced TWO keys before, decided by whether the CASE
      ;; expected a value or an error: `signaled The function
      ;; |…|:|transform| is undefined.` (84) and `code-mismatch ->
      ;; raised XTDE0000` (36 of its 160). Nothing about the engine
      ;; differs between them. One key, one build item.
      ;;
      ;; Below the identity fallback deliberately: that arm handles a
      ;; reason with NO mechanism content, and "X is undefined" has
      ;; plenty. Order between them is not load-bearing; the documented
      ;; invariant that identity comes first is.
      ((absent-p r)
       (let ((subject (%absent-subject r)))
         (if subject
             (format nil "absent -> ~a" subject)
             (let ((k (%scrub r)))
               (format nil "absent -> ~a" (subseq k 0 (min 70 (length k))))))))
      ;; the raise-path mechanism is identified by what was RAISED
      ((search "raised " r)
       (let* ((p (search "raised " r))
              (rest (subseq r (+ p 7)))
              (code (string-trim " .,;" (subseq rest 0 (or (position #\Space rest)
                                                           (length rest))))))
         (format nil "code-mismatch -> raised ~a" code)))
      ;; A missing refusal is identified by WHICH refusal is missing.
      ;; Keyed as one lump this was 554 records reading "missing
      ;; refusal" — a BUCKET wearing a mechanism's name, and useless to
      ;; plan with. Split by expected code it is 34 mechanisms, of which
      ;; XPTY0004 (131), FORG0001 (109) and XPST0017 (69) are half. The
      ;; symmetry with the raise-path key above is not decoration: one
      ;; asks which code was raised WRONGLY, this asks which was not
      ;; raised AT ALL, and both are answered by naming a code.
      ;; The XSLT spelling of a missing refusal: "expected error
      ;; XTSE0125, transform succeeded". Keyed BEFORE the scrubber
      ;; because the scrubber eats digits, and on its first XSLT run it
      ;; produced "expected error XTSEN" -- every XTSE code merged into
      ;; one 210-row pseudo-mechanism spanning 40 sets. The same
      ;; too-coarse failure the QT3 side had already paid for one
      ;; refinement earlier, reproduced verbatim on the other corpus.
      ((and (search "expected error " r) (search "transform succeeded" r))
       (let* ((p (search "expected error " r))
              (rest (subseq r (+ p 15)))
              (code (string-trim " ,." (subseq rest 0 (or (position #\, rest)
                                                          (position #\Space rest)
                                                          (length rest))))))
         (format nil "missing refusal -> expected ~a (xslt)" code)))
      ((search "undeclared missing refusal" r)
       (let ((p (search "error " r)))
         (if p
             (let* ((rest (subseq r (+ p 6)))
                    (code (string-trim " (" (subseq rest 0 (or (position #\Space rest)
                                                               (length rest))))))
               (format nil "missing refusal -> expected ~a" code))
             "missing refusal (code unparsed)")))
      (t (let ((k (%scrub r)))
           (subseq k 0 (min 90 (length k))))))))

(defun cluster-failures (failures)
  "FAILURES -> list of (KEY COUNT SAMPLE SETS), largest first, with
   harness records already removed."
  (let ((tbl (make-hash-table :test #'equal)))
    (dolist (f failures)
      (unless (harness-p (failure-reason f))
        (push f (gethash (mechanism-key (failure-reason f) f) tbl))))
    (let (out)
      (maphash (lambda (k fs)
                 (push (list k (length fs) (failure-reason (first fs))
                             (remove-duplicates (mapcar #'failure-set fs)
                                                :test #'equal))
                       out))
               tbl)
      (sort out #'> :key #'second))))

;;; -------------------------------------------------------------------
;;; The judgment, with its naming requirement enforced.

(defstruct classification
  mechanism count bucket named-enumeration named-second-impl rationale)

(defun classify (&key mechanism count bucket named-enumeration
                      named-second-impl rationale)
  "Record one mechanism's classification. BUCKET is :H :N :T1 :T2 :T3.

   REFUSES an unnamed tractability claim. This is the review's rule
   made structural rather than advisory."
  (check-type bucket (member :h :n :t1 :t2 :t3))
  (when (and (member bucket '(:t1 :t3)) (null named-enumeration))
    (error "T1 requires NAMED-ENUMERATION: what does the spec enumerate ~
            for mechanism ~s? Without it this is a wish, not a ~
            classification." mechanism))
  (when (and (member bucket '(:t2 :t3)) (null named-second-impl))
    (error "T2 requires NAMED-SECOND-IMPL: what is the second ~
            implementation for mechanism ~s, and over what corpus? ~
            Without it this is a wish, not a classification." mechanism))
  (make-classification :mechanism mechanism :count count :bucket bucket
                       :named-enumeration named-enumeration
                       :named-second-impl named-second-impl
                       :rationale rationale))

;;; -------------------------------------------------------------------
;;; Sources.

(defun load-xslt-failures (path)
  "Failures from the sexp written by RUN-XSLT30-SURVEY under
   *XSLT30-FAILURE-LOG*."
  (with-open-file (in path)
    (mapcar (lambda (r)
              (make-failure :xslt (getf r :set) (getf r :case) (getf r :desc)))
            (read in))))

(defun parse-qt3-transcript (lines)
  "Failure records from a run-qt3-survey transcript's LINES.

   A PARSE, and stated as one: the QT3 driver prints its per-case
   reasons rather than logging them structurally, so this reads the
   printed form and JOINS WRAPPED LINES. That join is not cosmetic —
   classifying line-by-line under-counted this corpus by 20% on the
   first attempt, because the interesting reasons are exactly the long
   ones that wrap. Same defect shape as a line-based scanner reading a
   form that spans lines — which is why SELF-TEST feeds this function a
   synthetic wrapped record and asserts ONE failure comes out, not two.

   Split from LOAD-QT3-FAILURES precisely so that control is possible:
   a parser reachable only through the filesystem is a parser whose
   join is tested by hoping."
  (let ((out '()) (cur nil))
    (dolist (line lines)
      (cond
        ((and (> (length line) 4)
              (string= "  x  " (subseq line 0 (min 5 (length line)))))
         (when cur (push cur out))
         (setf cur line))
        ((and cur (> (length line) 6)
              (every (lambda (c) (char= c #\Space)) (subseq line 0 6)))
         (setf cur (concatenate 'string cur " " (string-trim " " line))))
        (t (when cur (push cur out)) (setf cur nil))))
    (when cur (push cur out))
    (mapcar (lambda (l)
              (let* ((body (string-left-trim " x" l))
                     (colon (position #\: body)))
                (make-failure :qt3 nil
                              (and colon (string-trim " " (subseq body 0 colon)))
                              (if colon (string-trim " " (subseq body (1+ colon))) body))))
            (nreverse out))))

(defun load-qt3-failures (path)
  "PARSE-QT3-TRANSCRIPT over the file at PATH."
  (with-open-file (in path)
    (parse-qt3-transcript
     (loop for line = (read-line in nil) while line collect line))))

;;; -------------------------------------------------------------------

(defun report (failures &key (top 25))
  "Print the mechanism table: what a plan is made from."
  (let* ((all (length failures))
         (harness (count-if (lambda (f) (harness-p (failure-reason f))) failures))
         (clusters (cluster-failures failures))
         (scored (- all harness)))
    (format t "~&~%  ---- tractability: mechanism census ----~%")
    (format t "  ~D failure record~:P; ~D screened as HARNESS; ~D scored~%"
            all harness scored)
    (format t "  ~D distinct mechanism~:P~@[ (top ~D shown)~]~%~%"
            (length clusters) (and (> (length clusters) top) top))
    (loop for (key count nil sets) in clusters
          for i from 1
          while (<= i top)
          do (format t "  ~4D  ~3D set~:P  ~a~%" count (length sets)
                     (if (> (length key) 76) (subseq key 0 76) key)))
    (let ((tail (nthcdr top clusters)))
      (when tail
        (format t "~&  ...~D more mechanism~:P covering ~D failure~:P~%"
                (length tail) (reduce #'+ tail :key #'second))))
    (values clusters scored harness)))

(defparameter *qt3-classified*
  (list
   ;; --- T1: every one of these EXTENDS a table the engine already has,
   ;; which is the survey's most useful finding so far. None of them
   ;; needs a new instrument invented; they need an existing one's
   ;; domain completed and its refusals declared.
   ;; RE-CLASSIFIED 2026-08-28 (99bf486), then RECONCILED the same day
   ;; when ABSENT-P was finally wired into MECHANISM-KEY. The row this
   ;; replaces read:
   ;;
   ;;   :mechanism "code-mismatch -> raised XTDE0000" :count 256
   ;;   :bucket :t1, rationale "One mechanism, 256 rows. The single
   ;;   best cases-per-fix ratio visible anywhere in either corpus."
   ;;
   ;; It was not one mechanism. `XTDE0000` is ERROR-CODE-QNAME's
   ;; last-resort fallback for a condition OUTSIDE the engine's error
   ;; hierarchy, so the key recorded what the REPORTER could not
   ;; determine. 160 of the frontier's 204 were UNDEFINED-FUNCTION.
   ;;
   ;; 99bf486 split it into an :N row of 160 and this :T1 row of 44.
   ;; That :N row is now GONE — not because it was wrong, but because
   ;; MECHANISM-KEY no longer produces the key it named: an absent
   ;; feature keys as `absent -> fn:X` whichever path reported it, so
   ;; those 160 have MERGED into the per-function N rows at the foot of
   ;; this list, where they belong and where they can be reconciled
   ;; against a live census. Keeping both would double-count them.
   ;;
   ;; TWO INSTRUMENTS AGREE ON THE 44: reading :CLASS out of
   ;; *QT3-CODE-MISMATCH-LOG* (99bf486) and keying the transcript with
   ;; ABSENT-P wired in (this change) were computed independently and
   ;; both say 44.
   (classify
    :mechanism "code-mismatch -> raised XTDE0000" :count 39 :bucket :t1
    :named-enumeration
    "The engine's TYPED-RAISE surface against +SPEC-ERROR-CODES+
     (src/eval/spec-codes.lisp, already gated by
     spec-code-conformance). This is what the old row described, and
     the description was right for these 44: a site that lets a raw CL
     condition escape where a spec-coded one is owed. The table's
     columns are (raise site, condition class, declared code).

     TYPE-ERROR (14) and SIMPLE-ERROR (12) are two thirds of it.
     CASE-FAILURE (7) is the sharpest single row — an ECASE fell
     through, which is a domain the code believed closed and is not.

     A 2026-08-28 repair took three of these (the xs:duration
     constructor door, 88bc29b), by giving CAST-VALUE the error
     perception layer that five callers had each been applying at
     their own door. That is the shape of the remaining work."
    :rationale
    "Still a real mechanism and still worth a table -- just a quarter
     the size the sheet claimed, and no longer the largest row in it.")
   (classify
    :mechanism "missing refusal -> expected XPTY0004" :count 134 :bucket :t1
    :named-enumeration
    "The declared function-signature table (*FN-SIGNATURES* +
     the three arg-convention tables, already guarded by
     fn-signature-conformance and the convention-keyword guard).
     XPTY0004 is the type-error a parameter position OWES when its
     argument cannot be converted; the enumeration is one row per
     (function, position, expected type)."
    :rationale
    "The table exists and is gated; what is missing is the REFUSAL
     column -- which positions must raise rather than coerce.")
   (classify
    :mechanism "missing refusal -> expected FORG0001" :count 11 :bucket :t1
    :named-enumeration
    "F&O 19 casting matrix -- already engine data (CAST-VALUE's arms,
     emitted to CastMatrix.generated.swift). FORG0001 is 'invalid value
     for cast'; the enumeration is the (source type, target type) grid
     and, per cell, whether a lexical failure refuses or yields a value."
    :rationale
    "109 -> 11, recounted 2026-08-28. The temporal and numeric/binary
     lexical censuses took the other 98.

     ITS OLD RATIONALE IS THE THING TO REMEMBER. It read: `Same grid as
     the 93 raised-FORG0001 mechanism below, read from the other side:
     one asks where the refusal is missing, the other where it fires
     with the wrong code' — the FORG0001 PAIR. They were never one
     grid. They are TWO JUDGMENTS sharing an error code: WHEN a cast
     refuses (lexical-space membership) and WHICH CODE it raises. Each
     was closed by a different census and neither touched the other,
     because neither could. The row that claimed to be this one's
     mirror is retired directly below.

     And the 11 that remain are not cast-door failures at all: ten are
     general-comparison coercion and one is xs-dateTimeStamp-3. So this
     row's enumeration is now larger than its residue, which is a
     question for whoever plans off it.")
   ;; RETIRED 2026-08-28. `code-mismatch -> raised FORG0001` (93, T1)
   ;; is CLOSED — the cast-error-code census (eaf2fbd) took all 93 and
   ;; a live census now returns the key not at all. Removed rather than
   ;; zeroed: a classified row asserting 93 failures that do not exist
   ;; is the stale-declaration shape this file's own COUNT-DRIFT was
   ;; built to catch, and it went uncaught for a day because an
   ;; unreconciled row was indistinguishable from a hand-written label.
   (classify
    :mechanism "missing refusal -> expected XPST0017" :count 69 :bucket :t1
    :named-enumeration
    "The function-lookup surface against the declared signature table:
     XPST0017 is 'no function of this name and arity in scope'. The
     enumeration is (name, arity) over *FN-SIGNATURES* -- and this
     door has a documented history of answering wrongly
     (fn:function-lookup lied about existence until the
     xs-notation-constructor arc)."
    :rationale "Extends a gated table; the arity axis is the gap.")
   ;; --- T3: found by the review's probe of a mechanism the census
   ;; could name but not place. BOTH instruments reach it, and both
   ;; names are concrete.
   ;; RETIRED 2026-08-28. `op-logical-and: value/shape mismatch`
   ;; (44, T3) returns ZERO rows in a live census — the EBV disagreement
   ;; it named (`and` answering TRUE for xs:nonPositiveInteger(0) where
   ;; fn:boolean answers FALSE) has been fixed since this sheet was
   ;; written. Retired on the measurement, like the row above it.
   ;; --- N: ABSENT FUNCTIONS. Building, not measuring. -----------
   ;;
   ;; REKEYED AND RECOUNTED 2026-08-28, and both halves matter.
   ;;
   ;; REKEYED: these were hand-written labels (`fn:transform
   ;; undefined`) that no census key could ever match, so COUNT-DRIFT
   ;; listed them as unreconciled BY DESIGN — and a genuinely stale row
   ;; could hide among them, which is exactly what two did (above).
   ;; They now carry the key MECHANISM-KEY actually produces, so every
   ;; row in this list is machine-checkable and `unreconciled` means
   ;; STALE rather than hand-written.
   ;;
   ;; RECOUNTED: the counts roughly doubled, and not because anything
   ;; regressed. Each missing function was producing TWO mechanisms —
   ;; one for the cases expecting a VALUE and one, inside the
   ;; XTDE0000 code-mismatch row, for the cases expecting an ERROR —
   ;; split by what the CASE wanted rather than by anything about the
   ;; engine. Wiring ABSENT-P into MECHANISM-KEY merged them.
   ;;
   ;; TWO OF THESE SEVEN WERE NOT IN THIS SHEET AT ALL, and one is the
   ;; fourth-largest build item in the corpus: fn:unparsed-text-lines
   ;; (52) and fn:parse-xml-fragment (27) showed only their
   ;; value-expecting minority (13 and 18) before the merge, which was
   ;; under every other row's mass. An absent feature whose cases
   ;; mostly expect errors was systematically understated here.
   (classify :mechanism "absent -> fn:transform" :count 121 :bucket :n
             :rationale "XSLT-invoking function; not implemented. 84 of
             these expected a value, 36 an error. 120 -> 121 on
             2026-08-28: one case ENTERED this cluster and the cause is
             NOT established — recorded as an unexplained +1 rather
             than absorbed, because a row that quietly absorbs drift is
             the failure this file's COUNT-DRIFT exists to catch.")
   (classify :mechanism "absent -> fn:parse-ietf-date" :count 115 :bucket :n
             :rationale "Not implemented. 78 expected a value, 37 an error.")
   (classify :mechanism "absent -> fn:load-xquery-module" :count 70 :bucket :n
             :rationale "Not implemented. 33 expected a value, 37 an error.")
   (classify :mechanism "absent -> fn:unparsed-text-lines" :count 52 :bucket :n
             :rationale "Not implemented, and INVISIBLE to this sheet
             until 2026-08-28: 39 of its 52 cases expect an error, so
             only 13 ever reached an N row while the rest sat in the
             XTDE0000 T1 cluster.")
   (classify :mechanism "absent -> fn:collation-key" :count 27 :bucket :n
             :rationale "Not implemented.")
   ;; ROW RETIRED 2026-08-28 (b322ca1): fn:parse-xml-fragment is
   ;; IMPLEMENTED, so its 27 cases left the `absent` mechanism
   ;; entirely — COUNT-DRIFT reported the label as UNRECONCILED,
   ;; which is the correct signal for a mechanism that ceased to
   ;; exist rather than merely changed size.
   ;;
   ;; 23 of the 27 now pass. The surviving 4 are a DIFFERENT
   ;; mechanism and a defect in what was built, not an absent
   ;; feature: parse-xml-fragment-016/017/020 expect err:FODC0006 and
   ;; receive a document node — the fragment parser accepts input
   ;; §14.9.2 requires it to refuse — plus -022-st, a static-typing
   ;; case expecting XPST0005. Chipped rather than re-labelled here,
   ;; because guessing their mechanism without measuring it is what
   ;; put the earlier rows 78 cases out.
   (classify :mechanism "absent -> fn:random-number-generator" :count 24 :bucket :n
             :rationale "Not implemented. The only one of the seven
             whose count did NOT move: all 24 of its cases expect a
             value, so it was never split."))
  "The QT3 half of the census, classified 2026-08-27.

   WHAT IS DELIBERATELY ABSENT from this list, and why that matters
   more than what is in it:

   - `assert-string-value \"S\" (got \"S\")` (105), `assert-true (got
     :FALSE)` (81), `assert-false (got :TRUE)` (69). These are NOT
     classified, because MECHANISM-KEY is still too coarse for them:
     scrubbing both sides of a value comparison merges every unrelated
     wrong-value defect into one key. They are 255 failures wearing
     three keys, and classifying them would be exactly the unnamed
     tractability claim CLASSIFY exists to refuse. Refining the key for
     value comparisons is S2's first job.

   - Any T2 at all. NOT ONE of the QT3 top mechanisms is structural,
     and that is a result rather than an omission: the structural
     instrument wants a judgment computable a second way over a TREE,
     and XPath/XQuery function-library failures are not that shape.
     The T2 candidates named at scoping -- match, accumulator, mode,
     key, for-each-group -- are all XSLT. On this evidence THE TWO
     INSTRUMENTS PARTITION BY CORPUS, which is a sharper answer to the
     original question than a percentage would have been.")

(defparameter *xslt-classified*
  (list
   ;; --- T2: every structural candidate named at scoping turns up
   ;; here and NOWHERE in QT3, which is the survey's central finding.
   (classify
    :mechanism "match: value/shape mismatch" :count 85 :bucket :t2
    :named-second-impl
    "XSLT 3.0 5.5.3 defines pattern matching BY REDUCTION to path
     evaluation: P matches N iff N is in the result of evaluating the
     equivalent path with some ancestor-or-self of N as context. That
     reduction IS a second implementation and the spec hands it over --
     evaluate the path form against the same node set and differential
     it against COMPILE-NODE-TEST's compiled matcher. Corpus: the 234
     XSLT30TS stylesheets, whose patterns are already parsed."
    :rationale
    "The largest T2 mechanism in either corpus, and the one whose
     second implementation costs least: no new judgment is invented,
     only the spec's own equivalence run as an oracle.")
   (classify
    :mechanism "accumulator: value/shape mismatch" :count 33 :bucket :t2
    :named-second-impl
    "The accumulator-scope-oracle arc's machinery, reused: accumulator
     semantics as a MOTIONLESS fold over the stylesheet tree
     (test/scope.xsl's accumulator-before/after as inherited and
     synthesized attributes), differentialled against the engine's
     accumulator evaluation. Corpus: the accumulator + si-accumulator
     sets."
    :rationale
    "The instrument already exists and already agreed 29,027/29,027 on
     its first subject; this points it at the engine's own accumulator
     rather than at a scope accessor.")
   (classify
    :mechanism "mode: value/shape mismatch" :count 27 :bucket :t2
    :named-second-impl
    "Template dispatch as a declarative fold over the stylesheet tree:
     for (node, mode) compute the winning template by the spec's
     precedence order (import precedence, then priority, then document
     order) and differential against the engine's dispatch table.
     Corpus: the mode / si-mode sets."
    :rationale "David's xsl:key idea sits in this family.")
   ;; --- T1
   (classify
    :mechanism "number: value/shape mismatch" :count 73 :bucket :t1
    :named-enumeration
    "The xsl:number / format-number PICTURE grammar (XSLT 3.0 12.3 and
     F&O 4.7) plus the decimal-format property set. Both are finite
     enumerations the engine already holds as data
     (*DECIMAL-FORMATS-REGISTRY*, src/fn/format-number.lisp)."
    :rationale "Shares its enumeration with QT3's numberformat family.")
   (classify
    :mechanism "as: value/shape mismatch" :count 32 :bucket :t1
    :named-enumeration
    "SequenceType matching, 2.5.5 -- the SAME enumeration
     test/matches-matrix.lisp already holds as 80 cells. This is an
     extension of a live table, not a new one."
    :rationale
    "The cheapest T1 to start: the matrix, its runner and its gate
     wiring all exist.")
   (classify
    :mechanism "collations: value/shape mismatch" :count 28 :bucket :t1
    :named-enumeration
    "The declared collation URI set and their capabilities -- engine
     data already (PARSE-COLLATION-URI, CollationCapabilities.
     generated.swift)."
    :rationale "Small, closed, already tabulated.")
   ;; --- N
   ;; REKEYED 2026-08-28 alongside the QT3 half. Same reason: a hand
   ;; label cannot be reconciled against a census, and an unreconcilable
   ;; row is where a stale one hides.
   (classify :mechanism "absent -> fn:copy-of" :count 146 :bucket :n
             :rationale
             "Largest absent-feature item in either corpus: 146 rows
              across 53 sets, all one missing function. The count did
              not move when ABSENT-P was wired in — unlike the QT3
              rows, whose two halves merged — so all 146 were already
              being keyed together.")
   ;; SIX MORE ABSENT FUNCTIONS, none of which was in this sheet before
   ;; 2026-08-28. They are small individually and total 32, but the
   ;; reason they were missing is the reason that matters: an absent
   ;; feature reported through a code-mismatch path was keyed by the
   ;; CODE, so only the largest one ever rose far enough to be noticed.
   (classify :mechanism "absent -> fn:current-output-uri" :count 11 :bucket :n
             :rationale "Not implemented.")
   (classify :mechanism "absent -> fn:stream-available" :count 6 :bucket :n
             :rationale "Not implemented.")
   (classify :mechanism "absent -> fn:transform" :count 6 :bucket :n
             :rationale "Not implemented; the same missing function as
              the 120-row QT3 row, seen from the XSLT corpus.")
   (classify :mechanism "absent -> fn:unparsed-text-lines" :count 5 :bucket :n
             :rationale "Not implemented; 52 more in QT3.")
   (classify :mechanism "absent -> map:collation" :count 3 :bucket :n
             :rationale "Not implemented. This row is why %BAR-DELIMITED
              scans bar PAIRS rather than splitting: it prints as an
              INTERNAL symbol, |com.afluentlife.map|::|collation|, and
              wraps across lines — two shapes QT3 does not have, which
              yielded a malformed key until the XSLT corpus was run.")
   (classify :mechanism "absent -> fn:parse-xml-fragment" :count 1 :bucket :n
             :rationale "Not implemented; 27 more in QT3.")
   ;; DELIBERATELY UNRECONCILED, and the only such row left in either
   ;; half: this label SUMS two live mechanisms (`square-array` 39 +
   ;; `sx-square-array` 39) because they are one build item. COUNT-DRIFT
   ;; will always report it, and that is correct — it is a human
   ;; judgment about what constitutes one item, not a census key.
   (classify :mechanism "square-array + sx-square-array" :count 78 :bucket :n
             :rationale
             "XPath 3.1 square array construction, essentially
              unimplemented (6 of 118 combined cases pass). Confirms
              the survey report's earlier read, now from reasons
              rather than from a pass rate.")
   (classify :mechanism "import-schema: value/shape mismatch" :count 41 :bucket :n
             :rationale
             "Schema component model. NOT classified T1 despite XSD
              being enumerable: the failures are not missing cells in a
              table the engine has, they are components it does not
              build. Named here so the datasheet does not imply a table
              would reach them."))
  "The XSLT half, classified 2026-08-27.")

(defparameter *needs-expression*
  '(;; op-logical-and LEFT this list within hours of entering it, and
    ;; the way it left is the list's real lesson. The entry said
    ;; closing it needed a capture enrichment; ONE manual probe of the
    ;; corpus settled it in thirty seconds:
    ;;
    ;;   boolean(xs:nonPositiveInteger(0))                 -> :FALSE
    ;;   xs:nonPositiveInteger(0) and xs:nonPositiveInteger(0) -> :TRUE
    ;;
    ;; fn:boolean's EBV is RIGHT and `and`'s own EBV path is WRONG on
    ;; derived-typed zeros -- two doors onto one judgment, disagreeing:
    ;; the same defect shape as kind-test naming (3 doors) and
    ;; make-environment vs env-bind-variable. Now classified T3 below.
    ;; The threshold this sets: a mechanism earns a place here only
    ;; AFTER one manual probe of its corpus cases fails to classify it,
    ;; not before.
    ("format-date / format-dateTime" 48
     "Picture-string driven and probably one table with numberformat,
      but the reasons show both value mismatches AND coercion refusals;
      splitting them needs the case expression."))
  "Mechanisms the census RESOLVES but cannot CLASSIFY.

   A third residue category, and S2's own finding: reason + identity
   is enough to name a mechanism and size it, and NOT always enough to
   say which declared domain it belongs to. Closing these needs the
   case's TEST EXPRESSION joined in from the corpus by case name --
   a capture enrichment, not a cleverer key.

   Recorded rather than forced into a bucket, because a datasheet that
   classified them on a guess would be exactly as wrong as it looked
   confident.")

(defun coverage (failures &key (classified *qt3-classified*))
  "How much of FAILURES the CLASSIFIED mechanisms account for.

   Takes the corpus rather than embedding a count: the first version
   hardcoded `1799 scored`, which was true on the afternoon it was
   written and false by that evening — the role=\"$var\" source fix
   converted 101 more failures within hours. A denominator no
   measurement feeds is a label wearing a measurement's clothes."
  (let ((scored (count-if-not (lambda (f) (harness-p (failure-reason f)))
                              failures))
        (t1 0) (t2 0) (n 0))
    (dolist (c classified)
      (case (classification-bucket c)
        (:t1 (incf t1 (classification-count c)))
        ((:t2 :t3) (incf t2 (classification-count c)))
        (:n (incf n (classification-count c)))))
    (format t "~&  classified: T1=~D  T2=~D  N=~D  (of ~D scored)~%"
            t1 t2 n scored)
    (format t "  unclassified: ~D~%" (- scored t1 t2 n))
    (values t1 t2 n scored)))

(defun %bucket-label (b)
  (ecase b (:t1 "T1 table") (:t2 "T2 structural") (:t3 "T3 both")
           (:n "N build") (:h "H harness")))

(defun count-drift (classified failures)
  "Recorded row counts that no longer match a live census.

   The datasheet's counts are hand-recorded at classification time,
   and this file has now watched a hardcoded number go stale TWICE
   within hours (COVERAGE's `1799 scored`, then the XPTY0004 row after
   the role=\"$var\" sources fix converted 101 failures). A number
   written once and never re-checked is a label, so the emitter checks
   its own rows against the corpus it is handed and reports every
   divergence rather than printing a confident table over stale data."
  (let ((live (make-hash-table :test #'equal)))
    (dolist (entry (cluster-failures failures))
      (setf (gethash (first entry) live) (second entry)))
    ;; THREE-WAY, not two. The first version returned only rows whose
    ;; label matched a live key AND whose count differed -- so a row
    ;; whose label matched NOTHING was silently skipped, and the
    ;; document printed "agrees" over rows it had never checked. That
    ;; is the one-sided-oracle shape (and the QT3 ledgers' own
    ;; STALE direction, absent): the direction the check cannot see is
    ;; the direction a drifted label hides in. Human-labelled rows
    ;; (fn:transform undefined) are LEGITIMATE and unmatchable; the
    ;; honest output names them as unreconciled rather than folding
    ;; them into "agrees".
    (values
     (loop for c in classified
           for recorded = (classification-count c)
           for now = (gethash (classification-mechanism c) live)
           when (and now (/= now recorded))
             collect (list (classification-mechanism c) recorded now))
     (loop for c in classified
           unless (gethash (classification-mechanism c) live)
             collect (classification-mechanism c)))))

(defun datasheet (&key (stream *standard-output*) qt3-scored xslt-scored
                       qt3-failures xslt-failures)
  "Emit the tractability datasheet as markdown.

   Committed to docs/ rather than left in a transcript: the numbers
   here are what the next phase plans against, and a measurement that
   lives in someone's scrollback is a measurement nobody else can
   check. QT3-SCORED / XSLT-SCORED are the denominators, PASSED IN
   from a live census rather than embedded -- the same rule COVERAGE
   learned when its hardcoded 1799 went stale within hours."
  (format stream "# Tractability datasheet~%~%")
  (format stream "Which remaining conformance failures are reachable by which instrument.~%")
  (format stream "Measured 2026-08-27 against the post-19b8bc7 / post-73546ed frontier.~%~%")
  (format stream "## The rule~%~%")
  (format stream "Applied in order, per MECHANISM, not per failure:~%~%")
  (format stream "0. **H harness** — the driver's failure. Screened first, removed from the denominator.~%")
  (format stream "1. **N build** — the feature is absent. Building, not measuring.~%")
  (format stream "2. **T1 table** — a declared domain table reaches it.~%")
  (format stream "3. **T2 structural** — a second implementation over a tree reaches it.~%~%")
  (format stream "A T1 row is invalid without a named enumeration; a T2 row without a named~%")
  (format stream "second implementation. `classify` signals an error rather than recording one,~%")
  (format stream "so every claim below is checkable by construction.~%~%")
  (format stream "**Honesty clause.** T1/T2 means the instrument converts a cluster into an~%")
  (format stream "enumerated, falsifiable, gate-checkable surface. It does *not* mean the fixes~%")
  (format stream "are cheap. The instrument finds and pins; S3 measures whether it also pays.~%~%")
  (dolist (spec (list (list "QT3 / XPath / XQuery" *qt3-classified* qt3-scored)
                      (list "XSLT 3.0" *xslt-classified* xslt-scored)))
    (destructuring-bind (title rows scored) spec
      (format stream "## ~a~%~%" title)
      (format stream "| mechanism | rows | bucket | named enumeration / second implementation |~%")
      (format stream "|---|---:|---|---|~%")
      (dolist (c rows)
        (format stream "| ~a | ~d | ~a | ~a |~%"
                (classification-mechanism c) (classification-count c)
                (%bucket-label (classification-bucket c))
                (let ((n (or (classification-named-enumeration c)
                             (classification-named-second-impl c)
                             "—")))
                  (substitute #\Space #\Newline
                              (string-trim " " (if (> (length n) 150)
                                                   (concatenate 'string (subseq n 0 150) "…")
                                                   n))))))
      (let ((t1 0) (t2 0) (n 0))
        (dolist (c rows)
          (case (classification-bucket c)
            (:t1 (incf t1 (classification-count c)))
            ((:t2 :t3) (incf t2 (classification-count c)))
            (:n (incf n (classification-count c)))))
        (format stream "~%**T1 ~d · T2 ~d · N ~d**~@[ of ~d scored~]~%~%" t1 t2 n scored))))
  (format stream "## Resolved but not classified~%~%")
  (format stream "The census names and sizes these; reason plus identity cannot say which~%")
  (format stream "declared domain they belong to. Closing them needs the case's test~%")
  (format stream "expression joined from the corpus — a capture enrichment, not a better key.~%~%")
  (format stream "| mechanism | rows | why not classified |~%|---|---:|---|~%")
  (dolist (e *needs-expression*)
    (format stream "| ~a | ~d | ~a |~%" (first e) (second e)
            (substitute #\Space #\Newline (string-trim " " (third e)))))
  (format stream "~%## What this says~%~%")
  (format stream "**The two instruments partition by corpus — with one measured refinement.**~%")
  (format stream "No QT3 mechanism is tree-structural (T2); every candidate named at scoping —~%")
  (format stream "match, accumulator, mode — appears in XSLT and only there. QT3's single~%")
  (format stream "dual-instrument entry (op-logical-and, T3) is an EXPRESSION-level~%")
  (format stream "differential — \`boolean(E)\` against \`E and true()\`, two doors the spec~%")
  (format stream "defines as one function — not a tree fold. So the sharper statement:~%")
  (format stream "tree-structural oracles belong to XSLT; declared tables own XPath's~%")
  (format stream "error-code, signature, cast and EBV domains; and where XPath needs a~%")
  (format stream "differential at all, the second implementation is another door of the~%")
  (format stream "same engine rather than a second tree walk.~%~%")
  (format stream "**Every QT3 T1 extends a table the engine already has.** None requires a new~%")
  (format stream "instrument — `+spec-error-codes+`, `*fn-signatures*`, the F&O §19 cast grid~%")
  (format stream "and `matches-matrix` are all live and gated. What is missing from them is~%")
  (format stream "the refusal column, not the table.~%~%")
  (format stream "**The largest single item in either corpus is neither.** `fn:copy-of`~%")
  (format stream "undefined: 146 rows across 53 XSLT sets, one absent function.~%")
  ;; Self-check, emitted INTO the document: a reader must be able to
  ;; see that the table was reconciled, not merely asserted.
  (multiple-value-bind (q-drift q-unmatched)
      (if qt3-failures (count-drift *qt3-classified* qt3-failures) (values nil nil))
    (multiple-value-bind (x-drift x-unmatched)
        (if xslt-failures (count-drift *xslt-classified* xslt-failures) (values nil nil))
      (let ((drift (append q-drift x-drift))
            (unmatched (append q-unmatched x-unmatched)))
        (format stream "~%## Reconciliation~%~%")
        (if (null drift)
            (format stream "Every MATCHED row count above was re-checked against a live census~%at emission and agrees.~%")
            (progn
              (format stream "**Row counts that have DRIFTED since classification** — recorded~%")
              (format stream "versus live at emission. Shown rather than silently corrected, because~%")
              (format stream "a moving count usually means the frontier moved under the row:~%~%")
              (format stream "| mechanism | recorded | live |~%|---|---:|---:|~%")
              (dolist (d drift)
                (format stream "| ~a | ~d | ~d |~%" (first d) (second d) (third d)))))
        (when unmatched
          (format stream "~%**Rows the census could not reconcile** — their labels are human~%")
          (format stream "summaries rather than live census keys, so their counts are as recorded~%")
          (format stream "at classification and were NOT re-checked. Read them with that caveat:~%~%")
          (dolist (u unmatched)
            (format stream "- ~a~%" u))))))
  (values))

(defun self-test ()
  "The classifier's own falsification. Returns (values pass fail).

   Three things are checked, and the third is the one that matters:
   the KNOWN-BAD controls. A classifier that answers `tractable` to
   everything would satisfy any test built only from cases that ARE
   tractable, so the controls assert that specific mechanisms are
   refused."
  (let ((pass 0) (fail 0))
    (flet ((ok (name test)
             (if test (incf pass)
                 (progn (incf fail) (format t "~&  x  ~a~%" name)))))
      ;; --- harness screen
      (ok "harness: unbound variable is screened"
          (harness-p "signaled [XPST0008] unbound variable: $uri"))
      (ok "harness: an ordinary wrong value is NOT screened"
          (not (harness-p "assert-deep-eq 3 (got 4)")))
      ;; --- absent detection
      (ok "absent: undefined function is N"
          (absent-p "signaled The function fn:parse-ietf-date is undefined."))
      (ok "absent: a wrong VALUE is not absence"
          (not (absent-p "[FORG0001] cast as Q{u}nota: value :NAN violates :ENUMERATION")))
      ;; --- mechanism collapse
      (ok "mechanism: two raises of one code share a key"
          (string= (mechanism-key "expected error (\"XPTY0004\"), raised XTDE0000 — undeclared code mismatch")
                   (mechanism-key "expected error (\"FOAP0001\"), raised XTDE0000 — undeclared code mismatch")))
      ;; --- Step 1: the ABSENT screen, wired 2026-08-28. ------------
      ;; The defect these guard: an absent feature reported through the
      ;; code-mismatch path was keyed by its CODE, so 160 undefined
      ;; functions sat inside the sheet's largest T1 row for a
      ;; fortnight. Both directions are asserted, because a screen that
      ;; merges everything is as wrong as one that merges nothing.
      (ok "absent: the SAME missing function keys the same through BOTH paths"
          (string= (mechanism-key "signaled The function |com.afluentlife.fn|:|transform| is undefined.")
                   (mechanism-key "expected error (\"FOXT0001\"), raised XTDE0000 [UNDEFINED-FUNCTION: The function |com.afluentlife.fn|:|transform| is undefined.] — undeclared code mismatch")))
      (ok "absent: and that key names the FUNCTION, not the code"
          (string= (mechanism-key "signaled The function |com.afluentlife.fn|:|transform| is undefined.")
                   "absent -> fn:transform"))
      (ok "absent: DIFFERENT missing functions do NOT share a key"
          (not (string= (mechanism-key "signaled The function |com.afluentlife.fn|:|transform| is undefined.")
                        (mechanism-key "signaled The function |com.afluentlife.fn|:|collation-key| is undefined."))))
      (ok "absent: a code mismatch that is NOT absent keeps the raise-path key"
          (string= (mechanism-key "expected error (\"XPTY0004\"), raised XTDE0000 [TYPE-ERROR: The value 100 is not of type STRING] — undeclared code mismatch")
                   "code-mismatch -> raised XTDE0000"))
      (ok "absent: an unlisted namespace package keeps its full name rather than guessing"
          (string= (mechanism-key "signaled The function |some.other.ns|:|thing| is undefined.")
                   "absent -> some.other.ns:thing"))
      ;; The two shapes the XSLT corpus had and QT3 did not. Both
      ;; produced a MALFORMED key (`absent -> map:` with a newline in
      ;; it) rather than a wrong bucket, which is the kind of defect
      ;; that ships because the count still looks plausible.
      (ok "absent: an INTERNAL symbol (|pkg|::|local|) reads the same as an external one"
          (string= (mechanism-key "expected error XPST0017, got: The function |com.afluentlife.map|::|collation| is undefined.")
                   "absent -> map:collation"))
      (ok "absent: a reason that WRAPS mid-QName still yields a clean key"
          (string= (mechanism-key (format nil "expected error XTRE1495|XTDE1490, got: The function~%   |com.afluentlife.fn|::|current-output-uri|~%   is undefined."))
                   "absent -> fn:current-output-uri"))
      (ok "absent: no key may contain whitespace debris"
          (let ((k (mechanism-key (format nil "The function~%  |com.afluentlife.map|::|collation|~%  is undefined."))))
            (and (not (find #\Newline k)) (string= k "absent -> map:collation"))))
      (ok "absent: a signature with no subject still keys as absent, not as a lump"
          (let ((k (mechanism-key "sx-foo: unsupported instruction xsl:whatever")))
            (and (> (length k) 9) (string= "absent -> " k :end2 10))))
      (ok "mechanism: different raised codes do NOT share a key"
          (not (string= (mechanism-key "expected error (\"X\"), raised XTDE0000")
                        (mechanism-key "expected error (\"X\"), raised XPST0008"))))
      (ok "mechanism: case detail is scrubbed, shape retained"
          (string= (mechanism-key "assert-deep-eq 3 (got 4)")
                   (mechanism-key "assert-deep-eq 17 (got 92)")))
      ;; --- THE CONTROLS: the naming requirement must REFUSE
      (ok "control: T1 without a named enumeration is REFUSED"
          (null (ignore-errors
                  (classify :mechanism "m" :count 1 :bucket :t1))))
      (ok "control: T2 without a named second implementation is REFUSED"
          (null (ignore-errors
                  (classify :mechanism "m" :count 1 :bucket :t2))))
      (ok "control: T1 WITH an enumeration is accepted"
          (classification-p
           (classify :mechanism "m" :count 1 :bucket :t1
                     :named-enumeration "F&O 19.1 casting matrix")))
      (ok "control: N needs no naming"
          (classification-p (classify :mechanism "m" :count 1 :bucket :n)))
      ;; --- the transcript join: the 20%-undercount defect, pinned.
      ;; A wrapped record must come out as ONE failure carrying its
      ;; whole reason, and the record after it must survive.
      (let ((fs (parse-qt3-transcript
                 (list "  x  case-a: signaled The function"
                       "                                    fn:zap"
                       "                                    is undefined."
                       "  x  case-b: assert-true (got :FALSE)"
                       "    fn/zap.xml: 3 run, 1 pass, 2 fail, 0 skip"))))
        (ok "join: a wrapped record parses as ONE failure, not three"
            (= 2 (length fs)))
        (ok "join: the wrapped reason is reassembled whole"
            (search "is undefined" (failure-reason (first fs))))
        (ok "join: the record AFTER a wrapped one survives"
            (equal "case-b" (failure-case (second fs))))
        (ok "join: a non-failure line ends the record, not the parse"
            (search ":FALSE" (failure-reason (second fs)))))
      ;; --- the identity fallback for reasons that carry nothing
      (ok "family: trailing case number is dropped"
          (equal "fn-element-with-id" (case-family "fn-element-with-id-3")))
      (ok "family: a suffixed number is dropped too"
          (equal "format-date" (case-family "format-date-007a")))
      (ok "family: bare trailing digits are dropped"
          (equal "nodeexpression" (case-family "nodeexpression12")))
      (ok "family: an internal digit-bearing segment is KEPT"
          (equal "K2-NodeTest" (case-family "K2-NodeTest-22")))
      (ok "identity: two cases of one family share a key"
          (string= (mechanism-key "assert-true (got :FALSE)"
                                  (make-failure :qt3 nil "fn-doc-available-5" "assert-true (got :FALSE)"))
                   (mechanism-key "assert-true (got :FALSE)"
                                  (make-failure :qt3 nil "fn-doc-available-9" "assert-true (got :FALSE)"))))
      (ok "identity: two FAMILIES do not share a key"
          (not (string= (mechanism-key "assert-true (got :FALSE)"
                                       (make-failure :qt3 nil "fn-doc-available-5" "assert-true (got :FALSE)"))
                        (mechanism-key "assert-true (got :FALSE)"
                                       (make-failure :qt3 nil "environment-variable-5" "assert-true (got :FALSE)")))))
      (ok "identity: a DISCRIMINATING reason still keys on its content"
          (string= (mechanism-key "expected error (\"X\"), raised XTDE0000"
                                  (make-failure :qt3 nil "any-case-1" "expected error (\"X\"), raised XTDE0000"))
                   "code-mismatch -> raised XTDE0000"))
      ;; --- count-drift: both directions, per the ledgers' own lesson
      (let ((corpus (list (make-failure :qt3 nil "k-1" "expected error (\"A\"), raised XTDE0000")
                          (make-failure :qt3 nil "k-2" "expected error (\"B\"), raised XTDE0000"))))
        (multiple-value-bind (drift unmatched)
            (count-drift (list (classify :mechanism "code-mismatch -> raised XTDE0000"
                                         :count 5 :bucket :t1 :named-enumeration "e")
                               (classify :mechanism "a human label, not a census key"
                                         :count 9 :bucket :n))
                         corpus)
          (ok "drift: a stale count is reported with both numbers"
              (equal drift '(("code-mismatch -> raised XTDE0000" 5 2))))
          (ok "drift: an unmatchable label is REPORTED, not folded into agreement"
              (equal unmatched '("a human label, not a census key")))))
      ;; --- determinism (the kill criterion's mechanical half)
      (ok "determinism: the same reason always keys the same"
          (string= (mechanism-key "expected error (\"A\"), raised XTDE0000")
                   (mechanism-key "expected error (\"A\"), raised XTDE0000"))))
    (format t "~&  tractability self-test: ~D pass, ~D fail~%" pass fail)
    (values pass fail)))
