;;;; streamability-driver.lisp — the classifier against the W3C
;;;; posture-and-sweep sets.
;;;;
;;;; WHY THIS EXISTS. src/xpath-stream is 455 lines carrying a
;;;; genuinely novel claim — that streamability is derivable from the
;;;; ALGEBRAIC SHAPE of a query's composition rather than
;;;; transliterated from XSLT 3.0's posture × sweep tables — and until
;;;; now it had no tests and was not in verify-everything. Its only
;;;; callers were its own two source files. Meanwhile the W3C material
;;;; that could test the claim has been on disk unread, because the
;;;; XSLT30 driver lists `streaming` in *unsupported-features* so
;;;; every such case skips.
;;;;
;;;; 25 xp-* sets, 919 test-cases, 66,643 <xpath> sub-expressions.
;;;;
;;;; THE COMPARISON IS NOT DIRECT, AND THAT IS THE DESIGN. The suite
;;;; asserts a RESULT POSTURE and SWEEP; the classifier answers
;;;; STREAMABLE or not. They are different questions about the same
;;;; expression, and the honest bridge is narrow:
;;;;
;;;;   expected-streamable := NOT (posture = roaming OR sweep = free-ranging)
;;;;
;;;; Roaming means the result may sit anywhere in the tree; free-
;;;; ranging means the expression may revisit arbitrary parts of it.
;;;; Either one defeats a single bounded-state pass. Every other
;;;; (posture, sweep) pair in these sets is inside the guaranteed
;;;; class.
;;;;
;;;; AND THE SECOND DISTINCTION, WITHOUT WHICH THIS SCORES NONSENSE.
;;;; A NOT-STREAMABLE verdict is two different facts wearing one name:
;;;;
;;;;   :JUDGMENT — the composition does not reassociate into a stream
;;;;               fold. A claim about the EXPRESSION, checkable here,
;;;;               and capable of being WRONG.
;;;;   :COVERAGE — this fragment does not classify that shape yet
;;;;               ("only path IR is classified in v0.1"). A claim
;;;;               about THIS MODULE. It cannot be wrong, only narrow.
;;;;
;;;; Scoring coverage refusals as misclassifications would report a
;;;; false negative rate that is really a to-do list.
;;;;
;;;; WHICH DIRECTION IS THE FAILURE — the first answer was wrong, and
;;;; the data corrected it.
;;;;
;;;; The first version of this file failed on a FALSE NEGATIVE: an
;;;; in-class expression the classifier rejects. That produced 525 of
;;;; them in the first 4,000 expressions, led by `foo/parent::foo`,
;;;; which the suite classifies climbing/consuming — inside the
;;;; guaranteed class, because a streaming processor HAS its ancestor
;;;; stack. The classifier rejects every reverse axis.
;;;;
;;;; But look at what the axis actually predicts. Measured across all
;;;; 25 sets:
;;;;
;;;;   parent::      6876 in-class   1881 roaming
;;;;   ancestor::    5871 in-class   1881 roaming
;;;;   preceding::   2642 in-class   3900 roaming
;;;;
;;;; Every reverse axis appears on BOTH sides. Posture and sweep are a
;;;; property of the whole expression, not of an axis, so "rejects
;;;; reverse axes" cannot be scored as a misclassification of any
;;;; particular expression.
;;;;
;;;; So the polarity inverts, and the corrected reading is the sound
;;;; one:
;;;;
;;;;   REJECTING an in-class expression is NARROWNESS. A v0.1
;;;;   fragment is allowed to be narrow; it says so.
;;;;
;;;;   ACCEPTING a roaming/free-ranging expression is UNSOUNDNESS —
;;;;   claiming a single bounded pass for something that provably
;;;;   needs to revisit the tree. THAT is the failure.
;;;;
;;;; Which also makes the "safely-more-permissive" design claim
;;;; testable for the first time: it may exceed the guaranteed class,
;;;; and it may not cross into roaming/free-ranging.

(in-package #:cl-xml-vocabularies/test)

(defun streamability-set-files ()
  "The posture-and-sweep test-set files, found ON DISK.

   NOT through the catalog, and that is not a shortcut. The W3C
   catalog ships these 25 sets COMMENTED OUT — 260 <test-set>
   elements in the file, 234 of them live, and the streamability
   block sits inside a `<!-- ... -->` with no stated reason. The
   files are all present. Reading the catalog would find nothing and
   report a clean zero, which is the most misleading result available.

   All 25 have context-posture `striding`; the tally counts anything
   else separately rather than silently mis-scoring it, so a set with
   another context posture shows up as a number instead of a wrong
   answer."
  (directory (merge-pathnames "tests/sandp/*/_*-test-set.xml" *xslt30-root*)))

(defstruct streamability-tally
  (agree-streamable 0)      ; in-class, classifier accepts
  (agree-rejected 0)        ; roaming/free-ranging, classifier rejects
  (unsound 0)               ; roaming/free-ranging, classifier ACCEPTS  <- the failure
  (narrow-judgment 0)       ; in-class, rejected by an algebraic judgment
  (narrow-coverage 0)       ; in-class, not classified by this fragment
  (unparseable 0)           ; the XPath parser could not read it at all
  (other-context 0)         ; context-posture other than striding
  (samples nil))

(defun posture-sweep-guaranteed-p (posture sweep)
  "Is (POSTURE, SWEEP) inside the guaranteed-streamable class?

   Roaming results may sit anywhere in the tree; free-ranging sweeps
   may revisit arbitrary parts of it. Either defeats a single
   bounded-state pass, and in these sets they occur together."
  (not (or (equal posture "roaming") (equal sweep "free-ranging"))))

(defun streamability-cases (ts-root)
  "Every (CONTEXT-POSTURE XPATH RESULT-POSTURE RESULT-SWEEP) in a set.

   One <test-case> holds MANY <xpath part=N> expressions sharing one
   assertion — the suite's own shape, and the reason a `case` count
   understates this material by a factor of ~70."
  (let ((rows '()))
    (dolist (tc (find-children ts-root "test-case") (nreverse rows))
      (let* ((test (find-first-child tc "test"))
             (ps (and test (find-first-child test "posture-and-sweep")))
             (result (find-first-child tc "result"))
             (assertion (and result (find-first-child result "assert-posture-and-sweep"))))
        (when (and ps assertion)
          (let ((context (attr ps "context-posture"))
                (posture (attr assertion "result-posture"))
                (sweep (attr assertion "result-sweep"))
                (name (attr tc "name")))
            (dolist (xpath (find-children ps "xpath"))
              (push (list name context (nav:string-value xpath) posture sweep)
                    rows))))))))

(defun score-streamability-row (row tally)
  (destructuring-bind (name context expression posture sweep) row
    (unless (equal context "striding")
      (incf (streamability-tally-other-context tally))
      (return-from score-streamability-row))
    (let ((guaranteed (posture-sweep-guaranteed-p posture sweep))
          (query (handler-case
                     (cl-xml-vocabularies/xpath-stream:compile-stream-query expression)
                   (error () nil))))
      (cond
        ((null query) (incf (streamability-tally-unparseable tally)))
        ((cl-xml-vocabularies/xpath-stream:query-streamable-p query)
         (cond
           (guaranteed (incf (streamability-tally-agree-streamable tally)))
           (t
            ;; Accepting something the spec analyses as roaming /
            ;; free-ranging: a claim of one bounded pass over an
            ;; expression that provably revisits the tree.
            (incf (streamability-tally-unsound tally))
            (when (< (length (streamability-tally-samples tally)) 12)
              (push (format nil "~a: ~a~%      suite says ~a/~a; classifier says STREAMABLE (~a)"
                            name expression posture sweep
                            (cl-xml-vocabularies/xpath-stream:query-spec-status query))
                    (streamability-tally-samples tally))))))
        ((not guaranteed) (incf (streamability-tally-agree-rejected tally)))
        ((eq (cl-xml-vocabularies/xpath-stream:query-reason-kind query) :coverage)
         (incf (streamability-tally-narrow-coverage tally)))
        (t (incf (streamability-tally-narrow-judgment tally)))))))

(defparameter *streamability-known-narrow* 46011
  "In-class expressions this fragment does not accept, measured.

   A RATCHET, set from a real run. Coverage may grow, and the number
   may not grow BACK without someone changing this line. NIL disables
   the ratchet.

   2026-08-12, first measurement: 32,016 (16,947 algebraic judgment +
   15,069 outside the v0.1 fragment) — with 20,158 expressions not
   parsing at all.

   2026-08-12, after Q{uri}local: 46,068. THE RATCHET FIRED, and it
   was right to: narrowness genuinely rose. It rose because 20,158
   previously unparseable expressions became visible, and the fragment
   does not accept most of them — the same classifier now judged
   against more material. Raised deliberately, with the reason, which
   is the only way a ratchet may ever move in the wrong direction.

   2026-08-22, after the strict/lenient namespace dispatch
   (stream-fold-symbols-2026-08, 00c3e67): 46,011. LOWERED to match,
   because the ratchet only fires on EXCEEDING the declared value —
   left at 46,068 it would have carried 57 expressions of slack for a
   future regression to re-narrow into silently. The -57 are Q{uri}
   local / resolved-prefix node tests the fragment now accepts and the
   W3C tables agree are streamable (agree-streamable 60 -> 117); a
   further 369 moved from :coverage rejection (\"unsupported node
   test\", a module limit) to :judgment rejection (non-forward axes
   etc., a checkable claim about the expression) — same total effect
   on narrowness, better reason quality, coverage bucket 21,520 ->
   21,094.

   2026-08-26, after the v0.2 VALUE-SHAPED fragment: 46,011,
   UNCHANGED -- and that is the measurement, not an omission. The
   value fragment was expected to lower this number. It cannot:
   bucketing all 66,643 striding rows by parsed IR head gives 46,128
   PATH-guaranteed + 20,515 PATH-not -- every row is a path, so there
   is nothing value-shaped in the corpus for a wider fragment to
   reclassify, and this suite returns bit-identical numbers before
   and after (117 / 20,515 / 24,917 / 21,094 / unsound 0). Which
   makes it a REGRESSION PIN on the path side and NO evidence about
   value shape -- an accept-everything value fragment would leave
   this number and this suite green exactly as they are. That is why
   the value fragment has its own oracle in
   test/value-shape-streamability.lisp, whose must-REJECT cells
   carry the weight.")

(defun run-streamability-conformance (&key (verbose nil) (max-expressions nil))
  "Score the classifier against every xp-* set.

   Returns (values PASS FAIL) for the gate. MAX-EXPRESSIONS bounds a
   quick run; the gate passes NIL and scores all of them."
  (let ((tally (make-streamability-tally))
        (seen 0))
    (dolist (ts-path (streamability-set-files))
      (handler-case
          (let* ((ts-doc (parse-xml-file ts-path))
                 (ts-root (nav:document-element ts-doc)))
            (when verbose
              (format t "~&  ~a~%" (pathname-name ts-path)) (finish-output))
            (dolist (row (streamability-cases ts-root))
              (when (and max-expressions (>= seen max-expressions))
                (return))
              (incf seen)
              (score-streamability-row row tally)))
        (error (c)
          ;; Reported, never swallowed: an unreadable set that counted
          ;; as zero expressions would look exactly like a set that
          ;; passed.
          (format t "~&  SET UNREADABLE ~a: ~a~%" (pathname-name ts-path) c))))
    (report-streamability tally seen)
    (let* ((narrow (+ (streamability-tally-narrow-judgment tally)
                      (streamability-tally-narrow-coverage tally)))
           (fail (streamability-tally-unsound tally)))
      ;; Narrowness ratchets DOWNWARD. Growing it means the fragment
      ;; got narrower than it was, which is a regression even though
      ;; nothing became unsound.
      (when (and *streamability-known-narrow*
                 (> narrow *streamability-known-narrow*))
        (format t "~&  RATCHET: narrowness rose to ~D (declared ~D)~%"
                narrow *streamability-known-narrow*)
        (incf fail))
      ;; PASS counts the comparisons that produced an agreement, not
       ;; every expression looked at. An unparseable expression and one
       ;; this fragment declines to classify are non-decisions; calling
       ;; them passes would inflate the gate's total with work that was
       ;; never done — 66,643 rather than the 14,469 answers actually
       ;; checked.
      (values (+ (streamability-tally-agree-streamable tally)
                 (streamability-tally-agree-rejected tally))
              fail))))

(defun report-streamability (tally seen)
  (format t "~&~%=== streamability classifier vs W3C posture/sweep ===~%")
  (format t "  expressions scored        ~6D~%" seen)
  (format t "  agree: streamable         ~6D~%" (streamability-tally-agree-streamable tally))
  (format t "  agree: correctly rejected ~6D~%" (streamability-tally-agree-rejected tally))
  (format t "  UNSOUND (accepts roaming) ~6D   <- the only failure~%"
          (streamability-tally-unsound tally))
  (format t "  narrow: algebraic judgment ~5D~%" (streamability-tally-narrow-judgment tally))
  (format t "  narrow: outside v0.1       ~5D~%" (streamability-tally-narrow-coverage tally))
  (format t "  unparseable               ~6D~%" (streamability-tally-unparseable tally))
  (when (plusp (streamability-tally-other-context tally))
    (format t "  other context posture     ~6D~%" (streamability-tally-other-context tally)))
  (dolist (sample (reverse (streamability-tally-samples tally)))
    (format t "~&    x  ~a~%" sample))
  (format t "=====================================================~%"))
