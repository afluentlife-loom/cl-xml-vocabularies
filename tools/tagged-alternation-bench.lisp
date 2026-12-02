;;;; tagged-alternation-bench.lisp — the five benchmarks from
;;;; docs/tagged-alternation-scope.md, written BEFORE the mechanism.
;;;;
;;;; Stage B, and it can do more here than it could on the Thompson
;;;; arc. There the harness mostly reported ABSENT and waited. Here
;;;; every ALTERNATIVE the fused mechanism must beat already exists —
;;;; the bitmask classifier, N separate steppers, the naive
;;;; try-each-pattern loop — so this establishes each baseline NOW,
;;;; and the fused column lands beside numbers that were measured
;;;; before anyone knew what it would score. A baseline taken after
;;;; the fact is a baseline chosen after the fact.
;;;;
;;;; The predictions in docs/tagged-alternation-scope.md are recorded
;;;; against these, and two of them are meant to FAIL:
;;;;   B1 fusion should LOSE to the bitmask classifier on its own five
;;;;      types (one AND per byte is hard to beat);
;;;;   B3 fusion's advantage should COLLAPSE on disjoint first
;;;;      characters — if it loses there, per-branch overhead is real.
;;;;
;;;; TO RUN:
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;     --eval '(asdf:load-system :cl-xml-vocabularies/xsd)' \
;;;;     --load tools/tagged-alternation-bench.lisp \
;;;;     --eval '(tagged-alternation-bench:run)'

(defpackage #:tagged-alternation-bench
  (:use #:cl)
  (:local-nicknames (#:re #:heddle)
                    (#:xsd #:cl-xml-vocabularies/xsd))
  (:export #:run #:tagged-available-p #:parity
           #:bench-vs-classifier #:bench-shared-prefix #:bench-disjoint
           #:bench-enum-usecase #:bench-live-tags))

(in-package #:tagged-alternation-bench)

(defun tagged-available-p ()
  "Is the tagged-alternation API present? Probed, not assumed — this
   file is expected to run for a while before it is."
  (let ((s (find-symbol "COMPILE-TAGGED-ALTERNATION" '#:heddle)))
    (and s (fboundp s))))

(defun compile-tagged (pairs)
  (funcall (find-symbol "COMPILE-TAGGED-ALTERNATION" '#:heddle)
           pairs))

(defun match-tagged (compiled input)
  (funcall (find-symbol "MATCH-TAGGED" '#:heddle)
           compiled input))

(defun ns-per (thunk reps)
  (handler-case
      (let ((t0 (get-internal-real-time)))
        (dotimes (i reps) (funcall thunk))
        (* 1000000000.0 (/ (- (get-internal-real-time) t0)
                           (float reps) internal-time-units-per-second)))
    (error () :error)))

(defun cell (v)
  (cond ((eq v :error)  "     ERROR")
        ((eq v :absent) "    ABSENT")
        ((null v)       "       -   ")
        (t (format nil "~8,1f ns" v))))

;;; ===================================================================
;;; The alternatives that exist today — the things fusion must beat
;;; ===================================================================

(defun sequential-match (patterns input)
  "The loop a consumer writes today: try each compiled pattern until
   one matches. O(patterns) whole-input passes."
  (loop for (tag . compiled) in patterns
        when (re:xpath-regex-match-p compiled input)
          return tag))

(defvar *live-scratch* (make-array 64 :adjustable t :fill-pointer 0)
  "Reused live list for PARALLEL-STEPPERS. The first cut did COPY-LIST
   and DELETE-IF per call, which conses N cells every time and makes
   the alternative look worse than it is. A benchmark that beats a
   straw man has measured nothing.")

(defun parallel-steppers (steppers input)
  "N separate steppers over ONE pass of the input — option 1 from the
   composition conversation, in its BETTER form. Dead machines are
   dropped from a dense live list rather than tested with a flag every
   character, so the per-unit cost is O(live) and not O(N). Returns
   the tags still alive at the end.

   This is the number fusion has to beat, so it is implemented as well
   as the alternative deserves rather than as a straw man."
  (let ((live *live-scratch*))
    (setf (fill-pointer live) 0)
    (dolist (s steppers)
      (re:stepper-reset (cdr s))
      (vector-push-extend s live))
    (loop for i from 0 below (length input)
          for ch = (char input i)
          while (plusp (fill-pointer live))
          do ;; Compact in place: survivors slide down, dead ones are
             ;; simply not carried. O(live) per unit, no consing, no
             ;; per-machine flag test.
             (let ((keep 0))
               (dotimes (k (fill-pointer live))
                 (let ((entry (aref live k)))
                   (unless (eq (re:stepper-feed (cdr entry) ch) :dead)
                     (setf (aref live keep) entry)
                     (incf keep))))
               (setf (fill-pointer live) keep)))
    (loop for k from 0 below (fill-pointer live)
          for entry = (aref live k)
          when (eq (re:stepper-finish (cdr entry)) :matched)
            collect (car entry))))

;;; ===================================================================
;;; 1 — against the bitmask classifier, on its own five types
;;; ===================================================================

(defparameter *lexical-five*
  '((:date    . "^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$")
    (:time    . "^(?:[0-9]{2}:[0-9]{2}:[0-9]{2})$")
    (:boolean . "^(?:true|false)$")
    (:integer . "^(?:[0-9]+)$")
    (:decimal . "^(?:[0-9]*\\.[0-9]*)$"))
  "The classifier's domain, as patterns. CLASSIFY-LEXICAL decides these
   with one AND per byte and no automaton at all.")

(defparameter *lexical-inputs*
  '("2026-08-20" "12:34:56" "true" "42" "3.14" "not-any-of-them"))

(defun bench-vs-classifier (&key (reps 20000))
  (format t "~&~%=== 1. vs the bitmask classifier (EXPECTED TO LOSE) ===~%")
  (format t "  classify-lexical is one AND per byte; this is the multiple to learn~%")
  (let* ((compiled (let ((re:*regex-backend* :thompson))
                     (loop for (tag . pat) in *lexical-five*
                           collect (cons tag (re:compile-xpath-regex pat)))))
         (fused (when (tagged-available-p) (compile-tagged *lexical-five*))))
    (format t "~&  ~20a ~11a ~11a ~11a~%" "input" "classifier" "sequential" "FUSED")
    (dolist (input *lexical-inputs*)
      (format t "~&  ~20a ~11a ~11a ~11a~%" input
              (cell (ns-per (lambda () (xsd:lexical-type-of-string input)) reps))
              (cell (ns-per (lambda () (sequential-match compiled input)) reps))
              (if fused
                  (cell (ns-per (lambda () (match-tagged fused input)) reps))
                  (cell :absent))))))

;;; ===================================================================
;;; 2 / 3 — the composition claim, and its control
;;; ===================================================================

(defun shared-prefix-patterns (n)
  "N patterns sharing a long first segment. A fused NFA walks the
   prefix ONCE; N machines walk it N times. This is the structural
   claim from the composition conversation."
  (loop for i from 0 below n
        collect (cons (intern (format nil "SHARED-~D" i) :keyword)
                      (format nil "^(?:[0-9]{4}-[0-9]{2}-[0-9]{2}T~2,'0D:[0-9]{2})$" i))))

(defun disjoint-patterns (n)
  "N patterns whose FIRST character already separates them. The
   control: fusion should have nothing to share, so its advantage
   should collapse to about nothing. If it LOSES here, the per-branch
   overhead is real and the scope brief's D1 needs revisiting."
  (loop for i from 0 below n
        for ch = (code-char (+ (char-code #\a) i))
        collect (cons (intern (format nil "DISJOINT-~D" i) :keyword)
                      (format nil "^(?:~C[0-9]{4})$" ch))))

(defun bench-set (label patterns input &key (reps 4000))
  (let* ((compiled (let ((re:*regex-backend* :thompson))
                     (loop for (tag . pat) in patterns
                           collect (cons tag (re:compile-xpath-regex pat)))))
         (steppers (loop for (tag . c) in compiled
                         collect (cons tag (re:make-regex-stepper c))))
         (fused (when (tagged-available-p) (compile-tagged patterns))))
    (format t "~&  ~14a ~11a ~11a ~11a~%" label
            (cell (ns-per (lambda () (sequential-match compiled input)) reps))
            (cell (ns-per (lambda () (parallel-steppers steppers input)) reps))
            (if fused
                (cell (ns-per (lambda () (match-tagged fused input)) reps))
                (cell :absent)))))

(defun bench-shared-prefix ()
  (format t "~&~%=== 2. shared prefix — fusion EXPECTED TO WIN, growing with N ===~%")
  ;; TWO inputs, because the SEQUENTIAL column saturates on a matching
  ;; one: it stops at the pattern that matches, so N=8 and N=32
  ;; measured identically in the first run (2373 vs 2377 ns) and the
  ;; growth the benchmark exists to show was invisible. The
  ;; no-match row is the one where all N are actually tried.
  (format t "~&  ~14a ~11a ~11a ~11a~%" "N patterns" "sequential" "N steppers" "FUSED")
  (dolist (n '(2 8 32))
    (bench-set (format nil "N=~d match" n) (shared-prefix-patterns n)
               "2026-08-20T07:30"))
  (dolist (n '(2 8 32))
    (bench-set (format nil "N=~d NO match" n) (shared-prefix-patterns n)
               "2026-08-20T99:99")))

(defun bench-disjoint ()
  (format t "~&~%=== 3. disjoint first char — the CONTROL, advantage should vanish ===~%")
  (format t "~&  ~14a ~11a ~11a ~11a~%" "N patterns" "sequential" "N steppers" "FUSED")
  (dolist (n '(2 8 20))
    (bench-set (format nil "N=~d match" n) (disjoint-patterns n) "c1234"))
  (dolist (n '(2 8 20))
    (bench-set (format nil "N=~d NO match" n) (disjoint-patterns n) "zzzzz")))

;;; ===================================================================
;;; 4 — the enum use case, end to end
;;; ===================================================================

(defparameter *xsd-lexical-types*
  '((:date     . "^(?:-?[0-9]{4}-[0-9]{2}-[0-9]{2})$")
    (:time     . "^(?:[0-9]{2}:[0-9]{2}:[0-9]{2})$")
    (:datetime . "^(?:-?[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2})$")
    (:boolean  . "^(?:true|false|0|1)$")
    (:integer  . "^(?:[-+]?[0-9]+)$")
    (:decimal  . "^(?:[-+]?(?:[0-9]+\\.[0-9]*|\\.[0-9]+))$")
    (:double   . "^(?:[-+]?(?:[0-9]+(?:\\.[0-9]*)?)[eE][-+]?[0-9]+)$")
    (:duration . "^(?:-?P[0-9]+[YMD])$")
    (:gyear    . "^(?:-?[0-9]{4})$")
    (:hexbin   . "^(?:(?:[0-9a-fA-F]{2})+)$")
    (:ncname   . "^(?:[A-Za-z_][A-Za-z0-9_.-]*)$")
    (:anyuri   . "^(?:[a-z]+://[^ ]+)$"))
  "Twelve builtin lexical spaces — the shape a schema-aware consumer
   actually wants classified. Deliberately overlapping (:integer and
   :gyear both accept `2026`), because ties are D1's question and the
   benchmark should exercise them rather than avoid them.")

(defparameter *corpus-values*
  '("2026-08-20" "07:30:00" "2026-08-20T07:30:00" "true" "-42" "3.14"
    "1.5e10" "P3Y" "2026" "deadBEEF" "element-name" "http://x.example/a"
    "not-a-value-at-all" "" "   "))

(defun bench-enum-usecase (&key (reps 4000))
  (format t "~&~%=== 4. enum use case: 12 XSD lexical types over a value corpus ===~%")
  (let* ((compiled (let ((re:*regex-backend* :thompson))
                     (loop for (tag . pat) in *xsd-lexical-types*
                           collect (cons tag (re:compile-xpath-regex pat)))))
         (steppers (loop for (tag . c) in compiled
                         collect (cons tag (re:make-regex-stepper c))))
         (fused (when (tagged-available-p) (compile-tagged *xsd-lexical-types*))))
    (format t "~&  ~11a ~11a ~11a  (per value, ~d values)~%"
            "sequential" "N steppers" "FUSED" (length *corpus-values*))
    (format t "~&  ~11a ~11a ~11a~%"
            (cell (ns-per (lambda () (dolist (v *corpus-values*)
                                       (sequential-match compiled v)))
                          reps))
            (cell (ns-per (lambda () (dolist (v *corpus-values*)
                                       (parallel-steppers steppers v)))
                          reps))
            (if fused
                (cell (ns-per (lambda () (dolist (v *corpus-values*)
                                           (match-tagged fused v)))
                              reps))
                (cell :absent)))))

(defun parallel-live-tags (steppers input)
  "N separate steppers, feeding INPUT and reading the LIVE SET at every
   unit. The live list IS the candidate set, so option 1 provides the
   narrowing answer too — which is why this comparison, not benchmark
   4, is the one that decides whether fusion has a home."
  (let ((live *live-scratch*) (last '()))
    (setf (fill-pointer live) 0)
    (dolist (s steppers)
      (re:stepper-reset (cdr s))
      (vector-push-extend s live))
    (loop for i from 0 below (length input)
          for ch = (char input i)
          while (plusp (fill-pointer live))
          do (let ((keep 0))
               (dotimes (k (fill-pointer live))
                 (let ((entry (aref live k)))
                   (unless (eq (re:stepper-feed (cdr entry) ch) :dead)
                     (setf (aref live keep) entry)
                     (incf keep))))
               (setf (fill-pointer live) keep)
               ;; read the candidate set, as the consumer would
               (setf last '())
               (dotimes (k keep) (push (car (aref live k)) last))))
    last))

(defun bench-live-tags (&key (reps 4000))
  "THE DECIDING COMPARISON. Both strategies can answer `which types are
   still possible`; this asks which is cheaper at it. Benchmark 4
   compared whole-value classification, where the sequential loop wins
   — but the sequential loop CANNOT answer this question at all, so it
   is absent here by nature rather than by omission."
  (format t "~&~%=== 4b. NARROWING SET per unit — the deciding comparison ===~%")
  (format t "  sequential cannot answer this at all; it is fused vs N steppers~%")
  (let* ((compiled (let ((re:*regex-backend* :thompson))
                     (loop for (tag . pat) in *xsd-lexical-types*
                           collect (cons tag (re:compile-xpath-regex pat)))))
         (steppers (loop for (tag . c) in compiled
                         collect (cons tag (re:make-regex-stepper c))))
         (fused (when (tagged-available-p) (compile-tagged *xsd-lexical-types*)))
         (fused-stepper (when fused (re:make-regex-stepper fused))))
    (format t "~&  ~24a ~13a ~13a~%" "value" "N steppers" "FUSED")
    (dolist (v '("2026-08-20" "-42" "element-name" "not-a-value-at-all"))
      (format t "~&  ~24s ~13a ~13a~%" v
              (cell (ns-per (lambda () (parallel-live-tags steppers v)) reps))
              (if fused-stepper
                  (cell (ns-per (lambda ()
                                  (re:stepper-reset fused-stepper)
                                  (let ((last '()))
                                    (loop for i from 0 below (length v)
                                          do (when (eq (re:stepper-feed
                                                        fused-stepper (char v i))
                                                       :dead)
                                               (return))
                                             (setf last (re:stepper-live-tags
                                                         fused-stepper)))
                                    last))
                                reps))
                  (cell :absent))))))

;;; ===================================================================
;;; 5 — parity: fusion must change the COST, never the ANSWER
;;; ===================================================================

(defun expected-tags (patterns input)
  "Ground truth, computed WITHOUT the mechanism under test: the tags
   whose pattern matches on its own, in declaration order. This is
   available today, which is the point — the oracle predates the
   thing it will judge."
  (let ((re:*regex-backend* :thompson))
    (loop for (tag . pat) in patterns
          when (re:xpath-regex-match-p (re:compile-xpath-regex pat) input)
            collect tag)))

(defun parity (&key (verbose t))
  "(values checked mismatches). Every tagged answer must equal the
   first tag that matches separately. Runs the ORACLE half today and
   reports the tagged half absent until it exists."
  (let ((sets (list (cons "lexical-five" *lexical-five*)
                    (cons "xsd-twelve" *xsd-lexical-types*)
                    (cons "shared-8" (shared-prefix-patterns 8))
                    (cons "disjoint-8" (disjoint-patterns 8))))
        (inputs (append *lexical-inputs* *corpus-values*
                        (list "2026-08-20T07:30" "c1234")))
        (checked 0) (bad 0))
    (when verbose (format t "~&~%=== 5. parity ===~%"))
    (dolist (entry sets)
      (destructuring-bind (label . patterns) entry
        (let ((fused (when (tagged-available-p) (compile-tagged patterns))))
          (dolist (input inputs)
            (let ((expected (expected-tags patterns input)))
              (cond
                ((null fused) (incf checked))
                (t (incf checked)
                   (let ((got (match-tagged fused input)))
                     (unless (eq got (first expected))
                       (incf bad)
                       (when verbose
                         (format t "  MISMATCH ~a / ~s: separate ~s, fused ~s~%"
                                 label input (first expected) got)))))))))))
    (when verbose
      (if (tagged-available-p)
          (format t "  ~d cases, ~d mismatches~%" checked bad)
          (format t "  ~d cases prepared; tagged API ABSENT — oracle side only~%"
                  checked)))
    (values checked bad)))

;;; ===================================================================

(defun run ()
  (format t "~&==========================================================~%")
  (format t "  tagged alternation — docs/tagged-alternation-scope.md~%")
  (format t "  tagged API: ~a~%" (if (tagged-available-p) "present" "ABSENT"))
  (format t "==========================================================~%")
  (bench-vs-classifier)
  (bench-shared-prefix)
  (bench-disjoint)
  (bench-enum-usecase)
  (bench-live-tags)
  (parity)
  (format t "~&~%"))
