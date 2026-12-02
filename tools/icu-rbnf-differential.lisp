;;;; icu-rbnf-differential.lisp — src/fn/rbnf.lisp against ICU, every
;;;; public rule set of every vendored CLDR locale.
;;;;
;;;; Run by tools/icu-rbnf-differential.sh, which builds the oracle
;;;; (tools/icu-rbnf-oracle.c) and passes its path in RBNF_ORACLE; the
;;;; report goes to RBNF_REPORT. Every mismatch falls in one of three
;;;; buckets, and the first two fail the run:
;;;;
;;;; - WORDS: the spellings differ. The interpreter is wrong, or CLDR and
;;;;   ICU have parted; either way it is to be read. 0 at 2026-09-29.
;;;; - PATTERN: the two agree once digits are ASCII and group separators
;;;;   gone — a =#,##0= fallback past a rule set's word range, rendered in
;;;;   the wrong grouping, separator or digits. 94,278 at 2026-09-29, when
;;;;   CLDR's number symbols were not vendored; 0 since 2026-09-30, when
;;;;   data/cldr/number-symbols.xml (tools/cldr-number-symbols.sh) and the
;;;;   pattern's own group sizes made every one exact — so a PATTERN
;;;;   mismatch is now a fault too.
;;;; - ICU-INT32: n >= 2^31 in a rule with a $(…)$ plural. ICU is wrong
;;;;   there: nfrule.cpp hands the plural format static_cast<int32_t> of
;;;;   the quotient, which wraps (en 99,999,999,999 is "…st" in ICU 78).
;;;;   117 at 2026-09-29, all digits-ordinal; each below 2^31 agreed.
;;;;
;;;; A first version counted "ours contains a digit" as PATTERN, which
;;;; hid those 117 as well as anything else with digits in it; the
;;;; bucket is the ungrouped comparison or nothing.

(in-package #:cl-xml-vocabularies/fn)

(defun rbnf-diff-numbers ()
  "-20..2100, five numbers around each power of ten 10^3..10^15, and a
   few that exercise several rules at once."
  (append (loop for n from -20 to 2100 collect n)
          (loop for e from 3 to 15
                append (list (expt 10 e) (1+ (expt 10 e)) (* 2 (expt 10 e))
                             (1- (expt 10 e)) (+ (expt 10 e) 101)))
          '(12345 21000 99999 100100 123456 999999 1234567 21000000 123456789
            2000000001 987654321012)))

(defun rbnf-diff-ungrouped (s)
  "S with every decimal digit as ASCII and the group separators gone."
  (with-output-to-string (o)
    (loop for c across s
          do (cond ((digit-char-p c) (write-char (digit-char (digit-char-p c)) o))
                   ((member c (list #\, #\. #\Space #\' (code-char #xA0)
                                    (code-char #x202F) (code-char #x2019))))
                   (t (write-char c o))))))

(defun rbnf-diff-icu (oracle locale rule-set numbers input)
  "ICU's spellings of NUMBERS by LOCALE's RULE-SET, n → string."
  (with-open-file (o input :direction :output :if-exists :supersede)
    (format o "~{~d~%~}" numbers))
  (let ((out (uiop:run-program (list oracle locale (concatenate 'string "%" rule-set) "-")
                               :input input :output :string :external-format :utf-8
                               :ignore-error-status t))
        (table (make-hash-table)))
    (dolist (line (uiop:split-string out :separator '(#\Newline)) table)
      (let ((tab (position #\Tab line)))
        (when tab
          (setf (gethash (parse-integer line :end tab) table) (subseq line (1+ tab))))))))

(defun rbnf-diff-plural-rule-p (set n locale &optional (depth 0))
  "Does the rule SET formats N with carry a $(…)$ plural — itself, or
   through a `=%other=' that hands N on unchanged? The second is how
   Swedish's digits-ordinal-neuter reaches the feminine set's plural;
   looking at the first rule only filed 55 of ICU's int32 cases as
   WORDS mismatches."
  (let ((rule (ignore-errors (%rbnf-find-rule set (abs n)))))
    (and rule (< depth 8)
         (some (lambda (seg)
                 (and (consp seg)
                      (case (first seg)
                        (:plural t)
                        (:same (let ((target (second seg)))
                                 (and (consp target) (eq (first target) :rule-set)
                                      (let ((next (gethash (second target)
                                                           (rbnf-rule-sets locale))))
                                        (and next (rbnf-diff-plural-rule-p
                                                   next n locale (1+ depth))))))))))
               (rbnf-rule-body rule)))))

(defun run-rbnf-differential (&key oracle report
                                   (locales (mapcar #'pathname-name
                                                    (directory (merge-pathnames
                                                                "*.xml" (%cldr-pathname "rbnf/"))))))
  "Every public rule set of LOCALES against ICU. Writes the first five
   WORDS or PATTERN mismatches per rule set to REPORT and answers a plist
   of the bucket counts, :CASES, and :SETS, the rule sets with either.

   Falsified 2026-09-29: rollback switched off (mutant R1) is 198 WORDS
   in en alone; the plural chosen by n rather than the quotient (R7) is
   56 in lb. The ICU-INT32 bucket is blind by construction — a real
   fault at n >= 2^31 in a plural rule lands there too (R7 put 48 of
   lb's there) — so a change to that region needs its own claim below
   2^31, where ICU is sound."
  (let ((numbers (rbnf-diff-numbers))
        (input (merge-pathnames "icu-rbnf-input.txt" (uiop:temporary-directory)))
        (cases 0) (words 0) (pattern 0) (int32 0) (sets '()))
    (with-open-file (out report :direction :output :if-exists :supersede
                                :external-format :utf-8)
      (dolist (locale locales)
        (let ((table (rbnf-rule-sets locale)))
          (when table
            (maphash
             (lambda (name set)
               (unless (rbnf-rule-set-private-p set)
                 (let ((icu (rbnf-diff-icu oracle locale name numbers input)) (miss 0))
                   (dolist (n numbers)
                     (let ((theirs (gethash n icu))
                           (ours (handler-case (rbnf-format n locale name)
                                   (error (e) (format nil "#ERROR ~a" e)))))
                       (incf cases)
                       (cond ((equal theirs ours))
                             ((and theirs (string= (rbnf-diff-ungrouped ours)
                                                   (rbnf-diff-ungrouped theirs)))
                              (incf pattern)
                              (when (<= (incf miss) 5)
                                (format out "~a %~a ~d (PATTERN)~%  icu:  ~a~%  ours: ~a~%"
                                        locale name n theirs ours)))
                             ((and (>= (abs n) (expt 2 31)) (rbnf-diff-plural-rule-p set n locale))
                              (incf int32))
                             (t
                              (incf words)
                              (when (<= (incf miss) 5)
                                (format out "~a %~a ~d~%  icu:  ~a~%  ours: ~a~%"
                                        locale name n theirs ours))))))
                   (when (plusp miss) (push (list locale name miss) sets)))))
             table)))))
    (list :cases cases :words words :pattern pattern :icu-int32 int32
          :sets (sort sets #'> :key #'third))))
