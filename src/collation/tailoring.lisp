;;;; tailoring.lisp — locale tailorings of the root collation: the `lang'
;;;; parameter of F&O 3.1 §5.3.3, and the `lang' of xsl:sort / xsl:merge-key.
;;;;
;;;; WHERE THE RULES COME FROM. data/cldr/collation/LANG.rules, written by
;;;; tools/collation-rules/extract.sh from the installed ICU's ucol_getRules —
;;;; the LDML rule string (UTS #35 Part 5, "Collation Tailorings") ICU
;;;; compiles from CLDR's collation/LANG.xml. Data, interpreted here; never
;;;; typed. Line 1 of each file is its provenance.
;;;;
;;;; WHAT IS INTERPRETED. The rule subset the shipped files use, and a
;;;; refusal for the rest (a file that needs more fails to load, loudly):
;;;;
;;;;   &X              reset to X's collation elements
;;;;   &[before 1]X    reset to just before X at the primary level
;;;;   <  <<  <<<      primary / secondary / tertiary difference
;;;;   =               identical
;;;;   Y/Z             extension: Y sorts as itself followed by Z
;;;;
;;;; Prefixes (`|'), quoting, escapes, contractions (a multi-character Y)
;;;; and the other [before n] / [first …] / [import …] forms are refused.
;;;;
;;;; HOW WEIGHTS ARE PLACED. Root weights are integers. A tailored element
;;;; goes AFTER the current position at its level, by a step of 1/16 — so it
;;;; lies between the reset's weight and the next root weight at that level,
;;;; which is at least 1 above. A collation carrying a tailoring emits its
;;;; sort keys scaled by +TAILORING-SCALE+ (COLLATION-SORT-KEY), keeping
;;;; every weight an integer character code; untailored collations are
;;;; unchanged. Fifteen steps fit in a gap; a rule chain needing more is
;;;; refused.
;;;;
;;;; MEASURED against ICU (PostgreSQL 18.4's sv-x-icu / und-x-icu, the
;;;; reference_pg_icu_collation_oracle), 2026-10-05: a 43-item list — every
;;;; tailored character, its root neighbours (y ý, v w, th þ, d đ ð, e é),
;;;; and Swedish place names — sorts IDENTICALLY to ICU under lang=sv and
;;;; under root, and the two orders differ from each other. A suspected gap
;;;; (ü against root's y+accent ý) was not one: ICU puts ý before ü too.

(in-package #:cl-xml-vocabularies/collation)

(defparameter +tailoring-step+ 1/16)

(defvar *tailorings* (host:make-hash-table* :test 'equal :synchronized t)
  "LANG → TAILORING, or :NONE when there are no rules for it. Filled on
   first use from data/cldr/collation/. Synchronized because evaluations
   on several threads fill it at once: unsynchronized it lost entries
   without a condition (internal record of 2026-11-24).")

(defun %tailoring-rules-pathname (lang)
  "The shipped rules file for LANG, data/cldr/collation/LANG.rules — or NIL
   when LANG holds a `/' or a `..', which would make a path out of the
   collation URI's lang that leaves data/cldr/: such a lang names no shipped
   data, whatever the trust (decision of 2026-11-10, internal record of 2026-11-09)."
  (unless (or (find #\/ lang) (search ".." lang))
    (asdf:system-relative-pathname
     :cl-xml-vocabularies
     (concatenate 'string "data/cldr/collation/" lang ".rules"))))

(defun %tailoring-candidates (lang)
  "LANG, then its language subtag alone: `sv-SE' falls back to `sv'
   (BCP 47 truncation, the lookup UTS #35 describes)."
  (let* ((l (string-downcase (substitute #\- #\_ lang)))
         (dash (position #\- l)))
    (if dash (list l (subseq l 0 dash)) (list l))))

(defun tailoring-for-lang (lang)
  "The TAILORING for LANG, or NIL when no rules are shipped for it."
  (when (and lang (plusp (length lang)))
    (dolist (l (%tailoring-candidates lang) nil)
      (let ((cached (gethash l *tailorings*)))
        (cond ((tailoring-p cached) (return cached))
              ((eq cached :none) nil)
              (t (let ((path (%tailoring-rules-pathname l)))
                   (if (and path (probe-file path))
                       (return (setf (gethash l *tailorings*) (%load-tailoring l path)))
                       (setf (gethash l *tailorings*) :none)))))))))

(defun %load-tailoring (lang path)
  (let* ((lines (with-open-file (in path :external-format :utf-8)
                  (loop for line = (read-line in nil) while line collect line)))
         (provenance (string-left-trim "# " (or (find-if (lambda (l) (and (plusp (length l)) (char= (char l 0) #\#))) lines) "")))
         (rules (apply #'concatenate 'string
                       (remove-if (lambda (l) (or (zerop (length l)) (char= (char l 0) #\#))) lines))))
    (make-tailoring :lang lang
                    :table (build-tailoring-table (parse-tailoring-rules rules))
                    :provenance provenance)))

;;; ------------------------------------------------------------------
;;; Parsing — UTS #35 Part 5's rule syntax, the subset above
;;; ------------------------------------------------------------------

(defun %refuse-tailoring (fmt &rest args)
  (error "collation tailoring: ~?" fmt args))

(defun %tailoring-skip-ws (rules i)
  (or (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) rules :start i)
      (length rules)))

(defun %tailoring-text (rules i)
  "(values TEXT NEXT): the characters from I (after whitespace) up to the
   next operator, NFC-normalized — ICU writes some tailored characters
   DECOMPOSED (sv's ü arrives as u + U+0308); the lookup side normalizes
   to NFC too (STRING-ELEMENTS). Syntax this interpreter does not
   implement — quoting, escapes, prefixes, [options] — is refused."
  (let* ((start (%tailoring-skip-ws rules i))
         (end (or (position-if (lambda (c) (member c '(#\& #\< #\= #\/ #\Space #\Tab #\Newline)))
                               rules :start start)
                  (length rules)))
         (bad (position-if (lambda (c) (member c '(#\| #\' #\\ #\[ #\]))) rules :start start :end end)))
    (when bad
      (%refuse-tailoring "unsupported syntax ~s at ~d" (char rules bad) bad))
    (when (= start end) (%refuse-tailoring "empty text at ~d" start))
    (values (cl-xml-vocabularies/text:owned-normalize (subseq rules start end) :nfc) end)))

(defun %tailoring-operator (rules i)
  "(values LEVEL NEXT) for the relation operator at I: < << <<< or =."
  (flet ((at (s) (and (<= (+ i (length s)) (length rules))
                      (string= s rules :start2 i :end2 (+ i (length s))))))
    (cond ((at "<<<") (values 3 (+ i 3)))
          ((at "<<") (values 2 (+ i 2)))
          ((at "<") (values 1 (+ i 1)))
          ((at "=") (values :identical (+ i 1)))
          (t (%refuse-tailoring "unexpected ~s at ~d" (char rules i) i)))))

(defun %tailoring-before (rules i)
  "(values BEFORE-LEVEL NEXT) after a reset's `&': 1 and the index past
   `[before 1]' when one is written, else NIL and I. Only [before 1] is
   supported."
  (if (and (<= (+ i 8) (length rules)) (string= "[before " rules :start2 i :end2 (+ i 8)))
      (let ((level (and (< (+ i 8) (length rules)) (digit-char-p (char rules (+ i 8))))))
        (unless (and (eql level 1) (< (+ i 9) (length rules)) (char= (char rules (+ i 9)) #\]))
          (%refuse-tailoring "only [before 1] is supported, at ~d" i))
        (values 1 (+ i 10)))
      (values nil i)))

(defun %tailoring-extension (rules i)
  "(values EXTENSION NEXT): the `/TEXT' after a relation's text, or NIL."
  (let ((j (%tailoring-skip-ws rules i)))
    (if (and (< j (length rules)) (char= (char rules j) #\/))
        (%tailoring-text rules (1+ j))
        (values nil i))))

(defun parse-tailoring-rules (rules)
  "RULES, an LDML rule string, as a list of
     (:reset TEXT BEFORE-LEVEL)            BEFORE-LEVEL NIL or 1
     (:relation LEVEL TEXT EXTENSION)      LEVEL 1, 2, 3 or :identical
   in order. The scanning is %TAILORING-TEXT's and %TAILORING-OPERATOR's."
  (let ((i 0) (n (length rules)) (out '()))
    (loop
      (setf i (%tailoring-skip-ws rules i))
      (when (>= i n) (return (nreverse out)))
      (if (char= (char rules i) #\&)
          (multiple-value-bind (before j) (%tailoring-before rules (%tailoring-skip-ws rules (1+ i)))
            (multiple-value-bind (text k) (%tailoring-text rules j)
              (push (list :reset text before) out)
              (setf i k)))
          (multiple-value-bind (level j) (%tailoring-operator rules i)
            (multiple-value-bind (y k) (%tailoring-text rules j)
              (multiple-value-bind (ext m) (%tailoring-extension rules k)
                (when (/= (length y) 1)
                  (%refuse-tailoring "contraction ~s is not supported" y))
                (push (list :relation level y ext) out)
                (setf i m))))))))

;;; ------------------------------------------------------------------
;;; Building — the override table
;;; ------------------------------------------------------------------

(defun %tailored-string-elements (s table)
  "S's collation elements, TABLE's for a character it tailors."
  (loop for ch across s
        append (multiple-value-bind (e found) (gethash (char-code ch) table)
                 (if found e (char-elements ch)))))

(defun %upper-char-p (ch)
  (string= (cl-xml-vocabularies/text:general-category
            (char-code ch) (cl-xml-vocabularies/text:owned-unicode-database))
           "Lu"))

(defun build-tailoring-table (rules)
  "The codepoint → elements table RULES (PARSE-TAILORING-RULES) make."
  (ensure-collation-loaded)
  (let ((table (make-hash-table :test 'eql))
        (current nil)            ; the element the next relation is placed after
        (steps 0))               ; steps taken from the reset at the current level
    (dolist (rule rules table)
      (ecase (first rule)
        (:reset
         (destructuring-bind (text before) (rest rule)
           (let ((elements (remove-if (lambda (e) (zerop (first e)))
                                      (%tailored-string-elements text table))))
             (unless elements (%refuse-tailoring "reset ~s has no primary element" text))
             (setf steps 0
                   current (if before
                               ;; just before X at the primary level: the
                               ;; next primary step lands below X's primary
                               (let ((p (first (first elements))))
                                 (list (- p 1) #x20 #x02 0))
                               (copy-list (car (last elements))))))))
        (:relation
         (destructuring-bind (level y ext) (rest rule)
           (let* ((ch (char y 0))
                  (lower-tert (if (%upper-char-p ch) #x08 #x02))
                  (p (first current)) (s (second current)) (tt (third current))
                  (new (ecase level
                         (1 (list (+ p +tailoring-step+) #x20 lower-tert 0))
                         (2 (list p (+ s +tailoring-step+) lower-tert 0))
                         (3 (list p s (if (and (%upper-char-p ch) (< tt #x08))
                                          #x08
                                          (+ tt +tailoring-step+))
                                  0))
                         (:identical (copy-list current)))))
             (when (and (eql level 1) (>= (incf steps) (/ 1 +tailoring-step+)))
               (%refuse-tailoring "more than ~d primary steps after one reset"
                                  (1- (/ 1 +tailoring-step+))))
             (setf (gethash (char-code ch) table)
                   (cons new (and ext (%tailored-string-elements ext table)))
                   current new))))))))
