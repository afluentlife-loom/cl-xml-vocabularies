;;;; rbnf.lisp — CLDR rule-based number format, interpreted over CLDR data
;;;;
;;;; Number words for fn:format-integer's $language and xsl:number's lang=
;;;; come from CLDR's own rules (data/cldr/rbnf/*.xml, release 48), read
;;;; as data and interpreted, rather than written by hand per language.
;;;; The semantics are ICU's RuleBasedNumberFormat, which the LDML
;;;; specification defers to; where ICU's documentation is silent this
;;;; follows ICU 78's nfrule.cpp / nfsubs.cpp / nfrs.cpp, cited by name.
;;;;
;;;; Integers only: the consumers format integers. A rule set reached
;;;; only through a fraction rule is read and never run.

(in-package #:cl-xml-vocabularies/fn)

(defun %cldr-pathname (relative)
  "RELATIVE (a string) under the vendored CLDR data, data/cldr/."
  (asdf:system-relative-pathname :cl-xml-vocabularies
                                 (concatenate 'string "data/cldr/" relative)))

;;; ------------------------------------------------------------------
;;; Reading CLDR XML
;;; ------------------------------------------------------------------

(defun %cldr-children (node name)
  "NODE's element children whose local name is NAME."
  (remove-if-not (lambda (c)
                   (and (eq (cl-xml-vocabularies/dom:node-type c) :element)
                        (string= (cl-xml-vocabularies/dom:local-name c) name)))
                 (cl-xml-vocabularies/dom:child-nodes node)))

(defun %cldr-attribute (node name)
  "The value of NODE's attribute NAME, or NIL."
  (let ((a (find name (cl-xml-vocabularies/dom:attributes node)
                 :key #'cl-xml-vocabularies/dom:local-name :test #'string=)))
    (and a (cl-xml-vocabularies/dom:string-value a))))

(defun %cldr-document-element (pathname)
  "The document element of the CLDR file at PATHNAME, or NIL when there
   is no such file. The file is the ENGINE's own data (data/cldr/, named by
   %CLDR-PATHNAME; a lang cannot lead out of it, RBNF-LOCALE), so it is
   parsed at the engine's trust: DOM:*TRUST-EXTERNAL* T for its DOCTYPE's
   ldml.dtd, whatever trust the code that asked for a number runs at.
   Untrusted nested code (CALL-WITH-NESTED-CODE-TRUST) binds it NIL, and the
   parse then raised EXTERNAL-RESOURCE-UNTRUSTED — a SERIOUS-CONDITION no
   door or xsl:try catches — for format-integer(1, 'w', 'de') (measured,
   internal record of 2026-11-09 S1)."
  (and (probe-file pathname)
       (let ((cl-xml-vocabularies/dom:*trust-external* t))
         (cl-xml-vocabularies/dom:document-element
          (cl-xml-vocabularies/dom:parse-file-with-base-uri pathname)))))

;;; ------------------------------------------------------------------
;;; Plural rules (CLDR supplemental plurals.xml / ordinals.xml)
;;; ------------------------------------------------------------------
;;;
;;; The operand language CLDR 48 uses: relations `EXPR = LIST' and
;;; `EXPR != LIST' joined by `and' / `or', EXPR an operand with an
;;; optional `% N', LIST values and `A..B' ranges joined by commas.
;;; Integers only, so of the operands n and i are the number and v, w,
;;; f, t, c and e are 0 (LDML Part 3, "Plural Operand Meanings").

(defun %plural-tokens (text)
  "TEXT, a plural condition up to its first `@' sample, as tokens."
  (let ((at (position #\@ text)))
    (remove "" (uiop:split-string (subseq text 0 at) :separator '(#\Space))
            :test #'string=)))

(defun %plural-range-list-p (value list)
  "Is VALUE in LIST, a comma-separated list of integers and A..B ranges?"
  (some (lambda (item)
          (let ((dots (search ".." item)))
            (if dots
                (<= (parse-integer item :end dots)
                    value
                    (parse-integer item :start (+ dots 2)))
                (= value (parse-integer item)))))
        (uiop:split-string list :separator '(#\,))))

(defun %plural-operand (name n)
  "Operand NAME of the integer N."
  (cond ((member name '("n" "i") :test #'string=) (abs n))
        ((member name '("v" "w" "f" "t" "c" "e") :test #'string=) 0)
        (t (error "CLDR plural operand ~s is not one this reader knows" name))))

(defun %plural-relation-p (tokens n)
  "Does the relation TOKENS (OPERAND [% M] (= | !=) LIST) hold for N?"
  (destructuring-bind (operand &rest rest) tokens
    (let ((value (%plural-operand operand n)))
      (when (string= (first rest) "%")
        (setf value (mod value (parse-integer (second rest)))
              rest (cddr rest)))
      (destructuring-bind (op list) rest
        (let ((in (%plural-range-list-p value list)))
          (if (string= op "=") in (not in)))))))

(defun %plural-condition-p (tokens n)
  "Does the condition TOKENS hold for N? `or' binds looser than `and';
   the empty condition (the `other' category's) always holds."
  (or (null tokens)
      (some (lambda (conjunction)
              (every (lambda (relation) (%plural-relation-p relation n))
                     (%split-tokens conjunction "and")))
            (%split-tokens tokens "or"))))

(defun %split-tokens (tokens word)
  "TOKENS split at each occurrence of WORD."
  (let ((groups '()) (current '()))
    (dolist (tok tokens (nreverse (cons (nreverse current) groups)))
      (if (string= tok word)
          (progn (push (nreverse current) groups) (setf current '()))
          (push tok current)))))

(defvar *plural-rules* (host:make-hash-table* :test 'equal :synchronized t)
  "(type . locale) → ((category . tokens) …), from CLDR's plural data,
   TYPE \"cardinal\" (plurals.xml) or \"ordinal\" (ordinals.xml).
   Synchronized because evaluations on several threads load it at once
   (internal record of 2026-11-24).")

(defun %load-plural-rules (type)
  "Read TYPE's plural rules into *PLURAL-RULES*, once."
  (unless (gethash (cons type :loaded) *plural-rules*)
    (let ((root (%cldr-document-element
                 (%cldr-pathname (if (string= type "ordinal")
                                     "supplemental/ordinals.xml"
                                     "supplemental/plurals.xml")))))
      (dolist (plurals (%cldr-children root "plurals"))
        (dolist (set (%cldr-children plurals "pluralRules"))
          (let ((rules (mapcar (lambda (r)
                                 (cons (%cldr-attribute r "count")
                                       (%plural-tokens
                                        (cl-xml-vocabularies/dom:string-value r))))
                               (%cldr-children set "pluralRule"))))
            (dolist (locale (uiop:split-string (%cldr-attribute set "locales")
                                               :separator '(#\Space)))
              (unless (string= locale "")
                (setf (gethash (cons type locale) *plural-rules*) rules)))))))
    (setf (gethash (cons type :loaded) *plural-rules*) t)))

(defun plural-category (n type locale)
  "The CLDR plural category (\"one\", \"few\", … \"other\") of the integer
   N for TYPE (\"cardinal\" or \"ordinal\") in LOCALE, falling back from
   LOCALE to its language, then to root."
  (%load-plural-rules type)
  (let ((rules (or (gethash (cons type locale) *plural-rules*)
                   (gethash (cons type (%locale-language locale)) *plural-rules*)
                   (gethash (cons type "root") *plural-rules*))))
    (or (car (find-if (lambda (rule) (%plural-condition-p (cdr rule) n)) rules))
        "other")))

(defun %locale-language (locale)
  "LOCALE's language subtag: \"de\" of \"de_CH\"."
  (subseq locale 0 (or (position #\_ locale) (length locale))))

;;; ------------------------------------------------------------------
;;; Rules
;;; ------------------------------------------------------------------

(defstruct (rbnf-rule (:constructor %make-rbnf-rule))
  "One rule of a rule set: BASE its base value (an integer, or :NEGATIVE
   for `-x'), DIVISOR RADIX^EXPONENT, BODY a list of segments —
   strings, (:MULTIPLIER target), (:MODULUS target), (:SAME target),
   (:PLURAL type ((category . text) …)) — and PREDECESSOR the rule
   before it in its set, which a `>>>' substitution formats with."
  base
  (divisor 1)
  body
  predecessor)

(defstruct (rbnf-rule-set (:constructor %make-rbnf-rule-set))
  "A named rule set: RULES the numeric rules in ascending base order,
   NEGATIVE the `-x' rule or NIL, PRIVATE-P for access=\"private\"."
  name
  (rules #() :type vector)
  negative
  private-p)

(defun %rbnf-exponent (base radix)
  "The highest power RADIX can be raised to and stay at or below BASE —
   ICU's NFRule::expectedExponent, exactly, in integers."
  (if (< base 1)
      0
      (loop for e from 0
            while (<= (expt radix (1+ e)) base)
            finally (return e))))

(defun %rbnf-substitution-target (descriptor)
  "What a substitution's DESCRIPTOR names: (:RULE-SET name) for
   `%name' / `%%name', (:PATTERN p) for a decimal pattern (starting 0 or
   #), :SELF for the empty descriptor (the owning rule set)."
  (cond ((string= descriptor "") :self)
        ((char= (char descriptor 0) #\%)
         (list :rule-set (string-left-trim "%" descriptor)))
        ((find (char descriptor 0) "0#") (list :pattern descriptor))
        (t (error "RBNF substitution descriptor ~s names nothing" descriptor))))

(defun %rbnf-parse-plural (text start)
  "The `$(type,cat{…}cat{…})$' at START of TEXT: (values segment end)."
  (let* ((comma (position #\, text :start start))
         (close (search ")$" text :start2 start))
         (type (subseq text (+ start 2) comma))
         (forms '())
         (i (1+ comma)))
    (loop while (< i close)
          do (let* ((open (position #\{ text :start i))
                    (end (position #\} text :start open)))
               (push (cons (string-trim " " (subseq text i open))
                           (subseq text (1+ open) end))
                     forms)
               (setf i (1+ end))))
    (values (list :plural type (nreverse forms)) (+ close 2))))

(defun %rbnf-parse-body (text)
  "TEXT, a rule body with its leading apostrophe and trailing `;' already
   gone, as segments. ← and → are CLDR's spelling of ICU's < and >: `←←'
   the quotient, `→→' the remainder, `→→→' the remainder through the
   preceding rule (ICU's >>>), `=…=' the number itself; the descriptor
   between the marks names a rule set or a decimal pattern, or is empty."
  (let ((segments '()) (literal (make-string-output-stream)) (i 0) (n (length text)))
    (flet ((flush ()
             (let ((s (get-output-stream-string literal)))
               (when (plusp (length s)) (push s segments)))))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond
                   ((and (char= c #\$) (< (1+ i) n) (char= (char text (1+ i)) #\())
                    (flush)
                    (multiple-value-bind (seg end) (%rbnf-parse-plural text i)
                      (push seg segments)
                      (setf i end)))
                   ((member c '(#\← #\→ #\=))
                    (flush)
                    (let* ((close (position c text :start (1+ i)))
                           (descriptor (subseq text (1+ i) close))
                           (triple (and (char= c #\→) (string= descriptor "")
                                        (< (1+ close) n) (char= (char text (1+ close)) #\→))))
                      (push (list (ecase c (#\← :multiplier) (#\→ (if triple :predecessor :modulus)) (#\= :same))
                                  (%rbnf-substitution-target descriptor))
                            segments)
                      ;; ICU reads a doubled closing mark as part of the token
                      ;; for `>>>' and a numerator's `<%name<<' only: `=a==b='
                      ;; is two substitutions side by side (it.xml).
                      (setf i (+ close (if (or triple
                                               (and (char= c #\←) (< (1+ close) n)
                                                    (char= (char text (1+ close)) #\←)))
                                           2 1)))))
                   (t (write-char c literal) (incf i)))))
      (flush))
    (nreverse segments)))

(defun %rbnf-strip-body (text)
  "The rule text of an <rbnfrule>: its trailing `;' dropped, then one
   leading apostrophe (ICU: text after it is significant, spaces too).
   The structured form spells that apostrophe ' in some files and ‘
   (U+2018) in others — de_CH's `‘ =%spellout-ordinal=' is the CDATA's
   `' =%spellout-ordinal='."
  (let* ((trimmed (string-right-trim '(#\Space #\Newline #\Tab) text))
         (body (if (and (plusp (length trimmed))
                        (char= (char trimmed (1- (length trimmed))) #\;))
                   (subseq trimmed 0 (1- (length trimmed)))
                   trimmed)))
    (if (and (plusp (length body)) (member (char body 0) (list #\' (code-char #x2018))))
        (subseq body 1)
        body)))

(defun %rbnf-split-brackets (body)
  "(values without with) for a BODY containing `[…]' — the text omitting
   the bracketed part (or using what follows `|' inside it) and the text
   including it — or NIL when BODY has no brackets. ICU's NFRule::makeRules."
  (let ((open (position #\[ body)) (close (position #\] body)))
    (when (and open close (< open close))
      (let* ((inside (subseq body (1+ open) close))
             (bar (position #\| inside))
             (before (subseq body 0 open))
             (after (subseq body (1+ close))))
        (values (concatenate 'string before (if bar (subseq inside (1+ bar)) "") after)
                (concatenate 'string before (if bar (subseq inside 0 bar) inside) after))))))

(defun %rbnf-read-rule-set (node)
  "The <ruleset> NODE as an RBNF-RULE-SET. Integer rules, and `-x';
   the fraction and special rules (x.x, 0.x, Inf, NaN …) are not read,
   since no integer reaches them."
  (let ((rules '()) (negative nil) (previous nil))
    (dolist (r (%cldr-children node "rbnfrule"))
      (let* ((value (%cldr-attribute r "value"))
             (radix (let ((x (%cldr-attribute r "radix")))
                      (if x (parse-integer (remove #\, x)) 10)))
             (body (%rbnf-strip-body (cl-xml-vocabularies/dom:string-value r))))
        (cond
          ((null value) nil)
          ((string= value "-x")
           ;; ICU: a negative rule's `>>' is an AbsoluteValueSubstitution —
           ;; the number's magnitude — so read it as the number itself,
           ;; which %RBNF-FORMAT hands the rule already negated.
           (setf negative
                 (%make-rbnf-rule
                  :base :negative
                  :body (mapcar (lambda (seg)
                                  (if (and (consp seg) (eq (first seg) :modulus))
                                      (cons :same (rest seg))
                                      seg))
                                (%rbnf-parse-body body)))))
          ((every #'digit-char-p (remove #\, value))
           (let* ((base (parse-integer (remove #\, value)))
                  (divisor (expt radix (%rbnf-exponent base radix))))
             (multiple-value-bind (without with) (%rbnf-split-brackets body)
               (flet ((add (base text)
                        (let ((rule (%make-rbnf-rule :base base :divisor divisor
                                                     :body (%rbnf-parse-body text)
                                                     :predecessor previous)))
                          (push rule rules))))
                 ;; ICU: split only when BASE is POSITIVE and a multiple of
                 ;; the divisor (`rule1->baseValue > 0 && … % mod == 0'); the
                 ;; rule WITHOUT the bracket text keeps BASE and the one WITH
                 ;; it takes BASE+1, both sharing the predecessor. At base 0
                 ;; the bracket text is always there: af's `0: honderd[ >>]'
                 ;; is "honderd nul" for 0.
                 (cond ((and without (plusp base) (zerop (mod base divisor)))
                        (add base without)
                        (add (1+ base) with))
                        (without (add base with))
                        (t (add base body)))
                 (setf previous (first rules))))))
          (t nil))))
    (%make-rbnf-rule-set :name (%cldr-attribute node "type")
                         :rules (coerce (nreverse rules) 'vector)
                         :negative negative
                         :private-p (equal (%cldr-attribute node "access") "private"))))

(defvar *rbnf-locales* (host:make-hash-table* :test 'equal :synchronized t)
  "Locale (\"de\", \"de_CH\") → its rule sets by name (an EQUAL hash
   table), or :NONE where CLDR has no rbnf file for it. The names in
   CLDR's document order are under the same locale in
   *RBNF-RULE-SET-ORDER*. Synchronized because evaluations on several
   threads fill it at once (internal record of 2026-11-24).")

(defvar *rbnf-rule-set-order* (host:make-hash-table* :test 'equal :synchronized t)
  "Locale → its rule-set names in CLDR's document order: what breaks a
   tie between two sets a Saxon `-x-' code names alike (RBNF-CODE-SET).
   Synchronized as *RBNF-LOCALES* is (internal record of 2026-11-24).")

(defun rbnf-rule-sets (locale)
  "LOCALE's rule sets by name (all groupings; private ones included), or
   NIL where CLDR has none for it."
  (let ((cached (gethash locale *rbnf-locales*)))
    (if cached
        (and (hash-table-p cached) cached)
        (let* ((root (%cldr-document-element
                      (%cldr-pathname (format nil "rbnf/~a.xml" locale))))
               (table (and root (make-hash-table :test 'equal))))
          (when root
            (dolist (rbnf (%cldr-children root "rbnf"))
              (dolist (grouping (%cldr-children rbnf "rulesetGrouping"))
                (dolist (node (%cldr-children grouping "ruleset"))
                  ;; lenient-parse holds collation rules for PARSING, not
                  ;; number rules (ICU sets it aside by name too).
                  (unless (equal (%cldr-attribute node "type") "lenient-parse")
                    (let ((set (%rbnf-read-rule-set node)))
                      (setf (gethash (rbnf-rule-set-name set) table) set)
                      (push (rbnf-rule-set-name set)
                            (gethash locale *rbnf-rule-set-order*))))))))
          (setf (gethash locale *rbnf-rule-set-order*)
                (nreverse (gethash locale *rbnf-rule-set-order*)))
          (setf (gethash locale *rbnf-locales*) (or table :none))
          table))))

;;; ------------------------------------------------------------------
;;; Formatting
;;; ------------------------------------------------------------------

(defparameter +rbnf-recursion-limit+ 64
  "ICU's RECURSION_LIMIT: a rule set that recurses deeper is in error.")

(defun %rbnf-find-rule (set n)
  "The rule of SET that formats the non-negative integer N — the one with
   the highest base value at or below N, or its predecessor where ICU's
   rollback applies (NFRule::shouldRollBack: the rule has a modulus
   substitution, N is a multiple of its divisor, its base is not)."
  (let* ((rules (rbnf-rule-set-rules set))
         (pos (position-if (lambda (r) (<= (rbnf-rule-base r) n)) rules :from-end t)))
    (unless pos
      (error "RBNF rule set ~a has no rule for ~d" (rbnf-rule-set-name set) n))
    (let ((rule (aref rules pos)))
      (if (and (plusp pos)
               (some (lambda (seg) (and (consp seg) (member (first seg) '(:modulus :predecessor))))
                     (rbnf-rule-body rule))
               (zerop (mod n (rbnf-rule-divisor rule)))
               (not (zerop (mod (rbnf-rule-base rule) (rbnf-rule-divisor rule)))))
          (aref rules (1- pos))
          rule))))

(defvar *number-symbols* nil
  "Locale → (grouping-separator . ten-digits), from
   data/cldr/number-symbols.xml (tools/cldr-number-symbols.sh: CLDR's
   values, inheritance resolved by ICU), read once.")

(defun %number-symbols (locale)
  "LOCALE's grouping separator and its ten digits, as two values —
   falling back to its language, then to root, then to `,' and ASCII."
  (unless *number-symbols*
    (let ((table (make-hash-table :test 'equal))
          (root (%cldr-document-element (%cldr-pathname "number-symbols.xml"))))
      (when root
        (dolist (l (%cldr-children root "locale"))
          (setf (gethash (%cldr-attribute l "type") table)
                (cons (%cldr-attribute l "group") (%cldr-attribute l "digits")))))
      (setf *number-symbols* table)))
  (let ((entry (or (gethash locale *number-symbols*)
                   (gethash (%locale-language locale) *number-symbols*)
                   (gethash "root" *number-symbols*))))
    (if entry
        (values (car entry) (cdr entry))
        (values "," "0123456789"))))

(defun %group-digits (digits primary secondary separator)
  "DIGITS (a string of ASCII digits) grouped from the right: PRIMARY
   digits, then groups of SECONDARY, joined by SEPARATOR."
  (let ((groups '()) (end (length digits)) (size primary))
    (loop while (> end size)
          do (push (subseq digits (- end size) end) groups)
             (decf end size)
             (setf size secondary))
    (push (subseq digits 0 end) groups)
    (format nil (concatenate 'string "~{~a~^" separator "~}") groups)))

(defun %rbnf-pattern (pattern n locale)
  "N by the decimal PATTERN a substitution names (`#,##0', Tamil's
   `#,##,##0', `0'), in LOCALE's symbols: at least as many digits as the
   pattern's integer part has zeros; grouped when it has a `,' — the
   PRIMARY group the digits after the last comma, the SECONDARY the
   digits between the last two (Indian 1,00,000), else the primary
   again; the separator and the digits the locale's own
   (%NUMBER-SYMBOLS: Hungarian groups with a no-break space, Nepali
   writes Devanagari digits). Reached past a rule set's word range.
   Until 2026-09-30 every locale grouped in threes with `,' and ASCII
   digits: 94,278 cases of the ICU differential."
  (multiple-value-bind (group digits) (%number-symbols locale)
    (let* ((int (subseq pattern 0 (or (position #\. pattern) (length pattern))))
           (commas (loop for i from 0 below (length int)
                         when (char= (char int i) #\,) collect i))
           (last-comma (car (last commas)))
           (primary (and last-comma (- (length int) 1 last-comma)))
           (secondary (if (cdr commas)
                          (- last-comma (car (last commas 2)) 1)
                          primary))
           (plain (format nil "~v,'0d" (max 1 (count #\0 int)) (abs n)))
           (grouped (if (and primary (plusp primary))
                        (%group-digits plain primary secondary group)
                        plain)))
      (concatenate 'string (if (minusp n) "-" "")
                   (map 'string (lambda (c)
                                  (let ((d (digit-char-p c)))
                                    (if d (char digits d) c)))
                        grouped)))))

(defun %rbnf-format-with (target n set locale depth)
  "N formatted by a substitution's TARGET, from within SET."
  (etypecase target
    ((eql :self) (%rbnf-format n set locale depth))
    (cons (ecase (first target)
            (:rule-set (%rbnf-format n (%rbnf-rule-set-named (second target) locale)
                                     locale depth))
            (:pattern (%rbnf-pattern (second target) n locale))))))

(defun %rbnf-rule-set-named (name locale)
  "LOCALE's rule set NAME, or an error."
  (or (let ((sets (rbnf-rule-sets locale))) (and sets (gethash name sets)))
      (error "RBNF: ~a has no rule set %~a" locale name)))

(defun %rbnf-apply-rule (rule n set locale depth)
  "The text RULE makes of N."
  (with-output-to-string (out)
    (dolist (seg (rbnf-rule-body rule))
      (if (stringp seg)
          (write-string seg out)
          (let ((divisor (rbnf-rule-divisor rule)))
            (write-string
             (ecase (first seg)
               (:multiplier (%rbnf-format-with (second seg) (floor n divisor) set locale depth))
               (:modulus (%rbnf-format-with (second seg) (mod n divisor) set locale depth))
               (:same (%rbnf-format-with (second seg) n set locale depth))
               (:predecessor
                (%rbnf-apply-rule (rbnf-rule-predecessor rule) (mod n divisor) set locale (1+ depth)))
               (:plural
                (destructuring-bind (type forms) (rest seg)
                  (let ((category (plural-category (floor n divisor) type locale)))
                    (or (cdr (assoc category forms :test #'string=))
                        (cdr (assoc "other" forms :test #'string=))
                        "")))))
             out))))))

(defun %rbnf-format (n set locale depth)
  "N, an integer, by the rule set SET of LOCALE."
  (when (> depth +rbnf-recursion-limit+)
    (error "RBNF: rule set ~a recursed past ~d levels"
           (rbnf-rule-set-name set) +rbnf-recursion-limit+))
  (let ((negative (and (minusp n) (rbnf-rule-set-negative set))))
    (if negative
        ;; A negative rule's `>>' is the absolute value (ICU's
        ;; AbsoluteValueSubstitution), so it formats as a SAME of -N.
        (%rbnf-apply-rule negative (- n) set locale (1+ depth))
        ;; With no `-x' rule ICU "pretend[s] the number is positive" to
        ;; CHOOSE the rule (NFRuleSet::findNormalRule) and applies it to N
        ;; itself: `0: =%spellout-cardinal=' hands a negative N on to a
        ;; set that has one.
        (%rbnf-apply-rule (%rbnf-find-rule set (abs n)) n set locale (1+ depth)))))

(defun rbnf-locale (lang)
  "The CLDR locale RBNF data exists for that LANG (an xs:language —
   `de-CH', `pt_PT', `DE') falls back to — the tag, then its language —
   or NIL; and, as the second value, the code of a Saxon-style private-use
   subtag, `ru-x-som' → \"som\" (RBNF-CODE-SET), or NIL. A LANG that is no
   language tag — any character but an ASCII letter or digit, `-' or `_' —
   is NIL at once, before it becomes a file name: the tag becomes a path
   under data/cldr/rbnf/, where a `/' or a `..' would lead out of it
   (decision of 2026-11-10, internal record of 2026-11-09) and a `*' or `?' is a wildcard some Lisps
   refuse to probe (CCL; internal record of 2026-12-12). F&O 3.1 §4.6.1: $lang `should be
   ... a value that would be valid for the xml:lang attribute', and one
   that `is invalid, or is not a language supported by the implementation'
   is formatted in the default language, which NIL gives the caller."
  (unless (every (lambda (c)
                   (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9)
                       (char= c #\-) (char= c #\_)))
                 lang)
    (return-from rbnf-locale (values nil nil)))
  (let* ((subtags (uiop:split-string (substitute #\_ #\- lang) :separator '(#\_)))
         (x (position "x" subtags :test #'string-equal))
         (code (and x (nth (1+ x) subtags) (string-downcase (nth (1+ x) subtags))))
         (subtags (if x (subseq subtags 0 x) subtags))
         (tag (format nil "~{~a~^_~}"
                      (cons (string-downcase (first subtags))
                            ;; BCP 47 casing: a script titlecased (Hant),
                            ;; a region upper-cased (IN), digits as they are.
                            (mapcar (lambda (s)
                                      (if (= (length s) 4)
                                          (string-capitalize s)
                                          (string-upcase s)))
                                    (rest subtags))))))
    (values (find-if #'rbnf-rule-sets
                     (remove-duplicates (list tag (%locale-language tag))
                                        :test #'string= :from-end t))
            code)))

(defun rbnf-named-set (has ordinal detail)
  "The rule set DETAIL names, through HAS (a name → name-or-NIL test of
   the locale's public sets), or NIL.
   - `%name' (F&O 3.1 §4.6.1: the parenthesised string \"is used to
     select between other possible variations\") when the locale has it:
     QT4 format-integer-076 asks German for `c(%spellout-cardinal)',
     which German does not have, and expects \"Zwanzig\" — the default.
   - An ending names an inflection: `-a' the feminine, `-o' the
     masculine, and German's `-er' `-es' `-en' `-em' its spellout-ordinal
     -r / -s / -n / -m (XSLT30TS number-0813); `-e', and any ending the
     locale has no set for, NIL."
  (cond ((or (not (stringp detail)) (zerop (length detail))) nil)
        ((char= (char detail 0) #\%) (funcall has (string-left-trim "%" detail)))
        ((and (> (length detail) 1) (char= (char detail 0) #\-))
         (let ((kind (if ordinal "spellout-ordinal" "spellout-cardinal")))
           (cond ((string= detail "-a") (funcall has (format nil "~a-feminine" kind)))
                 ((string= detail "-o") (funcall has (format nil "~a-masculine" kind)))
                 ((> (length detail) 2)
                  (funcall has (format nil "~a-~a" kind (char detail (1- (length detail)))))))))))

(defun rbnf-code-set (has locale code)
  "The public rule set of LOCALE that the Saxon private-use CODE names, or
   NIL. Saxon (PE/EE, over ICU): \"an IETF BCP47 standard private tag is
   appended to the language tag, with format -x-code\", the code \"the
   sequence of first letters of each word, the result being all lower
   case\" — `ru-x-som' is spellout-ordinal-masculine, `en-x-sc'
   spellout-cardinal.

   The scheme is not injective: 32 of CLDR 48's 760 public codes name two
   or three sets (German spellout-cardinal-masculine and -m are both
   `scm'; Finnish -essive and -elative both `sce'; Russian -accusative
   and -ablative), and Saxon's own table prints them alike. The first in
   CLDR's document order wins — for German `scm' that is -masculine."
  (when code
    (find-if (lambda (name)
               (and (funcall has name)
                    (string= code (map 'string (lambda (w) (char w 0))
                                       (uiop:split-string name :separator '(#\-))))))
             (gethash locale *rbnf-rule-set-order*))))

(defun rbnf-default-set (has ordinal)
  "The default public rule set for a cardinal or (ORDINAL true) an
   ordinal, through HAS.

   Saxon's order (PE/EE, over ICU), adopted on 2026-09-30 with its `-x-'
   codes when the user asked for Saxon's extension syntax in place of a
   common-gender-first order of our own: for ordinals \"spellout-ordinal-verbose,
   spellout-ordinal, spellout-ordinal-native, spellout-ordinal-neuter,
   spellout-ordinal-feminine, spellout-ordinal-masculine\", and failing
   those \"the default cardinal scheme\". So Russian and Ukrainian answer
   the neuter (первое), Swedish the neuter (första), and French, Spanish
   and Italian the FEMININE (première, primera, prima) — Saxon's output,
   kept exactly at the user's word (2026-09-30). A name in the picture
   (`o(%spellout-ordinal-masculine)', `o(-o)', xsl:number's ordinal=)
   or a code (`fr-x-som') chooses any other; this order is only for an
   ordinal that names none. For cardinals spellout-numbering comes FIRST —
   German 1 is \"eins\", not the attributive \"ein\" — and then Saxon's
   cardinal list, and then any spellout-cardinal set."
  (flet ((first-of (names) (some has names)))
    (or (and ordinal
             (first-of '("spellout-ordinal-verbose" "spellout-ordinal" "spellout-ordinal-native"
                         "spellout-ordinal-neuter" "spellout-ordinal-feminine"
                         "spellout-ordinal-masculine")))
        (first-of '("spellout-numbering" "spellout-cardinal-verbose" "spellout-cardinal"
                    "spellout-cardinal-native" "spellout-cardinal-neuter"
                    "spellout-cardinal-feminine" "spellout-cardinal-masculine")))))

(defun rbnf-rule-set-for (locale ordinal &optional detail code)
  "The name of LOCALE's PUBLIC rule set for a cardinal (ORDINAL NIL) or an
   ordinal (ORDINAL true), or NIL when LOCALE has no spellout rules. The
   first of:
   - DETAIL, fn:format-integer's `c(…)' / `o(…)' string or xsl:number's
     ordinal= value (RBNF-NAMED-SET);
   - CODE, a Saxon `-x-' private-use code from the language tag
     (RBNF-CODE-SET);
   - the default (RBNF-DEFAULT-SET).
   A `%%' set is a helper other rules call, never a spelling: French's
   %%spellout-ordinal starts at 1, and its public ordinals are -masculine
   and -feminine."
  (let ((sets (rbnf-rule-sets locale)))
    (when sets
      (flet ((has (name)
               (let ((set (gethash name sets)))
                 (and set (not (rbnf-rule-set-private-p set)) name))))
        (or (rbnf-named-set #'has ordinal detail)
            (rbnf-code-set #'has locale code)
            ;; a %name the locale lacks falls back by the KIND the name
            ;; says, not the modifier's: German c(%spellout-ordinal-feminine)
            ;; is its default ordinal, Erste (QT4 format-integer-077)
            (rbnf-default-set #'has (if (and (stringp detail) (plusp (length detail))
                                             (char= (char detail 0) #\%))
                                        (search "ordinal" detail)
                                        ordinal)))))))

(defun rbnf-format (n locale rule-set)
  "The integer N spelled by LOCALE's public or private RULE-SET (a name
   without `%'), or NIL when LOCALE has no such rule set."
  (let* ((sets (rbnf-rule-sets locale))
         (set (and sets (gethash rule-set sets))))
    (and set (%rbnf-format n set locale 0))))
