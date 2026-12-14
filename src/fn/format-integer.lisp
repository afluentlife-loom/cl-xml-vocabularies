;;;; format-integer.lisp — fn:format-integer per F&O §4.7.1 / XSLT §17.2
;;;;
;;;; fn:format-integer($value as xs:integer?, $picture as xs:string) => xs:string
;;;;
;;;; Picture handling implemented:
;;;;   - "1", "01", "001", …    decimal with zero-padding
;;;;   - "a", "A"                alphabetic (1→a, 26→z, 27→aa, …)
;;;;   - "i", "I"                roman numerals
;;;;   - "w", "W", "Ww"          words (deferred — error if used)
;;;;
;;;; Format-modifier (the `;…` tail) is parsed but ignored — the
;;;; `o` (ordinal) and `c` (cardinal) variants need locale data we
;;;; don't carry. Callers needing those forms will get the cardinal
;;;; rendering, which is fine for the current production workload.

(in-package #:cl-xml-vocabularies/fn)

(defun %fmt-int-alpha (n upper-p)
  "Render N (1-based) as a bijective base-26 alphabetic string.
   1 → a, 26 → z, 27 → aa, 52 → az, 53 → ba …"
  (when (zerop n) (return-from %fmt-int-alpha "0"))
  (let ((negative-p (minusp n))
        (n (abs n))
        (chars nil))
    (loop while (plusp n) do
      (multiple-value-bind (q r) (floor (1- n) 26)
        (push (code-char
                (+ (if upper-p (char-code #\A) (char-code #\a)) r))
              chars)
        (setf n q)))
    (let ((s (coerce chars 'string)))
      (if negative-p (concatenate 'string "-" s) s))))

(defun %fmt-int-roman (n upper-p)
  "N in roman numerals when 1 <= N <= 3999, else NIL: the caller then formats
   N as the token 1 would. F&O 3.1 §4.6.1 (and XSLT 3.0 §12.4, in the same
   words): a sequence may have `implementation-defined lower and upper
   bounds', the upper `not less than 1000', and `Numbers that fall outside
   this range must be formatted using the format token 1'; its roman
   expansion is `indicative but not prescriptive'. 3999 (MMMCMXCIX) is the
   largest number standard roman numerals write — there is no symbol above
   M — and is xsl:number's bound (ROMAN-NUMERAL), so the engine gives one
   answer at both doors. Until internal record of 2026-12-12 this wrote any N, 4000 as MMMM."
  (when (<= 1 n 3999)
    (let ((out (make-string-output-stream)))
      (loop for (value . numeral) in '((1000 . "M") (900 . "CM") (500 . "D") (400 . "CD")
                                       (100 . "C") (90 . "XC") (50 . "L") (40 . "XL")
                                       (10 . "X") (9 . "IX") (5 . "V") (4 . "IV") (1 . "I"))
            do (loop while (>= n value)
                     do (write-string numeral out)
                        (decf n value)))
      (let ((s (get-output-stream-string out)))
        (if upper-p s (string-downcase s))))))

(defun %fmt-int-decimal (n min-width)
  "Render N in base-10 zero-padded to MIN-WIDTH. Negative numbers get
   a leading `-` outside the padding."
  (let* ((negative-p (minusp n))
         (digits (princ-to-string (abs n)))
         (pad (max 0 (- min-width (length digits))))
         (padded (concatenate 'string
                              (make-string pad :initial-element #\0)
                              digits)))
    (if negative-p (concatenate 'string "-" padded) padded)))

(defun %fmt-int-radix (n radix min-width upper-p)
  "N (non-negative) in RADIX, zero-padded to MIN-WIDTH: spec:fn-40#func-format-integer “fn:format-integer”'s
`The digit family used in the output comprises the first R characters of
the alphabet 0123456789abcdefghijklmnopqrstuvwxyz, but using upper-case
letters in place of lower-case if an upper-case \"X\" is used as the
mandatory-digit-sign' (afl-q4 Q4C, 2026-10-18)."
  (let* ((digits (write-to-string n :base radix :radix nil))
         (digits (if upper-p (string-upcase digits) (string-downcase digits))))
    (concatenate 'string
                 (make-string (max 0 (- min-width (length digits))) :initial-element #\0)
                 digits)))

(defparameter +number-words-units+
  #("zero" "one" "two" "three" "four" "five" "six" "seven" "eight" "nine"
    "ten" "eleven" "twelve" "thirteen" "fourteen" "fifteen" "sixteen"
    "seventeen" "eighteen" "nineteen"))
(defparameter +number-words-tens+
  #("" "" "twenty" "thirty" "forty" "fifty" "sixty" "seventy" "eighty"
    "ninety"))
(defparameter +number-words-ordinal-units+
  #("zeroth" "first" "second" "third" "fourth" "fifth" "sixth" "seventh"
    "eighth" "ninth" "tenth" "eleventh" "twelfth" "thirteenth"
    "fourteenth" "fifteenth" "sixteenth" "seventeenth" "eighteenth"
    "nineteenth"))

(defun %int-words (n &key ordinal)
  "English number words for N (F&O word picture, en; xsl:number's w / W
   / Ww, XSLT 3.0 §12.4). ORDINAL for the `;o` format modifier and
   xsl:number's ordinal= — first / twenty-first / hundredth.

   The shape is SaxonJ-HE 13.0's English numberer, measured 2026-09-18:
   a scale (hundred / thousand / million / billion) is followed by
   \" and \" when what remains is under a hundred and by a space
   otherwise — 1001 \"one thousand and one\", 1100 \"one thousand one
   hundred\", 101 \"one hundred and first\", 1002 \"one thousand and
   second\" — and an ordinal ending falls on the last word (\"one
   millionth\"). Until then the \"and\" came only inside a hundred,
   so 1001 read \"one thousand one\"."
  (labels ((tens-ord (tens-word)
             ;; twenty -> twentieth
             (concatenate 'string
                          (subseq tens-word 0 (1- (length tens-word)))
                          "ieth"))
           (scale (n unit name ord)
             (multiple-value-bind (q r) (floor n unit)
               (let ((head (concatenate 'string (words q nil) " " name)))
                 (cond ((zerop r) (if ord (concatenate 'string head "th") head))
                       (t (concatenate 'string head (if (< r 100) " and " " ")
                                       (words r ord)))))))
           (words (n ord)
             (cond
               ((< n 20) (aref (if ord +number-words-ordinal-units+ +number-words-units+) n))
               ((< n 100)
                (let ((tw (aref +number-words-tens+ (floor n 10))))
                  (if (zerop (mod n 10))
                      (if ord (tens-ord tw) tw)
                      (concatenate 'string tw "-" (words (mod n 10) ord)))))
               ((< n 1000) (scale n 100 "hundred" ord))
               ((< n 1000000) (scale n 1000 "thousand" ord))
               ((< n 1000000000) (scale n 1000000 "million" ord))
               (t (scale n 1000000000 "billion" ord)))))
    (if (minusp n)
        (concatenate 'string "minus " (words (- n) ordinal))
        (words n ordinal))))

(defun int-words-cased (n token &key ordinal)
  "N in English words cased by the word TOKEN: \"w\" lower, \"W\" upper,
   \"Ww\" title case — every word and hyphenated part capitalised except
   the joining \"and\" (SaxonJ-HE 13.0: \"One Hundred and One\"). Shared
   by fn:format-integer and xsl:number."
  (let ((words (%int-words n :ordinal ordinal)))
    (cond
      ((string= token "w") words)
      ((string= token "W") (string-upcase words))
      (t (with-output-to-string (out)
           (loop for start = 0 then (1+ end)
                 for end = (position-if (lambda (c) (member c '(#\Space #\-))) words :start start)
                 for word = (subseq words start end)
                 do (write-string (if (or (string= word "and") (zerop (length word)))
                                      word
                                      (concatenate 'string (string (char-upcase (char word 0)))
                                                   (subseq word 1)))
                                  out)
                    (when end (write-char (char words end) out))
                 while end))))))

;;; ------------------------------------------------------------------
;;; Casing the words of any language

(defun %upcase-words (s)
  "S upper-cased by Unicode's full case mapping, where ß has no single
   upper-case letter and becomes SS (German DREISSIG, XSLT30TS
   number-0812) — in any language, as SpecialCasing.txt has it."
  (string-upcase (cl-ppcre:regex-replace-all "ß" s "SS")))

(defun %title-case-words (s)
  "S with the first letter of each space-separated word upper-cased."
  (with-output-to-string (out)
    (loop for c across s
          for prev = #\Space then last
          for last = c
          do (write-char (if (char= prev #\Space) (char-upcase c) c) out))))

(defun int-words-in-language (n token lang ordinal &key detail)
  "N in words in LANG, cased by TOKEN — xsl:number's lang= (XSLT 3.0
   §12.4) and fn:format-integer's $language (F&O 3.1 §4.6.1) alike.

   Any language CLDR has rule-based number format data for (91 locales,
   data/cldr/rbnf) is spelled by those rules (RBNF-FORMAT), the rule
   set chosen by RBNF-RULE-SET-FOR from ORDINAL — NIL for a cardinal,
   else xsl:number's ordinal= value or the format modifier's o(…)
   string, T when it has none — from DETAIL, a c(…) string, and from a
   Saxon private-use code in LANG (`ru-x-som', RBNF-CODE-SET). CLDR's
   spellings are the ones spoken where they differ from the hand tables
   that preceded them (test/number-words-hand-tables.lisp records
   where): French `vingt-et-un', Swedish `ettusen ett'. CLDR's soft
   hyphens (U+00AD, German `ein­und­zwanzig') stay; XSLT30TS number-0812
   admits them.

   English WITHOUT a code, and any language without CLDR data, is
   INT-WORDS-CASED: the spec's fallback for an unsupported language, and
   for English the spelling the catalogues expect (\"one hundred and
   one\"), which is not CLDR's. `en-x-sov' asks for CLDR's by name."
  (multiple-value-bind (locale code) (and lang (plusp (length lang)) (rbnf-locale lang))
    (let* ((english (string-equal (subseq lang 0 (min 2 (length lang))) "en"))
           (rule-set (and locale (or code (not english))
                          (rbnf-rule-set-for locale (and ordinal t)
                                             (if (stringp ordinal) ordinal detail)
                                             code)))
           (words (and rule-set (rbnf-format n locale rule-set))))
      (cond ((null words) (int-words-cased n token :ordinal (and ordinal t)))
            ((string= token "w") words)
            ((string= token "W") (%upcase-words words))
            (t (%title-case-words words))))))

(defun %ordinal-suffix (n)
  (let ((n (abs n)))
    (cond ((member (mod n 100) '(11 12 13)) "th")
          ((= 1 (mod n 10)) "st")
          ((= 2 (mod n 10)) "nd")
          ((= 3 (mod n 10)) "rd")
          (t "th"))))

;;; ── the picture (F&O 3.1 §4.6.1) ───────────────────────────────────
;;;
;;; `The value of $picture consists of a primary format token, optionally
;;; followed by a format modifier.' Everything below is that sentence's
;;; grammar: the split, the modifier's regular expression, the
;;; decimal-digit-pattern's must-rules, the grouping template, and the
;;; fallback for a token no sequence answers. Rebuilt 2026-10-03 from the
;;; section's own rules (narrative engine-gaps-2026-10): the picture was
;;; split at the FIRST semicolon, a malformed digit pattern was formatted
;;; anyway, and an unknown token was an error where the section says
;;; `it must use a format token of 1'.

(defun %fodf1310 (picture why)
  (error "err:FODF1310 — fn:format-integer: invalid picture ~S: ~A" picture why))

(defun %split-picture (picture)
  "(values TOKEN MODIFIER): `everything that precedes the last semicolon is
taken as the primary format token and everything that follows is taken as
the format modifier' — the LAST, so `#;##1;' has the grouping separator `;'."
  (let ((p (position #\; picture :from-end t)))
    (if p
        (values (subseq picture 0 p) (subseq picture (1+ p)))
        (values picture ""))))

(defun %split-radix (token)
  "(values RADIX DIGIT-TOKEN) for the primary format TOKEN under
spec:fn-40#func-format-integer “fn:format-integer”, or (values NIL TOKEN). `An optional radix, which is an integer in
the range 2 to 36, written using ASCII digits (0-9) without any leading
zero; A circumflex (^), which is present if the radix is present … A
circumflex is recognized as marking the presence of a radix only if (a) it
is immediately preceded by an integer in the range 2 to 36, and (b) it is
followed (somewhere within the primary format token) by an \"X\" or \"x\".
In other cases, the circumflex is treated as a grouping separator. For
example, the picture 9^000 outputs the number 2345 as \"2^345\"' — so a
token that is not a radix stays the 3.1 token, its circumflex a separator.
Asked under a 4.0 host only: F&O 3.1 §4.6.1 has no radix, and there
`16^xx' is a digit pattern that does not match, err:FODF1310 (afl-q4 Q4C,
2026-10-18)."
  (let* ((caret (position #\^ token))
         (prefix (and caret (subseq token 0 caret)))
         (radix (and prefix (<= 1 (length prefix) 2)
                     (every (lambda (c) (char<= #\0 c #\9)) prefix)
                     (char/= (char prefix 0) #\0)
                     (parse-integer prefix))))
    (if (and radix (<= 2 radix 36)
             (find-if (lambda (c) (or (char= c #\x) (char= c #\X))) token :start (1+ caret)))
        (values radix (subseq token (1+ caret)))
        (values nil token))))

(defun %parse-modifier (picture modifier)
  "(values VARIANT DETAIL) for MODIFIER, which `must be a string that matches
the regular expression ^([co](\\(.+\\))?)?[at]?$' — else err:FODF1310.
VARIANT is :ordinal, :cardinal or NIL; DETAIL the parenthesised string."
  (let* ((n (length modifier))
         (variant (and (plusp n) (case (char modifier 0) (#\o :ordinal) (#\c :cardinal))))
         (i (if variant 1 0))
         (detail nil))
    (when (and variant (< i n) (char= (char modifier i) #\())
      (let ((close (position #\) modifier :from-end t)))
        (unless (and close (> close (1+ i)))
          (%fodf1310 picture "the format modifier's parentheses must enclose at least one character"))
        (setf detail (subseq modifier (1+ i) close) i (1+ close))))
    (when (and (< i n) (member (char modifier i) '(#\a #\t)))
      (incf i))
    (unless (= i n)
      (%fodf1310 picture "the format modifier must match ^([co](\\(.+\\))?)?[at]?$"))
    (values variant detail)))

(defun %nd-p (c) (string= (text:general-category (char-code c)) "Nd"))

(defun %grouping-sign-p (c)
  "`a ·character· whose Unicode category is other than Nd, Nl, No, Lu, Ll,
Lt, Lm or Lo'."
  (not (member (text:general-category (char-code c)) '("Nd" "Nl" "No" "Lu" "Ll" "Lt" "Lm" "Lo")
               :test #'string=)))

(defun %mandatory-digit-sign-p (c radix)
  "Is C a mandatory-digit-sign? With no RADIX, `a character in Unicode
category Nd' (F&O 3.1 §4.6.1); with one, spec:fn-40#func-format-integer “fn:format-integer”: `If the radix
(call it R) is present (including the case where an explicit radix of 10 is
used), then the character used as the mandatory-digit-sign is either \"x\"
or \"X\"' (afl-q4 Q4C, 2026-10-18)."
  (if radix (or (char= c #\x) (char= c #\X)) (%nd-p c)))

(defun %check-digit-pattern (picture token &optional radix)
  "The digit-pattern's MUST rules, each err:FODF1310: the regular
expression ^((\\p{Nd}|#|[^\\p{N}\\p{L}])+?)$; `All mandatory-digit-signs
within the format token must be from the same digit family'; optional
signs `must precede all mandatory-digit-signs'; a grouping-separator-sign
`must not appear at the start or end … nor adjacent to another'.
Returns the family's zero.

With a RADIX (spec:fn-40#func-format-integer “fn:format-integer”) the mandatory-digit-signs are x or X
(%MANDATORY-DIGIT-SIGN-P), the expression is ^(([Xx#]|[^\\p{N}\\p{L}])+?)$,
and `If any mandatory-digit-sign is upper-case \"X\", then all
mandatory-digit-signs must be upper-case \"X\"' — the family is the sign
itself, x or X, which is returned. The other rules are the same rules."
  (let ((zero nil) (seen-mandatory nil) (previous-sign nil))
    (loop for c across token
          for i from 0
          do (cond ((%mandatory-digit-sign-p c radix)
                    ;; format-datetime.lisp's %DIGIT-FAMILY-ZERO, per digit
                    (let ((z (if radix c (%digit-family-zero (string c)))))
                      (when (and zero (char/= z zero))
                        (%fodf1310 picture (if radix
                                               "its mandatory-digit-signs mix x and X"
                                               "its digits are from more than one digit family")))
                      (setf zero z seen-mandatory t previous-sign nil)))
                   ((char= c #\#)
                    (when seen-mandatory
                      (%fodf1310 picture "an optional-digit-sign follows a mandatory-digit-sign"))
                    (setf previous-sign nil))
                   ((%grouping-sign-p c)
                    (when (or (zerop i) (= i (1- (length token))) previous-sign)
                      (%fodf1310 picture "a grouping separator is at an end, or next to another"))
                    (setf previous-sign t))
                   (radix (%fodf1310 picture "its radix digit pattern does not match ^(([Xx#]|[^\\p{N}\\p{L}])+?)$"))
                   (t (%fodf1310 picture "it contains a digit but does not match ^((\\p{Nd}|#|[^\\p{N}\\p{L}])+?)$"))))
    zero))

(defun %grouping-template (token &optional radix)
  "(values PAIRS REGULAR-P): each separator as (position . char), position =
`the number of optional-digit-signs and mandatory-digit-signs appearing
between the grouping separator and the right-hand end'. Regular when one
character C and a size G make every position a multiple of G and `Every
positive integer multiple of G that is less than the number of
optional-digit-signs and mandatory-digit-signs … is the position of a
grouping separator'. RADIX says which signs are mandatory
(%MANDATORY-DIGIT-SIGN-P)."
  (let ((pairs '()) (slots 0))
    (loop for i from (1- (length token)) downto 0
          for c = (char token i)
          do (if (or (%mandatory-digit-sign-p c radix) (char= c #\#)) (incf slots) (push (cons slots c) pairs)))
    (let* ((g (and pairs (reduce #'min pairs :key #'car)))
           (regular (and g (plusp g)
                         (every (lambda (p) (and (char= (cdr p) (cdar pairs)) (zerop (mod (car p) g)))) pairs)
                         (loop for m from g below slots by g always (assoc m pairs)))))
      (values (if regular (list (cons g (cdar pairs))) pairs) regular))))

(defun %fmt-digit-pattern (n picture token &optional radix)
  "S1..S4 of the section: N in decimal, padded to the mandatory-digit count,
in the pattern's digit family, with the grouping template applied at every
position less than the number of digits. With a RADIX, S1 is N in that
radix (%FMT-INT-RADIX) and S3 changes nothing: `This has no effect when the
selected digit family uses ASCII digits (0-9), which will always be the case
if a radix is specified' (spec:fn-40#func-format-integer “fn:format-integer”)."
  (let* ((zero (%check-digit-pattern picture token radix))
         (width (count-if (lambda (c) (%mandatory-digit-sign-p c radix)) token))
         (s (if radix
                (%fmt-int-radix n radix width (char= zero #\X))
                (map 'string (lambda (c) (code-char (+ (char-code zero) (digit-char-p c))))
                     (%fmt-int-decimal n width)))))
    (multiple-value-bind (pairs regular) (%grouping-template token radix)
      (with-output-to-string (out)
        (loop for i from 0 below (length s)
              for from-right = (- (length s) i)
              do (when (< i (length s))
                   (let ((sep (if regular
                                  (and (< from-right (length s)) (> i 0)
                                       (zerop (mod from-right (caar pairs))) (cdar pairs))
                                  (and (> i 0) (cdr (assoc from-right pairs))))))
                     (when sep (write-char sep out))))
                 (write-char (char s i) out))))))

;;; ── numbering sequences beyond the five the section lists ────────────
;;;
;;; `It is ·implementation-defined· which numbering sequences, additional to
;;; those listed above, are supported.' A declared table: each row a token,
;;; how its sequence counts, and the range it can express. A number outside
;;; the range is formatted with the token 1, as the section requires.

(defparameter +numbering-sequences+
  `((,(code-char #x2460) :ranges ((1 #x2460 20) (21 #x3251 15) (36 #x32B1 15)) :zero ,(code-char #x24EA))
    (,(code-char #x2474) :ranges ((1 #x2474 20)))
    (,(code-char #x2488) :ranges ((1 #x2488 20)))
    (,(code-char #x0391) :alphabet ,(coerce (loop for c from #x0391 to #x03A9 unless (= c #x03A2) collect (code-char c)) 'string))
    (,(code-char #x03B1) :alphabet ,(coerce (loop for c from #x03B1 to #x03C9 unless (= c #x03C2) collect (code-char c)) 'string))
    (,(code-char #x4E00) :kanji t))
  "Supported numbering sequences: circled digits (zero to 50, the range the
section names for ①), parenthesised and full-stop digits (1-20), the Greek
alphabets (no final sigma), and Japanese numerals (1-9999).")

(defun %alphabetic (n alphabet)
  "N in the bijective base of ALPHABET: a b … z aa ab …, as token a."
  (let ((k (length alphabet)) (out '()))
    (loop while (plusp n)
          do (multiple-value-bind (q r) (floor (1- n) k)
               (push (char alphabet r) out) (setf n q)))
    (coerce out 'string)))

(defun %kanji (n)
  "N (1-9999) in Japanese numerals: 二千二十五 for 2025; a one before 十,
百 and 千 is not written."
  (let ((digits "〇一二三四五六七八九") (out '()))
    (loop for (unit . mark) in '((1000 . #\千) (100 . #\百) (10 . #\十))
          do (multiple-value-bind (q r) (floor n unit)
               (when (plusp q)
                 (when (> q 1) (push (char digits q) out))
                 (push mark out))
               (setf n r)))
    (when (plusp n) (push (char digits n) out))
    (coerce (nreverse out) 'string)))

(defun %fmt-sequence (n token)
  "N in the numbering sequence TOKEN starts, or NIL when no row supports
TOKEN or N is outside the row's range."
  (let ((row (and (= (length token) 1) (cdr (assoc (char token 0) +numbering-sequences+)))))
    (when row
      (destructuring-bind (&key ranges zero alphabet kanji) row
        (cond ((and (zerop n) zero) (string zero))
              ((not (plusp n)) nil)
              (ranges (loop for (first start count) in ranges
                            when (< (1- first) n (+ first count))
                              return (string (code-char (+ start (- n first))))))
              (alphabet (%alphabetic n alphabet))
              (kanji (and (< n 10000) (%kanji n))))))))

(defun %fmt-token (n token picture variant detail language &optional radix)
  "N (non-negative) under the primary format TOKEN: a decimal-digit-pattern
when it holds any Unicode digit, one of the five listed tokens, a supported
numbering sequence — or, `If an implementation does not support a numbering
sequence represented by the given token, it must use a format token of 1'.
With a RADIX (%SPLIT-RADIX), TOKEN is the digit pattern after the
circumflex: `If a radix is present, then the primary format token must
follow the rules for a digit-pattern' (spec:fn-40#func-format-integer “fn:format-integer”); an ordinal
modifier still adds N's own suffix (QT4 format-integer-40-017: 21 with
`16^xx;o' is `15st')."
  (flet ((decimal (s) (if (eq variant :ordinal) (concatenate 'string s (%ordinal-suffix n)) s)))
    (cond
      (radix (decimal (%fmt-digit-pattern n picture token radix)))
      ((find-if #'%nd-p token) (decimal (%fmt-digit-pattern n picture token)))
      ((string= token "a") (%fmt-int-alpha n nil))
      ((string= token "A") (%fmt-int-alpha n t))
      ;; outside 1-3999 %FMT-INT-ROMAN is NIL, and N falls through to the token 1
      ((and (string= token "i") (%fmt-int-roman n nil)))
      ((and (string= token "I") (%fmt-int-roman n t)))
      ;; Word pictures: w lower, W upper, Ww title-case; `;o` for
      ;; ordinal words (first / Twenty-First / ...). $language selects the
      ;; words (INT-WORDS-IN-LANGUAGE); the detail string is the variant.
      ((member token '("w" "W" "Ww") :test #'string=)
       (int-words-in-language n token language
                              (and (eq variant :ordinal) (or detail t))
                              :detail (and (eq variant :cardinal) detail)))
      ((%fmt-sequence n token))
      (t (decimal (%fmt-int-decimal n 1))))))

(defun %format-integer-value (value)
  "$value as a Lisp integer, or NIL for the empty sequence."
  (let ((v (cond ((null value) nil)
                 ((listp value)
                  (if (null (cdr value)) (xt:unwrap (car value))
                      (error "fn:format-integer: $value must be a single integer or empty sequence")))
                 (t (xt:unwrap value)))))
    (cond ((null v) nil)
          ((integerp v) v)
          ((realp v) (round v))
          ((stringp v)
           (or (parse-integer v :junk-allowed t)
               (error "fn:format-integer: cannot convert ~S to integer" v)))
          (t (error "fn:format-integer: $value must be numeric (got ~S)" v)))))

(defun fn:|format-integer| (value picture &optional language)
  "fn:format-integer($value as xs:integer?, $picture as xs:string,
                     $language as xs:string?) => xs:string — F&O 3.1 §4.6.1.

   `If $value is an empty sequence, the function returns a zero-length
   string.' The picture is split at its last semicolon; the token `must not
   be zero-length' and the modifier must match its expression (each
   err:FODF1310). `If the value of $value is negative, the rules below are
   applied to the absolute value of $value, and a minus sign is prepended to
   the result' — so -5 with `Ww;o' is -Fifth, not Minus Fifth. Under a 4.0
   host the token may open with a radix, `16^xx' (spec:fn-40#func-format-integer “fn:format-integer”,
   %SPLIT-RADIX); a 3.1 host refuses that token, err:FODF1310."
  (let ((n (%format-integer-value value)))
    (if (null n)
        ""
        (multiple-value-bind (token modifier) (%split-picture picture)
          (when (zerop (length token))
            (%fodf1310 picture "the primary format token must not be zero-length"))
          (multiple-value-bind (variant detail) (%parse-modifier picture modifier)
            ;; spec:fn-40#func-format-integer “fn:format-integer”'s optional radix, under a 4.0 host only
            (multiple-value-bind (radix token)
                (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
                    (%split-radix token)
                    (values nil token))
              (let ((s (%fmt-token (abs n) token picture variant detail
                                   (and language (to-xpath-string (xt:unwrap language)))
                                   radix)))
                (if (minusp n) (concatenate 'string "-" s) s))))))))
