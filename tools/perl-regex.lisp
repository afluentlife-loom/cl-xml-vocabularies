;;;; tools/perl-regex.lisp — Perl's regular expressions on heddle, for the two
;;;; publication scanners that were Perl scripts until internal record of 2026-12-16
;;;; (tools/audience-lint-scan.lisp, tools/snapshot-hygiene.lisp): their
;;;; patterns, and the private pattern list's, mean here what they meant to
;;;; perl.
;;;;
;;;; THE SYNTAX is read by cl-ppcre's parser (CL-PPCRE:PARSE-STRING), whose
;;;; language is Perl's. THE MATCHING is heddle's: the parse tree is
;;;; converted here to heddle's AST and compiled by heddle — its :native
;;;; backtracker when the pattern has a look-around or a back-reference,
;;;; :thompson otherwise. heddle's own s-expression front end
;;;; (HEDDLE:COMPILE-SEXP-REGEX) is not used: it refuses look-around, which
;;;; both scanners' patterns have, and its classes are cl-ppcre's, which are
;;;; Perl's under neither rule below.
;;;;
;;;; TWO RULES, as perl applied them in the two scripts:
;;;;   :UNICODE — text decoded from UTF-8 (perl's :encoding(UTF-8) layer):
;;;;     \w is Perl's Unicode word character (Alphabetic, Nd, a mark, a
;;;;     connector punctuation, ZWNJ, ZWJ); \d is Nd; \s is White_Space; \b
;;;;     is by that \w; /i compares by Unicode case folding a character at a
;;;;     time (the Kelvin sign is k, the long s is s; a fold to two
;;;;     characters, sharp s to ss, is not matched across two).
;;;;   :BYTES — octets read raw (perl's :raw): every rule ASCII's. Octets
;;;;     128-255 are carried as the private-use characters U+F780-U+F7FF
;;;;     (OCTETS-STRING, STRING-OCTETS), which no class, boundary or case
;;;;     fold takes; a pattern's own characters 128-255 (an octet of its
;;;;     text, read the same way, or an \xNN escape) are carried the same
;;;;     way, so they match the same octets.
;;;; Under both, `.' is any character but #\Newline (any under /s); `^' and
;;;; `$' are Perl's, /m's too (`^' not after a newline that ends the input);
;;;; a back-reference to a group that captured nothing fails.
;;;;
;;;; REFUSED (PERL-REGEX-REFUSED, naming the form): what cl-ppcre cannot
;;;; parse, and what heddle cannot run — a look-behind that is not single
;;;; characters, an atomic group, a conditional, a named group, \p{...}. A
;;;; scanner treats a refused pattern as perl treated one that did not
;;;; compile. perl would have run the second kind, so a private pattern
;;;; using one is a usage refusal now (it fails closed), never a silent miss.
;;;;
;;;; TWO FORMS, ONE ANSWER. Perl's Unicode \b is made of look-arounds, which
;;;; only heddle's backtracker runs; over a whole tree that is some fourteen
;;;; times slower than heddle's anchor for \b (internal record of 2026-12-16's measure). So a
;;;; :UNICODE pattern with a \b is compiled twice, EXACT and FAST (the
;;;; anchor, whose word character is cl-ppcre's ALPHANUMERICP or _), and
;;;; MATCHES runs FAST over a text only when the two word tests agree on
;;;; every one of its characters (AGREEING-P; every ASCII character does),
;;;; where \b means the same by either. :BYTES needs no second form: there
;;;; the anchor is exact.
;;;;
;;;; ONE KNOWN DIFFERENCE: after a zero-length match the next search starts
;;;; one character on (heddle's rule), where perl first tries a longer match
;;;; at the same place. No pattern of either scanner matches the empty
;;;; string; a private pattern that can would be counted differently.
;;;;
;;;; Run as a library: (load "tools/perl-regex.lisp"), then
;;;;   (perl-regex:compile-perl "\\bplan-\\d{3,4}\\b" :rule :unicode)
;;;;   (perl-regex:matches REGEX STRING)       ; the matches, as perl's //g finds them

(require :asdf)

;; LOAD-WITHOUT-RELOAD, the harness's helper: heddle and cl-ppcre loaded, no
;; loaded system reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(load-without-reload:load-without-reload "heddle")

(load-without-reload:load-without-reload "cl-ppcre")

(defpackage #:perl-regex
  (:use #:cl)
  (:export #:compile-perl #:perl-regex-refused #:matches #:first-match #:match-start #:match-end
           #:match-group #:substitute-all #:octets-string #:string-octets))

(in-package #:perl-regex)

(define-condition perl-regex-refused (error)
  ((pattern :initarg :pattern :reader perl-regex-refused-pattern)
   (reason :initarg :reason :reader perl-regex-refused-reason))
  (:report (lambda (c stream)
             (format stream "Perl regular expression refused: ~a"
                     (perl-regex-refused-reason c))))
  (:documentation "A pattern cl-ppcre cannot parse or heddle cannot run, as
   the header says. REASON names the form, and so may quote the pattern: a
   caller holding a private pattern reports the refusal without it."))

(defconstant +octet-carrier+ #xF700
  "Octet N (128-255) is carried as the character U+F700+N under :BYTES.")

(defun carry (char)
  "CHAR as :BYTES carries it: a character 128-255 (an octet) as its
   private-use carrier, any other unchanged."
  (let ((code (char-code char)))
    (if (<= 128 code 255) (code-char (+ +octet-carrier+ code)) char)))

(defun octets-string (octets &key (start 0) (end (length octets)))
  "The octets OCTETS[START, END) as a :BYTES string: octet N < 128 the
   character N, octet N >= 128 its carrier."
  (let ((s (make-string (- end start))))
    (loop for i from start below end
          for j from 0
          for b = (aref octets i)
          do (setf (char s j) (code-char (if (< b 128) b (+ +octet-carrier+ b)))))
    s))

(defun string-octets (string)
  "The octets a :BYTES STRING carries: a carrier its octet, a character
   below 256 its code. A character above 255 that is no carrier is written
   as its UTF-8 octets (a message's own text, never a scanned octet)."
  (let ((out (make-array (length string) :element-type '(unsigned-byte 8) :fill-pointer 0 :adjustable t)))
    (loop for c across string
          for code = (char-code c)
          do (cond ((< code 256) (vector-push-extend code out))
                   ((<= (+ +octet-carrier+ 128) code (+ +octet-carrier+ 255))
                    (vector-push-extend (- code +octet-carrier+) out))
                   (t (loop for b across (sb-ext:string-to-octets (string c) :external-format :utf-8)
                            do (vector-push-extend b out)))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun unicode-word-p (c)
  "Perl's \\w under Unicode rules: Alphabetic, Nd, a mark (Mn, Mc, Me), a
   connector punctuation (Pc), ZWNJ or ZWJ."
  (let ((code (char-code c)))
    (if (< code 128)
        (or (alphanumericp c) (char= c #\_))
        (or (and (sb-unicode:alphabetic-p c) t)
            (and (member (sb-unicode:general-category c) '(:nd :mn :mc :me :pc)) t)
            (= code #x200C) (= code #x200D)))))

(defun unicode-digit-p (c)
  "Perl's \\d under Unicode rules: Nd."
  (if (< (char-code c) 128)
      (char<= #\0 c #\9)
      (eq (sb-unicode:general-category c) :nd)))

(defun unicode-space-p (c)
  "Perl's \\s under Unicode rules: White_Space (tab, newline, vertical tab,
   form feed, return, space, U+0085, U+00A0 and the Unicode spaces)."
  (let ((code (char-code c)))
    (if (< code 128)
        (or (= code 32) (<= 9 code 13))
        (and (sb-unicode:whitespace-p c) t))))

(defun bytes-word-p (c)
  "Perl's \\w over octets: ASCII letters and digits, and _."
  (let ((code (char-code c)))
    (and (< code 128) (or (alphanumericp c) (= code 95)))))

(defun bytes-digit-p (c)
  "Perl's \\d over octets: 0-9."
  (char<= #\0 c #\9))

(defun bytes-space-p (c)
  "Perl's \\s over octets: tab, newline, vertical tab, form feed, return,
   space (U+0085 and U+00A0 only under Unicode rules)."
  (let ((code (char-code c)))
    (or (= code 32) (<= 9 code 13))))

(defvar *folds* (make-hash-table :synchronized t)
  "A character above ASCII to its Unicode case fold, a string; filled as
   characters are met.")

(defun fold (c)
  "C's Unicode case fold, as a string (\"k\" for the Kelvin sign, \"ss\" for
   sharp s)."
  (if (< (char-code c) 128)
      (string (char-downcase c))
      (or (gethash c *folds*)
          (setf (gethash c *folds*) (sb-unicode:casefold (string c))))))

(defun fold-equal-test (rule)
  "The two-character test /i compares by under RULE: :UNICODE, equal
   characters or equal case folds; :BYTES, ASCII CHAR-EQUAL (a carrier has
   no case)."
  (if (eq rule :bytes)
      #'char-equal
      (lambda (a b)
        (or (char= a b)
            (if (and (< (char-code a) 128) (< (char-code b) 128))
                (char-equal a b)
                (string= (fold a) (fold b)))))))

;;; The conversion's state: cl-ppcre's FLAGS list (case-insensitive
;;; multi-line single-line), copied where cl-ppcre copies it (a group, a
;;; register, a look-around) and changed in place by a mode item; the rule;
;;; the registers counted; whether a /m anchor was made; whether the
;;; absolute anchors are made as look-arounds (a multiline compile rewrites
;;; heddle's :START and :END into line anchors); the pattern, for refusals.
(defvar *flags*)

(defvar *rule*)

(defvar *registers*)

(defvar *line-anchors*)

(defvar *absolute-by-look*)

(defvar *pattern*)

(defun refuse (form why &rest args)
  "Signal PERL-REGEX-REFUSED: WHY (a format control, ARGS), for FORM."
  (error 'perl-regex-refused :pattern *pattern*
                             :reason (format nil "~? (the form ~s)" why args form)))

(defun predicate (test description)
  "heddle's node for one character TEST accepts."
  (heddle::make-rx-char-predicate :test test :description description))

(defun look (body &key behind negated)
  "heddle's look-around node: BODY ahead (or BEHIND), holding (or NEGATED,
   not)."
  (heddle::make-rx-lookaround :body body :behind-p (and behind t) :negated-p (and negated t)))

(defun seq (&rest nodes)
  "heddle's sequence of NODES."
  (heddle::make-rx-sequence :children nodes))

(defun any-char ()
  "A node for any one character."
  (predicate (lambda (c) (declare (ignore c)) t) :any))

(defun class-test (keyword)
  "The test of cl-ppcre's class KEYWORD (\\d \\D \\w \\W \\s \\S) under the
   rule; NIL when KEYWORD is none of them."
  (let* ((bytes (eq *rule* :bytes))
         (base (case keyword
                 ((:digit-class :non-digit-class) (if bytes #'bytes-digit-p #'unicode-digit-p))
                 ((:word-char-class :non-word-char-class) (if bytes #'bytes-word-p #'unicode-word-p))
                 ((:whitespace-char-class :non-whitespace-char-class)
                  (if bytes #'bytes-space-p #'unicode-space-p)))))
    (cond ((null base) nil)
          ((member keyword '(:non-digit-class :non-word-char-class :non-whitespace-char-class))
           (complement base))
          (t base))))

(defun literal (char)
  "CHAR as a pattern item under the current flags: carried under :BYTES;
   under /i, any character equal to it by the rule's fold."
  (let ((ch (if (eq *rule* :bytes) (carry char) char)))
    (if (first *flags*)
        (let ((same (fold-equal-test *rule*)))
          (predicate (lambda (c) (funcall same c ch)) ch))
        (heddle::make-rx-literal :char ch))))

(defvar *fast-boundary* nil
  "True while the FAST form of a :UNICODE pattern is built: \\b and \\B as
   heddle's cl-ppcre anchors, whose word character is ALPHANUMERICP or _.")

(defvar *boundary-made* nil
  "Set when a conversion makes a \\b or \\B.")

(defun boundary (negated)
  "Perl's \\b (or, NEGATED, \\B) under the rule. :BYTES: heddle's cl-ppcre
   anchor, whose word character (ALPHANUMERICP or _) is ASCII's over
   ASCII and the carriers. :UNICODE: a word character (UNICODE-WORD-P) on
   exactly one side (\\b) or on both or neither (\\B), by look-arounds; a
   side with no character has none. In a :UNICODE pattern's FAST form
   (*FAST-BOUNDARY*), the anchor too: MATCHES uses that form only on a text
   where the two word tests agree on every character."
  (setf *boundary-made* t)
  (if (or (eq *rule* :bytes) *fast-boundary*)
      (heddle::make-rx-anchor :kind (if negated :non-word-boundary :word-boundary))
      (flet ((w () (predicate #'unicode-word-p :word)))
        (heddle::make-rx-alternation
         :branches (if negated
                       (list (seq (look (w) :behind t) (look (w)))
                             (seq (look (w) :behind t :negated t) (look (w) :negated t)))
                       (list (seq (look (w) :behind t) (look (w) :negated t))
                             (seq (look (w) :behind t :negated t) (look (w)))))))))

(defun anchor (kind)
  "heddle's anchor of KIND. A line anchor (:LINE-START, :LINE-END) marks the
   pattern for a multiline compile; an absolute one (:START, :END) is a
   look-around in such a compile, which would otherwise rewrite it."
  (case kind
    ((:line-start :line-end)
     (setf *line-anchors* t)
     (heddle::make-rx-anchor :kind kind))
    (:start (if *absolute-by-look*
                (look (any-char) :behind t :negated t)
                (heddle::make-rx-anchor :kind :start)))
    (:end (if *absolute-by-look*
              (look (any-char) :negated t)
              (heddle::make-rx-anchor :kind :end)))
    (t (heddle::make-rx-anchor :kind kind))))

(defun range-test (item)
  "The test of cl-ppcre's (:RANGE FROM TO). Under :BYTES the part of the
   range in 128-255 is the carriers' range."
  (destructuring-bind (from to) (rest item)
    (unless (and (characterp from) (characterp to) (char<= from to))
      (refuse item "a range needs two characters, the first not after the second"))
    (let ((lo (char-code from)) (hi (char-code to)))
      (if (or (not (eq *rule* :bytes)) (> lo 255) (< hi 128))
          (lambda (c) (<= lo (char-code c) hi))
          (lambda (c)
            (let ((code (char-code c)))
              (or (<= lo code (min hi 127))
                  (<= (+ +octet-carrier+ (max lo 128)) code (+ +octet-carrier+ (min hi 255)))
                  (<= (max lo 256) code hi))))))))

(defun class-item-test (item)
  "One item of (:CHAR-CLASS ...): a character, a range, a class keyword."
  (cond ((characterp item)
         (let ((ch (if (eq *rule* :bytes) (carry item) item)))
           (lambda (c) (char= c ch))))
        ((and (keywordp item) (class-test item)))
        ((and (consp item) (eq (first item) :range)) (range-test item))
        (t (refuse item "not a character-class item heddle runs here"))))

(defun char-class (form inverted)
  "A character class: any item takes the character (none, INVERTED). Under
   /i a character is also tried as its lower and upper case and, under
   :UNICODE, as its fold when that is one character (the Kelvin sign as k)."
  (let ((tests (mapcar #'class-item-test (rest form)))
        (fold (first *flags*))
        (unicode (eq *rule* :unicode)))
    (unless tests (refuse form "an empty character class"))
    (flet ((any (c)
             (flet ((in (x) (some (lambda (test) (funcall test x)) tests)))
               (or (in c)
                   (and fold
                        (or (in (char-downcase c))
                            (in (char-upcase c))
                            (and unicode (>= (char-code c) 128)
                                 (let ((f (fold c)))
                                   (and (= (length f) 1) (in (char f 0)))))))))))
      (predicate (if inverted (lambda (c) (not (any c))) #'any) form))))

(defun set-mode (keyword)
  "Apply cl-ppcre's mode KEYWORD to *FLAGS*; NIL when KEYWORD is not one."
  (let ((place (case keyword
                 ((:case-insensitive-p :case-sensitive-p) 0)
                 ((:multi-line-mode-p :not-multi-line-mode-p) 1)
                 ((:single-line-mode-p :not-single-line-mode-p) 2))))
    (when place
      (setf (nth place *flags*)
            (and (member keyword '(:case-insensitive-p :multi-line-mode-p :single-line-mode-p)) t))
      t)))

(defun convert-atom (form)
  "An atom of cl-ppcre's parse tree as heddle's node, by Perl's meaning."
  (cond
    ((set-mode form) (heddle::make-rx-empty))
    ((class-test form) (predicate (class-test form) form))
    (t
     (case form
       (:void (heddle::make-rx-empty))
       (:everything (if (third *flags*)
                        (any-char)
                        (predicate (lambda (c) (char/= c #\Newline)) form)))
       ;; ^: the start; under /m also after a newline that does not end the input
       (:start-anchor (anchor (if (second *flags*) :line-start :start)))
       ;; $: the end or before a final newline; under /m also before any newline
       (:end-anchor (anchor (if (second *flags*) :line-end :end-or-final-newline)))
       (:modeless-start-anchor (anchor :start))
       (:modeless-end-anchor (anchor :end-or-final-newline))
       (:modeless-end-anchor-no-newline (anchor :end))
       (:word-boundary (boundary nil))
       (:non-word-boundary (boundary t))
       (t (refuse form "not a form heddle runs here"))))))

(defun one-character-p (node)
  "Whether NODE matches exactly one character: a literal, a character test,
   or a sequence of one such."
  (or (heddle::rx-literal-p node)
      (heddle::rx-char-predicate-p node)
      (and (heddle::rx-sequence-p node)
           (= 1 (length (heddle::rx-sequence-children node)))
           (one-character-p (first (heddle::rx-sequence-children node))))))

(declaim (ftype function convert))

(defun look-around (form)
  "cl-ppcre's look-around FORM as heddle's. A look-behind's body must be one
   character or alternatives of one character each: heddle runs no other."
  (let* ((head (first form))
         (behind (member head '(:positive-lookbehind :negative-lookbehind)))
         (negated (member head '(:negative-lookahead :negative-lookbehind)))
         (body (let ((*flags* (copy-list *flags*))) (convert (second form)))))
    (when (and behind
               (not (one-character-p body))
               (not (and (heddle::rx-alternation-p body)
                         (every #'one-character-p (heddle::rx-alternation-branches body)))))
      (refuse form "a look-behind heddle runs holds single characters only"))
    (look body :behind behind :negated negated)))

(defun convert-compound (form)
  "A compound form of cl-ppcre's parse tree as heddle's node. A group, a
   register and a look-around keep a mode change to their body, as cl-ppcre
   does; a sequence and an alternation do not."
  (case (first form)
    (:sequence (heddle::make-rx-sequence :children (mapcar #'convert (rest form))))
    (:group (let ((*flags* (copy-list *flags*)))
              (heddle::make-rx-sequence :children (mapcar #'convert (rest form)))))
    (:alternation (heddle::make-rx-alternation :branches (mapcar #'convert (rest form))))
    (:register (let ((n (incf *registers*)))
                 (heddle::make-rx-group :index n
                                        :body (let ((*flags* (copy-list *flags*)))
                                                (convert (second form))))))
    ((:greedy-repetition :non-greedy-repetition)
     (destructuring-bind (min max body) (rest form)
       (unless (and (typep min '(integer 0 #.most-positive-fixnum))
                    (or (null max) (and (typep max 'fixnum) (>= max min))))
         (refuse form "a repetition needs a MIN of 0 or more and a MAX of NIL or at least MIN"))
       (heddle::make-rx-quantifier :body (convert body) :min min :max max
                                   :lazy-p (eq (first form) :non-greedy-repetition))))
    (:back-reference
     (let ((n (second form)))
       (unless (and (typep n 'fixnum) (plusp n))
         (refuse form "a back-reference by number only"))
       (heddle::make-rx-backref :index n
                                :fold (and (first *flags*) (fold-equal-test *rule*)))))
    (:char-class (char-class form nil))
    (:inverted-char-class (char-class form t))
    (:flags (dolist (flag (rest form))
              (unless (set-mode flag) (refuse form "~s is not a mode" flag)))
            (heddle::make-rx-empty))
    ((:positive-lookahead :negative-lookahead :positive-lookbehind :negative-lookbehind)
     (look-around form))
    (t (refuse form "not a form heddle runs here"))))

(defun convert (form)
  "cl-ppcre's parse-tree FORM as heddle's AST node."
  (cond ((characterp form) (literal form))
        ((stringp form)
         (if (zerop (length form))
             (heddle::make-rx-empty)
             (heddle::make-rx-sequence :children (map 'list #'literal form))))
        ((consp form) (convert-compound form))
        (t (convert-atom form))))

(defun %build (tree rule flags by-look &optional fast)
  "TREE converted (FAST: its \\b as anchors): (values AST REGISTERS
   LINE-ANCHORS-P BOUNDARY-P)."
  (let* ((*flags* (copy-list flags))
         (*fast-boundary* fast)
         (*boundary-made* nil)
         (*rule* rule)
         (*registers* 0)
         (*line-anchors* nil)
         (*absolute-by-look* by-look)
         (ast (convert tree)))
    (labels ((check (node)
               (typecase node
                 (heddle::rx-backref
                  (when (> (heddle::rx-backref-index node) *registers*)
                    (refuse (list :back-reference (heddle::rx-backref-index node))
                            "the pattern has ~d group~:p" *registers*)))
                 (heddle::rx-sequence (mapc #'check (heddle::rx-sequence-children node)))
                 (heddle::rx-alternation (mapc #'check (heddle::rx-alternation-branches node)))
                 (heddle::rx-group (check (heddle::rx-group-body node)))
                 (heddle::rx-quantifier (check (heddle::rx-quantifier-body node)))
                 (heddle::rx-lookaround (check (heddle::rx-lookaround-body node))))))
      (check ast))
    (values ast *registers* *line-anchors* *boundary-made*)))

(defstruct (perl-regex (:constructor make-perl-regex (exact fast)))
  "A compiled Perl pattern: EXACT, heddle's regex with Perl's \\b; FAST,
   when the pattern is :UNICODE and has a \\b, the same with heddle's anchor
   for it, which heddle's linear engine runs and the look-arounds kept from."
  exact fast)

(defun %compile-ast (ast registers pattern multiline)
  "AST compiled by heddle: :native when it has a look-around or a
   back-reference, else :thompson."
  (handler-case
      (if (or (heddle::ast-has-lookaround ast) (heddle::ast-has-backrefs ast))
          (heddle::compile-nfa-regex-from-ast ast registers pattern :multiline multiline)
          (heddle::compile-thompson-regex-from-ast ast registers pattern :multiline multiline))
    (perl-regex-refused (e) (error e))
    (error (e)
      (error 'perl-regex-refused :pattern pattern
                                 :reason (format nil "heddle cannot compile it: ~a" e)))))

(defun compile-perl (pattern &key (rule :unicode) case-insensitive multi-line single-line)
  "PATTERN, a Perl regular expression, compiled on heddle under RULE
   (:UNICODE or :BYTES, the header's) with Perl's /i, /m and /s: a
   PERL-REGEX. Signals PERL-REGEX-REFUSED for what cl-ppcre cannot parse or
   heddle cannot run."
  (check-type rule (member :unicode :bytes))
  (let* ((*pattern* pattern)
         (tree (handler-case (cl-ppcre:parse-string pattern)
                 (error (e)
                   (error 'perl-regex-refused :pattern pattern
                                              :reason (format nil "cl-ppcre cannot parse it: ~a" e)))))
         (flags (list (and case-insensitive t) (and multi-line t) (and single-line t))))
    (multiple-value-bind (ast registers multiline boundary) (%build tree rule flags nil)
      (when multiline
        (setf ast (%build tree rule flags t)))
      (make-perl-regex
       (%compile-ast ast registers pattern multiline)
       (and boundary (eq rule :unicode)
            (%compile-ast (%build tree rule flags multiline t) registers pattern multiline))))))

(defvar *agreeing* (cons nil nil)
  "The last text AGREEING-P judged, and its answer.")

(defun agreeing-p (string)
  "Whether Perl's Unicode \\w (UNICODE-WORD-P) and heddle's cl-ppcre word
   test (ALPHANUMERICP or _) agree on every character of STRING — then \\b
   means the same by either, and a pattern's FAST form answers exactly. Every
   ASCII character agrees. The last text's answer is kept."
  (let ((last *agreeing*))
    (if (eq (car last) string)
        (cdr last)
        (let ((answer (every (lambda (c)
                               (or (< (char-code c) 128)
                                   (eq (unicode-word-p c) (or (alphanumericp c) (char= c #\_)))))
                             string)))
          (setf *agreeing* (cons string answer))
          answer))))

(defun form-for (regex string)
  "The heddle regex of the PERL-REGEX REGEX to run over STRING: its FAST
   form where it has one and STRING is AGREEING-P, else its EXACT form."
  (let ((fast (perl-regex-fast regex)))
    (if (and fast (agreeing-p string)) fast (perl-regex-exact regex))))

(defun matches (regex string)
  "Every match of REGEX in STRING, left to right, none overlapping, as
   perl's //g finds them: heddle's match results (MATCH-START, MATCH-END,
   MATCH-GROUP). No step limit: perl had none."
  (let ((heddle::*backtrack-step-limit* nil))
    (heddle:xpath-regex-scan-all (form-for regex string) string)))

(defun first-match (regex string &key (start 0))
  "The first match of REGEX in STRING at or after START, or NIL."
  (let ((heddle::*backtrack-step-limit* nil))
    (heddle:xpath-regex-scan (form-for regex string) string :start start)))

(defun match-start (match)
  "Where MATCH begins."
  (heddle::match-result-start match))

(defun match-end (match)
  "Where MATCH ends."
  (heddle::match-result-end match))

(defun match-group (match n string)
  "The text group N of MATCH captured in STRING, or NIL when it took no
   part ($N in perl, undef)."
  (let ((g (and (< n (length (heddle::match-result-groups match)))
                (svref (heddle::match-result-groups match) n))))
    (and g (subseq string (car g) (cdr g)))))

(defun substitute-all (regex string replacement)
  "STRING with every match of REGEX (as MATCHES finds them) replaced by
   what REPLACEMENT, a function of the match, returns: perl's s///ge."
  (with-output-to-string (out)
    (let ((pos 0))
      (dolist (m (matches regex string))
        (write-string string out :start pos :end (match-start m))
        (write-string (funcall replacement m) out)
        (setf pos (match-end m)))
      (write-string string out :start pos))))
