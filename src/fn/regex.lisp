;;;; regex.lisp — XPath regex functions: fn:matches, fn:replace, fn:tokenize.
;;;;
;;;; Thin wrappers around the pluggable regex engine (src/regex/).
;;;; Backend selection via heddle:*regex-backend*, default :auto, which
;;;; routes each pattern by HEDDLE:REGEX-ROUTING-INFO (the one table;
;;;; ask it, not this comment): :thompson for the linear-time rule and,
;;;; by its bounded backtracker, a capture zone; :native, the fallback
;;;; heddle:*auto-fallback-backend*, for back-references, an over-large
;;;; counted repetition and 4.0's look-around. Named explicitly, a backend bypasses routing: :thompson,
;;;; :native, or :ppcre (heddle/ppcre, loaded by the regex umbrella, which
;;;; :auto never routes to). :pcre2 is gone since 2026-09-24. As measured
;;;; in internal record of 2026-11-16 S1 (internal record of 2026-11-16 R1).

(in-package #:cl-xml-vocabularies/fn)

;;; ===================================================================
;;; Flag parsing
;;; ===================================================================

(defun regex-rules-40-p ()
  "True when the F&O 4.0 rules of the regex FUNCTIONS are in force — the
   language version is :4.0 (RX2, 2026-10-13). One owner for what 4.0
   changed in the functions rather than in the syntax (the syntax is
   REGEX-DIALECT's):
   - a regex may match the zero-length string (spec:fn-40#func-replace “fn:replace”,
     spec:fn-40#func-tokenize “fn:tokenize”, spec:fn-40#func-analyze-string “fn:analyze-string”: `It is now permitted for the regular
     expression to match a zero-length string'), where F&O 3.1 §5.6.4
     raised err:FORX0003;
   - the flag c (spec:fn-40#flags “Flags”: `if present, comments are enabled in the
     regular expression'), err:FORX0001 below 4.0;
   - the variable marker $<name> in a replacement string (spec:fn-40#func-replace “fn:replace”)."
  (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))

(defun parse-xpath-flags (flags)
  "Parse XPath regex flags string into keyword arguments.

   The flag c is a flag only where REGEX-RULES-40-P (spec:fn-40#flags “Flags”), and
   err:FORX0001 elsewhere, as every letter F&O 3.1 §5.6.1.1 does not
   define (RX2, 2026-10-13). It comes back as :COMMENTS, which
   COMPILE-PATTERN hands to heddle where heddle reads comments."
  (let ((ci nil) (ml nil) (sl nil) (ext nil) (qt nil) (cm nil))
    (when flags
      (loop for c across flags
            do (case c
                 (#\i (setf ci t)) (#\m (setf ml t)) (#\s (setf sl t))
                 (#\x (setf ext t)) (#\q (setf qt t))
                 (#\c (if (regex-rules-40-p)
                          (setf cm t)
                          (error "FORX0001: Invalid regex flag: ~C" c)))
                 (t (error "FORX0001: Invalid regex flag: ~C" c)))))
    (list :case-insensitive ci :multiline ml :single-line sl
          :extended ext :quote qt :comments cm)))

(defparameter +regex-dialect-by-language-version+
  '((:4.0 :xpath-4.0 :xpath-3.0)
    (:3.1 :xpath-3.0)
    (:3.0 :xpath-3.0)
    (:2.0 :xpath-3.0))
  "Language version -> the heddle dialect tiers its regular expressions
   are parsed under, most wanted first; REGEX-DIALECT takes the first one
   heddle's own tier table names. RX1, 2026-10-13.

   :3.1, :3.0 and :2.0 are :XPATH-3.0 — F&O 3.1 §5.6.1's syntax, which
   is what this engine has answered for every version since `(?:…)'
   landed. XPath 2.0's narrower tier (no `(?:…)') is not a version this
   engine runs under: an XSLT 3.0 processor gives a version=\"2.0\"
   stylesheet 3.0's syntax, so only a harness that asks for the 2.0 tier
   gets it (REGEX-DIALECT's ambient restriction).

   :4.0 wants spec:fn-40#regex-syntax “Regular expression syntax”'s syntax — named groups, `\\k<name>', `\\#',
   comments, `\\b', the look-arounds — and heddle names that tier
   :XPATH-4.0 only from its regex40 branch on. Before it, :4.0 falls back
   to :XPATH-3.0, which is what heddle's default (:MAXIMAL) meant there.")

(defun regex-dialect-tiers ()
  "heddle's dialect tiers, lowest first (HEDDLE::+REGEX-DIALECT-ORDER+),
   or NIL when this heddle has no such table. Read BY NAME, as
   REGEX-READS-OCTETS-P asks heddle: the table is heddle's, not exported,
   and a heddle that renamed it must leave this engine parsing at heddle's
   own default rather than at a tier it no longer names."
  (let ((table (load-time-value (find-symbol "+REGEX-DIALECT-ORDER+" "HEDDLE"))))
    (and table (boundp table) (symbol-value table))))

(defun regex-dialect (&optional (version cl-xml-vocabularies/coercion-kernel:*language-version*))
  "The heddle dialect a regular expression is parsed under when the
   language version is VERSION: THE ONE OWNER of that choice (RX1,
   2026-10-13). Every regex this engine compiles or parses for an XPath
   function or xsl:analyze-string is parsed under it — COMPILE-PATTERN,
   and WITH-REGEX-DIALECT for heddle's other parses. An XSD pattern facet
   is not: its dialect is XSD's, which no language version moves
   (COMPILE-SINGLE-FACET, src/xsd/facet-compiler.lisp).

   The first tier in VERSION's row of +REGEX-DIALECT-BY-LANGUAGE-VERSION+
   that heddle's table names — a TABLE LOOKUP, never a test of heddle's
   version: a heddle without :XPATH-4.0 gets :XPATH-3.0 under :4.0, and
   the same code asks for :XPATH-4.0 once heddle has it. Asking for a
   tier heddle does not name would be worse than not asking: heddle reads
   an unknown tier as its LOWEST (DIALECT-ALLOWS-P), and would refuse
   `(?:…)'.

   AN AMBIENT RESTRICTION WINS when it is lower: a caller that bound
   heddle:*REGEX-DIALECT* to a tier below the version's has configured the
   processor down (heddle's own word for it), and that is what the XSLT
   test driver does for a set written for XSLT 2.0 (TEST-SET-REGEX-
   DIALECT). heddle's default, :MAXIMAL, is the top of its table and so
   never restricts. With no table at all the ambient binding is returned
   as it stands: today's behaviour, on a heddle this engine cannot read.

   AN AMBIENT TIER THE TABLE DOES NOT NAME IS THE CALLER'S ERROR, and is
   signalled, not read (RY6, 2026-10-13). Such a binding has no position,
   so it is neither lower nor higher than the version's tier, and every
   reading of it would be wrong for someone: heddle's own DIALECT-ALLOWS-P
   reads it as the LOWEST tier (position 0), the caller who wrote
   `:xpath-20' for `:xpath-2.0' meant a restriction, and returning the
   version's tier — what this owner did until now — quietly gives the
   caller none, so a harness that mistyped its tier would pass the very
   cases its restriction exists to refuse. No caller binds one: heddle's
   default is :MAXIMAL and the XSLT driver's tiers are :XPATH-2.0 or
   :MAXIMAL (TEST-SET-REGEX-DIALECT). A plain error, not a spec code: it
   is the harness's configuration, not the query's."
  (let* ((tiers (regex-dialect-tiers))
         (ambient heddle:*regex-dialect*)
         (wanted (find-if (lambda (tier) (member tier tiers))
                          (rest (or (assoc version +regex-dialect-by-language-version+)
                                    (assoc :3.1 +regex-dialect-by-language-version+)))))
         (ambient-at (position ambient tiers)))
    (when (and tiers (null ambient-at))
      (error "heddle:*regex-dialect* is ~s, which heddle's tier table ~s does not name: an ambient tier must be one of them"
             ambient tiers))
    (cond ((null wanted) ambient)
          ((and ambient-at (< ambient-at (position wanted tiers))) ambient)
          (t wanted))))

(defmacro with-regex-dialect (&body body)
  "Run BODY, which parses a regular expression through heddle, under
   REGEX-DIALECT: for heddle's parses that do not pass through
   COMPILE-PATTERN (HEDDLE:REGEX-GROUP-PARENTS, for fn:analyze-string)."
  `(let ((heddle:*regex-dialect* (regex-dialect)))
     ,@body))

(defun heddle-accepts-key-p (function-name key)
  "Does heddle's FUNCTION-NAME (a string) exist and take the keyword
   argument KEY? Asked of its lambda list, BY NAME, as REGEX-READS-OCTETS-P
   asks heddle: the seam for what heddle's regex40 branch adds — the
   :COMMENTS argument of COMPILE-XPATH-REGEX, REGEX-GROUP-NAMES — so that
   this engine uses them where they exist and answers as before where they
   do not (RX2, 2026-10-13)."
  (let ((symbol (find-symbol function-name "HEDDLE")))
    (and symbol (fboundp symbol)
         (or (null key)
             (let ((keys (rest (member '&key (host:%fun-lambda-list (fdefinition symbol))))))
               (some (lambda (parameter)
                       (let ((name (if (consp parameter) (first parameter) parameter)))
                         (and (symbolp name) (string= (symbol-name name) (symbol-name key)))))
                     keys))))))

(defun regex-shape-arguments (function-name opts)
  "The flags of OPTS (PARSE-XPATH-FLAGS's) that change which groups a
   pattern has — x, q, and 4.0's c — as the keyword arguments heddle's
   FUNCTION-NAME takes: x and q always, c (:COMMENTS) only where that
   function has the argument (HEDDLE-ACCEPTS-KEY-P)."
  (append (list :extended (getf opts :extended) :quote (getf opts :quote))
          (and (getf opts :comments)
               (heddle-accepts-key-p function-name :comments)
               '(:comments t))))

(defun regex-group-names (pattern flags)
  "A vector indexed by group number, each a named capturing group's name
   or NIL (element 0 unused), or NIL when no group of PATTERN has a name
   that heddle can report. spec:fn-40#captured-subexpressions “Captured groups”: `A capturing subexpression may
   be given a name by using the syntax (?<name>xxxx)'.

   heddle's REGEX-GROUP-NAMES (its regex40 branch) answers; it is asked by
   name, under the owner's dialect, with the flags that change which text
   is a group (REGEX-SHAPE-ARGUMENTS), each only if it takes it. On a
   heddle without it no pattern can carry a name — `(?<' is err:FORX0002
   there — so NIL is exact. The q flag makes every character literal: no
   group at all."
  (let ((opts (parse-xpath-flags flags)))
    (unless (getf opts :quote)
      (when (heddle-accepts-key-p "REGEX-GROUP-NAMES" nil)
        (let* ((shape (regex-shape-arguments "REGEX-GROUP-NAMES" opts))
               (names (with-regex-dialect
                        (apply (find-symbol "REGEX-GROUP-NAMES" "HEDDLE") pattern
                               (loop for (key value) on shape by #'cddr
                                     when (and value (heddle-accepts-key-p "REGEX-GROUP-NAMES" key))
                                       append (list key value))))))
          (and names (some #'identity names) names))))))

(defun regex-lookahead-groups (pattern flags)
  "The numbers of PATTERN's LOOKAHEAD groups, ascending: spec:fn-40#func-analyze-string “fn:analyze-string”
   `Groups captured by a subexpression within a lookahead assertion are
   referred to as lookahead groups; those not within a lookahead assertion
   are called ordinary groups.' Such a group `is not necessarily a segment
   of M' (spec:fn-40#id-regex-processing-model “Processing model for regular expressions”), so fn:analyze-string writes it as an
   fn:lookahead-group after the match's text and fn:group children, never
   inside them (%ANALYZE-STRING-MATCH-XML). A lookbehind holds no group
   (spec:fn-40#id-regex-grammar “Regular expression grammar”'s simpleRegExp), so only a lookahead, positive or
   negative, counts.

   Which groups those are is the pattern's SYNTAX, not its match: in
   `(?=(a))a' on \"a\" the lookahead group lies inside the match, and
   containment by offsets would make it an ordinary group. heddle's public
   surface has no such question yet (REGEX-GROUP-PARENTS nests a lookahead
   group `where the lookahead stands', REGEX-GROUP-NAMES names it), so it
   is asked of heddle's own parse and its own walk, BY NAME, as
   REGEX-GROUP-NAMES asks: PARSE-REGEX, %AST-SOME-NODE-P and the
   RX-LOOKAROUND / RX-GROUP accessors (heddle regex40). Any of them
   missing — the heddle before regex40, where `(?=' is err:FORX0002 — and
   NIL is exact: no pattern has a lookahead. Parsed under the owner's
   dialect with the flags that change which text is a group
   (REGEX-SHAPE-ARGUMENTS); q makes every character literal (RY2,
   2026-10-13)."
  (let ((opts (parse-xpath-flags flags))
        (names (mapcar (lambda (name) (find-symbol name "HEDDLE"))
                       '("PARSE-REGEX" "%AST-SOME-NODE-P" "RX-LOOKAROUND-P"
                         "RX-LOOKAROUND-BODY" "RX-LOOKAROUND-BEHIND-P"
                         "RX-GROUP-P" "RX-GROUP-INDEX"))))
    (unless (or (getf opts :quote) (notevery (lambda (s) (and s (fboundp s))) names))
      (destructuring-bind (parse some-node lookaround-p body behind-p group-p index) names
        (let ((ast (with-regex-dialect
                     (apply parse pattern (regex-shape-arguments "PARSE-REGEX" opts))))
              (found '()))
          ;; heddle's walk, twice: every lookahead, then every group below it
          (funcall some-node ast
                   (lambda (node)
                     (when (and (funcall lookaround-p node) (not (funcall behind-p node)))
                       (funcall some-node (funcall body node)
                                (lambda (inner)
                                  (when (funcall group-p inner)
                                    (pushnew (funcall index inner) found))
                                  nil)))
                     nil))
          (sort found #'<))))))

(defun regex-comment-start-p (pattern)
  "Does PATTERN hold a `#' that opens a comment under the flag c?
   spec:fn-40#flags “Flags”: `A comment is recognized by the presence of a # character that is
   not escaped by a backslash or contained in a character class expression
   (charClassExpr)'. A backslash takes the next character with it; a `['
   opens a class expression, and inside one a `[' opens a subtracted class
   (`-[…]', the only `[' a class may hold), so depth counts them and `]'
   closes one. Whether the rest is a well-formed pattern is heddle's to say
   (RX2, 2026-10-13)."
  (let ((depth 0) (i 0) (n (length pattern)))
    (loop while (< i n)
          do (let ((ch (char pattern i)))
               (cond ((char= ch #\\) (incf i))
                     ((char= ch #\[) (incf depth))
                     ((and (char= ch #\]) (plusp depth)) (decf depth))
                     ((and (char= ch #\#) (zerop depth)) (return-from regex-comment-start-p t))))
             (incf i))
    nil))

(defun regex-comments-arguments (pattern opts)
  "The arguments COMPILE-PATTERN adds to heddle's compile for the flag c
   (spec:fn-40#flags “Flags”) — OPTS are PARSE-XPATH-FLAGS's.

   No c, or c with q (`This flag has no effect if the q flag is present'):
   none. A heddle that takes :COMMENTS: (:COMMENTS T). A heddle that does
   not, and a PATTERN with no `#' that opens a comment (REGEX-COMMENT-
   START-P): none, and EXACTLY so — a pattern without one has no comment
   to remove. A comment heddle cannot read is this engine's limit, not the
   pattern's fault, and is err:FOER0000 rather than a wrong answer (RX2,
   2026-10-13)."
  (cond ((or (not (getf opts :comments)) (getf opts :quote)) nil)
        ((heddle-accepts-key-p "COMPILE-XPATH-REGEX" :comments) '(:comments t))
        ((not (regex-comment-start-p pattern)) nil)
        (t (error "err:FOER0000 — the c flag's comments in ~s need a regex engine that reads them (heddle regex40)"
                  pattern))))

(defun named-replacement-parts (replacement group-count names)
  "REPLACEMENT's parts for HEDDLE:APPLY-REPLACEMENT — strings, and group
   numbers — reading the variable marker $<name> (spec:fn-40#func-replace “fn:replace”: `a
   variable marker $<name> refers to the group captured by the named
   capturing group with the given name, or to the zero-length string if
   that group did not participate in the match'). NAMES is REGEX-GROUP-
   NAMES's vector, or NIL.

   A $<name> becomes its group's NUMBER, so APPLY-REPLACEMENT's rule for a
   group that did not participate (the zero-length string) is the same
   rule. Everything between markers is heddle's to parse
   (HEDDLE:PARSE-REPLACEMENT-PARTS: $N, \\$, \\\\ and its FORX0004s); the
   scan here only finds the markers, stepping over each \\-pair so that
   `\\$<' stays literal. `$<' that does not name a group, or never closes,
   is err:FORX0004: `unless the following characters, up to the next right
   angle bracket (>), form the name of a named capturing group in the
   regular expression' (RX2, 2026-10-13)."
  (let ((parts '()) (start 0) (i 0) (n (length replacement)))
    (flet ((chunk (end)
             (when (< start end)
               (setf parts (append parts (heddle:parse-replacement-parts
                                          (subseq replacement start end) group-count))))))
      (loop while (< i n)
            do (let ((ch (char replacement i)))
                 (cond ((and (char= ch #\\) (< (1+ i) n)) (incf i 2))
                       ((and (char= ch #\$) (< (1+ i) n) (char= (char replacement (1+ i)) #\<))
                        (let* ((close (position #\> replacement :start (+ i 2)))
                               (name (and close (subseq replacement (+ i 2) close)))
                               (nr (and name names (position name names :test #'equal))))
                          (unless (and nr (plusp nr))
                            (error "err:FORX0004 — $<~a> in replacement ~s names no capturing group"
                                   (or name (subseq replacement (+ i 2))) replacement))
                          (chunk i)
                          (setf parts (append parts (list nr))
                                start (1+ close) i (1+ close))))
                       (t (incf i)))))
      (chunk n))
    parts))

(defun replacement-parts (replacement pattern flags)
  "REPLACEMENT parsed against PATTERN for HEDDLE:APPLY-REPLACEMENT: the
   ONE place this engine parses a replacement string itself (heddle's
   XPATH-REGEX-REPLACE-ALL parses its own). S, the number of capturing
   subexpressions (F&O 3.1 §5.6.4's rules for $N), is heddle's parse of
   PATTERN under the owner's dialect. Under REGEX-RULES-40-P a `$<' is a
   named marker (NAMED-REPLACEMENT-PARTS); below 4.0 heddle refuses it with
   err:FORX0004, as F&O 3.1 §5.6.4 has `$' followed by a digit only."
  (let* ((opts (parse-xpath-flags flags))
         (group-count (1- (length (with-regex-dialect
                                    (apply #'heddle:regex-group-parents pattern
                                           (regex-shape-arguments "REGEX-GROUP-PARENTS" opts)))))))
    (if (and (regex-rules-40-p) (search "$<" replacement))
        (named-replacement-parts replacement group-count (regex-group-names pattern flags))
        (heddle:parse-replacement-parts replacement group-count))))

(defvar *compile-pattern-memo*
  (host:make-hash-table* :test 'eq :synchronized t :weakness :key)
  "Pattern string OBJECT -> ((flags backend captures dialect version unicode . compiled) ...) —
   COMPILE-PATTERN's memo by identity. A one-entry version was tried
   first and missed: a stylesheet with several `matches()` literals
   evaluated in alternation thrashed it, and the profile did not move.")

(defun clear-compile-pattern-memo ()
  "Empty *COMPILE-PATTERN-MEMO*. The Unicode seam (src/text/heddle-unicode.lisp,
   which loads before this file) calls it through TEXT::*PATTERN-MEMO-CLEARER*,
   filled below, when it changes which side answers heddle's Unicode
   questions (internal record of 2026-12-04, decision of 2026-12-04; until then it looked the memo up by
   name)."
  (clrhash *compile-pattern-memo*))

(setf cl-xml-vocabularies/text::*pattern-memo-clearer* 'clear-compile-pattern-memo)

(defvar *regex-pattern-length-limit* 10000
  "The longest regular expression, in characters, COMPILE-PATTERN hands the
   regex library: 10,000 by default, a cell the host may raise (or lower), NIL
   for none. F&O 3.1 §5.6.1 (spec:fn-31#regex-syntax) states no bound, so the
   bound is the processor's; XPath 3.1 §2.3.1
   (spec:xpath-31#id-kinds-of-errors): `limitations may exist on the maximum
   numbers or sizes of various objects. An error must be raised if such a
   limitation is exceeded [err:XPDY0130]'. A pattern's compilation grows
   faster than its length (internal record of 2026-12-17: 10,000 characters 0.3 s, 40,000 4.3 s).")

(defvar *regex-capture-group-limit* 1000
  "The most capturing groups a regular expression COMPILE-PATTERN hands the
   regex library may hold: 1,000 by default, a cell the host may raise (or
   lower), NIL for none; past it XPDY0130, as *REGEX-PATTERN-LENGTH-LIMIT*.
   A match keeps each group's span at every point it may return to, so its
   memory grows with the groups times the input (internal record of 2026-12-17).")

(defun %regex-capture-group-count (pattern flags)
  "The capturing groups PATTERN holds, counted on its text: an unescaped `('
   outside a character class not followed by `?', and XPath 4.0's named group
   `(?<name' (not a look-behind's `(?<=' or `(?<!'). None under the q flag,
   where every character is itself. A `(?' the x flag spreads as `( ?' and a
   `(' inside a c flag's comment are counted too: the count is never below the
   groups, which is the safe side for a limit."
  (if (find #\q flags)
      0
      (let ((n 0) (depth 0) (i 0) (len (length pattern)))
        (flet ((at (k) (and (< k len) (char pattern k))))
          (loop while (< i len)
                do (let ((c (char pattern i)))
                     (cond ((char= c #\\) (incf i))
                           ((plusp depth) (case c (#\[ (incf depth)) (#\] (decf depth))))
                           ((char= c #\[) (setf depth 1))
                           ((and (char= c #\()
                                 (or (not (eql (at (1+ i)) #\?))
                                     (and (eql (at (+ i 2)) #\<)
                                          (not (member (at (+ i 3)) '(#\= #\!))))))
                            (incf n))))
                   (incf i)))
        n)))

(defun %refuse-past-regex-limits (pattern flags)
  "Refuse PATTERN, err:XPDY0130, when it is longer than
   *REGEX-PATTERN-LENGTH-LIMIT* or holds more capturing groups than
   *REGEX-CAPTURE-GROUP-LIMIT* (%REGEX-CAPTURE-GROUP-COUNT): before the regex
   library compiles it (internal record of 2026-12-17). COMPILE-PATTERN asks it once a pattern."
  (let ((length-limit *regex-pattern-length-limit*)
        (group-limit *regex-capture-group-limit*))
    (when (and length-limit (> (length pattern) length-limit))
      (coded-error "err:XPDY0130 — regular expression of ~:d characters exceeds the implementation limit of ~:d (*REGEX-PATTERN-LENGTH-LIMIT*)"
                   (length pattern) length-limit))
    (when group-limit
      (let ((groups (%regex-capture-group-count pattern flags)))
        (when (> groups group-limit)
          (coded-error "err:XPDY0130 — regular expression of ~:d capturing groups exceeds the implementation limit of ~:d (*REGEX-CAPTURE-GROUP-LIMIT*)"
                       groups group-limit))))))

(defun compile-pattern (pattern flags &key (captures t))
  "Compile an XPath regex pattern with flags string.

   CAPTURES NIL: the caller reads only whether and where the pattern
   matches — fn:matches, fn:tokenize, the zero-length test — so heddle's
   :auto may keep a capture-zone pattern on its linear engine
   (heddle:regex-routing-info). Before 2026-10-01 such a pattern went to
   the backtracker for every caller, and `matches(\"acadaad\",
   \"^((?:b?|(?:d{0,2}a*)*)+(?:(?:d*|c)*|a?)c*)+b*c\")' ran past a minute
   for a capture it never read. Part of the memo key, as it is of
   heddle's cache.

   A malformed pattern is err:FORX0002, and this is the ONE place that
   says so. The regex parser signals eight different plain errors —
   \"unexpected end of pattern\", \"pattern ends with backslash\",
   \"invalid range in character class\" — each an accurate description
   and none of them a spec code, so every caller reported a diagnostic
   the corpus could not match. 568 XSLT30 cases fail on exactly this
   shape: `expected error FORX0002, got \"Quantifier '+' not allowed
   here\"`.

   Translating at the chokepoint rather than at eight raise sites is
   the same move as WITH-XPATH-ARITH-ERROR: the description stays,
   the code is added, and there is one place to keep honest.

   FORX0001 (bad FLAGS) is raised by PARSE-XPATH-FLAGS and must not be
   swallowed here — it is a different error about a different
   argument.

   THE DIALECT is REGEX-DIALECT's, bound around the compile, and is part
   of the memo key (RX1, 2026-10-13): the same pattern object asked under
   :3.1 and then under :4.0 is two questions, and `(?<n>a)' compiled for
   the second must never answer the first. heddle keys its own cache on
   the dialect from its regex40 branch on; on the heddle before it the
   tiers this engine asks for admit the same patterns, so its cache can
   serve one for the other only across a harness's 2.0 restriction.

   THE LANGUAGE VERSION is in the key too (RX2, 2026-10-13): the flags'
   meaning moves with it — `c' is a flag under 4.0 and err:FORX0001 under
   3.1 (PARSE-XPATH-FLAGS) — while on a heddle without a 4.0 tier both
   versions parse at one dialect. The flag c reaches heddle through
   REGEX-COMMENTS-ARGUMENTS.

   THE UNICODE VERSION is in the key too (U1, 2026-10-22): \\p{Lu}, \\d
   and \\w are the categories of TEXT:*UNICODE-VERSION*
   (src/text/heddle-unicode.lisp), so a pattern compiled under 5.2.0 is not
   the one a 15.1.0 run asked for."
  ;; Memo by IDENTITY of the pattern string, in front of the regex
  ;; module's EQUAL-keyed cache. The pattern of a `matches()` in a
  ;; compiled expression is the same literal object on every call, and
  ;; this function ran ~5-7% of a real transform hashing that string
  ;; and consing a flags plist to find the regex it found last time
  ;; (2026-08-18). Entries are (flags backend captures dialect version
  ;; . compiled), consed fresh and pushed, so a concurrent reader sees a
  ;; complete entry or none.
  (let* ((dialect (regex-dialect))
         (version cl-xml-vocabularies/coercion-kernel:*language-version*)
         (unicode text:*unicode-version*)
         (hit (find-if (lambda (e) (and (equal (car e) flags)
                                        (eq (cadr e) rx:*regex-backend*)
                                        (eq (caddr e) captures)
                                        (eq (cadddr e) dialect)
                                        (eq (nth 4 e) version)
                                        (equal (nth 5 e) unicode)))
                       (gethash pattern *compile-pattern-memo*))))
    (when hit (return-from compile-pattern (nthcdr 6 hit)))
    (let* ((opts (prog1 (parse-xpath-flags flags)
                   ;; the engine's own limits, before the library sees it (internal record of 2026-12-17)
                   (%refuse-past-regex-limits pattern flags)))
           (comments (regex-comments-arguments pattern opts))
           (compiled
             (handler-case
                 (let ((heddle:*regex-dialect* dialect))
                   (text:call-with-unicode-regex-cache
                    (lambda ()
                      (apply #'rx:compile-xpath-regex pattern
                             :case-insensitive (getf opts :case-insensitive)
                             :multiline (getf opts :multiline)
                             :single-line (getf opts :single-line)
                             :extended (getf opts :extended)
                             :quote (getf opts :quote)
                             :captures captures
                             comments))))
               ;; The run's Unicode version refused (its pack absent,
               ;; CXUP0001, or refused, CXUP0002; decision of 2026-12-09) is no
               ;; fault of the pattern: it passes through with its code.
               ((or text:unicode-version-refused text:unicode-pack-refused) (c)
                 (error c))
               (error (c)
                 ;; Anything ALREADY carrying a spec code passes through
                 ;; untouched — re-coding a coded error would be worse than
                 ;; leaving it uncoded. Checked by text rather than by
                 ;; condition type because this file loads before the eval
                 ;; package that defines the typed one.
                 (let ((text (princ-to-string c)))
                   (if (and (>= (length text) 4) (string= "err:" text :end2 4))
                       (error c)
                       (error "err:FORX0002 — invalid regular expression ~s: ~a"
                              pattern c)))))))
      (push (list* flags rx:*regex-backend* captures dialect version unicode compiled)
            (gethash pattern *compile-pattern-memo*))
      compiled)))

(defun %refuse-regex-step-limit (c)
  "The handler of WITH-REGEX-STEP-LIMIT-AS-XPDY0130: C, when it is
   heddle's REGEX-BACKTRACK-LIMIT-EXCEEDED, re-signalled as err:XPDY0130;
   any other condition declined."
  (let ((type (find-symbol "REGEX-BACKTRACK-LIMIT-EXCEEDED" "HEDDLE")))
    (when (and type (find-class type nil) (typep c type))
      (coded-error "err:XPDY0130 — regular expression search abandoned at an implementation limit: ~a" c))))

(defmacro with-regex-step-limit-as-xpdy0130 (&body body)
  "Run BODY, a regex search, with heddle's backtracking step limit
   answered as err:XPDY0130 rather than a Lisp condition. heddle's
   :native backtracker stops past heddle:*backtrack-step-limit* steps
   (PCRE2's default, 10,000,000) instead of running exponentially, and
   signals REGEX-BACKTRACK-LIMIT-EXCEEDED. Every pattern with a
   look-around runs there (HEDDLE:REGEX-ROUTING-INFO's :LOOKAROUND), as
   does every back-reference.

   The code is the one the language gives an implementation's own limit,
   in the same words in XPath 3.1 §2.3.1 and spec:xpath-40#id-kinds-of-errors “Kinds of Errors”: `limitations
   may exist on the maximum numbers or sizes of various objects. An error
   must be raised if such a limitation is exceeded [err:XPDY0130]'. It was
   err:FOER0000, F&O's `Unidentified error', from 2026-10-09 until RY2
   (2026-10-13), on the reading that no F&O code names a resource limit —
   true of F&O, and the host language names one.

   The condition is looked up BY NAME when one is signalled: a heddle
   without the step limit defines no such condition, and the macro is
   then inert. Every regex search in this file runs inside it; the XSLT
   and JSON callers reach the search through ANALYZE-STRING-SEGMENTS and
   XSL-ANALYZE-STRING-SEGMENTS."
  `(handler-bind ((error #'%refuse-regex-step-limit))
     ,@body))

;;; ===================================================================
;;; fn:matches
;;; ===================================================================

(defun fn:|matches| (input pattern &optional flags)
  "fn:matches($input as xs:string?, $pattern as xs:string, $flags?) => xs:boolean"
  (let ((input (to-xpath-string input)))
    (xt:xpath-bool (with-regex-step-limit-as-xpdy0130
                     (rx:xpath-regex-match-p (compile-pattern pattern flags :captures nil) input)))))

(defun regex-reads-octets-p (compiled)
  "True when heddle reads COMPILED's input as octets, in place or through
   its own scratch, and NIL when it would make a string of them first —
   heddle's own answer (HEDDLE:XPATH-REGEX-READS-OCTETS-P).

   Asked BY NAME, as %REFUSE-REGEX-STEP-LIMIT asks for heddle's
   condition: a heddle from before the function has no such symbol, and
   then nothing is known to read octets and every match is the string's."
  (let ((reads (load-time-value (find-symbol "XPATH-REGEX-READS-OCTETS-P" "HEDDLE"))))
    (and reads (fboundp reads) (funcall reads compiled))))

(defun matches-in-octets (node octets start end pattern &optional flags)
  "fn:matches for an $input that is NODE, unatomized, whose string value
   its document keeps as the UTF-8 octets OCTETS[START, END)
   (NAV:NODE-CONTENT-OCTETS). PATTERN and FLAGS are FN:|matches|'s, and
   so is every error. The evaluator's call door chooses between the two
   (EVAL-RESOLVED-CALL, eval.lisp).

   The regex reads the octets where it can (RX:XPATH-REGEX-MATCH-RANGE-P)
   and NODE's string where it cannot (REGEX-READS-OCTETS-P): heddle's
   backtracker, which a back-reference pattern takes, makes a string of
   the octets on every call, and over one 99 KB text node that was 534 us
   a call against 189 from the string the node keeps (2026-10-10)."
  (let ((compiled (compile-pattern pattern flags :captures nil)))
    (xt:xpath-bool
     (with-regex-step-limit-as-xpdy0130
       (if (regex-reads-octets-p compiled)
           (rx:xpath-regex-match-range-p compiled octets start end)
           (rx:xpath-regex-match-p compiled (cl-xml-vocabularies/dom:string-value node)))))))

;;; ===================================================================
;;; fn:replace
;;; ===================================================================

(defun fn:|replace| (input pattern &optional replacement flags)
  "fn:replace($input, $pattern, $replacement, $flags?) => xs:string

   Under a 4.0 host $replacement may also be empty — `(:default-on-empty:)
   := \"\"' — or a function item, which REPLACE-WITH-FUNCTION applies; the
   call door passes one through only under 4.0 (+FN-40-ARG-CONVENTIONS+),
   so a 3.1 host keeps 3.1's xs:string (afl-q4 Q4B, 2026-10-18)."
  (let ((input (to-xpath-string input))
        (opts (parse-xpath-flags flags))
        (replacement (if (null replacement) "" replacement)))
    ;; the pattern's and the flags' own errors first (FORX0002, FORX0001):
    ;; the zero-length test below swallows them
    (compile-pattern pattern flags)
    (let ((zero-length (zero-length-matching-regex-p pattern flags)))
      ;; F&O 3.1 §5.6.4: "An error is raised [err:FORX0003] if the pattern
      ;; matches a zero-length string, that is, if fn:matches(\"\", $pattern,
      ;; $flags) returns true." Not asked until 2026-09-24 — `replace('b',
      ;; 'a*', 'x')` answered "xbx" (SaxonJ-HE 13.0: FORX0003). Found by the
      ;; Rust tier's regex step, which asked it. spec:fn-40#func-replace “fn:replace” permits it
      ;; (REGEX-RULES-40-P; RX2, 2026-10-13).
      (when (and zero-length (not (regex-rules-40-p)))
        (error "err:FORX0003 — pattern ~s matches a zero-length string" pattern))
      (when (function-item-p replacement)
        (return-from fn:|replace|
          (replace-with-function input pattern replacement flags)))
      ;; A pattern that matches empty at some positions only (`\b',
      ;; `(?=,)', `a*(?=x)') stays on heddle's REPLACE-ALL: its scan keeps
      ;; those matches, and on every RY3 cell it answers spec:fn-40#func-replace “fn:replace”'s
      ;; disjoint matching segments exactly (`|In| |the| …', `[aaa][]x';
      ;; RY3, 2026-10-13).
      (if (or zero-length (getf opts :quote)
              (and (regex-rules-40-p) (search "$<" replacement)))
          (replace-disjoint-segments input pattern replacement flags)
          ;; Normal: replacement with $N substitution, heddle's own
          (with-regex-step-limit-as-xpdy0130
            (rx:xpath-regex-replace-all (compile-pattern pattern flags) input replacement))))))

(defun replace-disjoint-segments (input pattern replacement flags)
  "fn:replace as spec:fn-40#func-replace “fn:replace” states it: `The function returns the
   xs:string that is obtained by replacing each of the disjoint matching
   segments of $value with the corresponding value of R' — R REPLACEMENT
   itself under the q flag, else REPLACEMENT's parts (REPLACEMENT-PARTS)
   applied to the segment's match. The segments are XSL-ANALYZE-STRING-
   SEGMENTS', which keep a zero-length one (spec:fn-40#id-regex-processing-model “Processing model for regular expressions”: `the two
   segments are not considered to be overlapping'); for a pattern that
   matches no zero-length string they are heddle's scan, and the answer
   is 3.1's. The q flag's literal replacement took this road before RX2
   too, through a loop of its own (2026-10-13)."
  (let* ((quote (getf (parse-xpath-flags flags) :quote))
         (parts (unless quote (replacement-parts replacement pattern flags))))
    (with-output-to-string (out)
      (loop for (kind text match) in (xsl-analyze-string-segments input pattern flags)
            do (write-string (cond ((eq kind :non-match) text)
                                   (quote replacement)
                                   (t (heddle:apply-replacement parts input match)))
                             out)))))

(defun replace-with-function (input pattern f flags)
  "fn:replace with a function item F as $replacement, spec:fn-40#func-replace “fn:replace”: `If
   $replacement is a function item F, then R is obtained by calling F, and
   then applying the function fn:string to the result. The first argument,
   $match, is the string to be replaced, provided as xs:untypedAtomic. The
   second argument, $groups, provides the captured groups as a map' —
   keyed and filtered as fn:matching-segments keys them
   (%CAPTURED-GROUPS-MAP), each value `the string value of the group,
   supplied as xs:untypedAtomic'. This rule comes first, so a q flag does
   not change it. F is declared `fn($match, $groups) as item()?': a
   function of lower arity — `upper-case#1', a focus function `fn { . }',
   a map — is coerced to it (COERCE-TO-XPATH-CALLBACK, `the $groups
   argument does not need to be declared if it is not used'), and a result
   of more than one item is err:XPTY0004. The segments are XSL-ANALYZE-
   STRING-SEGMENTS', the disjoint matching segments the string rules
   replace too (REPLACE-DISJOINT-SEGMENTS). Added 2026-10-18 (afl-q4 Q4B):
   until then a function item reached the 3.1 xs:string conversion at the
   call door, err:FOTY0013."
  (let ((call (coerce-to-xpath-callback f 2))
        (names (regex-group-names pattern flags)))
    (flet ((untyped (s) (xt:make-typed-value :type :untypedatomic :value s)))
      (with-output-to-string (out)
        (loop for (kind text match) in (xsl-analyze-string-segments input pattern flags)
              do (write-string
                  (if (eq kind :non-match)
                      text
                      (let* ((r (funcall call (untyped text)
                                         (%captured-groups-map
                                          input match names
                                          (lambda (value start nr name)
                                            (declare (ignore start nr name))
                                            (untyped value)))))
                             (item (cond ((and (consp r) (cdr r))
                                          (coded-error "err:XPTY0004 — fn:replace: the replacement function returned ~d items, not item()?"
                                                 (length r)))
                                         ((consp r) (car r))
                                         (t r))))
                        (if (null item) "" (fn:|string| item))))
                  out))))))

;;; ===================================================================
;;; fn:tokenize
;;; ===================================================================

(defun fn:|tokenize| (input &optional (pattern nil pattern-supplied-p) flags)
  "fn:tokenize($input, $pattern?, $flags?) => xs:string*

   spec:fn-40#func-tokenize “fn:tokenize” (afl-fl C5, 2026-10-12): `$pattern as xs:string? := ()'
   — `calling fn:tokenize($value) or fn:tokenize($value, ()) is equivalent'
   and `The $flags argument is ignored': an EMPTY $pattern is the
   one-argument form. Reached with () only under a 4.0 host; 3.1's
   declared xs:string refuses it at the call door (XPTY0004)."
  (let ((input (to-xpath-string input)))
    (when (string= input "") (return-from fn:|tokenize| nil))
    (if (or (not pattern-supplied-p) (null pattern))
        ;; 1-arg: split by XML whitespace, strip empties
        (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) input)))
          (when (string= trimmed "") (return-from fn:|tokenize| nil))
          (rx:xpath-regex-split (rx:compile-xpath-regex "[ \\t\\n\\r]+") trimmed))
        ;; 2/3-arg: split by pattern. A pattern that matches the empty
        ;; string cannot partition anything — F&O §5.6.6 makes that
        ;; err:FORX0003 rather than an answer. ZERO-LENGTH-MATCHING-
        ;; REGEX-P was written for exactly this and had no caller, so
        ;; the check existed and never ran. spec:fn-40#func-tokenize “fn:tokenize” permits such a
        ;; pattern (REGEX-RULES-40-P; RX2, 2026-10-13). Under 4.0 every
        ;; pattern takes spec:fn-40#func-tokenize “fn:tokenize”'s M0/M1/M2: `\b' matches no empty
        ;; string and splits `the end' into (the, \" \", end), where heddle's
        ;; split — 3.1's rule — refuses it (RY3, 2026-10-13).
        (cond ((regex-rules-40-p) (tokenize-disjoint-segments input pattern flags))
              ((not (zero-length-matching-regex-p pattern flags))
               (with-regex-step-limit-as-xpdy0130
                 (rx:xpath-regex-split (compile-pattern pattern flags :captures nil) input)))
              (t (error "err:FORX0003 — pattern ~s matches a zero-length string" pattern))))))

(defun tokenize-disjoint-segments (input pattern flags)
  "fn:tokenize as spec:fn-40#func-tokenize “fn:tokenize” states it, for a pattern that may match
   the zero-length string: `Let M0 be the sequence of disjoint matching
   segments' (XSL-ANALYZE-STRING-SEGMENTS'); `Unless the first segment in
   M0 is zero-length and starts at the first character position of $value,
   prepend a zero-length segment that starts at the start of $value' (M1);
   `Unless the last segment in M1 is zero-length and starts at the last
   character position of $value …, append a zero-length segment that
   starts at the last character position' (M2); and for each adjacent pair
   in M2, `the substring of $value containing all characters that follow
   Sn and that precede Sn+1'. So tokenize(\"abba\", \".?\") is five
   zero-length strings and tokenize(\"California\", \"\") its characters
   (RX2, 2026-10-13). INPUT is not empty: fn:tokenize answers that first."
  (let* ((len (length input))
         (segments (loop for (kind nil match) in (xsl-analyze-string-segments input pattern flags)
                         when (eq kind :match)
                           collect (cons (heddle:match-result-start match)
                                         (heddle:match-result-end match)))))
    (unless (and segments (equal (first segments) '(0 . 0)))
      (push (cons 0 0) segments))
    (unless (equal (car (last segments)) (cons len len))
      (setf segments (append segments (list (cons len len)))))
    (loop for (before after) on segments
          while after
          collect (subseq input (cdr before) (car after)))))

;;; ===================================================================
;;; Shared string segmentation (gap-41)
;;; ===================================================================
;;;
;;; "Alternate the non-matching text and the matches across an input"
;;; is ONE concept with TWO consumers: xsl:analyze-string (which runs
;;; a template body per segment) and fn:analyze-string (which builds
;;; result elements). Derived once here so the two cannot drift —
;;; the derivation-clone discipline applied before the clone exists
;;; rather than after the gate finds it.

(defun analyze-string-segments (input regex &optional flags)
  "Segment INPUT by REGEX into an ordered list of
     (:non-match text) | (:match text match-object)
   covering the input exactly, in order, from heddle's one-pass scan.
   Zero-length matches are skipped (they cannot partition a string) —
   F&O 3.1 §5.6.6 raises FORX0003 for a regex matching the empty string,
   which callers detect via ZERO-LENGTH-MATCHING-REGEX-P.

   The second value is true when a zero-length match WAS skipped. Under
   F&O 3.1 none can be: every zero-width construct of its syntax (^ and
   $) holds at position 0 of \"\", so a regex that matches no empty string
   matches none anywhere. F&O 4.0's assertions break that — `\\b', `(?=,)'
   and `a*(?=x)' match no empty string and match empty at some positions
   — and XSL-ANALYZE-STRING-SEGMENTS then takes the segments from its own
   loop instead (RY2, 2026-10-13)."
  (let* ((compiled (compile-pattern regex flags))
         (matches (with-regex-step-limit-as-xpdy0130
                    (heddle:xpath-regex-scan-all compiled input)))
         (pos 0)
         (len (length input))
         (skipped nil)
         (out nil))
    (dolist (m matches)
      (let ((ms (heddle:match-result-start m))
            (me (heddle:match-result-end m)))
        (if (> me ms)
            (progn
              (when (< pos ms)
                (push (list :non-match (subseq input pos ms)) out))
              (push (list :match (subseq input ms me) m) out)
              (setf pos me))
            (setf skipped t))))
    (when (< pos len)
      (push (list :non-match (subseq input pos len)) out))
    (values (nreverse out) skipped)))

(defun xsl-analyze-string-segments (input regex &optional flags)
  "xsl:analyze-string's segmentation — XSLT 3.0 §17.1's algorithm, step
   for step, as (:non-match text) | (:match text match-object) in order.
   At the current position a match (the leftmost from there, which is the
   first position that matches) ends the pending non-matching substring
   and is itself a matching substring — a zero-length one too: \"a
   matching substring may be zero-length\". After a zero-length match the
   next character joins the non-matching substring; at the end of the
   input the matcher is still asked once. So `a*' over `baaac' is
   [] (b) [aaa] [] (c) [], SaxonJ-HE 13.0's answer.

   ANALYZE-STRING-SEGMENTS, which the instruction used until 2026-09-24,
   SKIPS zero-length matches — right for fn:analyze-string, which refuses
   such a regex (FORX0003) before it segments, and wrong here, where XSLT
   3.0 allows one. Found by the Rust tier's regex step (probes a03, a25).
   XPATH-REGEX-SCAN from a START sees the whole input, so `^' under the m
   flag still sees the character before the current position."
  ;; ONLY a regex that matches the zero-length string can produce a
  ;; zero-length match anywhere: every anchor XPath has (^ and $, with or
  ;; without m) holds at position 0 of \"\", so an empty match at any
  ;; position of any input is one at 0 of \"\" too. Every other regex takes
  ;; the one-pass scan, whose non-overlapping leftmost matches ARE XSLT 3.0 §17.1 @leftmost-partition's
  ;; partition. The position-by-position loop below asks the backend once
  ;; per match, which through the PCRE2 adapter re-encodes the whole input
  ;; each time: result-document-1501 went from 0.1 s to the ratchet's 20 s
  ;; timeout before this guard (2026-09-24).
  ;;
  ;; F&O 4.0's assertions (\b, the look-arounds) match empty at SOME
  ;; positions of a regex that matches no empty string, so the one-pass
  ;; scan is the answer only when it met no zero-length match; when it
  ;; did, the loop below gives spec:fn-40#id-regex-processing-model “Processing model for regular expressions”'s disjoint matching segments
  ;; — `a*(?=x)' on `aaax' is [aaa] [] (x), two matches, `one at position
  ;; 1 and the other at position 4' (RY2, 2026-10-13). Under 3.1 the scan
  ;; never meets one (ANALYZE-STRING-SEGMENTS' second value).
  (unless (zero-length-matching-regex-p regex flags)
    (multiple-value-bind (segments skipped) (analyze-string-segments input regex flags)
      (unless skipped
        (return-from xsl-analyze-string-segments segments))))
  (let* ((compiled (compile-pattern regex flags))
         (len (length input))
         (pending 0)
         (pos 0)
         (out nil))
    (loop
      (let ((m (with-regex-step-limit-as-xpdy0130
                 (heddle:xpath-regex-scan compiled input :start pos))))
        (when (null m)
          (when (< pending len)
            (push (list :non-match (subseq input pending len)) out))
          (return))
        (let ((ms (heddle:match-result-start m))
              (me (heddle:match-result-end m)))
          (when (< pending ms)
            (push (list :non-match (subseq input pending ms)) out))
          (push (list :match (subseq input ms me) m) out)
          (cond ((> me ms) (setf pos me pending me))
                ((= me len) (return))
                (t (setf pending me pos (1+ me)))))))
    (nreverse out)))

(defun zero-length-matching-regex-p (regex &optional flags)
  "True when REGEX matches a zero-length string — err:FORX0003 for
   fn:replace / fn:analyze-string / fn:tokenize under F&O 3.1, and under
   F&O 4.0 (REGEX-RULES-40-P) the sign that the disjoint matching segments
   may include zero-length ones (RX2, 2026-10-13).

   Asks SCAN-ALL, not MATCH-P: for the pattern x* against the empty
   string, scan-all correctly reports a zero-length match at (0 . 0)
   while match-p answers NIL. That disagreement is a real defect in
   match-p — a zero-length match IS a match, so fn:matches of the
   empty string against x* should be true — LEDGERED for the regex
   cluster rather than fixed here, because changing it moves
   fn:matches semantics and wants its own measured pass."
  (handler-case
      (and (heddle:xpath-regex-scan-all
             (compile-pattern regex flags :captures nil) "")
           t)
    (error () nil)))
