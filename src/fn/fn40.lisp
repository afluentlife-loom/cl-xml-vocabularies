;;;; fn40.lisp — the F&O 4.0 fn: functions, first slice.
;;;;
;;;; WHY A SEPARATE FILE. These functions do not exist for a 3.1 host:
;;;; `fn:foot(...)` in a 3.1 expression is XPST0017, and the gate that
;;;; makes it so lives in ENV-RESOLVE-FUNCTION, keyed on a name set
;;;; DERIVED from the two signature tables. Keeping the definitions
;;;; together means the set and the definitions can be compared by
;;;; eye as well as by the derivation — and the derivation is what the
;;;; suite actually checks.
;;;;
;;;; THE SLICE IS MECHANICAL, NOT CHOSEN. A 4.0 function is
;;;; type-system-free when every type it declares, return and argument
;;;; alike, already occurs in the 3.1 table; 48 of the 105 new names
;;;; qualify. These are the ones of those 48 that need no Unicode
;;;; segmentation, no I/O, no timezone database and no collation —
;;;; sequence algebra and four hyperbolic functions.
;;;;
;;;; THE afl-f4 QUEUE (2026-10-11) adds the pure-value functions the gap
;;;; report counted as the largest cause of non-passing QT4 cases, grouped
;;;; as its items F1-F6. F1, fn:graphemes / fn:char / fn:characters, is the
;;;; first to need data: UAX #29 properties and HTML's character reference
;;;; names, generated into fn40-unicode-tables.lisp.

(in-package #:cl-xml-vocabularies/fn)

(defun %items-of (seq)
  "SEQ as a flat list of ITEMS, under `item()*` — where an ARRAY and a
   MAP are each ONE item. F&O 4.0 states the distinction in fn:trunk's own
   examples — `trunk([1, 2, 3])` is `()`, because the array is a single
   item and a one-item sequence has no trunk.

   This was a second door, written because AS-XPATH-SEQUENCE's arm for a
   Lisp vector handed back an array as its members. That arm was the defect
   (gap report lead L5, 2026-10-08) and is gone, so this is now
   AS-XPATH-SEQUENCE itself, the one owner of the judgment."
  (as-xpath-sequence seq))

(defun %slice-integer (v)
  "One of fn:slice's three positional arguments as a CL integer, or
   NIL when it was not supplied.

   NIL AND ZERO ARE THE SAME ARGUMENT HERE, which is a fact about the
   signature rather than a convenience: F&O 4.0 declares all three as
   `xs:integer? (:default-on-empty:) := 0', so an omitted argument and
   an empty-sequence argument both mean 0, and 0 is the value the
   rules dispatch on. The caller therefore never has to distinguish
   `slice($in)` from `slice($in, ())`."
  (let ((v (xt:unwrap v)))
    (cond ((null v) nil)
          ((integerp v) v)
          ((numberp v) (round v))
          (t nil))))

(defun %slice-start (start step n)
  "F&O 4.0 fn:slice's $S: the FIRST of the REC's four conditions that
   applies. Zero means `the natural beginning', which depends on the
   direction — the end of the sequence when the step is negative."
  (cond ((and (zerop start) (minusp step)) n)
        ((zerop start) 1)
        ((minusp start) (+ n start 1))
        (t start)))

(defun %slice-end (end step n)
  "F&O 4.0 fn:slice's $E, the mirror of %SLICE-START: zero means `the
   natural end', which is position 1 when the step is negative."
  (cond ((and (zerop end) (minusp step)) 1)
        ((zerop end) n)
        ((minusp end) (+ n end 1))
        (t end)))

(defun %slice-step (step s e)
  "F&O 4.0 fn:slice's $STEP: an explicit step stands; zero resolves to
   +1 or -1 according to whether $E has already passed $S. That is why
   `slice($in, 4, 3)` runs BACKWARDS without anyone writing a step."
  (if (zerop step) (if (>= e s) 1 -1) step))

(defun xpath-slice (items start end step)
  "The positional algebra of F&O 4.0 fn:slice, over a flat list.

   EXPORTED BECAUSE ARRAY:SLICE IS DEFINED AS THIS FUNCTION. The REC
   writes array:slice's formal equivalent as
   `$array => array:members() => slice(...) => array:of-members()' —
   the array function IS the sequence function with a conversion on
   each end — so a second implementation in the array package would be
   a second place the rules live.

   THREE RESOLVERS AND A RECURSION, which is the REC's own structure:
   $S, $E and $STEP each resolve independently (%SLICE-START,
   %SLICE-END, %SLICE-STEP), and a negative $STEP is DEFINED BY
   RECURSION on the reversed sequence with all three negated. The
   recursion is written as recursion because it is one rule, not two;
   a hand-unrolled backwards walk would be a second one.

   The resolvers are separate functions because the cc ratchet said
   so: as one body this was 21, inside the complexity band, and the
   three conditionals are exactly the three the REC states as three."
  (let ((n (length items)))
    (when (plusp n)
      (let* ((start (or start 0))
             (end (or end 0))
             (step (or step 0))
             (s (%slice-start start step n))
             (e (%slice-end end step n))
             (st (%slice-step step s e)))
        (if (minusp st)
            (xpath-slice (cl:reverse items) (- s) (- e) (- st))
            (loop for item in items
                  for pos from 1
                  when (and (>= pos s) (<= pos e) (zerop (mod (- pos s) st)))
                    collect item))))))


;;; --- the functions ---------------------------------------------------

(defun fn:|identity| (input)
  "fn:identity($input as item()*) => item()*  (spec:fn-40#func-identity “fn:identity”)

   Returns $input. The REC's point is the identity of NODES, not just
   of values: `parse-xml('<a/>') ! (identity(/) is /)` is true, so the
   argument must be returned rather than rebuilt — which is why there
   is no coercion here at all."
  input)

(defun fn:|void| (&optional input)
  "fn:void($input as item()* := ()) => empty-sequence()  (spec:fn-40#func-void “fn:void”)

   Absorbs the argument and returns the empty sequence. The REC leaves
   it implementation-dependent whether the argument is evaluated; this
   engine's call door has already evaluated it by the time control
   arrives here, so it is evaluated and discarded."
  (declare (ignore input))
  nil)

(defun fn:|foot| (input)
  "fn:foot($input as item()*) => item()?  (spec:fn-40#func-foot “fn:foot”)

   The last item: the value of `$input[last()]`. The empty sequence
   for an empty input, and — because an array is ONE item — the array
   itself for `foot([1, 2, 3])`."
  (car (last (%items-of input))))

(defun fn:|trunk| (input)
  "fn:trunk($input as item()*) => item()*  (spec:fn-40#func-trunk “fn:trunk”)

   All items but the last, in order. Empty for an empty input AND for
   a one-item input, which is why `trunk([1, 2, 3])` is `()` — the REC
   states that example precisely because the array is a single item."
  (butlast (%items-of input)))

(defun fn:|items-at| (input at)
  "fn:items-at($input as item()*, $at as xs:integer*) => item()*
   (spec:fn-40#func-items-at “fn:items-at”)

   The items at the positions in $at, IN THE ORDER $at GIVES — not in
   input order: `items-at(11 to 20, (7, 3))` is `17, 13`. Duplicates
   in $at duplicate in the result; no de-duplication occurs.

   An index outside 1..count is IGNORED rather than an error, which
   the REC states in as many words. That is the one place this differs
   from the array functions' bounds discipline, and it differs because
   the specification does.

   The input is indexed through a VECTOR rather than NTH: $at may be
   long, and NTH inside the loop would make a linear function
   quadratic in a way no cell would notice."
  (let* ((items (coerce (%items-of input) 'simple-vector))
         (n (length items)))
    (loop for raw in (%items-of at)
          for i = (%slice-integer raw)
          when (and i (<= 1 i n))
            collect (svref items (1- i)))))

(defun fn:|replicate| (input count)
  "fn:replicate($input as item()*, $count as xs:nonNegativeInteger)
   => item()*  (spec:fn-40#func-replicate “fn:replicate”)

   $count copies of $input, concatenated. NODES ARE NOT COPIED: the
   result holds repeated references to the same node, which is why the
   REC's own note observes that `count(replicate(/, 6) | ())` is 1.

   A negative $count is a TYPE error and not a bounds error — the
   parameter is declared xs:nonNegativeInteger, so the refusal belongs
   to the declaration."
  (let ((items (%items-of input))
        (n (%slice-integer count)))
    (unless (and n (not (minusp n)))
      (coded-error "err:XPTY0004 — fn:replicate: $count is xs:nonNegativeInteger, got ~S"
             count))
    (loop repeat n nconc (copy-list items))))

(defun fn:|insert-separator| (input separator)
  "fn:insert-separator($input as item()*, $separator as item()*)
   => item()*  (spec:fn-40#func-insert-separator “fn:insert-separator”)

   $separator between adjacent items of $input. The input is returned
   UNCHANGED when $separator is empty or when $input holds fewer than
   two items — both conditions stated by the REC, and the second is
   why a one-item input never acquires a trailing separator.

   $separator is itself a SEQUENCE, so the whole of it goes into each
   gap: `insert-separator(1 to 3, (\"a\", \"b\"))` yields five gaps'
   worth of items, not three."
  (let ((items (%items-of input))
        (sep (%items-of separator)))
    (if (or (null sep) (null (cdr items)))
        items
        (let ((out '()))
          (loop for item in items
                for first = t then nil
                do (unless first (dolist (x sep) (push x out)))
                   (push item out))
          (nreverse out)))))

(defun fn:|slice| (input &optional start end step)
  "fn:slice($input as item()*, $start as xs:integer? := 0,
            $end as xs:integer? := 0, $step as xs:integer? := 0)
   => item()*  (spec:fn-40#func-slice “fn:slice”)

   Positional selection with Python-like negative indices and a step,
   but 1-based and with an INCLUSIVE end, so that for positive
   $start < $end it agrees with `$in[position() = $start to $end]`.
   The rules themselves are in XPATH-SLICE, which array:slice shares."
  (xpath-slice (%items-of input)
               (%slice-integer start)
               (%slice-integer end)
               (%slice-integer step)))

(defun fn:|is-NaN| (value)
  "fn:is-NaN($value as xs:anyAtomicType) => xs:boolean  (spec:fn-40#func-is-NaN “fn:is-NaN”)

   True only for the xs:float or xs:double value NaN. FALSE for the
   STRING \"NaN\", which is the whole reason the function exists: the
   REC pairs `is-NaN(\"NaN\")` => false with
   `is-NaN(number(\"twenty-three\"))` => true in its examples.

   The value is unwrapped first so that a NaN carried inside a typed
   value answers the same as a bare one; XN:NAN-P is total, and
   answers NIL for a string and for an integer.

   VALUE arrives atomized (the :anyatomic* convention), so an array is the
   sequence of its atomized members: `is-NaN([number('NaN')])' is true, as
   its one item is NaN (spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”: `J is atomized'), and more than
   one item is the coercion's XPTY0004 for `xs:anyAtomicType' (internal record of 2026-10-26
   S13, 2026-10-08)."
  (let* ((items (if (listp value) value (list value)))
         (v (if (= (length items) 1)
                (xt:unwrap (first items))
                (coded-error "err:XPTY0004 — fn:is-NaN: $value must be exactly one atomic item, got ~D"
                       (length items)))))
    (xt:xpath-bool (and (xn:nan-p v) t))))

(defun %range-class (table code stride)
  "The class CODE has in TABLE, a flat sorted simple-vector of START END
   CLASS triples (STRIDE 3) or START END pairs (STRIDE 2, a boolean
   property, answering T); NIL when CODE is in no range. A binary search:
   the tables in fn40-unicode-tables.lisp are generated sorted and
   disjoint."
  (let ((lo 0)
        (hi (1- (floor (length table) stride))))
    (loop while (<= lo hi)
          do (let* ((mid (floor (+ lo hi) 2))
                    (base (* mid stride)))
               (cond ((< code (svref table base)) (setf hi (1- mid)))
                     ((> code (svref table (1+ base))) (setf lo (1+ mid)))
                     (t (return (if (= stride 3) (svref table (+ base 2)) t))))))))

(defun %grapheme-joins-p (prev cur pict-p ri-run pict-state incb-state incb)
  "Does UAX #29 (Unicode 15.1.0) put NO extended grapheme cluster boundary
   between a character of Grapheme_Cluster_Break PREV and one of CUR?
   F&O 4.0 fn:graphemes: `Each string in the sequence contains one or more
   characters that collectively constitute a single extended grapheme
   cluster, as defined by [UAX #29]'.

   The rules in the annex's order, the first that applies deciding. Three
   look further back than one character, and arrive as the state the
   caller carries: RI-RUN, the length of the run of Regional_Indicators
   ending at PREV (GB12/GB13 pair them); PICT-STATE, :ZWJ when the text so
   far ends Extended_Pictographic Extend* ZWJ (GB11, with PICT-P whether
   CUR is Extended_Pictographic); INCB-STATE, :LINKED when it ends
   InCB=Consonant [Extend Linker]* Linker [Extend Linker]* (GB9c, with
   INCB CUR's Indic_Conjunct_Break). GB9c is new in 15.1, and is the rule
   SBCL's own sb-unicode:graphemes lacks — which is why this is not that
   (the draft's last fn:graphemes example is one cluster under GB9c and
   two without it). Anything no rule joins is a boundary (GB999)."
  (cond ((and (eq prev :cr) (eq cur :lf)) t)                     ; GB3
        ((member prev '(:control :cr :lf)) nil)                   ; GB4
        ((member cur '(:control :cr :lf)) nil)                    ; GB5
        ((and (eq prev :l) (member cur '(:l :v :lv :lvt))) t)     ; GB6
        ((and (member prev '(:lv :v)) (member cur '(:v :t))) t)   ; GB7
        ((and (member prev '(:lvt :t)) (eq cur :t)) t)            ; GB8
        ((member cur '(:extend :zwj :spacingmark)) t)             ; GB9, GB9a
        ((eq prev :prepend) t)                                    ; GB9b
        ((and (eq incb-state :linked) (eq incb :consonant)) t)    ; GB9c
        ((and (eq pict-state :zwj) pict-p) t)                     ; GB11
        ((and (eq prev :regional-indicator) (eq cur :regional-indicator))
         (oddp ri-run))))

(defun %grapheme-next-states (gcb pict-p incb pict-state incb-state)
  "The GB11 and GB9c states after a character of Grapheme_Cluster_Break
   GCB, Extended_Pictographic PICT-P and Indic_Conjunct_Break INCB, given
   the states before it — see %GRAPHEME-JOINS-P for what each state means.
   Two values: the new PICT-STATE and the new INCB-STATE."
  (values (cond (pict-p :pict)
                ((and (eq gcb :extend) (eq pict-state :pict)) :pict)
                ((and (eq gcb :zwj) (eq pict-state :pict)) :zwj)
                (t nil))
          (case incb
            (:consonant :consonant)
            (:linker (and (member incb-state '(:consonant :linked)) :linked))
            (:extend incb-state)
            (t nil))))

(defun fn:|graphemes| (value)
  "fn:graphemes($value as xs:string?) => xs:string*  spec:fn-40#func-graphemes (implements)

   VALUE split into its extended grapheme clusters, UAX #29 — the rules in
   %GRAPHEME-JOINS-P over the Unicode 15.1.0 properties in
   fn40-unicode-tables.lisp. The annex version is implementation-defined
   (F&O 4.0's bibliography); 15.1.0 is the version the QT4 fn-graphemes set
   was generated from. A zero-length string or the empty sequence gives the
   empty sequence."
  (let ((s (if value (to-xpath-string value) "")))
    (unless (zerop (length s))
      (let ((out '()) (start 0)
            (prev nil) (ri-run 0) (pict-state nil) (incb-state nil))
        (dotimes (i (length s))
          (let* ((code (char-code (char s i)))
                 (gcb (or (%range-class +grapheme-cluster-break-ranges+ code 3) :other))
                 (pict-p (%range-class +extended-pictographic-ranges+ code 2))
                 (incb (%range-class +indic-conjunct-break-ranges+ code 3)))
            (when (and prev (not (%grapheme-joins-p prev gcb pict-p ri-run
                                                    pict-state incb-state incb)))
              (push (subseq s start i) out)
              (setf start i))
            (setf ri-run (if (eq gcb :regional-indicator) (1+ ri-run) 0)
                  prev gcb)
            (multiple-value-setq (pict-state incb-state)
              (%grapheme-next-states gcb pict-p incb pict-state incb-state))))
        (push (subseq s start) out)
        (nreverse out)))))

(defun fn:|characters| (value)
  "fn:characters($value as xs:string?) => xs:string*  spec:fn-40#func-characters (implements)

   One single-character string per character of VALUE; the empty sequence
   for a zero-length string or the empty sequence. The draft's formal
   equivalent is `string-to-codepoints($value) ! codepoints-to-string(.)',
   which is this without the round trip through integers."
  (when value
    (map 'list #'string (to-xpath-string value))))

(defparameter +html5-reference-strings+
  (let ((h (make-hash-table :test #'equal)))
    ;; the table lives in the DOM layer since 2026-10-15: the XML reader,
    ;; below fn, resolves undeclared references from it too
    (loop for (name . codes) in cl-xml-vocabularies/dom:+html5-character-references+
          do (setf (gethash name h) (map 'string #'code-char codes)))
    h)
  "+HTML5-CHARACTER-REFERENCES+ as an EQUAL hash table, name -> the string
   it names: built once at load, because fn:char's corpus case char-001 asks
   all 2125 names in one query.")

(defun fn:|char| (value)
  "fn:char($value as (xs:string | xs:integer)) => xs:string
   spec:fn-40#func-char (implements)

   The character, or glyph, VALUE identifies — one of the draft's three
   forms:
     an integer, a Unicode codepoint, which must be a permitted character
       (PERMITTED-CODEPOINT-P, the repertoire fn:codepoints-to-string
       accepts);
     an HTML5 character reference name, without & and ;, case-sensitive —
       the WHATWG table in fn40-unicode-tables.lisp; a name may stand for
       several codepoints (`NotEqualTilde' is U+2242 U+0338);
     one of the five backslash escapes \\n \\r \\t \\b \\f, which the draft
       enumerates by codepoint and so admits as they are.
   Anything else is err:FOCH0005 (`$value is not a valid representation of
   a permitted character or sequence of permitted characters').

   A zero or negative integer is that error too, err:FOCH0005, since the
   draft of 28 October 2026 widened the declared type to xs:integer: `This
   includes the case where $value is an integer that is zero or negative'
   (spec:fn-40#func-char “fn:char”). Under the draft of 13 October it was
   xs:positiveInteger and so XPTY0004, which QT4 char-305/306 still expect
   (booked; internal record of 2026-11-04 S3)."
  (let ((v (xt:unwrap value)))
    (cond ((integerp v)
           (if (permitted-codepoint-p v)
               (string (code-char v))
               (error "err:FOCH0005 — fn:char: ~D is not a permitted character" v)))
          ((stringp v)
           (let ((escape (assoc v '(("\\n" . 10) ("\\r" . 13) ("\\t" . 9)
                                    ("\\b" . 8) ("\\f" . 12))
                                :test #'string=)))
             (cond (escape (string (code-char (cdr escape))))
                   ((gethash v +html5-reference-strings+))
                   (t (error "err:FOCH0005 — fn:char: ~S is not a character reference name" v)))))
          (t (coded-error "err:XPTY0004 — fn:char: $value is (xs:string | xs:integer), got ~S"
                    value)))))

(defun %predicate-or (f arity default)
  "A 4.0 `as xs:boolean?' callback of ARITY parameters as a CL predicate
   (COERCE-TO-XPATH-CALLBACK, the one owner of the shape), or DEFAULT when
   F is the empty sequence. Every such parameter that is optional is
   declared `(:default-on-empty:)', so an omitted argument and an explicit
   () are one case: fn:every's and fn:some's fn:boolean#1 (and the
   retired fn:subsequence-where's true#0 / false#0, internal record of 2026-11-11)."
  (if (null f) default (coerce-to-xpath-callback f arity :boolean?)))

(defun fn:|index-where| (input predicate)
  "fn:index-where($input as item()*,
                  $predicate as fn($item as item(), $pos as xs:integer) as xs:boolean?)
   => xs:integer*  (spec:fn-40#func-index-where “fn:index-where”)

   The 1-based positions of the items for which $predicate is true, in
   ascending order; () from the predicate is false."
  (let ((p (coerce-to-xpath-callback predicate 2 :boolean?)))
    (loop for item in (%items-of input)
          for pos from 1
          when (funcall p item pos) collect pos)))

(defun fn:|take-while| (input predicate)
  "fn:take-while($input as item()*,
                 $predicate as fn($item as item(), $pos as xs:integer) as xs:boolean?)
   => item()*  (spec:fn-40#func-take-while “fn:take-while”)

   The items before the first for which $predicate($item, $pos) is false
   or (); all of $input when every item satisfies it. The predicate is
   not called past the first failure — the formal equivalent is a
   `for … while' clause."
  (let ((p (coerce-to-xpath-callback predicate 2 :boolean?)))
    (loop for item in (%items-of input)
          for pos from 1
          while (funcall p item pos)
          collect item)))

(defun fn:|drop-while| (input predicate)
  "fn:drop-while($input as item()*,
                 $predicate as fn($item as item(), $pos as xs:integer) as xs:boolean?)
   => item()*  (spec:fn-40#func-drop-while “fn:drop-while”, the draft of 13 October 2026)

   `The function ignores all items in $input prior to the first one for
   which $predicate($item, $pos) returns the value false or (), and
   returns that item and all following items.' () when every item
   satisfies it. The complement of fn:take-while: `(take-while($input,
   $predicate), drop-while($input, $predicate)) is $input'. As there, the
   predicate is not called past the first failure."
  (let ((p (coerce-to-xpath-callback predicate 2 :boolean?)))
    (loop for tail on (%items-of input)
          for pos from 1
          unless (funcall p (car tail) pos) return (copy-list tail))))

(defun fn:|do-until| (input action predicate)
  "fn:do-until($input as item()*,
               $action as fn($input as item()*, $pos as xs:integer) as item()*,
               $predicate as fn($input as item()*, $pos as xs:integer) as xs:boolean?)
   => item()*  (spec:fn-40#func-do-until “fn:do-until”)

   $pos starts at 1; $action($input, $pos) becomes the new $input; if
   $predicate($input, $pos) is then true that value is the result,
   otherwise again with $pos + 1. The draft states it as tail recursion;
   it is written as the loop that recursion is, so a long iteration
   costs no stack."
  (let ((act (coerce-to-xpath-callback action 2))
        (p (coerce-to-xpath-callback predicate 2 :boolean?)))
    (loop for pos from 1
          do (setf input (funcall act input pos))
          when (funcall p input pos) return input)))

(defun fn:|while-do| (input predicate action)
  "fn:while-do($input as item()*,
               $predicate as fn($input as item()*, $pos as xs:integer) as xs:boolean?,
               $action as fn($input as item()*, $pos as xs:integer) as item()*)
   => item()*  (spec:fn-40#func-while-do “fn:while-do”)

   do-until's mirror: the predicate is asked FIRST, so $input comes back
   unchanged when it is false or () at $pos 1. The same loop, the test
   moved."
  (let ((p (coerce-to-xpath-callback predicate 2 :boolean?))
        (act (coerce-to-xpath-callback action 2)))
    (loop for pos from 1
          unless (funcall p input pos) return input
          do (setf input (funcall act input pos)))))

(defvar *generate-prefix* nil
  "When an integer N, how many items of its result the ONE fn:generate
   application about to run will be read: its consumer reads no further —
   a positional predicate [N] or [M to N], fn:head, fn:subsequence with
   constant bounds (EVAL::EVAL-GENERATE-PREFIX, the one binder). Bound only
   around applying fn:generate to arguments ALREADY evaluated, and rebound
   NIL by fn:generate before $step runs, so no other call can see it.
   spec:fn-40@2026-10-28#func-generate “fn:generate”: `implementations are expected to use incremental
   evaluation techniques which, at least in simple cases, will ensure
   non-termination' (read: termination), and `users can reasonably expect
   that the expression generate(1, fn{.+1})[1 to 100] will deliver the
   first 100 positive integers and then terminate'.")

(defparameter +generate-item-limit+ 1000000
  "How many items one fn:generate may deliver when its whole result is
   asked for: past it the call is err:XPDY0130 (`Implementation-defined
   limit exceeded', EVAL's +SPEC-CODES+), not a hang. spec:fn-40#func-generate “fn:generate”: `An implementation
   is allowed to place limits on the number of items in a sequence', and
   `Operations that consume a sequence in its entirety should be avoided if
   the sequence might be unbounded'. A finite generation of more items than
   this is refused too: the limit is the engine's, and it is a parameter.")

(defparameter +generate-byte-limit+ (* 256 1024 1024)
  "How many bytes the items one fn:generate delivers may hold, by
   %GENERATE-ITEM-BYTES's estimate, before the call is err:XPDY0130 — the
   same `Implementation-defined limit exceeded' as +GENERATE-ITEM-LIMIT+,
   which stays (internal record of 2026-11-05 S7; David, 2026-11-05, internal record of 2026-11-04 Q4). The item
   limit does not bound memory when the states grow: internal record of 2026-11-04 S7's
   Fibonacci cell, read whole, exhausted the 3 GB heap well short of a
   million items, and the image died with it.

   WHY THIS MEASURE. What fills the heap is the result list, every state
   kept; so the measure is the bytes those states hold, estimated from each
   state's own structure as it is delivered, never the collector's
   reading. SB-KERNEL:DYNAMIC-USAGE counts garbage too, and moves with
   when the collector last ran, so a limit on it would refuse or admit the
   same call differently from run to run; bytes consed counts $step's
   temporaries, which the collector reclaims. The estimate follows SBCL's
   own layout (an integer's words, a string's 32-bit characters, a
   vector's slots, a map's table, a cons per item), measured against the
   heap after a full GC (internal record of 2026-11-05 S7, retained/estimated): 900,000
   integers 1.01, 10,000 growing strings 1.00, 200,000 maps 1.07, and
   50,000 Fibonacci states 0.50 — an over-estimate where states share
   structure (consecutive arrays share an integer, each charged in full),
   which refuses early, never late. So 256 MB of it holds on a heap of
   3 GB: the states retain at most some 275 MB beside a loaded engine of
   about 120 MB, with room for the collector's copy; and on the 1 GB
   default too. A function item, and a node of a tree that existed
   before the call, is charged as a reference, since its tree exists anyway
   (fn:generate(., fn{..}) walks a document's ancestors); a tree $step
   builds afresh is charged once by its node count ×
   +GENERATE-BYTES-PER-NODE+ (internal record of 2026-11-06 S1, 2026-11-06; until then it was a
   reference too, bounded by the item limit only, and a growing one
   exhausted the heap: internal record of 2026-11-05 S6). A parameter, rebindable around a
   call.")

(defparameter +generate-bytes-per-node+ 136
  "The bytes %GENERATE-ITEM-BYTES charges each node of a tree fn:generate's
   own $step built (DOM:CONSTRUCTED-TREE-SINCE), against
   +GENERATE-BYTE-LIMIT+ (internal record of 2026-11-06 S1, David's choice A of internal record of 2026-11-05 Q2,
   2026-11-06). MEASURED on the Apple M5 Max machine, SBCL 2.6.9, as the heap retained after a
   full GC over the trees' record count: the chain generate(<a/>, fn($x) {
   <a>{$x}</a> }) cut at 250, 500, 1,000 and 1,414 items, 31,625 to
   1,001,819 records, 133.7, 112.3, 107.9 and 114.6 bytes a record; flat
   trees of 101 records, 10,100 to 1,010,000, 91.2 to 92.2. 136 is at or
   above every measurement, so a fresh tree is refused early, never late,
   as the rest of the estimate is. A parameter, rebindable around a call.")

(defun %generate-fresh-tree-bytes (node since charged)
  "The bytes fn:generate charges NODE when its tree was built after the
   creation order SINCE, the counter fn:generate read as it started
   (DOM:CONSTRUCTED-TREE-SINCE): the tree's node count ×
   +GENERATE-BYTES-PER-NODE+ the first time the tree is met, recorded in
   the EQ table CHARGED, and a reference's 32 after that; NIL for a node of
   a tree that existed before the call, which is charged as a reference.
   internal record of 2026-11-06 S1 (internal record of 2026-11-05 Q2, option A): a growing tree $step builds
   afresh was charged 32 bytes an item and bounded by the item limit alone,
   so count(generate(<a/>, fn($x) { <a>{$x}</a> })) exhausted a 1 GB heap
   at about 2,900 items with its estimate at 0.13 MB (internal record of 2026-11-05 S6)."
  (multiple-value-bind (records tree) (cl-xml-vocabularies/dom:constructed-tree-since node since)
    (when records
      (if (gethash tree charged)
          32
          (progn (setf (gethash tree charged) t)
                 (* records +generate-bytes-per-node+))))))

(defun %generate-item-bytes (item &optional since charged)
  "The bytes fn:generate charges ITEM, one state it delivers, against
   +GENERATE-BYTE-LIMIT+: the cons that holds it in the result, and what
   the item itself holds — nothing more for a fixnum or a character, an
   integer's words (INTEGER-LENGTH, constant time for a bignum), a string's
   32-bit characters, a float's box, an array's slots and members, a map's
   entries, keys and values; a node of a tree made after the creation order
   SINCE — one the call's own $step built — its whole tree once, by
   %GENERATE-FRESH-TREE-BYTES, CHARGED the trees already counted; 32 for
   anything else (a node of an existing tree, a function item, a typed
   atomic value), a reference and a small object. The walk visits only the
   item's own structure, at most 32 levels deep, so its cost is
   proportional to the bytes it charges, and over one call bounded by the
   limit itself: cheap per item, as internal record of 2026-11-05 S7 asks."
  (labels ((seq (value depth)
             (if (listp value)
                 (loop for x in value sum (+ 16 (one x depth)))
                 (one value depth)))
           (one (x depth)
             (cond ((>= depth 32) 32)
                   ((or (null x) (characterp x) (typep x 'fixnum)) 0)
                   ((integerp x) (+ 16 (* 8 (ceiling (integer-length x) 64))))
                   ((stringp x) (+ 16 (* 4 (length x))))
                   ((floatp x) 16)
                   ((xm:xdm-map-p x)
                    ;; a map's header and table: 128, measured (internal record of 2026-11-05
                    ;; S7: a one-entry map retained 209 bytes, charged 100
                    ;; at 32)
                    (let ((bytes 128))
                      (xm:do-map (k v x bytes)
                        (incf bytes (+ 32 (one k (1+ depth)) (seq v (1+ depth)))))))
                   ((vectorp x)
                    (+ 16 (* 8 (length x)) (loop for m across x sum (seq m (1+ depth)))))
                   (t (or (and since (%generate-fresh-tree-bytes x since charged)) 32)))))
    (+ 16 (one item 0))))

(defun fn:|generate| (init step)
  "fn:generate($init as item(), $step as function(item(), xs:integer) as item()?)
   => item()*  (spec:fn-40#func-generate “fn:generate”, new in the draft of 28 October 2026:
   Issue 708 PR 2350; internal record of 2026-11-04 S3)

   `The first item in the returned sequence is $init; the second item is
   the result of $init => $step(1); the third item is the result of $init
   => $step(1) => $step(2); and so on. The $step function is called with
   two arguments, the current state, and the sequential position of the
   current state (starting at 1). The coercion rules allow an arity-1
   function to be supplied if the second argument is not required. If the
   $step function returns an empty sequence, this marks the end of the
   generated sequence.'

   The sequence is built eagerly, as far as it is read: *GENERATE-PREFIX*
   items when a consumer that reads no further has said how many, else
   until $step returns () — or +GENERATE-ITEM-LIMIT+ items, or items holding
   more than +GENERATE-BYTE-LIMIT+ bytes by %GENERATE-ITEM-BYTES's estimate
   (internal record of 2026-11-05 S7), each XPDY0130. $step returning more than one item is its
   declared type's XPTY0004, and so is an $init that is not one item."
  (let ((wanted *generate-prefix*)
        (*generate-prefix* nil)
        (start (%items-of init)))
    (unless (and start (null (cdr start)))
      (coded-error "err:XPTY0004 — fn:generate: $init is item(), got ~d items" (length start)))
    (let ((s (coerce-to-xpath-callback step 2))
          (state (car start))
          (out (list (car start)))
          (count 1)
          (bytes (%generate-item-bytes (car start)))
          ;; a tree made after this was made by $step (internal record of 2026-11-06 S1)
          (since cl-xml-vocabularies/dom:*document-creation-counter*)
          (charged (make-hash-table :test 'eq)))
      (loop
        (when (and wanted (>= count wanted))
          (return))
        (when (>= count +generate-item-limit+)
          (coded-error "err:XPDY0130 — fn:generate: more than ~:d items were asked for (+GENERATE-ITEM-LIMIT+)"
                 +generate-item-limit+))
        (let ((next (%items-of (funcall s state count))))
          (cond ((null next) (return))
                ((cdr next)
                 (coded-error "err:XPTY0004 — fn:generate: $step returned ~d items, and is declared item()?"
                        (length next)))
                (t (setf state (car next))
                   (push state out)
                   (incf count)
                   (when (> (incf bytes (%generate-item-bytes state since charged)) +generate-byte-limit+)
                     (coded-error "err:XPDY0130 — fn:generate: the ~:d items delivered hold more than ~:d bytes (+GENERATE-BYTE-LIMIT+)"
                            count +generate-byte-limit+))))))
      (nreverse out))))

(defun fn:|partition| (input split-when)
  "fn:partition($input as item()*,
                $split-when as fn($partition as item()*, $item as item(), $pos as xs:integer)
                  as xs:boolean?)
   => array(item()*)*  (spec:fn-40#func-partition “fn:partition”)

   The items cut into non-empty runs, each run an ARRAY of its items: the
   first item opens a run without a call; each later item is asked
   $split-when(current run, item, position) and opens a new run when the
   answer is true, else joins the current one.

   A LIST OF VECTORS, never a bare vector (src/array/functions-40.lisp's
   header): a sequence of arrays returned as one vector would read as one
   array's members downstream."
  (let ((split (coerce-to-xpath-callback split-when 3 :boolean?))
        (runs '())
        (current '()))
    (loop for item in (%items-of input)
          for pos from 1
          do (cond ((null current) (push item current))
                   ((funcall split (reverse current) item pos)
                    (push (coerce (nreverse current) 'simple-vector) runs)
                    (setf current (list item)))
                   (t (push item current))))
    (when current
      (push (coerce (nreverse current) 'simple-vector) runs))
    (nreverse runs)))

(defun fn:|scan| (input init action)
  "fn:scan($input as item()*, $init as item()*,
           $action as fn($acc as item()*, $item as item(), $pos as xs:integer) as item()*)
   => array(item()*)*  (spec:fn-40#func-scan “fn:scan”)

   fn:fold-left's every intermediate accumulator, $init first, each
   wrapped as a ONE-MEMBER array (the accumulator may itself be a
   sequence): N+1 arrays for N items. A list of vectors, for
   fn:partition's reason."
  (let ((act (coerce-to-xpath-callback action 3))
        (acc init))
    (cons (vector acc)
          (loop for item in (%items-of input)
                for pos from 1
                do (setf acc (funcall act acc item pos))
                collect (vector acc)))))

(defun %ebv-predicate (item pos)
  "fn:boolean#1 as the default predicate of fn:every and fn:some: the
   item's effective boolean value, its position ignored. The draft:
   `when the default predicate fn:boolean#1 is used, an error is raised if
   an item has no effective boolean value' — fn:boolean raises it."
  (declare (ignore pos))
  (eq (fn:|boolean| item) xt:xpath-true))

(defun fn:|every| (input &optional predicate)
  "fn:every($input as item()*,
            $predicate as (fn($item as item(), $pos as xs:integer) as xs:boolean?)?
              := fn:boolean#1)
   => xs:boolean  (spec:fn-40#func-every “fn:every”)

   True for an empty $input, or when $predicate($item, $pos) is true for
   every item; () counts as false. The draft lets the answer arrive at the
   first false, which this does."
  (let ((p (%predicate-or predicate 2 #'%ebv-predicate)))
    (xt:xpath-bool (loop for item in (%items-of input)
                         for pos from 1
                         always (funcall p item pos)))))

(defun fn:|some| (input &optional predicate)
  "fn:some($input as item()*,
           $predicate as (fn($item as item(), $pos as xs:integer) as xs:boolean?)?
             := fn:boolean#1)
   => xs:boolean  (spec:fn-40#func-some “fn:some”)

   True when $predicate($item, $pos) is true for at least one item; false
   for an empty $input. Answers at the first true."
  (let ((p (%predicate-or predicate 2 #'%ebv-predicate)))
    (xt:xpath-bool (loop for item in (%items-of input)
                         for pos from 1
                         thereis (funcall p item pos)))))

(defun fn:|all-equal| (values &optional collation)
  "fn:all-equal($values as xs:anyAtomicType*, $collation as xs:string? := fn:default-collation())
   => xs:boolean  (spec:fn-40#func-all-equal “fn:all-equal”)

   The draft's definition, as the code: `fn:count(fn:distinct-values($values,
   $collation)) le 1'. So it is fn:distinct-values — its equality, its NaN
   rule, its collation door — and not a second comparison."
  (xt:xpath-bool (<= (length (fn:|distinct-values| values collation)) 1)))

(defun fn:|all-different| (values &optional collation)
  "fn:all-different($values as xs:anyAtomicType*, $collation as xs:string? := fn:default-collation())
   => xs:boolean  (spec:fn-40#func-all-different “fn:all-different”)

   `fn:count(fn:distinct-values($values, $collation)) eq fn:count($values)'
   — fn:distinct-values again, for fn:all-equal's reason."
  (xt:xpath-bool (= (length (fn:|distinct-values| values collation))
                    (length (%items-of values)))))

(defun fn:|duplicate-values| (values &optional collation)
  "fn:duplicate-values($values as xs:anyAtomicType*, $collation as xs:string?
                         := fn:default-collation())
   => xs:anyAtomicType*  (spec:fn-40#func-duplicate-values “fn:duplicate-values”)

   `those items in $values that are contextually equal to exactly one item
   appearing earlier in the sequence' — so each set of equal values yields
   its SECOND member, in order of second appearance. Equality is
   fn:distinct-values' (XPATH-VALUES-EQUAL-FOR-DISTINCT under the collation
   CALL-WITH-COLLATION binds): the draft's note, `The comparison rules are
   exactly the same as the fn:distinct-values function'.

   The walk is fn:distinct-values' own, MAP-DISTINCT-VALUE-CLASSES — its
   equality and its keyed index — keeping an item with exactly one earlier
   member of its class. Until 2026-10-16 this was its own alist scan,
   quadratic: QT4 duplicate-values-509 (50,000 values) never finished."
  (cl-xml-vocabularies/collation:call-with-collation collation
    (lambda ()
      (let ((out '()))
        (map-distinct-value-classes (lambda (item earlier)
                                      (when (= earlier 1) (push item out)))
                                    (%items-of values))
        (nreverse out)))))

(defun %subsequence-compare (compare)
  "The $compare argument of fn:contains-subsequence, fn:starts-with-
   subsequence and fn:ends-with-subsequence as a CL predicate of two items:
   `(fn($item1 as item(), $item2 as item()) as xs:boolean?)? := fn:deep-equal#2'
   — the callback through COERCE-TO-XPATH-CALLBACK, or fn:deep-equal of the
   two ITEMS (each a one-item sequence, so an array is compared as an
   array) when it is omitted or ()."
  (%predicate-or compare 2
                 (lambda (a b)
                   (eq (fn:|deep-equal| (list a) (list b)) xt:xpath-true))))

(defun %matches-at-p (cmp items sub)
  "Does SUB match the front of ITEMS item for item under CMP? (ITEMS at
   least as long as SUB.) The one inner loop the three subsequence
   functions share."
  (loop for a in items
        for b in sub
        always (funcall cmp a b)))

(defun %subsequence-end-items (input n &optional trailing)
  "(values ITEMS LENGTH): at least the first N items of INPUT — exactly the
   last N with TRAILING — and INPUT's length; ITEMS is NIL when INPUT holds
   fewer than N. The one read of $input fn:starts-with-subsequence and
   fn:ends-with-subsequence make. An integer range held by its bounds
   (SEQ:RANGE-CARRIER-P), which these two receive whole
   (EVAL::%RANGE-ARGUMENT-KEPT-P), is read from its bounds: only N of its
   members are made, so `starts-with-subsequence(1 to 1000000000, 1 to
   10)' needs no billion-item list and no XPDY0130 (QT4
   starts-with-subsequence-012/-013, ends-with-subsequence-012/-013;
   2026-10-27, internal record of 2026-10-27 S4)."
  (if (seq:range-carrier-p input)
      (let ((length (seq:count input)))
        (values (and (>= length n)
                     (loop for i from (if trailing (- length n) 0)
                           repeat n
                           collect (seq:range-carrier-item-at input i)))
                length))
      (let* ((items (%items-of input))
             (length (length items)))
        (values (and (>= length n) (if trailing (nthcdr (- length n) items) items))
                length))))

(defun fn:|starts-with-subsequence| (input subsequence &optional compare)
  "fn:starts-with-subsequence($input as item()*, $subsequence as item()*,
     $compare as (fn($item1 as item(), $item2 as item()) as xs:boolean?)?
       := fn:deep-equal#2)
   => xs:boolean  (spec:fn-40#func-starts-with-subsequence “fn:starts-with-subsequence”)

   `count($input) ge count($subsequence)' and each leading item matches
   its partner under $compare; an empty $subsequence always starts. $input
   is read through %SUBSEQUENCE-END-ITEMS, so a range is not made whole."
  (let ((sub (%items-of subsequence)))
    (multiple-value-bind (items length) (%subsequence-end-items input (length sub))
      (xt:xpath-bool (and (>= length (length sub))
                          (%matches-at-p (%subsequence-compare compare) items sub))))))

(defun fn:|ends-with-subsequence| (input subsequence &optional compare)
  "fn:ends-with-subsequence($input as item()*, $subsequence as item()*,
     $compare as (fn($item1 as item(), $item2 as item()) as xs:boolean?)?
       := fn:deep-equal#2)
   => xs:boolean  (spec:fn-40#func-ends-with-subsequence “fn:ends-with-subsequence”)

   The draft defines it as `starts-with-subsequence(reverse($input),
   reverse($subsequence), $compare)': the trailing items matched pair by
   pair, $input's item always the FIRST argument of $compare. $input is
   read through %SUBSEQUENCE-END-ITEMS, so a range is not made whole."
  (let ((sub (%items-of subsequence)))
    (multiple-value-bind (items length) (%subsequence-end-items input (length sub) t)
      (xt:xpath-bool (and (>= length (length sub))
                          (%matches-at-p (%subsequence-compare compare) items sub))))))

(defun fn:|contains-subsequence| (input subsequence &optional compare)
  "fn:contains-subsequence($input as item()*, $subsequence as item()*,
     $compare as (fn($item1 as item(), $item2 as item()) as xs:boolean?)?
       := fn:deep-equal#2)
   => xs:boolean  (spec:fn-40#func-contains-subsequence “fn:contains-subsequence”)

   `some $i in 0 to count($input) - count($subsequence) satisfies (every $j
   in 1 to count($subsequence) satisfies $compare($input[$i + $j],
   $subsequence[$j]))' — so an empty $subsequence is contained in any
   $input, the empty one included."
  (let* ((items (%items-of input))
         (sub (%items-of subsequence))
         (cmp (%subsequence-compare compare)))
    (xt:xpath-bool (loop for tail on (cons nil items)
                         for i from 0 to (- (length items) (length sub))
                         thereis (%matches-at-p cmp (cdr tail) sub)))))

(defun fn:|distinct-ordered-nodes| (nodes)
  "fn:distinct-ordered-nodes($nodes as node()*) => node()*  (spec:fn-40#func-distinct-ordered-nodes “fn:distinct-ordered-nodes”)

   Duplicates by node identity removed, the rest in document order — the
   judgment the `|' operator already makes, so it is the same owner:
   NAV:SORT-INTO-DOCUMENT-ORDER. A non-node is XPTY0004 (the declared
   node()*).

   A GNode since 2026-10-15 (J4): spec:fn-40#func-distinct-ordered-nodes “fn:distinct-ordered-nodes”, \"Any duplicate GNodes
   (that is, XNodes or JNodes) in the input (based on node identity) are
   discarded. The remaining GNodes are returned in document order\" — a
   JNode's identity is EQ (the kept j-children) and its order the
   navigator's. The declared node()* is the type row J2 widens (
   spec:xpath-40#id-generalized-node-types “Generalized Node Types”); until then the call door refuses a JNode before this body."
  (let ((items (%items-of nodes)))
    (dolist (n items)
      (unless (cl-xml-vocabularies/dom:gnode-p n)
        (coded-error "err:XPTY0004 — fn:distinct-ordered-nodes: $nodes is node()*, got ~S" n)))
    (cl-xml-vocabularies/dom:sort-into-document-order items)))

(defun fn:|siblings| (&optional (node (focus-item-required)))
  "fn:siblings($node as node()? := .) => node()*  (spec:fn-40#func-siblings “fn:siblings”)

   $node with its siblings, in document order: every child of $node's
   parent when $node is one of them; $node alone when it is parentless,
   an attribute or a namespace node (which have a parent but are not its
   children); () for (). The context-item default is FOCUS-ITEM-REQUIRED,
   fn:root's and fn:has-children's, which raises XPDY0002 with no focus.

   A JNode too (J5, 2026-10-15): `Returns the supplied GNode together with
   its siblings' — `If $node is a child of some parent GNode P, the
   function returns all the children of P'. A root JNode is parentless:
   itself. A non-root JNode is its jparent's child (its j-children,
   NAV:CHILD-NODES) except the item axis's J (\"G is the parent of J, but J
   is not a child of G\", spec:xpath-40#axes “Axes”), which is asked as the
   formal equivalent asks it — `if ($node intersect
   $node/parent::node()/child::node()) then … else $node' — so siblings(J)
   is J (JAxes-395; until internal record of 2026-11-15 it was G's children). Only the door
   widens, to NAV:GNODE-P. The question is NAV:PARENT-IF-CHILD's, the one
   asker (internal record of 2026-11-15, decision of 2026-11-14)."
  (cond ((null node) nil)
        ((not (cl-xml-vocabularies/dom:gnode-p node))
         (coded-error "err:XPTY0004 — fn:siblings: $node is node()?, got ~S" node))
        (t (multiple-value-bind (parent children)
               (cl-xml-vocabularies/dom:parent-if-child node)
             (if parent
                 children
                 (list node))))))

(defun sort-key-record-specs (keys default-key)
  "KEYS, a sequence of sort key records (fn:sort-key-record,
   spec:fn-40#sort-key-record “Record fn:sort-key-record”; fn:array-sort-key-record, spec:fn-40#array-sort-key-record “Record fn:array-sort-key-record”), as
   SORT-BY-KEY-SPECS specs. Each
   record is a map with three optional fields: `key' (a sort key function,
   default fn:data#1 — DEFAULT-KEY here, which differs for items and
   members), `collation' (default the default collation) and `order'
   (enum('ascending', 'descending'), default ascending). An absent or empty
   KEYS is `a single sort key definition in which every field takes its
   default value'.

   A record that is not a map, or an `order' outside the enumeration, fails
   the declared type: XPTY0004."
  (let ((records (%items-of keys)))
    (if (null records)
        (list (list default-key (cl-xml-vocabularies/collation:effective-collation-strength nil) nil))
        (mapcar (lambda (r)
                  (unless (xm:xdm-map-p r)
                    (coded-error "err:XPTY0004 — a sort key definition is a sort key record, got ~S" r))
                  (let ((key (xm:map-lookup r "key"))
                        (order (xt:unwrap (xm:map-lookup r "order"))))
                    (unless (member order '(nil "ascending" "descending") :test #'equal)
                      (coded-error "err:XPTY0004 — a sort key record's order is enum('ascending', 'descending'), got ~S"
                             order))
                    (list (if key (coerce-to-xpath-callback key 1) default-key)
                          (cl-xml-vocabularies/collation:effective-collation-strength
                           (xm:map-lookup r "collation"))
                          (equal order "descending")
                          ;; a key the record's coercion wrapped (internal record of 2026-11-09 S2)
                          (and key (converted-key-p key)))))
                records))))

(defun fn:|sort-by| (input &optional keys)
  "fn:sort-by($input as item()*, $keys as fn:sort-key-record*) => item()*
   (spec:fn-40#func-sort-by “fn:sort-by”)

   $input stably sorted by the sort key records in $keys, major to minor —
   SORT-BY-KEY-SPECS, the owner fn:sort itself now uses (the draft defines
   fn:sort as this function with one record). The default key is fn:data#1:
   atomization."
  (sort-by-key-specs (%items-of input)
                     (sort-key-record-specs keys #'atomize-to-sequence)))

(defun sort-with-comparators (items comparators)
  "ITEMS, a list, stably sorted by COMPARATORS — F&O 4.0's
   `(fn($item1, $item2) as xs:integer)+' (fn:sort-with, spec:fn-40#func-sort-with “fn:sort-with”;
   array:sort-with, spec:fn-40#func-array-sort-with “array:sort-with”): major to minor, the first non-zero answer
   decides, a later comparator is never called for a pair an earlier one
   separated, all zero keeps input order. Each comparator goes through
   COERCE-TO-XPATH-CALLBACK; its answer must be one xs:integer
   (XPTY0004 otherwise), and none at all is XPTY0004 (the `+')."
  ;; each comparator with whether the call door's wrapper converts its
  ;; answer to one xs:integer already (internal record of 2026-11-09 S2, %CONVERTED-RESULT-P):
  ;; then the answer is only read, else it is checked here
  (let ((cs (mapcar (lambda (c) (cons (coerce-to-xpath-callback c 2)
                                      (%converted-result-p c "integer" '(nil))))
                    (%items-of comparators))))
    (unless cs
      (coded-error "err:XPTY0004 — $comparators requires at least one comparator"))
    (flet ((answer (c a b)
             (if (cdr c)
                 (xt:unwrap (funcall (car c) a b))
                 (let ((r (as-xpath-sequence (funcall (car c) a b))))
                   (unless (and r (null (cdr r)) (integerp (xt:unwrap (car r))))
                     (coded-error "err:XPTY0004 — a comparator returns one xs:integer, got ~S" r))
                   (xt:unwrap (car r))))))
      (cl:stable-sort (copy-list items)
                      (lambda (a b)
                        (loop for c in cs
                              for r = (answer c a b)
                              do (cond ((minusp r) (return t))
                                       ((plusp r) (return nil)))
                              finally (return nil)))))))

(defun fn:|sort-with| (input comparators)
  "fn:sort-with($input as item()*,
                $comparators as (fn($item1 as item(), $item2 as item()) as xs:integer)+)
   => item()*  (spec:fn-40#func-sort-with “fn:sort-with”)

   $input stably sorted by the order the comparators induce — see
   SORT-WITH-COMPARATORS."
  (sort-with-comparators (%items-of input) comparators))

(defun fn:|partial-apply| (function arguments)
  "fn:partial-apply($function as fn(*), $arguments as map(xs:integer, item()*))
   => fn(*)  (spec:fn-40#func-partial-apply “fn:partial-apply”)

   $function with the arguments at the map's keys bound to its values: the
   result has the remaining parameters, in order, and no name. `Any entries
   in $arguments whose keys are less than one, or greater than the arity of
   $function, are ignored'; an empty map returns $function unchanged;
   binding every argument gives an arity-0 function. Each call of the result
   is fn:apply of $function to the full argument list; the bound arguments
   are coerced to $function's parameter types when it is partially applied
   (*PARTIAL-ARGUMENT-HOOK*, internal record of 2026-12-04), so a mismatch is the type error
   there and not at a call. A key that is not
   an integer, or a $function or $arguments of the wrong kind, is XPTY0004
   (the declared types). The key type was xs:positiveInteger until the
   draft of 28 October 2026, and a key below one was then XPTY0004 (internal record of 2026-11-04
   S3)."
  (unless (or (xpath-function-item-p function) (functionp function)
              (xm:xdm-map-p function) (and (vectorp function) (not (stringp function))))
    (coded-error "err:XPTY0004 — fn:partial-apply: $function is fn(*), got ~S" function))
  (unless (xm:xdm-map-p arguments)
    (coded-error "err:XPTY0004 — fn:partial-apply: $arguments is a map, got ~S" arguments))
  (if (zerop (xm:map-size arguments))
      function
      (let ((arity (or (%coercible-function-arity function) 0))
            (bound '()))
        (xm:do-map (k v arguments)
          (let ((i (xt:unwrap k)))
            (unless (integerp i)
              (coded-error "err:XPTY0004 — fn:partial-apply: a key of $arguments is xs:integer, got ~S" k))
            ;; `The coercion rules are applied to the supplied arguments in
            ;; the usual way', when the function is partially applied: `A
            ;; type error is raised if any of the supplied arguments, after
            ;; applying the coercion rules, does not match' (internal record of 2026-12-04)
            (when (<= 1 i arity)
              (push (cons i (if *partial-argument-hook*
                                (funcall *partial-argument-hook* function i v)
                                v))
                    bound))))
        (make-xpath-function-item
         :name nil
         :arity (- arity (length bound))
         ;; the static form of a dynamic partial application of $function
         ;; (EVAL::PARTIAL-APPLICATION-EQUIVALENCE's :DYNAMIC shape): a hole
         ;; at each position no key binds, $function and the bound values
         ;; captured. EVAL::FUNCTION-ITEM-SIGNATURE reads $function's types
         ;; at the holes from it (internal record of 2026-11-05 S3: until then the result
         ;; matched every typed test of its arity)
         :equivalence (list (list :partial :dynamic
                                  (loop for i from 1 to arity collect (null (assoc i bound)))
                                  nil)
                            (cons function
                                  (loop for i from 1 to arity
                                        for b = (assoc i bound)
                                        when b collect (cdr b)))
                            nil)
         :body (lambda (&rest missing)
                 (fn:|apply| function
                             (coerce (loop for i from 1 to arity
                                           for b = (assoc i bound)
                                           collect (if b (cdr b) (pop missing)))
                                     'simple-vector)))))))

(defun fn:|function-annotations| (function)
  "fn:function-annotations($function as fn(*)) => map(xs:QName,
   xs:anyAtomicType*)*  (spec:fn-40#func-function-annotations “fn:function-annotations”)

   `The fn:function-annotations function returns the annotations of
   $function as a sequence of single-entry maps, each associating the name
   of a function annotation with the value of the annotation. Note that
   several annotations on a function can share the same name. The order of
   the annotations is retained.' — so one map per annotation, never one
   map of them all: two `%local:color' are two maps. `If a function (for
   example, a built-in function) has no annotations, the result of the
   function is the empty sequence', and a map or an array, which is a
   function, has none either. `If the annotation has no values, the
   associated value is the empty sequence.'

   The annotations are the item's XPATH-FUNCTION-ITEM-ANNOTATIONS, each
   (QNAME . VALUES), set where the item is made: a declared function's from
   its declaration, an inline function's from its expression, a partial
   application's and a coerced function's from the function they are made
   of. Anything that is not exactly one function is XPTY0004, the
   declared type's (QT4 fn-function-annotations-006 … -013). Added
   2026-10-17 (afl-fa FA1)."
  (let ((f (if (listp function)
               (if (and function (null (rest function)))
                   (first function)
                   (coded-error "err:XPTY0004 — fn:function-annotations: $function is fn(*), got ~D items"
                          (length function)))
               function)))
    (unless (or (xpath-function-item-p f) (functionp f)
                (xm:xdm-map-p f) (and (vectorp f) (not (stringp f))))
      (coded-error "err:XPTY0004 — fn:function-annotations: $function is fn(*), got ~S" f))
    (and (xpath-function-item-p f)
         (loop for (name . values) in (xpath-function-item-annotations f)
               collect (xm:map-from-pairs
                        (list (cons name (if (and values (null (rest values)))
                                             (first values)
                                             values))))))))

(defun record-reference-p (item-type)
  "Is ITEM-TYPE a reference to a recursive named record type, (:record-ref
   NAMED)? spec:xpath-40@2026-09-15#id-itemtype-subtype-aliases “Subtyping of Named Item Types”: `Recursive
   record types are considered to be, in the terminology of the computer
   science literature, iso-recursive (rather than equi-recursive). This
   means that a recursive type name is not treated as being equivalent to
   its expansion (at any depth).' Added 2026-10-19 (issue #20 call 2); here,
   below the evaluator that imports it, since i414 (RECORD-ANNOTATION).
   MOVED-FROM rev:cl-xml-vocabularies@ce4c776cf03fd00c9b5e08d0de05046601c0e65f/src/eval/eval.lisp#function(cl-xml-vocabularies/eval::record-reference-p)"
  (and (consp item-type) (eq (car item-type) :record-ref)))

(defun record-annotation (item)
  "The labeled record type ITEM is an instance of — its label, a reference
   to the labeled record type (RECORD-REFERENCE-P) — or NIL when ITEM is no
   record (an ordinary map among them, and a map that matches or was
   coerced to a simple record type). WHAT A RECORD IS, asked here alone:
   spec:xpath-40#id-simple-record-types “Simple Record Types”, `The syntax
   record(*) matches any record: that is, any map with a type annotation
   identifying it as an instance of a labeled record type'; a simple record
   type gives none (spec:xpath-40#id-item-coercion-rules “Item Coercion
   Rules”, `If R is a simple record type, and J is a map, then J is
   converted to a map N'). A record is made by EVAL::COERCE-MAP-TO-RECORD,
   EVAL::CAST-TO-RECORD-TYPE or EVAL::BUILTIN-RESULT-DOOR, and the map
   protocol keeps the label (XM:MAP-RECORD-TYPE). Added 2026-10-14 (R1); a
   label of a labeled record type only since 2026-11-06 (internal record of 2026-11-06 S2: the 13
   October draft's record(*) matched `any map with a type annotation
   identifying it as a record', a map coerced to a simple record type
   among them). Here since i414: fn:type-of, which names the label
   (internal record of 2026-12-04), is below the evaluator and had read it by itself.
   MOVED-FROM rev:cl-xml-vocabularies@ce4c776cf03fd00c9b5e08d0de05046601c0e65f/src/eval/eval.lisp#function(cl-xml-vocabularies/eval::record-annotation)"
  (let ((label (and (xm:xdm-map-p item) (xm:map-record-type item))))
    (and (record-reference-p label) label)))

(defun %item-type-string (item)
  "spec:fn-40#func-type-of “fn:type-of”'s string for ONE item: a node's kind test
   (`element()', `text()' …); an atomic item's type — `xs:local' for a
   built-in, spelled from the engine's type keyword (XT:XPATH-TYPE-OF) by
   XT:XPATH-TYPE-NAME, the owner of that spelling, and for a value of a
   USER-DEFINED type (XT:TV-SCHEMA-TYPE) its `Q{uri}local', which is the
   schema layer's own label (XT:SCHEMA-TYPE-PRINT-LABEL), an XMLSchema-
   namespace name written `xs:local' as the draft asks; `array(*)'; a
   record's `record(Q{uri}local)', its label's name, and `map(*)' for any
   other map; or `fn(*)' for any other function."
  (let ((schema-type (and (xt:typed-value-p item) (xt:tv-schema-type item)))
        (xsd "Q{http://www.w3.org/2001/XMLSchema}"))
    (cond ((cl-xml-vocabularies/dom:node-p item)
           (ecase (cl-xml-vocabularies/dom:node-type item)
             (:document "document-node()") (:element "element()")
             (:attribute "attribute()") (:text "text()")
             ((:pi :processing-instruction) "processing-instruction()")
             (:comment "comment()") (:namespace "namespace-node()")))
          ;; spec:fn-40#func-type-of “fn:type-of”: "If J is a JNode, the result is the string
          ;; \"jnode()\"" (the J1 queue, 2026-10-14: its draft example
          ;; became answerable when fn:jtree did)
          ((cl-xml-vocabularies/dom:gnode-p item t) "jnode()")
          ;; spec:fn-40#func-type-of “fn:type-of”: "If J is a record, return
          ;; \"record(T)\" where T is the name of its label (a labeled record
          ;; type) in the form of a URIQualifiedName"; a record's label is
          ;; (:RECORD-REF NAMED), RECORD-ANNOTATION's answer (internal record of 2026-12-04)
          ((xm:xdm-map-p item)
           (let ((label (record-annotation item)))
             (if label
                 (let ((name (cl-xml-vocabularies/parser:named-record-type-name (second label))))
                   (format nil "record(Q{~a}~a)" (or (car name) "") (cdr name)))
                 "map(*)")))
          ((and (vectorp item) (not (stringp item))) "array(*)")
          ((or (xpath-function-item-p item) (functionp item)) "fn(*)")
          (schema-type
           (let ((label (xt::schema-type-print-label schema-type)))
             (if (and (> (length label) (length xsd)) (string= xsd label :end2 (length xsd)))
                 (concatenate 'string "xs:" (subseq label (length xsd)))
                 label)))
          (t (concatenate 'string "xs:" (xt:xpath-type-name (xt:xpath-type-of item)))))))

(defun fn:|type-of| (value)
  "fn:type-of($value as item()*) => xs:string  (spec:fn-40#func-type-of “fn:type-of”)

   `empty-sequence()' for (); otherwise the distinct item type strings
   (%ITEM-TYPE-STRING, de-duplicated in order), one of them alone or `(a|b)'
   for several, then `+' when there is more than one item."
  (let* ((items (%items-of value))
         (types (remove-duplicates (mapcar #'%item-type-string items)
                                   :test #'string= :from-end t)))
    (if (null items)
        "empty-sequence()"
        (concatenate 'string
                     (if (cdr types)
                         (format nil "(~{~A~^|~})" types)
                         (first types))
                     (if (cdr items) "+" "")))))

(defun fn:|parse-integer| (value &optional radix)
  "fn:parse-integer($value as xs:string?, $radix as xs:integer? := 10)
   => xs:integer?  (spec:fn-40#func-parse-integer “fn:parse-integer”)

   VALUE with every whitespace character (#x9 #xA #xD #x20) and underscore
   stripped, then an optional sign and one or more generalized digits of the
   alphabet 0123456789abcdefghijklmnopqrstuvwxyz (either case) below
   $radix. err:FORG0011 for a radix outside 2..36; err:FORG0012 for no
   digits, or a character that is not a digit of the radix. An integer
   past XN:*NUMERIC-DIGIT-LIMIT* is err:FOCA0003, the draft's own code:
   spec:fn-40#func-parse-integer “fn:parse-integer” `A dynamic error is
   raised [err:FOCA0003] if the value of the resulting integer exceeds the
   implementation-dependent limit on the size of an xs:integer.' A digit
   run that cannot fit is refused unread, as PARSE-INTEGER is quadratic in
   it; one that might is read and judged."
  (when value
    (let ((r (or (%slice-integer radix) 10))
          (s (remove-if (lambda (c) (member c '(#\Tab #\Newline #\Return #\Space #\_)))
                        (to-xpath-string value))))
      (unless (<= 2 r 36)
        (error "err:FORG0011 — fn:parse-integer: radix ~D is not in the range 2 to 36" r))
      (let* ((sign (and (plusp (length s)) (find (char s 0) "+-")))
             (digits (if sign (subseq s 1) s)))
        (unless (and (plusp (length digits))
                     (every (lambda (c) (digit-char-p c r)) digits))
          (error "err:FORG0012 — fn:parse-integer: ~S is not an integer in radix ~D" value r))
        (let ((limit xn:*numeric-digit-limit*))
          (when (and limit (> (* (length (string-left-trim "0" digits)) (log r 10))
                              (+ limit 2)))
            (xn:refuse-digits "FOCA0003" "fn:parse-integer: the integer")))
        (let ((n (xn:within-digit-limit (parse-integer digits :radix r)
                                        "FOCA0003" "fn:parse-integer: the integer")))
          (if (eql sign #\-) (- n) n))))))

(defun fn:|divide-decimals| (value divisor &optional precision)
  "fn:divide-decimals($value as xs:decimal, $divisor as xs:decimal,
                      $precision as xs:integer? := 0)
   => fn:division-record  (spec:fn-40#func-divide-decimals “fn:divide-decimals”)

   A record { quotient, remainder }: the quotient is the xs:decimal furthest
   from zero that is a multiple of 10^-$precision, whose product with
   $divisor does not exceed $value in magnitude, with the sign of $value div
   $divisor — the exact quotient TRUNCATED toward zero at that many places;
   the remainder is $value - quotient * $divisor, exactly. Both computed on
   CL rationals (XT:UNWRAP strips the decimal box), so nothing is lost.
   err:FOAR0001 for a zero divisor. $precision is first adjusted into the
   supported range (%SUPPORTED-PRECISION, spec:fn-40#func-divide-decimals “fn:divide-decimals”'s \"adjusted to
   the nearest value supported\"): until 2026-10-12 a precision of
   -100_000_000 built 10^100000000 and the call never returned."
  (let ((v (xt:unwrap value))
        (d (xt:unwrap divisor))
        (scale (expt 10 (%supported-precision (or (%slice-integer precision) 0)))))
    (when (zerop d)
      (error "err:FOAR0001 — fn:divide-decimals: division by zero"))
    (let* ((q (/ (truncate (* (/ v d) scale)) scale))
           (r (- v (* q d))))
      (xm:map-from-pairs (list (cons "quotient" (xn:make-xpath-decimal q))
                               (cons "remainder" (xn:make-xpath-decimal r)))))))

(defun %padding-run (padding n)
  "N characters of PADDING repeated and cut on the right — F&O 4.0
   fn:pad-string: `each run of padding characters is thus a prefix of the
   repeated padding string' (seven from \"ab\" are \"abababa\")."
  (let ((out (make-string (max n 0))))
    (dotimes (i (length out) out)
      (setf (char out i) (char padding (mod i (length padding)))))))

(defun fn:|pad-string| (value length &optional options)
  "fn:pad-string($value as xs:anyAtomicType?, $length as xs:integer,
                 $options as map(*)? := {})
   => xs:string  (spec:fn-40#func-pad-string “fn:pad-string”, as redrawn 12 July 2026)

   The string value of VALUE ('' for ()) extended to $length characters,
   never truncated. Options: `padding' (default \" \"; a zero-length
   padding is err:FORG0001) and `side' — `end' (default), `start', or
   `both', which splits the run with the odd character at the end. Each run
   is %PADDING-RUN. A side outside the enumeration is XPTY0004, as is an
   undescribed option (%OPTIONS-MAP-40, X45a)."
  (%options-map-40 options "pad-string" "fn:pad-string")
  (let* ((s (if value (to-xpath-string value) ""))
         (n (- (or (%slice-integer length) 0) (length s)))
         (opts (if (xm:xdm-map-p options) options nil))
         ;; each converted to its declared type, xs:string and enum('start', 'end',
         ;; 'both') (spec:fn-40#func-pad-string “5.3.8 fn:pad-string”), by the converter
         ;; every option shares (%OPTION-STRING); until 2026-12-06 TO-XPATH-STRING took
         ;; any value, an integer or a boolean as padding, a node as garbage (internal record of 2026-12-06)
         (padding (or (%option-string opts "padding" "fn:pad-string") " "))
         (side (or (%option-string opts "side" "fn:pad-string" '("start" "end" "both")) "end")))
    (when (zerop (length padding))
      (error "err:FORG0001 — fn:pad-string: the padding option is a zero-length string"))
    (unless (member side '("start" "end" "both") :test #'string=)
      (coded-error "err:XPTY0004 — fn:pad-string: side is enum('start', 'end', 'both'), got ~S" side))
    (cond ((<= n 0) s)
          ((string= side "end") (concatenate 'string s (%padding-run padding n)))
          ((string= side "start") (concatenate 'string (%padding-run padding n) s))
          (t (concatenate 'string (%padding-run padding (floor n 2)) s
                          (%padding-run padding (- n (floor n 2))))))))

;;; --- the strings new in the draft of 13 October 2026 ---

(defun fn:|index-of-substring| (value substring)
  "fn:index-of-substring($value as xs:string?, $substring as xs:string?)
   => xs:integer*  (spec:fn-40#func-index-of-substring “fn:index-of-substring”)

   `The function returns the positions of the first characters of all
   occurrences of $substring in $value, in ascending order. … Strings are
   compared codepoint by codepoint.' Occurrences may overlap, and `A
   zero-length $substring occurs at every position from one to
   string-length($value) + 1.' () is the zero-length string."
  (let ((s (to-xpath-string value)) (sub (to-xpath-string substring)))
    (loop for start from 0 to (- (length s) (length sub))
          when (string= sub s :start2 start :end2 (+ start (length sub)))
            collect (1+ start))))

(defun fn:|trim-space| (&optional (value (focus-atomizable-default "trim-space")) options)
  "fn:trim-space($value as xs:anyAtomicType? := fn:string(.),
                 $options as map(*)? := {})
   => xs:string  (spec:fn-40#func-trim-space “fn:trim-space”)

   $value's string with whitespace stripped from its start, its end, or
   both — `The whitespace characters are U+0020 (SPACE), U+0009 (TAB),
   U+000D (CARRIAGE RETURN), and U+000A (NEWLINE)', so a no-break space
   stays. '' for (). The one option, `side', is enum('start', 'end',
   'both'), default both; any other value is XPTY0004, as is an
   undescribed option (%OPTIONS-MAP-40). `Unlike fn:normalize-space, the
   function does not change whitespace between other characters.' With
   $value omitted, a map, array or function item as the context value is
   FOTY0014 (the tracked Error Conditions; FOCUS-ATOMIZABLE-DEFAULT,
   internal record of 2026-11-23; XPTY0004 under the draft before, internal record of 2026-11-11)."
  (let* ((opts (%options-map-40 options "trim-space" "fn:trim-space"))
         ;; enum('start', 'end', 'both') (spec:fn-40#func-trim-space “5.3.13
         ;; fn:trim-space”), converted by the shared converter (%OPTION-STRING); until
         ;; 2026-12-06 an array was FOTY0013 and () the default (internal record of 2026-12-06)
         (side (or (%option-string opts "side" "fn:trim-space" '("start" "end" "both")) "both"))
         (s (to-xpath-string value))
         (white '(#\Space #\Tab #\Return #\Newline)))
    (cond ((string= side "both") (string-trim white s))
          ((string= side "start") (string-left-trim white s))
          ((string= side "end") (string-right-trim white s))
          (t (coded-error "err:XPTY0004 — fn:trim-space: side is enum('start', 'end', 'both'), got ~S" side)))))

(defun fn:|substring-before-last| (value substring &optional collation)
  "fn:substring-before-last($value as xs:string?, $substring as xs:string?,
     $collation as xs:string? := fn:default-collation())
   => xs:string  (spec:fn-40#func-substring-before-last “fn:substring-before-last”)

   The part of $value before the last occurrence of $substring under the
   collation (COLLATION-SUBSTRING-BEFORE-LAST, the one owner of the
   shape): $value itself for a zero-length $substring, '' when there is
   no occurrence."
  (cl-xml-vocabularies/collation:collation-substring-before-last
   (to-xpath-string value) (to-xpath-string substring)
   :strength (cl-xml-vocabularies/collation:effective-collation-strength collation)))

(defun fn:|substring-after-last| (value substring &optional collation)
  "fn:substring-after-last($value as xs:string?, $substring as xs:string?,
     $collation as xs:string? := fn:default-collation())
   => xs:string  (spec:fn-40#func-substring-after-last “fn:substring-after-last”)

   The part of $value after the last occurrence of $substring under the
   collation (COLLATION-SUBSTRING-AFTER-LAST): '' for a zero-length
   $substring — `regarded as occurring at the end of $value' — and when
   there is no occurrence."
  (cl-xml-vocabularies/collation:collation-substring-after-last
   (to-xpath-string value) (to-xpath-string substring)
   :strength (cl-xml-vocabularies/collation:effective-collation-strength collation)))

(defun fn:|expanded-QName| (value)
  "fn:expanded-QName($value as xs:QName?) => xs:string?  (spec:fn-40#func-expanded-QName “fn:expanded-QName”)

   `Q{uri}local': uri is fn:string(fn:namespace-uri-from-QName($value)),
   '' for no namespace, unescaped; local is fn:local-name-from-QName. The
   empty sequence for the empty sequence."
  (let ((q (xt:unwrap value)))
    (when q
      (unless (xpath-qname-p q)
        (coded-error "err:XPTY0004 — fn:expanded-QName: $value is xs:QName?, got ~S" value))
      (format nil "Q{~A}~A" (or (xpath-qname-namespace q) "") (xpath-qname-local-name q)))))

;;; --- spec:fn-40#functions-on-jnodes “Functions on JNodes” (the J1 queue, 2026-10-14) ---
;;;
;;; The JNode itself is src/dom/jnode.lisp. fn:jtree is its ONLY root
;;; constructor's only caller, and fn:jtree is a 4.0 name gated at
;;; ENV-RESOLVE-FUNCTION, so a 3.1 run never holds a JNode — which is why
;;; the doors widened for JNodes (they ask NAV:GNODE-P) need no version
;;; test of their own.

(defun fn:|jtree| (input)
  "fn:jtree($input as item()*) => jnode(())  (spec:fn-40#func-jtree “fn:jtree”)

   \"it returns a root JNode whose ·jvalue· property is $input, and whose
   ·jparent· and ·jkey· properties are absent.\" (the 15 September draft
   named a ·jposition· too; internal record of 2026-11-11). Any value, not
   only a map or array: the draft generalised the signature after the
   QT4 corpus this engine runs was cut, so fn-jtree-003/-004/-005 are
   booked against it (tools/fn40-check.lisp). A FRESH root on every call
   (NAV:MAKE-JTREE) — the draft permits reuse, this engine does not."
  (let ((items (%items-of input)))
    (cl-xml-vocabularies/dom:make-jtree (if (cdr items) items (car items)))))

(defun %jnode-argument (input function)
  "INPUT, a `jnode()?' argument of FUNCTION, as one JNode or NIL.
   spec:fn-40#func-jkey “fn:jkey”'s error conditions: \"If the context value is not an instance
   of the sequence type jnode()?, type error [err:XPTY0004]\" — an XNode,
   an atomic item or two items are refused here; an absent focus has
   already raised XPDY0002 in FOCUS-ITEM-REQUIRED. The jnode() test is
   this parameter TYPE, the one place outside src/dom/jnode.lisp that asks
   NAV:JNODE-P (J2's type rows will own it)."
  (let ((items (%items-of input)))
    (cond ((null items) nil)
          ((and (null (cdr items)) (cl-xml-vocabularies/dom:jnode-p (car items)))
           (car items))
          (t (coded-error "err:XPTY0004 — fn:~A: $input is jnode()?, got ~S" function input)))))

(defun fn:|jkey| (&optional (input (focus-item-required)))
  "fn:jkey($input as jnode()? := .) => xs:anyAtomicType?  (spec:fn-40#func-jkey “fn:jkey”)

   \"If $input is a root JNode (one in which the jkey property is
   absent), the function returns the empty sequence. Otherwise, the
   function returns the jkey property of $input\": a map entry's key, or
   an array member's 1-based index."
  (let ((j (%jnode-argument input "jkey")))
    (and j (cl-xml-vocabularies/dom:jnode-key j))))

(defun fn:|jvalue| (&optional (input (focus-item-required)))
  "fn:jvalue($input as jnode()? := .) => item()*  (spec:fn-40#func-jvalue “fn:jvalue”)

   The jvalue property, as held: a JNode inside it stays a JNode (\"The
   jvalue function returns these contained JNodes, it does not
   recursively extract their content\")."
  (let ((j (%jnode-argument input "jvalue")))
    (and j (cl-xml-vocabularies/dom:jnode-value j))))

;;; --- JNodes: the two navigator answers that need this layer (the J1
;;; queue, 2026-10-14). The JNode is src/dom/jnode.lisp; its string and its
;;; typed value are fn:string's and fn:data's rules applied to its jvalue,
;;; which src/dom cannot see. The doors that reach them ask NAV:GNODE-P.

(defmethod cl-xml-vocabularies/dom:string-value ((j cl-xml-vocabularies/dom:jnode))
  "A JNode's string: spec:fn-40#func-string “fn:string”, \"If $value is a JNode,
   the function returns the result of string(jvalue($value)). This will
   fail in the case where jvalue($value) is a map or an array\" — so it is
   fn:string of the jvalue, which owes FOTY0014 for those and XPTY0004
   for more than one item. Here rather than in src/dom/jnode.lisp because
   fn:string's rules live in this layer."
  (fn:|string| (cl-xml-vocabularies/dom:jnode-value j)))

(defmethod cl-xml-vocabularies/dom:typed-value-of ((j cl-xml-vocabularies/dom:jnode))
  "A JNode's typed value: spec:xpath-40#id-atomization “Atomization”, \"If the item is a
   JNode, its jvalue property is atomized and the result is returned\" —
   and spec:fn-40#func-data “fn:data”, \"the atomized value of its jvalue property
   is appended to the result sequence\". So each item of the jvalue goes
   through fn:data's own rules (an array's members flattened, a map
   FOTY0013, a node's typed value, a JNode recursively) and the results
   are spliced: the answer is ALREADY ATOMIC, never wrapped again as a
   node's untypedAtomic string is. One value comes back bare and several
   as a list, as a node's typed value does — a one-item list reached
   fn:string-length whole and was measured as `(abcd)' (2026-10-14)."
  (let ((atoms (loop for item in (%items-of (cl-xml-vocabularies/dom:jnode-value j))
                     nconc (%splice-atomized (fn:|data| item)))))
    (if (cdr atoms) atoms (car atoms))))

(defmethod xpath-deep-equal-dispatch ((a cl-xml-vocabularies/dom:jnode)
                                      (b cl-xml-vocabularies/dom:jnode))
  "Two JNodes under fn:deep-equal (J5, 2026-10-15). spec:fn-40#func-deep-equal “fn:deep-equal”: `All
   the following conditions are true: $i1 is a JNode. $i2 is a JNode. The
   jvalue property of $i1 is deep-equal to the jvalue property of $i2.' —
   `The other properties of the two JNodes, such as jparent and jkey, are
   ignored.' The jvalues are compared as sequences, under the active
   collation (DEEP-EQUAL-AS-SEQUENCES-P). A JNode against any other item
   matches no condition of the section and falls to the default method,
   identity, which is false. Reached only after DEEP-EQUAL-ITEM-WITH-
   COLLATION's XNode arms, so an XNode comparison never dispatches here.
   Until now two JNodes over equal values answered false (QT4
   deep-equal-jnode-01, -03, -04)."
  (or (eq a b)
      (deep-equal-as-sequences-p (cl-xml-vocabularies/dom:jnode-value a)
                                 (cl-xml-vocabularies/dom:jnode-value b))))
