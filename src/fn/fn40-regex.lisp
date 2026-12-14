;;;; fn40-regex.lisp — fn:matching-segments (spec:fn-40#func-matching-segments “fn:matching-segments”) and fn:regex
;;;; (spec:fn-40#func-regex “fn:regex”).
;;;;
;;;; WHICH DRAFT. specs/functions-and-operators-40.xml, the QT4 CG Editor's
;;;; Draft of 15 September 2026. Both sit on the regex owners this module
;;;; has: COMPILE-PATTERN for the pattern and flags (FORX0002, FORX0001) and
;;;; XSL-ANALYZE-STRING-SEGMENTS for `the disjoint matching segments', the
;;;; partition that keeps a zero-length match.
;;;;
;;;; THE RECORDS ARE ORDINARY MAPS. fn:matching-segment-record,
;;;; fn:captured-group-record and fn:compiled-regex-record are maps of
;;;; values and function items; nothing here declares a record type.
;;;;
;;;; NAMED CAPTURING GROUPS ARE KEYED BY NAME. spec:fn-40#matching-segment-record “Record fn:matching-segment-record”: `The key for
;;;; a group that is a named capturing group is its name'. heddle's regex40
;;;; branch reports each group's name (HEDDLE:REGEX-GROUP-NAMES, asked by
;;;; REGEX-GROUP-NAMES) and %CAPTURED-GROUPS keys by it (RX2; live against
;;;; regex40 since RY1, 2026-10-13). On a heddle before regex40 `(?<' is
;;;; err:FORX0002 and no group has a name. A group captured in a lookahead
;;;; is a record like any other, its position wherever it lies: `the
;;;; captured group is not necessarily a substring of the matching segment'
;;;; (spec:fn-40#matching-segment-record “Record fn:matching-segment-record”; RY2).

(in-package #:cl-xml-vocabularies/fn)

(defun %captured-groups-map (input match names entry)
  "The map of MATCH's captured groups, keyed as F&O 4.0 keys them wherever
   it hands groups out: each captured group that participated, under its
   group number, or under its NAME (REGEX-GROUP-NAMES) when it is a named
   capturing group — `The key for a group that is a named capturing group
   is its name, supplied as an xs:string' (spec:fn-40#matching-segment-record “Record fn:matching-segment-record”) — and no key at
   all for a group that did not participate, nor for group 0. Each value is
   (funcall ENTRY VALUE START NR NAME): VALUE the captured substring of
   INPUT, START its zero-based offset. In the order of the capturing
   subexpressions.

   ONE OWNER for the keying, which two functions share and must not drift
   on: fn:matching-segments' groups (%CAPTURED-GROUPS, a record per group)
   and fn:replace's 4.0 action function's $groups (spec:fn-40#func-replace “fn:replace”: `As in
   the result of fn:matching-segments, each group is keyed by its name if
   it is a named capturing group, and by its group number otherwise'; the
   string value as xs:untypedAtomic). Split out 2026-10-18 (afl-q4 Q4B)."
  (let ((groups (heddle:match-result-groups match)))
    (xm:map-from-pairs
     (loop for nr from 1 below (length groups)
           for extent = (aref groups nr)
           for name = (and names (< nr (length names)) (aref names nr))
           when (and extent (car extent) (cdr extent))
             collect (cons (or name nr)
                           (funcall entry (subseq input (car extent) (cdr extent))
                                    (car extent) nr name))))))

(defun %captured-groups (input match &optional names)
  "The groups map of a matching segment (spec:fn-40#matching-segment-record “Record fn:matching-segment-record”): for each captured
   group that participated in MATCH, its fn:captured-group-record — value,
   one-based position `within the original input string', nr, name — under
   its group number; `A numbered key is also absent if the corresponding
   group did not participate in the match'. In the order of the capturing
   subexpressions.

   NAMES (REGEX-GROUP-NAMES) keys a named group by its name instead, and
   gives its record the name: `The key for a group that is a named
   capturing group is its name, supplied as an xs:string' (RX2,
   2026-10-13). NIL on a heddle that reports none (before regex40). The
   keying is %CAPTURED-GROUPS-MAP's."
  (%captured-groups-map
   input match names
   (lambda (value start nr name)
     (xm:map-from-pairs
      (list (cons "value" value)
            (cons "position" (1+ start))
            (cons "nr" nr)
            (cons "name" name))))))

(defun fn:|matching-segments| (value pattern &optional flags)
  "fn:matching-segments($value as xs:string?, $pattern as xs:string,
   $flags as xs:string? := \"\") as fn:matching-segment-record*
   (spec:fn-40#func-matching-segments “fn:matching-segments”)

   `If $value is the empty sequence, it is interpreted as the zero-length
   string.' `a sequence of records of type matching-segment-record, one
   for each of the disjoint matching segments of $value that matches the
   regular expression … sorted in order of ascending position': substring,
   one-based position, and the groups map of %CAPTURED-GROUPS. A
   zero-length segment is a segment (the draft's fourth example).
   err:FORX0002 and err:FORX0001 are the pattern's and the flags' own."
  (let* ((input (if value (to-xpath-string value) ""))
         (regex (to-xpath-string pattern))
         (flags (and flags (to-xpath-string flags)))
         (segments (xsl-analyze-string-segments input regex flags))
         ;; after the segments, which raise the pattern's own errors
         (names (regex-group-names regex flags)))
    (loop for (kind text match) in segments
          when (eq kind :match)
            collect (xm:map-from-pairs
                     (list (cons "substring" text)
                           (cons "position" (1+ (heddle:match-result-start match)))
                           (cons "groups" (%captured-groups input match names)))))))

(defun %regex-function (field arity body)
  "The function item FIELD of a compiled-regex-record. Each is declared `fn($s as
   xs:string …)' (spec:fn-40#compiled-regex-record “Record fn:compiled-regex-record”): $s is one string — not the empty
   sequence, which the functions they stand for would take — so anything
   else is err:XPTY0004 here. Every argument is first converted to the
   field's declared types (RECORD-FIELD-ARGUMENTS), at every *SAFETY*:
   replace's $r was not checked at all at *SAFETY* 0, and `1' reached
   fn:replace as a Lisp TYPE-ERROR (internal record of 2026-11-08)."
  (make-xpath-function-item
   :arity arity :param-types nil :return-type nil
   :body (lambda (&rest args)
           (destructuring-bind (s &rest more) (record-field-arguments "compiled-regex-record" field args)
             (let ((item (if (and (consp s) (null (cdr s))) (car s) s)))
               (unless (and item (not (consp item)) (stringp (xt:unwrap item)))
                 (coded-error "err:XPTY0004 — a compiled regex's function takes one xs:string, not ~s" s))
               (apply body (xt:unwrap item) more))))))

(defun fn:|regex| (pattern &optional flags)
  "fn:regex($pattern as xs:string, $flags as xs:string? := \"\")
   as fn:compiled-regex-record  (spec:fn-40#func-regex “fn:regex”)

   `a record, whose fields are function items that can be used to evaluate
   the regular expression in various ways' (spec:fn-40#compiled-regex-record “Record fn:compiled-regex-record”): pattern,
   flags (`the zero-length string if no flags were supplied'), and
   matches, tokenize, replace, analyze-string and matching-segments, each
   defined as the function of that name called with R?pattern and R?flags.
   The pattern and flags are judged now — err:FORX0002, err:FORX0001 —
   and COMPILE-PATTERN's cache holds the compiled form for the calls."
  (let ((regex (to-xpath-string pattern))
        (flags (if flags (to-xpath-string flags) "")))
    (compile-pattern regex flags)
    (xm:map-from-pairs
     (list (cons "pattern" regex)
           (cons "flags" flags)
           (cons "matches" (%regex-function "matches" 1 (lambda (s) (fn:|matches| s regex flags))))
           (cons "tokenize" (%regex-function "tokenize" 1 (lambda (s) (fn:|tokenize| s regex flags))))
           (cons "replace" (%regex-function "replace" 2 (lambda (s r) (fn:|replace| s regex r flags))))
           (cons "analyze-string"
                 (%regex-function "analyze-string" 1 (lambda (s) (fn:|analyze-string| s regex flags))))
           (cons "matching-segments"
                 (%regex-function "matching-segments" 1 (lambda (s) (fn:|matching-segments| s regex flags))))))))
