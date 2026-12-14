;;;; json.lisp — JSON functions for XPath 3.1 / XSLT 3.0 (F&O 3.1 §17.5).
;;;;
;;;; Self-contained recursive-descent JSON parser. The substrate
;;;; already has the destination data shapes (CL hash-tables for
;;;; XPath maps, CL vectors for XPath arrays); parse-json just
;;;; reads JSON syntax into those shapes. No external dependency.
;;;;
;;;; XPath 3.1 mapping (RFC 8259 ↔ XDM):
;;;;
;;;;   JSON object  →  XDM map (hash-table)
;;;;   JSON array   →  XDM array (vector)
;;;;   JSON string  →  CL string
;;;;   JSON number  →  CL number (integer or double)
;;;;   JSON true    →  :true   (xt:xpath-bool)
;;;;   JSON false   →  :false
;;;;   JSON null    →  NIL (empty sequence — XPath has no null literal)
;;;;
;;;; This is the canonical mapping declared in F&O §17.5.1; the
;;;; alternative (preserving null distinctly) is configurable via
;;;; options but not implemented yet.
;;;;
;;;; Deferred for now:
;;;;   - fn:json-to-xml / fn:xml-to-json (the XSLT-shaped XML
;;;;     reflection of JSON, used for streaming JSON-as-events).
;;;;   - the $options map's `liberal`, `duplicates`, `escape`,
;;;;     `fallback`, `validate` keys.

(in-package #:cl-xml-vocabularies/fn)

(define-condition json-parse-error (error)
  ((message :initarg :message :reader json-parse-error-message)
   (position :initarg :position :reader json-parse-error-position))
  (:report (lambda (c s)
             (format s "fn:parse-json [FOJS0001]: ~A (at position ~A)"
                     (json-parse-error-message c)
                     (json-parse-error-position c)))))

(defvar *json-escape-mode* nil
  "When true, parse-json RETAINS escape sequences in result strings
   rather than resolving them to characters (F&O §17.5.1 `escape`).")

(defvar *json-fallback-fn* nil
  "parse-json's `fallback`: called with the ESCAPE TEXT of an
   invalid character (e.g. the six characters \\uFFFF) and returning
   its replacement. NIL means substitute U+FFFD.")

(defun json-valid-xdm-char-p (code)
  "Can CODE appear in an XDM string? The Char production of the RUN's XML
   version minus the noncharacters — under XML 1.0 §2.2 the C0 controls other
   than tab/LF/CR are excluded; in a 1.1 run (*XML-CHARACTER-VERSION*
   \"1.1\") #x1-#x1F are characters (decision of 2026-12-08, internal record of 2026-12-08; XML 1.0
   always until then). Lone surrogates, U+FFFE/U+FFFF and the FDD0..FDEF
   block are excluded under either, and each is what parse-json's fallback
   exists for.

   Under 4.0 every permitted character is one — the whole of XML 1.1's
   Char, the C0 controls (internal record of 2026-11-14) and the noncharacters U+FDD0-U+FDEF
   and U+1FFFE ... U+10FFFF (internal record of 2026-11-15, decision of 2026-11-14) with it; U+0000,
   U+FFFE, U+FFFF and a lone surrogate still go to the fallback
   (PERMITTED-40-CHARACTER-P):
   spec:fn-40#func-parse-json “fn:parse-json” (implements)
   `Any permitted character in the input,
   whether or not it is represented in the input by means of an escape
   sequence, is represented as an unescaped character in the result.'"
  (or (and (or (= code #x9) (= code #xA) (= code #xD)
               (<= #x20 code #xD7FF)
               (<= #xE000 code #xFFFD)
               (<= #x10000 code #x10FFFF)
               (and (<= #x1 code #x1F) (string= *xml-character-version* "1.1")))
           (not (<= #xFDD0 code #xFDEF))
           (not (= (logand code #xFFFE) #xFFFE)))
      (permitted-40-character-p code)))

(defun json-escape-text (esc-char &optional hex)
  "Reconstruct the source escape sequence, which is what the
   fallback function receives and what `escape` mode emits."
  (if hex (format nil "\\u~a" hex) (format nil "\\~a" esc-char)))

(defun json-emit-escaped (buf esc-char hex)
  "escape mode: write the escape sequence back out verbatim."
  (write-string (json-escape-text esc-char hex) buf))

(defun json-handle-invalid (buf esc-char hex)
  "An escape denoting a character XDM cannot hold: substitute the
   fallback's result, or U+FFFD."
  (let ((text (json-escape-text esc-char hex)))
    (if *json-fallback-fn*
        (write-string
          (cl-xml-vocabularies/fn::to-xpath-string
            (%json-fallback-result
             (funcall (coerce-to-xpath-function *json-fallback-fn*) text)))
          buf)
        (write-char (code-char #xFFFD) buf))))

(defun %json-fallback-result (result)
  "RESULT, what the fallback function returned, converted to the option's
   declared result type by the function conversion rules, as the option
   conventions require in both versions:
   spec:fn-31#options (implements) “converted to this required type using the function conversion rules XP31” — and `A type error also occurs if this conversion delivers a coerced function whose invocation fails with a type error';
   spec:fn-31#func-parse-json (implements) “Type: function(xs:string) as xs:string” — 3.1's type, which fn:json-to-xml's fallback has too;
   spec:fn-40#func-parse-json (implements) “Type: (fn($escape as xs:string) as xs:anyAtomicType)?” — 4.0 widens the result type to any atomic value; the cardinality is unchanged.
   So in EVERY version RESULT is atomized (a node to its typed value, an
   array to its members; a map or function item is err:FOTY0013, raised by
   the atomization: QT4 fn-parse-json-737) and must then be exactly one
   atomic value, or err:XPTY0004. Under 3.1 that value must then be an
   xs:string: an xs:untypedAtomic is cast to it, an xs:anyURI promoted, a
   subtype of xs:string kept, anything else err:XPTY0004. Returns the
   converted VALUE, never RESULT: a one-item result arrives as a Lisp list
   from a named function reference (tokenize#1), and was printed into the
   string as `(…)' (internal record of 2026-10-30 H4). Until 2026-10-30 the count was checked
   only under 4.0 and before atomization, and the 3.1 type never (internal record of 2026-10-30
   R2; internal record of 2026-10-30 S2)."
  (let* ((items (let ((s (as-xpath-sequence result)))
                  (if (listp s) s (list s))))
         (atomized (loop for it in items
                         nconc (let ((d (fn:|data| it)))
                                 (cond ((null d) nil)
                                       ((listp d) (copy-list d))
                                       (t (list d))))))
         (v40 (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)))
    (unless (= (length atomized) 1)
      (coded-error "err:XPTY0004 — fn:parse-json: the fallback function must return one ~
              atomic value (~a), not ~d"
             (if v40 "fn($escape as xs:string) as xs:anyAtomicType" "function(xs:string) as xs:string")
             (length atomized)))
    (let* ((a (first atomized))
           (type (xt:xpath-type-of a)))
      (cond (v40 a)
            ((eq type :untypedAtomic) (xt:tv-value a))
            ((eq type :anyURI) (to-xpath-string a))
            ((xt:xpath-subtype-p type :string) a)
            (t (coded-error "err:XPTY0004 — fn:parse-json: the fallback function returned ~
                       an xs:~a where function(xs:string) as xs:string requires an xs:string"
                      (xt:xpath-type-name type)))))))

(defvar *json-number-format* :double
  "parse-json's `number-format' option (spec:fn-40#func-parse-json “fn:parse-json”) as a keyword:
   :double (the default, and F&O 3.1's only reading), :decimal or
   :adaptive — read by JSON-READ-NUMBER, bound per call by
   FN:|PARSE-JSON| from %JSON-NUMBER-FORMAT-OPTION (C4c).")

(defvar *json-null* nil
  "parse-json's `null' option (spec:fn-40#func-parse-json “fn:parse-json”): the item that represents
   the JSON null value; NIL, the empty sequence, by default — read by
   JSON-READ-VALUE, bound per call by FN:|PARSE-JSON| (C4c).")

(defvar *json-duplicates* "use-first"
  "Duplicate-key policy for the JSON reader, bound per parse-json
   call from $options (F&O §17.5.1; default use-first).")

(defvar *json-to-xml-duplicates* "retain"
  "fn:json-to-xml's duplicate-key policy (F&O 3.1 §17.5.3): reject,
   use-first or retain; the default is retain unless `validate' is true,
   then reject.")

(defvar *json-to-xml-validator* nil
  "A function of one argument — fn:json-to-xml's result document — that
   schema-validates it against F&O 3.1 C.2's schema for the
   http://www.w3.org/2005/xpath-functions namespace and returns it
   TYPED, or NIL when no validator is installed. The `validate' option
   (F&O 3.1 §17.5.3: \"the resulting XML document is to be validated
   against the schema … with the effect that the nodes acquire type
   annotations\") calls it. Installed by the XSLT layer, which owns the
   annotation hooks (SCHEMA-VALIDATION-ANNOTATE-HOOK); this layer does
   not depend on the schema validator. Until 2026-10-05 `validate' was
   checked and otherwise ignored (XSLT30TS json-to-xml-typed-001..007).")

(defparameter +json-boolean-options+ '("liberal" "escape")
  "The $options keys F&O 3.1 types as xs:boolean.

   `duplicates` is a string enumeration and is checked where it is
   read; `fallback` is a function item. These two are the boolean ones,
   and they are named here rather than inline so that adding an option
   is one edit, not two in different files.")

(defun %json-boolean-option (options key &optional function)
  "The xs:boolean option KEY of a JSON function's OPTIONS (a map, or a one-item sequence of
   one): :TRUE or :FALSE as the value converts, NIL when the map does not give the key.
   spec:fn-31#options “1.5 Options”: `The value that is actually supplied in the map is
   converted to this required type using the function conversion rules' — by the converter
   every option shares (%OPTION-COERCED; for xs:boolean the 3.1 rules and 4.0's coercion
   rules agree): a node or an xs:untypedAtomic is cast (FORG0001 where it does not), an
   array is its members, a map or a function FOTY0013, any other value, () or two items
   XPTY0004 (internal record of 2026-12-06). FUNCTION, when given, is named in a refusal's message (internal record of 2026-12-06)."
  (let ((map (if (and (consp options) (null (cdr options))) (car options) options)))
    (when (xm:xdm-map-p map)
      (multiple-value-bind (v present) (%option-coerced map key "xs:boolean" function)
        (when present
          (if (member (xt:unwrap (if (and (consp v) (null (cdr v))) (car v) v)) '(:true t))
              :true
              :false))))))

(defun %require-boolean-json-options (options &key (function "fn:parse-json")
                                                   (keys +json-boolean-options+))
  "Convert every boolean-typed JSON option KEYS that OPTIONS gives to xs:boolean
   (%JSON-BOOLEAN-OPTION), so a value the conversion refuses is its error before any other
   check. Silent on keys this specification does not define.

   XPTY0004, NOT FOJS0005, and the specification says why: `This will result in an error
   (typically [err:XPTY0004]) if conversion of the supplied value to the required type is
   not possible' (spec:fn-31#options “1.5 Options”) — a wrong-typed value for a KNOWN
   option is a conversion failure; FOJS0005 is for an invalid ENTRY (fn-parse-json-938,
   json-doc-error-012..015, json-to-xml-error-019/023/024/025, xml-to-json-059). The
   required type is a SINGLE xs:boolean: () and two items are XPTY0004
   (json-to-xml-error-023/024). Until 2026-12-06 this was a reading of its own — the item
   true() or false() and nothing else — so an xs:untypedAtomic, a node, or an array that
   converts was XPTY0004, one that does not cast XPTY0004 for FORG0001, a map or a function
   XPTY0004 for FOTY0013 (internal record of 2026-12-06, decision of 2026-12-05). FUNCTION is named in a refusal's
   message (internal record of 2026-12-06, decision of 2026-12-06)."
  (dolist (key keys)
    (%json-boolean-option options key function)))

(defun %json-number-format-option (options)
  "parse-json's number-format option, under 4.0 — spec:fn-40#func-parse-json “fn:parse-json”: `Type:
   enum(\"double\", \"decimal\", \"adaptive\") Default: \"double\"'; a value
   outside the enumeration fails the type, err:XPTY0004 (%OPTION-STRING).
   Below 4.0 the key is not one F&O 3.1 describes, and \"double\" holds
   (C4c, 2026-10-19)."
  (let* ((members '("double" "decimal" "adaptive"))
         (value (and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
                     (xm:xdm-map-p options)
                     (%option-string options "number-format" "fn:parse-json" members))))
    (if value
        (nth (position value members :test #'string=) '(:double :decimal :adaptive))
        :double)))

(defun %json-null-option (options)
  "parse-json's null option, under 4.0 — spec:fn-40#func-parse-json “fn:parse-json”: `Determines how
   the JSON null value should be represented. Type: item()? Default: ()';
   two or more items fail the type, err:XPTY0004. Below 4.0 JSON null is
   the empty sequence (C4c, 2026-10-19)."
  (when (and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
             (xm:xdm-map-p options))
    (multiple-value-bind (v present) (xm:map-lookup options "null")
      (when present
        (let ((items (cond ((listp v) v)
                           ((seq:xpath-range-p v) (seq:materialize v))
                           (t (list v)))))
          (when (cdr items)
            (coded-error "err:XPTY0004 — fn:parse-json: the option \"null\" must be one item or ~
                    none (item()?), not ~d items" (length items)))
          (first items))))))

(defun fn:|parse-json| (s &optional options)
  "fn:parse-json($json-text as xs:string?, $options as map(*)?)
                  => item()?

   Parse $json-text into an XDM map/array/atomic per F&O §17.5.1.
   Returns the empty sequence when $json-text is the empty sequence.
   $options: `duplicates` honored (use-first — the spec default,
   found via QT3 json-doc-018 whose fixture is {a:3,b:4,a:5} with
   expected a:3 — use-last, reject => FOJS0003; unknown =>
   FOJS0005). liberal/escape/fallback still TODO.

   Under 4.0 an undescribed option is XPTY0004 (%OPTIONS-MAP-40, X45a);
   below it F&O 3.1's `It is not an error if the options map contains
   options with names other than those described' still holds."
  (%options-map-40 options "parse-json" "fn:parse-json")
  (let* ((options (if (and (consp options) (null (cdr options)))
                      (car options)
                      options))
         ;; `duplicates', `Type: xs:string', converted by the converter every option shares
         ;; (%OPTION-STRING over %OPTION-COERCED): ['use-last'] is 'use-last', () XPTY0004,
         ;; a map FOTY0013; a string naming no policy FOJS0005 below. Until 2026-12-06 it
         ;; was read by hand (%JSON-STRING-OPTION): an array, two strings, a number or a
         ;; boolean FOJS0005, () the default (internal record of 2026-12-06, decision of 2026-12-06)
         (dup (or (and (xm:xdm-map-p options)
                       (%option-string options "duplicates" "fn:parse-json"))
                  "use-first")))
    (unless (member dup '("use-first" "use-last" "reject") :test #'equal)
      (error "err:FOJS0005 — fn:parse-json: invalid duplicates option: ~s" dup))
    ;; THE BOOLEAN-TYPED OPTIONS ARE VALIDATED EVEN WHERE THEIR EFFECT
    ;; IS NOT IMPLEMENTED. F&O 3.1: "An error is raised [err:FOJS0005]
    ;; if the value of $options includes an entry whose key is defined
    ;; in this specification, and whose value is not a permitted value
    ;; for that key." `liberal` is such a key, so a non-boolean is an
    ;; error whether or not we act on a boolean — and `duplicates` two
    ;; lines up was already refusing its bad values while its siblings
    ;; took anything. Found 2026-08-29 by the F&O 3.1 appendix sweep:
    ;; `parse-json('{"a":1}', map{'liberal':'not-a-boolean'})` parsed
    ;; happily where the sibling option raises.
    ;;
    ;; An UNKNOWN key is still accepted in silence, which the same
    ;; appendix requires in the very next breath: "It is not an error
    ;; if the options map contains options with names other than those
    ;; described in this specification." Validate the DEFINED keys and
    ;; only those — the two rules are one sentence apart and it is easy
    ;; to implement one of them twice.
    (%require-boolean-json-options options)
    (let* ((esc (eq (%json-boolean-option options "escape") :true))
           (fb (let ((f (and (xm:xdm-map-p options)
                             (xm:map-lookup options "fallback"))))
                 (if (consp f) (car f) f))))
      (%require-json-fallback fb "fn:parse-json")
      (when (and esc fb)
        (error "err:FOJS0005 — fn:parse-json: escape and fallback are mutually exclusive"))
      (let ((*json-duplicates* dup)
            (*json-escape-mode* esc)
            (*json-fallback-fn* fb)
            (*json-number-format* (%json-number-format-option options))
            (*json-null* (%json-null-option options)))
      (cond
        ((null s) nil)
        ((stringp s)
         (setf s (json-strip-bom s))
         (multiple-value-bind (val pos) (json-read-value s 0 (length s))
           (let ((trailing (json-skip-whitespace s pos (length s))))
             (when (< trailing (length s))
               (error 'json-parse-error
                      :message "unexpected trailing content"
                      :position trailing))
             val)))
        (t (error 'json-parse-error
                  :message (format nil "expected string, got ~S" s)
                  :position 0)))))))

;;; --- Recursive-descent parser ---------------------------------------

(defun json-strip-bom (s)
  "S without a leading byte order mark: fn:parse-json and fn:json-to-xml
   both take \"an optional byte order mark (which is ignored)\" (F&O 3.1
   §17.5.1, §17.5.3; QT3 json-to-xml-015)."
  (if (and (stringp s) (plusp (length s)) (char= (char s 0) (code-char #xFEFF)))
      (subseq s 1)
      s))

(defun json-skip-whitespace (s i n)
  "Advance past JSON-permitted whitespace (space / tab / LF / CR)."
  (loop while (and (< i n)
                   (member (char s i) '(#\Space #\Tab #\Newline #\Return)))
        do (incf i))
  i)

(defun json-digit-p (c)
  "Is C a JSON digit? F&O 3.1 §17.5.1 reads RFC 7159's grammar, whose
   DIGIT is ABNF's %x30-39 — ASCII only. DIGIT-CHAR-P answers for every
   Unicode decimal digit, so until 2026-10-08 the fullwidth `１' (U+FF11)
   parsed as the number 1 (JSONTestSuite n_number_U+FF11_fullwidth_digit_one)."
  (char<= #\0 c #\9))

(defun json-hex-digit-p (c)
  "Is C a hex digit of a JSON \\uXXXX escape? RFC 7159's HEXDIG, ASCII only
   (see JSON-DIGIT-P): DIGIT-CHAR-P with radix 16 takes fullwidth digits too."
  (or (json-digit-p c) (char<= #\a c #\f) (char<= #\A c #\F)))

(defun json-read-value (s i n)
  "Parse one value starting at or after whitespace from position I.
   Returns (values value new-position).

   ITERATIVE, over an explicit stack of the arrays and objects still open
   (2026-10-18): RFC 7159 section 9 lets `An implementation ... set limits
   on the maximum depth of nesting', and F&O sets none, so nesting is
   bounded by the heap and not by the host's control stack. The recursive
   descent this replaced answered JSONTestSuite
   n_structure_100000_opening_arrays at SBCL's default stack with a
   STORAGE-CONDITION instead of the grammar's FOJS0001, and
   n_structure_open_array_object could kill the image outright (`Control
   stack exhausted while pseudo-atomic') — the gate's death by chance.
   A frame is (:ARRAY . items) or (:OBJECT builder key)."
  (let ((stack '()))
    (loop
      (multiple-value-bind (val end frame) (%json-open-value s i n)
        (setf i end)
        (if frame
            (push frame stack)
            (loop
              (when (null stack)
                (return-from json-read-value (values val i)))
              (multiple-value-bind (next closed-p finished)
                  (%json-frame-accept (first stack) val s i n)
                (setf i next)
                (if closed-p
                    (setf val finished stack (rest stack))
                    (return)))))))))

(defun %json-open-value (s i n)
  "The value starting at or after whitespace from I, for JSON-READ-VALUE:
   a scalar, or an empty array or object, as (values value end NIL); else
   the opening of a non-empty array or object, as (values NIL position
   frame), the position at its first member's value."
  (let ((i (json-skip-whitespace s i n)))
    (when (>= i n)
      (error 'json-parse-error
             :message "expected JSON value, got EOF"
             :position i))
    (let ((c (char s i)))
      (cond
        ((char= c #\{)
         ;; A map BUILDER, finished at the closing brace: the protocol's
         ;; key semantics (op:same-key) like every other map.
         (let ((j (json-skip-whitespace s (1+ i) n))
               (map (xm:make-map-builder)))
           (if (and (< j n) (char= (char s j) #\}))
               (values (xm:map-builder-finish map) (1+ j) nil) ; empty object
               (multiple-value-bind (key after) (%json-read-member-key s j n)
                 (values nil after (list :object map key))))))
        ((char= c #\[)
         (let ((j (json-skip-whitespace s (1+ i) n)))
           (if (and (< j n) (char= (char s j) #\]))
               (values (make-array 0) (1+ j) nil) ; empty array
               (values nil j (list :array)))))
        ((char= c #\") (json-read-string s i n))
        ((or (char= c #\-) (json-digit-p c)) (json-read-number s i n))
        ((char= c #\t) (json-read-literal s i n "true"  :true))
        ((char= c #\f) (json-read-literal s i n "false" :false))
        ((char= c #\n) (json-read-literal s i n "null"  *json-null*))
        (t (error 'json-parse-error
                  :message (format nil "unexpected character ~S" c)
                  :position i))))))

(defun %json-frame-accept (frame val s i n)
  "Give VAL, read up to I, to FRAME, the innermost open array or object of
   JSON-READ-VALUE, and read on: (values position NIL NIL) at the next
   member's value, or (values position T finished) past the closing
   bracket. An object's duplicate key follows *JSON-DUPLICATES*."
  (ecase (first frame)
    (:array
     (push val (rest frame))
     (let ((i (json-skip-whitespace s i n)))
       (cond
         ((and (< i n) (char= (char s i) #\,))
          (values (1+ i) nil nil))
         ((and (< i n) (char= (char s i) #\]))
          (values (1+ i) t (coerce (nreverse (rest frame)) 'vector)))
         (t (error 'json-parse-error
                   :message "expected ',' or ']' in array"
                   :position i)))))
    (:object
     (destructuring-bind (map key) (rest frame)
       (if (nth-value 1 (xm:map-builder-lookup map key))
           (cond
             ((equal *json-duplicates* "use-last")
              (xm:map-builder-set-value map key val))
             ((equal *json-duplicates* "reject")
              (error "err:FOJS0003 — parse-json: duplicate key ~s with duplicates=reject" key))
             (t nil))                   ; use-first: keep existing
           (xm:map-builder-put map key val))
       (let ((i (json-skip-whitespace s i n)))
         (cond
           ((and (< i n) (char= (char s i) #\,))
            (multiple-value-bind (next after) (%json-read-member-key s (1+ i) n)
              (setf (third frame) next)
              (values after nil nil)))
           ((and (< i n) (char= (char s i) #\}))
            (values (1+ i) t (xm:map-builder-finish map)))
           (t (error 'json-parse-error
                     :message "expected ',' or '}' in object"
                     :position i))))))))

(defun %json-read-member-key (s i n)
  "An object member's key and its colon, from I: (values key position),
   the position just past the colon."
  (let ((i (json-skip-whitespace s i n)))
    (unless (and (< i n) (char= (char s i) #\"))
      (error 'json-parse-error
             :message "expected string key"
             :position i))
    (multiple-value-bind (key end) (json-read-string s i n)
      (let ((i (json-skip-whitespace s end n)))
        (unless (and (< i n) (char= (char s i) #\:))
          (error 'json-parse-error
                 :message "expected ':' after object key"
                 :position i))
        (values key (1+ i))))))

(defun json-special-code-p (code)
  "F&O 3.1 §17.5.1/§17.5.3 `escape': the codepoints that are \"special\"
   — x00-x1F, x7F-x9F, any codepoint not a valid XML character
   (unpaired surrogates included), and the backslash itself."
  (or (<= 0 code #x1F) (<= #x7F code #x9F) (= code #x5C)
      (not (json-valid-xdm-char-p code))))

(defun json-write-escaped-mode-char (buf code)
  "Escape mode: CODE as the result represents it — a special codepoint as
   a two-character escape where one exists (\\\\ \\b \\f \\n \\r \\t),
   else \\uXXXX; any other codepoint as the character itself, \"whether
   or not [it was] represented using [a JSON escape] in the input\"."
  (cond ((not (json-special-code-p code)) (write-char (code-char code) buf))
        (t (let ((short (case code
                          (#x5C "\\\\") (#x08 "\\b") (#x0C "\\f")
                          (#x0A "\\n") (#x0D "\\r") (#x09 "\\t"))))
             (if short
                 (write-string short buf)
                 (format buf "\\u~4,'0X" code))))))

(defun json-refuse-unescaped-control (s i)
  "FOJS0001 for the character at I of S, met RAW inside a JSON string, when
   it is a control character U+0000..U+001F. F&O 3.1 §17.5.1 takes \"a
   string that conforms to the grammar of JSON-text in [RFC 7159]\" and
   raises FOJS0001 when the input does not, and that grammar's
   `unescaped = %x20-21 / %x23-5B / %x5D-10FFFF' (RFC 7159 section 7)
   admits no control character unescaped: a TAB in a string is `\\t' or
   nothing. Until 2026-10-08 a raw TAB, LF or CR was kept (JSONTestSuite
   n_string_unescaped_tab, n_string_unescaped_newline). `liberal' may
   accept the deviation, and this implementation does not: every liberal
   case in the corpus accepts FOJS0001."
  (error 'json-parse-error
         :message (format nil "unescaped control character U+~4,'0X in a string"
                          (char-code (char s i)))
         :position i))

(defun json-handle-raw-invalid (buf code)
  "A RAW codepoint CODE inside a JSON string that is no XML character
   (XML-CHAR-CODE-P) — reachable only through fn:json-doc, whose resource
   may carry one, since an xs:string cannot: F&O 3.1 §17.5.2 has json-doc
   replace \"such characters by the equivalent JSON escape sequence prior
   to parsing\", so it reaches the fallback as that escape (`\\uFFFF'),
   exactly as the escaped spelling would. Every such codepoint is in the
   BMP, so the escape is one \\uXXXX. Until 2026-10-08 json-doc refused the
   resource with FOUT1190 instead (JSONTestSuite
   y_string_nonCharacterInUTF-8_U+FFFF)."
  (json-handle-invalid buf nil (format nil "~4,'0X" code)))

(defun json-read-string (s i n)
  "Read a \"...\"-delimited string starting at the opening quote.
   Handles standard JSON escapes including \\uXXXX.

   ESCAPE MODE (*JSON-ESCAPE-MODE*) follows F&O 3.1 §17.5.1: every
   character is decoded and then written by JSON-WRITE-ESCAPED-MODE-CHAR —
   a SPECIAL codepoint escaped, any other as itself, however the input
   spelled it. Until 2026-10-02 escape mode retained every escape exactly
   as written: `\\\"' stayed `\\\"' and `\\u0020' stayed `\\u0020', while
   a raw TAB stayed a raw TAB (QT3 json-to-xml-049)."
  (incf i)                                  ; skip opening "
  (let ((buf (make-string-output-stream)))
    (flet ((emit (code &optional esc-char hex)
             ;; one place decides: the escape-mode spelling, the
             ;; character, or the fallback for an XDM-invalid one —
             ;; which receives the escape AS WRITTEN (`\b', `\uDEAD')
             (cond
               (*json-escape-mode* (json-write-escaped-mode-char buf code))
               ((json-valid-xdm-char-p code) (write-char (code-char code) buf))
               (t (json-handle-invalid buf esc-char hex)))))
      (loop while (< i n) do
        (let ((c (char s i)))
          (cond
            ((char= c #\")
             (return (values (get-output-stream-string buf) (1+ i))))
            ((char= c #\\)
             (incf i)
             (when (>= i n)
               (error 'json-parse-error
                      :message "unterminated escape"
                      :position i))
             (let ((esc (char s i)))
               (case esc
                 (#\" (emit #x22))
                 (#\\ (emit #x5C))
                 (#\/ (emit #x2F))
                 (#\b (emit #x08 esc))
                 (#\f (emit #x0C esc))
                 (#\n (emit #x0A esc))
                 (#\r (emit #x0D esc))
                 (#\t (emit #x09 esc))
                 (#\u
                  (when (> (+ i 5) n)
                    (error 'json-parse-error
                           :message "truncated \\uXXXX escape"
                           :position i))
                  (let* ((hex (subseq s (1+ i) (+ i 5)))
                         (code (if (every #'json-hex-digit-p hex)
                                   (parse-integer hex :radix 16)
                                   ;; FOJS0001, not PARSE-INTEGER's own
                                   ;; error (QT3 json-to-xml-error-013/038)
                                   (error 'json-parse-error
                                          :message (format nil "\\u needs four hex digits, not ~s" hex)
                                          :position i))))
                    (cond
                      ;; a high surrogate followed by a low one is a
                      ;; PAIR denoting one astral character
                      ((and (<= #xD800 code #xDBFF)
                            (< (+ i 10) n)
                            (char= (char s (+ i 5)) #\\)
                            (char= (char s (+ i 6)) #\u)
                            (let* ((h (subseq s (+ i 7) (+ i 11)))
                                   (lo (and (every #'json-hex-digit-p h)
                                            (parse-integer h :radix 16))))
                              (and lo (<= #xDC00 lo #xDFFF))))
                       (let ((lo (parse-integer (subseq s (+ i 7) (+ i 11))
                                                :radix 16)))
                         (emit (+ #x10000 (* (- code #xD800) #x400) (- lo #xDC00)))
                         (incf i 10)))
                      (t (emit code nil hex)
                         (incf i 4)))))
                 (t (error 'json-parse-error
                           :message (format nil "unknown escape \\~C" esc)
                           :position i))))
             (incf i))
            ((< (char-code c) #x20) (json-refuse-unescaped-control s i))
            (*json-escape-mode*
             (json-write-escaped-mode-char buf (char-code c))
             (incf i))
            ((not (xml-char-code-p (char-code c)))
             (json-handle-raw-invalid buf (char-code c))
             (incf i))
            (t (write-char c buf)
               (incf i))))
        finally (error 'json-parse-error
                       :message "unterminated string"
                       :position i)))))

(defun json-scan-number (s i n)
  "The end of the JSON number starting at I: (values END HAD-FRAC
   HAD-EXP). Scanning only — json-to-xml keeps a number's LEXICAL form,
   which a conversion would lose (`23E0', `-0') or refuse (`1e400').

   Held to RFC 8259's grammar, `-? (0 | [1-9][0-9]*) (. [0-9]+)?
   ([eE] [+-]? [0-9]+)?': a leading zero before more digits, a `.' or
   an exponent with no digit after it, and a missing integer part are
   FOJS0001 (QT3 json-to-xml-error-010/029/032/033/034 — `[01]', `-00',
   `1.', `1.e2', `-.01' were accepted)."
  (let ((start i) (had-frac nil) (had-exp nil))
    (flet ((digits ()
             (let ((from i))
               (loop while (and (< i n) (json-digit-p (char s i))) do (incf i))
               (- i from)))
           (refuse (what)
             (error 'json-parse-error
                    :message (format nil "malformed number ~s: ~a"
                                     (subseq s start (min n (max (1+ i) (1+ start)))) what)
                    :position i)))
      (when (and (< i n) (char= (char s i) #\-)) (incf i))
      (let ((int-start i))
        (when (zerop (digits)) (refuse "no integer part"))
        (when (and (char= (char s int-start) #\0) (> (- i int-start) 1))
          (refuse "leading zero")))
      (when (and (< i n) (char= (char s i) #\.))
        (setf had-frac t)
        (incf i)
        (when (zerop (digits)) (refuse "no digit after the point")))
      (when (and (< i n) (char-equal (char s i) #\e))
        (setf had-exp t)
        (incf i)
        (when (and (< i n) (find (char s i) "+-")) (incf i))
        (when (zerop (digits)) (refuse "no digit in the exponent")))
      (values i had-frac had-exp))))

(defun json-read-number (s i n)
  "Read a JSON number — its extent JSON-SCAN-NUMBER's — as the xs:double
   F&O 3.1 §17.5.1 makes of it: \"A JSON number is converted to an
   xs:double value using the rules for casting from xs:string to
   xs:double.\" So through the cast's own owner, XN:PARSE-XNUM-DOUBLE: a
   magnitude past the double range is INF or -INF, as xs:double('1e400')
   is, and one below it zero.

   Until 2026-10-08 a number with a fraction or exponent went to the CL
   reader, which refused an overflow with READER-IMPOSSIBLE-NUMBER-ERROR
   (JSONTestSuite i_number_huge_exp, i_number_real_pos_overflow,
   i_number_real_neg_overflow, i_number_pos_double_huge_exp,
   i_number_neg_int_huge_exp), and one without either stayed an
   xs:integer, so parse-json('1') instance of xs:double was false."
  (let* ((end (json-scan-number s i n))
         (lexical (subseq s i end))
         (v (xn:parse-xnum-double lexical)))
    (flet ((as-double (v)
             ;; an integer or decimal lexical form comes back RATIONAL; one
             ;; too large for a double (400 digits, no exponent) is INF as
             ;; the cast's
             ;; the cast's, by xnum's own conversion (internal record of 2026-12-08, decision of 2026-12-08)
             (if (rationalp v) (xn:rational-to-float v 'double-float) v)))
      (values (if (eq *json-number-format* :double)
                  (as-double v)
                  (%json-number-40 lexical v #'as-double))
              end))))

(defun %json-number-40 (lexical v as-double)
  "The value of a JSON number LEXICAL (V its rational, or double, reading)
   under parse-json's 4.0 number-format *JSON-NUMBER-FORMAT* :decimal or
   :adaptive (spec:fn-40#func-parse-json “fn:parse-json”): `If the input is a string in the
   lexical space of xs:decimal then it is cast to xs:decimal following the
   XPath casting rules. If the resulting xs:decimal has a datum in the
   value space of xs:integer then the result is coerced to xs:integer'; a
   number in exponential notation is, for \"decimal\", `first cast to
   xs:double and the resulting xs:double is then cast to xs:decimal', and
   for \"adaptive\" `cast to xs:double' (C4c, 2026-10-19)."
  (let ((exponential (find-if (lambda (c) (char-equal c #\e)) lexical)))
    (cond ((and exponential (eq *json-number-format* :adaptive))
           (funcall as-double v))
          (exponential
           (let ((d (funcall as-double v)))
             (if (floatp d)
                 (let ((r (rational d))) (xn:make-xpath-decimal r (xn:decimal-scale-of r)))
                 d)))
          ;; the exact decimal of the lexical form — V is PARSE-XNUM's
          ;; reading, a double for `1.50'
          (t (let* ((d (xn:parse-decimal-string lexical))
                    (r (xn:xpath-decimal-value d)))
               (if (integerp r) r d))))))

(defun json-read-literal (s i n literal value)
  "Match the keyword LITERAL at position I; return VALUE on success."
  (let ((end (+ i (length literal))))
    (cond
      ((and (<= end n) (string= s literal :start1 i :end1 end))
       (values value end))
      (t (error 'json-parse-error
                :message (format nil "expected '~A'" literal)
                :position i)))))

;;; ===================================================================
;;; JSON <-> XML conversion (F&O §17.5.3 / §17.5.4) — gap-38, the
;;; json/xdm boundary's document doors. The canonical fn-namespace
;;; vocabulary: map/array/string/number/boolean/null with key
;;; attributes. Serialization goes value -> vocab-XML STRING ->
;;; the document parse door (same route as fn:parse-xml), so the
;;; result navigates identically to any parsed document.
;;; ===================================================================

(defun %fn-xml-escape (s &optional attr-p)
  "S as XML character data for markup that is PARSED again. A CR must be
   a character reference — the parser would otherwise normalize it to LF
   (XML 1.0 §2.11), so json-to-xml('\"\\r\"') lost it (QT3
   json-to-xml-048) — and in an attribute TAB and LF too (XML 1.0
   §3.3.3 normalizes them to spaces). A C0 control the 4.0 rule permits,
   and the characters a 1.1 reading would change, are references
   (WRITE-REPARSED-REFERENCE; read back by PARSE-REPARSED-MARKUP)."
  (with-output-to-string (out)
    (loop for c across s do
      (unless (write-reparsed-reference c out)
        (case c
          (#\< (write-string "&lt;" out))
          (#\> (write-string "&gt;" out))
          (#\& (write-string "&amp;" out))
          (#\" (if attr-p (write-string "&quot;" out) (write-char c out)))
          (#\Return (write-string "&#13;" out))
          (#\Tab (if attr-p (write-string "&#9;" out) (write-char c out)))
          (#\Newline (if attr-p (write-string "&#10;" out) (write-char c out)))
          (t (write-char c out)))))))

(defun %json-to-fn-xml (s i n out key root-attrs)
  "Write the JSON value at I in S as F&O 3.1 §17.5.3 fn-vocabulary XML
   markup on OUT (NIL discards it — a `use-first' duplicate); return the
   position after the value. KEY is its map key or NIL; ROOT-ATTRS is
   the namespace declaration on the outermost element, \"\" below it.

   A walk over the JSON TEXT, not over parse-json's value, because the
   mapping is defined on the text and the value had lost three things:
   a number's lexical form (`23E0' became 23), duplicate keys (a hash
   table cannot retain them — and `retain' is json-to-xml's default),
   and where the `escaped' / `escaped-key' attributes belong (QT3
   json-to-xml-018/019/021/030/031/033/049, 2026-10-02).

   ITERATIVE, like JSON-READ-VALUE and for its reason (2026-10-18): the
   open maps and arrays are an explicit stack of frames (kind out seen),
   so nesting is bounded by the heap, not the host's control stack."
  (let ((stack '()))
    (loop
      (multiple-value-bind (end frame member-key member-out)
          (%json-open-fn-xml s i n out key root-attrs)
        (setf i end root-attrs "")
        (if frame
            (setf stack (cons frame stack) key member-key out member-out)
            (loop
              (when (null stack)
                (return-from %json-to-fn-xml i))
              (multiple-value-bind (next closed-p member-key member-out)
                  (%json-fn-xml-after-member s i n (first stack))
                (setf i next)
                (if closed-p
                    (setf stack (rest stack))
                    (progn (setf key member-key out member-out)
                           (return))))))))))

(defun %json-open-fn-xml (s i n out key root-attrs)
  "The value at or after I for %JSON-TO-FN-XML, its start written on OUT:
   a scalar, or an empty map or array, whole, as (values end NIL); else
   the opening of a non-empty one, as (values position frame key out), at
   its first member's value with that member's key and stream."
  (let ((i (json-skip-whitespace s i n)))
    (when (>= i n)
      (error 'json-parse-error :message "expected JSON value, got EOF" :position i))
    (let ((c (char s i))
          (attrs (format nil "~a~@[ key=\"~a\"~]~:[~; escaped-key=\"true\"~]"
                         root-attrs (and key (%fn-xml-escape key t))
                         (and key *json-escape-mode* (find #\\ key)))))
      (flet ((w (fmt &rest args) (when out (apply #'format out fmt args)))
             (open-container (kind close)
               (let ((j (json-skip-whitespace s (1+ i) n)))
                 (cond ((and (< j n) (char= (char s j) close))
                        (when out (format out "</~(~a~)>" kind))
                        (values (1+ j) nil))
                       ((eq kind :map)
                        ;; Duplicate keys are compared as the result spells
                        ;; them; SEEN was a list searched by MEMBER, quadratic
                        ;; in an object's width.
                        (let ((frame (list :map out (make-hash-table :test #'equal))))
                          (multiple-value-bind (next k k-out) (%json-fn-xml-member s j n frame)
                            (values next frame k k-out))))
                       (t (values j (list :array out nil) nil out))))))
        (cond
          ((char= c #\{)
           (w "<map~a>" attrs)
           (open-container :map #\}))
          ((char= c #\[)
           (w "<array~a>" attrs)
           (open-container :array #\]))
          ((char= c #\")
           (multiple-value-bind (str end) (json-read-string s i n)
             (w "<string~a~:[~; escaped=\"true\"~]>~a</string>"
                attrs (and *json-escape-mode* (find #\\ str)) (%fn-xml-escape str))
             (values end nil)))
          ((or (char= c #\-) (json-digit-p c))
           (let ((end (json-scan-number s i n)))
             (w "<number~a>~a</number>" attrs (subseq s i end))
             (values end nil)))
          ((char= c #\t)
           (w "<boolean~a>true</boolean>" attrs)
           (values (nth-value 1 (json-read-literal s i n "true" :true)) nil))
          ((char= c #\f)
           (w "<boolean~a>false</boolean>" attrs)
           (values (nth-value 1 (json-read-literal s i n "false" :false)) nil))
          ((char= c #\n)
           (w "<null~a/>" attrs)
           (values (nth-value 1 (json-read-literal s i n "null" nil)) nil))
          (t (error 'json-parse-error
                    :message (format nil "unexpected character ~S" c)
                    :position i)))))))

(defun %json-fn-xml-member (s i n frame)
  "A member key of FRAME's map and its colon, from I: (values position key
   out), OUT the stream for the member's value. Duplicate keys — compared
   as the result spells them, so in escaped form under `escape' (F&O 3.1
   §17.5.3) — follow *JSON-TO-XML-DUPLICATES*: retain, use-first (the
   member is discarded, OUT NIL), or reject (FOJS0003)."
  (destructuring-bind (map-out seen) (rest frame)
    (let ((i (json-skip-whitespace s i n)))
      (unless (and (< i n) (char= (char s i) #\"))
        (error 'json-parse-error :message "expected string key" :position i))
      (multiple-value-bind (k k-end) (json-read-string s i n)
        (setf i (json-skip-whitespace s k-end n))
        (unless (and (< i n) (char= (char s i) #\:))
          (error 'json-parse-error :message "expected ':' after object key" :position i))
        (let ((dup (gethash k seen)))
          (when (and dup (equal *json-to-xml-duplicates* "reject"))
            (error "err:FOJS0003 — json-to-xml: duplicate key ~s with duplicates=reject" k))
          (setf (gethash k seen) t)
          (values (1+ i) k
                  (if (and dup (equal *json-to-xml-duplicates* "use-first"))
                      nil
                      map-out)))))))

(defun %json-fn-xml-after-member (s i n frame)
  "Past a member of FRAME, the innermost open map or array of
   %JSON-TO-FN-XML, at I: (values position NIL key out) at the next
   member's value, or (values position T) past the closing bracket, its
   end tag written on the frame's stream."
  (let ((i (json-skip-whitespace s i n))
        (out (second frame)))
    (multiple-value-bind (close name what)
        (if (eq (first frame) :map)
            (values #\} "</map>" "expected ',' or '}' in object")
            (values #\] "</array>" "expected ',' or ']' in array"))
      (cond ((and (< i n) (char= (char s i) #\,))
             (if (eq (first frame) :map)
                 (multiple-value-bind (next k k-out) (%json-fn-xml-member s (1+ i) n frame)
                   (values next nil k k-out))
                 (values (1+ i) nil nil out)))
            ((and (< i n) (char= (char s i) close))
             (when out (write-string name out))
             (values (1+ i) t))
            (t (error 'json-parse-error :message what :position i))))))

(defun %require-json-fallback (fb who)
  "XPTY0004 unless FB, the `fallback' option of WHO (fn:parse-json,
   fn:json-to-xml; fn:json-doc through parse-json), is absent or a
   function of arity 1: its required type is function(xs:string) as
   xs:string, and a value of another type — a string, a two-argument
   function — fails the function conversion rules before its value is
   judged. The one check for both doors: json-to-xml took any function
   and parse-json took anything until 2026-10-07 (QT3 json-doc-error-
   016 `fallback':'dummy', -026 concat#2; json-to-xml-error-028). A map
   or an array, though a function of arity 1, is refused as before."
  (when (and fb
             (not (and (function-item-p fb) (not (xm:xdm-map-p fb))
                       ;; an ARRAY item, not a string (both are vectors)
                       (not (and (vectorp fb) (not (stringp fb))))
                       (eql (fn:|function-arity| fb) 1))))
    (coded-error "err:XPTY0004 — ~a: option \"fallback\" requires a function(xs:string) as xs:string, got ~a"
           who (message-value fb))))

(defun %refuse-json-to-xml-options (options opt dup esc fb validate)
  "fn:json-to-xml's option checks (F&O 3.1 §17.5.3), in the order the
   specification's errors apply: each option's REQUIRED TYPE first —
   XPTY0004 under the function conversion rules — then the permitted
   VALUES (FOJS0005). OPT reads one option, unwrapping a singleton.
   Answers DUP, unwrapped to a string. Extracted from FN:|JSON-TO-XML|
   (the CC band) on 2026-10-05, when the type checks were added. OPT, kept
   for the caller, is no longer read here (internal record of 2026-12-06)."
  (declare (ignore opt))
  ;; `validate' is xs:boolean too, for json-to-xml (F&O 3.1 §17.5.3's
  ;; option table) — json-to-xml-error-022/023/024: (), a pair, a string
  (%require-boolean-json-options options :function "fn:json-to-xml"
                                         :keys (cons "validate" +json-boolean-options+))
  ;; the REQUIRED TYPES of the other two, under the function conversion
  ;; rules, before a value is judged (FOJS0005 is for a string that names no
  ;; policy): `duplicates' xs:string, converted where it is read
  ;; (%OPTION-STRING in FN:|JSON-TO-XML|, internal record of 2026-12-06: json-to-xml-duplicates-005
  ;; passes true(), XPTY0004 there), `fallback' function(xs:string) as
  ;; xs:string (json-to-xml-error-028 the string 'dummy')
  (%require-json-fallback fb "fn:json-to-xml")
  (let ((dup (if (stringp dup) dup (xt:unwrap dup))))
    (unless (member dup '("reject" "use-first" "retain") :test #'equal)
      (error "err:FOJS0005 — fn:json-to-xml: invalid duplicates option: ~s" dup))
    (when (and esc fb)
      (error "err:FOJS0005 — fn:json-to-xml: escape and fallback are mutually exclusive"))
    ;; a validated result cannot hold duplicate keys (QT3 error-042)
    (when (and validate (equal dup "retain"))
      (error "err:FOJS0005 — fn:json-to-xml: validate=true() with duplicates=retain"))
    dup))

(defun fn:|json-to-xml| (s &optional options)
  "fn:json-to-xml($json-text as xs:string?, $options?) =>
   document-node()? — F&O 3.1 §17.5.3, by %JSON-TO-FN-XML's walk over
   the text. Options: `duplicates' (reject | use-first | retain;
   default retain, or reject when `validate' is true — FOJS0005 for any
   other value), `escape', `fallback' (FOJS0005 together), and the
   boolean-typed options validated as parse-json validates them. Under
   4.0 an undescribed option is XPTY0004 (%OPTIONS-MAP-40, X45a)."
  (%options-map-40 options "json-to-xml" "fn:json-to-xml")
  (let* ((options (if (and (consp options) (null (cdr options))) (car options) options))
         (opt (lambda (name)
                (let ((v (and (xm:xdm-map-p options) (xm:map-lookup options name))))
                  (if (and (consp v) (null (cdr v))) (car v) v))))
         ;; the boolean options as they convert (%JSON-BOOLEAN-OPTION, internal record of 2026-12-06); a value
         ;; the conversion refuses is its error here, before the other checks
         (validate (eq (%json-boolean-option options "validate") :true))
         ;; `duplicates', `Type: xs:string', converted (%OPTION-STRING; internal record of 2026-12-06)
         (dup (or (and (xm:xdm-map-p options)
                       (%option-string options "duplicates" "fn:json-to-xml"))
                  (if validate "reject" "retain")))
         (esc (eq (%json-boolean-option options "escape") :true))
         (fb (funcall opt "fallback")))
    (setf dup (%refuse-json-to-xml-options options opt dup esc fb validate))
    (when s
      (setf s (json-strip-bom s))
      (let ((*json-to-xml-duplicates* dup)
            (*json-escape-mode* esc)
            (*json-fallback-fn* fb)
            (n (length s))
            (body (make-string-output-stream)))
        (let ((end (%json-to-fn-xml s 0 n body nil
                                    " xmlns=\"http://www.w3.org/2005/xpath-functions\"")))
          (let ((trailing (json-skip-whitespace s end n)))
            (when (< trailing n)
              (error 'json-parse-error :message "unexpected trailing content"
                                       :position trailing))))
        (let ((doc (parse-reparsed-markup (get-output-stream-string body))))
          ;; `validate': the result TYPED against F&O 3.1 C.2's schema,
          ;; by the validator the XSLT layer installs
          ;; (*JSON-TO-XML-VALIDATOR*); untyped as before without one
          (let ((result (if (and validate *json-to-xml-validator*)
                            (funcall *json-to-xml-validator* doc)
                            doc))
                (base (static-base-uri-string)))
            ;; F&O 3.1 §17.5.3: `The base URI of the returned document
            ;; node is taken from the static base URI of the function
            ;; call.' None was set until 2026-10-08, so base-uri() of the
            ;; result was empty (QT3 json-to-xml-041)
            (when (and base result)
              (setf (cl-xml-vocabularies/dom:base-uri result) base))
            result))))))

(defvar *json-escape-solidus* t
  "Whether a JSON string escape writes U+002F as `\\/' — THE ONE SWITCH for
   every JSON string this engine writes (%JSON-STRING-ESCAPE's default).
   True by default, as every version before 4.0 did:
   spec:ser-40#JSON_ESCAPE-SOLIDUS “JSON Output Method: escape-solidus”, `If the value is true, then the solidus character (\"/\")
   appearing in a string is escaped with a backslash (as \"\\/\"). If the
   value is false, then it is not escaped', XSLT 4.0's xsl:output `The
   default value is yes'; F&O 4.0 fn:xml-to-json's escape-solidus option,
   `Default: true'. Bound NIL by the JSON and adaptive output methods under
   escape-solidus=no (XSLT::SERIALIZE-JSON-ITEMS) and by fn:xml-to-json
   under the option false (X40a, 2026-10-16).")

(defun %json-string-escape (s &key (astral t) repertoire (escape-solidus *json-escape-solidus*))
  "S with JSON's string escapes. ASTRAL (the default, fn:xml-to-json's
   rule) writes every character above U+FFFF as a surrogate-pair escape.
   The JSON output method passes ASTRAL nil and REPERTOIRE, its encoding's
   (DOM::%ENCODING-REPERTOIRE): Serialization 3.1 §9 escapes `any other
   codepoint in the range 1-31 or 127-159 by an escape in the form \\uHHHH'
   and `Escaping is also applied to any characters that cannot be
   represented in the selected encoding', so U+10330 stays itself in UTF-8
   (QT3 Serialization-json-33) and U+20AC is \\u20AC in US-ASCII (-57)."
  (with-output-to-string (out)
    (loop for c across s do
      (case c
        (#\" (write-string "\\\"" out))
        (#\\ (write-string "\\\\" out))
        ;; F&O 3.1 §17.5.4 escapes the solidus; 4.0 makes it a choice
        ;; (*JSON-ESCAPE-SOLIDUS*)
        (#\/ (write-string (if escape-solidus "\\/" "/") out))
        (#\Backspace (write-string "\\b" out))
        (#\Page (write-string "\\f" out))
        (#\Newline (write-string "\\n" out))
        (#\Return (write-string "\\r" out))
        (#\Tab (write-string "\\t" out))
        (t
         (let ((code (char-code c)))
           (cond
             ;; C0, DEL and the C1 block must be escaped — the
             ;; previous rule stopped at #x20 and left U+007F..U+009F
             ;; raw (QT3 xml-to-json-D-014)
             ((or (< code #x20) (<= #x7F code #x9F))
              (format out "\\u~4,'0X" code))
             ;; astral characters are written as a SURROGATE PAIR:
             ;; JSON \u escapes are 16-bit, so U+1D11E is
             ;; \uD834\uDD1E (QT3 xml-to-json-D-005)
             ((and (> code #xFFFF)
                   (or astral (and repertoire (not (funcall repertoire code)))))
              (let ((v (- code #x10000)))
                (format out "\\u~4,'0X\\u~4,'0X"
                        (+ #xD800 (ash v -10))
                        (+ #xDC00 (logand v #x3FF)))))
             ((and repertoire (<= code #xFFFF) (not (funcall repertoire code)))
              (format out "\\u~4,'0X" code))
             (t (write-char c out)))))))))

(defun %jcs-string-escape (s)
  "S's characters as RFC 8785 (the JSON Canonicalization Scheme) writes
   them inside a JSON string — spec:ser-40#JSON_CANONICAL “JSON Output Method: canonical”: canonical
   `specifies whether the JSON output should be normalized to its canonical
   form, as specified by [RFC8785]' (X40a-5, 2026-10-16; with
   JCS-NUMBER-STRING and %JCS-KEY<, the three rules canonical adds).
   RFC 8785 §3.2.2.2: `If the Unicode value falls within the traditional
   ASCII control character range (U+0000 through U+001F), it MUST be
   serialized using lowercase hexadecimal Unicode notation (\\uhhhh) unless
   it is in the set of predefined JSON control characters U+0008, U+0009,
   U+000A, U+000C, or U+000D, which MUST be serialized as \\b, \\t, \\n,
   \\f, and \\r, respectively.' and `If the Unicode value is outside of the
   ASCII control character range, it MUST be serialized \"as is\" unless it
   is equivalent to U+005C (\\) or U+0022 (\"), which MUST be serialized as
   \\\\ and \\\", respectively.' — so no solidus, DEL or C1 escape (QT4
   serialize-json-210, -213). RFC 8785's lone surrogates (`MUST cause a
   compliant JCS implementation to terminate') cannot reach here: an XDM
   string holds characters, and no surrogate code point is one."
  (with-output-to-string (out)
    (loop for c across s
          for code = (char-code c)
          do (case c
               (#\" (write-string "\\\"" out))
               (#\\ (write-string "\\\\" out))
               (#\Backspace (write-string "\\b" out))
               (#\Tab (write-string "\\t" out))
               (#\Newline (write-string "\\n" out))
               (#\Page (write-string "\\f" out))
               (#\Return (write-string "\\r" out))
               (t (if (< code #x20)
                      (format out "\\u~(~4,'0x~)" code)
                      (write-char c out)))))))

(defun %jcs-shortest-digits (m)
  "For a positive finite double M: (values N DIGITS), DIGITS the decimal
   string of the S of ECMA-262 (10th edition) §7.1.12.1 under its Note 2,
   which RFC 8785 §3.2.2.3 makes normative (`including the \"Note 2\"
   enhancement'): `let n, k, and s be integers such that k ≥ 1, 10^(k-1) ≤
   s < 10^k, the Number value for s × 10^(n-k) is m, and k is as small as
   possible. If there are multiple possibilities for s, choose the value of
   s for which s × 10^(n-k) is closest in value to m. If there are two such
   possible values of s, choose the one that is even.' Exact rational
   arithmetic: the Number value for a decimal is M exactly when it lies
   inside M's rounding interval (the halfway points to its neighbours,
   closed when M's significand is even), and the nearest s of each length
   is ROUND's — half to even. SBCL's printer is neither shortest for a
   subnormal nor even on a tie (5e-324, 1424953923781206.2: RFC 8785
   Appendix B)."
  (multiple-value-bind (f e) (integer-decode-float m)
    (let* ((r (* f (expt 2 e)))
           (succ (* (1+ f) (expt 2 e)))
           (pred (if (and (= f (expt 2 52)) (> e -1074))
                     (* (1- (* 2 f)) (expt 2 (1- e)))
                     (* (1- f) (expt 2 e))))
           (low (/ (+ r pred) 2))
           (high (/ (+ r succ) 2))
           (n (let ((n (1+ (floor (log m 10d0)))))
                (loop while (< r (expt 10 (1- n))) do (decf n))
                (loop while (>= r (expt 10 n)) do (incf n))
                n)))
      (loop for k from 1 to 17
            for scale = (expt 10 (- n k))
            for s = (round r scale)
            for v = (* s scale)
            when (if (evenp f) (<= low v high) (< low v high))
              do (return-from %jcs-shortest-digits
                   (if (= s (expt 10 k))
                       (values (1+ n) (princ-to-string (/ s 10)))
                       (values n (princ-to-string s)))))
      (error "%JCS-SHORTEST-DIGITS: no decimal of 17 digits or fewer reads back as ~S" m))))

(defun jcs-number-string (d)
  "The double D as RFC 8785 §3.2.2.3 writes a JSON number: `according to
   Section 7.1.12.1 of [ECMA-262], including the \"Note 2\" enhancement'.
   ECMA-262's cases, in its order: `If m is +0 or -0, return the String
   \"0\"'; a negative m is \"-\" and the rest; then with n, k, s from
   %JCS-SHORTEST-DIGITS — `If k ≤ n ≤ 21' the digits and n-k zeros; `If 0 <
   n ≤ 21' a point after n digits; `If -6 < n ≤ 0' \"0.\", -n zeros and the
   digits; otherwise the exponent form, `e', a sign `according to whether n
   - 1 is positive or negative' and abs(n-1). NaN and the infinities are
   the caller's refusal (`occurrences of NaN or Infinity MUST cause a
   compliant JCS implementation to terminate')."
  (cond ((zerop d) "0")
        ((minusp d) (concatenate 'string "-" (jcs-number-string (- d))))
        (t (multiple-value-bind (n digits) (%jcs-shortest-digits d)
             (let ((k (length digits)))
               (cond ((<= k n 21)
                      (concatenate 'string digits (make-string (- n k) :initial-element #\0)))
                     ((< 0 n 22)
                      (concatenate 'string (subseq digits 0 n) "." (subseq digits n)))
                     ((< -6 n 1)
                      (concatenate 'string "0." (make-string (- n) :initial-element #\0) digits))
                     (t (format nil "~A~:[.~A~;~*~]e~:[-~;+~]~D"
                                (char digits 0) (= k 1) (subseq digits 1)
                                (plusp (1- n)) (abs (1- n))))))))))

(defun %jcs-utf-16-units (s)
  "S as the list of its UTF-16 code units (RFC 8785 §3.2.3 sorts on them)."
  (loop for c across s
        for code = (char-code c)
        if (> code #xFFFF)
          nconc (let ((v (- code #x10000)))
                  (list (+ #xD800 (ash v -10)) (+ #xDC00 (logand v #x3FF))))
        else collect code))

(defun %jcs-key< (a b)
  "RFC 8785 §3.2.3's order of two property names: `Property name strings
   to be sorted are formatted as arrays of UTF-16 [UNICODE] code units. The
   sorting is based on pure value comparisons, where code units are treated
   as unsigned integers' — the first differing unit decides, and `If there
   is no index position at which they differ, then the shorter string
   lexicographically precedes the longer string.' Not codepoint order:
   U+FF00 precedes U+2F804 (QT4 serialize-json-207)."
  (let ((xs (%jcs-utf-16-units a)) (ys (%jcs-utf-16-units b)))
    (loop (cond ((null xs) (return (and ys t)))
                ((null ys) (return nil))
                ((< (first xs) (first ys)) (return t))
                ((> (first xs) (first ys)) (return nil)))
          (pop xs) (pop ys))))

(defun %json-escaped-attr-p (node attr-name)
  "True when NODE carries ATTR-NAME as xs:boolean true — the
   fn-vocabulary marker that this content already holds JSON escape
   sequences. The value is a BOOLEAN, so whitespace-normalize and
   accept both lexical forms: the corpus writes `1`, ` true `, and
   even \"&#x9;1&#xd; \"."
  (let ((a (find-if (lambda (a)
                      (equal (cl-xml-vocabularies/dom:local-name a) attr-name))
                    (cl-xml-vocabularies/dom:attributes node))))
    (and a
         (member (string-trim '(#\Space #\Tab #\Newline #\Return)
                              (cl-xml-vocabularies/dom:string-value a))
                 '("true" "1") :test #'equal)
         t)))

(defun %json-escape-preserving (s)
  "Escape S for JSON output, but pass through backslash sequences
   that are ALREADY valid JSON escapes (the escaped=\"true\" case).
   Raw characters still get escaped — escaped content is not blanket
   verbatim, it is `do not double-escape what is already escaped`
   (QT3 xml-to-json-D-010..014: escaped=\"1\" content holding a raw
   quote, newline, tab or DEL must still come out escaped)."
  (with-output-to-string (out)
    (let ((i 0) (n (length s)))
      (loop while (< i n) do
        (let ((c (char s i)))
          (cond
            ((and (char= c #\\) (< (1+ i) n)
                  (find (char s (1+ i)) "\"\\/bfnrt"))
             (write-char c out) (write-char (char s (1+ i)) out)
             (incf i 2))
            ((and (char= c #\\) (< (+ i 5) n)
                  (char= (char s (1+ i)) #\u)
                  (every (lambda (h) (digit-char-p h 16))
                         (subseq s (+ i 2) (+ i 6))))
             (write-string (subseq s i (+ i 6)) out)
             (incf i 6))
            ;; F&O 3.1 §17.5.4: under escaped="true" / escaped-key="true"
            ;; a backslash that begins no valid JSON escape is FOJS0007
            ;; (QT3 xml-to-json-C-017 `\Q', C-018 `\uDEFG')
            ((char= c #\\)
             (error "err:FOJS0007 — fn:xml-to-json: invalid JSON escape sequence ~s in escaped content"
                    (subseq s i (min n (+ i 6)))))
            (t (write-string (%json-string-escape (string c)) out)
               (incf i))))))))

(defparameter +json-fn-namespace+ "http://www.w3.org/2005/xpath-functions"
  "The namespace of the XML representation of JSON (F&O 3.1 §17.4.2).")

(defun %fojs0006 (fmt &rest args)
  (error "err:FOJS0006 — fn:xml-to-json: ~?" fmt args))

(defun %json-boolean-lexical (s)
  "S as an xs:boolean — T or :FALSE — after whitespace collapse, or NIL
   when S is not in the lexical space."
  (let ((v (string-trim '(#\Space #\Tab #\Newline #\Return) s)))
    (cond ((member v '("true" "1") :test #'string=) t)
          ((member v '("false" "0") :test #'string=) :false)
          (t nil))))

(defun %json-hex4 (s j)
  "The code point of the four hex digits of S at J, or NIL."
  (and (<= (+ j 4) (length s))
       (every (lambda (h) (digit-char-p h 16)) (subseq s j (+ j 4)))
       (parse-integer s :start j :end (+ j 4) :radix 16)))

(defun %json-unescape-u (s i)
  "The \\uHHHH escape at I of S — joined with a following low surrogate
   escape into one character — as (values CHAR NEXT-INDEX), or NIL."
  (let ((hi (%json-hex4 s (+ i 2))))
    (when hi
      (let ((lo (and (<= #xD800 hi #xDBFF)
                     (< (+ i 7) (length s))
                     (char= (char s (+ i 6)) #\\) (char= (char s (+ i 7)) #\u)
                     (%json-hex4 s (+ i 8)))))
        (if (and lo (<= #xDC00 lo #xDFFF))
            (values (code-char (+ #x10000 (ash (- hi #xD800) 10) (- lo #xDC00))) (+ i 12))
            (values (code-char hi) (+ i 6)))))))

(defun %json-unescape (s)
  "S with its JSON escape sequences replaced by the characters they
   denote — a surrogate pair \\uD834\\uDD1E as one character. For the
   NORMALIZED KEY of F&O 3.1 §17.5.4; an invalid sequence is left as it
   stands (FOJS0007 is the serializer's to raise)."
  (with-output-to-string (out)
    (let ((i 0) (n (length s)))
      (loop while (< i n) do
        (let* ((next (and (char= (char s i) #\\) (< (1+ i) n) (char s (1+ i))))
               (simple (and next (position next "\"\\/bfnrt"))))
          (cond (simple
                 (write-char (char (coerce (list #\" #\\ #\/ #\Backspace #\Page
                                                 #\Newline #\Return #\Tab)
                                           'string)
                                   simple)
                             out)
                 (incf i 2))
                ((and (eql next #\u) (%json-unescape-u s i))
                 (multiple-value-bind (c j) (%json-unescape-u s i)
                   (write-char c out) (setf i j)))
                (t (write-char (char s i) out) (incf i))))))))

(defun %json-number-lexical-40 (s)
  "S, the trimmed content of a number element (a finite xs:double lexical
   form, %XML-TO-JSON-CHECK's), as a JSON number — spec:fn-40#func-xml-to-json “fn:xml-to-json”
   fn:xml-to-json: `Numbers now retain their original lexical form, except
   for any changes needed to satisfy JSON syntax rules', by the draft's
   steps: `Remove any leading plus sign. Remove any leading zero digits in
   the integer part, while ensuring that at least one digit remains. If
   there is a decimal point that is not preceded by a digit, add a zero
   digit before the decimal point. If there is a decimal point that is not
   followed by a digit, add a zero digit after the decimal point.' The
   exponent is kept as written: `The output uses exponential notation if
   and only if the input uses exponential notation' (C4b, 2026-10-19)."
  (let* ((s (string-left-trim "+" s))
         (negative (and (plusp (length s)) (char= (char s 0) #\-)))
         (s (if negative (subseq s 1) s))
         (e (position-if (lambda (c) (char-equal c #\e)) s))
         (mantissa (subseq s 0 e))
         (exponent (if e (subseq s e) ""))
         (dot (position #\. mantissa))
         (int (string-left-trim "0" (subseq mantissa 0 dot)))
         (frac (and dot (subseq mantissa (1+ dot)))))
    (concatenate 'string
                 (if negative "-" "")
                 (if (string= int "") "0" int)
                 (if dot (concatenate 'string "." (if (string= frac "") "0" frac)) "")
                 exponent)))

(defun %xml-to-json-number-text (trimmed v)
  "The JSON text of a number element whose trimmed content TRIMMED reads as
   V. 3.1: the lexical form is NOT preserved — the value is a double and is
   written in its canonical XPath form, so 007 => 7, 23. => 23, -1E-6 =>
   -0.000001. 4.0 keeps the lexical form (%JSON-NUMBER-LEXICAL-40). Its own
   definition so %XML-TO-JSON-NODE's branches stay what they were (C4b)."
  (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
      (%json-number-lexical-40 trimmed)
      (to-xpath-string (if (rationalp v) (xn:promote-to-float v 'double-float) v))))

(defun %xml-to-json-attributes (node local in-map top)
  "F&O 3.1 §17.5.4 via the C.2 schema: an attribute in no namespace or
   in the fn namespace is allowed only where the schema allows it —
   key / escaped-key on a child of a map (and ignored on the top
   element), escaped on a string; a boolean-typed one must be in
   xs:boolean's lexical space. Attributes in other namespaces are
   stripped before validation, so they are never an error."
  (dolist (a (cl-xml-vocabularies/dom:attributes node))
    (let ((ans (cl-xml-vocabularies/dom:namespace-uri a))
          (name (cl-xml-vocabularies/dom:local-name a)))
      (when (or (null ans) (string= ans "") (string= ans +json-fn-namespace+))
        (let ((no-ns (or (null ans) (string= ans ""))))
          (cond ((and no-ns (string= name "key") (or in-map top)))
                ((and no-ns (string= name "escaped-key") (or in-map top))
                 (unless (%json-boolean-lexical (cl-xml-vocabularies/dom:string-value a))
                   (%fojs0006 "escaped-key=~s is not an xs:boolean"
                              (cl-xml-vocabularies/dom:string-value a))))
                ((and no-ns (string= name "escaped") (string= local "string"))
                 (unless (%json-boolean-lexical (cl-xml-vocabularies/dom:string-value a))
                   (%fojs0006 "escaped=~s is not an xs:boolean"
                              (cl-xml-vocabularies/dom:string-value a))))
                (t (%fojs0006 "attribute ~a~@[ in the fn namespace~] is not allowed on ~a"
                              name (not no-ns) local))))))))

(defun %xml-to-json-normalized-key (child)
  "F&O 3.1 §17.5.4's normalized key of a map CHILD: its key attribute,
   JSON-unescaped when escaped-key is true."
  (let ((key nil) (escaped nil))
    (dolist (a (cl-xml-vocabularies/dom:attributes child))
      (let ((ans (cl-xml-vocabularies/dom:namespace-uri a)))
        (when (or (null ans) (string= ans ""))
          (let ((name (cl-xml-vocabularies/dom:local-name a)))
            (cond ((string= name "key") (setf key (cl-xml-vocabularies/dom:string-value a)))
                  ((string= name "escaped-key")
                   (setf escaped (eq (%json-boolean-lexical (cl-xml-vocabularies/dom:string-value a)) t))))))))
    (and key (if escaped (%json-unescape key) key))))

(defun %xml-to-json-check (node &key in-map top)
  "Refuse (FOJS0006) an element NODE that is not a valid XML
   representation of JSON (F&O 3.1 §17.5.4, the C.2 schema). IN-MAP: NODE
   is a child of a map (so it must carry a key); TOP: NODE is the input
   element (a key there is allowed and ignored). Comments and processing
   instructions are ignored throughout."
  (let ((local (cl-xml-vocabularies/dom:local-name node))
        (kids (cl-xml-vocabularies/dom:child-nodes node)))
    (unless (and (equal (cl-xml-vocabularies/dom:namespace-uri node) +json-fn-namespace+)
                 (member local '("map" "array" "string" "number" "boolean" "null") :test #'equal))
      (%fojs0006 "~a is not an element of the XML representation of JSON" local))
    (%xml-to-json-attributes node local in-map top)
    (when (and in-map (null (%xml-to-json-normalized-key node)))
      (%fojs0006 "a child of map has no key attribute"))
    (flet ((elements () (remove-if-not (lambda (c) (eq (cl-xml-vocabularies/dom:node-type c) :element)) kids))
           (text () (cl-xml-vocabularies/dom:string-value node))
           (blank-text-only-p ()
             (every (lambda (c) (or (not (eq (cl-xml-vocabularies/dom:node-type c) :text))
                                    (string= "" (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                             (cl-xml-vocabularies/dom:string-value c)))))
                    kids)))
      (cond
        ((member local '("map" "array") :test #'string=)
         (unless (blank-text-only-p)
           (%fojs0006 "~a has text content" local))
         (let ((seen (make-hash-table :test 'equal)))
           (dolist (c (elements))
             (%xml-to-json-check c :in-map (string= local "map"))
             (when (string= local "map")
               (let ((k (%xml-to-json-normalized-key c)))
                 (when (gethash k seen)
                   (%fojs0006 "map has two children with the normalized key ~s" k))
                 (setf (gethash k seen) t))))))
        ((elements)
         (%fojs0006 "~a has element content" local))
        ((string= local "number")
         (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return) (text)))
                (v (xn:parse-xnum-double s)))
           ;; the schema's number type is a FINITE double
           (unless (and v (not (member s '("NaN" "INF" "-INF" "+INF") :test #'string=)))
             (%fojs0006 "number content ~s is not a finite xs:double" s))))
        ((string= local "boolean")
         (unless (%json-boolean-lexical (text))
           (%fojs0006 "boolean content ~s is not an xs:boolean" (text))))
        ((string= local "null")
         (unless (blank-text-only-p)
           (%fojs0006 "null has content")))))))

(defun %xml-to-json-root (input)
  "The element to serialize for INPUT — an element, or a document node
   with exactly one element child and no text node children — checked
   by %XML-TO-JSON-CHECK; anything else is FOJS0006."
  (case (cl-xml-vocabularies/dom:node-type input)
    (:element (%xml-to-json-check input :top t) input)
    (:document
     (let* ((kids (cl-xml-vocabularies/dom:child-nodes input))
            (elements (remove-if-not (lambda (c) (eq (cl-xml-vocabularies/dom:node-type c) :element)) kids)))
       (unless (and (= (length elements) 1)
                    (notany (lambda (c) (eq (cl-xml-vocabularies/dom:node-type c) :text)) kids))
         (%fojs0006 "a document node must have exactly one element child and no text"))
       (%xml-to-json-check (first elements) :top t)
       (first elements)))
    (t (%fojs0006 "the input is not a document or element node"))))

(defun %xml-to-json-node (node out)
  (let* ((local (cl-xml-vocabularies/dom:local-name node))
         (children (remove-if-not
                     (lambda (c) (eq (cl-xml-vocabularies/dom:node-type c)
                                     :element))
                     (cl-xml-vocabularies/dom:child-nodes node)))
         (text (cl-xml-vocabularies/dom:string-value node)))
    (flet ((key-of (n)
             (let ((a (find-if (lambda (a)
                                 (equal (cl-xml-vocabularies/dom:local-name a)
                                        "key"))
                               (cl-xml-vocabularies/dom:attributes n))))
               (and a (cl-xml-vocabularies/dom:string-value a)))))
      (cond
        ((equal local "map")
         (write-char #\{ out)
         (loop for c in children for first = t then nil
               do (unless first (write-char #\, out))
                  (let ((k (key-of c)))
                    (unless k
                      (error "err:FOJS0006 — xml-to-json: map child without key"))
                    (format out "\"~a\":"
                            (if (%json-escaped-attr-p c "escaped-key")
                                (%json-escape-preserving k)
                                (%json-string-escape k))))
                  (%xml-to-json-node c out))
         (write-char #\} out))
        ((equal local "array")
         (write-char #\[ out)
         (loop for c in children for first = t then nil
               do (unless first (write-char #\, out))
                  (%xml-to-json-node c out))
         (write-char #\] out))
        ((equal local "string")
         ;; escaped="true" means the content ALREADY carries JSON
         ;; escape sequences (json-to-xml emits it when it preserves
         ;; them) — pass through verbatim rather than escaping the
         ;; backslashes a second time
         (format out "\"~a\""
                 (if (%json-escaped-attr-p node "escaped")
                     (%json-escape-preserving text)
                     (%json-string-escape text))))
        ((equal local "number")
         (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return)
                                     text)))
           (let ((v (xn:parse-xnum-double trimmed)))
             (unless v
               (error "err:FOJS0006 — xml-to-json: invalid number content ~s"
                      trimmed))
             (write-string (%xml-to-json-number-text trimmed v) out))))
        ((equal local "boolean")
         (write-string
           (if (member (string-trim '(#\Space #\Tab #\Newline #\Return) text)
                       '("true" "1") :test #'equal)
               "true" "false")
           out))
        ((equal local "null") (write-string "null" out))
        (t (error "err:FOJS0006 — xml-to-json: unexpected element ~a"
                  local))))))

(defun %xml-to-json-escape-solidus (options)
  "fn:xml-to-json's escape-solidus option (F&O 4.0: `Determines whether the
   character U+002F (SOLIDUS, FORWARD SLASH, /) should be escaped as \\/.
   By default the character is escaped', `Default: true') as the value
   *JSON-ESCAPE-SOLIDUS* takes: NIL only for false under the 4.0 switch;
   below it the key is not recognised and the solidus is escaped (F&O 3.1
   §17.5.4). OPTIONS is checked already (%REQUIRE-BOOLEAN-JSON-OPTIONS)."
  (not (and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
            (eq (%json-boolean-option options "escape-solidus") :false))))

(defun fn:|xml-to-json| (node &optional options)
  "fn:xml-to-json($input as node()?, $options?) => xs:string?

   $options was DECLARED AND IGNORED until 2026-09-08, so a wrong-typed
   value for the one option F&O 3.1 gives this function — `indent`, an
   xs:boolean — was accepted in silence (XSLT30TS error-3255a, QT3
   xml-to-json-059). The value is checked here even though the
   serialiser does not yet act on it: an option whose TYPE is unchecked
   is a different defect from an option whose EFFECT is unimplemented,
   and only the first is a conformance error the corpus can see. Under
   4.0 an undescribed option is XPTY0004 (%OPTIONS-MAP-40, X45a)."
  (%options-map-40 options "xml-to-json" "fn:xml-to-json")
  (%require-boolean-json-options options :function "fn:xml-to-json"
                                         :keys (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
                                                   '("indent" "escape-solidus")
                                                   '("indent")))
  (when node
    (let ((n (if (and (consp node) (null (cdr node))) (car node) node)))
      (unless (cl-xml-vocabularies/dom:node-p n)
        (%fojs0006 "the input is not a document or element node"))
      ;; F&O 3.1 §17.5.4: the input is VALIDATED before it is written
      ;; (FOJS0006); until 2026-09-28 only a map child without a key,
      ;; an unparseable number and a foreign element were refused
      ;; (XSLT30TS xml-to-json-C001..C021, D501..D503).
      (setf n (%xml-to-json-root n))
      (let ((json (let ((*json-escape-solidus* (%xml-to-json-escape-solidus options)))
                    (with-output-to-string (out)
                      (%xml-to-json-node n out)))))
        ;; `indent' — F&O 3.1 §17.5.4: whether the output is indented
        ;; for readability, its form implementation-dependent. Checked
        ;; above since 2026-09-08 and ACTED ON since 2026-10-05
        ;; (XSLT30TS sf-xml-to-json-002/007 assert added whitespace)
        (if (eq (%json-boolean-option options "indent") :true)
            (%json-indent json)
            json)))))

(defun %json-indent (json)
  "JSON, a compact serialisation, with a newline and two spaces per
   level after each { [ and , and before each } ], and a space after
   each `:' — outside string literals, whose escapes are respected. An
   empty object or array stays `{}' / `[]'."
  (with-output-to-string (out)
    (let ((depth 0) (in-string nil) (escape nil) (n (length json)))
      (flet ((nl () (terpri out) (dotimes (i (* 2 depth)) (write-char #\Space out))))
        (dotimes (i n)
          (let ((c (char json i)))
            (cond
              (in-string
               (write-char c out)
               (cond (escape (setf escape nil))
                     ((char= c #\\) (setf escape t))
                     ((char= c #\") (setf in-string nil))))
              ((char= c #\") (setf in-string t) (write-char c out))
              ((member c '(#\{ #\[))
               (write-char c out)
               (if (and (< (1+ i) n) (member (char json (1+ i)) '(#\} #\])))
                   nil
                   (progn (incf depth) (nl))))
              ((member c '(#\} #\]))
               (if (and (plusp i) (member (char json (1- i)) '(#\{ #\[)))
                   (write-char c out)
                   (progn (decf depth) (nl) (write-char c out))))
              ((char= c #\,) (write-char c out) (nl))
              ((char= c #\:) (write-string ": " out))
              (t (write-char c out)))))))))


;;; ===================================================================
;;; fn:analyze-string (F&O §5.6.6) — gap-41.
;;; Result is an element in the fn namespace whose children alternate
;;; non-match / match, matches carrying <group nr="N"> children. Built
;;; as vocabulary XML then routed through the document parse door —
;;; the same construction route as fn:json-to-xml, so the result
;;; navigates identically to any parsed document.
;;; ===================================================================

(defun %analyze-string-group-open (out nr names)
  "Write the start tag of group NR's fn:group element to OUT: its nr, and
   the name NAMES (REGEX-GROUP-NAMES) gives it, if any — spec:fn-40#func-analyze-string “fn:analyze-string”:
   `If the group is a named capturing group, the element also has a name
   attribute holding its name' (RX2, 2026-10-13). A group name is ASCII
   letters and digits (spec:fn-40#captured-subexpressions “Captured groups”), so it needs no escaping."
  (format out "<group nr=\"~d\"~@[ name=\"~a\"~]>"
          nr (and names (< nr (length names)) (aref names nr))))

(defun %analyze-string-lookahead-groups (input m out lookahead names)
  "Write MATCH M's lookahead groups to OUT, one empty fn:lookahead-group
   each, in LOOKAHEAD's ascending order (REGEX-LOOKAHEAD-GROUPS):
   spec:fn-40#func-analyze-string “fn:analyze-string” `They must appear in ascending numerical order of group number.
   The attributes of the fn:lookahead-group element are as follows: nr …;
   name: the name of the group, present only if it is a named capturing
   group; value: the string value of the segment that was captured;
   position: the one-based start position of the segment within the input
   string.' INPUT is the whole input — the segment may lie outside the
   match. A group that captured nothing (one in a negative lookahead, or
   in an alternative not taken) has no segment and no element (RY2,
   2026-10-13)."
  (let ((groups (heddle:match-result-groups m)))
    (dolist (nr lookahead)
      (let ((g (and (< nr (length groups)) (aref groups nr))))
        (when (and g (car g) (cdr g))
          (format out "<lookahead-group nr=\"~d\"~@[ name=\"~a\"~] value=\"~a\" position=\"~d\"/>"
                  nr (and names (< nr (length names)) (aref names nr))
                  (%fn-xml-escape (subseq input (car g) (cdr g)) t)
                  (1+ (car g))))))))

(defun %analyze-string-match-xml (text m out parents &optional names lookahead input)
  "Write one <match> with its captured groups NESTED as the pattern nests
   them. PARENTS is REGEX-GROUP-PARENTS of the pattern.

   F&O 3.1 C.1 gives group-type mixed content holding further fn:group
   elements, and QT3 analyzeString-029 asserts a group's parent. This
   writer used to walk groups by index and write each flat, so `((a)b)`
   on \"ab\" produced group 1 \"ab\" and then group 2 \"a\" again — a match
   whose string value was \"abab\" (2026-09-14).

   Each participating group goes under its nearest participating
   syntactic ancestor whose extent CONTAINS it, else one further up, else
   the match. Containment fails only for a group RETAINED from an earlier
   iteration (`x((a)|(b))+` on \"xab\": group 2 is \"a\", group 1 the last
   iteration's \"b\"), so every group's text is what it captured and the
   match's text is the matched substring. Siblings go in order of start,
   then end — an empty group before a sibling that opens at the same
   place — then number.

   NAMES (REGEX-GROUP-NAMES) gives a named group its name attribute
   (%ANALYZE-STRING-GROUP-OPEN; RX2, 2026-10-13).

   LOOKAHEAD (REGEX-LOOKAHEAD-GROUPS) are the groups spec:fn-40#func-analyze-string “fn:analyze-string” keeps
   out of that tree: `lookahead groups are represented by
   fn:lookahead-group elements, which … must follow all text node and
   fn:group element children of the fn:match element. These groups may
   overlap the matching and non-matching substrings'. They are skipped
   here and written after, from INPUT, the whole input string
   (%ANALYZE-STRING-LOOKAHEAD-GROUPS). Until RY2 (2026-10-13) such a group
   entered the tree, and one lying past the match's end took SUBSEQ out of
   the match's text: `analyze-string(\"Chapter 5\",
   \"(Chapter|Appendix)(?=\\s+([0-9]+))\")' was a Lisp error."
  (let* ((groups (heddle:match-result-groups m))
         (base (heddle:match-result-start m))
         (end (+ base (length text)))
         (n (min (length groups) (length parents)))
         (children (make-array (max n 1) :initial-element nil)))
    (flet ((extent (i)
             (if (zerop i)
                 (cons base end)
                 ;; a lookahead group has no place in the tree
                 (let ((g (and (not (member i lookahead)) (aref groups i))))
                   (and g (car g) (cdr g) g)))))
      (loop for i from 1 below n
            for g = (extent i)
            when g
              do (let ((p (aref parents i)))
                   (loop until (or (zerop p)
                                   (let ((pg (extent p)))
                                     (and pg (<= (car pg) (car g))
                                          (<= (cdr g) (cdr pg)))))
                         do (setf p (aref parents p)))
                   (push i (aref children p))))
      (labels ((emit (i from)
                 ;; FROM clips the start: extents nest or are disjoint, so
                 ;; it never binds — kept so that no case, however it
                 ;; arises, can write the same text twice.
                 (let* ((e (extent i))
                        (pos (max from (car e))))
                   (unless (zerop i) (%analyze-string-group-open out i names))
                   (dolist (c (sort (copy-list (aref children i))
                                    (lambda (a b)
                                      (let ((ea (extent a)) (eb (extent b)))
                                        (cond ((/= (car ea) (car eb)) (< (car ea) (car eb)))
                                              ((/= (cdr ea) (cdr eb)) (< (cdr ea) (cdr eb)))
                                              (t (< a b)))))))
                     (let ((ce (extent c)))
                       (when (> (car ce) pos)
                         (write-string (%fn-xml-escape (subseq text (- pos base) (- (car ce) base)))
                                       out))
                       (emit c pos)
                       (setf pos (max pos (cdr ce)))))
                   (when (< pos (cdr e))
                     (write-string (%fn-xml-escape (subseq text (- pos base) (- (cdr e) base)))
                                   out))
                   (unless (zerop i) (format out "</group>")))))
        (format out "<match>")
        (emit 0 base)
        (%analyze-string-lookahead-groups input m out lookahead names)
        (format out "</match>")))))

(defun fn:|analyze-string| (input regex &optional flags)
  ;; node-safe: takes a URI/string argument; the node
  ;; protocol appears only to PRODUCE or to accept a node as a
  ;; convenience whose atomization is the same string.
  "fn:analyze-string($input as xs:string?, $pattern as xs:string,
   $flags as xs:string?) => element(fn:analyze-string-result)"
  (let* ((s (if (null input) "" (to-xpath-string input)))
         (rx (to-xpath-string regex))
         (fl (when flags (to-xpath-string flags)))
         (zero-length (zero-length-matching-regex-p rx fl)))
    ;; spec:fn-40#func-analyze-string “fn:analyze-string” permits it: its fn:match elements may then be empty,
    ;; the disjoint matching segments of XSL-ANALYZE-STRING-SEGMENTS
    ;; (REGEX-RULES-40-P; RX2, 2026-10-13)
    (when (and zero-length (not (regex-rules-40-p)))
      (error "err:FORX0003 — fn:analyze-string: regex matches a zero-length string: ~s"
             rx))
    ;; The disjoint matching segments whatever the pattern: under 3.1 a
    ;; pattern that got here matches empty nowhere, and they are heddle's
    ;; scan; under 4.0 an assertion may match empty at some positions only
    ;; (`\b(?=(\w+))', spec:fn-40#func-analyze-string “fn:analyze-string”'s example), and those segments are
    ;; matches too (RY2, 2026-10-13).
    (let* ((segments (xsl-analyze-string-segments s rx fl))
           ;; AFTER the segments: they compile the pattern, which is where
           ;; a malformed one becomes err:FORX0002 (COMPILE-PATTERN). The
           ;; parent walk parses it again and would otherwise raise the
           ;; parser's uncoded error first. Parsed under the dialect the
           ;; segments compiled under (WITH-REGEX-DIALECT, RX1 2026-10-13).
           (opts (parse-xpath-flags fl))
           (parents (with-regex-dialect
                      (apply #'heddle:regex-group-parents
                             rx (regex-shape-arguments "REGEX-GROUP-PARENTS" opts))))
           ;; spec:fn-40#func-analyze-string “fn:analyze-string”: `If the group is a named capturing group, the
           ;; element also has a name attribute' — NIL until heddle names one
           (names (regex-group-names rx fl))
           ;; spec:fn-40#func-analyze-string “fn:analyze-string”'s lookahead groups, written apart
           (lookahead (regex-lookahead-groups rx fl))
           ;; its segments known, the result asked for before it is built
           ;; (internal record of 2026-11-22; the port asks per segment): the markup text, every
           ;; character escaped, and two node records a segment
           (asked (cl-xml-vocabularies/dom:meter-ask
                   (+ (* 4 (+ (* 6 (length s)) (* 64 (length segments))))
                      (* 2 64 (length segments)))
                   "fn:analyze-string"))
           (body
            (with-output-to-string (out)
              (format out "<analyze-string-result xmlns=\"http://www.w3.org/2005/xpath-functions\">")
              (dolist (segment segments)
                (ecase (first segment)
                  (:non-match
                   (format out "<non-match>~a</non-match>"
                           (%fn-xml-escape (second segment))))
                  (:match
                   (%analyze-string-match-xml (second segment)
                                              (third segment) out parents names
                                              lookahead s))))
              (format out "</analyze-string-result>"))))
      (declare (ignore asked))
      (let ((doc (parse-reparsed-markup body)))
        ;; §5.6.6 result is defined against F&O's own analyze-string-
        ;; result schema — element(fn:analyze-string-result), @nr
        ;; typed xs:positiveInteger — so `$result instance of
        ;; element(*, xs:untyped)` must be FALSE and `@nr instance of
        ;; attribute(nr, xs:positiveInteger)` TRUE (analyzeString-
        ;; 020/021). PARSE-XML above is the scaffold backend, which
        ;; carries type annotations; *ANALYZE-STRING-RESULT-ANNOTATOR*
        ;; stamps them, installed once at load time (this schema is
        ;; fixed, not a per-stylesheet import) rather than per-call.
        (when *analyze-string-result-annotator*
          (funcall *analyze-string-result-annotator* doc))
        (cl-xml-vocabularies/dom:document-element doc)))))

;;; ===================================================================
;;; fn:serialize (F&O §14.7.2) — gap-41. The XSLT serializer is the
;;; ONE serialization implementation; fn:serialize is a door onto it,
;;; installed as a hook because the xslt module loads later (the same
;;; pattern eval uses for *function-lookup-hook*).
;;; ===================================================================

(defvar *serialize-hook* nil
  "Function (nodes params-plist) => string, installed by the xslt
   module at load time.")

(defparameter +serialization-parameter-types+
  '(("allow-duplicate-names" . :boolean) ("byte-order-mark" . :boolean)
    ("cdata-section-elements" . :qnames) ("doctype-public" . :string)
    ("doctype-system" . :string) ("encoding" . :string)
    ("escape-uri-attributes" . :boolean) ("html-version" . :decimal)
    ("include-content-type" . :boolean) ("indent" . :boolean)
    ("item-separator" . :string) ("json-node-output-method" . :method)
    ("media-type" . :string) ("method" . :method)
    ("normalization-form" . :string) ("omit-xml-declaration" . :boolean)
    ("standalone" . :boolean) ("suppress-indentation" . :qnames)
    ("undeclare-prefixes" . :boolean) ("use-character-maps" . :character-map)
    ("version" . :string))
  "F&O 3.1 §14.7.3's table: each serialization parameter's required type
in the map form — xs:boolean?, xs:string?, xs:decimal?, xs:QName*,
union(xs:string, xs:QName)?, map(xs:string, xs:string)?.")

(defparameter +serialization-40-parameter-types+
  '(("indent-unit" . :string) ("line-ending" . :string) ("indent-attributes" . :boolean)
    ("escape-solidus" . :boolean) ("json-lines" . :boolean)
    ("canonical" . :boolean)
    ;; spec:ser-40#CSV_SEPARATOR “CSV Output Method: csv-separator” to spec:ser-40#CSV_HEADER “CSV Output Method: csv-header”, the CSV
    ;; output method's own three (afl-q5 Q5C, 2026-10-18; section 10.2.x
    ;; before the draft of 13 October 2026)
    ("csv-separator" . :string) ("csv-quote-character" . :string)
    ("csv-header" . :boolean))
  "THE ONE LIST of the serialization parameters Serialization 4.0 adds that
   this engine implements, with their map-form types (F&O 4.0 fn:serialize's
   table; Serialization 4.0's table of parameters: indent-unit and
   line-ending strings, indent-attributes `A boolean value'). Recognised only
   under the 4.0 language switch (SERIALIZATION-PARAMETER-TYPE): below it a
   map key of these names is `not recognized' and ignored (F&O 3.1 §14.7.3),
   an XQuery output declaration naming one is XQST0109, a parameter element
   SEPM0017. X40a, 2026-10-16: grows as the queue implements the rest
   (escape-solidus, json-lines, canonical).")

(defun serialization-parameter-rows ()
  "The (NAME . TYPE) rows of the serialization parameters this language
   version recognises: +SERIALIZATION-PARAMETER-TYPES+, and under the 4.0
   language switch +SERIALIZATION-40-PARAMETER-TYPES+ too — THE ONE OWNER of
   that version gate, for the map form (%CHECK-SERIALIZATION-PARAM), the
   element form (XSLT::%CHECK-PARAMETER-CHILD), the lexical domain check
   and the reader of a map (XSLT::PARAMETER-MAP-OUTPUT-SPEC)."
  (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
      (append +serialization-parameter-types+ +serialization-40-parameter-types+)
      +serialization-parameter-types+))

(defun serialization-parameter-type (name)
  "NAME's map-form type among SERIALIZATION-PARAMETER-ROWS, or NIL when the
   parameter is not one this language version recognises."
  (cdr (assoc name (serialization-parameter-rows) :test #'string=)))

;;; The types Serialization 3.1 B Schema for Serialization Parameters gives a
;;; parameter element's value attribute, one predicate each, over the value
;;; with its surrounding whitespace collapsed away (the token types'
;;; whiteSpace collapse) — SERIALIZATION-PARAMETER-LEXICAL-VALID-P's table
;;; (internal record of 2026-12-05).

(defun %yes-no-lexical-p (token)
  "The schema's yes-no-type."
  (and (member token '("yes" "no" "true" "false" "1" "0") :test #'string=) t))

(defun %yes-no-omit-lexical-p (token)
  "The schema's yes-no-omit-type (standalone)."
  (or (string= token "omit") (%yes-no-lexical-p token)))

(defun %prefixed-qname-lexical-p (token)
  "TOKEN a QName with a prefix, NCName:NCName (the schema's Prefixed-QName)."
  (let ((colon (position #\: token)))
    (and colon
         (cl-xml-vocabularies/xml-names:ncname-p (subseq token 0 colon))
         (cl-xml-vocabularies/xml-names:ncname-p (subseq token (1+ colon))))))

(defun %qname-list-lexical-p (token)
  "The schema's QNames-type: a whitespace-separated list, each item an
   xs:QName or an EQName (cdata-section-elements, suppress-indentation)."
  (every (lambda (s)
           (or (cl-ppcre:scan "^Q\\{[^{}]*\\}[^:{}]+$" s)
               (cl-xml-vocabularies/xml-names:ncname-p s)
               (%prefixed-qname-lexical-p s)))
         (remove "" (cl-ppcre:split "\\s+" token) :test #'string=)))

(defun %method-union-lexical-p (token names)
  "The schema's method-type and json-node-output-method-type: one of NAMES,
   that name as Q{}NAME, a prefixed QName, or an EQName whose namespace is
   not empty (`other values must have non-null namespace URI')."
  (or (member token names :test #'string=)
      (let ((local (cl-ppcre:register-groups-bind (l) ("^Q\\{\\s*\\}(.*)$" token) l)))
        (and local (member local names :test #'string=)))
      (and (not (eql 0 (search "Q{" token))) (%prefixed-qname-lexical-p token))
      (cl-ppcre:scan "^Q\\{[^{}]*\\S[^{}]*\\}[^:{}]+$" token)))

(defun %output-method-lexical-p (token)
  "method's union: html, text, xml, xhtml, json, adaptive — and csv where
   the language version recognises Serialization 4.0's CSV parameters."
  (%method-union-lexical-p token
                           (if (assoc "csv-separator" (serialization-parameter-rows) :test #'string=)
                               '("html" "text" "xml" "xhtml" "json" "adaptive" "csv")
                               '("html" "text" "xml" "xhtml" "json" "adaptive"))))

(defun %json-node-output-method-lexical-p (token)
  "json-node-output-method's union: html, text, xml, xhtml."
  (%method-union-lexical-p token '("html" "text" "xml" "xhtml")))

(defun %pattern-lexical-p (pattern)
  "A predicate: is a token matched whole by PATTERN?"
  (lambda (token) (and (cl-ppcre:scan pattern token) t)))

(defparameter +serialization-parameter-lexical-domains+
  (list (cons "standalone" #'%yes-no-omit-lexical-p)
        (cons "cdata-section-elements" #'%qname-list-lexical-p)
        (cons "suppress-indentation" #'%qname-list-lexical-p)
        ;; pubid-char-string-type
        (cons "doctype-public" (%pattern-lexical-p "^[- \\r\\n\\ta-zA-Z0-9'()+,./:=?;!*#@$_%]*$"))
        ;; system-id-string-type: [^']*|[^"]*
        (cons "doctype-system" (lambda (token) (not (and (find #\' token) (find #\" token)))))
        ;; encoding-string-type
        (cons "encoding" (%pattern-lexical-p "^[A-Za-z][A-Za-z0-9._\\-]*$"))
        ;; decimal-param-type
        (cons "html-version" (%pattern-lexical-p "^[+-]?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)$"))
        (cons "method" #'%output-method-lexical-p)
        (cons "json-node-output-method" #'%json-node-output-method-lexical-p)
        ;; NMTOKEN-param-type
        (cons "normalization-form" #'cl-xml-vocabularies/xml-names:nmtoken-p))
  "(NAME . PREDICATE) for each Serialization 3.1 parameter whose value type
   in Serialization 3.1 B Schema for Serialization Parameters is narrower
   than a string or a token and not the yes-no type: the predicate over the
   value, its surrounding whitespace collapsed away. A boolean parameter is
   the yes-no type (SERIALIZATION-PARAMETER-TYPE :BOOLEAN); every other one
   takes any value. internal record of 2026-12-05.")

(defun serialization-parameter-lexical-valid-p (name value)
  "Is VALUE, a parameter's LEXICAL form as an output:serialization-parameters
   element or an XQuery output declaration writes it, in parameter NAME's
   domain? The domain is the TYPE Serialization 3.1 B Schema for
   Serialization Parameters gives the parameter element's value attribute:
   the yes-no type for a boolean parameter, a narrower one for those
   +SERIALIZATION-PARAMETER-LEXICAL-DOMAINS+ names (standalone's
   yes-no-omit, the QName lists, the public and system identifiers,
   encoding, html-version's decimal, the method unions, normalization-form's
   NMTOKEN), and any value for a string or token parameter. Serialization
   3.1 §3.1's lax validation against that schema (err:SEPM0017 there,
   %CHECK-PARAMETER-CHILD); `It is an error if a parameter value is invalid
   for the defined domain' — err:SEPM0016 — for an output declaration
   (XQ:OUTPUT-DECLARATIONS, XQuery 3.1 §2.2.4: `the values permitted for each
   option are the same as the values allowed in the serialization parameter
   element'). One owner for both, 2026-10-09 (S3); the boolean domain alone
   until internal record of 2026-12-05 (2026-12-05), when a method of `nosuch', an html-version
   of `five' or a QName list of `1e' was read at every door. A token type
   collapses whitespace (`yes' and a newline is yes, QT3 K2-Serialization-29)."
  (let ((token (string-trim '(#\Space #\Tab #\Return #\Newline) value))
        (domain (cdr (assoc name +serialization-parameter-lexical-domains+ :test #'string=))))
    (cond (domain (and (funcall domain token) t))
          ((eq (serialization-parameter-type name) :boolean) (%yes-no-lexical-p token))
          (t t))))

(defvar *default-output-version* "1.0"
  "THE DEFAULT OUTPUT VERSION — the XML version a door writes its result as
   when nothing it was given names one (no explicit version parameter, no
   output declaration): the query result's serialization
   (XQ:SERIALIZE-QUERY-RESULT) and a stylesheet's output definition that
   names no version (XSLT::%SPEC-WITH-DEFAULT-VERSION, internal record of 2026-11-14), each
   through DEFAULT-OUTPUT-VERSION-PARAMETER.
   XQuery 3.1 appendix D makes `The default values for the ... version
   parameters' implementation-defined (spec:xquery-31#id-impl-defined-items);
   here \"1.0\", what most XML parsers read, so a query's result starts
   `<?xml version=\"1.0\"' unless told otherwise.

   SEPARATE FROM THE ENGINE'S XML VERSION (*XML-CHARACTER-VERSION*, \"1.1\"),
   which decides what a query may COMPUTE (internal record of 2026-11-13, decision of 2026-11-12), not what
   its result is WRITTEN as (internal record of 2026-11-14, decision of 2026-11-09). From X11 (2026-10-15)
   until 2026-11-14 the one variable decided both, so every query result was
   written as XML 1.1 once the engine's version became 1.1. A HOST binds
   \"1.1\" to have results written as 1.1: the QT3/QT4 driver does, per case,
   from the case's xml-version dependency (K2-Serialization-7, -8). Under the
   1.0 default a result holding a C0 control is SERE0006, which Serialization
   3.1 §5.1.1 asks of a 1.0 serializer (spec:ser-31#XML_VERSION). fn:serialize
   does not read this (its own parameters' defaults, 1.0); xsl:output without
   a version does since internal record of 2026-11-14 (decision of 2026-11-10; XSLT 3.0 §26 leaves its
   default implementation-defined), until then \"1.0\" whatever was bound.")

(defun default-output-version-parameter (parameters)
  "The (\"version\" . V) a door that serializes by default adds to its
   PARAMETERS (an alist of serialization parameter names to values), or NIL:
   V is *DEFAULT-OUTPUT-VERSION*, supplied only when PARAMETERS name no
   version and V is not the serializer's own default, 1.0 (so the 1.0
   default leaves PARAMETERS as a 1.0 host's always were). Never under the
   html method, whose version parameter is the HTML version (`version' 1.1
   there is HTML 1.1, not HTML5: internal record of 2026-11-13, QT3 Serialization-html-57;
   decision of 2026-11-09)."
  (let ((version *default-output-version*))
    (and (string/= version "1.0")
         (not (assoc "version" parameters :test #'string=))
         (not (member (cdr (assoc "method" parameters :test #'string=))
                      '("html" "Q{}html") :test #'equal))
         (cons "version" version))))

(defun %string-item-p (x)
  "An xs:string after the function conversion rules: a string, an
untypedAtomic (cast) or an anyURI (promoted)."
  (or (stringp x)
      (and (xt:typed-value-p x) (member (xt:tv-type x) '(:untypedatomic :anyuri :string)))))

(defun %coerce-character-map-string (x)
  "One key or value X of a use-character-maps map coerced to xs:string as
spec:xpath-40#id-item-coercion-rules “Item Coercion Rules” coerce it: atomized (a node to its
string value, an xs:untypedAtomic; an array to its members), and then
exactly one string-like item (%STRING-ITEM-P: an untypedAtomic is cast, an
anyURI promoted). The string, or NIL when X cannot be coerced."
  (let ((items (mapcar (lambda (i)
                         (if (cl-xml-vocabularies/dom:node-p i)
                             (cl-xml-vocabularies/dom:string-value i)
                             i))
                       (atomize-to-sequence x))))
    (and items (null (rest items)) (%string-item-p (first items))
         (to-xpath-string (first items)))))

(defun %check-character-map-40 (v)
  "use-character-maps under 4.0: its declared type map(xs:string,
xs:string) is reached by the coercion rules (spec:fn-40#options “Options”, the option
parameter conventions: `The value that is actually supplied in the map is
converted to this required type using the coercion rules').
spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”, for a MapType: `Each key in the supplied map is
converted to the required map key type by applying the coercion rules. If
the resulting map would contain duplicate keys, a type error is raised
[err:XPTY0004]. The corresponding value is converted to the required map
value type by applying the coercion rules recursively.' So an untypedAtomic
or an element value is its string (QT4 serialize-xml-140a, -140c); a QName
key still is XPTY0004. Returns the coerced map, which every reader of the
parameter then reads (%SERIALIZATION-PARAMS)."
  (let ((out (xm:make-map-builder)) (seen '()))
    (xm:do-map (k val v)
      (let ((key (%coerce-character-map-string k))
            (value (%coerce-character-map-string val)))
        (unless (and key value)
          (coded-error "err:XPTY0004 — fn:serialize: use-character-maps must be a map(xs:string, xs:string)"))
        (when (member key seen :test #'string=)
          (coded-error "err:XPTY0004 — fn:serialize: use-character-maps: two keys coerce to ~S" key))
        (push key seen)
        (unless (= 1 (length key))
          (error "err:SEPM0016 — fn:serialize: a character map key must be one character, not ~S" key))
        (xm:map-builder-put out key value)))
    (xm:map-builder-finish out)))

(defun %check-character-map (v)
  "use-character-maps: `a map, whose keys are the characters to be mapped
(as xs:string instances), and whose corresponding values are the strings to
be substituted'. Below 4.0 a map's members get no function conversion, so an
untypedAtomic or a node value is XPTY0004 (serialize-xml-140b), as is a
QName key (139b); a key that is not ONE character is SEPM0016 (123). Under
4.0 the coercion rules reach the members (%CHECK-CHARACTER-MAP-40). Returns
the map the serializer reads."
  (unless (xm:xdm-map-p v)
    (coded-error "err:XPTY0004 — fn:serialize: use-character-maps must be a map(xs:string, xs:string)"))
  (when (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
    (return-from %check-character-map (%check-character-map-40 v)))
  (xm:do-map (k val v)
    (unless (and (stringp k) (stringp (if (and (consp val) (null (cdr val))) (car val) val)))
      (coded-error "err:XPTY0004 — fn:serialize: use-character-maps must be a map(xs:string, xs:string)"))
    (unless (= 1 (length k))
      (error "err:SEPM0016 — fn:serialize: a character map key must be one character, not ~S" k)))
  v)

(defun %convert-serialization-item (name type x)
  "One item X of parameter NAME, converted to TYPE as the function conversion
rules convert it (an untypedAtomic cast to xs:boolean) and checked —
err:XPTY0004 when it is not an instance afterwards. An xs:decimal is
either of its two representations (XN:DECIMAL-P): until internal record of 2026-11-23 a
non-integral literal, read as a CL ratio, was refused, so `'html-version':
4.01' was XPTY0004 where 5.0, the box, was taken (QT4 serialize-html-009)."
  (let ((x (if (and (eq type :boolean) (xt:typed-value-p x) (eq (xt:tv-type x) :untypedatomic))
               (let ((s (string-trim " " (to-xpath-string x))))
                 (cond ((member s '("true" "1") :test #'string=) :true)
                       ((member s '("false" "0") :test #'string=) :false)
                       (t (error "err:FORG0001 — fn:serialize: ~S is not an xs:boolean" s))))
               x)))
    (unless (ecase type
              (:boolean (member x '(:true :false)))
              (:string (%string-item-p x))
              (:decimal (or (integerp x) (xn:decimal-p x)))
              (:qnames (xpath-qname-p x))
              (:method (or (%string-item-p x) (xpath-qname-p x))))
      (coded-error "err:XPTY0004 — fn:serialize: parameter ~A requires ~(~A~), got ~S" name type x))
    x))

(defun %check-method-domain (name x)
  "X, the converted value of fn:serialize's method or json-node-output-method
   parameter NAME (an xs:string or an xs:QName), refused with err:SEPM0016
   when it is outside the parameter's domain; X otherwise.

   Serialization 3.1 §3 (spec:ser-31#serparam): `The value of the method
   parameter is an expanded QName. If the value has a null namespace URI,
   then the local name identifies a method specified in this document and
   MUST be one of xml, html, xhtml, text, json , or adaptive'; `If the
   namespace URI is non-null, then it identifies an implementation-defined
   output method' (json-node-output-method's: `one of xml, xhtml, html or
   text'). F&O 3.1 fn:serialize (spec:fn-31#func-serialize): `If the value is
   of the correct type, but does not satisfy the rules for that parameter
   defined in [XSLT and XQuery Serialization 3.1], then a dynamic error
   [err:SEPM0016]SER31 is raised.' A string is read by the lexical domain the
   element form and an output declaration use (%OUTPUT-METHOD-LEXICAL-P,
   %JSON-NODE-OUTPUT-METHOD-LEXICAL-P: a name, Q{}name, a prefixed QName or
   an EQName with a namespace); an xs:QName by its namespace, then its local
   name. Until internal record of 2026-12-07 (internal record of 2026-12-07 F8) the map form checked the TYPE only,
   and serialize(<a/>, map{'method': 'nope'}) serialized as xml."
  (let ((domain (if (string= name "json-node-output-method")
                    #'%json-node-output-method-lexical-p
                    #'%output-method-lexical-p)))
    (unless (if (xpath-qname-p x)
                (let ((uri (xpath-qname-namespace x)))
                  (or (and uri (plusp (length uri)))
                      (funcall domain (xpath-qname-local-name x))))
                (funcall domain (string-trim '(#\Space #\Tab #\Return #\Newline)
                                             (to-xpath-string x))))
      (coded-error "err:SEPM0016 — fn:serialize: ~S is not a value of the ~A parameter (Serialization 3.1 §3: a name without a namespace must be one the specification defines)"
                   (if (xpath-qname-p x)
                       (format nil "Q{~a}~a" (or (xpath-qname-namespace x) "") (xpath-qname-local-name x))
                       (to-xpath-string x))
                   name))
    x))

(defun %check-serialization-param (name value)
  "VALUE (a sequence) against NAME's required type, F&O 3.1 §14.7.3 under the
option parameter conventions, AFTER the function conversion rules — an
array atomizes to its members (cdata-section-elements as [QName(…), …],
serialize-xml-106a), an untypedAtomic is cast (indent as
xs:untypedAtomic('false'), 142b). Returns the converted value; err:XPTY0004
on a mismatch: `\"indent\": \"yes\"' is a string where xs:boolean is
required (102), `(true(), false())' two where one is (json-135). Until
2026-10-03 every value was coerced, so all of these serialized."
  (let* ((type (serialization-parameter-type name))
         (items (loop for x in (if (listp value) value (list value))
                      if (and (vectorp x) (not (stringp x))) append (coerce x 'list)
                        else collect x)))
    (cond
      ((null type) value)
      ((eq type :character-map) (if items (%check-character-map (first items)) value))
      ((and (not (eq type :qnames)) (rest items))
       (coded-error "err:XPTY0004 — fn:serialize: parameter ~A takes at most one value" name))
      ((eq type :qnames) (mapcar (lambda (x) (%convert-serialization-item name type x)) items))
      ;; a method's DOMAIN, after its type (SEPM0016, internal record of 2026-12-07)
      ((eq type :method)
       (and items (%check-method-domain name (%convert-serialization-item name type (first items)))))
      (t (and items (%convert-serialization-item name type (first items)))))))

(defun %serialization-params (params)
  "Translate fn:serialize's $params into the keyword plist the serializer
   wants. A MAP has each entry checked against F&O 3.1 §14.7.3's required
   type first (%CHECK-SERIALIZATION-PARAM); keys outside the table are
   ignored — the parameter set is open. An output:serialization-parameters
   ELEMENT (the other form §14.7.3 allows) is handed on as
   :PARAMETER-ELEMENT, for the serializer to validate and read (the xslt
   module owns that format). Until 2026-10-03 an element was ignored."
  (let ((p (if (and (consp params) (null (cdr params))) (car params) params))
        (out nil))
    (cond
      ((and p (not (xm:xdm-map-p p)) (cl-xml-vocabularies/dom:node-p p))
       (list :parameter-element p))
      ((xm:xdm-map-p p)
       (let ((converted (xm:make-map-builder)))
         (xm:do-map (k v p)
           (when (stringp k) (xm:map-builder-put converted k (%check-serialization-param k v))))
         (setf p (xm:map-builder-finish converted)))
       ;; the checked map itself, for the serializer to read EVERY parameter
       ;; through the parser the element form uses (PARAMETER-MAP-OUTPUT-SPEC)
       (setf (getf out :parameter-map) p)
       (flet ((get* (k) (let ((v (xm:map-lookup p k)))
                          (if (consp v) (car v) v))))
         (let ((m (get* "method")))
           (when m (setf (getf out :method)
                         (intern (string-upcase (to-xpath-string m)) :keyword))))
         (let ((i (get* "indent")))
           (when i (setf (getf out :indent) (eq i :true))))
         (let ((o (get* "omit-xml-declaration")))
           (when o (setf (getf out :omit-xml-declaration) (eq o :true))))
         (let ((e (get* "encoding")))
           (when e (setf (getf out :encoding) (to-xpath-string e))))
         (let ((s (get* "item-separator")))
           (when s (setf (getf out :item-separator) (to-xpath-string s))))
         (let ((cm (get* "use-character-maps")))
           (when cm
             (setf (getf out :character-map-entries)
                   (let ((entries '()))
                     (xm:do-map (k v cm (nreverse entries))
                       (push (cons (char k 0) (if (consp v) (car v) v)) entries))))))
         ;; The two parameters the JSON output method reads beyond
         ;; method/indent (Serialization 3.1 §9.1.16 and Serialization 3.1 §9.1.17; F&O 3.1
         ;; §14.7.3's table: json-node-output-method is
         ;; `union(xs:string, xs:QName)?', allow-duplicate-names
         ;; `xs:boolean?' — "true() means yes"). Read 2026-09-16 with
         ;; the JSON output method itself (SERIALIZE-JSON-ITEMS).
         (let ((jm (get* "json-node-output-method")))
           (when jm (setf (getf out :json-node-output-method)
                          (intern (string-upcase (to-xpath-string jm)) :keyword))))
         (let ((ad (get* "allow-duplicate-names")))
           (when ad (setf (getf out :allow-duplicate-names) (eq ad :true)))))
       out))))

(defun fn:|serialize| (nodes &optional params)
  "fn:serialize($arg as item()*, $params as item()?) => xs:string

   Under 4.0 a map's undescribed parameter is XPTY0004: `If the second
   argument is supplied as a map, then the option parameter conventions
   apply', its names the section's parameter table (%OPTIONS-MAP-40, X45a).
   Below 4.0 F&O 3.1's open set holds (%SERIALIZATION-PARAMS ignores an
   unknown key); an output:serialization-parameters element is not a map
   and is the serializer's to validate."
  (%options-map-40 params "serialize" "fn:serialize")
  (cond
    ((null *serialize-hook*)
     (error "fn:serialize: serializer not installed (xslt module not loaded)"))
    (t (funcall *serialize-hook* nodes (%serialization-params params)))))
