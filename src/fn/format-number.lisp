;;;; format-number.lisp — fn:format-number per F&O §4.7.4 / XSLT §17.4
;;;;
;;;; Formats a numeric value using a picture string. The picture
;;;; describes the desired structure of the output (mandatory and
;;;; optional digits, decimal separator, grouping separator, signs,
;;;; percent / per-mille, exponent). The decimal-format is the
;;;; bag of customisable characters (digit-zero, decimal-separator,
;;;; etc.); without an xsl:decimal-format declaration the default
;;;; format is used per spec.
;;;;
;;;; First-cut scope:
;;;; - default decimal format only (named formats deferred until
;;;;   xsl:decimal-format support lands)
;;;; - mandatory digits (`0`), optional digits (`#`), decimal
;;;;   separator (`.`), grouping separator (`,`)
;;;; - prefix / suffix literal characters
;;;; - special values: NaN → "NaN", positive infinity → "Infinity",
;;;;   negative infinity → "-Infinity"
;;;;
;;;; Deferred:
;;;; - exponent sub-pattern (`E`)
;;;; - percent / per-mille (`%`, `‰`)
;;;; - explicit negative sub-picture after `;`
;;;; - named decimal formats / xsl:decimal-format
;;;; - 3-arg form's $decimal-format-name argument

(in-package #:cl-xml-vocabularies/fn)

(defstruct decimal-format
  "Default characters per F&O §4.7.4 / XSLT §17.4. Picture parsing
   reads pattern-separator, digit, decimal-separator, etc. from
   here so future xsl:decimal-format support can substitute a
   non-default instance without altering the parser."
  (decimal-separator #\.)
  (grouping-separator #\,)
  (digit #\#)
  (zero-digit #\0)
  (pattern-separator #\;)
  (minus-sign #\-)
  (percent #\%)
  (per-mille (code-char #x2030))
  ;; XPath 3.1 §2.1.1 @exponent-separator-default: "the default value is the character (e)" — and
  ;; matched as THAT character; `E' in a picture is passive text.
  (exponent #\e)
  (nan "NaN")
  ;; XPath 3.1 §2.1.1 @infinity-default and XSLT 3.0 §4.7: "the default value is the string
  ;; Infinity". Until 2026-09-20 this was "INF", for QT3's cbcl-fn-format-
  ;; number-004..007 — which DECLARE <decimal-format infinity="INF"/> in
  ;; their environment (the driver applies it); numberformat37 asks the
  ;; default and expects Infinity, as SaxonJ-HE 13.0 answers.
  (infinity "Infinity")
  ;; spec:fn-40#func-format-number “fn:format-number” (fn:format-number's options): decimal-separator,
  ;; grouping-separator, exponent-separator, percent and per-mille may be
  ;; `a single character, or a single character followed by U+003A (COLON,
  ;; :) followed by an arbitrary string. Such a property identifies two
  ;; values: a single character called the marker, which is used to
  ;; represent the property in the picture string; and an arbitrary string
  ;; called the rendition which is used to represent in the property in the
  ;; result string.' The slots above are the MARKERS; this alist,
  ;; (PROPERTY . RENDITION), holds the renditions given, and a property
  ;; absent from it renders as its marker (%RENDITION). X48b.
  (renditions '()))

(defparameter *default-decimal-format* (make-decimal-format)
  "Used when no xsl:decimal-format is in scope. Instance is
   shareable since decimal-format structs are immutable in
   practice — fields are only read.")

(defvar *decimal-formats-registry* nil
  "Hash table of decimal-format-name → fn:decimal-format, populated
   by xslt:transform from the compiled stylesheet's decimal-formats.
   NIL during bare-XPath evaluation. fn:format-number consults this
   when given a 3-arg form with a non-NIL name. Lookup key NIL means
   'the default decimal-format declared via xsl:decimal-format with
   no @name attribute'; absent → built-in *default-decimal-format*.")

(defgeneric decimal-formats-of (stylesheet)
  (:documentation
   "The decimal-format table of STYLESHEET — the package whose component
    is RUNNING, as the XPath runtime's stylesheet slot holds it. XSLT
    3.0 makes decimal formats package-local: a used package's function
    formats with the used package's declarations, whatever the
    principal declares (use-package-101, override-misc-006). The XSLT
    layer specialises this on its stylesheet struct; the default method
    answers *DECIMAL-FORMATS-REGISTRY*, which xslt:transform binds to
    the principal's table for the runtime-less callers and bare XPath.
    A generic function rather than a hook variable so no install site
    needs declaring (this file loads before src/xslt).")
  (:method ((stylesheet t)) *decimal-formats-registry*))

(defun decimal-format-key (uri local)
  "The registry key of the decimal format named {URI}LOCAL: its expanded
   name, spelled canonically. Every writer (xsl:decimal-format, a QT3
   environment) and the reader (RESOLVE-DECIMAL-FORMAT) key through this,
   so `p:eu', `q:eu' with q bound as p is, and `Q{urn:p}eu' are one
   format (F&O 3.1 §4.7.2: the format \"whose name matches\" as an
   expanded QName). NIL — the unnamed format — is not a key made here."
  (concatenate 'string "Q{" (or uri "") "}" local))

(defun decimal-format-name-key (name resolve-prefix)
  "NAME (an xsl:decimal-format @name, or fn:format-number's third
   argument) as a registry key. F&O 3.1 §4.7.2: \"after removal of
   leading and trailing whitespace … in the form of an EQName\" — a
   URIQualifiedName, a lexical QName whose prefix RESOLVE-PREFIX maps to
   a URI (NIL when unbound), or an NCName in no namespace. A zero-length
   name is the unnamed format (\"if present and non-empty\").
   (values KEY NIL), or (values NIL REASON) when NAME is not an EQName or
   its prefix is unbound — each caller raises its own code."
  (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) name)))
    (cond
      ((zerop (length s)) (values nil nil))
      ((and (> (length s) 1) (string= "Q{" s :end2 2))
       (let ((close (position #\} s)))
         (if (and close (%ncname-p (subseq s (1+ close))))
             (values (decimal-format-key
                      (cl-xml-vocabularies/eqname:normalize-braced-uri (subseq s 2 close))
                      (subseq s (1+ close)))
                     nil)
             (values nil (format nil "~S is not an EQName" s)))))
      (t
       (let* ((colon (position #\: s))
              (prefix (and colon (subseq s 0 colon)))
              (local (if colon (subseq s (1+ colon)) s)))
         (cond
           ((not (and (%ncname-p local) (or (null prefix) (%ncname-p prefix))))
            (values nil (format nil "~S is not an EQName" s)))
           ((null prefix) (values (decimal-format-key "" local) nil))
           (t (let ((uri (funcall resolve-prefix prefix)))
                (if uri
                    (values (decimal-format-key uri local) nil)
                    (values nil (format nil "the prefix of ~S is not bound" s)))))))))))

(defparameter +decimal-format-rendition-properties+
  '("decimal-separator" "grouping-separator" "exponent-separator" "percent" "per-mille")
  "The properties spec:fn-40#func-format-number “fn:format-number” types `xs:string (: matching '.|.:.*' :)' —
   a marker and a rendition (DECIMAL-FORMAT-RENDITIONS). X48b.")

(defun set-decimal-format-property (df name value)
  "Set the property NAME of the decimal format DF from the string VALUE, and
   return DF: the ONE map from a property's name, as every host spells it
   (XQuery 3.1 §4.10 DFPropertyName, an xsl:decimal-format attribute, a QT3
   <decimal-format> attribute), to the slot fn:format-number reads. infinity
   and NaN take VALUE whole; every other property is a character and takes
   VALUE's first, NIL for an empty VALUE. Judging VALUE is the host's (its
   codes differ: XQST0097 in XQuery, XTSE0020 in XSLT). Added 2026-10-08,
   when XQuery's declaration became the third writer of this mapping after
   the XSLT compiler's two.

   A marker-and-rendition property (+DECIMAL-FORMAT-RENDITION-PROPERTIES+)
   given as `M:RENDITION' sets the marker M and records RENDITION
   (DECIMAL-FORMAT-RENDITIONS): spec:fn-40#func-format-number “fn:format-number”, `In the absence of the
   colon the single character value is used both as the marker and the
   rendition.' At XSLT 3.0 the attribute model refuses such a value
   (XTSE0020), so only a 4.0 host passes one (X48b)."
  (let ((c (and (plusp (length value)) (char value 0))))
    (when (and (member name +decimal-format-rendition-properties+ :test #'string=)
               (> (length value) 1) (char= (char value 1) #\:))
      (push (cons name (subseq value 2)) (decimal-format-renditions df)))
    ;; spec:fn-40#func-format-number “fn:format-number”'s minus-sign is `Type: xs:string', no marker: a longer
    ;; value is written whole (`minus ', QT4 numberformat-550), as its
    ;; rendition; a host that admits only a character never passes one
    ;; (afl-q5 Q5D, 2026-10-18)
    (when (and (string= name "minus-sign") (> (length value) 1))
      (push (cons name value) (decimal-format-renditions df)))
    (cond ((string= name "decimal-separator") (setf (decimal-format-decimal-separator df) c))
          ((string= name "grouping-separator") (setf (decimal-format-grouping-separator df) c))
          ((string= name "infinity") (setf (decimal-format-infinity df) value))
          ((string= name "minus-sign") (setf (decimal-format-minus-sign df) c))
          ((string= name "NaN") (setf (decimal-format-nan df) value))
          ((string= name "percent") (setf (decimal-format-percent df) c))
          ((string= name "per-mille") (setf (decimal-format-per-mille df) c))
          ((string= name "zero-digit") (setf (decimal-format-zero-digit df) c))
          ((string= name "digit") (setf (decimal-format-digit df) c))
          ((string= name "pattern-separator") (setf (decimal-format-pattern-separator df) c))
          ((string= name "exponent-separator") (setf (decimal-format-exponent df) c))
          (t (error "~S names no decimal-format property" name))))
  df)

(declaim (inline %given-rendition %write-marker))

(defun %given-rendition (df property)
  "The rendition DF was given for PROPERTY (spec:fn-40#func-format-number “fn:format-number”), or NIL when it
   renders as its marker. The judgment is made once, when the decimal format
   is declared (SET-DECIMAL-FORMAT-PROPERTY); a format without one — every
   3.1 format — answers NIL from one slot read, so a 3.1 call costs nothing
   per number (afl-tb TB2, 2026-10-18: X48b's per-number strings had made
   the perf-ratchet row format-number 9% dearer)."
  (let ((renditions (decimal-format-renditions df)))
    (and renditions
         (cdr (assoc property renditions :test #'string=)))))

(defun %rendition (df property marker)
  "How the PROPERTY, whose MARKER character the picture holds, is written in
   the result: its rendition, or MARKER itself (spec:fn-40#func-format-number “fn:format-number”). X48b."
  (or (%given-rendition df property) (string marker)))

(defun %write-marker (df property marker out)
  "Write PROPERTY, whose MARKER the picture holds, to OUT as spec:fn-40#func-format-number “fn:format-number”
   renders it: its rendition when DF was given one (%GIVEN-RENDITION), the
   MARKER character itself otherwise — written as a character, so a format
   without renditions conses nothing here (afl-tb TB2, 2026-10-18)."
  (let ((rendition (%given-rendition df property)))
    (if rendition
        (write-string rendition out)
        (write-char marker out))))

(defun %render-passive (text df)
  "TEXT, a sub-picture's prefix or suffix, as it is written: the percent and
   per-mille markers in it as their renditions (%RENDITION), every other
   character as itself. X48b."
  (if (null (decimal-format-renditions df))
      text
      (with-output-to-string (out)
        (loop for ch across text
              do (cond ((eql ch (decimal-format-percent df))
                        (write-string (%rendition df "percent" ch) out))
                       ((eql ch (decimal-format-per-mille df))
                        (write-string (%rendition df "per-mille" ch) out))
                       (t (write-char ch out)))))))

(defun resolve-decimal-format (name)
  "Resolve a decimal-format-name (or NIL) against the RUNNING package's
   table (DECIMAL-FORMATS-OF the runtime's stylesheet; the principal's
   *decimal-formats-registry* when there is none). Returns the matching
   decimal-format struct, or *default-decimal-format* when:

     - NAME is NIL or zero-length after trimming, and no default
       declaration has been made
     - the registry is absent (bare XPath evaluation) and NAME is NIL

   NAME is an EQName (DECIMAL-FORMAT-NAME-KEY): its prefix resolves in
   the STATIC context — the resolver the xs:QName constructor uses — and
   the registry is keyed by expanded name, so `q:eu' finds the format
   declared `p:eu' when q and p are bound alike (F&O 3.1 §4.7.2). Until
   2026-09-24 the name was matched as WRITTEN: `q:eu', `Q{urn:p}eu' and
   ` eu ' were FODF1280 where SaxonJ-HE 13.0 and the spec find the
   format (probe p37 d08/d09/d17).

   Signals FODF1280 when NAME is not an EQName, uses an unbound prefix,
   or names no declared format — per F&O §4.7.2."
  (multiple-value-bind (key reason)
      (if name
          (decimal-format-name-key
           (to-xpath-string name)
           ;; the calling expression's in-scope namespaces only, in a
           ;; stylesheet: F&O 3.1 §4.7.2's FODF1280 for `a prefix that is not
           ;; found in the statically known namespaces' (internal record of 2026-12-13)
           (lambda (prefix)
             (values (cl-xml-vocabularies/dom:resolve-lexical-qname-prefix prefix))))
          (values nil nil))
    (when reason
      (error "fn:format-number FODF1280: decimal-format name ~A" reason))
    (let ((registry (decimal-formats-of
                     (and *xpath-runtime* (xpath-runtime-xslt-stylesheet *xpath-runtime*)))))
      (cond
        ((null registry)
         ;; No registry is bare XPath, where F&O 3.1 §4.7.2's FODF1280 is
         ;; the code. XTDE1280 was XSLT 2.0's name for it and XSLT 3.0 has
         ;; none (the suite's own note on error-1280c-20: "specific to
         ;; XSLT20 (FODF1280 for XSLT30)"); QT3 numberformat107 expects
         ;; FODF1280 and got XTDE1280 until 2026-09-24.
         (cond ((null key) *default-decimal-format*)
               (t (error "fn:format-number FODF1280: no decimal-format named ~S in scope (and no decimal formats are declared)"
                         name))))
        (t
         (let ((df (gethash key registry)))
           (cond
             (df df)
             ((null key)
              ;; No explicit default declared — use built-in.
              *default-decimal-format*)
             (t (error "fn:format-number FODF1280: no decimal-format named ~S in scope"
                       name)))))))))

(defun decimal-format-picture-clash (df)
  "The first character the decimal format DF uses for two picture-string
   roles, or NIL when every role has its own. XPath 3.1 §2.1.1 (statically
   known decimal formats) names them: `decimal-separator, exponent-separator,
   grouping-separator, percent, per-mille, the family of ten decimal digits
   starting with zero-digit, digit, and pattern-separator' — their MARKERS,
   a rendition being no picture character. THE ONE OWNER of that judgment
   (afl-q5 Q5D, 2026-10-18): an XQuery declaration asks it for XQST0098
   (XQ::DECIMAL-FORMAT-DECLARATION), fn:format-number's options map for
   FODF1290 (%OPTIONS-DECIMAL-FORMAT). XSLT 3.0's XTSE1300 names a shorter
   list, without the digit family or the exponent separator, and stays the
   XSLT compiler's."
  (let* ((zero (char-code (decimal-format-zero-digit df)))
         (chars (append (list (decimal-format-decimal-separator df) (decimal-format-exponent df)
                              (decimal-format-grouping-separator df) (decimal-format-percent df)
                              (decimal-format-per-mille df) (decimal-format-digit df)
                              (decimal-format-pattern-separator df))
                        (loop for i below 10 collect (code-char (+ zero i))))))
    (loop for (c . rest) on chars
          when (member c rest) return c)))

(defun %format-number-option (map name)
  "The string option NAME of fn:format-number's $options MAP gives, NIL when
   absent. spec:fn-40#func-format-number “fn:format-number”: `The option parameter conventions apply' — F&O
   4.0 spec:fn-40#options “Options”, the value `is converted to the required type using the coercion
   rules', xs:string here, so a node gives its string value
   (%OPTION-ATOMIZED) and a one-member array its member (coercion atomizes an
   array: QT4 numberformat-510's `'decimal-separator': [',']'), by the
   converter every option shares (%OPTION-STRING over %OPTION-COERCED): a
   nested array its members, () XPTY0004, a map or a function FOTY0013, any
   other value XPTY0004. Until 2026-12-06 it was read by hand: [[',']] and
   a map or a function XPTY0004, () the option absent (internal record of 2026-12-06, decision
   1411)."
  (%option-string map name "fn:format-number"))

(defun %format-number-property-valid-p (name value)
  "Is VALUE in the type spec:fn-40#func-format-number “fn:format-number”'s table gives the property NAME?
   infinity, NaN and minus-sign: any xs:string; the marker-and-rendition
   properties (+DECIMAL-FORMAT-RENDITION-PROPERTIES+): `xs:string (:
   matching '.|.:.*' :)'; zero-digit: one character, and `The value must be
   a character in Unicode category Nd with decimal digit value 0 (zero)';
   digit and pattern-separator: `xs:string (: matching '.' :)'. A value
   outside it is FODF1290: `if a value of $format is not valid for the
   associated property'."
  (cond ((member name '("infinity" "NaN" "minus-sign") :test #'string=) t)
        ((member name +decimal-format-rendition-properties+ :test #'string=)
         (or (= (length value) 1)
             (and (>= (length value) 2) (char= (char value 1) #\:))))
        ((string= name "zero-digit")
         (and (= (length value) 1) (eql (text:decimal-digit-value (char-code (char value 0))) 0)))
        (t (= (length value) 1))))

(defun %format-name-eqname (value)
  "fn:format-number's format-name option VALUE as the EQName RESOLVE-DECIMAL-
   FORMAT reads, NIL when absent. spec:fn-40#func-format-number “fn:format-number”: `Type: (xs:NCName |
   xs:QName)?' — `An xs:NCName represents the local part of an xs:QName in no
   namespace', so a string is read as written and an xs:QName as Q{uri}local;
   anything else is err:XPTY0004."
  (let ((u (and value (xt:unwrap value))))
    (cond ((null value) nil)
          ((xpath-qname-p u)
           (format nil "Q{~a}~a" (or (xpath-qname-namespace u) "") (xpath-qname-local-name u)))
          ((stringp u) u)
          (t (coded-error "err:XPTY0004 — fn:format-number: format-name must be an xs:NCName or an xs:QName, not ~s"
                    value)))))

(defun %options-decimal-format (options)
  "The decimal format fn:format-number's $options MAP gives. spec:fn-40#func-format-number “fn:format-number”:
   `A base decimal format is established as follows: If the format-name
   option is present, then the decimal format in the static context
   identified by this name. Otherwise, the unnamed decimal format in the
   static context. The base decimal format is then modified using the other
   entries in the supplied $options map' — each through SET-DECIMAL-FORMAT-
   PROPERTY, the one writer, a rendition the base held for it dropped first.
   An undescribed key is XPTY0004 (%OPTIONS-MAP-40, spec:fn-40#options “Options”); a value
   outside its property's type, or a result whose picture characters are
   not distinct (DECIMAL-FORMAT-PICTURE-CLASH), is FODF1290.

   MEMOIZED by (BASE . PROPERTIES): fn:format-number caches parsed pictures
   on the format's identity (*SUB-PICTURE-CACHE*, which relies on a format
   never being built per call), so one set of options is one format. An
   empty map is the base itself. Added 2026-10-18 (afl-q5 Q5D): until then a
   map was atomized, FOTY0013."
  (let* ((map (%options-map-40 options "format-number" "fn:format-number"))
         ;; format-name, `Type: (xs:NCName | xs:QName)?', converted first (internal record of 2026-12-06): a
         ;; string or a node's value relabeled or cast to xs:NCName, an array its members,
         ;; an xs:anyURI or a non-NCName string XPTY0004, a map FOTY0013
         (base (resolve-decimal-format
                (%format-name-eqname
                 (let ((v (%option-coerced map "format-name" "(xs:NCName | xs:QName)?"
                                           "fn:format-number")))
                   (if (consp v) (car v) v)))))
         (props (loop for p in '("decimal-separator" "grouping-separator" "exponent-separator"
                                 "infinity" "minus-sign" "NaN" "percent" "per-mille"
                                 "zero-digit" "digit" "pattern-separator")
                      for v = (%format-number-option map p)
                      when v collect (cons p v))))
    (if (null props)
        base
        (let ((cache (load-time-value (host:make-hash-table* :test 'equal :synchronized t)))
              (key (cons base props)))
          (or (gethash key cache)
              (let ((df (copy-decimal-format base)))
                (setf (decimal-format-renditions df)
                      (remove-if (lambda (r) (assoc (car r) props :test #'string=))
                                 (decimal-format-renditions df)))
                (loop for (p . v) in props
                      unless (%format-number-property-valid-p p v)
                        do (error "err:FODF1290 — fn:format-number: ~s is not a valid ~a (spec:fn-40#func-format-number “fn:format-number”)" v p)
                      do (set-decimal-format-property df p v))
                (let ((c (decimal-format-picture-clash df)))
                  (when c
                    (error "err:FODF1290 — fn:format-number: the options give ~s two picture-string roles (spec:fn-40#func-format-number “fn:format-number”)" c)))
                (when (> (hash-table-count cache) 512) (clrhash cache))
                (setf (gethash key cache) df)))))))

(defun %format-number-decimal-format (options)
  "The decimal format fn:format-number's third argument OPTIONS selects. A
   string names one (RESOLVE-DECIMAL-FORMAT); under 4.0 a map gives one
   (%OPTIONS-DECIMAL-FORMAT, afl-q5 Q5D, 2026-10-18), and another function
   item — the door admits one for the choice `(xs:string | map(*))?' — is
   err:XPTY0004. Below 4.0 everything is read as it was: XSLT's
   backwards-compatible mode reaches here without the declared check, and a
   map must not begin to format there."
  (cond ((not (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
         (resolve-decimal-format options))
        ((xm:xdm-map-p options) (%options-decimal-format options))
        ((function-item-p options)
         (coded-error "err:XPTY0004 — fn:format-number: $options must be an xs:string or a map, not ~s" options))
        (t (resolve-decimal-format options))))

(defstruct sub-picture
  "Decoded structure of a sub-picture (between pattern-separators).
   PREFIX / SUFFIX are the literal characters before the first
   active pattern character and after the last; INT-MIN /
   INT-OPT are the count of `0` / `#` to the left of the decimal
   separator (in input order); FRAC-MIN / FRAC-OPT count to the
   right; GROUPING-POS is the position (from the right of the
   integer part) of each grouping separator, used to pick the
   primary grouping size at format time."
  (prefix "" :type string)
  (suffix "" :type string)
  (int-min 0 :type integer)
  (int-opt 0 :type integer)
  (frac-min 0 :type integer)
  (frac-opt 0 :type integer)
  (grouping-positions nil :type list))


;;; ===================================================================
;;; Picture analysis (gap-40, format-* phase 2) — F&O §4.7.3 /
;;; XSLT 3.0 §18.3 "analysing the picture string", rebuilt to spec.
;;;
;;; The v1 analyzer assumed the default digit family, uniform
;;; grouping, and no exponent. All three are wrong in ways the QT3
;;; corpus exercises hard:
;;;
;;;  - ANY Unicode Nd character is a mandatory-digit sign, and the
;;;    picture's digits select the OUTPUT family (`9.9999e999` has
;;;    one mandatory integer digit; Osmanya digits render Osmanya).
;;;  - Grouping positions are LITERAL unless every position is an
;;;    integer multiple of the rightmost, in which case the interval
;;;    repeats indefinitely leftwards. (`###,##0,00` = positions
;;;    {2,5}, irregular => 9876,543,21; `#,######` = {6}, regular
;;;    => groups of six forever.)
;;;  - `e` introduces an exponent only when FOLLOWED by mandatory
;;;    digits; otherwise it is passive suffix text (`9.9999eDog`).
;;;  - min-integer-size 0 omits a zero integer part entirely (`.2`),
;;;    and when both minimum sizes are zero the minimum fractional
;;;    size becomes one (so 0 renders `.0`, never bare `.`).
;;; ===================================================================

(defun %digit-sign-value (ch df)
  "Value 0-9 if CH is in DF's DECIMAL DIGIT FAMILY — the ten consecutive
   codepoints from its zero-digit (F&O 3.1 §4.7.2) — else NIL. Until
   2026-09-20 any Unicode Nd digit counted, and the picture's digits chose
   the output family; the spec's family is the decimal format's only, so
   `٠٠٠٠' under the default format has no digit at all (FODF1310,
   SaxonJ-HE 13.0), and Osmanya output comes from a format whose
   zero-digit is Osmanya (QT3 declares one where it asks for it)."
  (let ((v (- (char-code ch) (char-code (decimal-format-zero-digit df)))))
    (and (<= 0 v 9) v)))

(defstruct sub-pic
  (prefix "") (suffix "")
  (min-int 0) (min-frac 0) (max-frac 0)
  (int-groups nil)          ; literal positions, right to left
  (regular nil)             ; repeating interval, or NIL
  (frac-groups nil)
  (multiplier 1)
  (exp-char nil) (min-exp 0)
  (scale 0)                 ; §4.7.4's scaling factor N: mandatory integer digits
  (zero-digit #\0))

(defun %active-char-p (ch df)
  "Characters that delimit the numeric body. Percent / per-mille are
   deliberately NOT active: they scale the value but render as
   ordinary prefix/suffix text where the picture puts them."
  (or (%digit-sign-value ch df)
      (char= ch (decimal-format-digit df))
      (char= ch (decimal-format-decimal-separator df))
      (char= ch (decimal-format-grouping-separator df))))

(defun %exponent-position (s df)
  "Index of the exponent-separator-sign, or NIL. F&O 3.1 §4.7.3: the
   exponent-separator character `is treated as an exponent-separator-sign
   if it is both preceded and followed within the sub-picture by an active
   character. Otherwise, it is treated as a passive character' — preceded
   and followed ANYWHERE, the section's own reading of those words. `A
   sub-picture must not contain more than one character that is treated as
   an exponent-separator-sign': err:FODF1310 (`9.99e99e99'). The character
   is the format's exponent-separator EXACTLY (CHAR=): until 2026-09-20
   CHAR-EQUAL let `0.00E0' take `E' for the default `e', where F&O 3.1
   makes it passive. Until 2026-10-03 the sign had to be IMMEDIATELY
   followed by a mandatory digit, so `.e99' had no exponent and slipped
   past the mantissa rule."
  (let* ((e (decimal-format-exponent df))
         (signs (loop for i from 0 below (length s)
                      when (and (char= (char s i) e)
                                (find-if (lambda (c) (%active-char-p c df)) s :end i)
                                (find-if (lambda (c) (%active-char-p c df)) s :start (1+ i)))
                        collect i)))
    (when (rest signs)
      (error "err:FODF1310 — more than one exponent separator: ~s" s))
    (first signs)))

(defun %validate-mantissa-and-exponent (picture df exp-pos)
  "Four more of F&O 3.1 §4.7.3's rules, each err:FODF1310 — added
   2026-10-03, when the QT3 cases for each were the missing refusals:
   `The mantissa part of a sub-picture … must contain at least one
   character that is either an ·optional digit character· or a member of
   the ·decimal digit family·' (`.e99', `fred.ginger'); `A sub-picture must
   not contain two adjacent instances of the grouping-separator character'
   (`#,,###', `#.#,,#'); `A sub-picture that contains a percent or
   per-mille character must not contain a character treated as an
   exponent-separator-sign' (`9.9999e999%'); and the exponent-separator-sign
   `must be followed by one or more characters that are members of the
   ·decimal digit family·, and it must not be followed by any active
   character that is not a member of the ·decimal digit family·'."
  (let ((mantissa (if exp-pos (subseq picture 0 exp-pos) picture))
        (grp (decimal-format-grouping-separator df)))
    (unless (find-if (lambda (c) (or (%digit-sign-value c df) (char= c (decimal-format-digit df))))
                     mantissa)
      (error "err:FODF1310 — the mantissa has no digit or digit-sign: ~s" picture))
    (when (search (coerce (list grp grp) 'string) picture)
      (error "err:FODF1310 — two adjacent grouping separators: ~s" picture))
    (when exp-pos
      (when (or (find (decimal-format-percent df) picture) (find (decimal-format-per-mille df) picture))
        (error "err:FODF1310 — a percent or per-mille sign with an exponent: ~s" picture))
      (let ((after (subseq picture (1+ exp-pos))))
        (unless (and (find-if (lambda (c) (%digit-sign-value c df)) after)
                     (every (lambda (c) (or (%digit-sign-value c df) (not (%active-char-p c df)))) after))
          (error "err:FODF1310 — the exponent separator must be followed by digits only: ~s" picture))))))

(defun validate-sub-picture (picture df first-active last-active)
  "The sub-picture validity rules of F&O §4.7.3, all FODF1310.

   The parser previously checked one of them — that a sub-picture
   contains a digit at all — and accepted every other malformed
   picture the corpus offers, computing some number from it. A
   format-number picture is a small language, and the rules are the
   part that says which sentences are in it.

   Each rule is grounded in the case that asks for it, because a
   picture rule stated from memory is how you reject `9.9999e9`."
  (let* ((dec (decimal-format-decimal-separator df))
         (grp (decimal-format-grouping-separator df))
         (pct (decimal-format-percent df))
         (mil (decimal-format-per-mille df))
         (exp-pos (%exponent-position picture df))
         (body-end (if exp-pos exp-pos (1+ last-active))))
    (%validate-mantissa-and-exponent picture df exp-pos)
    ;; error-1310b `#.#.#` — a sub-picture has at most one of these.
    (when (> (count dec picture) 1)
      (error "err:FODF1310 — more than one decimal separator: ~s" picture))
    ;; error-1310c `%0.0%` and 1310d `%0.0‰` — at most one scaling
    ;; sign, of either kind, not one of each.
    (when (> (+ (count pct picture) (count mil picture)) 1)
      (error "err:FODF1310 — more than one percent or per-mille sign: ~s"
             picture))
    ;; error-1310a `#!#!#`, 1310e `[.]![.]`, 1310f `0$0` — the active
    ;; region is contiguous: between the first and last active
    ;; character there is nothing passive. Bounded at the exponent
    ;; separator, which is active in its own right and would otherwise
    ;; make `9.9999e9` illegal — the rule rejecting a legal picture is
    ;; the failure mode this check is one line away from.
    (loop for i from first-active below body-end
          for ch = (char picture i)
          unless (%active-char-p ch df)
            do (error "err:FODF1310 — ~:[character~;~:*`~c'~] is not allowed ~
                       between the digits of a picture: ~s" ch picture))
    (let* ((body (subseq picture first-active body-end))
           (dot (position dec body))
           (int-part (if dot (subseq body 0 dot) body))
           (frac-part (if dot (subseq body (1+ dot)) "")))
      ;; error-1310g `00,.0` — a grouping separator may not sit against
      ;; the decimal separator, nor end the integer part.
      (when (and (plusp (length int-part))
                 (char= (char int-part (1- (length int-part))) grp))
        (error "err:FODF1310 — grouping separator at the end of the ~
                integer part: ~s" picture))
      (when (and (plusp (length frac-part))
                 (char= (char frac-part 0) grp))
        (error "err:FODF1310 — grouping separator immediately after the ~
                decimal separator: ~s" picture))
      ;; error-1310h `0#.00` — in the INTEGER part the optional digits
      ;; come first: no digit-sign after a mandatory digit.
      (let ((seen-mandatory nil))
        (loop for ch across int-part
              do (cond ((%digit-sign-value ch df) (setf seen-mandatory t))
                       ((and (char= ch (decimal-format-digit df)) seen-mandatory)
                        (error "err:FODF1310 — optional digit after a ~
                                mandatory one in the integer part: ~s"
                               picture)))))
      ;; error-1310i `00.##0` — and in the FRACTIONAL part the mirror:
      ;; mandatory digits first, no mandatory digit after an optional.
      (let ((seen-optional nil))
        (loop for ch across frac-part
              do (cond ((char= ch (decimal-format-digit df))
                        (setf seen-optional t))
                       ((and (%digit-sign-value ch df) seen-optional)
                        (error "err:FODF1310 — mandatory digit after an ~
                                optional one in the fractional part: ~s"
                               picture))))))))

(defvar *sub-picture-cache*
  (host:make-hash-table* :test 'equal :synchronized t)
  "Parsed sub-pictures, keyed on (PICTURE-STRING . DECIMAL-FORMAT) —
   the decimal-format struct by identity, which is stable: it is a
   registry entry or *DEFAULT-DECIMAL-FORMAT*, never built per call.

   WHY IT EXISTS. Measured 2026-09-17 (narrative literal-hoisting-
   2026-09): fn:format-number re-parsed its picture on every call —
   PARSE-SUB-PICTURE was 0.55 of a 1.3 µs call and 416 of its 1,856
   bytes, twice that with a negative sub-picture — and a stylesheet
   formats one picture against every number it prints. A picture is a
   LITERAL in almost every stylesheet ever written; in a compiled tier
   it compiles away entirely, and this memo is the interpreter's
   nearest equivalent (the same shape as *REGEX-CACHE*, for the same
   reason). Sound because a SUB-PIC is never written after
   %PARSE-SUB-PICTURE returns.

   Only SUCCESSFUL parses are cached: an invalid picture must go on
   raising FODF1310 every time, not raise once and be remembered.
   Bounded like the regex cache: past *SUB-PICTURE-CACHE-LIMIT*
   entries it is cleared rather than grown, so a stylesheet that
   computes pictures cannot make it unbounded.")

(defparameter *sub-picture-cache-limit* 512
  "Entries past which *SUB-PICTURE-CACHE* is cleared rather than grown.
   A stylesheet has a handful of pictures; 512 is far above any
   literal population and far below any leak.")

(defun %analyse-integer-part (sp int-part df)
  "F&O 3.1 §4.7.4 for the integer part: the minimum-integer-part-size and
   the scaling factor (both `the number of ·decimal digit family·
   characters found in the integer part'), and the
   integer-part-grouping-positions. The grouping is REGULAR when a G makes
   every separator position a multiple of G and `Every position in the
   integer part of the sub-picture that is a positive integer multiple of G
   is occupied by a grouping-separator' — the second half was missing until
   2026-10-03, so `####,##' (one separator at 2, four digit signs beyond)
   repeated as 64,21,20 where the section gives 6421,20. Returns whether
   the part holds an optional digit sign (the third adjustment's test)."
  (let ((pos 0) (groups nil) (mandatory 0) (optional nil))
    (loop for i from (1- (length int-part)) downto 0
          for ch = (char int-part i)
          do (cond ((char= ch (decimal-format-grouping-separator df))
                    (when (plusp pos) (pushnew pos groups)))
                   ((char= ch (decimal-format-digit df)) (incf pos) (setf optional t))
                   ((%digit-sign-value ch df) (incf pos) (incf mandatory))))
    (setf groups (sort groups #'<)
          (sub-pic-min-int sp) mandatory
          (sub-pic-scale sp) mandatory
          (sub-pic-int-groups sp) groups)
    (let ((g (first groups)))
      (when (and g (every (lambda (p) (zerop (mod p g))) groups)
                 (loop for m from g below pos by g always (member m groups)))
        (setf (sub-pic-regular sp) g)))
    optional))

(defun %analyse-fractional-part (sp frac-part df)
  "F&O 3.1 §4.7.4 for the fractional part: minimum-fractional-part-size
   (its decimal-digit-family characters), maximum-fractional-part-size (all
   its digit signs), and the fractional-part-grouping-positions — `the
   total number of ·optional digit character· and ·decimal digit family·
   characters that appear within the fractional part of the sub-picture
   and to the left of the grouping-separator character'. Until 2026-10-03
   these were never recorded, so `#.#,##,#' printed 12345.6789."
  (let ((minf 0) (maxf 0) (groups nil))
    (loop for ch across frac-part
          do (cond ((char= ch (decimal-format-grouping-separator df))
                    (when (plusp maxf) (push maxf groups)))
                   ((char= ch (decimal-format-digit df)) (incf maxf))
                   ((%digit-sign-value ch df) (incf maxf) (incf minf))))
    (setf (sub-pic-min-frac sp) minf
          (sub-pic-max-frac sp) maxf
          (sub-pic-frac-groups sp) (nreverse groups))))

(defun %adjust-minima (sp int-optional-p)
  "F&O 3.1 §4.7.4's three adjustments, in the section's order:
   (1) `If … minimum-integer-part-size and maximum-fractional-part-size are
   both zero': with an exponent separator both fractional sizes become 1
   (`#.e9' formats 0.123 as 0.1e0), otherwise the minimum integer size
   becomes 1 (`#' formats 0.23 as 0);
   (2) with an exponent separator, a zero minimum integer size and `at least
   one ·optional digit character· in the integer part', the minimum integer
   size becomes 1 (`#.9e9' gives 0.1e0 where `.9e9' gives .1e0);
   (3) if both minimum sizes are still zero, the minimum fractional size
   becomes 1. Until 2026-10-03 (2) was missing and (1) ignored the
   exponent."
  (let ((exponent-p (sub-pic-exp-char sp)))
    (when (and (zerop (sub-pic-min-int sp)) (zerop (sub-pic-max-frac sp)))
      (if exponent-p
          (setf (sub-pic-min-frac sp) 1 (sub-pic-max-frac sp) 1)
          (setf (sub-pic-min-int sp) 1)))
    (when (and exponent-p (zerop (sub-pic-min-int sp)) int-optional-p)
      (setf (sub-pic-min-int sp) 1))
    (when (and (zerop (sub-pic-min-int sp)) (zerop (sub-pic-min-frac sp)))
      (setf (sub-pic-min-frac sp) 1))))

(defun %parse-sub-picture (picture df)
  "Analyse one sub-picture into a SUB-PIC per §18.3 @sub-picture-analysis. The uncached
   analysis; PARSE-SUB-PICTURE in front of it memoises the result per
   (picture . decimal-format), which is sound because nothing writes a
   SUB-PIC slot after this function returns (every setf of a sub-pic-
   accessor is in this function — checked 2026-09-17). The output digits
   are DF's family (its zero-digit), whatever family's members spell the
   picture — which can only be DF's own (%DIGIT-SIGN-VALUE)."
  (let* ((n (length picture))
         (first-active (position-if (lambda (c) (%active-char-p c df)) picture))
         (last-active (position-if (lambda (c) (%active-char-p c df)) picture
                                   :from-end t)))
    (unless first-active
      (error "err:FODF1310 — picture contains no digit or digit-sign: ~s"
             picture))
    (validate-sub-picture picture df first-active last-active)
    (let* ((exp-pos (%exponent-position picture df))
           (body-end (1+ last-active))
           (body (subseq picture first-active (if exp-pos exp-pos body-end)))
           (prefix (subseq picture 0 first-active))
           (suffix (subseq picture body-end))
           (sp (make-sub-pic :prefix prefix
                             :zero-digit (decimal-format-zero-digit df))))
      ;; exponent: digits after the separator are the minimum size
      (when exp-pos
        (let ((k (1+ exp-pos)) (count 0))
          (loop while (and (< k n) (%digit-sign-value (char picture k) df))
                do (incf count) (incf k))
          (setf (sub-pic-exp-char sp) (char picture exp-pos)
                (sub-pic-min-exp sp) count
                suffix (subseq picture k)
                body (subseq picture first-active exp-pos))))
      (setf (sub-pic-suffix sp) suffix)
      ;; percent / per-mille scaling — applied to the VALUE, which is
      ;; the whole point of the cluster (0.4857 with ###.###% is
      ;; 48.57%, not 0.486%).
      ;; scan the WHOLE sub-picture: percent/per-mille sit in the
      ;; prefix or suffix (they are passive for body purposes) but
      ;; still scale the value.
      (cond ((find (decimal-format-percent df) picture)
             (setf (sub-pic-multiplier sp) 100))
            ((find (decimal-format-per-mille df) picture)
             (setf (sub-pic-multiplier sp) 1000)))
      ;; split integer / fractional at the decimal separator
      (let* ((dot (position (decimal-format-decimal-separator df) body))
             (int-part (if dot (subseq body 0 dot) body))
             (frac-part (if dot (subseq body (1+ dot)) "")))
        (let ((int-optional-p (%analyse-integer-part sp int-part df)))
          (%analyse-fractional-part sp frac-part df)
          (%adjust-minima sp int-optional-p))
        sp))))

(defun parse-sub-picture (picture df)
  "The parsed SUB-PIC for PICTURE under DF — recalled from
   *SUB-PICTURE-CACHE* when this pair has been parsed before, else
   parsed by %PARSE-SUB-PICTURE and remembered. See the cache's
   docstring for why, and for what is deliberately not cached."
  (let ((key (cons picture df)))
    (multiple-value-bind (hit presentp) (gethash key *sub-picture-cache*)
      (if presentp
          hit
          (let ((sp (%parse-sub-picture picture df)))
            (when (> (hash-table-count *sub-picture-cache*) *sub-picture-cache-limit*)
              (clrhash *sub-picture-cache*))
            (setf (gethash key *sub-picture-cache*) sp))))))

;;; ------------------------------------------------------------------
;;; Exact decimal extraction
;;; ------------------------------------------------------------------

(defun %exact-rational (v)
  "V as an exact rational. Doubles go through their CANONICAL
   shortest-round-trip rendering first — 1e25 must format as
   1 followed by 25 zeros, not the exact binary 
   10000000000000000905969664 (QT3 numberformat60m-q)."
  (cond
    ((rationalp v) v)
    ((xn:xpath-decimal-p v) (xn:xpath-decimal-value v))
    ((floatp v)
     (let* ((s (xn:xnum-to-string v))
            (epos (position-if (lambda (c) (member c '(#\e #\E))) s))
            (mant (if epos (subseq s 0 epos) s))
            (ex (if epos (parse-integer s :start (1+ epos)) 0))
            (dot (position #\. mant))
            (digits (remove #\. (remove #\+ mant)))
            (scale (if dot (- (length mant) dot 1) 0)))
       (* (parse-integer digits) (expt 10 (- ex scale)))))
    ;; Every numeric carrier is covered above, so reaching here means
    ;; a non-numeric value arrived. Say so, rather than calling
    ;; `rational` on it: the preceding clauses already exclude every
    ;; type `rational` accepts, so SBCL derives the call as a type
    ;; conflict and raises a full WARNING — which ASDF promotes to a
    ;; COMPILE-FILE-ERROR. That made the tree uncompilable from a cold
    ;; FASL cache while every cached build stayed green.
    (t (error "fn:format-number: ~S is not a numeric value" v))))

(defun %round-half-even (r)
  "Round rational R to the nearest integer, halves to even."
  (multiple-value-bind (q rem) (floor r)
    (let ((frac (- r q)))
      (declare (ignorable rem))
      (cond ((> frac 1/2) (1+ q))
            ((< frac 1/2) q)
            ((evenp q) q)
            (t (1+ q))))))

(defun %round-half-even-scaled (r multiplier)
  "(%ROUND-HALF-EVEN (* R MULTIPLIER)) for a rational R and an integer
   MULTIPLIER, in INTEGER arithmetic: one FLOOR of numerator × multiplier
   by the denominator, the remainder compared against half of it. The
   rational product and the rational subtraction inside
   %ROUND-HALF-EVEN each normalize through a GCD, and since 2026-09-19 a
   decimal quotient carries a 10^18 denominator (typed-math's
   %DECIMAL-QUOTIENT), so those GCDs were bignum work — a quarter of the
   perf row `format-number($i div 7, …)`, which went 4.3x → 6.4x."
  (let ((den (denominator r)))
    (multiple-value-bind (q rem) (floor (* (numerator r) multiplier) den)
      (let ((twice (* 2 rem)))
        (cond ((> twice den) (1+ q))
              ((< twice den) q)
              ((evenp q) q)
              (t (1+ q)))))))

(defun %digits-of (integer zero-digit)
  "Render a non-negative INTEGER in ZERO-DIGIT's family."
  (let ((base (char-code zero-digit))
        (s (princ-to-string integer)))
    (if (char= zero-digit #\0)
        s
        (map 'string (lambda (c) (code-char (+ base (- (char-code c) 48)))) s))))

(defun %apply-grouping (digit-string sp df)
  "Insert grouping separators — literal positions, or a repeating
   interval when the picture's positions were regular — each written as
   the grouping-separator's rendition (%GIVEN-RENDITION, X48b), or as its
   marker character when it has none. Built as a list of characters, the
   rendition's pushed last-first so it reads in order: until 2026-10-18
   every digit was pushed as a one-character string and the whole
   concatenated, a string per digit on every 3.1 call (afl-tb TB2)."
  (let ((rendition (%given-rendition df "grouping-separator"))
        (sep (decimal-format-grouping-separator df))
        (regular (sub-pic-regular sp))
        (groups (sub-pic-int-groups sp)))
    (if (and (null regular) (null groups))
        digit-string
        (let ((out nil) (slot 0))
          (loop for i from (1- (length digit-string)) downto 0
                do (when (and (plusp slot)
                              (if regular
                                  (zerop (mod slot regular))
                                  (member slot groups)))
                     (if rendition
                         (loop for k from (1- (length rendition)) downto 0
                               do (push (char rendition k) out))
                         (push sep out)))
                   (push (char digit-string i) out)
                   (incf slot))
          (coerce out 'string)))))

(defun %apply-fraction-grouping (digit-string sp df)
  "F&O 3.1 §4.7.5: `For each integer N in the
   fractional-part-grouping-positions list, a grouping-separator character
   is inserted into the string immediately before that digit that appears
   in the fractional part of the number and has N digits between it and
   the decimal-separator character, if there is such a digit.'"
  (let ((groups (sub-pic-frac-groups sp)))
    (if (null groups)
        digit-string
        (with-output-to-string (out)
          (loop for c across digit-string
                for i from 0
                do (when (member i groups)
                     (%write-marker df "grouping-separator" (decimal-format-grouping-separator df) out))
                   (write-char c out))))))

(defun format-positive-with-sub-picture (value sp df)
  "Render the non-negative VALUE per the analysed sub-picture."
  ;; VALUE is already the ADJUSTED number (%ADJUSTED-NUMBER, in the caller)
  (let* ((r (%exact-rational value))
         (exp-out nil))
    ;; exponent form, F&O 3.1 §4.7.5: `The mantissa is less than 10^N,
    ;; and at least 10^(N-1), where N is the scaling factor' — the
    ;; picture's mandatory integer digits, which may be ZERO (`.#e0' puts
    ;; 0.99999999 at 0.99999999e0, rounded to 1.0e0). Until 2026-10-03 N
    ;; was max(1, min-int), so `.2e0' printed 2.0e-1. Zero is 0e0.
    ;;
    ;; A float's mantissa M is of the float's own type, and MD, the
    ;; decimal rounded, is M's fewest digits that convert back to M
    ;; (spec:fn-31#formatting-the-number; spec:fn-40#formatting-the-number:
    ;; `The primitive type of M is the same as the primitive type of the
    ;; adjusted number'). E is found on the float's EXACT value, and M is
    ;; the float nearest exact / 10^E (internal record of 2026-12-08, decisions of 2026-12-08 and 2026-12-08):
    ;; 4.9E-324 with `0.0e0' is M = 4.940656458412465, so 4.9e-324 on any
    ;; SBCL. Until internal record of 2026-12-08 the input's own shortest digits were scaled,
    ;; and they are `5' for that subnormal. Should M round up to 10^N
    ;; (1e23 is 9.999999999999999161e22, whose nearest M at E = 22 is
    ;; 10.0), E is one more and M is 10^(N-1): M x 10^E is then the input
    ;; itself, in the input's type, and M is in range, as the text asks.
    (when (sub-pic-exp-char sp)
      (let ((n (sub-pic-scale sp))
            (e 0))
        (unless (zerop r)
          (let ((x (if (floatp value) (rational value) r)))
            (loop while (>= x (expt 10 n)) do (incf e) (setf x (/ x 10)))
            (loop while (< x (expt 10 (1- n))) do (decf e) (setf x (* x 10)))
            (setf r (if (floatp value)
                        (let ((m (float x value)))
                          (when (>= m (expt 10 n))
                            (incf e)
                            (setf m (float (expt 10 (1- n)) value)))
                          (%exact-rational m))
                        x))))
        (setf exp-out e)))
    (let* ((scale (sub-pic-max-frac sp))
           (scaled (%round-half-even-scaled r (expt 10 scale)))
           (int-val (floor scaled (expt 10 scale)))
           (frac-val (- scaled (* int-val (expt 10 scale))))
           (int-digits (%digits-of int-val (sub-pic-zero-digit sp)))
           ;; min-int 0 with a zero integer part renders NOTHING
           (int-digits (cond
                         ((and (zerop int-val) (zerop (sub-pic-min-int sp))) "")
                         ((< (length int-digits) (sub-pic-min-int sp))
                          (concatenate 'string
                                       (make-string (- (sub-pic-min-int sp)
                                                       (length int-digits))
                                                    :initial-element
                                                    (sub-pic-zero-digit sp))
                                       int-digits))
                         (t int-digits)))
           (frac-digits
             (when (plusp scale)
               (let ((s (%digits-of frac-val (sub-pic-zero-digit sp))))
                 (setf s (concatenate 'string
                                      (make-string (- scale (length s))
                                                   :initial-element
                                                   (sub-pic-zero-digit sp))
                                      s))
                 ;; trim optional trailing positions back to the minimum
                 (loop while (and (> (length s) (sub-pic-min-frac sp))
                                  (char= (char s (1- (length s)))
                                         (sub-pic-zero-digit sp)))
                       do (setf s (subseq s 0 (1- (length s)))))
                 s))))
      (with-output-to-string (out)
        ;; the markers as their renditions (spec:fn-40#func-format-number “fn:format-number”, X48b)
        (write-string (%render-passive (sub-pic-prefix sp) df) out)
        (write-string (%apply-grouping int-digits sp df) out)
        (when (and frac-digits (plusp (length frac-digits)))
          (%write-marker df "decimal-separator" (decimal-format-decimal-separator df) out)
          (write-string (%apply-fraction-grouping frac-digits sp df) out))
        (when (sub-pic-exp-char sp)
          (%write-marker df "exponent-separator" (sub-pic-exp-char sp) out)
          (when (minusp exp-out)
            (%write-marker df "minus-sign" (decimal-format-minus-sign df) out))
          (let ((es (%digits-of (abs exp-out) (sub-pic-zero-digit sp))))
            (when (< (length es) (sub-pic-min-exp sp))
              (setf es (concatenate 'string
                                    (make-string (- (sub-pic-min-exp sp)
                                                    (length es))
                                                 :initial-element
                                                 (sub-pic-zero-digit sp))
                                    es)))
            (write-string es out)))
        (write-string (%render-passive (sub-pic-suffix sp) df) out)))))

(defun %adjusted-number (v multiplier)
  "F&O 3.1 §4.7.5's adjusted number: the input multiplied by 100 for a
   percent sub-picture, 1000 for per-mille — in the input's OWN arithmetic.
   `If the multiplication causes numeric overflow, no error occurs, and the
   adjusted number is positive or negative infinity as appropriate': so an
   xs:double 1e308 with `0%' is Infinity% (cbcl-fn-format-number-034), and
   a per-mille double equals format-number of the double times 1000 digit
   for digit (cbcl-035). Until 2026-10-03 the multiplier was applied to the
   exact rational, which never overflows and is not the double's product."
  (cond ((= multiplier 1) (xn:host-float-xnum v))
        ;; an overflow is :+INF / :-INF by XN:WITH-HOST-FLOAT (internal record of 2026-12-09)
        ((floatp v) (xn:with-host-float (* v multiplier)))
        ((xn:xpath-decimal-p v) (* (xn:xpath-decimal-value v) multiplier))
        ((realp v) (* v multiplier))
        (t v)))

(defun split-picture-on-pattern-separator (picture df)
  "Split at the pattern separator into (positive negative-or-NIL).
   F&O 3.1 §4.7.3: \"A picture-string must not contain more than one
   instance of the pattern-separator character\" — err:FODF1310, as for
   every other rule there. Until 2026-10-06 a second separator was left
   in the negative sub-picture, which only a negative value parses, so a
   positive value formatted without complaint (XSLT30TS error-1310a-30:
   format-number(12, '#!#!#', 'd') with pattern-separator=\"!\")."
  (let ((p (position (decimal-format-pattern-separator df) picture)))
    (when (and p (position (decimal-format-pattern-separator df) picture :start (1+ p)))
      (error "err:FODF1310 — more than one pattern separator: ~s" picture))
    (if p
        (list (subseq picture 0 p) (subseq picture (1+ p)))
        (list picture nil))))

(defun %format-number-negative-p (v)
  "Is V negative for §4.7.5's choice of sub-picture? A negative real, a
   negative decimal, negative infinity — and, \"for xs:double and
   xs:float\", NEGATIVE ZERO (QT3 cbcl-fn-format-number-003 asks for
   `-0'; SaxonJ-HE 13.0 answers it). NaN is neither."
  (and (not (eq v :nan))
       (not (xn:nan-p v))
       (or (and (realp v) (minusp v))
           (and (floatp v) (zerop v) (minusp (float-sign v)))
           (eq v xn:+negative-infinity+)
           (and (xn:xpath-decimal-p v)
                (minusp (xn:xpath-decimal-value v))))))

(defun fn:|format-number| (value picture &optional decimal-format-name)
  "fn:format-number($value as xs:numeric?, $picture as xs:string,
                    $options as (xs:string | map(*))? := {}) => xs:string
   spec:fn-40#func-format-number “fn:format-number” (3.1: $decimal-format-name as xs:string?, which its call
   door still enforces); the decimal format is %FORMAT-NUMBER-DECIMAL-
   FORMAT's. Empty / NaN render the format's NaN string; infinities its
   infinity string, carrying the sub-picture's prefix, suffix and sign."
  (let* ((df (%format-number-decimal-format decimal-format-name))
         (v (cond
              ((null value) :nan)
              ((listp value)
               (if (null (cdr value)) (or (xt:unwrap (car value)) :nan) :nan))
              (t (xt:unwrap value))))
         (v (if (stringp v) (or (xn:parse-xnum v) :nan) v))
         (parts (split-picture-on-pattern-separator (to-xpath-string picture) df))
         (negative-p (%format-number-negative-p v))
         (sub (if (and negative-p (second parts))
                  (parse-sub-picture (second parts) df)
                  (parse-sub-picture (first parts) df)))
         ;; an explicit negative sub-picture supplies its own sign;
         ;; otherwise the minus sign is prepended to everything
         (implicit-sign (and negative-p (null (second parts)))))
    (cond
      ((or (eq v :nan) (xn:nan-p v)) (decimal-format-nan df))
      ((xn:infinite-p (%adjusted-number v (sub-pic-multiplier sub)))
       (concatenate 'string
                    (if implicit-sign
                        (%rendition df "minus-sign" (decimal-format-minus-sign df)) "")
                    (%render-passive (sub-pic-prefix sub) df)
                    (decimal-format-infinity df)
                    (%render-passive (sub-pic-suffix sub) df)))
      (t
       (let ((body (format-positive-with-sub-picture
                     (%adjusted-number
                      (if (and (realp v) (minusp v)) (- v)
                          (if (and (xn:xpath-decimal-p v)
                                   (minusp (xn:xpath-decimal-value v)))
                              (- (xn:xpath-decimal-value v))
                              v))
                      (sub-pic-multiplier sub))
                     sub df)))
         (if implicit-sign
             (concatenate 'string (%rendition df "minus-sign" (decimal-format-minus-sign df)) body)
             body))))))
