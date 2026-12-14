;;;; fn40-options.lisp — F&O 4.0's option parameter conventions, the part
;;;; every 4.0 function with an $options map shares.
;;;;
;;;; WHICH DRAFT. specs/functions-and-operators-40.xml, the QT4 CG Editor's
;;;; Draft of 15 September 2026, spec:fn-40#options “Options”. `These rules apply only to
;;;; functions that explicitly refer to them': a function's own section
;;;; says `The option parameter conventions apply', and such a function
;;;; calls %OPTIONS-MAP here with the names its section describes.

(in-package #:cl-xml-vocabularies/fn)

(defparameter +corpus-option-aliases+
  '(("trusted" . "trust-external")
    ("strip-space-2684" . "strip-space"))
  "Option keys the test suites use where the draft has another, each with
   the draft key it stands for. spec:fn-40#options “Options” lets an implementation
   recognize a key it does not describe (`unless either (a) the key is
   recognized by the implementation'); David's rule for readings beyond the
   REC (2026-10-16, readings.lisp) makes each ON with a warning and refused
   under DOM:*STRICT-READINGS*. X44a, 2026-10-17:

   - `trusted' — QT4 fn:doc, fn:doc-available, fn:parse-xml and XSLT 4.0
     fn:document: `'trusted': true()' admits an external DTD or entity, and
     fn/doc.xml's change note `new option 'trusted' defaults to false()'
     (2026-04-28) describes the draft's trust-external (`Indicates
     whether processing the document may cause other external resources to
     be fetched'). The draft's `trusted' is the static-context property
     fn:transform, load-xquery-module and xsl:evaluate take as an option;
     where a function describes `trusted' it is never aliased.
   - `strip-space-2684' — XSLT 4.0 fn:document only (document-4030..4033,
     -4043), with strip-space's own values all / none; issue 2684 is in no
     tracked draft.
   - `case-first', `case-level', `max-variable' were aliases of fn:collation's
     caseFirst, caseLevel and maxVariable (X45a) until internal record of 2026-11-23: the
     tracked draft exempts fn:collation from the undescribed-key refusal,
     every string key written into the URI as given (QT4 fn-collation-802
     `case-first is passed through unchanged'), so fn:collation no longer
     asks this table.

   An alias applies only where its draft key is one the function describes.")

(defun %corpus-option-alias (name described)
  "The draft key the corpus key NAME stands for, when DESCRIBED (the
   calling function's option names) has it and DOM:*STRICT-READINGS* is
   off — else NIL, and NAME stays an undescribed key."
  (and (not cl-xml-vocabularies/dom:*strict-readings*)
       (stringp name)
       (let ((draft (cdr (assoc name +corpus-option-aliases+ :test #'string=))))
         (and draft (member draft described :test #'string=) draft))))

(defun %apply-corpus-option-alias (options key draft value function)
  "OPTIONS with the corpus KEY read as DRAFT — warned of once
   (DOM:CORPUS-OPTION-KEY-READING). When the map also gives DRAFT itself,
   the draft's key wins. KEY is removed: fn:collation writes every entry
   of its map into the URI, so a key left behind would be written too
   (X45a; X44a measured the removal inert, before a reader iterated)."
  (warn 'cl-xml-vocabularies/dom:corpus-option-key-reading
        :function function :key (xt:unwrap key) :draft-key draft)
  (let ((m (xm:map-without options (list key))))
    (if (xm:map-has-key-p m draft) m (xm:map-with m draft value))))

(defparameter +recognized-dropped-options+
  '(("build-uri" "unc-path"))
  "(NAME KEY …): option keys a draft once described for the function NAME
   (its section's id without `func-') and has since dropped, which this
   implementation recognizes with NO EFFECT — spec:fn-40#options “Options”
   clause (a), `unless either (a) the key is recognized by the
   implementation', as +CORPUS-OPTION-ALIASES+ recognizes the corpus's
   case-first for fn:collation. Each is warned of
   (DOM:DROPPED-OPTION-KEY-READING) and refused under DOM:*STRICT-READINGS*.
   internal record of 2026-11-16, decision of 2026-11-16: fn:build-uri's `unc-path' — spec:fn-40#func-build-uri
   “fn:build-uri”, draft of 11 November 2026: `The unc-path option was
   dropped.' — which QT4 fn-build-uri-020 and -023 still pass to
   fn:build-uri along with fn:parse-uri, whose option it still is.")

(defun %recognized-dropped-option-p (name function-name)
  "Is NAME a key +RECOGNIZED-DROPPED-OPTIONS+ recognizes for FUNCTION-NAME,
   with DOM:*STRICT-READINGS* off?"
  (and (not cl-xml-vocabularies/dom:*strict-readings*)
       (stringp name)
       (member name (rest (assoc function-name +recognized-dropped-options+ :test #'equal))
               :test #'string=)
       t))

(defun %options-map (options described function &optional table)
  "OPTIONS, a function's $options argument, as its map — NIL for an
   absent or empty argument — after the one check of spec:fn-40#options “Options” that
   needs no per-option knowledge: `If an option is present whose key is
   not described in the specification, then a type error [err:XPTY0004]
   must be raised unless either (a) the key is recognized by the
   implementation, or (b) the key is a value of type xs:QName with a
   non-absent namespace.' DESCRIBED is the list of names FUNCTION's
   section describes; this implementation recognizes no others but the
   corpus keys of +CORPUS-OPTION-ALIASES+, each read as its draft key with
   a warning (X44a), and the keys +RECOGNIZED-DROPPED-OPTIONS+ lists for
   TABLE (the function's table name, as %OPTIONS-MAP-40 has it), left in
   the map with no effect and a warning (internal record of 2026-11-16) — both refused under
   DOM:*STRICT-READINGS*. (3.1 ignored an unknown option: `previously it
   was ignored'.)"
  (let ((options (if (and (consp options) (null (cdr options))) (car options) options)))
    (when (xm:xdm-map-p options)
      (let ((aliased nil) (dropped nil))
        (xm:do-map (key value options)
          (let ((name (xt:unwrap key)))
            ;; a QName key is an XPATH-QNAME (fn:QName's value); until
            ;; 2026-10-12 only a :qname typed value was looked for, so (b)
            ;; never held (afl-fl C6, QT4 fn-transform's vendor options)
            (unless (or (and (stringp name) (member name described :test #'string=))
                        (and (xt:typed-value-p key) (eq (xt:tv-type key) :qname))
                        (and (xpath-qname-p name)
                             (plusp (length (or (xpath-qname-namespace name) "")))))
              ;; (a): a corpus key this implementation recognizes (X44a)
              (let ((draft (%corpus-option-alias name described)))
                (cond (draft (push (list key draft value) aliased))
                      ;; (a): a dropped key, recognized with no effect (internal record of 2026-11-16)
                      ((%recognized-dropped-option-p name table) (push name dropped))
                      (t (coded-error "err:XPTY0004 — ~a: the option ~s is not one the specification describes (~{~a~^, ~})"
                                function key described)))))))
        (dolist (key dropped)
          (warn 'cl-xml-vocabularies/dom:dropped-option-key-reading :function function :key key))
        (dolist (a aliased)
          (destructuring-bind (key draft value) a
            (setf options (%apply-corpus-option-alias options key draft value function)))))
      options)))

(defparameter +fn40-option-delegations+
  '(("json-doc" . "parse-json")
    ("map-merge" . "map-build")
    ("map-to-element" . "element-to-map")
    ("doc-available" . "doc")
    ("unparsed-text-available" . "unparsed-text")
    ("csv-doc" . "parse-csv")
    ("csv-to-xml" . "parse-csv")
    ("html-doc" . "parse-html"))
  "F&O 4.0 functions whose section has no options table of its own but takes
   another's, (LOCAL-NAME . LOCAL-NAME-OF-THE-TABLE), each by its section's
   sentence (X45a, 2026-10-17):
   - fn:json-doc: `Additional options are available, as defined by
     fn:parse-json';
   - map:merge: `The $options argument takes the same values (with the same
     meanings) as the map:build function';
   - fn:map-to-element: `The entries that may appear in the $options map are
     the same as for element-to-map';
   - fn:doc-available: `true if and only if the function call
     fn:doc($source, $options) would return a document node';
   - fn:unparsed-text-available: `true if a call on fn:unparsed-text or
     fn:unparsed-text-lines with the same arguments would succeed';
   - fn:csv-doc: `equivalent to the function composition fn:unparsed-text($H)
     => fn:parse-csv($M)'; fn:csv-to-xml: `equivalent to the result of the
     following XQuery expression … parse-csv($value, $options)';
   - fn:html-doc: `equivalent to the function composition
     fn:unparsed-binary($H) => fn:parse-html($M)'.")

(defparameter +fn40-options-undescribed+
  '("hash")
  "F&O 4.0 functions with an $options parameter whose section describes no
   option: fn:hash's `The $options argument, if present, defines additional
   parameters controlling how the process is conducted' names none, so
   every string key is undescribed (spec:fn-40#options “Options”) — a QName key with a
   namespace stays an implementation's to define.")

(defun fn40-option-names (name)
  "The option names F&O 4.0 describes for the function NAME (its section's
   id without `func-', so map:build is \"map-build\"): its row of
   *DERIVED-FN-OPTIONS-40* (tools/fn-options-40.xsl), the row of the
   function it delegates to (+FN40-OPTION-DELEGATIONS+), or none for
   +FN40-OPTIONS-UNDESCRIBED+. Any other NAME is an error, not an empty
   list: describing nothing would refuse every key."
  (let* ((table (or (cdr (assoc name +fn40-option-delegations+ :test #'string=)) name))
         (row (assoc table *derived-fn-options-40* :test #'string=)))
    (cond (row (rest row))
          ((member name +fn40-options-undescribed+ :test #'string=) nil)
          (t (error "fn40-option-names: no F&O 4.0 options table for ~s" name)))))

(defun %options-map-40 (options name function)
  "OPTIONS as %OPTIONS-MAP returns it — the map, or NIL — after
   spec:fn-40#options “Options”'s undescribed-key check against FN40-OPTION-NAMES of NAME, under the
   4.0 language only. spec:fn-40#options “Options”: `Use of an option keyword that is not
   defined in the specification and is not known to the implementation now
   results in a dynamic error; previously it was ignored.' A function F&O
   3.1 already had (fn:parse-json, fn:json-to-xml, fn:xml-to-json,
   fn:serialize, map:merge, …) keeps 3.1's reading below 4.0. FUNCTION is
   the name the error gives. X45a, 2026-10-17."
  (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
      (%options-map options (fn40-option-names name) function name)
      (let ((map (if (and (consp options) (null (cdr options))) (car options) options)))
        (and (xm:xdm-map-p map) map))))

(defun %option-value (options name)
  "The value of option NAME in the map OPTIONS (as %OPTIONS-MAP returns
   it), a one-item value as the item; NIL when the map is NIL or silent
   on NAME, or gives it the empty sequence."
  (and options
       (let ((v (xm:map-lookup options name)))
         (if (and (consp v) (null (cdr v))) (car v) v))))

(defvar *option-value-converter* nil
  "The evaluator's EVAL::CONVERT-OPTION-VALUE, (VALUE DECLARED &optional FUNCTION OPTION) to
   VALUE converted to DECLARED, an option's required type as F&O 4.0 writes it, by the
   coercion rules, FUNCTION and OPTION naming the call in a refusal's message: its
   symbol, filled by the evaluator, which loads after this layer; NIL without it, when the
   value passes unconverted (internal record of 2026-12-05).")

(defun %option-coerced (options name declared &optional function)
  "Option NAME of the map OPTIONS (as %OPTIONS-MAP returns it) converted to DECLARED, its
   required type as the function's options table writes it (\"xs:boolean\",
   \"(xs:boolean | xs:string)*\"): (values VALUE PRESENT-P), VALUE an item, a list of
   items or NIL, PRESENT-P whether the map has the key at all. spec:fn-40#options
   “Options”: `For each named option, the function specification defines a required type
   for the option value. The value that is actually supplied in the map is converted to
   this required type using the coercion rules' — so an option given as the empty
   sequence is converted too, and is XPTY0004 where the type has no occurrence indicator;
   only an option the map does not give is absent. The conversion is the evaluator's
   (*OPTION-VALUE-CONVERTER*), the one a declared parameter gets. FUNCTION, the caller's
   name (\"fn:path\"), is used only in the message of a refusal, which then names the
   function, the option, DECLARED and the value supplied by its lexical form, with the
   converter's own code (internal record of 2026-12-06, decision of 2026-12-06: from internal record of 2026-12-06 to then the message was
   the bare conversion's)."
  (if (and options (xm:map-has-key-p options name))
      (let ((v (xm:map-lookup options name)))
        (values (if *option-value-converter*
                    (funcall *option-value-converter* v declared function name)
                    v)
                t))
      (values nil nil)))

(defun %option-atomized (options name)
  "Option NAME's value as %OPTION-VALUE gives it, atomized when it is a
   node: (values VALUE UNTYPED-P), UNTYPED-P true when VALUE is a node's
   string value — xs:untypedAtomic, which the coercion rules then CAST to
   the declared type. spec:fn-40#options “Options”, the option parameter conventions: the
   value `is converted to the required type using the coercion rules', and
   coercion atomizes a node first (QT4 deep-equal-40-options-004: `map{
   'comments': parse-xml('<a>0</a>') }' is the boolean false). Until
   2026-10-17 (afl-fa FA4a) a node was XPTY0004 here. A schema-validated
   node is atomized by its string value too: the typed value is not
   consulted (no corpus case supplies one). An xs:untypedAtomic ITEM is
   untyped too, and cast the same way: until internal record of 2026-11-15 only a node's was,
   so `'trusted': xs:untypedAtomic('true')' was XPTY0004 (QT4
   fn-load-xquery-module-541)."
  (let ((v (%option-value options name)))
    (cond ((cl-xml-vocabularies/dom:node-p v)
           (values (cl-xml-vocabularies/dom:string-value v) t))
          ((and (xt:typed-value-p v) (eq (xt:tv-type v) :untypedatomic))
           (values (xt:unwrap v) t))
          (t (values v nil)))))

(defun %option-boolean (options name function default)
  "Option NAME of the map OPTIONS as a Lisp boolean — DEFAULT when the map does not give
   it. spec:fn-40#options “1.7 Options”: the value `is converted to this required type
   using the coercion rules', here xs:boolean, by the converter every option shares
   (%OPTION-COERCED): a node or an xs:untypedAtomic is cast (`true'/`1', `false'/`0',
   else FORG0001), an array is its members, a map or a function FOTY0013 (atomization), any
   other value, (), or more than one item XPTY0004. An option given as () is converted
   too: it is not the option absent. FUNCTION, the caller's name, is named in a refusal's
   message (internal record of 2026-12-06, decision of 2026-12-06). Until 2026-12-06 this
   was a reading of its own, wrong at [true()] and [[true()]] (XPTY0004), () (DEFAULT),
   and a map or a function (XPTY0004) (internal record of 2026-12-06, decision of 2026-12-05; internal record of 2026-12-05's R1)."
  (multiple-value-bind (v present) (%option-coerced options name "xs:boolean" function)
    (if present
        (and (member (xt:unwrap (if (and (consp v) (null (cdr v))) (car v) v)) '(:true t)) t)
        default)))

(defun %option-string (options name function &optional members declared)
  "Option NAME of the map OPTIONS as a string, NIL when the map does not give it (or, where
   DECLARED allows it, gives the empty sequence). Its required type is DECLARED as the
   function's options table writes it (\"xs:string?\", \"xs:anyURI\"), else the enumeration
   of MEMBERS when they are given, else xs:string; the value is converted to it
   (spec:fn-40#options “1.7 Options”: `using the coercion rules') by the converter every
   option shares (%OPTION-COERCED): a node or an xs:untypedAtomic cast, an xs:anyURI promoted
   (and, for an enumeration, cast to xs:string; spec:xpath-40#id-coercion-rules “3.4 Coercion
   Rules”), an array its members, a map or a function FOTY0013, a value outside an
   enumeration, any other type, () where the type has no occurrence indicator, or two items
   XPTY0004. FUNCTION, the caller's name, is named in a refusal's message (internal record of 2026-12-06,
   decision of 2026-12-06). Until 2026-12-06
   this was a reading of its own: an array XPTY0004 where it converts, () absent, a map or
   a function XPTY0004 (internal record of 2026-12-06, decision of 2026-12-05)."
  (multiple-value-bind (v present)
      (%option-coerced options name
                       (or declared
                           (if members (format nil "enum(~{'~a'~^, ~})" members) "xs:string"))
                       function)
    (when present
      (let ((s (xt:unwrap (if (and (consp v) (null (cdr v))) (car v) v))))
        (and (stringp s) s)))))
