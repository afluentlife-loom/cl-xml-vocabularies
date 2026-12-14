;;;; tools/fn-signature-conformance.lisp — drift guard for the
;;;; function-argument convention table (audit residue #12,
;;;; engine-gaps-2026-06).
;;;;
;;;; THE HAZARD. eval's *fn-arg-conventions* defaults every
;;;; unregistered function to :atomic (atomize node arguments to
;;;; string-values). For most F&O functions that IS the spec's
;;;; conversion rule — but for functions whose parameters are
;;;; node()/item()*, atomization silently changes semantics. That is
;;;; exactly how fn:boolean / fn:not broke (2026-06-12 engine-gap
;;;; #2): an empty element atomizes to "", whose EBV is false. The
;;;; bug class regenerates every time a node()/item()* function is
;;;; implemented without a table entry.
;;;;
;;;; THE GUARD. The manifest below records, for every implemented
;;;; function whose F&O 3.1 signature requires non-atomic argument
;;;; handling, the convention each position MUST carry. CHECK
;;;; compares the manifest against the live table and fails on any
;;;; missing or mismatched entry. Adding a new node()/item()*
;;;; function = one manifest line + one table line; forgetting the
;;;; table line turns the gate RED instead of waiting for the next
;;;; dogfooding discovery.
;;;;
;;;; THE SECOND HAZARD, added 2026-08-26. :atomic is wrong for one
;;;; more reason than node-atomization, and this manifest could not
;;;; see it: :atomic does not CAST. XPath §3.1.5.2 says an
;;;; xs:untypedAtomic supplied where a generalized atomic type is
;;;; expected is cast to that type — so a position declared
;;;; xs:integer / xs:double / xs:date in F&O and left :atomic
;;;; silently ignores the conversion. fn:remove, fn:subsequence and
;;;; fn:insert-before each had it, and each returned its input
;;;; UNCHANGED rather than raising: no error, wrong value.
;;;;
;;;; That class was invisible HERE for a structural reason worth
;;;; keeping. The manifest's own rows for those three functions were
;;;; PRESENT and PASSING — ("remove" :item*) and ("subsequence"
;;;; :item*) name position 0 only, and CHECK skips a position the row
;;;; does not mention. A row that stops short does not read as a gap;
;;;; it reads as a pass. So the manifest now records EVERY position
;;;; whose declared type constrains the coercion, not only the
;;;; non-atomic ones, and the rule for adding a function is the whole
;;;; signature or nothing.

;;;;
;;;; DERIVED, 2026-09-27. The manifest was a HAND list guarding a HAND
;;;; table, and both restated what F&O 3.1 already says as data:
;;;; eval's *DERIVED-FN-SIGNATURES*, generated from the tracked
;;;; document. CHECK now reads the requirement off each declared
;;;; parameter type (REQUIRED-CONVENTIONS) for every signature row the
;;;; engine implements — decided by the engine's own fn:function-lookup,
;;;; not by a list — so a function added tomorrow is covered the day it
;;;; lands, whether or not anyone remembers this file. Its first run
;;;; found four defects the manifest (53 of whose 55 rows it replaces)
;;;; could not see, one of them silent: fn:error's $error-object
;;;; (item()*) atomized an element to "" on its way to $err:value;
;;;; math: had no table, so math:sqrt(xs:untypedAtomic('4')) was NaN;
;;;; fn:function-lookup's xs:integer $arity was not cast; five map(*)
;;;; option positions survived atomization only by accident. What
;;;; remains hand-kept is *NO-SIGNATURE-MANIFEST*: the functions with
;;;; no F&O 3.1 row to derive from.

(defpackage #:fn-signature-conformance
  (:use #:cl)
  (:export #:check))

(in-package #:fn-signature-conformance)

(defparameter *no-signature-manifest*
  '(("key"       nil nil :node)       ; XSLT 3.0 §20.2.2: ($name, $value, $top as node())
    ("node-kind" :node))              ; F&O 4.0 only; no 3.1 row to derive from
  "The node()/item()* functions this engine implements that have NO F&O
   3.1 signature row — an XSLT function, and a 4.0 one — so their
   conventions cannot be derived and stay pinned by hand. Everything
   else is DERIVED-PROBLEMS' business.")

(defparameter +signature-uris+
  '(("fn" . "http://www.w3.org/2005/xpath-functions")
    ("math" . "http://www.w3.org/2005/xpath-functions/math")
    ("map" . "http://www.w3.org/2005/xpath-functions/map")
    ("array" . "http://www.w3.org/2005/xpath-functions/array"))
  "The callable namespaces, as eval's +FN-SIGNATURE-NAMESPACES+ lists
   them (prefix → URI).")

(defun %item-type-and-occurrence (type)
  "TYPE, a declared SequenceType string, as (values item-type occurrence).
   A function type written bare — `fn($node as node()) as node()*' — has
   no occurrence of its own: the last indicator is its RETURN type's, and
   an occurrence on a function type needs parentheses (XPath's
   ParenthesizedItemType). Read as the whole type's until internal record of 2026-11-05 S8,
   which made fn:update's callback a sequence."
  (let* ((s (string-trim " " type))
         (last (and (plusp (length s)) (char s (1- (length s))))))
    (if (and last (find last "?*+") (not (%starts-with-any s '("function(" "fn("))))
        (values (subseq s 0 (1- (length s))) last)
        (values s nil))))

(defun %starts-with-any (s prefixes)
  (some (lambda (p) (and (>= (length s) (length p)) (string= p s :end2 (length p))))
        prefixes))

(defun %non-atomic-item-type-p (item)
  "Is the item type ITEM (no occurrence indicator) one whose values
   atomizing would change: a node kind, item(), a function, map, array or
   record type? A parenthesised type — a choice of the 4.0 drafts, or a
   parenthesised function type — is, when any of its members is
   (SPLIT-UNION). Until internal record of 2026-11-05 S8 every parenthesised type counted, which
   no F&O 3.1 row tells apart (its only ones are function types) and the
   4.0 rows' atomic choices do: (xs:string | xs:integer)."
  (if (and (> (length item) 1) (char= (char item 0) #\() (char= (char item (1- (length item))) #\)))
      (some (lambda (member)
              (%non-atomic-item-type-p (%item-type-and-occurrence member)))
            (split-union (subseq item 1 (1- (length item)))))
      (%starts-with-any (string-trim " " item)
                        '("node(" "element(" "attribute(" "document-node("
                          "text(" "comment(" "processing-instruction("
                          "namespace-node(" "schema-element(" "schema-attribute("
                          "item()" "function(" "fn(" "map(" "array(" "record("
                          "xnode(" "jnode(" "gnode("))))

(defun required-conventions (type)
  "The conventions that honour a parameter DECLARED as TYPE, or NIL when
   the type puts no requirement on the table.
   - a node kind, item(), a function/map/array type → never :atomic
     (atomizing would change the value: the gap-2 hazard); and by its
     occurrence (internal record of 2026-11-05 S8, internal record of 2026-11-05 Q4): a SEQUENCE, `*' or `+',
     needs :item*, the convention that hands the body the whole sequence
     — :node unwraps a one-item sequence and so gives the body an item
     where it was promised a sequence; a SINGLE item, none or `?', takes
     :node or :item*. The looser :item* on a single item is allowed: it is
     what the 63 positions of internal record of 2026-11-05's census carry, all but two a
     callback (a function item, which :item* passes as a one-item list the
     body unwraps, and :node would pass the same) and fn:string's and
     fn:serialize's item()?, whose bodies take either;
   - xs:integer → :integer, xs:integer* → :integer-list;
   - xs:double / xs:float / xs:decimal / xs:numeric → :numeric
     (§3.1.5.2 casts an untypedAtomic there; the default does not)."
  (multiple-value-bind (item occ) (%item-type-and-occurrence type)
    (cond ((%non-atomic-item-type-p item)
           (if (member occ '(#\* #\+)) '(:item*) '(:node :item*)))
          ((string= item "xs:integer")
           (if (member occ '(#\* #\+)) '(:integer-list) '(:integer)))
          ((member item '("xs:double" "xs:float" "xs:decimal" "xs:numeric") :test #'string=)
           '(:numeric))
          (t nil))))

(defun %implemented-p (uri local arity &optional (version :3.1))
  "Does the engine resolve Q{URI}LOCAL#ARITY under language VERSION (:3.1,
   or :4.0 for DERIVED-PROBLEMS-40)? Asked through its own
   fn:function-lookup rather than a list."
  (let ((v (ignore-errors
            (funcall (find-symbol "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL")
                     (format nil "count(function-lookup(QName('~a','~a'),~d))" uri local arity)
                     :language-version version))))
    (equal (princ-to-string v) "1")))

(defun derived-problems ()
  "(values problems rows-checked positions-checked): every position of
   every implemented callable F&O signature whose declared type requires
   a convention (REQUIRED-CONVENTIONS) the live table does not carry."
  (let ((problems '()) (rows 0) (positions 0))
    (dolist (spec (symbol-value (find-symbol "*DERIVED-FN-SIGNATURES*" "CL-XML-VOCABULARIES/EVAL")))
      (dolist (row (cdr spec))
        (destructuring-bind (prefix local arity varargs-p ret section node-ctx arg-types) row
          (declare (ignore varargs-p ret node-ctx))
          (let ((uri (cdr (assoc prefix +signature-uris+ :test #'string=))))
            (when (and uri (not (string= section "func-signatures"))
                       (%implemented-p uri local arity))
              (incf rows)
              (let ((live (table-conventions (list :qfunc prefix local))))
                (loop for type in arg-types for i from 0
                      for need = (required-conventions type)
                      for got = (nth i live)
                      do (incf positions)
                         (when (and need (not (member got need)))
                           (push (format nil "~a:~a#~d position ~d is ~a and needs ~{~s~^ or ~}; the table says ~s"
                                         prefix local arity i type need got)
                                 problems)))))))))
    (values (nreverse problems) rows positions)))

(defun table-conventions (name)
  "The live convention list for NAME from the eval package."
  (funcall (find-symbol "ARG-CONVENTIONS-FOR-FN"
                        "CL-XML-VOCABULARIES/EVAL")
           name))

;;; ------------------------------------------------------------------
;;; ENUMERATION (X52a, 2026-10-20). DERIVED-PROBLEMS reads only the F&O
;;; 3.1 signatures, so a function with no 3.1 row — an F&O 4.0 one, an
;;; XSLT one — was covered by nothing: fn:apply-templates landed without
;;; a row and atomized its $select (X51, fn-apply-templates-003..005),
;;; and the first enumeration found math:cosh/sinh/tanh answering NaN for
;;; an untypedAtomic and fn:regex-group crashing on one. So the universe
;;; is now every function the engine DEFINES — each fbound external
;;; symbol of the four function packages — and each must either carry a
;;; row or be listed below as atomizing by its signature, where the
;;; listing is itself judged against the declared types.
;;; ------------------------------------------------------------------

(defparameter +function-packages+
  '(("fn" . "com.afluentlife.fn") ("map" . "com.afluentlife.map")
    ("array" . "com.afluentlife.array") ("math" . "com.afluentlife.math"))
  "Prefix → the vocabulary package whose external fbound symbols are the
   engine's functions in that namespace.")

(defun derived-problems-40 ()
  "(values problems rows-checked positions-checked): DERIVED-PROBLEMS for
   the F&O 4.0 table (EVAL's *DERIVED-FN-SIGNATURES-40*), each row the
   engine implements under 4.0 judged against the conventions its symbol
   carries under 4.0 (ARG-CONVENTIONS-FOR-SYMBOL: the 4.0 rows where there
   are, the 3.1 table's otherwise). Only a SEQUENCE position of a
   non-atomic type is asked here, whose requirement is :item*; a single
   position of 4.0 meets choices of atomic and function types the 4.0 rows
   serve with conventions of their own (:atomic-or-function), and the
   atomic requirements (:integer, :numeric) stay the 3.1 table's question,
   as before. Added by internal record of 2026-11-05 S8: fn:element-to-map-plan, a 4.0 function
   whose $input is (document-node() | element())*, had no row any derived
   check read."
  (let ((problems '()) (rows 0) (positions 0)
        (table (find-symbol "*DERIVED-FN-SIGNATURES-40*" "CL-XML-VOCABULARIES/EVAL"))
        (for-symbol (find-symbol "ARG-CONVENTIONS-FOR-SYMBOL" "CL-XML-VOCABULARIES/EVAL"))
        (version (find-symbol "*LANGUAGE-VERSION*" "CL-XML-VOCABULARIES/COERCION-KERNEL")))
    (when (and table (boundp table))
      (dolist (row (cdr (assoc :fn-40 (symbol-value table))))
        (destructuring-bind (prefix local arity &rest more) row
          (let* ((params (car (last more)))
                 (uri (cdr (assoc prefix +signature-uris+ :test #'string=)))
                 (package (find-package (or (cdr (assoc prefix +function-packages+ :test #'string=)) "")))
                 (sym (and package (find-symbol local package))))
            (when (and uri sym (fboundp sym) (%implemented-p uri local arity :4.0))
              (incf rows)
              (let ((live (progv (list version) '(:4.0) (funcall for-symbol sym))))
                (loop for param in params for i from 0
                      for type = (first param)
                      for need = (and (stringp type)
                                      (equal (required-conventions type) '(:item*))
                                      '(:item*))
                      for got = (nth i live)
                      do (incf positions)
                         (when (and need (not (member got need)))
                           (push (format nil "4.0 ~a:~a position ~d is ~a and needs ~{~s~^ or ~}; the table says ~s"
                                         prefix local i type need got)
                                 problems)))))))))
    (values (nreverse problems) rows positions)))

(defparameter *atomizing-by-signature*
  '(;; F&O: every declared position is atomic, and :atomic's
    ;; atomize-then-cast-untyped is that position's coercion rule.
    ;; Judged against the F&O 3.1 and 4.0 signature tables. (fn:QName left
    ;; this list on 2026-10-22, afl-q4c Q3b: :atomic does not promote an
    ;; xs:anyURI to xs:string, so it has a row of (:atomic :xs-string).)
    "fn:all-different" "fn:all-equal" "fn:analyze-string"
    "fn:available-environment-variables" "fn:char" "fn:characters"
    "fn:concat" "fn:current-date" "fn:current-dateTime"
    "fn:current-time" "fn:default-collation" "fn:default-language"
    "fn:environment-variable" "fn:expanded-QName" "fn:false" "fn:graphemes"
    "fn:implicit-timezone" "fn:index-of" "fn:index-of-substring" "fn:last"
    "fn:local-name-from-QName" "fn:matching-segments"
    "fn:namespace-uri-from-QName" "fn:normalize-unicode" "fn:number" "fn:op"
    "fn:parse-QName" "fn:position" "fn:prefix-from-QName"
    "fn:random-number-generator" "fn:regex" "fn:resolve-uri"
    "fn:static-base-uri" "fn:substring-after-last" "fn:substring-before-last"
    "fn:system-properties" "fn:true" "fn:unparsed-binary"
    "math:e" "math:pi"
    ;; under 3.1 only: 4.0 widens $encoding to (xs:string | map(*))?, which
    ;; +FN-40-ARG-CONVENTIONS+ carries
    ("fn:unparsed-text" :3.1-only) ("fn:unparsed-text-lines" :3.1-only)
    ("fn:unparsed-text-available" :3.1-only)
    ;; XSLT functions: no F&O row, so the declared types are written here,
    ;; from the XSLT 3.0 / XSLT 4.0 signatures
    ("fn:accumulator-after" "xs:string") ("fn:accumulator-before" "xs:string")
    ("fn:available-system-properties") ("fn:current") ("fn:current-group")
    ("fn:current-grouping-key") ("fn:current-merge-group" "xs:string")
    ("fn:current-merge-key") ("fn:current-output-uri")
    ("fn:element-available" "xs:string") ("fn:stream-available" "xs:string?")
    ("fn:system-property" "xs:string") ("fn:type-available" "xs:string"))
  "The functions with NO row whose signature makes the default :atomic
   right. A bare \"prefix:local\" is judged by its F&O signatures; a list
   (NAME TYPE …) by the types it states; (NAME :3.1-only) by its 3.1
   signatures, its 4.0 row living in +FN-40-ARG-CONVENTIONS+.")

(defun atomic-only-type-p (type)
  "Does a parameter declared TYPE take the default :atomic correctly — an
   atomic type :atomic need not cast to? A union of such types counts;
   xs:integer and the numeric types do not (the default does not cast an
   untypedAtomic to them, XPath 3.1 §3.1.5.2), and neither does anything
   non-atomic."
  (multiple-value-bind (item occ) (%item-type-and-occurrence
                                   (let ((s (string-trim " " type)))
                                     (if (and (> (length s) 4) (string= " ..." s :start2 (- (length s) 4)))
                                         (subseq s 0 (- (length s) 4))
                                         s)))
    (declare (ignore occ))
    (if (and (plusp (length item)) (char= (char item 0) #\())
        ;; a union: an untypedAtomic casts to its first member that takes
        ;; it, so a union naming xs:string first is satisfied by the
        ;; string the default casts to; otherwise every member must be
        (let ((members (mapcar (lambda (m) (string-trim " " m))
                               (split-union (subseq item 1 (1- (length item)))))))
          (and (every (lambda (m) (%starts-with-any m '("xs:"))) members)
               (or (string= (first members) "xs:string")
                   (every #'atomic-only-type-p members))))
        (and (null (required-conventions item))
             (not (member item '("xs:positiveInteger" "xs:nonNegativeInteger") :test #'string=))
             (%starts-with-any item '("xs:"))))))

(defun split-union (s)
  "S, the inside of a parenthesised union, split on its top-level `|'."
  (let ((parts '()) (depth 0) (start 0))
    (loop for i from 0 below (length s)
          for c = (char s i)
          do (case c
               ((#\( #\{) (incf depth))
               ((#\) #\}) (decf depth))
               (#\| (when (zerop depth)
                      (push (subseq s start i) parts)
                      (setf start (1+ i))))))
    (nreverse (cons (subseq s start) parts))))

(defun signature-types (prefix local versions)
  "Every declared parameter type of PREFIX:LOCAL in the F&O signature
   tables named by VERSIONS (:3.1, :4.0), or :NONE when neither has a row."
  (let ((types '()) (found nil))
    (when (member :3.1 versions)
      (dolist (spec (symbol-value (find-symbol "*DERIVED-FN-SIGNATURES*" "CL-XML-VOCABULARIES/EVAL")))
        (dolist (row (cdr spec))
          (when (and (equal (first row) prefix) (equal (second row) local))
            (setf found t)
            (setf types (append types (eighth row)))))))
    (when (member :4.0 versions)
      (let ((s40 (find-symbol "*DERIVED-FN-SIGNATURES-40*" "CL-XML-VOCABULARIES/EVAL")))
        (when (and s40 (boundp s40))
          (dolist (row (cdr (assoc :fn-40 (symbol-value s40))))
            (when (and (equal (first row) prefix) (equal (second row) local))
              (setf found t)
              (setf types (append types (mapcar #'first (eighth row)))))))))
    (if found types :none)))

(defun %has-row-p (sym &optional only-3.1)
  "Does SYM carry a convention row under a 3.1 host, or (unless ONLY-3.1)
   a 4.0 one?"
  (let ((for-symbol (find-symbol "ARG-CONVENTIONS-FOR-SYMBOL" "CL-XML-VOCABULARIES/EVAL"))
        (version (find-symbol "*LANGUAGE-VERSION*" "CL-XML-VOCABULARIES/COERCION-KERNEL")))
    (or (progv (list version) '(:3.1) (funcall for-symbol sym))
        (and (not only-3.1)
             (progv (list version) '(:4.0) (funcall for-symbol sym))))))

(defun enumeration-problems ()
  "(values problems functions-enumerated listed): every function the engine
   defines that has no row and is not listed in *ATOMIZING-BY-SIGNATURE*,
   every listing a declared type contradicts, and every stale listing."
  (let ((problems '()) (count 0) (listed (make-hash-table :test 'equal)))
    (dolist (entry *atomizing-by-signature*)
      (setf (gethash (if (consp entry) (first entry) entry) listed) entry))
    (dolist (pp +function-packages+)
      (let ((pkg (find-package (cdr pp))))
        (when pkg
          (do-external-symbols (sym pkg)
            (when (fboundp sym)
              (incf count)
              (let* ((name (format nil "~a:~a" (car pp) (symbol-name sym)))
                     (entry (gethash name listed)))
                (remhash name listed)
                (cond
                  ((%has-row-p sym (and (consp entry) (eq (second entry) :3.1-only)))
                   (when entry
                     (push (format nil "~a is listed as atomizing by its signature but HAS a row — drop the listing" name)
                           problems)))
                  ((null entry)
                   (push (format nil "~a has NO convention row and is not listed as atomizing by its signature (every argument defaults to :atomic — the gap-2 hazard)" name)
                         problems))
                  (t
                   (when (and (consp entry) (eq (second entry) :3.1-only)
                              (not (%has-row-p sym)))
                     (push (format nil "~a is listed as atomizing under 3.1 only, and has no 4.0 row" name)
                           problems))
                   (let ((types (cond ((stringp entry)
                                       (signature-types (car pp) (symbol-name sym) '(:3.1 :4.0)))
                                      ((eq (second entry) :3.1-only)
                                       (signature-types (car pp) (symbol-name sym) '(:3.1)))
                                      (t (rest entry)))))
                     (if (eq types :none)
                         (push (format nil "~a is listed as atomizing by its F&O signature, and F&O has none — state its declared types in the listing" name)
                               problems)
                         (dolist (type types)
                           (unless (atomic-only-type-p type)
                             (push (format nil "~a is listed as atomizing, but declares a parameter ~a — it needs a row" name type)
                                   problems)))))))))))))
    (maphash (lambda (name entry)
               (declare (ignore entry))
               (push (format nil "~a is listed as atomizing by its signature, and the engine defines no such function" name)
                     problems))
             listed)
    (values (nreverse problems) count (length *atomizing-by-signature*))))

(defparameter *fn-error-manifest*
  '(;; class (in CL-XML-VOCABULARIES/EVAL)   spec-code   signaler
    ("XPATH-FN-ARITY-ERROR"       "XPTY0004" "INVOKE-INLINE-FUNCTION")
    ("XPATH-FN-CONVERSION-ERROR"  "XPTY0004" "CONVERT-FN-ITEM")
    ("XPATH-FN-CARDINALITY-ERROR" "XPTY0004" "CONVERT-FN-VALUE"))
  "The function-application error family (error-first organisation;
   narrative/fn-conversion-errors-2026-08): every failure mode of an
   application maps to a DISTINCT condition class carrying its W3C
   spec code, and every class must have a LIVE signaler — dead
   variety (a declared condition nothing signals) turns the gate RED
   instead of hiding. Adding a failure mode = one condition class +
   one signaler + one row here.")

(defun check-error-manifest ()
  "Verify each error-manifest row: the condition class exists in the
   eval package, its spec-code slot defaults sanely, and the declared
   signaler is fbound. Returns (values pass-p problems)."
  (let ((problems '()))
    (dolist (row *fn-error-manifest*)
      (destructuring-bind (class-name code signaler) row
        (let ((class-sym (find-symbol class-name "CL-XML-VOCABULARIES/EVAL"))
              (signaler-sym (find-symbol signaler "CL-XML-VOCABULARIES/EVAL")))
          (cond
            ((or (null class-sym) (not (find-class class-sym nil)))
             (push (format nil "error family: class ~A missing" class-name)
                   problems))
            ((not (and signaler-sym (fboundp signaler-sym)))
             (push (format nil "error family: ~A has no live signaler ~
                                (~A unbound — dead variety)"
                           class-name signaler)
                   problems))
            ((not (stringp code))
             (push (format nil "error family: ~A code not a string" class-name)
                   problems))))))
    (values (null problems) problems)))

(defvar *last-derived-coverage* '(0 0)
  "(rows positions) the last CHECK derived — reported, so a run that
   covered nothing cannot read as a clean one.")

(defvar *last-derived-coverage-40* '(0 0)
  "(rows positions) the last CHECK derived from the F&O 4.0 table
   (DERIVED-PROBLEMS-40), reported for the same reason.")

(defvar *last-enumeration* '(0 0)
  "(functions listed) the last CHECK enumerated, reported for the same reason.")

(defun check ()
  "Compare the manifest against the live *fn-arg-conventions*, and
   the error-family manifest against the live condition classes and
   signalers. Returns (values pass-p report-string)."
  (let ((problems '()))
    (multiple-value-bind (ok err-problems) (check-error-manifest)
      (unless ok (setf problems (append err-problems problems))))
    (multiple-value-bind (derived rows positions) (derived-problems)
      (setf problems (append (reverse derived) problems))
      (setf *last-derived-coverage* (list rows positions))
      (when (zerop rows)
        (push "derived check covered NO implemented signature — the signature table or fn:function-lookup is not reachable, which is a blind run, not a clean one"
              problems)))
    (multiple-value-bind (derived rows positions) (derived-problems-40)
      (setf problems (append (reverse derived) problems))
      (setf *last-derived-coverage-40* (list rows positions))
      (when (zerop rows)
        (push "derived 4.0 check covered NO implemented signature — a blind run, not a clean one"
              problems)))
    (multiple-value-bind (enumerated count listed) (enumeration-problems)
      (setf problems (append (reverse enumerated) problems))
      (setf *last-enumeration* (list count listed))
      (when (zerop count)
        (push "enumeration covered NO function — the function packages are not loaded, which is a blind run, not a clean one"
              problems)))
    (dolist (entry *no-signature-manifest*)
      (destructuring-bind (name &rest required) entry
        (let ((live (table-conventions name)))
          (cond
            ((null live)
             (push (format nil "~A: NO table entry (defaults to :atomic — ~
                                the gap-2 hazard)" name)
                   problems))
            (t
             (loop for req in required
                   for i from 0
                   for got = (nth i live)
                   when (and req (not (equal req got)))
                     do (push (format nil "~A: position ~D requires ~S, ~
                                           table says ~S"
                                      name i req got)
                              problems)))))))
    (let ((pass (null problems)))
      (values pass
              (if pass
                  (format nil "fn-signature-conformance: ~D implemented signatures, ~D positions derived; under 4.0 ~D and ~D; ~D functions enumerated, ~D listed as atomizing by signature; ~D hand rows OK"
                          (first *last-derived-coverage*) (second *last-derived-coverage*)
                          (first *last-derived-coverage-40*) (second *last-derived-coverage-40*)
                          (first *last-enumeration*) (second *last-enumeration*)
                          (length *no-signature-manifest*))
                  (format nil "fn-signature-conformance: ~D problem~:P:~%~{  ~A~%~}"
                          (length problems) (nreverse problems)))))))
