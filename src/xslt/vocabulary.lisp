;;;; vocabulary.lisp — the compiler's view of the `xsl` vocabulary.
;;;;
;;;; Everything the compiler needs to ask "is this node an xsl:
;;;; element, and which one?" — asked of the element's IDENTITY (the
;;;; symbol NAV:NAME carries, which for a registered namespace is the
;;;; vocabulary package's own export), never of a namespace URI string
;;;; or a local-name string.
;;;;
;;;; Its own file, loaded right after package.lisp, for one reason: the
;;;; XSL-ELEMENT-P compiler macro resolves a literal element name to
;;;; its symbol at LOAD time, and a compiler macro only applies to
;;;; calls compiled AFTER it is defined. In compiler.lisp the first
;;;; call (WALK-STYLESHEET-MODULE, line ~734) came a hundred lines
;;;; before the definition, so the macro could never have applied
;;;; there — found in the review of the second cut of
;;;; xsl-vocabulary-dispatch-2026-08, which also found the predicate
;;;; claiming a load-time check it did not perform (it called the
;;;; runtime FIND-SYMBOL path, XSL-ELEMENT-SYMBOL, per call).

(in-package #:cl-xml-vocabularies/xslt)

(defvar *xsl-vocabulary-package* (cl-xml-xmlns:find-namespace-package +xsl-namespace+)
  "The `xsl` vocabulary package — the namespace, as an object.

   \"Is this element in the XSL namespace?\" is a PACKAGE question once
   names are symbols, and asking it that way is one pointer compare
   against a string compare over a 36-character URI.")

(defvar *xslt-declared-element-memo* (host:make-hash-table* :test 'eq :synchronized t)
  "A symbol of the xsl vocabulary package -> which declared tables list its
   name, as XSLT-ELEMENT-TABLES-MASK answers: read off the tables the first
   time the symbol is asked about (internal record of 2026-11-30 R9). The tables are fixed, so
   the answer is; the package's symbols live as long as it does.")

(defun xslt-element-tables-mask (symbol)
  "Which declared tables (XSLT-ELEMENTS-OF-VERSION) list SYMBOL's name: bit
   0 the XSLT 3.0 table, bit 1 the 4.0 one; 0 for neither. Asked of the
   tables by STRING= the first time SYMBOL is asked about and kept in
   *XSLT-DECLARED-ELEMENT-MEMO* — the tables are fixed — so XSL-ELEMENT-
   SYMBOL and XSL-ELEMENT-IN-FORCE-P confirm a name already read rather than
   searching about ninety names again at every element a compile meets
   (internal record of 2026-11-30 R9)."
  (multiple-value-bind (mask known) (gethash symbol *xslt-declared-element-memo*)
    (if known
        mask
        (let ((name (symbol-name symbol)))
          (setf (gethash symbol *xslt-declared-element-memo*)
                (logior (if (member name (xslt-elements-of-version :3.0) :test #'string=) 1 0)
                        (if (member name (xslt-elements-of-version :4.0) :test #'string=) 2 0)))))))

(defun xsl-element-symbol (local-name)
  "Resolve an XSLT element LOCAL-NAME (the lowercase XML local-name) to
   its symbol in the `xsl` vocabulary package
   (src/vocab/xslt-elements.lisp), or NIL when LOCAL-NAME is not a
   recognized XSLT element.

   This is the seam that makes the compiler *consume* the namespace-as-
   package vocabulary rather than string-matching beside it: both
   element-dispatch sites (PROCESS-TOP-LEVEL-DECL and
   COMPILE-XSL-INSTRUCTION) resolve through here first, and reject any
   xsl: element the vocabulary doesn't list. Adding a compiler branch
   for a new instruction therefore *requires* adding the element to the
   vocabulary — otherwise the gate below rejects it. Engine↔vocabulary
   drift becomes a runtime error, not a silent divergence (and the
   conformance guard in tools/ becomes runtime-sound).

   The vocabulary symbols are interned in exact (lowercase) case via the
   define-xml-vocabulary preserve-case reader, matching the XML local-
   name spelling, so no case folding is needed.

   This is the RUNTIME path — a FIND-SYMBOL per call. Code that knows
   the name at compile time should go through XSL-ELT (a macro) or let
   XSL-ELEMENT-P's compiler macro do it, both of which resolve once at
   load time and turn an unlisted name into a BUILD failure.

   WHICH NAMES ARE ELEMENTS is the declared tables' answer
   (XSLT-ELEMENTS-OF-VERSION, 3.0 and 4.0), never the package's: reading
   a document through the XSD symbol-tree builder EXPORTS every name it
   reads into this package, so an exported-symbol test answered for
   whatever the image had read (2026-10-16, afl-el EL2). The package only
   supplies the symbol, the identity NAV:NAME carries.

   The tables are ASKED ONCE A SYMBOL (internal record of 2026-11-30 R9): the symbol is found
   first and its membership read off XSLT-ELEMENT-TABLES-MASK. Searching
   both tables by STRING= at every ask — about 6,000 instructions an ask,
   150 to 1,900 asks a compile — was most of what EL2 added to compile
   (+24.8%, internal record of 2026-11-30's bisection)."
  (and *xsl-vocabulary-package*
       (let ((sym (find-symbol local-name *xsl-vocabulary-package*)))
         (and sym (plusp (xslt-element-tables-mask sym)) sym))))

(defparameter *xslt-defined-elements*
  '("accept" "accumulator" "accumulator-rule" "analyze-string" "apply-imports"
    "apply-templates" "assert" "attribute" "attribute-set" "break" "call-template"
    "catch" "character-map" "choose" "comment" "context-item" "copy" "copy-of"
    "decimal-format" "document" "element" "evaluate" "expose" "fallback" "for-each"
    "for-each-group" "fork" "function" "global-context-item" "if" "import"
    "import-schema" "include" "iterate" "key" "map" "map-entry" "matching-substring"
    "merge" "merge-action" "merge-key" "merge-source" "message" "mode" "namespace"
    "namespace-alias" "next-iteration" "next-match" "non-matching-substring" "number"
    "on-completion" "on-empty" "on-non-empty" "otherwise" "output" "output-character"
    "override" "package" "param" "perform-sort" "preserve-space"
    "processing-instruction" "result-document" "sequence" "sort" "source-document"
    "strip-space" "stylesheet" "template" "text" "transform" "try" "use-package"
    "value-of" "variable" "when" "where-populated" "with-param")
  "The local names of every element XSLT 3.0 DEFINES, whether or not
   this processor implements it — the set appendix D enumerates, one
   anchor `element-NAME' per element:
   spec:xslt-30#element-syntax-summary (artefact) “The syntax of each XSLT element is summarized below”

   A DECLARED TABLE, distinct from the vocabulary package: the package
   exports the IMPLEMENTED set (src/vocab/xslt-elements.lisp says so
   in its header), and the difference between the two is exactly the
   engine's limits (xsl:merge and its three children as of 2026-09-07;
   xsl:fork was one until that day's streamability arc). The two dispatch doors need the distinction to answer
   honestly: an XSLT element this processor lacks is a LIMIT
   (XSLT-NOT-IMPLEMENTED, which the conformance driver books as a
   skip); an element XSLT never defined is XTSE0010, a rule of the
   stylesheet's. Before 2026-09-04 both were one `not a recognized
   XSLT element' skip, and eleven XSLT30TS cases hid behind it.

   Kept in step with the spec by tools/spec-queries.lisp (CHECK
   compares this list with the `xslt-elements' query over the tracked
   REC); a new edition moves that guard, not a silent divergence.")

(defparameter +xslt-40-defined-elements+
  '("accept" "accumulator" "accumulator-rule" "analyze-string" "apply-imports"
    "apply-templates" "array" "array-member" "assert" "attribute" "attribute-set"
    "break" "call-template" "catch" "character-map" "choose" "comment"
    "context-item" "copy" "copy-of" "decimal-format" "document" "element"
    "evaluate" "expose" "fallback" "field" "for-each" "for-each-group" "fork"
    "function" "global-context-item" "if" "import" "import-schema" "include"
    "item-type" "iterate" "key" "map" "map-entry" "matching-substring" "merge"
    "merge-action" "merge-key" "merge-source" "message" "mode" "namespace"
    "namespace-alias" "next-iteration" "next-match" "non-matching-substring"
    "note" "number" "on-completion" "on-empty" "on-non-empty" "otherwise"
    "output" "output-character" "override" "package" "package-location" "param"
    "perform-sort" "preserve-space" "processing-instruction" "record-type"
    "result-document" "select" "sequence" "sort" "source-document" "strip-space"
    "stylesheet" "switch" "template" "text" "transform" "try" "use-package"
    "value-of" "variable" "when" "where-populated" "with-param")
  "The local names of every element the tracked XSLT 4.0 draft
   (specs/xslt-40.xml) DEFINES — spec-queries' :xslt-elements answer for
   :xslt-40, held equal both ways by its CHECK as *XSLT-DEFINED-ELEMENTS*
   is for 3.0. It has no `record': the draft names xsl:record-type, and an
   xsl:record in a 4.0 stylesheet is XTSE0010 here until the tracked draft
   defines one. Read only through XSLT-ELEMENTS-OF-VERSION. Added
   2026-10-16 (afl-el EL2).")

(defun xslt-elements-of-version (version)
  "The declared table of elements XSLT VERSION defines: +XSLT-40-DEFINED-
   ELEMENTS+ for :4.0, *XSLT-DEFINED-ELEMENTS* (XSLT 3.0) otherwise — THE
   ONE DOOR for `is this an XSLT element', so another edition is one arm
   here. Until 2026-10-16 (afl-el EL2) the dispatch doors asked the `xsl'
   namespace PACKAGE instead (XSL-ELEMENT-SYMBOL's exported symbols), which
   the XSD symbol-tree builder grows by exporting every name it reads: 36
   XSLT 4.0 cases answered XTSE0010 in a fresh image and `not implemented'
   after other suites."
  (if (eq version :4.0) +xslt-40-defined-elements+ *xslt-defined-elements*))

(defun xslt-defined-element-p (local-name)
  "Does XSLT 3.0 define an element named LOCAL-NAME — implemented here
   or not. See *XSLT-DEFINED-ELEMENTS* for why this is a different
   question from XSL-ELEMENT-SYMBOL."
  (and (member local-name *xslt-defined-elements* :test #'string=) t))

(defmacro xsl-elt (local-name)
  "The `xsl` vocabulary symbol for element LOCAL-NAME, resolved ONCE at
   load time and compared with EQ.

   This is the hypothesis (a name IS a symbol) turned on the vocabulary
   the engine is written AGAINST, rather than on names a stylesheet
   supplies. `xsl:` is a registered namespace, so the symbol a parsed
   element carries — NAV:NAME, from the document's own dictionary — is
   the SAME OBJECT as the vocabulary package's export. Measured on all
   four legs before the conversion (2026-08-23): slice and cxml-stp
   backends both give the vocabulary's symbol; a stylesheet written
   `xmlns:q=\"…XSL/Transform\"` gives it too, because a prefix is not
   an identity; and a `<template>` in another namespace does not.

   So `(eq sym (xsl-elt \"template\"))` replaces TWO string comparisons
   — the namespace check and the local-name check — with one pointer
   compare, and cannot be fooled by a prefix.

   Erroring at load time when the name is absent from the vocabulary
   is the drift guard: a compiler branch for an element the vocabulary
   does not list fails to BUILD, where before it failed at runtime."
  `(load-time-value
     (or (xsl-element-symbol ,local-name)
         (error "xsl-elt: ~a is not in the xsl vocabulary ~
                 (src/vocab/xslt-elements.lisp)" ,local-name))
     t))

(declaim (inline xsl-element-symbol-of))

(defun xsl-element-symbol-of (node)
  "NODE's identity if it is an ELEMENT in the XSL namespace, else NIL.

   The single place the two questions the compiler kept asking
   separately — is it an element, is it xsl: — are asked once, of the
   symbol NAV:NAME already carries."
  (and (eq (nav:node-type node) :element)
       (let ((sym (nav:name node)))
         (and sym (eq (symbol-package sym) *xsl-vocabulary-package*) sym))))

(defun xsl-element-p (node &optional local-name)
  "Is NODE an xsl: element, and (optionally) which one.

   Was three string operations — node-type, then the namespace URI
   against +XSL-NAMESPACE+, then the local name — and is now a type
   check, a package compare and an EQ.

   LOCAL-NAME is written as a string at the call sites because that
   reads well there. When it is a LITERAL, the compiler macro below
   resolves it through XSL-ELT at load time — so an element name the
   vocabulary does not list fails to BUILD, and the call costs no
   FIND-SYMBOL. When it is a variable (VALIDATE-ELEMENT passes a rule's
   APPLIES-TO), this function body runs and resolves at call time."
  (let ((sym (xsl-element-symbol-of node)))
    (and sym (or (null local-name) (eq sym (xsl-element-symbol local-name))))))

(define-compiler-macro xsl-element-p (&whole form node &optional (local-name nil local-p))
  "A literal LOCAL-NAME resolves at load time; anything else is the
   function. See XSL-ELEMENT-P."
  (cond ((not local-p)
         `(and (xsl-element-symbol-of ,node) t))
        ((stringp local-name)
         (let ((n (gensym "NODE")))
           `(let ((,n ,node))
              (eq (xsl-element-symbol-of ,n) (xsl-elt ,local-name)))))
        (t form)))

;;; ===================================================================
;;; Attribute VALUE spaces — xsl:sort (XSLT 3.0 §13.1 @sort-value-spaces)
;;; ===================================================================
;;;
;;; A SECOND source of attribute types, and deliberately not the one
;;; in attribute-models.lisp. That table is GENERATED from the W3C
;;; schema, and the schema types all six of xsl:sort's own attributes
;;; `xsl:avt` — it describes what the attribute may CONTAIN. The spec
;;; types them by what the value may MEAN, in §13.1's @own-element-table own element
;;; declaration, quoted verbatim:
;;;
;;;   <xsl:sort select? = expression
;;;             lang? = { language }
;;;             order? = { "ascending" | "descending" }
;;;             collation? = { uri }
;;;             stable? = { boolean }
;;;             case-order? = { "upper-first" | "lower-first" }
;;;             data-type? = { "text" | "number" | eqname } >
;;;
;;; The braces are the spec's own notation for "this is an attribute
;;; value template". So the value is knowable statically only when it
;;; contains no curly brackets — which is why ONE table feeds TWO
;;; doors: XTSE0020 before evaluation, XTDE0030 after it. Putting the
;;; check at each door separately is how the engine got a coded
;;; refusal on one attribute and silence on four.
;;;
;;; Here rather than in validate.lisp because the runtime door lives
;;; in instructions.lisp, which loads FIRST; this file is the one the
;;; module already loads "right after package.lisp".

(defun %xsd-builtin-lexical-p (type-local value)
  "Is VALUE in the lexical space of the built-in xs:TYPE-LOCAL?

   Asks the XSD type registry rather than restating a pattern here:
   xs:language's `[a-zA-Z]{1,8}(-[a-zA-Z0-9]{1,8})*` is already
   declared in src/xsd/builtins.lisp, and a second copy is a second
   opinion that can drift from it."
  (let ((type (xsd:find-type xsd:*builtin-registry* (xsd:xs-qname type-local))))
    (and type (values (xsd:validate-against-type value type)) t)))

(defparameter +xsl-sort-attribute-roles+
  '(("lang"       . :lang)
    ("order"      . :order)
    ("collation"  . :collation)
    ("stable"     . :stable)
    ("case-order" . :case-order)
    ("data-type"  . :data-type))
  "The six attribute names §13.1 declares on xsl:sort, and the keyword
   each becomes.

   THE ONE PLACE an xsl:sort attribute is matched as TEXT. A local
   name arrives from the parser as a string and has to be recognised
   as a string exactly once; past XSL-SORT-ATTRIBUTE-ROLE every
   consumer — the static rule, the AVT compiler, the runtime
   resolver — compares keywords. Written this way for the reason
   guard26 exists: a name compared as text at four sites is four
   places a typo reads as \"not one of ours\" and passes silently.")

(defun xsl-sort-attribute-role (local-name)
  "The keyword naming xsl:sort/@LOCAL-NAME, or NIL if it is not one of
   the six §13.1 declares. See +XSL-SORT-ATTRIBUTE-ROLES+."
  (cdr (assoc local-name +xsl-sort-attribute-roles+ :test #'equal)))

(defun unqualified-attribute-p (attr)
  "Is ATTR in no namespace?

   Only unqualified attributes are xsl:sort's own; §13.1 says nothing
   about a foreign-namespace attribute and the schema admits any
   (`<xs:anyAttribute namespace=\"##other\"/>`)."
  (let ((ns (nav:namespace-uri attr)))
    (or (null ns) (zerop (length ns)))))

(defparameter +xsl-sort-value-spaces+
  '((:lang       :xsd-type   "language")
    (:order      :enum       "ascending" "descending")
    (:collation  :uri)
    (:stable     :enum       "yes" "no" "true" "false" "1" "0")
    (:case-order :enum       "upper-first" "lower-first")
    (:data-type  :enum       "text" "number"))
  "The value space each of xsl:sort's attributes admits, by role.

   `stable` is `{ boolean }` in §13.1 @stable-is-boolean; the six spellings are the ones
   the schema's own xsl:yes-or-no type carries, so a `stable=\"YES\"`
   is refused for its CASE, which is what XSLT30TS sort-078 asserts.
   `collation` admits any URI lexically — whether the processor
   RECOGNISES it is a different question with a different code
   (XTDE1035), asked at the point of use.

   `data-type` is the one row NARROWER than §13.1 @data-type-narrower, which admits an
   eqname as well. That is not an omission: appendix F entry 36 says
   \"If the data-type attribute of the xsl:sort element has a value
   other than text or number, the effect is implementation-defined\",
   and REFUSING is an effect. This table therefore states THIS
   PROCESSOR's value space and names the sentence that licenses the
   difference — see the spec rule :xslt30-F36-sort-data-type. The
   practical consequence is that SORT-KEY-ATOMIZE's ecase is
   exhaustive by construction: only :text and :number reach it.")

(defun xsl-sort-attribute-expectation (role)
  "A human-readable description of what xsl:sort's ROLE attribute
   admits, for an error message."
  (let ((entry (assoc role +xsl-sort-value-spaces+)))
    (when entry
      (ecase (second entry)
        (:enum (format nil "~{~s~^ or ~}" (cddr entry)))
        (:xsd-type (format nil "an xs:~a" (third entry)))
        (:uri "a URI")))))

(defun xsl-sort-attribute-valid-p (role value)
  "Is VALUE permitted for xsl:sort's ROLE attribute? See §13.1.

   A ROLE with no declared value space answers T — NIL is what
   XSL-SORT-ATTRIBUTE-ROLE returns for an attribute that is not one of
   the six, and abstaining is the right answer for it."
  (let ((entry (assoc role +xsl-sort-value-spaces+))
        (v (string-trim '(#\Space #\Tab #\Newline #\Return) (or value ""))))
    (if (null entry)
        t
        (ecase (second entry)
          (:enum (and (member v (cddr entry) :test #'equal) t))
          (:xsd-type (and (%xsd-builtin-lexical-p (third entry) v) t))
          ;; Lexically a URI is almost anything; the refusal that
          ;; matters for @collation is XTDE1035, raised where the
          ;; collation is RESOLVED, not here.
          (:uri t)))))

(defun avt-p (string)
  "Does STRING contain an attribute value template?

   The test §13.1's `{ ... }` notation implies, and the one that
   decides WHICH door refuses a bad value: no curly brackets means the
   value is knowable statically (XTSE0020), curly brackets mean it is
   not (XTDE0030, after evaluation). `{{` is an escaped literal brace
   and does not make an AVT on its own, but a string containing one
   still goes through the AVT compiler, so it is treated as one here."
  (and string (find #\{ string) t))

(defun require-recognised-collation (uri code what &key base-uri)
  "Refuse a collation URI this processor does not recognise, with the
   CODE of the door that asked — the collation module's FOCH0002 is a
   FUNCTION's code, and XSLT gives each instruction its own:

     xsl:sort            XTDE1035  (§13.1.3)
     xsl:for-each-group  XTDE1110  (§14.1)
     xsl:key             XTSE1210  (§20.2)
     [xsl:]default-coll. XTSE0125  (§3.4 — the list rule, raised by
                                    ELEMENT-IN-SCOPE-DEFAULT-COLLATION)

   It is ONE condition — the collation resolver decides recognition,
   and duplicating its judgment here would create a second opinion —
   asked from four instructions. Until 2026-09-02 every instruction
   went through the xsl:sort door and answered XTDE1035 (XSLT30TS
   error-1110a, error-1210a expect the others). Resolves through
   RESOLVE-COLLATION so a relative reference is tried against the
   static base URI (F&O 3.1 §5.3.5 arm 3) before being refused."
  (handler-case (progn (cl-xml-vocabularies/collation:resolve-collation uri :base-uri base-uri) t)
    (cl-xml-vocabularies/collation:unsupported-collation ()
      (xslt-error "~a — ~a collation ~s is not recognised by this processor"
                  code what uri))))

(defun require-recognised-sort-collation (uri)
  "REQUIRE-RECOGNISED-COLLATION for xsl:sort — §13.1's XTDE1035."
  (require-recognised-collation uri "XTDE1035" "xsl:sort"))
