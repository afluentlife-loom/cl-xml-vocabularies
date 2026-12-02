;;;; src/xslt/sort-notes.lisp — the XSLT 3.0 §13 sorting rules this
;;;; engine implements, each quoting the sentence it rests on.
;;;;
;;;; WHY THE QUOTES ARE HERE AND NOT TYPED INTO A DOCSTRING. Every
;;;; quote below is checked — tools/sort-prose-guard.lisp asserts it is
;;;; a substring of the prose tools/xslt-sort.xsl copied out of
;;;; specs/xslt-rec30.xml into src/xslt/sort-13.xml. That makes a
;;;; citation falsifiable in BOTH directions: change the quote and the
;;;; guard fails, re-extract a changed specification and the guard
;;;; fails. A hand-typed sentence can only be believed. See the memory
;;;; feedback_spec_prose_extraction for the discipline and its traps.
;;;;
;;;; NORMATIVE SOURCE is specs/xslt-rec30.xml — the 8 June 2017
;;;; Recommendation. specs/xslt-lcwd30.xml, a Last Call Working Draft
;;;; removed from specs/ 2026-10-09, was NOT citable; a prior arc had to re-cite 10 of 33 rules for
;;;; exactly that reason.
;;;;
;;;; WHY THIS FILE EXISTS AT ALL. §13.1.2 states three rules that a
;;;; reader of the code would otherwise have to reconstruct: what an
;;;; ABSENT data-type means, what NaN does, and which error code an
;;;; unorderable pair raises. The engine got the first of those wrong
;;;; from its beginning until 2026-08-30, in a way no test caught,
;;;; because "sort" and "sort as strings" agree on every single-digit
;;;; example anyone writes by hand.

(in-package #:cl-xml-vocabularies/xslt)

(defvar *sort-notes* '()
  "Anchor -> the plist recorded by DEFINE-SORT-NOTE, newest first.")

(defmacro define-sort-note (name &key anchor quote decision implemented-by)
  "One §13 rule this engine implements. ANCHOR is the REC's own id, as
   it appears in src/xslt/sort-13.xml. QUOTE is verbatim spec text —
   CHECKED by tools/sort-prose-guard.lisp, not trusted. IMPLEMENTED-BY
   names the functions that carry the rule, so the guard can report a
   rule whose implementation has been renamed out from under it."
  `(progn
     (setf *sort-notes*
           (cons (list :name ,name :anchor ,anchor :quote ,quote
                       :decision ,decision :implemented-by ',implemented-by)
                 (remove ,name *sort-notes*
                         :key (lambda (n) (getf n :name)) :test #'string=)))
     ,name))

;;; ===============================================================
;;; §13.1.2 @the-rule-of-this-arc — the rule this arc was opened for
;;; ===============================================================

(define-sort-note "default-is-compare-by-type"
  :anchor "comparing-sort-keys"
  :quote "In the absence of such a cast, the sort key values are compared using the rules appropriate to their datatype."
  :decision "AN ABSENT @data-type IS A THIRD STATE, not a synonym for
   `text'. COMPILE-XSL-SORTS leaves DATA-TYPE as NIL, and
   SORT-KEY-COMPARE routes NIL to SORT-KEY-COMPARE-BY-TYPE.

   It defaulted to :TEXT from the engine's beginning until 2026-08-30,
   which is XSLT 1.0's rule surviving into 3.0 — 1.0 had no type system
   to compare by, so text WAS its default. Every sort key was therefore
   stringified before comparison, and `<xsl:sort select=\"number(@n)\"
   order=\"descending\"/>` over 7 14 2 1 30 5 returned 7 5 30 2 14 1
   where the identical sort with data-type=\"number\" returned
   30 14 7 5 2 1.

   WHY IT SURVIVED SO LONG: string order and numeric order AGREE on
   equal-width numerals, so every single-digit example anyone writes by
   hand passes. It takes a two-digit number next to a one-digit one to
   see it, and the defect was in fact reported from real use — a
   for-each-group sorted by count(current-group()) with a group of 14
   landing between the 2s and the 1s — not from a test."
  :implemented-by (compile-xsl-sorts sort-key-compare sort-key-compare-by-type))

(define-sort-note "data-type-is-a-1.0-compatibility-control"
  :anchor "comparing-sort-keys"
  :quote "For backwards compatibility with XSLT 1.0, the data-type attribute remains available."
  :decision "So :TEXT and :NUMBER keep meaning exactly what 1.0 meant by
   them, and SORT-KEY-ATOMIZE is unchanged: the REC defines them as
   fn:string and fn:number applied before comparison. Fixing the
   DEFAULT is not a reason to touch either arm — the attribute is not
   deprecated, it is retained, and a stylesheet that writes it is
   asking for the 1.0 conversion on purpose."
  :implemented-by (sort-key-atomize))

(define-sort-note "the-operator-is-xpath-lt"
  :anchor "comparing-sort-keys"
  :quote "In general, comparison of two ordinary values is performed according to the rules of the XPath"
  :decision "The REC names the operator, so SORT-KEY-COMPARE-BY-TYPE
   delegates to it — XEVAL::XPATH-VALUE-COMPARE with :LT — rather than
   re-deriving an order in a local COND.

   THAT IS THE STRUCTURAL POINT OF THE FIX. This engine derives order
   in three places: FN::SORT-KEY-ITEM-LESS-P for fn:sort,
   XQUERY::ORDER-LESS-P for `order by', and here for xsl:sort. All
   three were local CONDs, and the binary-ordering arc (2026-08-26)
   found the first mis-ordering base64Binary and the second mis-ordering
   both infinities and every xs:float — because a local cond only
   orders the types whose arms someone remembered to write.
   ORDER-LESS-P's docstring names the cure in as many words, \"routing
   order-by through the engine's real comparison dispatch rather than a
   local cond\"; this is that route taken for the third site."
  :implemented-by (sort-key-compare-by-type))

(define-sort-note "nan-is-least-among-numbers"
  :anchor "comparing-sort-keys"
  :quote "NaN values, for sorting purposes, are considered to be equal to each other, and less than any other numeric value."
  :decision "Explicit arms in SORT-KEY-COMPARE-BY-TYPE, because the
   operator it otherwise delegates to CANNOT express this. Under XPath
   `lt' every comparison involving NaN is false, so NaN is unordered,
   and an unordered element leaves STABLE-SORT to place it wherever the
   input happened to put it.

   RESTRICTED TO NUMERIC, per the sentence: \"less than any other
   NUMERIC value\". NaN against a string is not covered by this rule, so
   it is not covered by these arms either — it falls through to the
   operator, which refuses the pair, which is the XTDE1030 case below.
   Inventing an order there would be a rule the REC does not state."
  :implemented-by (sort-key-compare-by-type sort-key-numeric-for-order-p
                   sort-key-compare))

(define-sort-note "unorderable-pairs-are-XTDE1030"
  :anchor "comparing-sort-keys"
  :quote "contains a pair of ordinary values for which the result of the XPath"
  :decision "XPATH-VALUE-COMPARE raises XPTY0004 for a pair its dispatch
   has no order for. That is the right XPath code and the wrong XSLT
   one: §13.1.2 @sorting-case-is-xtde1030 codes the sorting case as XTDE1030. SORT-KEY-COMPARE-BY-TYPE
   catches the XPath condition and re-raises with the XSLT code, so the
   heterogeneous-sequence case the REC's own note describes (\"if the
   sequence is heterogeneous ... both strings and numbers\") reports as
   a sort error rather than as an expression error."
  :implemented-by (sort-key-compare-by-type))

(define-sort-note "empty-sorts-first"
  :anchor "comparing-sort-keys"
  :quote "These values are considered for sorting purposes to be equal to each other, but less than any other value."
  :decision "The three leading arms of SORT-KEY-COMPARE. Unchanged by
   this arc and quoted because the arms LOOK like a convenience and are
   in fact the rule — and because this one says \"any other value\",
   with no numeric restriction, where the NaN sentence four lines later
   says \"any other numeric value\". The two are easy to conflate and
   the difference is load-bearing."
  :implemented-by (sort-key-compare))

(define-sort-note "number-means-fn-number"
  :anchor "comparing-sort-keys"
  :quote "If it has the effective value number, the atomized sort key values are converted to doubles before being compared."
  :decision "The :NUMBER arm of SORT-KEY-ATOMIZE is fn:number, whole: a
   string that is not a numeric literal becomes NaN, not 0. Until
   2026-09-02 it answered 0 — `(or (parse-xnum v) 0)' — so `Hello'
   sorted between -47 and 0 (XSLT30TS sort-001/023/050) and, because
   NaN is a keyword rather than a NUMBERP, the arm's own `<' never saw
   it: NaN fell to the mixed fallback and was ordered as the string
   \"NAN\" (sort-061/070/072). The comparison for this data-type is
   now SORT-KEY-COMPARE-BY-TYPE's, which carries the NaN sentence —
   the same rule from the same function, not a second copy of it."
  :implemented-by (sort-key-atomize sort-key-compare))

(define-sort-note "the-body-is-the-key"
  :anchor "sorting-process"
  :quote "The Nth sort key value is computed by evaluating either the select attribute or the contained sequence constructor of the Nth"
  :decision "A select-less xsl:sort with content compiles to
   (:SORT-BODY ir...) in COMPILE-XSL-SORTS, and EVAL-SORT-KEY evaluates
   it as xsl:perform-sort evaluates its own body — the constructed
   ITEMS, via COLLECT-CONSTRUCTOR-ITEMS, not an RTF. Until 2026-09-02
   the middle arm of that sentence did not exist: every select-less
   sort was `.', and three probe cells whose expected order equalled
   plain string order were green for the wrong reason. The one whose
   order differed (a stylesheet function reversing the string) was
   red, and XSLT30TS sort-004 and sort-051 were that cell."
  :implemented-by (compile-xsl-sorts eval-sort-key collect-constructor-items))

(define-sort-note "select-and-content-is-XTSE1015"
  :anchor "xsl-sort"
  :quote "It is a static error if an xsl:sort element with a select attribute has non-empty content."
  :decision "A validation rule (validate.lisp), so a stylesheet that
   never runs its sort is still refused. XSL-SORT-CONTENT-P says what
   `non-empty' means — a child element or non-whitespace text — because
   §4.2 strips whitespace-only text between stylesheet elements before
   it could count, and a pretty-printed empty xsl:sort must pass."
  :implemented-by (xsl-sort-content-p))

;;; ===============================================================
;;; The return leg — what building this established about the spec
;;; ===============================================================

(defparameter +sort-finding-kinds+ '(:confirms :sharpens :gap :artefact))

(defvar *sort-findings* '()
  "Newest first. Each is a plist; see DEFINE-SORT-FINDING.")

(defmacro define-sort-finding (name &key anchor kind spec-says finding
                                         evidence consequence)
  "A fact about the SPECIFICATION established by implementing against
   it. Anchored: tools/sort-prose-guard.lisp refuses a finding whose
   anchor the artefact does not carry, because a finding with nowhere
   to sit is a remark."
  `(progn
     (assert (member ,kind +sort-finding-kinds+) ()
             "finding ~S has kind ~S, not one of ~S" ,name ,kind +sort-finding-kinds+)
     (setf *sort-findings*
           (cons (list :name ,name :anchor ,anchor :kind ,kind
                       :spec-says ,spec-says :finding ,finding
                       :evidence ,evidence :consequence ,consequence)
                 (remove ,name *sort-findings*
                         :key (lambda (f) (getf f :name)) :test #'string=)))
     ,name))

(define-sort-finding "one-sentence-governs-five-instructions"
  :anchor "sorting"
  :kind :confirms
  :spec-says "§13 states the sorting rules once, and §13.2/§13.3 reach
   them by reference rather than restating them."
  :finding "The engine's structure matches: ONE comparison chokepoint,
   SORT-TUPLE-LESS-P, serves all five instructions that sort —
   xsl:for-each and xsl:apply-templates (via APPLY-XSL-SORTS),
   xsl:perform-sort (via PERFORM-SORT-RESULT-ITEMS),
   xsl:for-each-group (via APPLY-GROUP-SORTS) and sequence-constructor
   sorting (via COLLECT-CONSTRUCTOR-ITEMS)."
  :evidence "One default changed in COMPILE-XSL-SORTS moved all five,
   measured before and after on the same stylesheet: each of the five
   went from 1 14 2 30 5 7 to 1 2 5 7 14 30. No per-instruction fix was
   needed, and none would have been sufficient."
  :consequence "The spec's factoring is worth preserving in the code:
   a sixth sorting instruction should reach SORT-TUPLE-LESS-P, not
   acquire its own comparator.")

(define-sort-finding "merge-key-carries-the-same-attribute"
  :anchor "sorting"
  :kind :gap
  :spec-says "xsl:merge-key takes the same data-type attribute as
   xsl:sort — the engine's own +XSLT-ELEMENT-ATTRIBUTES+ lists it for
   both."
  :finding "xsl:merge is NOT IMPLEMENTED in this engine — `xsl:merge is
   not a recognized XSLT element', measured on both the pre-fix and
   post-fix builds — so the 1.0 default could not affect it and this
   arc did not need to touch it."
  :evidence "A stylesheet using xsl:merge/xsl:merge-source/xsl:merge-key
   is refused at compile time by both builds."
  :consequence "When xsl:merge IS built, its merge keys must reach
   SORT-KEY-COMPARE with DATA-TYPE NIL for an absent attribute. The
   defect this arc fixed is exactly the one a new instruction would
   re-introduce by copying the old COMPILE-XSL-SORTS line.")

(define-sort-finding "untypedatomic-was-right-for-the-wrong-reason"
  :anchor "comparing-sort-keys"
  :kind :sharpens
  :spec-says "Any values of type xs:untypedAtomic are cast to xs:string."
  :finding "Sorting bare attribute values — `<xsl:sort select=\"@n\"/>' —
   produced correct string order BEFORE the fix as well as after. That
   is not evidence the engine implemented this sentence; it is what
   happens when everything is stringified. The behaviour was right and
   its cause was wrong."
  :evidence "The `bare-attr' line of the reproduction is byte-identical
   across the two builds (7 5 30 2 14 1 descending), while the
   `number(@n)' line beside it changes."
  :consequence "A regression test for untypedAtomic sorting would have
   passed throughout the defect's entire lifetime. The discriminating
   case is a TYPED numeric key, not an untyped one — which is why the
   guard's cells use xs:double and negative numbers.")


(define-sort-finding "non-empty-content-is-not-defined-here"
  :anchor "xsl-sort"
  :kind :sharpens
  :spec-says "It is a static error if an xsl:sort element with a select
   attribute has non-empty content."
  :finding "§13.1 does not say what `non-empty' means for an element
   whose only children are whitespace text nodes; the answer is one
   section away, in §4.2's @whitespace-stripping stripping of whitespace-only text between
   stylesheet elements, which happens before any rule reads content.
   The engine reads them together: XSL-SORT-CONTENT-P counts a child
   element or non-whitespace text, nothing else."
  :evidence "Both readings were exercised on 2026-09-02: `<xsl:sort
   select='.'>` with a whitespace-only body passes, with an
   xsl:sequence child it is refused with XTSE1015."
  :consequence "A future reader who tightens `non-empty' to the DOM's
   notion of children will refuse every pretty-printed stylesheet that
   writes xsl:sort on its own line; the cell in engine-gaps gap69 pins
   the §4.2 @the-reading reading.")
