;;;; dynamic-evaluation-guard.lisp — the six rules XSLT 3.0 states for a
;;;; processor whose dynamic evaluation feature is DISABLED, checked
;;;; against the specification's own words and against this engine.
;;;;
;;;; WHAT MAKES THIS DIFFERENT FROM tools/evaluate-guard.lisp. That
;;;; guard pins what xsl:evaluate DOES: parsing, namespaces, focus,
;;;; with-param, XTDE3160, XTDE3210. This one pins what the processor
;;;; must REPORT while the instruction is switched off — a different
;;;; question with a different failure mode. §10.4.4 makes the
;;;; disabling mechanism implementation-defined and then enumerates
;;;; six consequences; this engine took the permission (a deliberate
;;;; security default, see *DYNAMIC-EVALUATION-ENABLED*) and, until
;;;; 2026-08-29, four of eleven measurable cells were wrong.
;;;;
;;;; THE QUOTES ARE CHECKED, NOT TRUSTED. Every normative sentence
;;;; below is asserted to be a substring of src/xslt/dynamic-
;;;; evaluation-30.xml, which tools/dynamic-evaluation-rules.xsl copies
;;;; out of specs/xslt-rec30.xml. Change a quote and this fails; change
;;;; the artefact and this fails. See memory feedback_spec_prose_
;;;; extraction — a hand-typed normative sentence can only be believed.
;;;;
;;;; AND SO ARE THE DOCSTRINGS. The engine's own comments quote these
;;;; rules too, and a quote nobody checks is the thing this discipline
;;;; exists to stop. +DOCSTRING-ECHOES+ names each (source file,
;;;; phrase) pair and asserts the phrase is in BOTH the source and the
;;;; specification artefact.
;;;;
;;;; RUN IT — wired into tools/verify-everything.lisp, or standalone:
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;        --load tools/dynamic-evaluation-guard.lisp \
;;;;        --eval '(dynamic-evaluation-guard:check :verbose t)'

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))

(defpackage #:dynamic-evaluation-guard
  (:use #:cl)
  (:local-nicknames (#:xslt #:cl-xml-vocabularies/xslt))
  (:export #:check #:cells #:citations #:findings #:artefact-text))

(in-package #:dynamic-evaluation-guard)

(defparameter *artefact* "src/xslt/dynamic-evaluation-30.xml")

(defun repo (relative)
  (merge-pathnames relative (asdf:system-source-directory :cl-xml-vocabularies)))

(defun sym (name package)
  (let ((p (find-package package))) (and p (find-symbol name p))))

;;; ---------------------------------------------------------------
;;; Reading the artefact, through this engine's own XPath — the route
;;; tools/xquery-grammar.lisp and tools/spec-corpus.lisp take. Reading
;;; a tracked XML artefact with a regex would be the same mistake this
;;; whole pipeline exists to avoid.

(defvar *env* nil)

(defun open-artefact ()
  (let ((doc (funcall (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM")
                      (repo *artefact*))))
    (setf *env* (funcall (sym "ENV-WITH-CONTEXT-ITEM" "CL-XML-VOCABULARIES/EVAL")
                         (funcall (sym "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL"))
                         doc))))

(defun xq (expr)
  (funcall (sym "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL") expr :environment *env*))

(defun xq-number (expr)
  "XQ coerced to an integer, or NIL. The evaluator may answer a number
   or its string form depending on the expression; a check that reads
   `(numberp …)` on the wrong one silently answers `no defect here'."
  (let ((v (xq expr)))
    (cond ((numberp v) (round v))
          ((and (stringp v) (plusp (length v)))
           (let ((n (ignore-errors (round (read-from-string v)))))
             (and (integerp n) n)))
          (t nil))))

(defun split-on (char string)
  (let ((acc '()) (start 0))
    (loop for i = (position char string :start start)
          do (push (subseq string start (or i (length string))) acc)
             (if i (setf start (1+ i)) (return)))
    (nreverse acc)))

(defun squeeze (string)
  "STRING with every run of whitespace-or-semicolon collapsed to one
   space.

   Because a quote in a DOCSTRING is line-wrapped, and one in a `;;`
   comment is wrapped AND prefixed on every continuation line. A plain
   SEARCH for a sentence therefore fails on the source although the
   sentence is plainly there — which would make the docstring checks
   below pass only for quotes short enough to fit one line, i.e.
   exactly the quotes not worth checking. Applied identically to the
   phrase, the source and the specification corpus, so nothing is
   compared against a differently-normalised copy of itself."
  (let ((out (make-string-output-stream)) (in-run nil))
    (loop for ch across string
          do (if (or (member ch '(#\Space #\Tab #\Newline #\Return #\Page))
                     (char= ch #\;))
                 (unless in-run (setf in-run t) (write-char #\Space out))
                 (progn (setf in-run nil) (write-char ch out))))
    (get-output-stream-string out)))

(defun contains (haystack needle)
  "Is NEEDLE in HAYSTACK, both squeezed?"
  (and (search (squeeze needle) (squeeze haystack)) t))

(defun artefact-text ()
  "Every sentence the artefact carries, as one string. The corpus each
   inlined quote must be found in."
  (xq "string-join((//rule/text, //block/p, //error/text,
                    //recommendation/text, //mention), '§')"))

;;; ---------------------------------------------------------------
;;; THE CITATIONS — the map from a rule of the specification to the
;;; place in this engine that answers it, with the sentence in
;;; between. Each entry is
;;;
;;;   (id  regime  rule-number  quote  site)
;;;
;;; REGIME matters and is the reason this table is not six rows.
;;; §10.4.4 states TWO rule lists, `statically disabled' (4 rules) and
;;; `dynamically disabled' (6), and they disagree on exactly the cells
;;; this guard measures. THIS ENGINE IS DYNAMICALLY DISABLED:
;;; *DYNAMIC-EVALUATION-ENABLED* is a run-time binding, TRANSFORM takes
;;; :enable-dynamic-evaluation per call, and TRANSFORM-PREPARED can run
;;; an already-compiled stylesheet under either setting — so static
;;; analysis genuinely cannot know the answer, which is §27.6's own
;;; description of the case. Rule 1 of the statically-disabled list is
;;; carried anyway, as the road not taken: it is what
;;; element-available would have to answer if this engine ever decided
;;; the question at compile time, and it is the answer the engine gave
;;; by accident before 2026-08-29.

(defparameter +citations+
  '((:sd-element-available 1 1
     "A call to element-available('xsl:evaluate') returns false, wherever it appears"
     "NOT this engine — the road not taken; see the comment above")
    (:sd-system-property 1 2
     "returns the string \"no\", wherever it appears"
     "NOT this engine — the road not taken")

    (:dd-element-available-static 2 1
     "appearing in a static expression (for example, in an [xsl:]use-when attribute) returns true"
     "fn:element-available + dynamic-evaluation-available-p (src/fn/context.lisp)")
    (:dd-element-available-elsewhere 2 2
     "A call to element-available('xsl:evaluate') appearing anywhere else returns false"
     "fn:element-available + dynamic-evaluation-available-p (src/fn/context.lisp)")
    (:dd-system-property-static 2 3
     "appearing in a static expression (for example, in an [xsl:]use-when attribute) returns the string \"yes\""
     "fn:system-property + dynamic-evaluation-available-p (src/fn/context.lisp)")
    (:dd-system-property-elsewhere 2 4
     "A call to system-property('xsl:supports-dynamic-evaluation') appearing anywhere else returns the string \"no\""
     "fn:system-property + dynamic-evaluation-available-p (src/fn/context.lisp)")
    (:dd-fallback 2 5
     "If an xsl:evaluate instruction has an xsl:fallback child, fallback processing takes place"
     "compile-xsl-instruction :evaluate branch + exec-evaluate (src/xslt/)")
    (:dd-error 2 6
     "In the absence of an xsl:fallback child, a dynamic error is raised if an xsl:evaluate instruction is evaluated. The dynamic error may be caught using xsl:try and xsl:catch."
     "exec-evaluate (src/xslt/instructions.lisp)"))
  "(id regime rule-number verbatim-quote implementing-site).")

;;; THE STATIC-EXPRESSION DEFINITION is quoted from §9.7 rather than
;;; §10.4.4, because it is what decides WHICH of the two answers an
;;; expression gets, and because the three contexts it names are
;;; exactly the three sites WITH-STATIC-EXPRESSION wraps.
(defparameter +block-citations+
  '((:static-expression-definition "static-expression"
     "A static expression is an XPath expression whose value must be computed during static analysis of the stylesheet."
     "with-static-expression, 3 call sites (src/xslt/static-exclusion.lisp)")
    (:static-expression-contexts "static-expression"
     "In [xsl:]use-when attributes"
     "use-when-false-p (src/xslt/static-exclusion.lisp)")
    (:general-rule "additional-static-context"
     "If these functions are called within a static expression, the results will reflect the capabilities and configuration of the processor used to perform static analysis, while if they are called elsewhere, the results should reflect the capabilities and configuration of the processor used to perform dynamic evaluation, which might give a different result."
     "dynamic-evaluation-available-p (src/fn/context.lisp)")
    (:implementation-defined "evaluation-as-optional-feature"
     "it is implementation-defined how the processor allows users to disable dynamic evaluation and it is implementation-defined whether the mechanism is static or dynamic"
     "*dynamic-evaluation-enabled* (src/xslt/package.lisp)")
    (:recommended-idiom "evaluation-as-optional-feature"
     "the recommended approach for stylesheet authors to write code that works whether or not xsl:evaluate is enabled is to use an xsl:fallback child instruction"
     "exec-evaluate's fallback arm (src/xslt/instructions.lisp)")
    (:enabled-answers "dynamic-evaluation-feature"
     "A processor that conforms with the feature must return the value true in response to the function call element-available('xsl:evaluate')"
     "fn:element-available (src/fn/context.lisp) — the ENABLED half of the same predicate"))
  "(id block-anchor verbatim-quote implementing-site). Quotes from the
   surrounding sections rather than from the six numbered rules.")

(defparameter +findings+
  '((:two-regimes :sharpens "evaluation-as-optional-feature"
     "it is implementation-defined whether the mechanism is static or dynamic"
     "§10.4.4 states TWO rule lists, not one, and they differ on exactly
      the cells this guard measures. WHICH LIST APPLIES is decided by
      the sentence quoted: a processor that can settle availability
      during static analysis is `statically disabled', one that cannot
      is `dynamically disabled'. This engine is the second — the switch
      is a run-time binding and TRANSFORM-PREPARED can run one compiled
      stylesheet under either setting. Reading either list alone gives
      a self-consistent and wrong answer, and the four-rule list is the
      one whose answers this engine gave by accident.")

    (:four-answers :sharpens "dynamic-evaluation-feature"
     "A processor that conforms with the feature must return the value true in response to the function call element-available('xsl:evaluate')"
     "§27.6 states the ENABLED answers and §10.4.4 the disabled ones, so
      element-available('xsl:evaluate') is a FOUR-answer question:
      {static, run time} x {enabled, disabled}. Only one of the four is
      the one anybody measures — run time, disabled — and it is the one
      a missing entry in +XSLT-INSTRUCTION-NAMES+ happens to answer
      correctly. The rule that catches the other three lives in a
      DIFFERENT SECTION from the rule that was being read.")

    (:general-rule-predicts-the-special :confirms "additional-static-context"
     "the results should reflect the capabilities and configuration of the processor used to perform dynamic evaluation"
     "Independent evidence that §5.3.2's general note is the real rule
      and §10.4.4's six bullets are an instance of it: implementing the
      GENERAL statement — one flag bound at the three §9.7 sites, one
      predicate both functions ask — produced all four §10.4.4 answers
      with no per-rule code, and the four cells that were wrong went
      green together. Six rules implemented six ways would have been six
      chances to get one wrong.")

    (:rule-lists-are-ul-children :artefact "evaluation-as-optional-feature"
     "If the feature is statically disabled, then:"
     "A property of the published document, not of XSLT: the two rule
      lists are the section's only two <ul> CHILDREN. The section holds
      a third <ul>, inside the trailing div.note, and a //ul selector
      picks it up as a phantom third regime. Taking them by position
      among the children — and copying the introducing <p> as the
      label — is what makes the count 4 and 6 rather than 4, 6 and 2.")

    (:regime-is-undeclarable :gap "evaluation-as-optional-feature"
     "the recommended approach for stylesheet authors to write code that works whether or not xsl:evaluate is enabled is to use an xsl:fallback child instruction"
     "An implementer must settle what the REC's checklist does not
      cover: nothing requires a processor to SAY which regime it is in,
      and the two regimes answer the same stylesheet differently. The
      only probe that separates them is element-available in a static
      expression — false under one regime, true under the other — and a
      stylesheet that asks it has already committed to a branch it
      cannot verify. Which is precisely why the REC recommends the
      fallback instead: the fallback route is correct under BOTH
      regimes and needs no probe at all.")

    (:static-params-lack-namespaces :gap "static-expression"
     "In the select attribute of static variable declarations"
     "Found by this arc, FIXED 2026-08-30 in the follow-up — a defect in
      the third of §9.7's three static-expression contexts.
      STATIC-PARAMETER-BINDINGS was the only one of the three not
      evaluated inside WITH-STATIC-NAMESPACES, so a prefix declared on
      the stylesheet element, or on the xsl:param itself, was
      unresolvable in a static param's select alone. Isolated with one
      expression that needs the static namespace context and nothing
      else — namespace-uri-from-QName(xs:QName('my:x')).

      The gap this leaves OPEN is not the code, it is the shape of the
      checking: §9.7 gives the three contexts ONE static context, and
      an implementation can satisfy each of them separately while they
      disagree. tools/static-expression-guard.lisp now asserts the row
      rather than the cell. Kept here as a :GAP because that is what
      the specification leaves to the implementer — the document states
      the shared context and never says to verify the sharing."))
  "(id kind anchor quote prose). The RETURN LEG: facts about the
   specification that this build produced, which would otherwise be
   lost to a commit message.

   Each names an anchor the artefact carries and quotes the sentence it
   answers, and CHECK asserts both — a finding whose anchor is not in
   the artefact is a remark, and a finding whose quote is not the
   REC's is a paraphrase. Four kinds: :confirms (independent evidence
   for a stated rule), :sharpens (the rule is more precise, or better
   placed, than first read), :gap (an implementer must settle what the
   checklist does not cover), :artefact (a property of the published
   document, not of the language).")

;;; ---------------------------------------------------------------
;;; DOCSTRING ECHOES. A quote in a docstring that nothing checks is
;;; exactly what this pipeline exists to replace, so the few phrases
;;; the engine's own comments repeat are named here and asserted to be
;;; in BOTH the source file and the specification artefact. The phrases
;;; are short on purpose: a long one is a transcription, and a
;;; transcription is what we are trying not to have.
(defparameter +docstring-echoes+
  '(("src/fn/context.lisp"
     "the capabilities and configuration of the processor")
    ("src/xslt/instructions.lisp"
     "If an xsl:evaluate instruction has an xsl:fallback child, fallback processing takes place")
    ("src/xslt/instructions.lisp"
     "the recommended approach for stylesheet authors to write code that works whether or not xsl:evaluate is enabled")
    ("src/xslt/instructions.lisp"
     "may be caught using xsl:try and xsl:catch")
    ("src/xslt/compiler.lisp"
     "If an xsl:evaluate instruction has an xsl:fallback child,")
    ("src/xslt/static-exclusion.lisp"
     "A static expression is an XPath expression whose value must be computed during static analysis of the stylesheet."))
  "(source-file phrase). Both directions: the phrase must be in the
   file AND in the artefact.")

(defun file-text (relative)
  (with-open-file (in (repo relative) :external-format :utf-8)
    (let ((s (make-string (file-length in))))
      (subseq s 0 (read-sequence s in)))))

;;; ---------------------------------------------------------------
;;; The behavioural cells.

(defun sheet (body)
  (format nil "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" ~
               version=\"3.0\"><xsl:template match=\"/\"><o>~a</o></xsl:template>~
               </xsl:stylesheet>" body))

(defun run (body &key enable)
  "Transform with the feature DISABLED unless ENABLE. Errors come back
   as a second value rather than unwinding, so a cell that raises is a
   measurement like any other."
  (handler-case
      (let ((xslt:*dynamic-evaluation-enabled* enable))
        (values (xslt:transform-string (sheet body) "<d/>") nil))
    (error (c) (values nil (princ-to-string c)))))

(defun cells ()
  "The eleven cells, as (label predicate-result detail). Eleven and not
   six: each of §10.4.4's rules that mentions a static expression is
   TWO cells (static and elsewhere), §27.6's enabled answers are two
   more, and the two `nothing should change' cells — that XTDE3175
   stays catchable, and that merely CONTAINING an xsl:evaluate is not a
   static error — guard the fixes against trading one defect for
   another.

   The ENABLED cells are not decoration. Before 2026-08-29 cells 1 and
   8 were the same expression under opposite configurations and gave
   the same answer, `false' — right once, wrong once, and the right one
   was the one anybody would have measured."
  (let ((out '()))
    (flet ((cell (label body expected &key enable (test #'search))
             (multiple-value-bind (got e) (run body :enable enable)
               (let ((text (or got (format nil "ERROR: ~a" e))))
                 (push (list label (and (funcall test expected text) t) text)
                       out)))))
      (cell "1  element-available, run time, disabled"
            "<xsl:value-of select=\"element-available('xsl:evaluate')\"/>"
            "<o>false</o>")
      (cell "2  element-available, use-when, disabled"
            (format nil "<a xsl:use-when=\"element-available('xsl:evaluate')\">T</a>~
                         <b xsl:use-when=\"not(element-available('xsl:evaluate'))\">F</b>")
            "<o><a>T</a></o>")
      (cell "3  system-property, use-when, disabled"
            (format nil "<a xsl:use-when=\"system-property('xsl:supports-dynamic-evaluation')='yes'\">Y</a>~
                         <b xsl:use-when=\"system-property('xsl:supports-dynamic-evaluation')='no'\">N</b>")
            "<o><a>Y</a></o>")
      (cell "4  system-property, run time, disabled"
            "<xsl:value-of select=\"system-property('xsl:supports-dynamic-evaluation')\"/>"
            "<o>no</o>")
      (cell "5  xsl:evaluate with xsl:fallback, disabled"
            "<xsl:evaluate xpath=\"'2+3'\"><xsl:fallback><f/></xsl:fallback></xsl:evaluate>"
            "<o><f/></o>")
      (cell "6  xsl:evaluate without fallback, disabled"
            "<xsl:evaluate xpath=\"'2+3'\"/>"
            "XTDE3175")
      (cell "7  XTDE3175 through xsl:try/xsl:catch"
            ;; err declared where it is read, so <c> copies no namespace: a
            ;; stylesheet's XPath has no err it does not declare (internal record of 2026-12-07,
            ;; decision of 2026-12-06)
            (format nil "<xsl:try><xsl:evaluate xpath=\"'2+3'\"/>~
                         <xsl:catch><c><xsl:value-of xmlns:err=\"http://www.w3.org/2005/xqt-errors\" select=\"$err:code\"/></c>~
                         </xsl:catch></xsl:try>")
            "<c>err:XTDE3175</c>")
      (cell "8  element-available, run time, ENABLED"
            "<xsl:value-of select=\"element-available('xsl:evaluate')\"/>"
            "<o>true</o>" :enable t)
      (cell "9  system-property, run time, ENABLED"
            "<xsl:value-of select=\"system-property('xsl:supports-dynamic-evaluation')\"/>"
            "<o>yes</o>" :enable t)
      (cell "10 xsl:evaluate with fallback, ENABLED (fallback NOT taken)"
            "<xsl:evaluate xpath=\"'2+3'\"><xsl:fallback><f/></xsl:fallback></xsl:evaluate>"
            "<o>5</o>" :enable t)
      (cell "11 an unevaluated xsl:evaluate is not a static error"
            "<xsl:if test=\"false()\"><xsl:evaluate xpath=\"'2+3'\"/></xsl:if><ok/>"
            "<o><ok/></o>")
      ;; An EMPTY xsl:fallback is still an xsl:fallback CHILD, so the
      ;; rule fires and produces nothing — it is not the `absence of an
      ;; xsl:fallback child' the error is for. The first cut of this
      ;; fix got it wrong in the invisible direction: an empty fallback
      ;; compiled to NIL, indistinguishable from no fallback at all,
      ;; and the stylesheet got XTDE3175 for a child it had plainly
      ;; written. Nothing in cells 5 and 6 could see the difference.
      (cell "12 an EMPTY xsl:fallback is still fallback processing"
            "<ok/><xsl:evaluate xpath=\"'2+3'\"><xsl:fallback/></xsl:evaluate>"
            "<o><ok/></o>"))
    (nreverse out)))

;;; ---------------------------------------------------------------

(defun check (&key verbose)
  (let ((pass 0) (fail 0))
    (flet ((is (label ok &optional detail)
             (if ok (incf pass)
                 (progn (incf fail)
                        (format t "~&  DYNEVAL ~A failed~@[: ~A~]~%"
                                label detail)))))
      (handler-case (open-artefact)
        (error (c)
          (format t "~&  DYNEVAL artefact ~A unreadable: ~A~%" *artefact* c)
          (format t "~&dynamic-evaluation-guard: 0 pass, 1 fail~%")
          (return-from check (values 0 1))))

      ;; ---- the artefact is the document we think it is ----
      (is "artefact names the REC"
          (string= "XSLT 3.0" (xq "string(/dynamic-evaluation/@spec)")))
      (is "two regimes, 4 rules and 6"
          (string= "4 6" (xq "string-join(//regime/@rules,' ')"))
          (xq "string-join(//regime/@rules,' ')"))
      (is "the regimes are the REC's own two"
          (and (search "statically disabled" (xq "string(//regime[@n='1']/@intro)"))
               (search "dynamically disabled" (xq "string(//regime[@n='2']/@intro)")))
          (xq "string-join(//regime/@intro,' | ')"))

      ;; ---- every inlined quote is the specification's ----
      (let ((corpus (artefact-text)))
        (dolist (c +citations+)
          (destructuring-bind (id regime n quote site) c
            (declare (ignore site))
            (let ((rule (xq (format nil "string(//regime[@n='~D']/rule[@n='~D']/text)"
                                    regime n))))
              (is (format nil "~A quotes regime ~D rule ~D" id regime n)
                  (and (plusp (length rule)) (contains rule quote))
                  (format nil "~S not in ~S" quote rule)))))
        (dolist (c +block-citations+)
          (destructuring-bind (id anchor quote site) c
            (declare (ignore site))
            (let ((block-text (xq (format nil "string-join(//block[@anchor='~A']/p,' ')"
                                          anchor))))
              (is (format nil "~A quotes ~A" id anchor)
                  (and (plusp (length block-text)) (contains block-text quote))
                  (format nil "~S not in block ~A" quote anchor)))))
        (is "the artefact corpus is non-trivial" (> (length corpus) 5000)
            (format nil "~D chars" (length corpus)))

        ;; ---- docstring echoes: in the source AND in the spec ----
        (dolist (e +docstring-echoes+)
          (destructuring-bind (file phrase) e
            (let ((source (handler-case (file-text file) (error () ""))))
              (is (format nil "echo in ~A: ~A…" file (subseq phrase 0 (min 34 (length phrase))))
                  (and (contains source phrase) (contains corpus phrase))
                  (format nil "in-source ~A, in-spec ~A"
                          (contains source phrase) (contains corpus phrase))))))

        ;; ---- the return leg: what the build taught, anchored ----
        ;;
        ;; A finding with nowhere to sit is a remark, so each is
        ;; checked twice: its anchor must be a block the artefact
        ;; carries, and its quote must be that block's text. Both, or
        ;; the finding is about a specification other than this one.
        (dolist (f +findings+)
          (destructuring-bind (id kind anchor quote prose) f
            (declare (ignore prose))
            (let ((block-text (xq (format nil "string-join(//block[@anchor='~A']/p,' ')"
                                          anchor))))
              (is (format nil "finding ~A (~A) is anchored in ~A" id kind anchor)
                  (and (plusp (length block-text)) (contains block-text quote))
                  (if (zerop (length block-text))
                      (format nil "no block ~A in the artefact" anchor)
                      (format nil "~S not in block ~A" quote anchor)))))))

      ;; ---- the anchor graph closes, both ways ----
      ;;
      ;; Every outbound edge the extraction recorded must appear as an
      ;; inbound edge from the same section, or the graph is a claim
      ;; rather than a measurement. The REC's links are one-way; the
      ;; reverse edge is SYNTHESISED, and a synthesised edge nobody
      ;; checks is where a quiet extraction bug lives.
      (let* ((pairs (split-on #\Newline
                              ;; The separator is passed as a CHARACTER,
                              ;; not as `&#10;': that is an XML entity
                              ;; reference and XPath does not interpret
                              ;; one inside a string literal — it would
                              ;; be five literal characters and the
                              ;; split would find one giant `pair'.
                              (xq (format nil "string-join(for $r in //references/ref[@annotated='yes']
                                     return concat($r/ancestor::*[@section][1]/@section,
                                                   '|', $r/@target), '~C')"
                                          #\Newline))))
             (broken 0) (checked 0))
        (dolist (p pairs)
          (let ((bar (position #\| p)))
            (when bar
              (incf checked)
              (let* ((from (subseq p 0 bar))
                     (to (subseq p (1+ bar)))
                     (found (xq-number
                             (format nil
                                     "count(//anchor[@id='~A']/referenced-by[@section='~A'])"
                                     to from))))
                (unless (and found (plusp found))
                  (incf broken)
                  (when verbose
                    (format t "~&    no inbound edge ~A -> ~A~%" from to)))))))
        (is "anchor graph closes (outbound edges have inbound twins)"
            (and (plusp checked) (zerop broken))
            (format nil "~D edges checked, ~D unclosed" checked broken)))

      ;; ---- ENUMERATE BEFORE QUANTIFYING ----
      ;;
      ;; `no other system property has a static/dynamic split' is a
      ;; claim about the whole REC, so it is checked against the whole
      ;; REC. If a later edition adds one, these numbers move and this
      ;; guard says so — which is the difference between a measurement
      ;; and a recollection.
      (let ((in-code (xq-number "number(//mentions/@in-code)"))
            (in-examples (xq-number "number(//mentions/@in-examples)"))
            (in-document (xq-number "number(//mentions/@in-document)"))
            (split (xq-number "count(//mention[@static-expression='yes'])"))
            (split-sections (xq "string-join(distinct-values(
                                   //mention[@static-expression='yes']/@section),' ')")))
        (is "every call in the REC is accounted for"
            (= in-document (+ in-code in-examples 2))
            (format nil "~A in document, ~A in code, ~A in examples, 2 signatures"
                    in-document in-code in-examples))
        (is "exactly two mentions carry a static/dynamic split"
            (eql 2 split)
            (format nil "~A" split))
        (is "both splits are in 10.4.4 — no other property has one"
            (string= "evaluation-as-optional-feature" split-sections)
            split-sections))

      ;; ---- the engine ----
      (dolist (c (cells))
        (destructuring-bind (label ok detail) c
          (is label ok (and (not ok) detail))
          (when (and verbose ok)
            (format t "~&    ok ~A~%" label)))))
    (format t "~&dynamic-evaluation-guard: ~D pass, ~D fail~%" pass fail)
    (values pass fail)))
