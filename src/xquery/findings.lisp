;;;; src/xquery/findings.lisp — what building against the specification
;;;; established about the specification.
;;;;
;;;; THE OTHER DIRECTION. The rest of this pipeline runs spec → code:
;;;; the REC's markup becomes a recogniser. Building it also runs code →
;;;; spec, and that direction produces facts of its own — places the
;;;; document's own checklist does not reach, places where reading the
;;;; implementation back against the prose found a better anchor, and
;;;; defects in the document as published. Those facts are worth as much
;;;; as the parser and they are ordinarily lost: they live in a commit
;;;; message, or in someone's head.
;;;;
;;;; So each one is ANCHORED. A finding names a spec anchor, and where
;;;; it responds to a particular sentence it quotes that sentence
;;;; verbatim — checked, as notes.lisp's quotes are, against the prose
;;;; tools/xquery-grammar.xsl copied out of the REC. A finding whose
;;;; anchor is not in the artefact will not load: it has nowhere to sit,
;;;; and a finding with nowhere to sit is a remark.
;;;;
;;;; That is what makes tools/xquery-annotate.lisp possible — one
;;;; document, per anchor, showing what the specification says, what
;;;; this implementation decided, and what the implementation
;;;; established. Read next to the source, not in a changelog.
;;;;
;;;; FOUR KINDS, and the distinction is the useful part:
;;;;
;;;;   :confirms   building it produced independent evidence FOR a rule
;;;;               the REC states — the reachability graph restating
;;;;               gn:comments, say. Cheap to get and easy to overlook,
;;;;               and it is what tells you the extraction is faithful.
;;;;   :sharpens   the stated rule turned out to be more precise, or
;;;;               better placed, than the first reading of it. These
;;;;               are the ones that MOVE code.
;;;;   :gap        an implementer must decide something the document's
;;;;               own checklist does not cover. The seven grammar notes
;;;;               are a complete list of what XQuery cannot say
;;;;               context-freely; they are NOT a complete list of what
;;;;               an implementation must settle.
;;;;   :artefact   a property of the published document rather than of
;;;;               the language. Silent, mechanical, and invisible to
;;;;               anyone reading the spec rather than parsing it.

(in-package #:cl-xml-vocabularies/xquery)

(defparameter +finding-kinds+ '(:confirms :sharpens :gap :artefact))

(defvar *findings* '()
  "Newest first. Each is a plist; see DEFINE-FINDING.")

(defmacro define-finding (name &key anchor kind status spec-says finding
                                    evidence consequence)
  `(progn
     (assert (member ,kind +finding-kinds+) ()
             "finding ~S has kind ~S, which is not one of ~S" ,name ,kind +finding-kinds+)
     ;; A finding must have somewhere in the specification to sit.
     (assert (gethash ,anchor *grammar-prose*) ()
             "finding ~S is anchored at ~S, which the artefact does not carry"
             ,name ,anchor)
     (setf *findings*
           (cons (list :name ,name :anchor ,anchor :kind ,kind :status ,status
                       :spec-says ,spec-says :finding ,finding
                       :evidence ,evidence :consequence ,consequence)
                 (remove ,name *findings* :key (lambda (f) (getf f :name)) :test #'string=)))
     ,name))

;;; ===============================================================
;;; A.1.1 Notation — the one that cost the most
;;; ===============================================================

(define-finding "alternation-is-unordered"
  :anchor "EBNFNotation" :kind :gap :status :carried
  :spec-says "A | B matches A or B but not both."
  :finding
  "The seven named grammar notes are a complete account of what XQuery
   cannot say context-freely. They are NOT an account of what an
   implementation must settle, and this is the gap: nothing in them
   mentions that `|' is unordered, because from the REC's point of view
   there is nothing to mention. A.1.1 defines the notation once, in
   prose, outside the checklist — and an implementation built on a
   formalism with ORDERED choice silently reads every alternation in the
   grammar as first-wins."
  :evidence
  "[218] NumericLiteral ::= IntegerLiteral | DecimalLiteral |
   DoubleLiteral, read first-wins, parses `2.5' as `2' and then fails at
   the dot; `1e2' fails the same way. Measured 2026-08-29. No note
   governs [218] — it carries none at all."
  :consequence
  "MATCH-TERM takes the LONGEST match at every alternation, in one
   place, uniformly. That is the notation applied rather than a
   heuristic added. It is also what made the xgc:leading-lone-slash
   override inert, since [108]'s alternatives no longer depend on their
   order — see that note.")

(define-finding "difference-has-two-shapes"
  :anchor "EBNFNotation" :kind :sharpens :status :resolved
  :spec-says "A - B matches any string that matches A but does not match B."
  :finding
  "The definition is exact but says nothing about how to RECOGNISE such
   a string, and the two ways the REC actually uses the operator want
   different treatments. Enumerated over all 239 productions there are
   exactly ten uses in two shapes: five `Char - [charclass]' and five
   `Char* - (Char* S Char*)'."
  :evidence
  "The span shape is where a greedy reading is simply wrong — `Char*'
   swallows the terminator S, so the naive translation of [106]
   PragmaContents never terminates its match correctly."
  :consequence
  "EXPAND-DIFF recognises the two shapes and REFUSES a third rather than
   approximating it. Ten uses, both shapes handled, nothing guessed.")

;;; ===============================================================
;;; A.2.2 Terminal Delimitation — the better anchor
;;; ===============================================================

(define-finding "boundary-rule-is-stated-not-guessed"
  :anchor "id-terminal-delimitation" :kind :sharpens :status :resolved
  :spec-says "One or more symbol separators are required between two consecutive terminal symbols T and U (where T precedes U) when any of the following is true: T and U are both non-delimiting terminal symbols."
  :finding
  "A scannerless recogniser needs a rule stopping the terminal \"for\"
   from matching inside `format'. It was first written as a guess — `a
   terminal ending in a letter may not be followed by a name character'
   — and cited A.2.4.1, which only ILLUSTRATES the problem with `foo-
   foo results in a syntax error'. A.2.2 STATES the rule, over two
   lists the REC publishes in full: 54 delimiting and 134
   non-delimiting terminal symbols. The implementation found the anchor;
   reading the anchor then improved the implementation."
  :evidence
  "DELIMITATION-COMPARISON over every literal in the grammar: 188 agree,
   4 disagree — \"Q\", \"amp\", \"apos\", \"quot\".

   And A.2.4.1's illustration does not even exercise the rule. `foo-
   foo results in a syntax error' is true here, but it is true because
   NCName's maximal munch takes `foo-' — with the boundary rule or
   without it. Emptying A.2.2's non-delimiting list changes nothing
   about that example. What it does change: `x instanceof item()' and
   `1 to2' both start PARSING, which is A.2.2 clause 1 (two adjacent
   non-delimiting terminals) and clause 3 (a numeric literal abutting
   one). Those four cases are now in NOTE-SELF-TEST; the A.2.4.1 pair
   is kept, attributed where it belongs."
  :consequence
  "KEYWORD-BOUNDARY-OK-P now reads off the copied non-delimiting list.
   Both lists are extracted by the same stylesheet that extracts the
   productions, so neither is transcribed. Unlike the
   xgc:leading-lone-slash override, this rule is NOT inert — removing
   it admits `x instanceof item()'. The difference was established the
   same way in both cases: by taking the mechanism away and looking.")

(define-finding "a22-scopes-itself-and-the-scope-explains-the-residue"
  :anchor "id-terminal-delimitation" :kind :confirms :status :resolved
  :spec-says "Terminal symbols that are not used exclusively in /* ws: explicit */ productions are of two kinds: delimiting and non-delimiting."
  :finding
  "All four disagreements above are literals used ONLY inside
   ws:explicit productions, which this sentence puts outside both lists.
   The residue is not a defect in either rule; it is the scope the REC
   declares for its own."
  :evidence
  "EXPLAIN-DELIMITATION-DISAGREEMENTS: \"Q\" only in BracedURILiteral;
   \"amp\", \"apos\", \"quot\" only in PredefinedEntityRef — all marked. 0
   unexplained. The control is \"lt\" and \"gt\", which occur in BOTH
   ValueComp (unmarked) and PredefinedEntityRef (marked), are therefore
   not exclusive, ARE in A.2.2's list, and duly agree."
  :consequence
  "Checked on every run rather than asserted once. A scoping sentence
   that accounts for 4 of 4 residuals is a stronger reading of the
   section than the rule alone.")

(define-finding "xml-version-lexicality-is-stated-here-too"
  :anchor "id-terminal-delimitation" :kind :confirms :status :resolved
  :spec-says "they are not mentioned in the grammar, and may occur between any two terminal symbols mentioned in the grammar, except where that is forbidden by the /* ws: explicit */ annotation in the EBNF, or by the /* xgc: xml-version */ annotation."
  :finding
  "That a production carrying xgc:xml-version is lexical was found the
   hard way — by a failure — and then found again, stated in prose, in a
   section that had not been read. A.2.2 names BOTH annotations as
   forbidding separators, in one sentence, which is the whole of the
   rule PRODUCTION-LEXICAL-P implements."
  :evidence
  "Without the second clause, entering [236] S skips the very whitespace
   S exists to match, [143] DirAttributeList matches nothing, and
   `<p a=\"1\">text</p>' fails at the space. Falsified by reverting it."
  :consequence
  "The case for annotating a specification where it is read — but see
   `follow-the-anchor-graph-backwards\', which corrects the reason. The
   sentence was not hard to FIND. It was one link away, and the link was
   in the document.")

;;; ===============================================================
;;; A.1.3 Grammar Notes — the correction
;;; ===============================================================

(define-finding "follow-the-anchor-graph-backwards"
  :anchor "notes-on-parsing" :kind :sharpens :status :resolved
  :finding
  "This build first recorded that the sentence answering the
   xgc:xml-version failure `was three sections away from the note that
   raised it, and nothing connected them\'. THE SECOND HALF WAS WRONG,
   and the mistake is worth more than the finding it corrects.

   The REC's prose carries its cross-references as MARKUP, exactly as
   the scrap tables do. A.2.2 links to #ws-explicit twice and to
   #parse-note-xml-version on the very sentence in question. The
   document connected them perfectly well. What lost the connection was
   THIS PIPELINE: prose blocks were extracted with normalize-space(),
   which keeps every word and discards every link.

   The premise that made the grammar extraction cheap — the reference
   graph is markup, not something to parse out of strings — was applied
   to right-hand sides and not to prose, in the same stylesheet, by the
   same author, on the same afternoon."
  :evidence
  "Inbound references, now extracted: xgc:xml-version is referenced from
   A.2.1 Terminal Symbols SIX times and from A.2.2 once; ws:explicit
   from A.2.1 seven times and A.2.2 twice, 45 inbound in all. Read
   backwards from either note, A.2.1 and A.2.2 are the top of the list
   and are one hop away. Reading A.2.1 on the strength of that then
   turned up a third confirmation: `The following symbols are used only
   in the definition of terminal symbols; they are not terminal symbols
   in the grammar of A.1 EBNF\' — which is the reachability result of
   `the-graph-restates-gn-comments\', stated in prose.

   The question was David's: does A.2.2 reference its origin by anchor?
   It does, and asking cost one query where the assertion had cost an
   afternoon."
  :consequence
  "REGISTER-ANCHOR-GRAPH carries, for every annotated anchor, the
   sections that reference it with counts. READING-LIST-FOR turns a
   grammar note into the list of sections to read before writing code
   against it. The annotated document shows it.

   The generalisable rule for a spec-to-code pipeline: extract the
   PROSE GRAPH as well as the grammar graph. A specification's
   cross-references are its own account of which of its parts bear on
   which, and dropping them to plain text discards the most useful
   index the document has — while leaving prose that still reads
   perfectly, so nothing looks lost.")

;;; ===============================================================
;;; A.1 EBNF — the document as published
;;; ===============================================================

(define-finding "production-numbers-carry-nbsp"
  :anchor "id-grammar" :kind :artefact :status :resolved
  :finding
  "Every production number is `[N]' followed by U+00A0 NO-BREAK SPACE.
   normalize-space() collapses only #x20/#x9/#xD/#xA, so
   `matches(normalize-space(td[1]), \"^\\[\\d+\\]$\")' is false on all 239
   rows — a total failure that reports as a grammar problem rather than
   as an encoding one."
  :evidence
  "Caught only because the probe PRINTED the values that failed to
   match. A count would have said 0 of 239 and explained nothing."
  :consequence
  "tools/xquery-grammar.xsl translates U+00A0 before matching, and says
   why in a comment sized to the time it costs to rediscover.")

(define-finding "anchors-do-not-contain-what-they-name"
  :anchor "id-grammar" :kind :artefact :status :carried
  :finding
  "An anchor in this document is usually an empty <a id=\"\"/> marker
   standing BESIDE the thing it names, not an element containing it. In
   the raw W3C source 1281 of 1522 ids are that shape;
   specs/to-semantic-xhtml.xsl raises 235 of them to <section id=\"...\">,
   which is why appendix sections can be extracted with a plain
   //*[@id=$a] while every other anchor class in this pipeline needs a
   shape-specific route - sibling <td> cells,
   ancestor::div[@class='constraint'], ../following-sibling::dd.

   The question David put to it: is there a general rule for raising the
   rest? tools/spec-anchor-classify.lisp answers it across all nine
   tracked specs, and the answer is NO - but the failure is
   classifiable, which is more useful than a rule would have been."
  :evidence
  "7,876 ids over nine specs: 3,308 already addressable, 1,369 raisable
   (their nearest block is theirs alone), 681 needing a bespoke wrapper
   (a <dt>+<dd> entry is a real unit with no element of its own), 2,518
   with no container at all (the unit is a sentence in running prose).

   THE COUNTEREXAMPLE IS IN THIS REPO, and it is the biggest category.
   `a in td' - the grammar scrap rows - is RAISABLE in xquery-rec31 (563
   rows, one per tbody) and xpath-rec31 (286, one per tbody), and NOT
   raisable in xslt-rec30 (24 ids, up to 5 sharing a tbody) or
   xslt-rec20 (8 ids, all 8 in one tbody). A rule of the form `move a
   scrap anchor onto its tbody' is exactly right for the two grammar
   specs and silently collides on the two XSLT ones. Only 2 of some 20
   categories disagree between documents, and this is one of them."
  :consequence
  "Carried, not resolved. The classifier IS the deliverable: it says per
   category and per document whether the move is safe, so bespoke work
   is bounded and its exceptions are named rather than discovered by a
   duplicate-id failure. The test that decides it is not `does this
   anchor have a block ancestor' - everything does - but whether that
   block is the anchor's alone.")

(define-finding "ten-references-are-not-markup"
  :anchor "id-grammar" :kind :artefact :status :carried
  :finding
  "The premise that made this pipeline cheap — every nonterminal
   reference in a right-hand side is already an <a href> — is very
   nearly true and not true. 469 of 479 are markup; ten are bare text."
  :evidence
  "All ten are `Char', all in the SUBTRAHEND of a difference, in five
   productions (PragmaContents, DirPIContents, CDataSectionContents,
   StringConstructorChars, CommentContents). [106] links the first
   `Char' of `(Char* - (Char* '#)' Char*))' and leaves the other two
   plain."
  :consequence
  "The tokenizer refuses what it has not been shown, so it stopped
   rather than guessing; bare names are read as references and
   VERIFY-UNLINKED checks each denotes a real production before the term
   is trusted. Carried, not resolved: the next spec extracted should
   expect the same and measure it rather than assume either way.")

;;; ===============================================================
;;; the notes themselves
;;; ===============================================================

(define-finding "the-graph-restates-gn-comments"
  :anchor "parse-note-comments" :kind :confirms :status :resolved
  :spec-says "the Comment symbol does not explicitly appear on the right-hand side of the grammar (except in its own production)"
  :finding
  "Reachability over the extracted grammar says the same thing without
   being told: of 239 productions, exactly two are unreachable from [1]
   Module, and they are Comment and CommentContents."
  :evidence
  "tools/xquery-grammar.lisp REPORT, :goal \"Module\". The number is 2,
   and the two are named."
  :consequence
  "A cheap, independent check that the extraction is faithful — if the
   stylesheet had dropped references, this count would not be 2. Worth
   more as a check on the pipeline than as a fact about XQuery.")

(define-finding "ws-explicit-governs-inside-not-in-front"
  :anchor "ws-explicit" :kind :sharpens :status :resolved
  :spec-says "In productions with the /* ws: explicit */ annotation, A.2.4.1 Default Whitespace Handling does not apply."
  :finding
  "Read as `no whitespace anywhere near this production', which is the
   natural reading, the rule is wrong: the gap in FRONT of a marked
   production's first terminal is still a gap between two terminals, and
   A.2.4.1 allows it. The annotation governs the inside."
  :evidence
  "Two failures that looked unrelated turned out to be one: `xquery
   version \"3.1\"' and `return <n/>' both fail at the space, because
   StringLiteral and DirElemConstructor are both marked."
  :consequence
  "MATCH-PRODUCTION skips on entry unless already inside a marked
   production. A.2.2 states the same boundary from the other side, by
   scoping its terminal classes to symbols not used EXCLUSIVELY in
   marked productions.")

(define-finding "a-note-can-need-no-code"
  :anchor "parse-note-leading-lone-slash" :kind :sharpens :status :resolved
  :spec-says "If the token immediately following a slash can form the start of a RelativePathExpr, then the slash must be the beginning of a PathExpr, not the entirety of it."
  :finding
  "This note was implemented with an override reordering [108]'s
   alternatives. Once alternation became unordered — for the unrelated
   reason in `alternation-is-unordered' — the override did nothing. A
   correct no-op and a dead branch are indistinguishable from a green
   test, so it was deleted rather than kept."
  :evidence
  "With the override removed, `//a/b', `/a' and `(/) * 5' all still
   parse and `/ * 5' still fails, exactly as the note requires."
  :consequence
  "The note's implementation is now the general rule plus the greedy `?'
   the generated term already has. Its examples stay in NOTE-SELF-TEST
   so that the day alternation stops being unordered, the note goes red
   rather than quiet.")

(define-finding "the-notes-map-where-a-generated-parser-breaks"
  :anchor "notes-on-parsing" :kind :confirms :status :carried
  :finding
  "Taken as a whole, the seven notes turned out to be an accurate map of
   where a mechanically generated recogniser fails. Every failure in
   this build landed on a production the REC had already named, and
   twice the note stated the fix before the diagnosis reached it."
  :evidence
  "xgc:xml-version answered the DirAttributeList failure; ws:explicit
   answered the lexical-entry failure; gn:parens and
   xgc:occurrence-indicators needed no code because the notes describe
   what the generated term already does. The exception is the one
   recorded at A.1.1, which is not about XQuery at all."
  :consequence
  "The generalisable claim for the spec-to-code pipeline: a
   specification that enumerates its own non-context-free content is
   telling you where your generator will break, and the enumeration is
   worth reading as a work list before writing any of it.")

;;; ===============================================================
;;; the audit
;;; ===============================================================

(defun check-findings ()
  "Every quoted sentence must be the specification's. Same guard as
   notes.lisp, same falsification: change the quote and this fails,
   change the artefact and this fails."
  (let ((bad '()))
    (dolist (f *findings*)
      (let ((block (gethash (getf f :anchor) *grammar-prose*))
            (says (getf f :spec-says)))
        (cond ((null block) (push (list (getf f :name) :anchor-not-in-artefact) bad))
              ((and says (not (search says (cdr block))))
               (push (list (getf f :name) :quote-not-found-at (getf f :anchor)) bad)))))
    bad))

(defun findings-by-anchor (anchor)
  (remove anchor *findings* :key (lambda (f) (getf f :anchor))
                            :test (lambda (a b) (not (equal a b)))))

(defun findings-summary ()
  (loop for kind in +finding-kinds+
        collect (cons kind (count kind *findings* :key (lambda (f) (getf f :kind))))))
