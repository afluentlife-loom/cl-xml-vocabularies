;;;; tools/spec-corpus.lisp — the W3C reference corpus as a gate suite.
;;;;
;;;; WHAT THIS GATES. specs/to-semantic-xhtml.xsl raises the W3C spec
;;;; generator's presentational div soup to HTML5 sectioning and
;;;; normalises the function-signature surface across three spec
;;;; generations. That stylesheet is CODE, its outputs are build
;;;; artifacts, and until 2026-08-29 neither was tracked. This suite
;;;; regenerates every document in *SPECS* THROUGH THIS ENGINE and
;;;; asserts that the transform loses nothing.
;;;;
;;;; WHAT THE TENTH DOCUMENT BOUGHT. Nine of the ten come from the
;;;; XSL-family generator; SPARQL 1.1 Query (added 2026-08-30) comes
;;;; from the xmlspec branch, and was acquired to find out where a
;;;; document the stylesheet was not written against would disagree.
;;;; It disagreed in exactly one place, and the place was real: the
;;;; heading-anchor CARRIER. The XSL family always spells it as an
;;;; empty a[@id] child; xmlspec also uses `<h2 id="...">`. One
;;;; wrapper in SPARQL (the Change Log) carries only the second form,
;;;; so ss:anchor-id now accepts either — measured inert on the nine,
;;;; whose headings carry their own @id zero times each.
;;;;
;;;; WHY IT DOES NOT REPEAT 679fef7's MISTAKE. That commit moved these
;;;; documents out of test/xslt30-test/ because SCAFFOLD-DIFFERENTIAL
;;;; and C14N-PARITY sample `**/*.xml` under it at :stride 12 :limit
;;;; 200 — so ACQUIRING a document silently reshuffled which 200 files
;;;; ran, and moved the gate total three times in one day with no code
;;;; change. The defect there was SAMPLING A WALKED TREE. This suite
;;;; ENUMERATES its files by name (*SPECS*). Acquiring one more moves
;;;; the total by a known amount, in one named suite, on the run you add
;;;; it. That was a prediction when it was written; SPARQL 1.1 Query
;;;; tested it on 2026-08-30 — 81 checks to 90, predicted before the run
;;;; and confirmed by it, with no other suite moving.
;;;;
;;;; WHY THE ENGINE AND NOT SAXON. Measured 2026-08-29 over the nine
;;;; documents carried then: the engine parses all nine in 15-29 ms
;;;; each, compiles the stylesheet in 3 ms, and transforms the whole
;;;; corpus in 4.3 s. Its output is XDM-
;;;; IDENTICAL to Saxon HE 13's — same element count, attribute count,
;;;; element+id sequence, text, and attribute values on every spec
;;;; tested. So this is dogfooding with no second implementation in the
;;;; loop: 4.9 MB of real-world XSLT 3.0 exercising xsl:function,
;;;; function calls inside patterns, `@* except`, tokenize,
;;;; some/satisfies, and the xhtml output method.
;;;;
;;;; WHY XDM AND NOT BYTES. The engine and Saxon differ by 12 bytes on
;;;; a 437 KB document: 13 empty elements where Saxon writes `<br />`
;;;; and the engine writes `<br/>`, plus a newline after the XML
;;;; declaration. Serialization 3.1's MUST is that the xhtml method use
;;;; "minimized tag syntax"; the SPACE is XHTML 1.0 Appendix C
;;;; HTML-compatibility, not the requirement. A byte-exact gate would
;;;; therefore go red for a non-defect. Compare the data model.

;; SPEC-COPIES (tools/spec-copies.lisp, internal record of 2026-12-01): a document whose copy this
;; tree lacks is a skip naming it
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-COPIES")
    (asdf:load-system "cl-xml-vocabularies/spec-copies")))

(defpackage #:spec-corpus
  (:use #:cl)
  (:export #:check #:*specs* #:*expected-source-defects*
           #:*route* #:*retrieved-dir*))

(in-package #:spec-corpus)

(defparameter *specs*
  '("functions-and-operators-rec20" "functions-and-operators-rec30"
    "functions-and-operators-rec31" "rdf-xml-rec11" "serialization-rec31"
    "sparql-query-rec11" "turtle-rec11"
    "xinclude-rec10"
    "xml-10-rec5e" "xml-names-rec3e"
    "xpath-rec31"
    "xptr-element-rec03" "xptr-framework-rec03" "xptr-xmlns-rec03"
    "xquery-rec31"
    "xslt-rec20" "xslt-rec30"
    ;; The 4.0 generation, added 2026-09-20. These six are the first
    ;; documents in this corpus that are NOT frozen RECs: QT4 Community
    ;; Group editor's drafts behind UNDATED urls, which is why each
    ;; one's {xml-fix} header carries the retrieval SHA-256 where the
    ;; other seventeen carry a dated W3C URL alone. They are gated on
    ;; exactly the same terms — the transform must lose nothing, and a
    ;; defect in the SOURCE is recorded in *EXPECTED-SOURCE-DEFECTS*
    ;; only after being verified against the retrieved file.
    "functions-and-operators-40" "serialization-40"
    "xpath-40" "xpath-datamodel-40" "xquery-40" "xslt-40"
    ;; XSLT Streaming 4.0 (2026-10-17, the x86-64 Linux machine X41a): XSLT 4.0's streamability
    ;; rules, moved out of the XSLT document; the same QT4 CG shape.
    ;; Predicted +9 checks (+10 where its retrieval is present).
    "xslt-streaming-40")
  "The twenty-four documents (twenty-three until 2026-10-17), ENUMERATED. See the header: this list is
   the whole reason acquiring a spec cannot silently move the total. It
   was nine until 2026-08-30; SPARQL 1.1 Query took it to ten and the
   suite's contribution from 81 to 90, then RDF 1.1 XML Syntax and
   Turtle took it to twelve and 108, then XInclude 1.0 SE and the three
   XPointer RECs took it to sixteen and 144, then XML 1.0 5e and
   Namespaces in XML 1.0 3e took it to eighteen and 162 — each
   predicted before the run and confirmed by it.

   THE SIX 4.0 DRAFTS TOOK IT TO TWENTY-FOUR AND 225 (2026-09-20), AND
   THAT SENTENCE ABOVE HAD GONE STALE. The prediction was 216, from 18
   x 9 = 162 plus 6 x 9. The run measured a BASELINE of 171 for the
   eighteen, not 162: nine of them have a retrieval present and
   therefore run a tenth check, ROUTE-AGREEMENT, which was added after
   that sentence was written and never folded into it. The delta this
   arc contributed is +54 — exactly 9 x 6 — because the 4.0 documents
   do not get that tenth check yet.

   Both arms were run in one process rather than trusting either
   number:

     BASELINE 18 docs: pass=171 fail=0
     WITH-40  24 docs: pass=225 fail=0

   That is the enumeration working exactly as the header claims: a
   prose count that had drifted was corrected BY a run instead of
   being absorbed into one. Counted from the two lists, never trusted
   — which is the only way a prose count stays true.

   XSLT-LCWD30 REMOVED, TWENTY-THREE AND 222 (2026-10-09). The XSLT 3.0
   Last Call Working Draft (an internal, never-published review version)
   left specs/ because the Recommendation covers it: it had no spec key,
   and the citations that carried its numbering had already been
   renumbered to xslt-rec30. It had no retrieval, so it contributed the
   nine checks and no route-agreement. Predicted 231 - 9 = 222; measured
   in one run each, before and after:

     BEFORE 24 docs: pass=231 fail=0 skip=0
     AFTER  23 docs: pass=222 fail=0 skip=0")

(defparameter *expected-source-defects*
  '(;; Added 2026-08-30 with the document. XInclude 1.0 SE's bibliography
    ;; writes every entry's anchor as `a name="X" id="X"` except one:
    ;; RFC3987 is `a name="RFC3987"` with NO id, so the reference to it
    ;; from the IRI definition (§3.1) resolves in HTML 4.01, where @name
    ;; is a link target, and dangles in XML, where it is not. Verified
    ;; against the RETRIEVED file before being recorded, because a
    ;; dangling link is exactly what a lossy conversion would produce
    ;; and this corpus's four newest documents are converted ones: the
    ;; anchor is present and id-less in the source too.
    ("xinclude-rec10"
     :duplicate-ids ("w002-description")
     :dangling-links ("RFC3987"))
    ;; Added 2026-08-30 with the document, and it is the SAME DEFECT CLASS
    ;; as XInclude's RFC3987 one line above — which is why it was checked
    ;; for rather than discovered. XML 1.0 5e writes its bibliography
    ;; anchors as `a name="X" id="X"` 320 times and as a bare `a name="X"`
    ;; exactly TWICE: IANA-LANGCODES and RFC1766, both referenced from the
    ;; xml:lang production (§2.12). In (X)HTML an `a/@name` is a link
    ;; target; in XML it is not, so both resolve in a browser and dangle
    ;; here.
    ;;
    ;; Verified against the RETRIEVED file before being recorded, per the
    ;; rule that a dangling link is exactly what a lossy conversion
    ;; produces: both anchors are present and id-less in the source too.
    ;; That check is cheaper to trust here than anywhere else in this
    ;; list, because this conversion deletes ONE LINE and is otherwise
    ;; byte-identical to what W3C served — so it has no way to lose an id.
    ;;
    ;; Namespaces in XML 1.0 3e has ZERO of these and needs no entry.
    ("xml-10-rec5e"
     :dangling-links ("IANA-LANGCODES" "RFC1766"))

    ;; ------------------------------------------------------------------
    ;; The 4.0 generation, added 2026-09-20 with the six drafts. EVERY
    ;; entry below was verified against the RETRIEVED file before being
    ;; written, by counting the literal `id="X"` (and `name="X"`, per the
    ;; XInclude/XML-1.0 defect class three entries up) in the bytes W3C
    ;; served: every duplicate id is present TWICE there, and every
    ;; dangling target is present ZERO times in either form. So these are
    ;; the source's, not the conversion's.
    ;;
    ;; THAT THESE ARE DRAFTS IS THE POINT, AND IT DOES NOT LOWER THE BAR.
    ;; A Recommendation is frozen and its defect list with it; an
    ;; editor's draft is edited, so this list will MOVE — a target that
    ;; dangles today is a section someone is still writing. Recording
    ;; them by name is what turns that movement into a failing check with
    ;; a name in it on the next regeneration, rather than a silently
    ;; larger tolerance. Six of XSLT 4.0's ten dangling links are
    ;; `parse-note-*` anchors in the grammar notes and one, err-XTDE0770,
    ;; is a code 4.0 retired (it is in the XSLT 3.0 error list and not in
    ;; 4.0's) while the prose still links to it.
    ("functions-and-operators-40"
     :duplicate-ids ("dt-nondeterministic-wrt-ordering" "dt-required-encoding"))
    ;; XDM 4.0's duplicates are of two kinds. The five named ones are
    ;; definition anchors written twice. The other thirty-six are the
    ;; INLINE SVG DIAGRAMS: each diagram is generated with its own
    ;; graph0/node1/edge1... sequence, and the document carries several,
    ;; so the sequences collide. Presentational, generator-made, and
    ;; exactly the kind of id a browser never navigates to.
    ("xpath-datamodel-40"
     :duplicate-ids ("pattern-facets" "typed-string-relationships"
                     "TypedValueDetermination" "PSVI2NodeTypes" "PSVI2Types"
                     "dt-incompletely-validated"
                     "graph0"
                     "node1" "node2" "node3" "node4" "node5" "node6" "node7"
                     "node8" "node9" "node10" "node11" "node12" "node13"
                     "node14" "node15" "node16" "node17"
                     "edge1" "edge2" "edge3" "edge4" "edge5" "edge6" "edge7"
                     "edge8" "edge9" "edge10" "edge11" "edge12" "edge13"
                     "edge14" "edge15" "edge16")
     :dangling-links ("Node"))
    ("xslt-40"
     :duplicate-ids ("element-otherwise" "element-when")
     :dangling-links ("parse-note-xml-version" "parse-note-comments"
                      "parse-note-parens" "parse-note-reserved-function-names"
                      "non-transitivity" "err-XTDE0770" "ws-explicit"
                      "parse-note-occurrence-indicators"
                      "parse-note-leading-lone-slash" "ebnf-for-patterns"
                      ;; the draft of 13 October 2026: a new `[see ERR
                      ;; XTTY0570]' whose code the draft's error list does
                      ;; not define (docs/xslt-40-draft-errata.md item 7)
                      "err-XTTY0570"
                      ;; the draft of 11 November 2026 (internal record of 2026-11-15 S2): two
                      ;; new Security paragraphs, `If function evaluation is
                      ;; sandboxed then a dynamic error is raised [see ERR
                      ;; XTDC0016]', whose code the draft's error list does
                      ;; not define
                      "err-XTDC0016")
     ;; See CHECK-SECTIONING: the Pattern Syntax Summary appendix opens
     ;; with an unheaded, unanchored div2 carrying the pattern grammar's
     ;; scrap table, so the transform has nothing to name it with.
     :id-less-sections ("pattern-syntax-summary")))
  "Defects in the W3C SOURCE, not in the transform — verified by running
   the same two checks against the .xml itself. The first entry, until
   the document left specs/ on 2026-10-09, was the XSLT 3.0 Last Call
   Working Draft's: one duplicated id and eight internal links to
   anchors that did not exist (three of them named after Bugzilla
   entries). Recorded rather than tolerated: an unrecorded exception is
   indistinguishable from a check that was quietly weakened, and if the
   W3C ever fixed these the suite should notice that too.")

;;; ---------------------------------------------------------------
;;; plumbing

(defun spec-dir ()
  (merge-pathnames "specs/" (asdf:system-source-directory :cl-xml-vocabularies)))

(defun sym (name package)
  (let ((p (find-package package))) (and p (find-symbol name p))))

(defun xq (env expr)
  "Evaluate EXPR in ENV. Note the XPath string literals below use real
   tab and newline characters, never `&#9;`/`&#10;` — character
   references are XML/XQuery syntax, and XPath string literals do not
   carry them."
  (funcall (sym "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL") expr :environment env))

(defun env-for (doc)
  (funcall (sym "ENV-WITH-CONTEXT-ITEM" "CL-XML-VOCABULARIES/EVAL")
           (funcall (sym "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL"))
           doc))

(defun parse (input)
  (funcall (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM") input))

(defun split-on (char string)
  (let ((acc '()) (start 0))
    (loop for i = (position char string :start start)
          do (push (subseq string start (or i (length string))) acc)
             (if i (setf start (1+ i)) (return)))
    (nreverse acc)))

(defun tokens (string)
  "Whitespace-separated tokens, empties dropped."
  (remove "" (split-on #\Space (substitute #\Space #\Newline string)) :test #'string=))

(defun truthy (v) (member v '(:true t) :test #'eq))

;;; ---------------------------------------------------------------
;;; the checks
;;;
;;; Each returns (values OK-P DETAIL). One pass or one fail each, per
;;; spec, so a regression names the document AND the invariant.

(defparameter +heading+ "matches(local-name(),'^h[1-6]$')")

(defun check-text-lossless (se oe)
  (let ((s (xq se "string-join(//text(),'')"))
        (o (xq oe "string-join(//text(),'')")))
    (values (string= s o)
            (if (string= s o) "every text node identical"
                (format nil "source ~D chars, output ~D" (length s) (length o))))))

(defun check-ids (se oe expected-dups)
  (let* ((s (tokens (xq se "string-join(//@id,' ')")))
         (o (tokens (xq oe "string-join(//@id,' ')")))
         (seen (make-hash-table :test #'equal))
         (lost '()) (dups '()))
    (dolist (id o) (if (gethash id seen) (pushnew id dups :test #'string=)
                       (setf (gethash id seen) t)))
    (dolist (id s) (unless (gethash id seen) (pushnew id lost :test #'string=)))
    (let ((unexpected (set-difference dups expected-dups :test #'string=)))
      (values (and (null lost) (null unexpected))
              (format nil "~D source ids, ~D output; lost ~A; unexpected dup ~A"
                      (length s) (length o) (or lost "none") (or unexpected "none"))))))

(defun check-heading-text (se oe)
  "The invariant the original stylesheet broke on 373 of XSLT 3.0's 390
   headings, reducing 355 of them to a bare section number: it deleted
   EVERY anchor in a heading, and the XSLT generator wraps title words
   in self-links. Keyed by the id carrier so it survives re-sectioning."
  (let ((omap (make-hash-table :test #'equal))
        (bad '()) (checked 0))
    (dolist (line (split-on #\Newline
                            (xq oe (format nil "string-join(for $e in //*[@id] return concat($e/@id,'~C',normalize-space((($e[~A]),$e/*[~A],$e/ancestor::*[~A])[1])),'~C')"
                                           #\Tab +heading+ +heading+ +heading+ #\Newline))))
      (let ((p (position #\Tab line)))
        (when p (setf (gethash (subseq line 0 p) omap) (subseq line (1+ p))))))
    (dolist (line (split-on #\Newline
                            (xq se (format nil "string-join(for $h in //*[matches(local-name(),'^h[1-5]$')][*:a/@id] return concat(($h/*:a/@id)[1],'~C',normalize-space($h)),'~C')"
                                           #\Tab #\Newline))))
      (let ((p (position #\Tab line)))
        (when p
          (let* ((id (subseq line 0 p)) (want (subseq line (1+ p)))
                 (got (gethash id omap)))
            (when got
              (incf checked)
              (unless (string= got want) (pushnew id bad :test #'string=)))))))
    (values (null bad)
            (format nil "~D headings compared, ~D changed~@[ ~A~]"
                    checked (length bad) (and bad (subseq bad 0 (min 4 (length bad))))))))

(defun check-sectioning (oe &optional expected-id-less)
  "Every divN became a section, and every section carries an id.

   EXPECTED-ID-LESS names the sections that legitimately cannot carry
   one, BY THE ID OF THE NEAREST ENCLOSING SECTION THAT CAN — not by a
   count. A count would let a second id-less section appear somewhere
   else in the document and still read as expected, which is the
   under-count this suite exists to refuse; the enclosing id says
   WHERE, so a new one is a new name and fails.

   The case this key was added for (2026-09-20, with the six 4.0
   drafts): XSLT 4.0's Pattern Syntax Summary appendix opens with a
   div2 that has NO heading and NO anchor — it is the EBNF scrap table
   for the pattern grammar, presented with no sub-heading of its own,
   with `E.2 Terminal Symbols` as its only titled sibling. The
   transform derives a section's id from its heading's anchor, so it
   has nothing to name this one with. Verified against the retrieved
   file as a property of the SOURCE, per the rule that governs the
   other two defect keys."
  (let* ((enclosing
           (remove "" (split-on #\Newline
                                (xq oe (format nil "string-join(for $s in //*:section[not(@id)] return string(($s/ancestor::*:section[@id])[1]/@id),'~C')"
                                               #\Newline)))
                   :test #'string= :key (lambda (s) (string-trim " " s))))
         (idless (xq oe "count(//*:section[not(@id)])"))
         (left   (xq oe "count(//*:div[matches(@class,'^div[1-5]$')])"))
         (total  (xq oe "count(//*:section)"))
         (unexpected (remove-if (lambda (id) (member id expected-id-less :test #'string=))
                                enclosing))
         (unmet (remove-if (lambda (id) (member id enclosing :test #'string=))
                           expected-id-less)))
    (values (and (zerop left) (null unexpected) (null unmet))
            (format nil "~D sections, ~D id-less (~D expected), ~D unsectioned divN~@[ — unexpected in ~A~]~@[ — expected but absent: ~A~]"
                    total idless (length expected-id-less) left
                    (and unexpected unexpected)
                    (and unmet unmet)))))

(defun check-landmarks (se oe)
  "The landmarks the SOURCE's structure supports — not a fixed four.

   This asserted header 1, main 1, footer 1, nav.toc >=1 on every
   document, which was the XSL family's shape stated as a universal law.
   The ReSpec RECs (RDF 1.1 XML Syntax, Turtle) have no div[@class='back']
   at all: measured, the ten XSL-family documents carry body 1 / back 1
   each and these two carry 0 / 0. Requiring a <footer> there would be
   requiring a fiction, and the check would be asserting the generator
   rather than the transform.

   So FOOTER is expected exactly when the source has back matter. The
   other three are expected always: every document in the corpus has a
   masthead, content, and a table of contents somewhere."
  (let* ((h (xq oe "count(//*:header)")) (m (xq oe "count(//*:main)"))
         (f (xq oe "count(//*:footer)")) (n (xq oe "count(//*:nav[@class='toc'])"))
         (want-f (if (plusp (xq se "count(//*:div[@class='back'])")) 1 0)))
    (values (and (= 1 h) (= 1 m) (= want-f f) (plusp n))
            (format nil "header ~D, main ~D, footer ~D (want ~D), nav.toc ~D"
                    h m f want-f n))))

(defun check-links (oe expected-dangling)
  (let* ((ids (tokens (xq oe "string-join(//@id,' ')")))
         (set (make-hash-table :test #'equal))
         (targets (remove "" (tokens (xq oe "string-join(for $a in //*:a[starts-with(@href,'#')] return substring($a/@href,2),' ')"))
                          :test #'string=))
         (dangling '()))
    (dolist (i ids) (setf (gethash i set) t))
    (dolist (tg targets) (unless (gethash tg set) (pushnew tg dangling :test #'string=)))
    (let ((unexpected (set-difference dangling expected-dangling :test #'string=)))
      (values (null unexpected)
              (format nil "~D targets, ~D dangling (~D expected), unexpected ~A"
                      (length targets) (length dangling) (length expected-dangling)
                      (or unexpected "none"))))))

(defun check-classes (se oe)
  "Only `back` and `body` may vanish: their meaning moves into <footer>
   and <main>. Anything else disappearing is a loss."
  (let* ((s (remove-duplicates (tokens (xq se "string-join(//@class,'  ')")) :test #'string=))
         (o (remove-duplicates (tokens (xq oe "string-join(//@class,'  ')")) :test #'string=))
         (gone (set-difference s o :test #'string=))
         (bad (set-difference gone '("back" "body") :test #'string=)))
    (values (null bad) (format nil "vanished ~A; unexpected ~A" (or gone "none") (or bad "none")))))

(defun check-signatures (se oe)
  "The function-signature surface, normalised across three generations.
   F&O 2.0's div.protoref is a CITATION (Appendix G, non-normative) and
   must not count as a declaration; F&O 3.1's table.proto is a LAYOUT
   wrapper inside a div.proto and must not count twice."
  (let ((declared (xq oe "count(//*[@data-role='function-signature'])"))
        (source   (xq se "count(//*:div[@class='proto'])"))
        (nested   (xq oe "count(//*[@data-role='function-signature'][ancestor::*[@data-role='function-signature']])"))
        (miscount (xq oe "count(//*[@data-role='function-signature'][count(.//*[@data-role='function']) != 1])"))
        (refs     (xq oe "count(//*[@data-role='function-signature-ref'])")))
    (values (and (= declared source) (zerop nested) (zerop miscount))
            (format nil "~D declarations (source div.proto ~D), ~D citations, ~D nested, ~D without exactly one name"
                    declared source refs nested miscount))))

(defun check-role-coverage (se oe)
  "Catches F&O 3.1's class=\"small function\": an exact @class match
   misses 81 role-carrying codes, 9 of them function NAMES."
  (let ((o (xq oe "count(//*:code[@data-role])"))
        (s (xq se "count(//*:code[ancestor::*[(local-name()='div' or local-name()='table') and (@class='proto' or @class='protoref')]][tokenize(@class,'\\s+') = ('function','arg','as','type','return-type','return-varies')])")))
    (values (= o s) (format nil "~D role-tagged codes, ~D role-classed in source" o s))))

;;; ---------------------------------------------------------------
;;; the source route — live HTML DOM, or the tracked XML
;;;
;;; Since 2026-09-02 (a893f04) the engine can address cl-html5-parser's
;;; DOM directly, so the HTML-shaped documents have TWO ways in: the
;;; tracked specs/KEY.xml (tools/spec-convert.lisp's serialisation of
;;; that DOM, scaffold-parsed) and the DOM itself, parsed from the
;;; retrieval in specs/retrieved/ under the encoding spec-convert
;;; declares. The live route is what David asked the corpus to become
;;; — "spec sources could be the public web ones" — and this suite now
;;; takes it WHEN IT CAN: a retrieval on disk, the dom-html5 system
;;; loadable, an encoding registered. Otherwise the tracked route, as
;;; before, so an offline checkout is not red for being offline.
;;;
;;; CAUTIOUSLY. Concurrent work depends on this suite's shape and on the
;;; tracked artefacts, so the switch changes NOTHING that the tracked
;;; route produced: the same nine invariants, per document, against the
;;; same expected source defects. What it ADDS, and only where the live
;;; route ran, is one check per document — ROUTE-AGREEMENT: the semantic
;;; transform of the live DOM is byte-identical to that of the tracked
;;; XML. The html5-navigator suite asserts live == converter(retrieval);
;;; spec-convert:check asserts converter(retrieval) == tracked body but
;;; runs only by hand; this closes the chain inside the gate, so a W3C
;;; republication that moved a retrieved page, or a tracked body that
;;; drifted from its recipe, is named here rather than discovered by
;;; the next person to regenerate. Predicted before the first run: 162
;;; checks become 171 with the retrievals present — NINE of the ten
;;; HTML-shaped documents are in *SPECS* (RFC 3986 has its own producer
;;; and is covered by the html5-navigator differential) — and 162
;;; without. (The first prediction said 172, counting the RFC; the run
;;; said 171, and the run was right.)

(defparameter *route* :auto
  ":auto — live where possible, tracked otherwise; :tracked — the pre-
   2026-09-02 behaviour, never touching specs/retrieved/; :live — live
   only, a document without a retrieval is SKIPPED rather than read from
   its tracked XML (for asking 'what does the web route alone say').")

(defparameter *retrieved-dir* nil
  "Directory of retrievals; NIL means specs/retrieved/. A parameter so a
   falsification can point the suite at a deliberately altered copy.")

(defun retrieved-dir ()
  (or *retrieved-dir* (merge-pathnames "retrieved/" (spec-dir))))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(defun live-backend-p ()
  "T when PARSE-HTML is available, loading the dom-html5 system and
   spec-convert (for the encoding registry) if they are not. Both are
   optional dependencies; a failure to load means the tracked route,
   said once."
  (or (and (sym "PARSE-HTML" "CL-XML-VOCABULARIES/DOM")
           (sym "*DOCUMENTS*" "SPEC-CONVERT")
           t)
      (handler-case
          (progn
            (load-without-reload:load-without-reload "cl-xml-vocabularies/dom-html5" :verbose nil)
            (unless (find-package "SPEC-CONVERT")
              (load (merge-pathnames "tools/spec-convert.lisp"
                                     (asdf:system-source-directory :cl-xml-vocabularies))))
            (and (sym "PARSE-HTML" "CL-XML-VOCABULARIES/DOM")
                 (sym "*DOCUMENTS*" "SPEC-CONVERT")
                 t))
        (error (e)
          (format t "~&  [spec-corpus: live route unavailable — ~A]~%" e)
          nil))))

(defun stale-retrieval-of (spec path)
  "(values GOT RECORDED) when the retrieval at PATH is not the one SPEC's
   tracked body was converted from (spec-convert:stale-retrieval, which
   owns the header's hash); NIL otherwise. See RETRIEVAL-FOR."
  (let ((f (sym "STALE-RETRIEVAL" "SPEC-CONVERT")))
    (and f (fboundp f) (funcall f spec path))))

(defun retrieval-for (spec)
  "(values PATH ENCODING) when SPEC has a registered encoding and a
   CURRENT retrieval on disk; NIL otherwise.

   CURRENT since 2026-10-19 (afl-i82): a retrieval whose SHA-256 is not
   the one the tracked {xml-fix} header records is a different DOCUMENT
   — the gitignored cache predates the draft the tracked body came from —
   so the live route is not taken from it, and CHECK reports the
   route-agreement check SKIPPED with the remedy, rather than six
   `differ at char N' failures that indicted the transform for a cache.

   THE TRACKED HTML SECOND (internal record of 2026-11-01): a current draft's retrieval is
   committed as specs/drafts/SPEC-YYYYMMDD.html, so when the cache is
   absent or stale, the tracked file whose bytes ARE the header's retrieval
   is the live route's source. Chosen by that hash, never by its date, so a
   superseded revision's HTML beside it is never taken. Measured 2026-11-01:
   a worktree whose cache held the 15 September 2026 HTML skipped six
   documents' route-agreement that the tracked 28 October HTML could run."
  (let* ((documents (and (sym "*DOCUMENTS*" "SPEC-CONVERT")
                         (symbol-value (sym "*DOCUMENTS*" "SPEC-CONVERT"))))
         (entry (find spec documents :key #'first :test #'string=))
         (path (merge-pathnames (format nil "~A.html" spec) (retrieved-dir)))
         (current (lambda (p) (and (probe-file p) (not (stale-retrieval-of spec p)))))
         (found (and entry
                     (or (and (funcall current path) path)
                         (find-if current
                                  (directory (merge-pathnames (format nil "drafts/~A-*.html" spec)
                                                              (spec-dir))))))))
    (when found
      (values found (third entry)))))

(defun source-for (spec src-path)
  "The document to check and the route that produced it: (values DOC
   ROUTE), ROUTE being :live or :tracked; NIL when *ROUTE* is :live and
   no live source exists."
  (flet ((tracked () (values (parse src-path) :tracked))
         (live ()
           (multiple-value-bind (path encoding) (retrieval-for spec)
             (when path
               (values (funcall (sym "PARSE-HTML" "CL-XML-VOCABULARIES/DOM")
                                path :encoding encoding)
                       :live)))))
    (ecase *route*
      (:tracked (tracked))
      (:live (and (live-backend-p) (live)))
      (:auto (multiple-value-bind (doc route) (and (live-backend-p) (live))
               (if doc (values doc route) (tracked)))))))

(defun without-xml-fix-header (output)
  "OUTPUT minus the tracked file's curated `{xml-fix} Source:` comment,
   which the identity transform copies through and which the retrieved
   page never had: it is this project's annotation, not the document.
   First run of the agreement check, 2026-09-02: all nine documents
   'differed' at character 40-53 — the comment's first byte — and by
   3.8-4.4 KB, its length. The comparison is of the DOCUMENT, so the
   annotation comes off before it."
  (let* ((open (search "<!--{xml-fix} Source:" output))
         (close (and open (search "-->" output :start2 open))))
    (if close
        (let ((end (+ close 3)))
          (when (and (< end (length output)) (char= (char output end) #\Newline))
            (incf end))
          (concatenate 'string (subseq output 0 open) (subseq output end)))
        output)))

(defun check-route-agreement (xsl live src-path transform)
  "The live DOM and the tracked XML, through the same stylesheet, give
   the same bytes — the tracked side's header annotation aside."
  (let ((a (funcall transform xsl live))
        (b (without-xml-fix-header (funcall transform xsl (parse src-path)))))
    (values (string= a b)
            (if (string= a b)
                (format nil "live and tracked routes byte-identical (~D chars)" (length a))
                (format nil "live and tracked routes differ at char ~A of ~D/~D"
                        (mismatch a b) (length a) (length b))))))

;;; ---------------------------------------------------------------

(defun note-stale-retrieval (spec skip)
  "When SPEC went the tracked route because its retrieval is STALE (see
   RETRIEVAL-FOR), call SKIP once and say so with both hashes and the
   remedy — always, not only when verbose: the route-agreement check did
   not run, and a check that silently did not run reads as one that
   passed. Nothing when there is no retrieval or *ROUTE* is :tracked."
  (let ((path (merge-pathnames (format nil "~A.html" spec) (retrieved-dir))))
    (unless (eq *route* :tracked)
      (multiple-value-bind (got recorded) (stale-retrieval-of spec path)
        (when got
          (funcall skip)
          (format t "~&  skip  ~A route-agreement — retrieval is stale: sha256 ~A…, ~
                     the tracked header records ~A…; refresh with ~
                     (spec-convert:fetch ~S)~%"
                  spec (subseq got 0 16) (subseq recorded 0 16) spec))))))

(defun check (&key verbose)
  "Regenerate every spec in *SPECS* through this engine and assert the
   invariants. Returns (values PASS FAIL SKIP). Skips rather than fails
   when the corpus or the engine's XSLT is unavailable, so a checkout
   without specs/ degrades instead of going red."
  (let ((pass 0) (fail 0) (skip 0)
        (dir (spec-dir))
        (transform (sym "TRANSFORM-TO-STRING" "CL-XML-VOCABULARIES/XSLT")))
    (labels ((note (spec name ok detail)
               (if ok (incf pass) (incf fail))
               (when (or verbose (not ok))
                 (format t "~&  ~:[FAIL~;pass~]  ~A ~A — ~A~%" ok spec name detail))))
      (let ((xsl-path (merge-pathnames "to-semantic-xhtml.xsl" dir)))
        ;; the semantic stylesheet and each source asked of the one predicate,
        ;; and named in the skip (SPEC-COPIES, internal record of 2026-12-01)
        (unless (and transform (spec-copies:copy-present-p "to-semantic-xhtml.xsl"))
          (format t "~&  [spec-corpus: ~:[engine XSLT unavailable~;~:*~A~] — skipped]~%"
                  (and transform (spec-copies:absent-reason "to-semantic-xhtml.xsl")))
          (return-from check (values 0 0 (length *specs*))))
        (let ((xsl (parse xsl-path)))
          (dolist (spec *specs*)
            (let ((src-path (merge-pathnames (format nil "~A.xml" spec) dir)))
              (cond
                ((not (spec-copies:copy-present-p (file-namestring src-path)))
                 (incf skip)
                 (format t "~&  skip  ~A — ~A~%" spec (spec-copies:absent-reason (file-namestring src-path))))
                (t
                 (multiple-value-bind (src route) (source-for spec src-path)
                   (cond
                     ((null src)
                      ;; *ROUTE* :live and no retrieval: skipped, and said.
                      (incf skip)
                      (when verbose
                        (format t "~&  skip  ~A — no retrieval for the live route~%" spec)))
                     (t
                      (when verbose
                        (format t "~&  route ~A — ~(~A~)~%" spec route))
                      (let* ((expected (cdr (assoc spec *expected-source-defects* :test #'string=)))
                             (out (parse (funcall transform xsl src)))
                             (se (env-for src)) (oe (env-for out)))
                        (macrolet ((chk (name &body form)
                                     `(multiple-value-bind (ok detail) (progn ,@form)
                                        (note spec ,name (truthy (or ok nil)) detail))))
                          (chk "text-lossless"  (check-text-lossless se oe))
                          (chk "ids"            (check-ids se oe (getf expected :duplicate-ids)))
                          (chk "heading-text"   (check-heading-text se oe))
                          (chk "sectioning"     (check-sectioning oe (getf expected :id-less-sections)))
                          (chk "landmarks"      (check-landmarks se oe))
                          (chk "links"          (check-links oe (getf expected :dangling-links)))
                          (chk "classes"        (check-classes se oe))
                          (chk "signatures"     (check-signatures se oe))
                          (chk "role-coverage"  (check-role-coverage se oe))
                          (if (eq route :live)
                              (chk "route-agreement"
                                   (check-route-agreement xsl src src-path transform))
                              (note-stale-retrieval spec (lambda () (incf skip))))))))))))))))
    (values pass fail skip)))
