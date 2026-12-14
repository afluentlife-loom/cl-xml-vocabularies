;;;; tools/section-anchor-check.lisp — the DERIVED section table, checked
;;;; against the documents it was derived from, by a different code path.
;;;;
;;;; WHAT THIS USED TO BE, and why it changed. Until 2026-08-30 this
;;;; asserted the hand-curated *SECTION-TITLES* — that each entry's anchor
;;;; existed and that its §-number named the section the anchor sat in. It
;;;; was written the day a tracked document first made those entries
;;;; checkable, and what it measured was: of 29 checkable entries, SIX were
;;;; right, and eight anchors were INVENTED — plausible ids that read like
;;;; the entry's own title and appear nowhere in the document.
;;;;
;;;; The repair for that is not 23 more correct entries. It is to stop
;;;; writing them: src/spec-cohesion/sections-derived.lisp now carries 1220
;;;; sections read out of the four tracked documents that have a spec key,
;;;; against the 34 hand-written entries it replaced. So the old checks no
;;;; longer have a subject.
;;;;
;;;; THE COUNT GOES DOWN AND THE COVERAGE GOES UP, and that must be said
;;;; plainly rather than discovered in a diff: 41 per-entry checks over 20
;;;; hand-written entries become 17 aggregate checks over 1220 derived
;;;; ones. This project's rule is that a ratchet grows by fixing and never
;;;; by lowering the bar — the bar here did not move, the thing under it
;;;; was replaced by something 36x larger that cannot be written wrong by
;;;; hand.
;;;;
;;;; WHY IT IS NOT TAUTOLOGICAL. The table is emitted by an XSLT stylesheet
;;;; (tools/spec-sections.xsl); this reads the same documents through the
;;;; Lisp XPath API and compares. Different code path, same source — so an
;;;; emitter fault has to be reproduced by an unrelated implementation to
;;;; go unnoticed.
;;;;
;;;; STALENESS IS NOT CAUGHT. This said "Staleness is caught separately,
;;;; by ontology-freshness, which re-renders the file and compares it
;;;; byte for byte" until 2026-08-30, and it was never true of this
;;;; file: ontology-freshness enumerates artefacts under docs/, and
;;;; sections-derived.lisp lives in src/. Nothing re-runs
;;;; tools/spec-sections.sh and nothing compares its output to what is
;;;; committed. What IS checked here is AGREEMENT with the documents,
;;;; which is the stronger property and the reason the gap is survivable
;;;; — a stale table disagrees with the source and these checks say so —
;;;; but "agrees with the source" and "is what the generator would write"
;;;; are different claims, and only the first one has a check.
;;;; Wiring the second is chipped.
;;;;
;;;; SPECS WITH NO TRACKED DOCUMENT are reported as SKIPS, never as passes.
;;;; 19 curated entries once remained for :sparql-update, :turtle and
;;;; :rdf-xml, unverifiable by construction until those RECs were
;;;; acquired. All three were; the last seven, SPARQL Update's, went on
;;;; 2026-11-11 (internal record of 2026-11-11), and *UNVERIFIABLE-SPECS* is empty.

;; SPEC-COPIES (tools/spec-copies.lisp, internal record of 2026-12-01): a spec whose copy this
;; tree lacks is skipped by the copy's name
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-COPIES")
    (asdf:load-system "cl-xml-vocabularies/spec-copies")))

(defpackage #:section-anchors
  (:use #:cl)
  (:export #:check #:*checked-specs* #:*unverifiable-specs*))

(in-package #:section-anchors)

(defparameter *checked-specs*
  '((:sparql-query . "sparql-query-rec11.xml")
    (:fn-31        . "functions-and-operators-rec31.xml")
    (:fn-30        . "functions-and-operators-rec30.xml")
    (:fn-20        . "functions-and-operators-rec20.xml")
    (:xpath-31     . "xpath-rec31.xml")
    (:xquery-31    . "xquery-rec31.xml")
    (:ser-31       . "serialization-rec31.xml")
    (:xslt-30      . "xslt-rec30.xml")
    (:xslt-20      . "xslt-rec20.xml")
    (:rdf-xml      . "rdf-xml-rec11.xml")
    (:turtle       . "turtle-rec11.xml")
    ;; THE 4.0 GENERATION, added 2026-09-20 — and this REVERSES the
    ;; exclusion recorded here on 2026-09-20 in 6e89ece. See below.
    (:xpath-40     . "xpath-40.xml")
    (:xquery-40    . "xquery-40.xml")
    (:xslt-40      . "xslt-40.xml")
    (:xslt-streaming-40 . "xslt-streaming-40.xml")
    (:fn-40        . "functions-and-operators-40.xml")
    (:ser-40       . "serialization-40.xml")
    ;; RELAX NG (2026-09-30): DocBook-XSL, read through its own stylesheet.
    (:relaxng            "relaxng-spec-20011203.xml"          "to-semantic-docbook.xsl")
    (:relaxng-compact    "relaxng-compact-20021121.xml"       "to-semantic-docbook.xsl")
    (:relaxng-dtd-compat "relaxng-compatibility-20011203.xml" "to-semantic-docbook.xsl")
    (:relaxng-xsd        "relaxng-xsd-20010907.xml"           "to-semantic-docbook.xsl")
    ;; THE FOURTEEN THE ROUTE SKIPPED, added 2026-11-11 (internal record of 2026-11-11,
    ;; decision of 2026-11-11): every tracked document the derived table has rows
    ;; for. Until then their rows rested on the derivation alone — XSD 1.1
    ;; Part 2's appendix citations (D.1, D.2.2, G.4.2.x) among them. Read by
    ;; hand first, the route agreed with all 1,355 rows; the one error the
    ;; extension surfaced was not a row but a curated SPARQL Update entry
    ;; (see *UNVERIFIABLE-SPECS*).
    (:xsd-11       . "xmlschema11-2-rec.xml")
    (:xsd-11-1     . "xmlschema11-1-rec.xml")
    (:xdm-31       . "xpath-datamodel-rec31.xml")
    (:xml-10       . "xml-10-rec5e.xml")
    (:xml-11       . "xml-11-rec2e.xml")
    (:xml-names    . "xml-names-rec3e.xml")
    (:xinclude-10  . "xinclude-rec10.xml")
    (:xlink-11     . "xlink-rec11.xml")
    (:xpointer-framework . "xptr-framework-rec03.xml")
    (:xpointer-element   . "xptr-element-rec03.xml")
    (:xpointer-xmlns     . "xptr-xmlns-rec03.xml")
    (:sparql-update . "sparql-update-rec11.xml")
    (:xpath-20     . "xpath-rec20-2e.xml")
    ;; 2026-11-11 (internal record of 2026-11-11, decision of 2026-11-11): keyed with its derived rows
    (:xml-names-11 . "xml-names11-rec2e.xml")
    ;; the IETF document, through the stylesheet the derived table reads
    ;; it with
    (:rfc-3986           "rfc3986.xml"                        "to-semantic-rfc.xsl")
    ;; internal record of 2026-12-08 (decision of 2026-12-08): the RDF / SPARQL 1.2 drafts, keyed with
    ;; their derived rows (headings in ReSpec's div.header-wrapper, which
    ;; this route's DESCENDANT heading reads)
    (:rdf12-concepts        . "rdf12-concepts.xml")
    (:rdf12-n-triples       . "rdf12-n-triples.xml")
    (:rdf12-n-quads         . "rdf12-n-quads.xml")
    (:rdf12-turtle          . "rdf12-turtle.xml")
    (:rdf12-trig            . "rdf12-trig.xml")
    (:sparql12-query        . "sparql12-query.xml")
    (:sparql12-update       . "sparql12-update.xml")
    (:sparql12-results-json . "sparql12-results-json.xml")
    (:sparql12-results-xml  . "sparql12-results-xml.xml")
    ;; internal record of 2026-12-08 (decision of 2026-12-08): sectioned by to-semantic-xhtml.xsl since
    ;; it learned their two shapes
    (:sparql-results-xml     . "sparql-results-xml-rec2e.xml")
    (:sparql-results-csv-tsv . "sparql-results-csv-tsv-rec11.xml")
    ;; internal record of 2026-12-08 (decision of 2026-12-08): sectioned since to-semantic-xhtml.xsl's
    ;; carrier table has MediaWiki's row, keyed with its derived rows
    (:owl2-profiles . "owl2-profiles-rec2e.xml"))
  "Spec keys with BOTH a tracked document and a spec key, so their section
   table is derived. ENUMERATED: six checks each, so acquiring a document
   moves this suite by a known amount on the run that adds it.

   FOUR became NINE on 2026-08-30. The five that joined each had a tracked
   document all along — the gate parsed them, the corpus carried them, and
   nothing could NAME them, because *SPEC-META* had no key. A document can
   be fully present and still be uncitable.

   The XSLT 3.0 LCWD stays out deliberately: a Last Call Working Draft is
   not citable as normative, and tools/spec-prose.lisp leaves it
   unregistered for the same reason.

   ELEVEN BECAME SIXTEEN on 2026-09-20 — FIVE of the six 4.0 drafts,
   not six. XDM 4.0 is out because the DRAFT's own section numbering is
   ambiguous: 126 numbered sections carry 121 distinct numbers, the
   collisions being 7.4.3.1 and its four children, each twice. It stays
   nameable but is not citable by section number until upstream
   renumbers; see the note in tools/derived-tables.lisp. Finding that
   was the registration earning its keep — nothing else in the corpus
   had looked at XDM 4.0's numbering.

   THE REVERSAL, for the five that ARE here. This REVERSES A DECISION
   TAKEN HOURS EARLIER. When the six 4.0 drafts were acquired (6e89ece)
   they were kept OUT of this list, on the LCWD rule above, with the
   argument recorded here that `querying a draft is research, citing it
   is a claim about where behaviour comes from, and a draft cannot yet
   be that'.

   That argument was right about the LCWD and wrong about these, and the
   difference is WHICH WAY THE DEPENDENCY RUNS. The XSLT 3.0 LCWD is a
   superseded draft of a document this engine implements from the
   RECOMMENDATION: citing it would name a weaker source for a rule we
   have a stronger one for. The 4.0 drafts are the ONLY source for 4.0
   behaviour — there is no REC to prefer, and none is coming for years.
   Code whose behaviour comes from a draft should cite the draft;
   refusing makes the code less traceable rather than more rigorous.

   It took one commit to find out. `371961f` made the promotion kernel
   version-aware, cited `spec:xpath-40#id-value-comparisons “Value Comparisons”' for the rule it implements,
   and `citation-targets' reported it as a section F&O 3.1 does not have
   — because an unregistered document falls back to the citing file's
   DIRECTORY. The exclusion did not prevent a bad citation; it produced
   one.

   WHAT THE DRAFT STATUS DOES CHANGE is not whether to cite but that a
   citation to a moving document is incomplete without the revision it
   was checked at. That is CITED-DRAFT-REVISIONS in
   tools/citation-target-check.lisp, and the revision itself is the
   SHA-256 each 4.0 {xml-fix} header already records.")

(defparameter *unverifiable-specs* '()
  "Spec keys whose *SECTION-TITLES* entries have no document to check
   against. Named so that `not checked' is visible in the report and can
   never be mistaken for `checked and clean'.

   EMPTY since 2026-11-11 (internal record of 2026-11-11). Its last key, :sparql-update, had
   been tracked since 2026-09-02 and derived ever since, so its seven
   curated entries were dead (SECTION-ENTRY reads the derived row first)
   but one: §3.2.6 \"COPY / MOVE / ADD\", a number SPARQL 1.1 Update does
   not have, which still resolved src/sparql/eval/update.lisp's citation
   of it. The key joined *CHECKED-SPECS*, the entries went, and the
   citation names §3.2.3-3.2.5.")

(defun sym (name package)
  (let ((p (find-package package))) (and p (find-symbol name p))))

(defun spec-dir ()
  (merge-pathnames "specs/" (asdf:system-source-directory :cl-xml-vocabularies)))

(defun semantic-env (file &optional (stylesheet "to-semantic-xhtml.xsl"))
  "The tracked spec raised through STYLESHEET (specs/to-semantic-xhtml.xsl
   unless the entry names another), as an XPath environment. The transform
   is what puts a section's id ON the section; in the raw source it is an
   empty <a id=\"\"/> inside the heading — or, in DocBook, an a[@name]."
  (let ((parse (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM"))
        (transform (sym "TRANSFORM-TO-STRING" "CL-XML-VOCABULARIES/XSLT"))
        (mkenv (sym "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL"))
        (withitem (sym "ENV-WITH-CONTEXT-ITEM" "CL-XML-VOCABULARIES/EVAL")))
    (when (and parse transform mkenv withitem)
      (let ((sem (funcall transform
                          (funcall parse (merge-pathnames stylesheet (spec-dir)))
                          (funcall parse (merge-pathnames file (spec-dir))))))
        (funcall withitem (funcall mkenv) (funcall parse sem))))))

(defun split-on (char string)
  (let ((acc '()) (start 0))
    (loop for i = (position char string :start start)
          do (push (subseq string start (or i (length string))) acc)
             (if i (setf start (1+ i)) (return)))
    (nreverse acc)))

(defun document-sections (env)
  "Alist of (anchor number . title) for every numbered section, read
   through the Lisp XPath API — deliberately not through the stylesheet
   that wrote the table being checked.

   All three fields, because the table carries all three: checking only
   the anchor and the number would leave a re-published REC free to change
   a section's TITLE with nothing noticing."
  (let* ((evalx (sym "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL"))
         ;; replace(...,'\.$','') for the same reason the emitter does it:
         ;; ReSpec renders "1. Introduction" and "2.1 Simple Triples" in one
         ;; document. This is the INDEPENDENT reader, so it has to reach the
         ;; same number by its own route — if the two normalisations ever
         ;; disagree, section-anchors goes red, which is the cross-check
         ;; doing its job.
         ;; A section's heading is its first heading NOT inside a nested
         ;; section (internal record of 2026-12-09, decision of 2026-12-09): OWL 2 Profiles' change-log
         ;; wrapper holds the section its §7 heading starts, and no heading of
         ;; its own, so it is unnumbered — by this route as by the emitter's.
         (heading "($s/descendant::*[matches(local-name(),'^h[1-6]$')][ancestor::*:section[1] is $s])[1]")
         ;; a lettered appendix (`A.2.3') is numbered since internal record of 2026-11-10, by
         ;; this route as by the emitter's
         (raw (funcall evalx
                       (format nil "string-join(for $s in //*:section[@id] return let $h := ~A, $n := replace(substring-before(concat(normalize-space($h),' '),' '),'\\.$','') return (if (matches($n,'^([0-9]+(\\.[0-9]+)*|[A-Z](\\.[0-9]+)*)$')) then concat($s/@id,'~C',$n,'~C',normalize-space(substring-after(normalize-space($h),' '))) else ()),'~C')"
                               heading #\Tab #\Tab #\Newline)
                       :environment env)))
    (loop for line in (split-on #\Newline raw)
          for parts = (split-on #\Tab line)
          when (= 3 (length parts))
            collect (cons (first parts) (cons (second parts) (third parts))))))

(defun check (&key verbose)
  "Assert the derived section table against the tracked documents.

   Per spec: the table is non-empty; every derived anchor is a section in
   the document; every derived number is the number the document gives
   that section; and no curated entry survives for a spec that is derived
   (acquiring a document should DELETE its hand-written entries, not leave
   them to disagree quietly).

   Returns (values PASS FAIL SKIP)."
  (let ((pass 0) (fail 0) (skip 0) (specs 0) (absent 0)
        (derived (let ((s (sym "*DERIVED-SECTION-TITLES*" "CL-XML-VOCABULARIES/SPEC-COHESION")))
                   (and s (boundp s) (symbol-value s))))
        (curated (let ((s (sym "*SECTION-TITLES*" "CL-XML-VOCABULARIES/SPEC-COHESION")))
                   (and s (boundp s) (symbol-value s)))))
    (unless derived
      (format t "~&  [section-anchors: spec-cohesion unavailable — skipped]~%")
      (return-from check (values 0 0 (length *checked-specs*))))
    (dolist (entry *checked-specs*)
      ;; (KEY . FILE) — the W3C shape — or (KEY FILE STYLESHEET) for a
      ;; document generation with its own section-index stylesheet.
      (destructuring-bind (key . rest) entry
       (let ((file (if (consp rest) (first rest) rest))
             (stylesheet (if (consp rest) (second rest) "to-semantic-xhtml.xsl")))
        (let ((rows (cdr (assoc key derived))))
          (cond
            ((not (spec-copies:copy-present-p file))
             (incf skip) (incf absent)
             (format t "~&  [section-anchors: ~A — ~A skipped]~%" (spec-copies:absent-reason file) key))
            (t
             (incf specs)
             (let* ((env (semantic-env file stylesheet))
                    (doc (and env (document-sections env))))
               (flet ((note (name ok detail)
                        (if ok (incf pass) (incf fail))
                        (when (or verbose (not ok))
                          (format t "~&  ~:[FAIL~;pass~]  section-anchors ~A ~A — ~A~%"
                                  ok key name detail))))
                 (note "derived-non-empty" (plusp (length rows))
                       (format nil "~D derived section(s)" (length rows)))
                 (let ((missing (remove-if (lambda (r) (assoc (second r) doc :test #'string=)) rows)))
                   (note "anchors-exist" (null missing)
                         (if missing
                             (format nil "~D anchor(s) not a section in ~A, first ~A"
                                     (length missing) file (second (first missing)))
                             (format nil "all ~D anchors are sections in ~A" (length rows) file))))
                 (let ((wrong (remove-if (lambda (r)
                                           (let ((hit (assoc (second r) doc :test #'string=)))
                                             (and hit (string= (cadr hit) (first r)))))
                                         rows)))
                   (note "numbers-match" (null wrong)
                         (if wrong
                             (format nil "~D number(s) disagree with the document, first §~A"
                                     (length wrong) (first (first wrong)))
                             (format nil "all ~D numbers match the document" (length rows)))))
                 (let ((wrong (remove-if (lambda (r)
                                           (let ((hit (assoc (second r) doc :test #'string=)))
                                             (and hit (string= (cddr hit) (third r)))))
                                         rows)))
                   (note "titles-match" (null wrong)
                         (if wrong
                             (format nil "~D title(s) disagree with the document, first §~A"
                                     (length wrong) (first (first wrong)))
                             (format nil "all ~D titles match the document" (length rows)))))
                 ;; BOTH DIRECTIONS. The three checks above run
                 ;; derived -> document, so a section ADDED to a re-published
                 ;; REC would be missing from the table and every one of them
                 ;; would still pass — the one-sided-oracle shape this project
                 ;; has a memory entry about: the direction the check cannot
                 ;; see is the direction a defect is rewarded in.
                 (note "complete" (= (length rows) (length doc))
                       (if (= (length rows) (length doc))
                           (format nil "~D derived = ~D numbered sections in the document"
                                   (length rows) (length doc))
                           (format nil "table has ~D, document has ~D — re-run tools/spec-sections.sh"
                                   (length rows) (length doc))))
                 (let ((leftover (remove-if-not (lambda (e) (eq key (second (first e)))) curated)))
                   (note "no-curated-leftover" (null leftover)
                         (if leftover
                             (format nil "~D curated entr~:@P survive for a DERIVED spec — delete them"
                                     (length leftover))
                             "no hand-written entry survives for this spec")))))))))))
    ;; Unverifiable specs are reported, never counted as passing.
    (dolist (key *unverifiable-specs*)
      (let ((n (count key curated :key (lambda (e) (second (first e))))))
        (incf skip)
        (when (or verbose (zerop n))
          (format t "~&  [section-anchors: ~A — ~D curated entr~:@P, NO tracked document, unverifiable]~%"
                  key n))))
    ;; The declared-document vocabulary must name specs that EXIST.
    ;; *DECLARED-DOCUMENTS* maps a surface form found in prose to a spec
    ;; key, and a key with no *SPEC-META* entry resolves to nothing — the
    ;; citation would be routed away from its directory's guess and land
    ;; nowhere, which is strictly worse than not routing it. Cheap to
    ;; check and impossible to notice otherwise.
    (let* ((vocab (let ((v (sym "*DECLARED-DOCUMENTS*" "CL-XML-VOCABULARIES/SPEC-COHESION")))
                    (and v (boundp v) (symbol-value v))))
           (meta (let ((v (sym "*SPEC-META*" "CL-XML-VOCABULARIES/SPEC-COHESION")))
                   (and v (boundp v) (symbol-value v))))
           (orphans (and vocab meta
                         (remove-if (lambda (row) (assoc (cdr row) meta)) vocab))))
      (cond
        ((not (and vocab meta)) (incf skip))
        (t (if (null orphans) (incf pass) (incf fail))
           (when (or verbose orphans)
             (format t "~&  ~:[FAIL~;pass~]  section-anchors declared-vocabulary — ~A~%"
                     (null orphans)
                     (if orphans
                         (format nil "~D surface form(s) name a spec with no *SPEC-META* entry, first ~S -> ~A"
                                 (length orphans) (car (first orphans)) (cdr (first orphans)))
                         (format nil "all ~D surface forms name a known spec" (length vocab))))))))
    ;; Zero-check control: a suite that checks nothing reports pass 0,
    ;; fail 0 and shows GREEN. This session shipped that once already.
    ;; …unless every spec was unchecked because its copy is absent (the
    ;; public snapshot, internal record of 2026-12-01): then nothing COULD be checked, a skip
    (cond ((plusp specs) (incf pass))
          ((and (plusp absent) (= absent (length *checked-specs*)))
           (incf skip)
           (format t "~&  [section-anchors: set-non-empty skipped — every checked spec's copy is absent]~%"))
          (t (incf fail)
             (format t "~&  FAIL  section-anchors set-non-empty — no derived spec was checked at all~%")))
    (values pass fail skip)))
