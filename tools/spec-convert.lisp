;;;; tools/spec-convert.lisp — HTML spec document → tracked XML source.
;;;;
;;;; WHAT THIS IS. The converter behind the `{xml-fix}` header of every
;;;; HTML-shaped document in specs/: given the file W3C (or the RFC
;;;; Editor) serves, produce the XML body this project tracks. Until
;;;; 2026-09-02 that recipe was a shell pipeline over libxml2's HTML
;;;; parser (`xmllint html xmlout`), and it had three measured defects,
;;;; all recorded in the headers it left behind:
;;;;
;;;;   1. libxml2 takes the input encoding from a meta charset and
;;;;      decodes ISO-8859-1 when there is none. XPath 3.1 and XQuery
;;;;      3.1 declare none; the result was mojibake with ZERO warnings
;;;;      and unchanged element and id counts. The shell recipe's answer
;;;;      was a byte-order mark prepended to the input, because macOS
;;;;      xmllint has no input-encoding flag. Here the input is READ
;;;;      under an explicit external format and handed to the parser as
;;;;      characters, so there is nothing for the parser to guess.
;;;;   2. libxml2 lower-cases every attribute name and does not implement
;;;;      HTML5's adjust-SVG-attributes table; XSLT 3.0's one inline
;;;;      <svg> needed three names re-cased by hand. cl-html5-parser is
;;;;      the html5lib tree-construction algorithm and does this itself.
;;;;   3. libxml2 closes only the elements on its own list. The corpus
;;;;      never tripped this — W3C's HTML 4.01 documents close every p,
;;;;      li and dd — but a parser that is wrong only on input we have
;;;;      not met yet is the one-sided oracle. (plump, the other
;;;;      candidate, implements NO implicit end tags: measured 2026-09-02,
;;;;      `<p>one<p>two` nests. See memory
;;;;      reference_html_parsers_for_spec_corpus.)
;;;;
;;;; WHAT IT COSTS. A spec-conforming parser builds the DOM a browser
;;;; would, and that DOM has structure the serialisation left implicit:
;;;; <tbody> around every <tr> that had none, <head> and <body> where
;;;; the source omitted them. The tracked bodies therefore CHANGE on the
;;;; regeneration that adopts this converter, and the diff is enumerated
;;;; per document in its header. Tables in the extraction stylesheets
;;;; are addressed as `//tr[td]`, never `table/tr`, so the derived
;;;; artefacts do not move — asserted by regenerating them. One measured
;;;; deviation of this port from the current WHATWG algorithm: whitespace
;;;; AFTER a closed </caption> is placed INSIDE the caption (the algorithm
;;;; puts it in the table). Whitespace-only; it broke the one exact
;;;; string compare on caption text, tools/b2-arith.xsl, which now
;;;; normalises.
;;;;
;;;; WHAT IT REFUSES: XHTML. A page that begins with an XML declaration
;;;; and an XHTML DOCTYPE (XHTML 1.0, as the SCXML 1.0 and SVG 1.1 pages
;;;; are, SCXML's HTML Tidy's) is XML already, and the HTML5 parser
;;;; misreads it: a self-closing non-void element, Tidy's `<a id="x"/>'
;;;; link target, is
;;;; an OPEN tag to HTML5, so the tree is rebuilt around it and every
;;;; element the parser reopens inside it carries its id again. SCXML 1.0
;;;; did this (internal record of 2026-11-26 F5): a body CHECK called byte-identical, 222 id
;;;; values duplicated, caught only by spec-licence. Such a page is
;;;; tracked by the XML recipe instead, the one specs/svg11-rec2e.xml's
;;;; {xml-fix} header records: the retrieved file with its DOCTYPE removed
;;;; and NOTHING else changed (specs/scxml-rec20150901.xml: the same, each
;;;; nbsp written as U+00A0, its recipe checked by
;;;; internal record of 2026-11-26). CONVERT signals
;;;; XHTML-INPUT on one, naming that recipe (decision of 2026-11-26, internal record of 2026-11-27); an
;;;; XML declaration alone, or an XHTML DOCTYPE without one, is converted
;;;; as before.
;;;;
;;;; THE CONTRACT. CONVERT is a pure function of (bytes, encoding):
;;;; deterministic, so the tracked body IS what it returns, and CHECK
;;;; says so or names the first differing byte. The prose header of a
;;;; tracked file is curated by hand and is NOT produced here; REGENERATE
;;;; keeps the existing header and replaces only the body after it.
;;;;
;;;; Serialisation, so that the output is reviewable against what the
;;;; shell recipe produced: namespace declarations come from the DOM's
;;;; element namespaces (XHTML as the default namespace on the root, SVG
;;;; and MathML declared on their own roots), never from the source's
;;;; xmlns attributes — F&O 3.1 carries 1,142 redundant ones on <span>,
;;;; and c14n discards them either way; every empty element is written
;;;; as <x/>; <style> and <script> content is wrapped in CDATA when it
;;;; contains a character that would otherwise need escaping, as libxml2
;;;; did; attribute values escape the characters XML's attribute-value
;;;; normalisation would otherwise alter; text is UTF-8 with only the
;;;; three markup characters escaped. Not indented: the source's own
;;;; whitespace is the output's whitespace.

;; HARNESS-OS (internal record of 2026-12-15): the harness's operating-system needs, in Lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

(defpackage #:spec-convert
  (:use #:cl)
  (:export #:convert #:convert-file #:*documents* #:document-source
           #:fetch #:regenerate #:check #:body-of #:header-of
           #:stale-retrieval #:xhtml-input))

(in-package #:spec-convert)

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (handler-bind ((warning #'muffle-warning))
    (load-without-reload:load-without-reload :cl-html5-parser)))

;;; ---------------------------------------------------------------
;;; the registry — every HTML-shaped document specs/ tracks

(defparameter *documents*
  '(("functions-and-operators-rec31"
     "https://www.w3.org/TR/2017/REC-xpath-functions-31-20170321/" :utf-8)
    ("serialization-rec31"
     "https://www.w3.org/TR/2017/REC-xslt-xquery-serialization-31-20170321/" :utf-8)
    ("xpath-rec31"  "https://www.w3.org/TR/2017/REC-xpath-31-20170321/"  :utf-8)
    ("xquery-rec31" "https://www.w3.org/TR/2017/REC-xquery-31-20170321/" :utf-8)
    ("xslt-rec30"   "https://www.w3.org/TR/2017/REC-xslt-30-20170608/"   :utf-8)
    ;; Added 2026-09-02, and it is the same Saxon-generated shape as the
    ;; four 2017 RECs above — <!DOCTYPE HTML>, no meta charset, served
    ;; UTF-8 — which is why it is DECLARED here rather than sniffed.
    ("xpath-datamodel-rec31"
     "https://www.w3.org/TR/2017/REC-xpath-datamodel-31-20170321/" :utf-8)
    ;; UTF-8, not ISO-8859-1 as its {xml-fix} header said of the source
    ;; until 2026-09-02: the served file's meta says utf-8 and its 38
    ;; non-breaking spaces are the two-byte UTF-8 form. Decoding it as
    ;; Latin-1 turned each into "Â " — the exact defect this converter
    ;; exists to prevent, caught by the text-length column of the
    ;; adoption measurement (56,640 → 56,861), then made structural by
    ;; CHECK-DECLARED-ENCODING below.
    ("xinclude-rec10"      "https://www.w3.org/TR/2006/REC-xinclude-20061115/"      :utf-8)
    ("xptr-element-rec03"  "https://www.w3.org/TR/2003/REC-xptr-element-20030325/"  :latin-1)
    ("xptr-framework-rec03" "https://www.w3.org/TR/2003/REC-xptr-framework-20030325/" :latin-1)
    ("xptr-xmlns-rec03"    "https://www.w3.org/TR/2003/REC-xptr-xmlns-20030325/"    :latin-1)
    ("rfc3986" "https://www.rfc-editor.org/rfc/rfc3986.html" :utf-8)
    ;; RFC 8089, added 2026-12-15 (internal record of 2026-12-15): the same rfc-editor .html
    ;; shape as RFC 3986 — sibling <pre>s, no DOCTYPE, nbsp the only HTML
    ;; entity. The engine's file: authority rule cites it.
    ("rfc8089" "https://www.rfc-editor.org/rfc/rfc8089.html" :utf-8)
    ;; RELAX NG, added 2026-09-30 (narrative schematron-relaxng-2026-09):
    ;; the four normative OASIS Committee Specifications, DocBook-XSL
    ;; output — the second non-W3C shape after RFC 3986, so like it they
    ;; get their own section-index stylesheet (specs/to-semantic-docbook.xsl)
    ;; and stay out of spec-corpus's W3C-shaped *SPECS*. Dated URLs of
    ;; frozen publications, so CHECK's claim is permanent. OASIS permits
    ;; copies "provided that the above copyright notice and this paragraph
    ;; are included": the notice (div.legalnotice) survives a lossless
    ;; conversion, and tools/spec-licence-check.lisp asserts that it did.
    ("relaxng-spec-20011203"          "https://relaxng.org/spec-20011203.html"          :utf-8)
    ("relaxng-compact-20021121"       "https://relaxng.org/compact-20021121.html"       :utf-8)
    ("relaxng-compatibility-20011203" "https://relaxng.org/compatibility-20011203.html" :utf-8)
    ("relaxng-xsd-20010907"           "https://relaxng.org/xsd-20010907.html"           :utf-8)
    ;; SVG 2 and CSS Transforms 1, added 2026-11-14 (internal record of 2026-11-14): the texts
    ;; the Rust port's svg-syntax readings rely on where they relax SVG 1.1
    ;; (svg11-rec2e.xml, XHTML already, is not here). Both dated Candidate
    ;; Recommendations, both meta charset utf-8; under the W3C Software and
    ;; Document License, so their headers carry its NOTICE.
    ("svg2-cr20261006"
     "https://www.w3.org/TR/2026/CR-SVG2-20261006/single-page.html"          :utf-8)
    ("css-transforms-1-cr20190214"
     "https://www.w3.org/TR/2019/CR-css-transforms-1-20190214/"              :utf-8)
    ;; The XQuery Update Facility 3.0 Working Group Note, added 2026-11-15
    ;; (internal record of 2026-11-15, decisions of 2026-11-15 and 2026-11-10): the Update Facility the engine
    ;; builds, against which qt4tests' upd/ cases are judged. Dated, meta
    ;; charset utf-8, under the W3C Document License.
    ("xquery-update-30-note20170124"
     "https://www.w3.org/TR/2017/NOTE-xquery-update-30-20170124/"            :utf-8)
    ;; The RDF 1.1 Recommendations of 25 February 2014, added 2026-12-08
    ;; (internal record of 2026-12-08, decision of 2026-12-08): ReSpec HTML with a bare DOCTYPE, meta
    ;; charset utf-8. Four are well-formed XML as served, but N-Triples and
    ;; N-Quads carry raw `<http:…>' in script elements, so all six take
    ;; CONVERT, whose CHECK is a function of the retrieval. (The 2013
    ;; SPARQL Recommendations beside them are XHTML and take the XML recipe,
    ;; internal record of 2026-12-08; not here.)
    ("n-triples-rec11"     "https://www.w3.org/TR/2014/REC-n-triples-20140225/"     :utf-8)
    ("n-quads-rec11"       "https://www.w3.org/TR/2014/REC-n-quads-20140225/"       :utf-8)
    ("trig-rec11"          "https://www.w3.org/TR/2014/REC-trig-20140225/"          :utf-8)
    ("rdf-concepts-rec11"  "https://www.w3.org/TR/2014/REC-rdf11-concepts-20140225/" :utf-8)
    ("rdf-semantics-rec11" "https://www.w3.org/TR/2014/REC-rdf11-mt-20140225/"      :utf-8)
    ("rdf-schema-rec11"    "https://www.w3.org/TR/2014/REC-rdf-schema-20140225/"    :utf-8)
    ;; OWL 2 Profiles (Second Edition), REC 11 December 2012, added
    ;; 2026-12-08 (internal record of 2026-12-08, decision of 2026-12-08): MediaWiki-generated XHTML 1.0
    ;; Transitional with NO XML declaration (so not refused as XHTML-INPUT)
    ;; and named HTML entities (&nbsp;, &le;, ...), so not well-formed XML;
    ;; its only self-closed elements are void ones
    ("owl2-profiles-rec2e" "https://www.w3.org/TR/2012/REC-owl2-profiles-20121211/" :utf-8)
    ;; The RDF 1.2 and SPARQL 1.2 W3C drafts, added 2026-12-08 (internal record of 2026-12-08,
    ;; decision of 2026-12-08): ReSpec HTML5, meta charset utf-8, each by its DATED
    ;; "This version" (a TR draft is frozen at its date, unlike the QT4
    ;; editor's drafts below), each held in specs/drafts/register.xml
    ("rdf12-concepts"        "https://www.w3.org/TR/2026/CRD-rdf12-concepts-20261116/"     :utf-8)
    ("rdf12-n-triples"       "https://www.w3.org/TR/2026/WD-rdf12-n-triples-20261122/"     :utf-8)
    ("rdf12-n-quads"         "https://www.w3.org/TR/2026/WD-rdf12-n-quads-20261120/"       :utf-8)
    ("rdf12-turtle"          "https://www.w3.org/TR/2026/WD-rdf12-turtle-20261111/"        :utf-8)
    ("rdf12-trig"            "https://www.w3.org/TR/2026/WD-rdf12-trig-20261126/"          :utf-8)
    ("sparql12-query"        "https://www.w3.org/TR/2026/WD-sparql12-query-20261201/"      :utf-8)
    ("sparql12-update"       "https://www.w3.org/TR/2026/WD-sparql12-update-20261125/"     :utf-8)
    ("sparql12-results-json" "https://www.w3.org/TR/2026/WD-sparql12-results-json-20261119/" :utf-8)
    ("sparql12-results-xml"  "https://www.w3.org/TR/2026/WD-sparql12-results-xml-20261119/"  :utf-8)

    ;; ------------------------------------------------------------------
    ;; THE 4.0 GENERATION, added 2026-09-20 — AND THE URLs ARE NOT DATED.
    ;;
    ;; Every entry above names a FROZEN document: a dated W3C REC (or an
    ;; RFC), so CHECK states a claim that is true today and in ten years
    ;; — the tracked body is CONVERT of what that URL serves. These six
    ;; are QT4 Community Group editor's drafts, and their own "This
    ;; version:" is the SAME undated URL as "Most recent version". There
    ;; is no snapshot to pin, so the claim CHECK makes about them is
    ;; weaker, and saying so is the whole of the difference:
    ;;
    ;;   CHECK WILL FAIL ON THESE ONE DAY, AND THAT IS NOT A DEFECT.
    ;;   It means the draft moved. Each tracked file's {xml-fix} header
    ;;   carries the SHA-256 of the retrieval its body was converted
    ;;   from, which is what distinguishes "upstream moved" (re-run
    ;;   spec-convert.sh, review the diff, re-record the hash) from "the
    ;;   tracked body is wrong" (the hash still matches and CONVERT
    ;;   disagrees — a converter regression).
    ;;
    ;; A check that cannot fail would be the one-sided oracle; a check
    ;; that fails for a knowable reason, with the evidence to name it,
    ;; is the idiom this file was written in.
    ;;
    ;; All six declare `charset=UTF-8` in a meta, so unlike the 2017
    ;; RECs the declaration below is one CHECK-DECLARED-ENCODING can
    ;; hold to the document's own words rather than to the shape of the
    ;; decoded text alone.
    ("xpath-40"     "https://qt4cg.org/specifications/xquery-40/xpath-40.html"  :utf-8)
    ("xquery-40"    "https://qt4cg.org/specifications/xquery-40/xquery-40.html" :utf-8)
    ("xslt-40"      "https://qt4cg.org/specifications/xslt-40/Overview.html"    :utf-8)
    ("functions-and-operators-40"
     "https://qt4cg.org/specifications/xpath-functions-40/Overview.html"        :utf-8)
    ("serialization-40"
     "https://qt4cg.org/specifications/xslt-xquery-serialization-40/Overview.html" :utf-8)
    ("xpath-datamodel-40"
     "https://qt4cg.org/specifications/xpath-datamodel-40/Overview.html"        :utf-8)
    ;; XSLT Streaming 4.0, added 2026-10-17 (the x86-64 Linux machine X41a): where XSLT 4.0's
    ;; streamability rules now live; the same QT4 CG shape as the six above
    ("xslt-streaming-40"
     "https://qt4cg.org/specifications/xslt-streaming-40/Overview.html"        :utf-8)
    ;; EXPath Binary 4.0 and File 4.0, added 2026-12-10 (internal record of 2026-12-10, decision
    ;; 2382): the QT4 CG drafts src/expath/ implements by default, the same
    ;; undated shape as the seven above, so each header carries its SHA-256.
    ;; Their 1.0 modules are XHTML 1.0 and take the XML recipe
    ;; (internal record of 2026-12-10); not here.
    ("expath-binary-40"
     "https://qt4cg.org/specifications/expath-binary-40/Overview.html"         :utf-8)
    ("expath-file-40"
     "https://qt4cg.org/specifications/expath-file-40/Overview.html"           :utf-8)
    ;; The Unicode Standard 18.0.0, chapter 3 (internal record of 2026-12-10, decision of 2026-12-10): the
    ;; version of the engine's tables, whose 3.9 the octets meet reads by.
    ;; Versioned, so frozen like a dated REC; Astro HTML, meta charset UTF-8
    ("unicode-18-ch03"
     "https://www.unicode.org/versions/Unicode18.0.0/core-spec/chapter-3/"    :utf-8)
    ;; The terms the five documents above (and the two EXPath 1.0 modules)
    ;; name, added 2026-12-10 (internal record of 2026-12-10, decision of 2026-12-10): the W3C Community
    ;; Final Specification Agreement (Binary 1.0) and Contributor License
    ;; Agreement (File 1.0), each with its deed, and the Unicode Terms of
    ;; Use (the chapter's footer). UNDATED pages, edited in place, so each
    ;; header carries its SHA-256; meta charset UTF-8 in all five
    ("w3c-cg-final-agreement"
     "https://www.w3.org/community/about/agreements/final/"                   :utf-8)
    ("w3c-cg-final-deed"
     "https://www.w3.org/community/about/agreements/fsa-deed/"                :utf-8)
    ("w3c-cg-cla"
     "https://www.w3.org/community/about/agreements/cla/"                     :utf-8)
    ("w3c-cg-cla-deed"
     "https://www.w3.org/community/about/agreements/cla-deed/"                :utf-8)
    ("unicode-terms-of-use"
     "https://www.unicode.org/copyright.html"                                 :utf-8))
  "(KEY SOURCE-URL INPUT-ENCODING) for each document whose tracked body
   is CONVERT of the retrieved file. The XHTML 1.0 and ReSpec documents
   are not here: they are XML already and their recipe is a DOCTYPE
   removal, recorded in their own headers. The encoding is DECLARED per
   document rather than sniffed, which is the whole point: the XPointer
   three are served as ISO-8859-1, XInclude and the 2017 RECs as UTF-8
   with, in two of the latter, no meta charset to say so. Declared can
   still be wrong, so CHECK-DECLARED-ENCODING holds each declaration to
   the document's own meta and to the shape of the decoded text.

   The URL is DATED for every entry but the six 4.0 drafts, whose
   sources are edited in place; see the comment above them for what
   CHECK can and cannot claim about those.")

(defun document-source (key)
  (or (find key *documents* :key #'first :test #'string=)
      (error "spec-convert: no registered source for ~S" key)))

;;; ---------------------------------------------------------------
;;; serialisation

(defparameter +xhtml+ "http://www.w3.org/1999/xhtml")
(defparameter +xml+ "http://www.w3.org/XML/1998/namespace")
(defparameter +xmlns+ "http://www.w3.org/2000/xmlns/")
(defparameter +xlink+ "http://www.w3.org/1999/xlink")

(defparameter *known-prefixes*
  `((,+xlink+ . "xlink") (,+xml+ . "xml")
    ("http://www.w3.org/2000/svg" . "svg")
    ("http://www.w3.org/1998/Math/MathML" . "math"))
  "Attribute namespaces are the only ones that need a PREFIX (element
   namespaces are declared as the default on their root). The parser
   assigns xlink/xml/xmlns to attributes in foreign content; anything
   else is an error we would rather see than invent a prefix for.")

(defparameter *cdata-elements* '("style" "script")
  "Raw-text elements whose content libxml2 wrapped in CDATA; kept so a
   reviewer diffing old against new sees content, not escaping.")

(defvar *dropped-characters* 0
  "C0 control characters a text node carried that XML 1.0 forbids
   (anything below U+0020 other than TAB, LF, CR). HTML permits them;
   an XML parser rejects the document. Dropped, and counted so the
   report can say so.")

(defun xml-char-p (c)
  (let ((code (char-code c)))
    (or (>= code 32) (= code 9) (= code 10) (= code 13))))

(defun write-text (string stream)
  (loop for c across string
        do (case c
             (#\& (write-string "&amp;" stream))
             (#\< (write-string "&lt;" stream))
             (#\> (write-string "&gt;" stream))
             (t (if (xml-char-p c) (write-char c stream) (incf *dropped-characters*))))))

(defun write-attribute-value (string stream)
  (loop for c across string
        do (case c
             (#\& (write-string "&amp;" stream))
             (#\< (write-string "&lt;" stream))
             (#\" (write-string "&quot;" stream))
             (#\Newline (write-string "&#10;" stream))
             (#\Tab (write-string "&#9;" stream))
             (#\Return (write-string "&#13;" stream))
             (t (if (xml-char-p c) (write-char c stream) (incf *dropped-characters*))))))

(defun write-cdata (string stream)
  "CDATA, splitting on any `]]>` so the section cannot be closed early."
  (write-string "<![CDATA[" stream)
  (loop with start = 0
        for pos = (search "]]>" string :start2 start)
        while pos
        do (write-string string stream :start start :end (+ pos 2))
           (write-string "]]><![CDATA[" stream)
           (setf start (+ pos 2))
        finally (write-string string stream :start start))
  (write-string "]]>" stream))

(defun write-comment (string stream)
  "An XML comment may not contain `--` or end in `-`; HTML's may. The
   corpus has none that do (checked on every document below), so this
   substitutes and counts rather than silently emitting an unparseable
   file."
  (write-string "<!--" stream)
  (let ((fixed (loop with s = string
                     for pos = (search "--" s)
                     while pos
                     do (setf s (concatenate 'string (subseq s 0 (1+ pos)) " " (subseq s (1+ pos))))
                        (incf *dropped-characters*)
                     finally (return s))))
    (write-string fixed stream)
    (when (and (plusp (length fixed)) (char= (char fixed (1- (length fixed))) #\-))
      (write-char #\Space stream)))
  (write-string "-->" stream))

(defun attributes-in-source-order (node)
  "The parser hands attributes back newest-first; the source order is
   what a reviewer comparing against the retrieved file expects."
  (let ((acc '()))
    (html5-parser:element-map-attributes
     (lambda (name ns value) (push (list name ns value) acc)) node)
    acc))

(defun element-children-p (node)
  (let ((any nil))
    (html5-parser:element-map-children (lambda (c) (declare (ignore c)) (setf any t)) node)
    any))

(defun write-element (node stream parent-ns)
  (let* ((name (html5-parser:node-name node))
         (ns (html5-parser:node-namespace node))
         (attrs (attributes-in-source-order node))
         (declared-prefixes '()))
    (write-char #\< stream)
    (write-string name stream)
    (unless (equal ns parent-ns)
      (format stream " xmlns=\"~A\"" ns))
    (dolist (a attrs)
      (destructuring-bind (aname ans value) a
        (cond
          ;; the source's own declarations: ours come from the DOM
          ((or (equal ans +xmlns+) (string= aname "xmlns")
               (and (> (length aname) 6) (string= (subseq aname 0 6) "xmlns:")))
           nil)
          ((null ans)
           (format stream " ~A=\"" aname) (write-attribute-value value stream) (write-char #\" stream))
          (t
           (let ((prefix (cdr (assoc ans *known-prefixes* :test #'string=))))
             (unless prefix (error "spec-convert: attribute ~A in unknown namespace ~A" aname ans))
             (unless (or (equal ans +xml+) (member prefix declared-prefixes :test #'string=))
               (format stream " xmlns:~A=\"~A\"" prefix ans)
               (push prefix declared-prefixes))
             ;; the parser already spells foreign-content names prefixed
             (let ((local (let ((p (position #\: aname))) (if p (subseq aname (1+ p)) aname))))
               (format stream " ~A:~A=\"" prefix local)
               (write-attribute-value value stream) (write-char #\" stream)))))))
    (cond
      ((not (element-children-p node)) (write-string "/>" stream))
      (t
       (write-char #\> stream)
       (let ((cdata (and (equal ns +xhtml+) (member name *cdata-elements* :test #'string=))))
         (html5-parser:element-map-children
          (lambda (child) (write-node child stream ns cdata)) node))
       (format stream "</~A>" name)))))

(defun write-node (node stream parent-ns &optional cdata)
  (ecase (html5-parser:node-type node)
    (:element (write-element node stream parent-ns))
    (:text (let ((s (html5-parser:node-value node)))
             (if (and cdata (find-if (lambda (c) (member c '(#\< #\& #\>))) s))
                 (write-cdata s stream)
                 (write-text s stream))))
    (:comment (write-comment (html5-parser:node-value node) stream))
    (:document-type nil)))

(defun serialize-document (doc stream)
  (write-string "<?xml version=\"1.0\" encoding=\"UTF-8\"?>" stream)
  (terpri stream)
  (html5-parser:element-map-children (lambda (child) (write-node child stream nil)) doc)
  (terpri stream))

;;; ---------------------------------------------------------------
;;; the function

(defun read-file-as-string (path encoding)
  (with-open-file (in path :external-format encoding :element-type 'character)
    (let* ((buf (make-string (file-length in)))
           (n (read-sequence buf in)))
      (subseq buf 0 n))))

(define-condition xhtml-input (error)
  ((doctype :initarg :doctype :reader xhtml-input-doctype))
  (:report
   (lambda (c stream)
     (format stream "spec-convert: the input begins with an XML declaration and an XHTML DOCTYPE (~A). It is XHTML, which CONVERT's HTML5 parser misreads: a self-closing non-void element (HTML Tidy's <a id=\"...\"/>) is an open tag to it, the tree is rebuilt around it and ids are duplicated (internal record of 2026-11-26 F5). Track it by the XML recipe instead, specs/svg11-rec2e.xml's: the retrieved file with its DOCTYPE removed and nothing else changed (specs/scxml-rec20150901.xml: the same, nbsp written as U+00A0), the recipe in its {xml-fix} header."
             (xhtml-input-doctype c))))
  (:documentation
   "CONVERT's refusal of an XHTML page (decision of 2026-11-26, internal record of 2026-11-27): an
    ERROR of its own type, so a caller can tell `this input wants the XML
    recipe' from a converter fault."))

(defun xhtml-doctype (html)
  "The DOCTYPE declaration's text when HTML (a string, after an optional
   U+FEFF) begins with an XML declaration and then, after whitespace, a
   DOCTYPE for html whose public identifier names XHTML (`//DTD XHTML',
   every XHTML 1.0, 1.1, Basic and +RDFa DTD's); NIL otherwise. Only the
   two together are XHTML's signature: an XML declaration before an HTML5
   or HTML 4.01 DOCTYPE, or an XHTML DOCTYPE with no declaration, is a
   page CONVERT reads as it always has."
  (let* ((n (length html))
         (i (if (and (plusp n) (char= (char html 0) (code-char #xFEFF))) 1 0))
         (space-p (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))))
    (when (and (<= (+ i 6) n)
               (string= "<?xml" html :start2 i :end2 (+ i 5))
               (funcall space-p (char html (+ i 5))))
      (let* ((decl-end (search "?>" html :start2 i))
             (j (and decl-end (position-if-not space-p html :start (+ decl-end 2))))
             (k (and j (<= (+ j 9) n) (string-equal "<!DOCTYPE" html :start2 j :end2 (+ j 9))
                     (position-if-not space-p html :start (+ j 9)))))
        (when (and k (<= (+ k 4) n) (string-equal "html" html :start2 k :end2 (+ k 4)))
          (let ((doctype (subseq html j (or (position #\> html :start j) n))))
            (when (search "//DTD XHTML" doctype)
              doctype)))))))

(defun convert (html)
  "HTML as a STRING (already decoded) → the XML body as a string, and a
   second value: the count of characters dropped or altered because XML
   cannot carry them (0 for every document in the corpus). An XHTML page
   (XHTML-DOCTYPE) is refused, XHTML-INPUT, before it is parsed: its
   recipe is the XML one (the file's header)."
  (let ((doctype (xhtml-doctype html)))
    (when doctype (error 'xhtml-input :doctype doctype)))
  (let ((*dropped-characters* 0)
        (doc (html5-parser:parse-html5 html)))
    (values (with-output-to-string (out) (serialize-document doc out))
            *dropped-characters*)))

(defun meta-charset (text)
  "The charset the document's own <meta> announces, lower-cased, or NIL.
   Looked for in the first 4 KB, where HTML puts it; the value is a
   claim about the bytes, and CHECK-DECLARED-ENCODING holds our
   declaration to it."
  (let* ((head (subseq text 0 (min 4096 (length text))))
         (pos (search "charset=" (string-downcase head))))
    (when pos
      (let* ((start (+ pos 8))
             (start (if (and (< start (length head)) (char= (char head start) #\")) (1+ start) start))
             (end (position-if-not (lambda (c) (or (alphanumericp c) (char= c #\-) (char= c #\_)))
                                   head :start start)))
        (string-downcase (subseq head start end))))))

(defun encoding-names (encoding)
  (ecase encoding
    (:utf-8 '("utf-8" "utf8"))
    (:latin-1 '("iso-8859-1" "latin-1" "latin1" "iso8859-1" "us-ascii" "ascii"))))

(defun check-declared-encoding (text encoding path)
  "Two ways a DECLARED encoding can still be wrong, both made loud:

   (1) The document's meta charset disagrees with it. That is a claim
       against a claim; the meta is the author's and wins, so this is an
       error naming both.
   (2) The bytes were UTF-8 and the declaration said Latin-1: every
       non-ASCII character then decodes as two — a `Â` or `Ã` followed
       by a character in U+0080..U+00BF, the signature of UTF-8 lead and
       continuation bytes read as single characters. XInclude 1.0 did
       exactly this on 2026-09-02 (38 non-breaking spaces became `Â `)
       and nothing but a text-length column noticed. Counted; an error
       when found, because no W3C document spells `Â ` on purpose."
  (let ((meta (meta-charset text)))
    (when (and meta (not (member meta (encoding-names encoding) :test #'string=)))
      (error "spec-convert: ~A declares charset ~S in its meta but was read as ~S"
             path meta encoding)))
  (when (eq encoding :latin-1)
    (let ((signatures (loop for i from 0 below (1- (length text))
                            count (and (member (char text i) '(#\Â #\Ã))
                                       (<= #x80 (char-code (char text (1+ i))) #xBF)))))
      (when (plusp signatures)
        (error "spec-convert: ~A read as Latin-1 shows ~D UTF-8 lead/continuation pairs — the bytes are UTF-8"
               path signatures)))))

(defun convert-file (path &key (encoding :utf-8))
  "CONVERT of PATH read under ENCODING — declared, never sniffed, and
   checked against the document's own charset claim."
  (let ((text (read-file-as-string path encoding)))
    (check-declared-encoding text encoding path)
    (convert text)))

;;; ---------------------------------------------------------------
;;; the tracked file: header + body

(defun spec-dir ()
  (merge-pathnames "specs/" (asdf:system-source-directory :cl-xml-vocabularies)))

(defun tracked-path (key)
  (merge-pathnames (concatenate 'string key ".xml") (spec-dir)))

(defun split-tracked (text)
  "A tracked file is: the XML declaration, the curated `{xml-fix} Source:`
   comment, then the body the converter produced. Returns (values HEADER
   BODY) where HEADER includes its trailing newline and BODY starts at
   the first byte after it — so REGENERATE can keep the one and replace
   the other, and CHECK can compare the other alone."
  (let* ((open (search "<!--{xml-fix} Source:" text))
         (close (and open (search "-->" text :start2 open))))
    (unless close (error "spec-convert: no {xml-fix} Source header in the tracked file"))
    (let ((end (+ close 3)))
      (when (and (< end (length text)) (char= (char text end) #\Newline)) (incf end))
      (values (subseq text 0 end) (subseq text end)))))

(defun header-of (key)
  (nth-value 0 (split-tracked (read-file-as-string (tracked-path key) :utf-8))))

(defun body-of (key)
  (nth-value 1 (split-tracked (read-file-as-string (tracked-path key) :utf-8))))

(defun body-after-declaration (converted)
  "The converter's output minus its own XML declaration line, which the
   tracked file carries once, ABOVE the header."
  (let ((nl (position #\Newline converted)))
    (subseq converted (1+ nl))))

(defun retrieved-path (key)
  "Where a retrieval of KEY is kept: specs/retrieved/KEY.html, gitignored.
   The tracked artefact is the CONVERSION; the retrieval is a cache that
   FETCH fills and that CHECK, REGENERATE and the html5-navigator
   differential read when it is present."
  (merge-pathnames (concatenate 'string "retrieved/" key ".html") (spec-dir)))

(defun stale-retrieval (key &optional (path (retrieved-path key)))
  "NIL when PATH is the retrieval KEY's tracked body was converted from,
   or when the tracked header records no SHA-256 to tell (every frozen
   REC); otherwise (values GOT RECORDED), the two SHA-256s in hex.

   Added 2026-10-19 (afl-i82): the 13 October drafts replaced the six
   4.0 tracked bodies, but specs/retrieved/ is a gitignored CACHE, so a
   machine that fetched on 2026-09-20 still held those pages and
   spec-corpus's route-agreement compared two different documents — six
   `differ at char N' failures that said nothing about the transform.
   The header's hash is what the {xml-fix} comment says tells `upstream
   moved' from `the tracked body is wrong'; this is where it is read."
  (let* ((header (header-of key))
         (at (search "sha256" header))
         (start (and at (position-if (lambda (c) (digit-char-p c 16)) header
                                     :start (+ at 6))))
         (recorded (and start (<= (+ start 64) (length header))
                        (string-downcase (subseq header start (+ start 64))))))
    (when (and recorded (probe-file path))
      ;; the digest in Lisp (HARNESS-OS, internal record of 2026-12-15), not shasum's
      (let ((got (harness-os:file-sha256 path)))
        (unless (string= got recorded)
          (values got recorded))))))

(defun retrieved-or-fetched (key)
  "The retrieval of KEY on disk, fetched first if absent."
  (let ((p (retrieved-path key)))
    (if (probe-file p) p (fetch key))))

(defun fetch (key &key (into (retrieved-path key)))
  "Retrieve KEY's dated URL with curl into INTO (the retrieval cache by
   default); returns the path."
  (destructuring-bind (k url enc) (document-source key)
    (declare (ignore k enc))
    (ensure-directories-exist into)
    (let ((p (sb-ext:run-program "curl" (list "-sSL" "-o" (namestring into) url)
                                 :search t :output nil :error *error-output*)))
      (unless (zerop (sb-ext:process-exit-code p))
        (error "spec-convert: curl exited ~D fetching ~A" (sb-ext:process-exit-code p) url)))
    into))

(defun regenerate (key &key (source (retrieved-or-fetched key)) (write t))
  "Rebuild KEY's tracked file: its existing header, then CONVERT of
   SOURCE (the retrieved file; fetched when not given). Returns the new
   file text; writes it unless WRITE is NIL."
  (destructuring-bind (k url enc) (document-source key)
    (declare (ignore k url))
    (multiple-value-bind (converted dropped) (convert-file source :encoding enc)
      (let* ((header (header-of key))
             (text (concatenate 'string header (body-after-declaration converted))))
        (when write
          (with-open-file (out (tracked-path key) :direction :output :if-exists :supersede
                                                 :external-format :utf-8)
            (write-string text out)))
        (format t "~&~A: ~:[unchanged~;WRITTEN~] (~D character~:P dropped)~%"
                key write dropped)
        text))))

(defun check (key &key (source (retrieved-or-fetched key)))
  "The runnable claim: is KEY's tracked body byte-for-byte what CONVERT
   makes of SOURCE? Returns T, or NIL and a message naming the first
   differing position."
  (destructuring-bind (k url enc) (document-source key)
    (declare (ignore k url))
    (let ((want (body-of key))
          (got (body-after-declaration (convert-file source :encoding enc))))
      (if (string= want got)
          (values t (format nil "~A: body byte-identical (~D bytes)" key (length want)))
          (values nil (format nil "~A: differs at byte ~D of ~D/~D"
                              key (or (mismatch want got) -1) (length want) (length got)))))))
