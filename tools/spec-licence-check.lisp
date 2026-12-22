;;;; tools/spec-licence-check.lisp — every third-party file in specs/ still
;;;; carries the notice its licence requires, and no file in specs/ is
;;;; unaccounted for.
;;;; Since 2026-10-22 also: every item of third-party material tracked
;;;; OUTSIDE specs/ carries its provenance or notice and is named in NOTICE
;;;; (*THIRD-PARTY*), and every corpus data/corpora.sexp pins is listed in
;;;; NOTICE (CORPUS-FINDINGS).
;;;;
;;;; WHY. The documents in specs/ are here only because their licences
;;;; permit a copy ON CONDITION that a notice travels with it: the OASIS
;;;; Committee Specifications (RELAX NG) "provided that the above copyright
;;;; notice and this paragraph are included"; the W3C Document License a
;;;; link to the original, the pre-existing copyright notice and the STATUS;
;;;; the W3C Software and Document License the full text of its NOTICE and a
;;;; statement of changes; BCP 78 the IETF's full copyright statement. The
;;;; conversions are lossless, so the notices survive today — but nothing
;;;; ASSERTED it, and a converter change that trimmed front matter, or a
;;;; hand edit of a tracked body, would remove the condition under which
;;;; the copy may exist, silently. The check began (2026-09-30) with the
;;;; four OASIS rows; it was generalized 2026-10-09 when specs/xqueryx-31.xsd
;;;; arrived WITHOUT a notice and nothing noticed — hence COMPLETENESS: every
;;;; file in specs/ is either licensed (and checked) or exempt (with a
;;;; reason), and a file that is neither fails.
;;;;
;;;; HOW. XPath over the tracked file (the engine's own, through an XSLT text
;;;; transform) — never a text search over its markup. Each licence names
;;;; REQUIREMENTS; each requirement is a LOCATOR (an XPath yielding candidate
;;;; notice items: elements for xml/xhtml, the joined leading comments for a
;;;; schema) and the PHRASES one candidate must carry, all of them, in its
;;;; normalized text (with any @href values beneath it appended, so a link's
;;;; target counts). A file passes when every requirement of its licence
;;;; finds at least one such candidate. NOTICE-COUNTS is the one owner of
;;;; "does this file carry its licence's notice".

;; SPEC-COPIES (tools/spec-copies.lisp, internal record of 2026-12-01): a row whose spec copy this
;; tree lacks is a skip naming it
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-COPIES")
    (asdf:load-system "cl-xml-vocabularies/spec-copies")))

(defpackage #:spec-licence-check
  (:use #:cl)
  (:export #:check #:*licensed* #:*exempt* #:*conditions* #:*root*
           #:restricted-text-findings #:*restricted-text-allowed*))

(in-package #:spec-licence-check)

(defparameter *root* nil
  "The checkout whose specs/ is checked; NIL means the cl-xml-vocabularies
   system's source directory. Bind it to check another tree (a worktree, or
   a scratch copy under falsification).")

(defparameter *licensed*
  '(;; OASIS Committee Specifications (relaxng.org), 2001-2002.
    ("relaxng-spec-20011203.xml"          :oasis)
    ("relaxng-compact-20021121.xml"       :oasis)
    ("relaxng-compatibility-20011203.xml" :oasis)
    ("relaxng-xsd-20010907.xml"           :oasis)
    ;; W3C Recommendations, W3C Document License.
    ("functions-and-operators-rec20.xml"  :w3c-document)
    ("functions-and-operators-rec30.xml"  :w3c-document)
    ("functions-and-operators-rec31.xml"  :w3c-document)
    ("rdf-xml-rec11.xml"                  :w3c-document)
    ("serialization-rec31.xml"            :w3c-document)
    ("sparql-query-rec11.xml"             :w3c-document)
    ("sparql-update-rec11.xml"            :w3c-document)
    ("turtle-rec11.xml"                   :w3c-document)
    ("xinclude-rec10.xml"                 :w3c-document)
    ("xlink-rec11.xml"                    :w3c-document)
    ("xml-10-rec5e.xml"                   :w3c-document)
    ("xml-11-rec2e.xml"                   :w3c-document)
    ("xml-names-rec3e.xml"                :w3c-document)
    ("xml-names11-rec2e.xml"              :w3c-document)
    ("xmlschema11-1-rec.xml"              :w3c-document)
    ("xmlschema11-2-rec.xml"              :w3c-document)
    ("xpath-datamodel-rec31.xml"          :w3c-document)
    ("xpath-rec20-2e.xml"                 :w3c-document)
    ("xpath-rec31.xml"                    :w3c-document)
    ("xptr-element-rec03.xml"             :w3c-document)
    ("xptr-framework-rec03.xml"           :w3c-document)
    ("xptr-xmlns-rec03.xml"               :w3c-document)
    ("xquery-rec31.xml"                   :w3c-document)
    ("xslt-rec20.xml"                     :w3c-document)
    ("xslt-rec30.xml"                     :w3c-document)
    ("xforms-rec11.xml"                   :w3c-document)
    ;; SVG 1.1 (Second Edition), the single-page edition (internal record of 2026-11-14).
    ("svg11-rec2e.xml"                    :w3c-document)
    ;; SCXML 1.0, the W3C Recommendation of 1 September 2015 (internal record of 2026-11-26).
    ("scxml-rec20150901.xml"              :w3c-document)
    ;; The SPARQL 1.1 (21 March 2013) and RDF 1.1 (25 February 2014)
    ;; Recommendations of internal record of 2026-12-08's census (decision of 2026-12-08).
    ("sparql-results-json-rec11.xml"      :w3c-document)
    ("sparql-results-xml-rec2e.xml"       :w3c-document)
    ("sparql-results-csv-tsv-rec11.xml"   :w3c-document)
    ("sparql-entailment-rec11.xml"        :w3c-document)
    ("sparql-federated-query-rec11.xml"   :w3c-document)
    ("n-triples-rec11.xml"                :w3c-document)
    ("n-quads-rec11.xml"                  :w3c-document)
    ("trig-rec11.xml"                     :w3c-document)
    ("rdf-concepts-rec11.xml"             :w3c-document)
    ("rdf-semantics-rec11.xml"            :w3c-document)
    ("rdf-schema-rec11.xml"               :w3c-document)
    ;; OWL 2 Profiles (Second Edition), REC 2012 (internal record of 2026-12-08, decision of 2026-12-08)
    ("owl2-profiles-rec2e.xml"            :w3c-document)
    ;; SVG 2 (CR 2026) and CSS Transforms 1 (CR 2019), internal record of 2026-11-14: the
    ;; "permissive document license" both link is the W3C Software and
    ;; Document License, its 2023 and 2015 versions respectively, so the
    ;; NOTICE and a statement of changes are in each {xml-fix} header.
    ("svg2-cr20261006.xml"                :w3c-software-document-2023)
    ("css-transforms-1-cr20190214.xml"    :w3c-software-document)
    ;; The RDF 1.2 and SPARQL 1.2 W3C drafts (internal record of 2026-12-08, decision of 2026-12-08): the
    ;; "permissive document license" is the 2023 W3C Software and Document
    ;; License, as SVG 2's; the NOTICE and the statement of changes in each
    ;; {xml-fix} header. Their retrieved HTML under specs/drafts/ is
    ;; licensed through these, its converted twins (%DRAFT-ROWS).
    ("rdf12-concepts.xml"                 :w3c-software-document-2023)
    ("rdf12-n-triples.xml"                :w3c-software-document-2023)
    ("rdf12-n-quads.xml"                  :w3c-software-document-2023)
    ("rdf12-turtle.xml"                   :w3c-software-document-2023)
    ("rdf12-trig.xml"                     :w3c-software-document-2023)
    ("sparql12-query.xml"                 :w3c-software-document-2023)
    ("sparql12-update.xml"                :w3c-software-document-2023)
    ("sparql12-results-json.xml"          :w3c-software-document-2023)
    ("sparql12-results-xml.xml"           :w3c-software-document-2023)
    ;; XQuery Update Facility 3.0, the Working Group Note of 2017
    ;; (internal record of 2026-11-15): the W3C Document License's notice, as the RECs'
    ("xquery-update-30-note20170124.xml"  :w3c-document)
    ;; XForms 2.0, the XForms Users Community Group's live wiki draft
    ;; (2026-10-15): the W3C document notice, but a wiki page has no "This
    ;; version" row and no Status h2 — its permanent link and its status
    ;; div stand for them.
    ("xforms-20.xml"                      :w3c-community-group-wiki)
    ;; QT4 Community Group Editor's Drafts (qt4cg.org): "Standard W3C
    ;; copyright and patent conditions apply" — the W3C document notice plus
    ;; that status paragraph.
    ("functions-and-operators-40.xml"     :w3c-community-group)
    ("serialization-40.xml"               :w3c-community-group)
    ("xpath-40.xml"                       :w3c-community-group)
    ("xpath-datamodel-40.xml"             :w3c-community-group)
    ("xquery-40.xml"                      :w3c-community-group)
    ("xslt-40.xml"                        :w3c-community-group)
    ("xslt-streaming-40.xml"              :w3c-community-group)
    ;; The EXPath 4.0 drafts on qt4cg.org (internal record of 2026-12-10, decision of 2026-12-10): the
    ;; W3C copyright paragraph linking the document licence as its "document
    ;; use" rules, This version and a Status h2, but NOT the "Standard W3C
    ;; copyright and patent conditions apply" paragraph the seven above
    ;; carry (measured), so the W3C Document License's three conditions
    ("expath-binary-40.xml"               :w3c-document)
    ("expath-file-40.xml"                 :w3c-document)
    ;; The EXPath 1.0 modules (internal record of 2026-12-10): published by the EXPath Community
    ;; Group under a W3C Community agreement (Binary the FSA, File the CLA),
    ;; their copyright paragraph naming and linking it; internal record of 2026-12-10 holds each
    ;; to the agreement it names, tracked beside it (*TERMS*)
    ("expath-binary-10.xml"               :expath-community-group-fsa)
    ("expath-file-10.xml"                 :expath-community-group-cla)
    ;; The Unicode Standard 18.0.0, chapter 3 (internal record of 2026-12-10): its footer's
    ;; copyright line and its link to the Unicode Terms of Use
    ("unicode-18-ch03.xml"                :unicode-terms-of-use)
    ;; The terms those copies name (internal record of 2026-12-10, decision of 2026-12-10), each under
    ;; its own notice: the W3C pages' footer, linking the W3C Document
    ;; License as their "permissive license", and their canonical link; the
    ;; Unicode Terms' own copyright line
    ("w3c-cg-final-agreement.xml"         :w3c-web-page)
    ("w3c-cg-final-deed.xml"              :w3c-web-page)
    ("w3c-cg-cla.xml"                     :w3c-web-page)
    ("w3c-cg-cla-deed.xml"                :w3c-web-page)
    ("unicode-terms-of-use.xml"           :unicode-website)
    ;; W3C schema and stylesheet (XQueryX 3.1), W3C Software and Document
    ;; License; the stylesheet is arrow 4's oracle (step 4).
    ("xqueryx-31.xsd"                     :w3c-software-document)
    ("xqueryx-31.xsl"                     :w3c-software-document)
    ;; IETF RFC (2005), BCP 78.
    ("rfc3986.xml"                        :ietf-bcp78)
    ;; IETF RFC (2017), BCP 78 under the IETF Trust's Legal Provisions.
    ("rfc8089.xml"                        :ietf-trust-tlp))
  "(PATH LICENCE) for each third-party file under specs/ (PATH relative to
   specs/) copied under a licence whose condition is that its notice travels
   with the copy. LICENCE keys *CONDITIONS*.")

(defparameter *exempt*
  '(("to-semantic-xhtml.xsl"   "first-party: this project's spec-raising stylesheet")
    ("to-semantic-docbook.xsl" "first-party: this project's DocBook section-index stylesheet")
    ("to-semantic-rfc.xsl"     "first-party: this project's RFC section-index stylesheet")
    ("to-semantic-unicode.xsl" "first-party: this project's Unicode core-spec chapter stylesheet (internal record of 2026-12-10)")
    ("verify.xq"               "first-party: this project's invariant checker for to-semantic-xhtml.xsl")
    ;; internal record of 2026-10-31: the register of held draft revisions; the drafts it
    ;; names are licensed through it (%DRAFT-ROWS), not listed here
    ("drafts/register.xml"     "first-party: this project's register of held spec revisions")
    ("drafts/register.rnc"     "first-party: the register's grammar"))
  "(PATH REASON) for each file under specs/ that carries no third-party
   licence. A file in specs/ that is in neither this list nor *LICENSED*
   fails the completeness check.")

(defparameter *w3c-document-requirements*
  '((:copyright "//*:p[tokenize(@class, '\\s+') = 'copyright']"
     "Copyright ©" "W3C®" "Consortium/Legal/copyright-documents")
    (:original "//*:dt[starts-with(normalize-space(.), 'This version')]/following-sibling::*:dd[1]"
     "://")
    (:status "//*:h2[starts-with(lower-case(normalize-space(.)), 'status of this document')]"))
  "The W3C Document License's conditions on a copy: \"The pre-existing
   copyright notice of the original author\" (the copyright paragraph, linking
   the licence), \"A link or URL to the original W3C document\" (This
   version), and \"If it exists, the STATUS of the W3C document\".")

(defparameter *conditions*
  `((:oasis
     (:notice "//*:div[tokenize(@class, '\\s+') = 'legalnotice']"
      "Copyright"
      "The Organization for the Advancement of Structured Information Standards [OASIS]"
      "provided that the above copyright notice and this paragraph are included on all such copies and derivative works"))
    (:w3c-document ,@*w3c-document-requirements*)
    (:w3c-community-group
     ,@*w3c-document-requirements*
     (:cg-status "//*:p"
      "W3C Community Group" "Standard W3C copyright and patent conditions apply"))
    (:w3c-community-group-wiki
     (:copyright "//*:p" "Copyright ©" "W3C®" "Consortium/Legal/copyright-documents")
     (:original "//*:div[tokenize(@class, '\\s+') = 'printfooter']"
      "Retrieved from" "oldid=")
     (:status "//*:div[normalize-space() = 'Status of this Document']/following-sibling::*:div[1]"
      "This is a live wiki document"))
    (:w3c-software-document
     (:notice "string-join(/comment()[following-sibling::*], ' ')"
      ;; a statement of changes / of derivation, with the copyright line …
      "Copyright" "W3C" "includes material copied from or derived from"
      ;; … the licence …
      "https://www.w3.org/Consortium/Legal/2015/copyright-software-and-document"
      ;; … and its condition 1, "The full text of this NOTICE in a location
      ;; viewable to users": the NOTICE's opening sentence stands for it.
      "By obtaining and/or copying this work, you (the licensee) agree that you have read, understood"))
    ;; The same licence's 2023 version (in effect since 2023-01-01), which a
    ;; W3C document published since links as its "permissive document
    ;; license": the same three conditions, its own URL (internal record of 2026-11-14).
    (:w3c-software-document-2023
     (:notice "string-join(/comment()[following-sibling::*], ' ')"
      "Copyright" "World Wide Web Consortium" "includes material copied from or derived from"
      "https://www.w3.org/copyright/software-license-2023/"
      "By obtaining and/or copying this work, you (the licensee) agree that you have read, understood"))
    ;; The EXPath Community Group's 1.0 modules (internal record of 2026-12-10): the copyright
    ;; paragraph naming the group and the W3C Community agreement it
    ;; published under (FSA or CLA), linked; This version; the Status h2,
    ;; numbered ("1 Status of this document"), hence contains, not
    ;; starts-with. internal record of 2026-12-10 tracked the agreements (*TERMS*) and splits
    ;; the condition by the one each copy names: its copyright paragraph
    ;; must name and link THAT agreement, and the title must carry the
    ;; module's name and version, the attribution both agreements' 2.2 asks
    ;; of a derivative work ("at minimum, the Specification name and
    ;; version number"). The agreements ask no notice of a verbatim copy:
    ;; the notice is kept by practice and asserted all the same.
    ,@(loop for (key name link)
              in '((:expath-community-group-fsa "W3C Community Final"
                    "w3.org/community/about/agreements/final/")
                   (:expath-community-group-cla "W3C Community Contributor"
                    "w3.org/community/about/agreements/cla/"))
            collect `(,key
                      (:copyright "//*:p[tokenize(@class, '\\s+') = 'copyright']"
                       "Copyright ©" "published by the EXPath Community Group under the"
                       ,name ,link)
                      (:attribution "/*:html/*:head/*:title" "Module 1.0")
                      (:original "//*:dt[starts-with(normalize-space(.), 'This version')]/following-sibling::*:dd[1]"
                       "://")
                      (:status "//*:h2[contains(lower-case(normalize-space(.)), 'status of this document')]")))
    ;; The Unicode Standard's chapters (internal record of 2026-12-10): the footer's edition line
    ;; and its copyright line, linking the Unicode Terms of Use. internal record of 2026-12-10
    ;; tracked the Terms (*TERMS*): their 3(d) lets a private copy exist only
    ;; if every copyright and legal notice of the original comes with it, so
    ;; the whole footer line is asserted, the trademark sentence with it —
    ;; held, since internal record of 2026-12-10, in the private phrase file (%PHRASE): the
    ;; Terms forbid publishing Unicode's text, and this file is published
    (:unicode-terms-of-use
     (:edition "//*:footer//*:p" "The Unicode Standard, Version")
     (:copyright "//*:footer//*:p"
      "Unicode, Inc." (:held "unicode-trademark")
      "See Terms of Use" "https://www.unicode.org/copyright.html"))
    ;; A W3C web page that is not a specification (internal record of 2026-12-10: the Community
    ;; agreements and their deeds): the footer's copyright line, linking the
    ;; W3C Document License as its "permissive license" (that licence's
    ;; "pre-existing copyright notice"), and the page's canonical link (its
    ;; "link or URL to the original"). Such a page has no status section.
    (:w3c-web-page
     (:copyright "//*:footer"
      "Copyright ©" "World Wide Web Consortium" "permissive license"
      "/copyright/document-license/")
     (:original "//*:link[@rel = 'canonical']" "https://www.w3.org/"))
    ;; A page of unicode.org that is not a core-spec chapter (internal record of 2026-12-10: the
    ;; Terms of Use): the copyright line its own 3(d) requires a copy to
    ;; "fully reproduce"
    (:unicode-website
     (:copyright "//*:p" "Unicode Copyright" "Copyright © 1991-Present Unicode, Inc."))
    (:ietf-bcp78
     (:copyright-notice "//*:pre[contains(., 'Status of This Memo')]"
      "Copyright Notice" "Copyright (C) The Internet Society (2005)")
     (:full-statement "//*:pre"
      "Full Copyright Statement" "Copyright (C) The Internet Society (2005)"
      "This document is subject to the rights, licenses and restrictions contained in BCP 78"
      "THE INTERNET SOCIETY AND THE INTERNET ENGINEERING TASK FORCE DISCLAIM ALL WARRANTIES"))
    ;; An RFC under the IETF Trust's Legal Provisions (TLP), every RFC
    ;; since 2009 (internal record of 2026-12-15: RFC 8089). Its first page's Copyright Notice
    ;; replaces the 2005 ISOC notice and Full Copyright Statement above:
    ;; the Trust's copyright line, BCP 78 and the TLP, and the Code
    ;; Components clause.
    (:ietf-trust-tlp
     (:copyright-notice "//*:pre[contains(., 'Status of This Memo')]"
      "Copyright Notice"
      "IETF Trust and the persons identified as the document authors. All rights reserved."
      "This document is subject to BCP 78 and the IETF Trust's Legal Provisions Relating to IETF Documents"
      "Code Components extracted from this document must include Simplified BSD License text")))
  "LICENCE -> its REQUIREMENTS, each (NAME LOCATOR PHRASE…): at least one
   item LOCATOR selects must carry every PHRASE in its normalized text.")

(defparameter *terms*
  '((:expath-community-group-fsa "w3c-cg-final-agreement.xml" nil
     ("2.1 copyright grant"
      "I grant to you a perpetual (for the duration of the applicable copyright), worldwide, non-exclusive, no-charge, royalty-free, copyright license, without any obligation for accounting to me, to reproduce, prepare derivative works of, publicly display, publicly perform, sublicense, distribute, and implement the Specification")
     ("2.2 attribution"
      "As a condition of the copyright grant, you must include an attribution to the Specification in any derivative work you make based on the Specification. That attribution must include, at minimum, the Specification name and version number.")
     ("4 no other rights"
      "no other express or implied patent, trademark, copyright, or other property rights are granted under this Agreement"))
    (:expath-community-group-cla "w3c-cg-cla.xml" nil
     ("2.1 copyright grant"
      "I grant to you a perpetual (for the duration of the applicable copyright), worldwide, non-exclusive, no-charge, royalty-free, copyright license, without any obligation for accounting to me, to reproduce, prepare derivative works of, publicly display, publicly perform, sublicense, distribute, and implement any Contribution")
     ("2.2 attribution"
      "As a condition of the copyright grant, you must include an attribution to the Specification in any derivative work you make based on the Specification. That attribution must include, at minimum, the Specification name and version number.")
     ("12.2 contribution"
      "that I intentionally submit for inclusion in the Specification, and which Contribution is actually included in the Specification"))
    ;; UNICODE, INC. Unicode Terms of Use [online]. Available from:
    ;; https://www.unicode.org/copyright.html [viewed 2026-12-10], section 3
    ;; (cited in the ISO 690 form for an online document, Unicode giving no
    ;; format for the page). In our words: 3a gives no licence to mirror
    ;; the site; 3b.1 rules out public copies, and building Unicode material
    ;; into a product or publication, without Unicode's written permission;
    ;; 3d allows copies for personal or internal business use only, notices
    ;; kept. CAUTION: this description is ours, not the source's text; to
    ;; understand, check or improve this code, read the cited source itself.
    ;; The clauses' own words are held in the private phrase file (%PHRASE;
    ;; internal record of 2026-12-10), since the Terms forbid publishing them.
    (:unicode-terms-of-use "unicode-terms-of-use.xml" t
     ("3a no mirror" (:held "unicode-terms-3a"))
     ("3b.1 no public distribution" (:held "unicode-terms-3b1"))
     ("3d personal or internal copies, notices reproduced" (:held "unicode-terms-3d")))
    (:unicode-website "unicode-terms-of-use.xml" t
     ("3d personal or internal copies, notices reproduced" (:held "unicode-terms-3d"))))
  "(LICENCE TERMS-FILE PRIVATE-ONLY (CLAUSE PHRASE)…) for each licence whose
   terms are TRACKED in specs/ (internal record of 2026-12-10, decision of 2026-12-10): the clauses
   internal record of 2026-12-10 rests each copy's reading
   on, and what *CONDITIONS* asks of the copy is drawn from. TERMS-FINDINGS
   holds each PHRASE to TERMS-FILE (a clause the tracked terms no longer say
   is a FAIL: the condition, or the reading, has lost its ground). PRIVATE-ONLY
   is true when the terms permit a copy for personal or internal use and
   not for public distribution (Unicode's 3(b)(1) and 3(d)): then the
   published snapshot must drop specs/ (tools/public-snapshot.sh's
   NOT_PUBLISHED), or a licensed copy would be published. A licence with no
   row here (:w3c-document, …) names terms that are not tracked. A PHRASE
   (and a *CONDITIONS* phrase) is a string, or (:HELD NAME) for words the
   terms forbid publishing, kept in *HELD-PHRASES* (%PHRASE, internal record of 2026-12-10).")

(defun %root ()
  (or *root* (asdf:system-source-directory :cl-xml-vocabularies)))

(defun %specs-dir ()
  (merge-pathnames "specs/" (%root)))

(defparameter *held-phrases* "docs/restricted-quotations/spec-licence.sexp"
  "The private file (relative to %ROOT; tools/public-snapshot.sh drops its
   directory) that holds, as (NAME . PHRASE), each phrase *CONDITIONS* and
   *TERMS* name as (:HELD NAME): a source's own words whose terms forbid
   publishing them (the Unicode Terms of Use, 3(b)(1); decision of 2026-12-10,
   internal record of 2026-12-10).")

(defun %phrase (phrase)
  "PHRASE as text: itself when a string; (:HELD NAME), NAME's phrase in
   *HELD-PHRASES* — an error naming the file when it, or NAME in it, is
   absent, so a check that cannot read its phrase fails, never passes."
  (if (and (consp phrase) (eq (first phrase) :held))
      (let* ((p (merge-pathnames *held-phrases* (%root)))
             (table (if (probe-file p)
                        (with-open-file (in p :external-format :utf-8)
                          (with-standard-io-syntax (let ((*read-eval* nil)) (read in))))
                        (error "the held phrase ~s: ~a is absent" (second phrase) *held-phrases*))))
        (or (cdr (assoc (second phrase) table :test #'string=))
            (error "the held phrase ~s is not in ~a" (second phrase) *held-phrases*)))
      phrase))

(defun %attr (string)
  "STRING escaped for a double-quoted XML attribute value."
  (with-output-to-string (s)
    (loop for c across string
          do (case c
               (#\& (write-string "&amp;" s))
               (#\< (write-string "&lt;" s))
               (#\" (write-string "&quot;" s))
               (t (write-char c s))))))

(defun %literal (phrase)
  "PHRASE as an XPath string literal (apostrophes doubled)."
  (with-output-to-string (s)
    (write-char #\' s)
    (loop for c across phrase
          do (write-char c s) (when (char= c #\') (write-char #\' s)))
    (write-char #\' s)))

(defun %query (reqs)
  "An XSLT stylesheet answering, one line per requirement in REQS: how many
   items its locator selects carry every one of its phrases. An item's text
   is its string value with the @href values beneath it appended, no-break
   spaces (W3C writes \"Copyright&nbsp;©\") read as spaces, then
   normalized — so neither line breaks nor no-break spaces can hide a
   phrase, and a link target counts."
  (format nil "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'>
  <xsl:output method='text'/>
  <xsl:template match='/'>~{~a~}
  </xsl:template>
</xsl:stylesheet>"
          (mapcar (lambda (req)
                    (destructuring-bind (name locator &rest phrases) req
                      (declare (ignore name))
                      (format nil "
    <xsl:value-of select=\"~a\"/><xsl:text>&#10;</xsl:text>"
                              (%attr
                               (format nil "count((~a)[every $p in (~{~a~^, ~}) satisfies contains(normalize-space(translate(string-join((string(.), if (. instance of node()) then .//@href ! string() else ()), ' '), '~c', ' ')), $p)])"
                                       locator (mapcar #'%literal phrases)
                                       (code-char 160))))))
                  reqs)))

(defun notice-counts (path licence)
  "The one owner of \"does this file carry its licence's notice\": for
   specs/PATH under LICENCE, a list of (REQUIREMENT-NAME COUNT MISSING) —
   COUNT the candidates that carry the whole requirement, MISSING the
   phrases that NO candidate carries even alone (the diagnosis when COUNT
   is 0; empty then means the phrases are present but split across
   candidates; (:NOTHING-LOCATED) for a phrase-less requirement whose
   locator selects nothing). ONE stylesheet per file answers both. Signals
   if LICENCE has no conditions."
  (let* ((reqs (mapcar (lambda (req)
                         ;; a held phrase read as its text (%PHRASE, internal record of 2026-12-10)
                         (list* (first req) (second req) (mapcar #'%phrase (cddr req))))
                       (or (cdr (assoc licence *conditions*))
                           (error "licence ~s has no entry in *conditions*" licence))))
         ;; each requirement, then each of its phrases on its own
         (asked (loop for (name locator . phrases) in reqs
                      collect (list* name locator phrases)
                      append (loop for p in phrases collect (list name locator p))))
         (doc (uiop:read-file-string (merge-pathnames path (%specs-dir))
                                     :external-format :utf-8))
         (lines (uiop:split-string
                 (string-trim '(#\Space #\Newline)
                              (funcall (find-symbol "TRANSFORM-STRING" "CL-XML-VOCABULARIES/XSLT")
                                       (%query asked) doc))
                 :separator '(#\Newline))))
    (unless (= (length lines) (length asked))
      (error "expected ~d count line~:p, got ~s" (length asked) lines))
    (let ((counts (mapcar #'parse-integer lines)))
      (loop for (name nil . phrases) in reqs
            collect (let ((whole (pop counts)))
                      (list name whole
                            (if phrases
                                (loop for p in phrases
                                      when (zerop (pop counts)) collect p)
                                (and (zerop whole) '(:nothing-located)))))))))

(defun %draft-rows ()
  "The files under specs/drafts/ as the register (specs/drafts/register.xml,
   read by tools/spec-drafts.lisp) names them, paths relative to specs/:
   (values LICENSED TWINS). LICENSED are (PATH LICENCE) rows for each
   CONVERTED file, checked like *LICENSED*'s. TWINS are (PATH TWIN) for each
   RETRIEVED HTML file: the bytes its converted TWIN was made from, which
   no XPath can read, so it is licensed through the twin — the twin carries
   the notice (checked here), and spec-drafts checks that the twin's
   {xml-fix} header records this file's SHA-256 (internal record of 2026-10-31). A register
   that cannot be read gives no rows, so its files fail completeness."
  (let ((revisions (ignore-errors
                    (unless (find-package "SPEC-DRAFTS")
                      (load (merge-pathnames "tools/spec-drafts.lisp" (%root))))
                    (progv (list (find-symbol "*ROOT*" "SPEC-DRAFTS")) (list *root*)
                      (funcall (find-symbol "REVISIONS" "SPEC-DRAFTS"))))))
    (flet ((rel (p) (subseq p (length "specs/")))
           (drafts-p (p) (eql 0 (search "specs/drafts/" p))))
      (let (licensed twins)
        (dolist (r revisions)
          (let* ((files (getf r :files))
                 (converted (find "converted" files :key (lambda (f) (getf f :form)) :test #'string=)))
            (dolist (f files)
              (let ((p (getf f :path)))
                (when (drafts-p p)
                  (if (string= (getf f :form) "converted")
                      (push (list (rel p) (intern (string-upcase (getf r :licence)) :keyword)) licensed)
                      (push (list (rel p) (and converted (rel (getf converted :path)))) twins)))))))
        (values (nreverse licensed) (nreverse twins))))))

(defun %files-in-specs ()
  "Every file that is, or would be, committed under specs/: tracked plus
   untracked-and-not-ignored (so a new file fails before it is committed,
   while the derived, git-ignored renders do not count). Paths relative to
   specs/. Falls back to a directory listing when git is unavailable."
  (handler-case
      (let ((out (uiop:run-program
                  (list "git" "-C" (namestring (%root)) "ls-files" "-z"
                        "--cached" "--others" "--exclude-standard" "--" "specs/")
                  :output :string)))
        (remove-duplicates
         (loop for p in (uiop:split-string out :separator (string (code-char 0)))
               when (and (plusp (length p))
                         (uiop:string-prefix-p "specs/" p)
                         (probe-file (merge-pathnames p (%root))))
                 collect (subseq p (length "specs/")))
         :test #'string=))
    (error ()
      (mapcar (lambda (f) (enough-namestring f (%specs-dir)))
              (uiop:directory-files (%specs-dir))))))

(defparameter *third-party*
  '(("data/cldr/LICENSE"
     "UNICODE LICENSE V3" "COPYRIGHT AND PERMISSION NOTICE")
    ("src/collation/tables/"
     "Generated from allkeys_CLDR.txt")
    ("src/fn/fn40-unicode-tables.lisp"
     "GENERATED FILE" "Unicode 15.1.0")
    ("src/dom/html5-character-references.lisp"
     "Copyright © WHATWG" "BSD 3-Clause License")
    ("test/relaxng/COPYING.jing-trang"
     "Thai Open Source Software Center")
    ("test/schematron/README.md"
     "MIT License" "David Maus")
    ("src/parser/lexer.lisp"
     "Plexippus XPath" "BSD license")
    ;; internal record of 2026-11-22 (decision of 2026-11-21; internal record of 2026-11-21 R3): the two sets NOTICE and
    ;; this list had missed — the UCD tables and the W3C schemas
    ;; internal record of 2026-12-12: the stock pack moved into the Unicode library
    ("src/unicode/ucd/"
     "Derived from the Unicode Character Database" "Unicode License v3")
    ("src/xsd/schema-for-json.xsd"
     "W3C software notice and license" "copyright-software-19980720")
    ("src/xsd/schema-for-csv.xsd"
     "W3C software notice and license" "copyright-software-19980720")
    ("src/xsd/schema-for-analyze-string.xsd"
     "W3C software notice and license" "copyright-software-19980720")
    ("src/xsd/schema-for-analyze-string-40.xsd"
     "W3C software notice and license" "copyright-software-19980720")
    ;; internal record of 2026-11-26 (decision of 2026-11-25): the W3C SCXML IRP suite, copied from
    ;; selvedge-ccms's committed copy; its README carries the provenance
    ;; and the licence, the tests themselves are kept as published
    ("scxml/test/w3c/README.md"
     "W3C Software and Document License" "selvedge-ccms commit fe79a64"
     "https://www.w3.org/Voice/2013/scxml-irp/")
    ;; internal record of 2026-11-29 (decision of 2026-11-29): the three ISO Schematron editions' RELAX NG
    ;; schemas, copied with their ISO/IEC permission notices, which NOTICE
    ;; had not listed (the readiness audit's licence scan)
    ("test/schematron/editions/2016/" "ISO/IEC" "Permission is hereby granted")
    ("test/schematron/editions/2020/" "ISO/IEC" "Permission is hereby granted")
    ("test/schematron/editions/2025/" "ISO/IEC" "Permission is hereby granted"))
  "(PATH PHRASE…) for each item of third-party material tracked OUTSIDE
   specs/ (added 2026-10-22, the public-release pre-flight: until then only
   specs/ was checked, and NOTICE had come to omit two tracked tables derived
   from Unicode data). PATH is a file, or a directory (ending in /) every
   file of which is checked. Each file must carry every PHRASE — its
   provenance or its licence's notice — and NOTICE must name PATH. These are
   plain-text files (Lisp headers, licence texts, a README), so a text
   search is the right reader here; the XML documents of specs/ are read
   through XPath above.")

(defun %text (path)
  (uiop:read-file-string path :external-format :utf-8))

(defun %third-party-files (rel)
  (let ((p (merge-pathnames rel (%root))))
    (if (uiop:string-suffix-p rel "/")
        (uiop:directory-files p)
        (and (probe-file p) (list p)))))

(defun third-party-findings ()
  "One finding (OK-P FORMAT-CONTROL . ARGS) per *THIRD-PARTY* row's notice,
   and one per row's NOTICE entry."
  (let ((notice (%text (merge-pathnames "NOTICE" (%root)))))
    (loop for (rel . phrases) in *third-party*
          for files = (%third-party-files rel)
          for missing = (loop for f in files
                              for text = (%text f)
                              for absent = (remove-if (lambda (ph) (search ph text)) phrases)
                              when absent collect (list (enough-namestring f (%root)) absent))
          collect (cond ((null files)
                         (list nil "third-party ~a: listed but not in the tree — drop the row" rel))
                        (missing
                         (list nil "third-party ~a: ~{~{~a lacks ~{~s~^, ~}~}~^; ~} — the copy does not carry its provenance or notice"
                               rel missing))
                        (t (list t "third-party ~a: ~d file~:p carry ~{~s~^, ~}" rel (length files) phrases)))
          collect (if (search rel notice)
                      (list t "third-party-notice ~a: named in NOTICE" rel)
                      (list nil "third-party-notice ~a: NOTICE does not name it" rel)))))

(defun corpus-findings ()
  "One finding (OK-P FORMAT-CONTROL . ARGS) per corpus data/corpora.sexp
   names: NOTICE lists its key (`:qt3tests ', …), so a newly pinned corpus
   cannot arrive without its upstream and licence being stated (three had:
   tzdata, the BLAKE3 vectors and the XSD test suite, 2026-10-19/20)."
  (let ((notice (%text (merge-pathnames "NOTICE" (%root))))
        (entries (with-open-file (s (merge-pathnames "data/corpora.sexp" (%root)))
                   (let ((*read-eval* nil)) (read s)))))
    (loop for entry in entries
          for key = (format nil "~(~s~)" (getf entry :name))
          collect (if (search (concatenate 'string key " ") notice)
                      (list t "corpus-notice ~a: listed in NOTICE" key)
                      (list nil "corpus-notice ~a: data/corpora.sexp pins it and NOTICE does not list it" key)))))

(defun system-licence-findings ()
  "One finding (OK-P FORMAT-CONTROL . ARGS) per system a tracked .asd file
   defines: its defsystem declares :license \"MIT\", the LICENSE every
   first-party file is under (internal record of 2026-11-22, decision of 2026-11-21: 36 of the 91
   declared none, and the field is what ASDF and Quicklisp read). Read as
   text, a line at a time — an .asd holds #. forms, which a reader with
   read-eval off refuses: a system is the lines from one beginning
   (defsystem or (asdf:defsystem to the next."
  (let ((asds (handler-case
                  (remove "" (uiop:split-string
                              (uiop:run-program (list "git" "-C" (namestring (%root)) "ls-files" "--" "*.asd")
                                                :output :string)
                              :separator (string #\Newline))
                          :test #'string=)
                (error () nil))))
    (if (null asds)
        (list (list nil "system-licence: no tracked .asd file found — nothing checked"))
        (loop for rel in asds
              nconc (let ((systems nil))
                      (dolist (line (uiop:split-string (%text (merge-pathnames rel (%root)))
                                                       :separator (string #\Newline)))
                        (cond ((or (uiop:string-prefix-p "(defsystem " line)
                                   (uiop:string-prefix-p "(asdf:defsystem " line))
                               (push (cons (second (uiop:split-string (string-trim " " line) :separator " ")) nil)
                                     systems))
                              ((and systems (search ":license \"MIT\"" line))
                               (setf (cdr (first systems)) t))))
                      (loop for (name . mit) in (reverse systems)
                            collect (if mit
                                        (list t "system-licence ~a (~a): :license \"MIT\"" name rel)
                                        (list nil "system-licence ~a (~a): declares no :license \"MIT\" — every system here is MIT (LICENSE; decision of 2026-11-21)"
                                              name rel))))))))

(defun %not-published ()
  "The paths tools/public-snapshot.sh's NOT_PUBLISHED names, one per line of
   its single-quoted value — read as text (a shell script), as the audience
   lint reads it; NIL when the script or the assignment is absent."
  (let* ((p (merge-pathnames "tools/public-snapshot.sh" (%root)))
         (text (and (probe-file p) (%text p)))
         (start (and text (search "NOT_PUBLISHED='" text)))
         (open (and start (+ start (length "NOT_PUBLISHED='"))))
         (close (and open (position #\' text :start open))))
    (and close
         (remove "" (mapcar (lambda (l) (string-trim '(#\Space #\Tab) l))
                            (uiop:split-string (subseq text open close) :separator (string #\Newline)))
                 :test #'string=))))

;;; ------------------------------------------------------------------
;;; RESTRICTED TEXT (decision of 2026-12-10, internal record of 2026-12-10): no file the published
;;; snapshot carries repeats the words of a source whose tracked terms keep
;;; it private (a PRIVATE-ONLY *TERMS* row: the Unicode Standard and the
;;; Unicode Terms of Use, 3(b)(1)). Published code cites such a source,
;;; describes it in our own words and cautions instead; its words are kept in
;;; docs/restricted-quotations/, which the snapshot drops
;;; (docs/contributing/citing-sources.md). The match is by sentence: every
;;; run of *RESTRICTED-TEXT-WINDOW* consecutive words inside one sentence of
;;; the tracked copy is a pattern, and a published file holding one is
;;; refused, by file and line. internal record of 2026-12-10's census measured the width: 10
;;; catches every quotation the tree held (the shortest was 10 words); 12
;;; missed three; 8 also caught ordinary English.
;;; ------------------------------------------------------------------

(defparameter *restricted-text-window* 10
  "Consecutive words of one sentence of a restricted copy that a published
   file may not repeat (internal record of 2026-12-10's census).")

(defparameter *restricted-text-allowed*
  '((:path "data/cldr/"
     "Unicode CLDR data and its licence text, published under the Unicode License V3 (data/cldr/LICENSE), which permits redistribution with its notice — not under the Terms of Use; NOTICE names it")
    (:citation "The Unicode Consortium. The Unicode Standard, Version 18.0.0, (South San Francisco: The Unicode Consortium, 2026. ISBN 978-1-936213-36-8) https://www.unicode.org/versions/Unicode18.0.0/"
     "Unicode's own recommended citation of the Standard, which decision of 2026-12-10 asks published code to give whole")
    ;; the Terms' 3d and 3b.1 sentences, and the chapter's trademark sentence
    (:notice "data/spec-cache.sexp" ("9abe19efb861b5a5" "bf3fe3c230cd71c9" "b1f76348e065b02e")
     "the uts-10 fetched row's :licence-text: the notice UTS #10 carries, recorded as fetched (the literate server's FETCHED test asks each fetched row for its licence's text); its sentences repeat the Terms' wording — internal record of 2026-12-10's REPORT asks whether it stays"))
  "What RESTRICTED-TEXT-FINDINGS sets aside, each with its reason:
   (:PATH PREFIX REASON), a tracked path published under another licence
   that permits it; (:CITATION TEXT REASON), a citation the source itself
   asks for — its windows are not patterns; (:NOTICE PATH HASHES REASON), a
   notice kept on purpose in PATH, held by the hash (%SENTENCE-HASH) of
   each restricted sentence it repeats, never by its words — a hash no hit
   uses is a FAIL, so the list cannot outlive what it excuses. Licence
   wording a tracked copy of terms PERMITTING publication also carries (a
   *TERMS* row not PRIVATE-ONLY: the W3C agreements' grant) is set aside
   too, as shared, not the restricted source's own.")

(defun %rt-words (string)
  "STRING's words, as a vector: maximal runs of letters and digits,
   lower-cased; a run of digits alone (a section number, a value) is not a
   word."
  (let ((out (make-array 0 :adjustable t :fill-pointer t))
        (cur (make-string-output-stream)) (any nil) (alpha nil))
    (flet ((flush ()
             (let ((w (get-output-stream-string cur)))
               (when (and any alpha) (vector-push-extend (string-downcase w) out)))
             (setf any nil alpha nil)))
      (loop for c across string
            do (if (alphanumericp c)
                   (progn (write-char c cur) (setf any t)
                          (unless (digit-char-p c) (setf alpha t)))
                   (flush)))
      (flush))
    out))

(defun %rt-windows (words)
  "The *RESTRICTED-TEXT-WINDOW*-word runs of the vector WORDS, each as one
   string, words joined by a space."
  (loop with k = *restricted-text-window*
        for i from 0 to (- (length words) k)
        collect (format nil "~{~a~^ ~}" (coerce (subseq words i (+ i k)) 'list))))

(defun %rt-sentences (file)
  "The sentences of specs/FILE: each leaf block (p, li, td, th, dt, dd,
   h1-h6, caption, title, pre, blockquote, or a div with none of these
   beneath it), read through the engine's XSLT as its normalized string
   value, cut after each . ! or ? a space follows."
  (let* ((blocks '("p" "li" "td" "th" "dt" "dd" "h1" "h2" "h3" "h4" "h5" "h6"
                   "caption" "title" "pre" "blockquote" "div"))
         (sheet (format nil "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'>
  <xsl:output method='text'/>
  <xsl:template match='/'>
    <xsl:for-each select=\"//*[~{self::*:~a~^ | ~}][not(~{descendant::*:~a~^ | ~})]\">
      <xsl:value-of select=\"normalize-space(translate(string(.), '~c', ' '))\"/><xsl:text>&#10;</xsl:text>
    </xsl:for-each>
  </xsl:template>
</xsl:stylesheet>" blocks blocks (code-char 160)))
         (text (funcall (find-symbol "TRANSFORM-STRING" "CL-XML-VOCABULARIES/XSLT")
                        sheet (%text (merge-pathnames file (%specs-dir))))))
    (loop for block in (uiop:split-string text :separator (string #\Newline))
          unless (string= block "")
            append (let ((out '()) (start 0))
                     (loop for i from 0 below (1- (length block))
                           when (and (find (char block i) ".!?") (char= (char block (1+ i)) #\Space))
                             do (push (string-trim " " (subseq block start (1+ i))) out)
                                (setf start (1+ i)))
                     (push (string-trim " " (subseq block start)) out)
                     (nreverse out)))))

(defun %glob-match-p (pattern string &optional (p 0) (s 0))
  "PATTERN matches STRING whole as sh's case does: `*' any run of
   characters, `/' included; `?' one character."
  (cond ((= p (length pattern)) (= s (length string)))
        ((char= (char pattern p) #\*)
         (loop for i from s to (length string)
                 thereis (%glob-match-p pattern string (1+ p) i)))
        ((= s (length string)) nil)
        ((or (char= (char pattern p) #\?) (char= (char pattern p) (char string s)))
         (%glob-match-p pattern string (1+ p) (1+ s)))))

(defun %published-files ()
  "The tracked paths of %ROOT the published snapshot keeps: git ls-files
   less every path tools/public-snapshot.sh's NOT_PUBLISHED names, as the
   snapshot matches them (%NOT-PUBLISHED, %GLOB-MATCH-P)."
  (let ((globs (%not-published)))
    (remove-if (lambda (p) (some (lambda (g) (%glob-match-p g p)) globs))
               (uiop:run-program (list "git" "-C" (namestring (%root)) "ls-files")
                                 :output :lines))))

(defun %sentence-hash (string)
  "STRING's 64-bit FNV-1a hash over its code points, as 16 hex digits — how an
   allowance names a restricted sentence without its words. Computed here,
   with no library: the file loads none (discipline-guards' direct-load
   guard)."
  (let ((h #xcbf29ce484222325))
    (loop for c across string
          do (setf h (ldb (byte 64 0) (* (logxor h (char-code c)) #x100000001b3))))
    (format nil "~(~16,'0x~)" h)))

(defun restricted-text-findings (&key (licensed *licensed*) (files nil files-p))
  "Findings (STATUS FORMAT-CONTROL . ARGS) that no file the published
   snapshot carries (FILES: paths relative to %ROOT, or absolute; default
   %PUBLISHED-FILES) repeats *RESTRICTED-TEXT-WINDOW* consecutive words of
   one sentence of a copy LICENSED under a PRIVATE-ONLY *TERMS* licence:
   a FAIL per file, line and restricted sentence repeated, naming the
   sentence's %SENTENCE-HASH and the words; one pass when none is; a pass per
   allowance (*RESTRICTED-TEXT-ALLOWED*) used, and a FAIL per notice hash no
   hit uses. Windows a copy of terms permitting publication also carries,
   and windows of an allowed citation, are not patterns. :SKIP when this
   tree lacks a copy it reads (the published snapshot has no specs/)."
  (let* ((restricted (remove-duplicates
                      (loop for (licence nil private-only) in *terms*
                            when private-only
                              append (loop for row in licensed
                                           when (eq (second row) licence) collect (first row)))
                      :test #'string=))
         (shared (remove-duplicates (loop for (nil file private-only) in *terms*
                                          unless private-only collect file)
                                    :test #'string=))
         (absent (remove-if #'spec-copies:copy-present-p (append restricted shared))))
    (when absent
      (return-from restricted-text-findings
        (list (list :skip "restricted-text: ~a: ~a" (first absent) (spec-copies:absent-reason (first absent))))))
    (let ((k *restricted-text-window*)
          (table (make-hash-table :test 'equal)) (starts (make-hash-table :test 'equal))
          (aside (make-hash-table :test 'equal)) (used (make-hash-table :test 'equal))
          (by-path (make-hash-table :test 'equal))
          (findings '()) (hits 0) (patterns 0) (citation-windows 0)
          (files (if files-p files (%published-files))))
      ;; set aside: licence wording a permitting source shares, and the
      ;; citations the source itself asks for
      (dolist (f shared)
        (dolist (s (%rt-sentences f))
          (dolist (w (%rt-windows (%rt-words s))) (setf (gethash w aside) t))))
      (dolist (a *restricted-text-allowed*)
        (when (eq (first a) :citation)
          (dolist (w (%rt-windows (%rt-words (second a))))
            (incf citation-windows) (setf (gethash w aside) t))))
      ;; the patterns: each window of each sentence of each restricted copy
      (dolist (f restricted)
        (dolist (s (%rt-sentences f))
          (let ((ws (%rt-words s)))
            (loop for w in (%rt-windows ws)
                  for i from 0
                  unless (or (gethash w aside) (gethash w table))
                    do (setf (gethash w table) (cons f s)
                             (gethash (aref ws i) starts) t)
                       (incf patterns)))))
      ;; the published files, word by word, each word with its line
      (dolist (rel files)
        (let* ((name (namestring rel))
               (path-allow (find-if (lambda (a) (and (eq (first a) :path) (eql 0 (search (second a) name))))
                                    *restricted-text-allowed*))
               (notice (find-if (lambda (a) (and (eq (first a) :notice) (string= (second a) name)))
                                *restricted-text-allowed*))
               (text (handler-case (%text (merge-pathnames rel (%root))) (error () nil))))
          (when text
            (let ((words (make-array 0 :adjustable t :fill-pointer t))
                  (lines (make-array 0 :adjustable t :fill-pointer t))
                  (seen (make-hash-table :test 'equal)) (line 0))
              (dolist (l (uiop:split-string text :separator (string #\Newline)))
                (incf line)
                (loop for w across (%rt-words l)
                      do (vector-push-extend w words) (vector-push-extend line lines)))
              (loop for i from 0 to (- (length words) k)
                    when (gethash (aref words i) starts)
                      do (let* ((w (format nil "~{~a~^ ~}" (coerce (subseq words i (+ i k)) 'list)))
                                (src (gethash w table)))
                           (when src
                             (let ((h (%sentence-hash (cdr src))))
                               (unless (gethash (list (aref lines i) h) seen)
                                 (setf (gethash (list (aref lines i) h) seen) t)
                                 (cond (path-allow (incf (gethash (second path-allow) by-path 0)))
                                       ((and notice (member h (third notice) :test #'equal))
                                        (setf (gethash (list name h) used) t))
                                       (t (incf hits)
                                          (push (list nil "restricted-text ~a:~d repeats ~d consecutive words of a sentence of ~a [~a]: ~s — cite it, describe it in our own words and caution instead, keeping its words in docs/restricted-quotations/ (docs/contributing/citing-sources.md)"
                                                      name (aref lines i) k (car src) h w)
                                                findings))))))))))))
      (when (zerop hits)
        (push (list t "restricted-text: no file the published snapshot carries (~d) repeats ~d consecutive words of a sentence of ~{~a~^ or ~} (~d patterns; shared licence wording and ~d citation window~:p set aside)"
                    (length files) k restricted patterns citation-windows)
              findings))
      (dolist (a *restricted-text-allowed*)
        (ecase (first a)
          (:path (push (list t "restricted-text-allowed ~a: ~d repeat~:p set aside — ~a"
                             (second a) (gethash (second a) by-path 0) (third a))
                       findings))
          (:citation (push (list t "restricted-text-allowed citation: its windows are not patterns — ~a" (third a))
                           findings))
          (:notice (dolist (h (third a))
                     (push (if (gethash (list (second a) h) used)
                               (list t "restricted-text-allowed ~a [~a]: a notice kept on purpose — ~a" (second a) h (fourth a))
                               (list nil "restricted-text-allowed ~a [~a]: no repeat in it uses this allowance — drop it" (second a) h))
                           findings)))))
      (nreverse findings))))

(defun terms-findings (&optional (licensed *licensed*))
  "One finding (STATUS FORMAT-CONTROL . ARGS) per clause of each *TERMS* row
   a LICENSED row uses — STATUS T when the tracked terms still carry the
   clause's phrase (XPath over specs/TERMS-FILE, one li or p carrying it
   whole, read as NOTICE-COUNTS reads), NIL when they do not, :SKIP when this
   tree lacks the terms' copy (SPEC-COPIES) — and, for a PRIVATE-ONLY row,
   one finding that the published snapshot drops specs/ (NOT_PUBLISHED names
   specs/*), so no copy those terms keep private is published (internal record of 2026-12-10)."
  (loop for (licence file private-only . clauses) in *terms*
        for users = (remove licence licensed :key #'second :test-not #'eq)
        when users
          append (cond
                   ((not (spec-copies:copy-present-p file))
                    (list (list :skip "spec-terms ~a (~(~a~)): ~a" file licence
                                (spec-copies:absent-reason file))))
                   (t
                    (let* ((reqs (loop for (clause phrase) in clauses
                                       collect (list clause "//*:li | //*:p" phrase)))
                           (counts (handler-case
                                       (mapcar #'parse-integer
                                               (uiop:split-string
                                                (string-trim '(#\Space #\Newline)
                                                             (funcall (find-symbol "TRANSFORM-STRING" "CL-XML-VOCABULARIES/XSLT")
                                                                      ;; a held phrase read as its text
                                                                      ;; here, so its absence is this
                                                                      ;; row's ERROR (%PHRASE, internal record of 2026-12-10)
                                                                      (%query (mapcar (lambda (r) (list (first r) (second r) (%phrase (third r))))
                                                                                      reqs))
                                                                      (%text (merge-pathnames file (%specs-dir)))))
                                                :separator '(#\Newline)))
                                     (error (e) (format nil "~a" e)))))
                      (if (stringp counts)
                          (list (list nil "spec-terms ~a (~(~a~)): ERROR ~a" file licence counts))
                          (loop for (clause) in clauses
                                for c in counts
                                collect (if (plusp c)
                                            (list t "spec-terms ~a (~(~a~)) ~a: the tracked terms carry it, for ~{~a~^, ~}"
                                                  file licence clause (mapcar #'first users))
                                            (list nil "spec-terms ~a (~(~a~)) ~a: the tracked terms no longer carry it, so the condition on ~{~a~^, ~} has lost its ground — read the terms again (internal record of 2026-12-10)"
                                                  file licence clause (mapcar #'first users))))))))
          and when private-only
                collect (if (member "specs/*" (%not-published) :test #'string=)
                            (list t "spec-terms-private ~(~a~): the published snapshot drops specs/ (NOT_PUBLISHED), so ~{~a~^, ~} stay~:[s~;~] unpublished"
                                  licence (mapcar #'first users) (rest users))
                            (list nil "spec-terms-private ~(~a~): tools/public-snapshot.sh's NOT_PUBLISHED does not name specs/* — ~{~a~^, ~} would be published, which its terms permit only for personal or internal use"
                                  licence (mapcar #'first users)))))

(defun check (&key verbose)
  "(values PASS FAIL), and SKIP third when a row's spec copy is absent
   (SPEC-COPIES, internal record of 2026-12-01). Two families of check:
   - NOTICE, one per *LICENSED* row: every requirement of its licence finds
     a candidate carrying all its phrases;
   - COMPLETENESS, one per file in specs/: it is in *LICENSED* or *EXEMPT*,
     or (under specs/drafts/) a revision the register names (%DRAFT-ROWS);
     plus one FAIL per listed row whose file is gone;
   - THIRD-PARTY (2026-10-22), outside specs/: each *THIRD-PARTY* row's
     files carry its phrases, and NOTICE names the row (THIRD-PARTY-FINDINGS);
     and every corpus data/corpora.sexp pins is listed in NOTICE
     (CORPUS-FINDINGS);
   - SYSTEMS (internal record of 2026-11-22): every system a tracked .asd defines declares
     :license \"MIT\" (SYSTEM-LICENCE-FINDINGS);
   - TERMS (internal record of 2026-12-10): each *TERMS* clause a licensed row's licence rests
     on is still in its tracked terms, and a licence whose terms keep a
     copy private has the published snapshot drop specs/ (TERMS-FINDINGS);
   - RESTRICTED TEXT (internal record of 2026-12-10, decision of 2026-12-10): no file the published
     snapshot carries repeats ten consecutive words of a sentence of such a
     copy (RESTRICTED-TEXT-FINDINGS)."
  (let* ((pass 0) (fail 0) (skip 0)
         (drafts (multiple-value-list (%draft-rows)))
         (licensed (append *licensed* (first drafts)))
         (draft-twins (second drafts)))
    (flet ((ok (fmt &rest args)
             (incf pass) (when verbose (format t "~&  pass ~?~%" fmt args)))
           (bad (fmt &rest args)
             (incf fail) (format t "~&  FAIL ~?~%" fmt args))
           (skipped (fmt &rest args)
             ;; a row whose spec copy this tree lacks (internal record of 2026-12-01)
             (incf skip) (format t "~&  skip ~?~%" fmt args)))
      ;; Notices.
      (dolist (row licensed)
        (destructuring-bind (path licence) row
          (let ((counts (if (spec-copies:copy-present-p path)
                            (handler-case (notice-counts path licence)
                              (error (e) (format nil "ERROR ~a" e)))
                            :absent)))
            (cond ((eq counts :absent)
                   (skipped "spec-licence ~a (~(~a~)): ~a" path licence (spec-copies:absent-reason path)))
                  ((stringp counts)
                   (bad "spec-licence ~a (~(~a~)): ~a" path licence counts))
                  ((every (lambda (c) (plusp (second c))) counts)
                   (ok "spec-licence ~a (~(~a~)):~{ ~(~a~)=~d~}" path licence
                       (loop for (n c) in counts collect n collect c)))
                  (t
                   (bad "spec-licence ~a (~(~a~)): no candidate carries the whole ~{~a~^; ~} — the copy does not carry the notice its licence requires"
                        path licence
                        (loop for (n c missing) in counts
                              unless (plusp c)
                                collect (cond ((equal missing '(:nothing-located))
                                               (format nil "~(~a~) (its locator selects nothing)" n))
                                              (missing
                                               (format nil "~(~a~) (absent: ~{~s~^, ~})" n missing))
                                              (t
                                               (format nil "~(~a~) (phrases split across candidates)" n))))))))))
      ;; Completeness.
      (let ((files (%files-in-specs))
            (listed (append (mapcar #'first licensed) (mapcar #'first draft-twins)
                            (mapcar #'first *exempt*))))
        (dolist (f (sort (copy-list files) #'string<))
          (cond ((assoc f licensed :test #'string=)
                 (ok "spec-licence-complete ~a: licensed (~(~a~))" f
                     (second (assoc f licensed :test #'string=))))
                ((assoc f draft-twins :test #'string=)
                 (let ((twin (second (assoc f draft-twins :test #'string=))))
                   (if (assoc twin licensed :test #'string=)
                       (ok "spec-licence-complete ~a: the retrieval its twin ~a was converted from, licensed through it" f twin)
                       (bad "spec-licence-complete ~a: a retrieved draft whose converted twin ~a is not licensed" f twin))))
                ((assoc f *exempt* :test #'string=)
                 (ok "spec-licence-complete ~a: exempt (~a)" f
                     (second (assoc f *exempt* :test #'string=))))
                (t
                 (bad "spec-licence-complete ~a: in specs/ but neither licensed nor exempt — add it to *licensed* (with its licence) or *exempt* (with a reason)" f))))
        (dolist (l listed)
          (unless (member l files :test #'string=)
            ;; a manifest copy this tree lacks — or any row, when the tree
            ;; has no specs/ at all (the public snapshot) — is a skip
            ;; naming it (internal record of 2026-12-01); a row that is no copy still reds
            (if (and (not (spec-copies:copy-present-p l))
                     (or (spec-copies:copy-row l) (not (probe-file (spec-copies:specs-root)))))
                (skipped "spec-licence-complete ~a: ~a" l (spec-copies:absent-reason l))
                (bad "spec-licence-complete ~a: listed but not in specs/ — drop the row" l)))))
      ;; Third-party material outside specs/, the fetched corpora, and
      ;; every system's own :license (internal record of 2026-11-22).
      ;; and, since internal record of 2026-12-10, the tracked terms still say what each
      ;; condition rests on, and copies kept private stay unpublished
      (loop for (ok-p . message) in (append (third-party-findings) (corpus-findings)
                                            (system-licence-findings) (terms-findings licensed)
                                            ;; internal record of 2026-12-10: no published file repeats a
                                            ;; restricted source's sentences
                                            (restricted-text-findings :licensed licensed))
            do (case ok-p
                 (:skip (apply #'skipped message))
                 ((nil) (apply #'bad message))
                 (t (apply #'ok message)))))
    ;; skips third only when a copy was absent (internal record of 2026-12-01)
    (if (plusp skip) (values pass fail skip) (values pass fail))))
