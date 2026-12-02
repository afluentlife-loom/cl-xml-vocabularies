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

;; SPEC-COPIES (tools/spec-copies.lisp, internal record plan-0683): a row whose spec copy this
;; tree lacks is a skip naming it
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-COPIES")
    (asdf:load-system "cl-xml-vocabularies/spec-copies")))

(defpackage #:spec-licence-check
  (:use #:cl)
  (:export #:check #:*licensed* #:*exempt* #:*conditions* #:*root*))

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
    ;; SVG 1.1 (Second Edition), the single-page edition (internal record plan-0239).
    ("svg11-rec2e.xml"                    :w3c-document)
    ;; SCXML 1.0, the W3C Recommendation of 1 September 2015 (internal record plan-0560).
    ("scxml-rec20150901.xml"              :w3c-document)
    ;; SVG 2 (CR 2026) and CSS Transforms 1 (CR 2019), internal record plan-0244: the
    ;; "permissive document license" both link is the W3C Software and
    ;; Document License, its 2023 and 2015 versions respectively, so the
    ;; NOTICE and a statement of changes are in each {xml-fix} header.
    ("svg2-cr20261006.xml"                :w3c-software-document-2023)
    ("css-transforms-1-cr20190214.xml"    :w3c-software-document)
    ;; XQuery Update Facility 3.0, the Working Group Note of 2017
    ;; (internal record plan-0306): the W3C Document License's notice, as the RECs'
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
    ;; W3C schema and stylesheet (XQueryX 3.1), W3C Software and Document
    ;; License; the stylesheet is arrow 4's oracle (step 4).
    ("xqueryx-31.xsd"                     :w3c-software-document)
    ("xqueryx-31.xsl"                     :w3c-software-document)
    ;; IETF RFC (2005), BCP 78.
    ("rfc3986.xml"                        :ietf-bcp78))
  "(PATH LICENCE) for each third-party file under specs/ (PATH relative to
   specs/) copied under a licence whose condition is that its notice travels
   with the copy. LICENCE keys *CONDITIONS*.")

(defparameter *exempt*
  '(("to-semantic-xhtml.xsl"   "first-party: this project's spec-raising stylesheet")
    ("to-semantic-docbook.xsl" "first-party: this project's DocBook section-index stylesheet")
    ("to-semantic-rfc.xsl"     "first-party: this project's RFC section-index stylesheet")
    ("verify.xq"               "first-party: this project's invariant checker for to-semantic-xhtml.xsl")
    ;; internal record plan-0069: the register of held draft revisions; the drafts it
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
    ;; license": the same three conditions, its own URL (internal record plan-0244).
    (:w3c-software-document-2023
     (:notice "string-join(/comment()[following-sibling::*], ' ')"
      "Copyright" "World Wide Web Consortium" "includes material copied from or derived from"
      "https://www.w3.org/copyright/software-license-2023/"
      "By obtaining and/or copying this work, you (the licensee) agree that you have read, understood"))
    (:ietf-bcp78
     (:copyright-notice "//*:pre[contains(., 'Status of This Memo')]"
      "Copyright Notice" "Copyright (C) The Internet Society (2005)")
     (:full-statement "//*:pre"
      "Full Copyright Statement" "Copyright (C) The Internet Society (2005)"
      "This document is subject to the rights, licenses and restrictions contained in BCP 78"
      "THE INTERNET SOCIETY AND THE INTERNET ENGINEERING TASK FORCE DISCLAIM ALL WARRANTIES")))
  "LICENCE -> its REQUIREMENTS, each (NAME LOCATOR PHRASE…): at least one
   item LOCATOR selects must carry every PHRASE in its normalized text.")

(defun %root ()
  (or *root* (asdf:system-source-directory :cl-xml-vocabularies)))

(defun %specs-dir ()
  (merge-pathnames "specs/" (%root)))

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
  (let* ((reqs (or (cdr (assoc licence *conditions*))
                   (error "licence ~s has no entry in *conditions*" licence)))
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
   {xml-fix} header records this file's SHA-256 (internal record plan-0069). A register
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
    ;; internal record plan-0449 (decision 721; internal record plan-0438 R3): the two sets NOTICE and
    ;; this list had missed — the UCD tables and the W3C schemas
    ("src/text/ucd/"
     "Derived from the Unicode Character Database" "Unicode License v3")
    ("src/xsd/schema-for-json.xsd"
     "W3C software notice and license" "copyright-software-19980720")
    ("src/xsd/schema-for-csv.xsd"
     "W3C software notice and license" "copyright-software-19980720")
    ("src/xsd/schema-for-analyze-string.xsd"
     "W3C software notice and license" "copyright-software-19980720")
    ("src/xsd/schema-for-analyze-string-40.xsd"
     "W3C software notice and license" "copyright-software-19980720")
    ;; internal record plan-0560 (decision 924): the W3C SCXML IRP suite, copied from
    ;; selvedge-ccms's committed copy; its README carries the provenance
    ;; and the licence, the tests themselves are kept as published
    ("scxml/test/w3c/README.md"
     "W3C Software and Document License" "selvedge-ccms commit fe79a64"
     "https://www.w3.org/Voice/2013/scxml-irp/")
    ;; internal record plan-0647 (decision 1089): the three ISO Schematron editions' RELAX NG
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
   first-party file is under (internal record plan-0449, decision 721: 36 of the 91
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
                                        (list nil "system-licence ~a (~a): declares no :license \"MIT\" — every system here is MIT (LICENSE; decision 721)"
                                              name rel))))))))

(defun check (&key verbose)
  "(values PASS FAIL), and SKIP third when a row's spec copy is absent
   (SPEC-COPIES, internal record plan-0683). Two families of check:
   - NOTICE, one per *LICENSED* row: every requirement of its licence finds
     a candidate carrying all its phrases;
   - COMPLETENESS, one per file in specs/: it is in *LICENSED* or *EXEMPT*,
     or (under specs/drafts/) a revision the register names (%DRAFT-ROWS);
     plus one FAIL per listed row whose file is gone;
   - THIRD-PARTY (2026-10-22), outside specs/: each *THIRD-PARTY* row's
     files carry its phrases, and NOTICE names the row (THIRD-PARTY-FINDINGS);
     and every corpus data/corpora.sexp pins is listed in NOTICE
     (CORPUS-FINDINGS);
   - SYSTEMS (internal record plan-0449): every system a tracked .asd defines declares
     :license \"MIT\" (SYSTEM-LICENCE-FINDINGS)."
  (let* ((pass 0) (fail 0) (skip 0)
         (drafts (multiple-value-list (%draft-rows)))
         (licensed (append *licensed* (first drafts)))
         (draft-twins (second drafts)))
    (flet ((ok (fmt &rest args)
             (incf pass) (when verbose (format t "~&  pass ~?~%" fmt args)))
           (bad (fmt &rest args)
             (incf fail) (format t "~&  FAIL ~?~%" fmt args))
           (skipped (fmt &rest args)
             ;; a row whose spec copy this tree lacks (internal record plan-0683)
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
            ;; naming it (internal record plan-0683); a row that is no copy still reds
            (if (and (not (spec-copies:copy-present-p l))
                     (or (spec-copies:copy-row l) (not (probe-file (spec-copies:specs-root)))))
                (skipped "spec-licence-complete ~a: ~a" l (spec-copies:absent-reason l))
                (bad "spec-licence-complete ~a: listed but not in specs/ — drop the row" l)))))
      ;; Third-party material outside specs/, the fetched corpora, and
      ;; every system's own :license (internal record plan-0449).
      (loop for (ok-p . message) in (append (third-party-findings) (corpus-findings)
                                            (system-licence-findings))
            do (if ok-p (apply #'ok message) (apply #'bad message))))
    ;; skips third only when a copy was absent (internal record plan-0683)
    (if (plusp skip) (values pass fail skip) (values pass fail))))
