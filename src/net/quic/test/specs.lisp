;;;; quic/test/specs.lisp — the RFCs in specs/, read: the oracle the tests
;;;; take their vectors from, and the index the citation check resolves
;;;; against.
;;;;
;;;; Everything is read by cl-xml-vocabularies' XPath. An RFC published as
;;;; XML (RFC 7991's vocabulary, version 3: RFC 9000, 9001, 9002, 9221)
;;;; numbers every section as pn="section-17.2" (an appendix's as
;;;; "section-a.2"); a figure's statements are made canonical before they
;;;; are read (a wrapped line rejoined, white space normalised), so
;;;; line-wrapping is never read. An older RFC, published only before RFC XML
;;;; (RFC 5869, 8439, 8446), is read as the RFC Editor's HTML by the engine's
;;;; HTML parser: a section is the text after its anchor (id="section-2.3.2")
;;;; to the next, its page breaks (span class="grey") left out.
;;;;
;;;; A section is reached by an XPointer (SECTION-POINTER), resolved by the
;;;; engine's XPointer, so a citation is a link: SECTION-HREF is the XLink
;;;; href of a section in specs/, SECTION-WEB the RFC Editor's page.

(defpackage #:cl-xml-vocabularies/net-quic-test
  ;; its names before internal record of 2026-12-17 (2026-12-17) and before 2026-10-26, kept for
  ;; a transition
  (:nicknames #:cl-selvedge-quic-test #:selvedge-quic-test)
  (:use #:cl #:selvedge-quic)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:ev #:cl-xml-vocabularies/eval)
                    (#:xp #:cl-xml-vocabularies/xpointer)
                    (#:xl #:cl-xml-vocabularies/xlink)
                    (#:os #:harness-os))
  (:export #:run #:cite #:skip #:program #:openssl-3 #:live-network-p #:mac-swift-p #:*results* #:*booking*))

(in-package #:cl-selvedge-quic-test)

(defun system-directory (system)
  "SYSTEM's own directory: its :PATHNAME where it has one (the network
stack's systems are defined in cl-xml-vocabularies.asd, each with a
:PATHNAME under src/net/), else its .asd file's. ASDF:SYSTEM-RELATIVE-PATHNAME
is not this: it merges against the .asd file's directory whatever the
:PATHNAME (internal record of 2026-12-17)."
  (asdf:component-pathname (asdf:find-system system)))

(defun file-uri (path)
  "PATH as a file: URI for fn:unparsed-text: file:///home/... on POSIX (as
\"file://\" before a native name gave), file:///C:/... on Windows, where
\"file://C:\\...\" is no URI and the engine refuses it, FOUT1170 (internal record of 2026-12-17)."
  (let ((name (substitute #\/ #\\ (uiop:native-namestring path))))
    (format nil "file://~:[/~;~]~a" (eql 0 (position #\/ name)) name)))

(defparameter *specs* (merge-pathnames "specs/" (system-directory "cl-xml-vocabularies/net-quic")))

(defvar *documents* (make-hash-table :test 'equal))

(defun spec-file (rfc)
  "RFC's file in specs/: its XML (RFC 7991's vocabulary) where the RFC
Editor published it, else its HTML."
  (let ((xml (merge-pathnames (format nil "rfc~d.xml" rfc) *specs*))
        (html (merge-pathnames (format nil "rfc~d.html" rfc) *specs*)))
    (cond ((probe-file xml) xml)
          ((probe-file html) html)
          (t (error "RFC ~d is not in ~a." rfc *specs*)))))

(defun spec-document (rfc)
  "RFC's document, parsed by the engine: its XML, or its HTML by the HTML
parser."
  (or (gethash rfc *documents*)
      (setf (gethash rfc *documents*)
            (let* ((file (spec-file rfc))
                   (text (uiop:read-file-string file :external-format :utf-8)))
              (if (equal (pathname-type file) "xml")
                  (nav:parse-xml text)
                  (nav:parse-html text))))))

;;; ── RFC XML ─────────────────────────────────────────────────────────

(defun xpath (expression context)
  "EXPRESSION, an XPath 3.1, over CONTEXT (a document or node) by the engine;
a single item alone, else the sequence as a list."
  (let ((result (ev:evaluate-xpath (coerce expression '(simple-array character (*)))
                                   :environment (ev:make-environment :context-item context))))
    result))

(defun xpath-string (string)
  "STRING as an XPath string literal."
  (format nil "'~a'" (cl-ppcre:regex-replace-all "'" string "''")))

(defun spec-sections (rfc)
  "Every section number RFC has, lower case (\"17.2\", \"a.2\",
\"appendix.a\"): from its XML's section/@pn, or its HTML's section and
appendix anchors."
  (or (gethash (list :sections rfc) *documents*)
      (setf (gethash (list :sections rfc) *documents*)
            (let ((table (make-hash-table :test 'equal))
                  (numbers (xpath (if (xml-p rfc)
                                      "//section/@pn[starts-with(., 'section-')] ! substring-after(., 'section-')"
                                      "//*:a[@class = 'selflink']/@id ! (if (starts-with(., 'appendix-'))
                                                                         then substring-after(., 'appendix-')
                                                                         else substring-after(., 'section-'))")
                                  (spec-document rfc))))
              (dolist (number (if (listp numbers) numbers (list numbers)) table)
                (setf (gethash (string-downcase number) table) t))))))

(defun xml-p (rfc) (equal (pathname-type (spec-file rfc)) "xml"))

(defun canonical-number (rfc number)
  "NUMBER as RFC's document numbers its sections: lower case, and a whole
appendix of an XML RFC as \"appendix.a\"."
  (let ((number (string-downcase number)))
    (if (and (xml-p rfc) (= (length number) 1) (alpha-char-p (char number 0)))
        (format nil "appendix.~a" number)
        number)))

(defun html-anchor (number)
  "The RFC Editor's HTML anchor of section NUMBER: section-2.3.2,
appendix-A.1."
  (let ((number (if (uiop:string-prefix-p "appendix." number) (subseq number 9) number)))
    (if (alpha-char-p (char number 0))
        (format nil "appendix-~a~a" (char-upcase (char number 0)) (subseq number 1))
        (format nil "section-~a" number))))

(defun section-pointer (rfc number)
  "An XPointer (its xpointer() scheme, over the engine's XPath) to section
NUMBER of RFC's document: the section element of its XML, the section's
anchor in its HTML. Without spaces, as an IRI's fragment."
  (let ((number (canonical-number rfc number)))
    (if (xml-p rfc)
        (format nil "xpointer(//section[@pn='section-~a'])" number)
        (format nil "xpointer(//*:a[@id='~a'])" (html-anchor number)))))

(defun section-href (rfc number)
  "Where section NUMBER of RFC is, as an XLink href: its document in specs/
and the pointer into it."
  (format nil "specs/~a#~a" (file-namestring (spec-file rfc)) (section-pointer rfc number)))

(defun section-web (rfc number)
  "The same section at the RFC Editor."
  (format nil "https://www.rfc-editor.org/rfc/rfc~d.html#~a" rfc (html-anchor (canonical-number rfc number))))

(defun section-node (rfc number)
  "The node SECTION-POINTER identifies, resolved by the engine's XPointer."
  (let ((node (xp:resolve-pointer-string (section-pointer rfc number) (spec-document rfc))))
    (if (listp node) (first node) node)))

(defun section-raw-text (rfc number)
  "Section NUMBER of RFC as text, its own and not its subsections': for XML
its title, paragraphs, figures and lists; for HTML the text after its anchor
up to the next section's, the page breaks (span class=\"grey\") left out."
  (let ((node (section-node rfc number)))
    (if (xml-p rfc)
        (xpath "string-join((name, * except (name, section)) ! string(.), '&#10;')" node)
        (xpath "let $next := (following::*:a[@class = 'selflink'])[1]
                return string-join(following::text()[empty($next) or . << $next]
                                                    [not(ancestor::*:span[@class = 'grey'])], '')"
               node))))

(defun section-text (rfc number)
  "SECTION-RAW-TEXT with its white space normalised: the text a reader the
citation directs there gets."
  (xpath "normalize-space(.)" (section-raw-text rfc number)))

(defun section-title (rfc number)
  "Section NUMBER of RFC's title."
  (if (xml-p rfc)
      (xpath "normalize-space(name)" (section-node rfc number))
      (string-trim ". " (first (uiop:split-string (string-left-trim '(#\. #\Space) (section-raw-text rfc number))
                                                  :separator '(#\Newline))))))

;;; ── The RFCs' notation ──────────────────────────────────────────────

;;; ── RFC text ────────────────────────────────────────────────────────
