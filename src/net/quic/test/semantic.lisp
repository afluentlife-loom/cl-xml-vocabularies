;;;; quic/test/semantic.lisp — the RFCs' semantic forms: made by
;;;; cl-xml-vocabularies' XSLT from the RFCs in specs/
;;;; (specs/to-semantic-rfcxml.xsl for RFC XML, to-semantic-rfchtml.xsl for
;;;; the RFC Editor's HTML), kept in specs/semantic/ so that what a transform
;;;; made, and anything it left out, can be seen and diffed, and read by the
;;;; tests as values, never parsed.
;;;;
;;;; Each form says what it was made from (the source's and the stylesheet's
;;;; SHA-256). Q1 checks that each kept form is the one the transform makes
;;;; now, and that it accounts for its source: a section for every section,
;;;; a figure for every figure.

(in-package #:cl-selvedge-quic-test)

(defparameter *rfcs* '(9000 9001 9002 9221 5869 8439 8446 8448 9113 7541 9110 7301
    5280 8017 4055 5480 5758 9525 6066 7515 7518 7519 9218 9651
    9114 9204)
  "The RFCs in specs/: QUIC's and what it stands on, then HTTP/2's (9113,
its HPACK 7541, 9110's semantics, and 7301's ALPN, by which TLS picks
it), which shares the TLS; then a client's: certificates and their paths
(5280), RSA (8017, and 4055 for RSA-PSS in certificates), EC keys and ECDSA in certificates (5480, 5758), a
server's name (9525, and 6066's server_name), and APNs' token (JWS 7515, JWA 7518, JWT 7519); then
HTTP's extensible priorities (9218) and the Structured Fields its Priority
field is written in (9651); then HTTP/3 (9114) and its QPACK (9204).")

(defun semantic-file (rfc)
  (merge-pathnames (format nil "semantic/rfc~d.xml" rfc) *specs*))

(defun stylesheet-file (rfc)
  (merge-pathnames (if (xml-p rfc) "to-semantic-rfcxml.xsl" "to-semantic-rfchtml.xsl") *specs*))

(defun file-sha256 (path)
  (ironclad:byte-array-to-hex-string (ironclad:digest-file :sha256 path)))

(defun make-semantic (rfc)
  "RFC's semantic form as the stylesheet makes it now, as text."
  (let ((stylesheet (stylesheet-file rfc)))
    (cl-xml-vocabularies/xslt:transform-to-string
     (nav:parse-xml (coerce (uiop:read-file-string stylesheet :external-format :utf-8) '(simple-array character (*))))
     (spec-document rfc)
     :base-uri (namestring stylesheet)
     :parameters (list (cons "source" (file-namestring (spec-file rfc)))
                       (cons "source-sha256" (file-sha256 (spec-file rfc)))
                       (cons "stylesheet-sha256" (file-sha256 stylesheet))
                       (cons "number" (princ-to-string rfc))))))

(defun write-semantic-forms (&optional (rfcs *rfcs*))
  "Make each of RFCS's semantic forms and keep it in specs/semantic/."
  (dolist (rfc rfcs rfcs)
    (let ((path (semantic-file rfc)))
      (ensure-directories-exist path)
      (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
        (write-string (make-semantic rfc) out)))))

(defun semantic (rfc)
  "RFC's kept semantic form, parsed."
  (or (gethash (list :semantic rfc) *documents*)
      (setf (gethash (list :semantic rfc) *documents*)
            (nav:parse-xml (coerce (uiop:read-file-string (semantic-file rfc) :external-format :utf-8)
                                   '(simple-array character (*)))))))

(defun semantic-value (rfc expression)
  "EXPRESSION, an XPath, over RFC's semantic form: its one string."
  (let ((value (xpath expression (semantic rfc))))
    (if (listp value) (first value) value)))

;;; ── Reading values ──────────────────────────────────────────────────

(defun value-of (element-path rfc)
  "The value of the statement, dump or figure ELEMENT-PATH selects in RFC's
semantic form: its hex as octets where it has hex, else its value."
  (let ((hex (semantic-value rfc (format nil "string((~a)/@hex)" element-path)))
        (value (semantic-value rfc (format nil "string((~a)/@value)" element-path))))
    (if (plusp (length hex)) (hex-octets hex) value)))

(defun section-path (number)
  (format nil "//section[@number = ~a]" (xpath-string (string-downcase number))))

(defun statement (rfc number name &key figure last)
  "The value of the statement NAME in section NUMBER of RFC (in its figure
FIGURE, from 1, when given; the last such with LAST)."
  (value-of (format nil "(~a~@[/figure[@n = ~d]~]//statement[@name = ~a])[~:[1~;last()~]]"
                    (section-path number) figure (xpath-string name) last)
            rfc))

(defun figure-octets (rfc number index)
  "Figure INDEX (from 1) of section NUMBER of RFC, which is only hex."
  (value-of (format nil "~a/figure[@n = ~d][@kind = 'octets']" (section-path number) index) rfc))

(defun dump (rfc number label)
  "The octets of the hex dump LABEL (\"Plaintext\") in section NUMBER of RFC."
  (value-of (format nil "~a/dump[@label = ~a]" (section-path number) (xpath-string label)) rfc))

(defun printed-state (rfc number label)
  "The sixteen words of the state printed under LABEL (its beginning) in
section NUMBER of RFC."
  (let ((words (semantic-value rfc (format nil "string((~a/state[starts-with(@label, ~a)])[1]/@words)"
                                          (section-path number) (xpath-string label)))))
    (coerce (mapcar (lambda (w) (parse-integer w :radix 16)) (uiop:split-string words :separator '(#\Space)))
            '(simple-array (unsigned-byte 32) (16)))))

(defun section-prose (rfc number)
  "Section NUMBER of RFC's paragraphs, from its semantic form."
  (semantic-value rfc (format nil "string-join(~a/p, ' ')" (section-path number))))

;;; ── Accounting ──────────────────────────────────────────────────────

(defun semantic-differences ()
  "For each RFC, what is wrong with its kept semantic form: not the one the
transform makes now; not made from the source and stylesheet there now; not
accounting for every section and figure of its source."
  (loop for rfc in *rfcs*
        for kept = (uiop:read-file-string (semantic-file rfc) :external-format :utf-8)
        for problems = (remove nil
                               (list (unless (string= kept (make-semantic rfc))
                                       "not the form the transform makes now")
                                     (unless (string= (semantic-value rfc "string(/rfc/@source-sha256)")
                                                      (file-sha256 (spec-file rfc)))
                                       "made from another source")
                                     (let ((sections (xpath (if (xml-p rfc)
                                                                "count(//section[starts-with(@pn, 'section-')])"
                                                                "count(//*:a[@class = 'selflink'])")
                                                            (spec-document rfc)))
                                           (kept-sections (xpath "count(//section[@number])" (semantic rfc))))
                                       (unless (= sections kept-sections)
                                         (format nil "~d sections for the source's ~d" kept-sections sections)))
                                     (when (xml-p rfc)
                                       (let ((figures (xpath "count(//section//(artwork | sourcecode))" (spec-document rfc)))
                                             (kept-figures (xpath "count(//figure)" (semantic rfc))))
                                         (unless (= figures kept-figures)
                                           (format nil "~d figures for the source's ~d" kept-figures figures))))))
        when problems collect (format nil "RFC ~d: ~{~a~^; ~}" rfc problems)))
