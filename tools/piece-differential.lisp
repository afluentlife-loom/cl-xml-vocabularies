;;;; piece-differential.lisp — the piece-table result sink against the
;;;; tree builder, byte for byte.
;;;;
;;;; The gate the Swift build proved out (narrative/piece-table-2026-08):
;;;; every corpus transform runs through BOTH result sinks and the two
;;;; serialisations must be identical. Three of the four Swift defects
;;;; lived in exactly the corners a smoke test skips — late attributes,
;;;; namespace carriage on copies, declaration ordering — and all three
;;;; were found by this comparison, not by reading the code.
;;;;
;;;; Each case ran FOUR ways until internal record of 2026-12-06 (decision of 2026-12-06) retired the
;;;; tree sink, the first of them: tree sink over the STP source (the
;;;; incumbent), piece sink over the same source, and piece sink over a
;;;; SCAFFOLD parse of the same source — the last is what exercises the
;;;; record-run blit, which is the port's whole point. Since then each
;;;; case runs THREE ways, and the piece sink over the parsed source is
;;;; the reference the two others are held to byte for byte (internal record of 2026-12-06
;;;; measured it equal to the tree sink over this corpus before the
;;;; retirement). A case where one byte leg errors must error in the
;;;; other too: both-refused is agreement, one-sided is a failure.
;;;;
;;;; The last is the DEPENDENCY-FREE path and is reported separately
;;;; because it cannot compare bytes; see the block above RUN-RAW for
;;;; what it does instead and why. It was added 2026-08-17 on noticing
;;;; that the three byte legs gate the piece BUILDER and none of them
;;;; reaches the piece SERIALISER at all.
;;;;
;;;; CAVEAT the large-document run taught: a source holding LITERAL
;;;; carriage returns once made the legs' SOURCES differ before either
;;;; sink ran, because string-input parse-xml then skipped §2.11 line-end
;;;; normalisation (task_5a715b12). No longer so: nav:parse-xml is the
;;;; scaffold, which reads a string as its UTF-8 octets, §2.11 included
;;;; (internal record of 2026-11-14, pinned in xqueryx-tests). It still holds for cxml:parse /
;;;; fxml:parse of a Lisp STRING — CHECK-RESULT-DOCUMENTS' stylesheet —
;;;; so a CR there would reach the transform unnormalised. Every leg here
;;;; reads ONE parsed source, so a line end cannot part them: this suite is
;;;; blind to line ends by construction, not a witness to them.

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;; The oracle side parses with cxml-stp and reads it through the STP
;; navigator backend: declared here since 2026-10-02, when /impl stopped
;; bringing cxml-stp (narrative/stp-out-of-core-2026-10).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/dom-stp"))

(unless (find-package "XSLT-CASE-EMIT")
  (load (merge-pathnames "tools/emit-xslt-cases.lisp"
                         (asdf:system-source-directory :cl-xml-vocabularies))))

(defpackage #:piece-differential
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:xslt #:cl-xml-vocabularies/xslt))
  (:export #:check #:check-output-spec))

(in-package #:piece-differential)

(defun modulo-declaration-newline (s)
  "S with the one newline that may follow a leading XML declaration
   removed. The incumbent (the cxml proxy chain) always writes one; the
   piece and octet serialisers write it only when indenting (2026-09-16,
   output-0721). No sentence fixes the convention, so the differential
   compares everything BUT that byte."
  (if (and (stringp s) (>= (length s) 5) (string= s "<?xml" :end1 5))
      (let ((end (search "?>" s)))
        (if (and end (< (+ end 2) (length s)) (char= (char s (+ end 2)) #\Newline))
            (concatenate 'string (subseq s 0 (+ end 2)) (subseq s (+ end 3)))
            s))
      s))

(defun run-one (sheet-doc source method sink)
  "Serialise one transform, or (values nil error-string)."
  (handler-case
      (multiple-value-bind (result compiled)
          (xslt:transform sheet-doc
                          (if (stringp source)
                              (nav:parse-xml source)
                              source)
                          :result-sink sink)
        (values (modulo-declaration-newline
                 (xslt:serialize-result
                  result
                  (let ((spec (xslt::xslt-stylesheet-output-spec compiled)))
                    (or spec (xslt::make-xslt-output-spec
                              :method (or method :xml))))
                  compiled))
                nil))
    (error (c) (values nil (princ-to-string c)))))

;;;; ---- The dependency-free leg ----
;;;;
;;;; The three legs above all end in XSLT:SERIALIZE-RESULT, whose
;;;; default :FINISH :DOCUMENT converts the piece table back into
;;;; cxml-stp and writes it with cxml. So they gate the piece BUILDER.
;;;; The piece SERIALISER — :FINISH :RAW plus NAV:PIECE-TO-XML-OCTETS,
;;;; the path with no cxml, stp or fxml in it — was reached by none of
;;;; them, which is the wrong way round: the path we intend to ship was
;;;; the unguarded one and the path we intend to retire was the one the
;;;; gate protected.
;;;;
;;;; BYTES, and it took a day to earn that. This leg compared CANONICAL
;;;; forms when it was added, because PIECE-TO-XML-OCTETS ignored the
;;;; output spec and so could not match the incumbent's formatting.
;;;; Tier 2 (XSLT:SERIALIZE-PIECE-RESULT) closed that, and the leg was
;;;; tightened the same day: the dependency-free path is now held to
;;;; the same standard as the other three — the same BYTES as the
;;;; incumbent, not merely the same infoset.
;;;;
;;;; `html`, `xhtml` and character maps are the remaining exception.
;;;; The piece path REFUSES them (PIECE-SERIALISABLE-P answers before
;;;; the transform runs) rather than approximating, and the leg counts
;;;; the refusals instead of passing them.
;;;;
;;;; Note that the corpus this leg runs is not sufficient on its own —
;;;; it sets only `method`. See *OUTPUT-SPEC-CASES* below for the rest
;;;; of the parameters, which had no coverage anywhere until Tier 2.

(defun output-method (method)
  "Normalised method keyword; NIL (unspecified) defaults to xml."
  (if (null method)
      :xml
      (let ((m (string-downcase (string method))))
        (cond ((string= m "text") :text)
              ((string= m "html") :html)
              ((string= m "xhtml") :xhtml)
              (t :xml)))))

(defun run-raw (sheet-doc source method)
  "Transform through the dependency-free path and serialise it there
   too, honouring the stylesheet's output spec.
   Returns (values string error-string) or (values :unsupported nil).

   BYTES, NOT CANONICAL, since 2026-08-17. This leg compared canonical
   forms for exactly as long as PIECE-TO-XML-OCTETS ignored the output
   spec; now that XSLT:SERIALIZE-PIECE-RESULT honours it, the leg holds
   the dependency-free path to the same standard as the other three —
   the same bytes as the incumbent, not merely the same infoset."
  (handler-case
      (multiple-value-bind (result compiled)
          (xslt:transform sheet-doc
                          (if (stringp source) (nav:parse-xml source) source)
                          :result-sink :pieces :finish :raw)
        (let ((spec (or (xslt::xslt-stylesheet-output-spec compiled)
                        (xslt::make-xslt-output-spec :method (or method :xml)))))
          (if (xslt:piece-serialisable-p spec)
              (values (modulo-declaration-newline (xslt:serialize-piece-result result spec)) nil)
              (values :unsupported nil))))
    (error (c) (values nil (princ-to-string c)))))

;;;; ---- Output-spec cases (added with Tier 2, 2026-08-17) ----
;;;;
;;;; WHY A SECOND CORPUS. The shared hand corpus sets exactly ONE
;;;; xsl:output attribute — `method` — as its STYLESHEET-TEXT template
;;;; makes plain. So leg 4 going green on 58 cases says the two
;;;; serialisers agree about `method`, and says NOTHING about `indent`,
;;;; `cdata-section-elements`, DOCTYPE, `standalone`, `version` or
;;;; `omit-xml-declaration`. Landing Tier 2 on that green would be
;;;; claiming coverage the corpus cannot give.
;;;;
;;;; These cases exist to be the missing evidence, and they are kept
;;;; HERE rather than added to emit-xslt-cases.lisp because that corpus
;;;; is shared with the Swift export and the Saxon differential; a
;;;; parameter this serialiser is being taught is not their business.
;;;;
;;;; Each is compared BYTE FOR BYTE against the proxy serialiser, which
;;;; is the reference. Where they disagree the piece side is wrong by
;;;; definition — the incumbent is what ships today.

(defparameter *output-spec-cases*
  '(("indent-element-only"
     "indent='yes'"
     "<out><a><b>x</b></a></out>")
    ("indent-mixed-content"
     ;; The trap: whitespace around a text node CHANGES THE DATA, so
     ;; mixed content must not be indented however deep it sits.
     "indent='yes'"
     "<out><p>text <em>and</em> more</p></out>")
    ("indent-empty-element"
     "indent='yes'"
     "<out><a/><b></b></out>")
    ("indent-nested-in-mixed"
     ;; Whether an element inside mixed content may itself be indented
     ;; is a separate question from whether its parent may be, and the
     ;; two serialisers had to be made to agree on it. Arbitrated
     ;; against Saxon, not decided from the spec.
     "indent='yes'"
     "<out><p>a <em><b>x</b></em> b</p></out>")
    ("indent-off-by-default"
     ""
     "<out><a><b>x</b></a></out>")
    ("cdata-section-element"
     "cdata-section-elements='script'"
     "<out><script>if (a &lt; b) return;</script></out>")
    ("cdata-not-named"
     "cdata-section-elements='script'"
     "<out><other>if (a &lt; b) return;</other></out>")
    ("cdata-containing-close"
     ;; `]]>` inside the content must be split across two sections.
     "cdata-section-elements='d'"
     "<out><d>a]]&gt;b</d></out>")
    ("declaration-emitted"
     "omit-xml-declaration='no'"
     "<out><a/></out>")
    ("declaration-standalone-yes"
     "omit-xml-declaration='no' standalone='yes'"
     "<out><a/></out>")
    ("declaration-standalone-no"
     "omit-xml-declaration='no' standalone='no'"
     "<out><a/></out>")
    ("declaration-version-1.1"
     ;; cxml's sink hardcodes version="1.0", so this travels the same
     ;; take-over path as standalone and is here to hold it.
     "omit-xml-declaration='no' version='1.1'"
     "<out><a/></out>")
    ("declaration-plain-unchanged"
     ;; The GUARD on the narrowness of that take-over: with nothing
     ;; cxml cannot express, cxml must still write the declaration and
     ;; the bytes must be what they always were.
     "omit-xml-declaration='no'"
     "<out><a/></out>")
    ("doctype-system-only"
     "doctype-system='out.dtd'"
     "<out><a/></out>")
    ("doctype-public-and-system"
     "doctype-public='-//X//DTD Out//EN' doctype-system='out.dtd'"
     "<out><a/></out>")
    ("doctype-with-declaration"
     "omit-xml-declaration='no' doctype-system='out.dtd'"
     "<out><a/></out>")
    ("text-method-explicit"
     "method='text'"
     "<out>alpha<a>beta</a></out>")
    ;; ---- html / xhtml (2026-08-18) ----
    ("html-void-no-slash"
     "method='html'"
     "<html><body><br/><img src='x.png'/></body></html>")
    ("html-nonvoid-expanded"
     ;; `<div/>` is read by HTML4 parsers as an UNCLOSED div, which is
     ;; why §7.3 requires the expanded form.
     "method='html'"
     "<html><body><div/><span/></body></html>")
    ("html-no-declaration"
     "method='html' omit-xml-declaration='no'"
     "<html><body><p>x</p></body></html>")
    ("html-meta-injected"
     "method='html'"
     "<html><head><title>t</title></head><body/></html>")
    ("html-meta-not-duplicated"
     "method='html'"
     "<html><head><meta http-equiv='Content-Type' content='text/html'/><title>t</title></head><body/></html>")
    ("html-meta-suppressed"
     "method='html' include-content-type='no'"
     "<html><head><title>t</title></head><body/></html>")
    ("xhtml-void-keeps-slash"
     "method='xhtml'"
     "<html><body><br/><hr/></body></html>")
    ("xhtml-nonvoid-expanded"
     "method='xhtml'"
     "<html><body><div/></body></html>")
    ("xhtml-meta-injected"
     "method='xhtml'"
     "<html><head><title>t</title></head><body/></html>")
    ;; ---- probes, written to test PREDICTIONS rather than to pass ----
    ("html-script-content"
     ;; HTML serialisation says script/style text is NOT escaped.
     ;; Neither engine implements that; Saxon does. Predicted to
     ;; diverge from BOTH of us, which is a finding about the rule
     ;; being absent, not about the port.
     "method='html'"
     "<html><body><script>if (a &lt; b) x();</script></body></html>")
    ("html-style-content"
     "method='html'"
     "<html><head><style>a &gt; b { color: red }</style></head><body/></html>")
    ("html-script-ampersand"
     ;; `&&` is the common case and the one that makes escaped script
     ;; output visibly broken in a browser.
     "method='html'"
     "<html><body><script>if (a &amp;&amp; b) x();</script></body></html>")
    ("xhtml-script-content"
     ;; The XHTML output method serialises as XML, so escaping SHOULD
     ;; still apply here — asked of Saxon rather than assumed, because
     ;; getting this backwards would corrupt every XHTML script.
     "method='xhtml'"
     "<html><body><script>if (a &lt; b) x();</script></body></html>")
    ("html-script-attr-still-escaped"
     ;; Raw text is a property of the CONTENT of script/style, not of
     ;; the element — its attributes escape normally.
     "method='html'"
     "<html><body><script src='a.js?x=1&amp;y=2'>if (a &lt; b) x();</script></body></html>")
    ("html-boolean-attribute"
     ;; `checked="checked"` minimises to `checked` in HTML output.
     "method='html'"
     "<html><body><input checked='checked'/></body></html>"
     "<html><body><input checked></body></html>")
    ("html-boolean-value-differs"
     ;; Value is not the name. Minimising would DESTROY information,
     ;; so the answer here decides whether the rule keys on the name
     ;; alone or on name-equals-value.
     "method='html'"
     "<html><body><input checked='true'/></body></html>")
    ("html-boolean-value-empty"
     "method='html'"
     "<html><body><input checked=''/></body></html>")
    ("html-boolean-not-in-list"
     ;; A non-boolean attribute whose value happens to equal its name.
     ;; If this minimises, the rule is value-equality; if not, there is
     ;; a fixed attribute list and `foo` is not on it.
     "method='html'"
     "<html><body><input foo='foo'/></body></html>")
    ("html-boolean-others"
     "method='html'"
     "<html><body><select multiple='multiple'><option selected='selected'/></select><input disabled='disabled' readonly='readonly'/></body></html>"
     "<html><body><select multiple><option selected></option></select><input disabled readonly></body></html>")
    ("html-boolean-case-mismatch"
     ;; Does the name/value comparison fold case?
     "method='html'"
     "<html><body><input checked='CHECKED'/></body></html>"
     "<html><body><input checked></body></html>")
    ("html-boolean-html5-only"
     ;; `required` and `hidden` are HTML5 boolean attributes, absent
     ;; from the HTML4 list. Decides how far the table reaches.
     "method='html'"
     "<html><body><input required='required' hidden='hidden'/></body></html>"
     "<html><body><input required hidden></body></html>")
    ("html-boolean-wrong-element"
     ;; `checked` on a div. Decides whether the table is keyed by
     ;; ATTRIBUTE alone or by (element, attribute) pairs.
     "method='html'"
     "<html><body><div checked='checked'>x</div></body></html>")
    ("xhtml-boolean-not-minimised"
     ;; XHTML is XML: a minimised attribute is not well-formed there.
     "method='xhtml'"
     "<html><body><input checked='checked'/></body></html>")
    ("html-attr-containing-slash-gt"
     ;; Aimed squarely at the incumbent's TAIL REGEX, which rewrites
     ;; `<name …/>` anywhere in the FINISHED STRING. If `>` survives
     ;; unescaped in an attribute value, a void element carrying one
     ;; can be truncated by a pass that has no idea where markup ends.
     ;; A structural emitter cannot make this mistake.
     "method='html'"
     "<html><body><img alt='a/&gt;b' src='s.png'/></body></html>"))
  "(name output-attributes literal-result &optional expected-when-diverging).

   The literal result is emitted by a match='/' template, so the case
   is entirely about how a known tree SERIALISES rather than about
   what the transform computes.

   A FOURTH ELEMENT MEANS THE TWO SERIALISERS ARE NOT EXPECTED TO
   AGREE. Two reasons, and the second arrived later than the first:
   the incumbent is WRONG, or the incumbent CANNOT EXPRESS the right
   answer at all. Boolean-attribute minimisation is the second kind:
   cxml's sink always writes an attribute as name, equals, quoted
   value, straight out of SAX:START-ELEMENT, and offers no hook. The
   proxy chain therefore has no way to emit a VALUELESS attribute
   short of reimplementing cxml's attribute writing against its
   internals — which would deepen exactly the dependency this path
   exists to remove. Every one of them was
   arbitrated by running the same stylesheet through SaxonC-HE rather
   than by reading the spec and deciding for ourselves — the piece
   output matched Saxon in all four, the proxy output in none. The
   string is then the ORACLE-BACKED expected value for the piece path,
   so it is pinned rather than merely different, and the day the
   incumbent is fixed the divergence count drops and this entry comes
   out. Recording the defect beats deleting the case.")

(defun output-spec-stylesheet (attrs body)
  (format nil "<xsl:stylesheet version='1.0' ~
                 xmlns:xsl='http://www.w3.org/1999/XSL/Transform'>~
                 ~@[<xsl:output ~A/>~]~
                 <xsl:template match='/'>~A</xsl:template>~
               </xsl:stylesheet>"
          (and (plusp (length attrs)) attrs)
          body))

(defun check-output-spec (&key verbose)
  "The output-spec cases through both serialisers, byte for byte.
   Returns (values pass fail diverging).

   A case with no expected value must AGREE with the incumbent. A case
   with one must match THAT (the Saxon-arbitrated answer) and is
   counted as a known divergence rather than a pass or a failure — the
   suite stays green while the defect stays visible, and a piece-side
   regression still fails because the expected string is exact."
  (let ((pass 0) (fail 0) (diverging 0) (skipped 0))
    (dolist (row *output-spec-cases*)
      (destructuring-bind (name attrs body &optional expected) row
        (let* ((sheet (output-spec-stylesheet attrs body))
               (sheet-doc (handler-case (nav:parse-xml sheet) (error () nil))))
          (if (null sheet-doc)
              (progn (incf fail)
                     (format t "~&  OUTPUT-SPEC ~A: stylesheet did not parse~%" name))
              (let ((tree (handler-case
                              (multiple-value-bind (r c)
                                  (xslt:transform sheet-doc (nav:parse-xml "<in/>"))
                                (modulo-declaration-newline
                                 (xslt:serialize-result
                                  r (xslt::xslt-stylesheet-output-spec c) c)))
                            (error (e) (list :error (princ-to-string e)))))
                    (raw (multiple-value-bind (v e)
                             (run-raw sheet-doc "<in/>" nil)
                           (or v (list :error e)))))
                (cond
                  ((consp tree)
                   (incf fail)
                   (format t "~&  OUTPUT-SPEC ~A: incumbent errored: ~A~%"
                           name (second tree)))
                  ((eq raw :unsupported) (incf skipped))
                  (expected
                   (cond
                     ((and (stringp raw) (string= raw expected))
                      (incf diverging)
                      (when verbose
                        (format t "~&  OUTPUT-SPEC ~A: diverges as recorded~%" name)))
                     (t
                      (incf fail)
                      (format t "~&  OUTPUT-SPEC ~A: piece output moved off the ~
                                 oracle-backed value~%    expected: ~S~%    got:      ~S~%"
                              name expected raw))))
                  ((and (stringp raw) (string= tree raw))
                   (incf pass)
                   (when verbose (format t "~&  OUTPUT-SPEC ~A ok: ~S~%" name tree)))
                  (t
                   (incf fail)
                   (format t "~&  OUTPUT-SPEC ~A:~%    tree: ~S~%    raw:  ~S~%"
                           name tree raw))))))))
    (format t "~&output-spec (piece vs proxy serialiser, BYTES): ~D pass, ~D fail~@[, ~D skipped~]~%"
            pass fail (and (plusp skipped) skipped))
    (when (plusp diverging)
      (format t "~&  ~D recorded divergence(s) where the incumbent is wrong or ~
                 cannot express the answer (arbitrated against SaxonC-HE); ~
                 piece output pinned to the oracle~%"
              diverging))
    (values pass fail diverging)))

(defun canonical (result)
  "RESULT (string or octets) in Canonical XML, or NIL if unparseable."
  (handler-case
      (nav:piece-to-c14n-octets
       (nav:pd-from-scaffold
        (nav:scaffold-parse
         (if (stringp result)
             (sb-ext:string-to-octets result :external-format :utf-8)
             result))))
    (error () nil)))


;;; ------------------------------------------------------------------
;;; Secondary results (xsl:result-document), both sinks, byte for byte.
;;;
;;; A secondary tree is built on the SAME sink as the principal since
;;; 2026-08-18 — a piece transform's registry holds piece DOCUMENT
;;; nodes, and SERIALIZE-RESULT accepts them. Nothing else in the gate
;;; ran xsl:result-document on the piece sink, so this leg exists to
;;; make that path a red line rather than an assumption.

(defparameter *result-document-stylesheet*
  "<xsl:stylesheet version='2.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:p='urn:p'>
  <xsl:output indent='no'/>
  <xsl:template match='/'>
    <main><xsl:value-of select='count(//item)'/></main>
    <xsl:result-document href='a.xml'>
      <p:out xmlns:q='urn:q'><xsl:for-each select='//item'><i n='{@n}'><xsl:copy-of select='.'/></i></xsl:for-each>text&amp;more<!--c--><?pi x?></p:out>
    </xsl:result-document>
    <xsl:result-document href='b.txt' method='text'>plain <xsl:value-of select='//item[1]/@n'/></xsl:result-document>
  </xsl:template>
</xsl:stylesheet>")

(defparameter *result-document-source*
  "<r><item n='1'>x</item><item n='2'><b/></item></r>")

(defun check-result-documents (&key verbose)
  "Principal + two secondaries on the piece sink, the stylesheet parsed by
   cxml-stp and by the scaffold; the secondaries must be piece nodes and
   every string must match across the two byte for byte. Until internal record of 2026-12-06
   the comparison was across sinks, the tree sink (STP) the reference.
   Returns (values pass fail)."
  (let ((pass 0) (fail 0))
    (flet ((run (parse)
             (let ((sheet (funcall parse *result-document-stylesheet*)))
               (multiple-value-bind (res compiled secondaries)
                   (xslt:transform sheet (nav:parse-xml *result-document-source*)
                                   :result-sink :pieces :finish :raw)
                 (let ((spec (xslt::xslt-stylesheet-output-spec compiled)))
                   (list (modulo-declaration-newline (xslt:serialize-result res spec compiled))
                         (modulo-declaration-newline
                          (xslt:serialize-result (gethash "a.xml" secondaries) spec compiled))
                         (xslt:serialize-result (gethash "b.txt" secondaries)
                                                (xslt::make-xslt-output-spec :method :text) compiled)
                         (nav:piece-node-p (gethash "a.xml" secondaries)))))))
           (is (name ok)
             (if ok (incf pass) (progn (incf fail) (format t "~&  result-document FAIL: ~A~%" name)))
             (when verbose (format t "~&  result-document ~A: ~:[FAIL~;ok~]~%" name ok))))
      (let ((stp (handler-case (run (lambda (s) (cxml:parse s (cxml-stp:make-builder))))
                   (error (e) (list :error (princ-to-string e)))))
            (pieces (handler-case (run #'nav:parse-xml) (error (e) (list :error (princ-to-string e))))))
        (cond
          ((or (eq (first stp) :error) (eq (first pieces) :error))
           (incf fail 4)
           (format t "~&  result-document ERROR: stp stylesheet ~S / scaffold stylesheet ~S~%" stp pieces))
          (t
           (is "principal bytes agree" (string= (first stp) (first pieces)))
           (is "a.xml bytes agree" (string= (second stp) (second pieces)))
           (is "b.txt (text) bytes agree" (string= (third stp) (third pieces)))
           (is "piece sink's secondary is a piece node" (and (fourth stp) (fourth pieces)))))))
    (format t "~&result-document (pieces, both stylesheet backends, BYTES): ~D pass, ~D fail~%" pass fail)
    (values pass fail)))

;;; ------------------------------------------------------------------
;;; Namespace declaration order (internal record of 2026-11-19): one literal result element
;;; with two or more namespaces, through both sinks, from a stylesheet
;;; parsed by cxml-stp and by the scaffold. The declarations are a set
;;; (XDM 3.1 §6.2.3), but ONE engine writes them in one order: sorted by
;;; prefix, the default namespace first, in both sinks (internal record of 2026-11-20,
;;; decision of 2026-11-20) — so the bytes are a function of the stylesheet's text,
;;; whichever backend parsed it, and are SaxonC-HE 12.9's (its start tags,
;;; recorded by internal record of 2026-11-19 on the Apple M5 Max machine, are the expectation). Until internal record of 2026-11-19
;;; the tree sink wrote the reverse of the order bound (cxml-stp's
;;; STP:SERIALIZE) and parted from the piece sink on 16 of 21 such cells;
;;; from internal record of 2026-11-19 to internal record of 2026-11-20 both wrote the element's own name's binding
;;; first and then the reader's order, which cxml-stp and the scaffold
;;; answer differently (internal record of 2026-11-19: 10 of these 32 cells not Saxon's).
;;; The third writer, the octet sink a caller passes as its result sink,
;;; wrote the order bound until internal record of 2026-11-20 (decision of 2026-11-20: 5 of its 16 cells
;;; not Saxon's); all three now sort through SORT-DECLARATIONS-BY-PREFIX,
;;; and each sink's cell holds its bytes to the tree sink's: 48 cells.
;;; Beside them, decision of 2026-11-20's booked shapes and their controls (below):
;;; 42 cells, the octet sink's late declaration an expected difference.

(defparameter *namespace-order-shapes*
  '(("own-inherited+lre" "xmlns:p='urn:p'" "<p:out xmlns:q='urn:q'/>"
     "<p:out xmlns:p=\"urn:p\" xmlns:q=\"urn:q\"/>")
    ("two-on-lre" "" "<out xmlns:a='urn:a' xmlns:b='urn:b'/>"
     "<out xmlns:a=\"urn:a\" xmlns:b=\"urn:b\"/>")
    ("two-on-lre-ba" "" "<out xmlns:b='urn:b' xmlns:a='urn:a'/>"
     "<out xmlns:a=\"urn:a\" xmlns:b=\"urn:b\"/>")
    ("own-on-lre+one" "" "<p:out xmlns:p='urn:p' xmlns:q='urn:q'/>"
     "<p:out xmlns:p=\"urn:p\" xmlns:q=\"urn:q\"/>")
    ("one+own-on-lre" "" "<p:out xmlns:q='urn:q' xmlns:p='urn:p'/>"
     "<p:out xmlns:p=\"urn:p\" xmlns:q=\"urn:q\"/>")
    ("two-inherited" "xmlns:a='urn:a' xmlns:b='urn:b'" "<out/>"
     "<out xmlns:a=\"urn:a\" xmlns:b=\"urn:b\"/>")
    ("three-mixed" "xmlns:a='urn:a' xmlns:p='urn:p'" "<p:out xmlns:z='urn:z' xmlns:b='urn:b'/>"
     "<p:out xmlns:a=\"urn:a\" xmlns:b=\"urn:b\" xmlns:p=\"urn:p\" xmlns:z=\"urn:z\"/>")
    ("a.xml" "xmlns:p='urn:p'" "<p:out xmlns:q='urn:q'><i/></p:out>"
     "<p:out xmlns:p=\"urn:p\" xmlns:q=\"urn:q\">"))
  "(LABEL STYLESHEET-DECLARATIONS LITERAL-RESULT-ELEMENT SAXON-START-TAG):
   the shapes internal record of 2026-11-19 S1 measured and a.xml's literal result element, each
   with the start tag SaxonC-HE 12.9 wrote for it (internal record of 2026-11-19's
   s1-order.txt, its SAXON rows, verbatim).")

;;; THE BOOKED DIFFERENCE (decision of 2026-11-20, internal record of 2026-11-21; internal record of 2026-11-20 R1). The
;;; octet sink holds a start tag's namespace DECLARATIONS until its next
;;; attribute or its close, and writes every attribute at its event: the
;;; full hold (aa2b216b) gave byte identity here but delayed each
;;; attribute's bytes by one event, which the XQueryX SW3 holdback cell
;;; pins. So where a declaration is accepted AFTER the tag's first
;;; attribute — an attribute in a namespace not yet in scope declared by
;;; the fixup (%O-DECLARE-ATTRIBUTE-PREFIX), or an xsl:namespace after an
;;; xsl:attribute — the octet sink writes it after that attribute, and the
;;; tree and pieces writers before every attribute. Both are well-formed,
;;; and the order is not the serializer's to keep (XSLT and XQuery
;;; Serialization 3.1 §5, XML Output Method: `The order of attribute and
;;; namespace nodes in the two trees MAY be different'). Each such cell
;;; holds the octet sink to its booked bytes, NOT the tree sink's, and to
;;; the tree sink's infoset (both re-parsed and written in Canonical XML
;;; 1.1, whose attribute and namespace order is its own); a cell whose
;;; octet bytes become the tree's is red, the booking to be lifted.

(defparameter *namespace-order-booked*
  '(("attr-fixup"
     "<out><xsl:attribute name='z:x' namespace='urn:z'>1</xsl:attribute><xsl:attribute name='a:y' namespace='urn:a'>2</xsl:attribute></out>"
     "<out xmlns:z=\"urn:z\" z:x=\"1\" xmlns:a=\"urn:a\" a:y=\"2\"/>")
    ("lre-attr-fixup"
     "<out x='1'><xsl:attribute name='a:y' namespace='urn:a'>2</xsl:attribute></out>"
     "<out x=\"1\" xmlns:a=\"urn:a\" a:y=\"2\"/>")
    ("element-attr-fixup"
     "<xsl:element name='p:out' namespace='urn:p'><xsl:attribute name='x'>1</xsl:attribute><xsl:attribute name='a:y' namespace='urn:a'>2</xsl:attribute></xsl:element>"
     "<p:out xmlns:p=\"urn:p\" x=\"1\" xmlns:a=\"urn:a\" a:y=\"2\"/>")
    ("attr-then-namespace"
     "<out><xsl:attribute name='x'>1</xsl:attribute><xsl:namespace name='a'>urn:a</xsl:namespace></out>"
     "<out x=\"1\" xmlns:a=\"urn:a\"/>")
    ("attr-fixup-then-namespace"
     "<out><xsl:attribute name='z:x' namespace='urn:z'>1</xsl:attribute><xsl:namespace name='a'>urn:a</xsl:namespace></out>"
     "<out xmlns:z=\"urn:z\" z:x=\"1\" xmlns:a=\"urn:a\"/>"))
  "(LABEL CONTENT OCTET-BYTES): every shape internal record of 2026-11-21 S1 found where a
   declaration arrives after an attribute is written, with the octet sink's
   bytes as measured there — an EXPECTED difference from the tree and pieces
   writers, booked by decision of 2026-11-20.")

(defparameter *namespace-order-controls*
  '(("one-attr-fixup"
     "<out><xsl:attribute name='z:x' namespace='urn:z'>1</xsl:attribute></out>")
    ("namespace-then-attr"
     "<out><xsl:namespace name='a'>urn:a</xsl:namespace><xsl:attribute name='x'>1</xsl:attribute></out>"))
  "(LABEL CONTENT): the booking's boundary — every declaration arrives before
   the first attribute, so the three writers stay byte-equal.")

(defun check-namespace-order (&key verbose)
  "Every *NAMESPACE-ORDER-SHAPES* shape as the principal result, from a
   cxml-stp and a scaffold stylesheet, through :PIECES with the default
   :FINISH, :PIECES with :FINISH :RAW and an OCTET SINK passed as the result
   sink (the streaming serializer; internal record of 2026-11-20): one cell a shape × backend ×
   sink, passing when that sink's start tag is SaxonC-HE's recorded one byte
   for byte (the declarations sorted by prefix) and its whole serialisation
   is byte-identical to the default-finish result's. Then every
   *NAMESPACE-ORDER-BOOKED* shape (decision of 2026-11-20) the same way: its two piece
   cells byte-identical to the default-finish result's, its octet cell its
   booked bytes, NOT the reference's, and the reference's infoset (both
   canonicalized by CANONICAL-XML-OCTETS, which re-parses them); and every
   *NAMESPACE-ORDER-CONTROLS* shape byte-equal across the three sinks. Until
   internal record of 2026-12-06 the reference was the tree sink (:TREE, STP), retired with it.
   The two piece cells take one path today (FINISH-RESULT answers the piece
   root, so :DOCUMENT and :RAW coincide): they hold that coincidence.
   Returns (values pass fail)."
  (let ((pass 0) (fail 0))
    (flet ((run (sheet-text parse sink finish)
             (handler-case
                 (multiple-value-bind (res compiled)
                     (xslt:transform (funcall parse sheet-text) (nav:parse-xml "<r/>")
                                     :result-sink sink :finish finish)
                   (xslt:serialize-result res (xslt::xslt-stylesheet-output-spec compiled) compiled))
               (error (e) (format nil "ERROR ~A" e))))
           (run-octet (sheet-text parse)
             (handler-case
                 (let ((octet (nav:make-octet-sink :method :xml)))
                   (xslt:transform (funcall parse sheet-text) (nav:parse-xml "<r/>")
                                   :result-sink octet :finish :raw)
                   (nav:octet-sink-string octet))
               (error (e) (format nil "ERROR ~A" e))))
           (start-tag (out)
             (subseq out 0 (min (length out) (1+ (or (position #\> out) (length out))))))
           (canonical (out)
             ;; NIL when OUT does not re-parse (err:SERE0024)
             (handler-case (nav::canonical-xml-octets
                            (sb-ext:string-to-octets out :external-format :utf-8))
               (error () nil)))
           (backends ()
             (list (list "stp" (lambda (s) (cxml:parse (coerce s '(simple-array character (*)))
                                                       (cxml-stp:make-builder))))
                   (list "scaffold" #'nav:parse-xml))))
      (loop for (label declarations lre saxon) in *namespace-order-shapes*
            for text = (format nil "<xsl:stylesheet version='2.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform' ~A><xsl:output omit-xml-declaration='yes'/><xsl:template match='/'>~A</xsl:template></xsl:stylesheet>"
                               declarations lre)
            do (loop for (backend parse) in (backends)
                     for reference = (run text parse :pieces :document)
                     do (loop for (sink out) in (list (list "pieces" reference)
                                                      (list "raw" (run text parse :pieces :raw))
                                                      (list "octet" (run-octet text parse)))
                              for agree = (string= reference out)
                              for ok = (and agree (string= (start-tag out) saxon))
                              do (if ok (incf pass) (incf fail))
                                 (when (or verbose (not ok))
                                   (format t "~&  namespace-order ~A ~A ~A: ~:[FAIL~;ok~] ~A | saxon ~A~:[ | parts from the default-finish result~;~]~%"
                                           label backend sink ok (start-tag out) saxon agree)))))
      ;; decision of 2026-11-20: the booked shapes (BOOKED their octet bytes) and the
      ;; controls (BOOKED nil: byte equality in all three sinks)
      (loop for (label content booked)
              in (append *namespace-order-booked*
                         (mapcar (lambda (c) (list (first c) (second c) nil))
                                 *namespace-order-controls*))
            for text = (format nil "<xsl:stylesheet version='2.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'><xsl:output omit-xml-declaration='yes'/><xsl:template match='/'>~A</xsl:template></xsl:stylesheet>"
                               content)
            do (loop for (backend parse) in (backends)
                     for reference = (run text parse :pieces :document)
                     do (loop for (sink out) in (list (list "pieces" reference)
                                                      (list "raw" (run text parse :pieces :raw))
                                                      (list "octet" (run-octet text parse)))
                              for verdict = (cond ((eql 0 (search "ERROR" reference)) :error)
                                                  ((or (null booked) (string/= sink "octet"))
                                                   (if (string= reference out) :ok :parts))
                                                  ((string= reference out) :unexpected-match)
                                                  ((string/= out booked) :not-booked)
                                                  ((let ((c (canonical out)))
                                                     (not (and c (equalp c (canonical reference)))))
                                                   :infoset)
                                                  (t :ok))
                              do (if (eq verdict :ok) (incf pass) (incf fail))
                                 (when (or verbose (not (eq verdict :ok)))
                                   (format t "~&  namespace-order ~A ~A ~A~:[~; booked~]: ~:[FAIL~;ok~] ~A~A~%"
                                           label backend sink (and booked (string= sink "octet"))
                                           (eq verdict :ok) out
                                           (ecase verdict
                                             (:ok "")
                                             (:error " | the default-finish result refused")
                                             (:parts (format nil " | parts from the default-finish result ~A" reference))
                                             (:unexpected-match
                                              " | UNEXPECTED MATCH: the octet sink now writes the default-finish result's bytes — decision of 2026-11-20's booking can be lifted")
                                             (:not-booked
                                              (format nil " | not its booked bytes ~A (decision of 2026-11-20)" booked))
                                             (:infoset
                                              (format nil " | does not re-parse to the default-finish result's infoset ~A (decision of 2026-11-20 books only the order)" reference)))))))))
    (format t "~&namespace-order (three sinks, BYTES, against Saxon; late declarations booked, decision of 2026-11-20): ~D pass, ~D fail~%" pass fail)
    (values pass fail)))

(defun check (&key verbose)
  "Run the hand corpus through the piece sink over the parsed source and
   over a scaffold (the blit), and through the dependency-free serialiser;
   compare bytes. Until internal record of 2026-12-06 a :TREE leg (the STP sink) was the
   reference. Returns (values pass fail)."
  (let ((rows (append
               (loop for (name body source method)
                       in (symbol-value (find-symbol "*CASES*" "XSLT-CASE-EMIT"))
                     collect (list name
                                   (funcall (find-symbol "STYLESHEET-TEXT"
                                                         "XSLT-CASE-EMIT")
                                            (format nil "<xsl:template match='/'>~a</xsl:template>"
                                                    body)
                                            method)
                                   source method))
               (loop for (name templates source method)
                       in (symbol-value (find-symbol "*MULTI-TEMPLATE-CASES*"
                                                     "XSLT-CASE-EMIT"))
                     collect (list name
                                   (funcall (find-symbol "STYLESHEET-TEXT"
                                                         "XSLT-CASE-EMIT")
                                            templates method)
                                   source method))))
        (pass 0) (fail 0)
        (raw-pass 0) (raw-fail 0) (raw-skip-method 0) (raw-skip-infoset 0)
        (skipped-names '()))
    (dolist (row rows)
      (destructuring-bind (name sheet source method) row
        (let ((sheet-doc (handler-case (nav:parse-xml sheet)
                           (error () nil))))
          (if (null sheet-doc)
              (incf pass)         ; unparseable stylesheet: no sink ran
              ;; internal record of 2026-12-06: the :TREE leg (the STP sink and its fxml proxy
              ;; serialiser, the incumbent the others answered to) went with
              ;; the sink; the parsed source's piece result is the reference
              (multiple-value-bind (pieces piece-error)
                  (run-one sheet-doc source method :pieces)
                (multiple-value-bind (blitted blit-error)
                    (let ((scaffold (handler-case
                                        (nav:scaffold-parse source)
                                      (error () nil))))
                      (if scaffold
                          (run-one sheet-doc scaffold method :pieces)
                          (values pieces piece-error)))   ; scaffold refused: skip leg
                  (cond
                    ((and piece-error blit-error)
                     (incf pass))   ; both legs refused — agreement
                    ((and pieces blitted (string= pieces blitted))
                     (incf pass))
                    (t
                     (incf fail)
                     (format t "~&  PIECE-DIFF ~A:~%    pieces: ~A~%    blit:   ~A~%"
                             name
                             (or pieces (format nil "ERROR ~A" piece-error))
                             (or blitted (format nil "ERROR ~A" blit-error)))))
                  ;; ---- Leg 4: the dependency-free serialiser ----
                  ;; Only where the pieces leg produced output to
                  ;; compare against. A case it refused is the other
                  ;; leg's business, judged above.
                  (when pieces
                    (multiple-value-bind (raw raw-error)
                        (run-raw sheet-doc source method)
                      (cond
                        ;; html / xhtml / character maps: the proxy
                        ;; serialiser owns those rules and this path
                        ;; refuses rather than approximating them.
                        ((eq raw :unsupported)
                         (incf raw-skip-method)
                         (push (list name :needs-proxy-serialiser
                                     (output-method method))
                               skipped-names))
                        ((and (stringp raw) (string= pieces raw))
                         (incf raw-pass))
                        (t
                         (incf raw-fail)
                         (format t "~&  PIECE-RAW ~A:~%    pieces: ~S~%    raw:    ~A~%"
                                 name pieces
                                 (cond (raw-error (format nil "ERROR ~A" raw-error))
                                       ((null raw) "no output")
                                       (t (format nil "~S" raw))))))))))))
        (when verbose (format t "~&  ~A done~%" name))))
    (format t "~&piece-differential: ~D pass, ~D fail~%" pass fail)
    ;; The skip BREAKDOWN, not just a count. A count is not
    ;; evidence -- that lesson cost three months on the refusal list
    ;; in piece-serialiser-2026-08, where sixty-seven refusals looked
    ;; healthy and one oddly-worded member of them was a conformance
    ;; gap. `method` skips are the Tier 2 debt (the serialiser does
    ;; not honour the output spec); `no-infoset` skips are cases whose
    ;; result is not an XML document at all.
    (format t "~&piece-raw (dependency-free serialiser, BYTES): ~D pass, ~D fail, ~D skipped~%"
            raw-pass raw-fail (+ raw-skip-method raw-skip-infoset))
    (when (plusp (+ raw-skip-method raw-skip-infoset))
      (format t "~&  skipped: ~D needing the proxy serialiser (html/xhtml/character maps), ~D with no infoset~%"
              raw-skip-method raw-skip-infoset)
      (when verbose
        (dolist (n (reverse skipped-names)) (format t "    ~S~%" n))))
    ;; The piece document's side tables are LAZY: every fresh document
    ;; shares three never-written empty tables until a writer goes
    ;; through PD-ENSURE-*. A writer that bypasses ENSURE writes into
    ;; the SHARED table and corrupts every document at once — after
    ;; the whole corpus has run through both sinks, they must still be
    ;; empty. Counted as one case so a regression is a red line, not a
    ;; silent smear.
    (multiple-value-bind (rd-pass rd-fail) (check-result-documents :verbose verbose)
      (incf pass rd-pass) (incf fail rd-fail))
    (multiple-value-bind (no-pass no-fail) (check-namespace-order :verbose verbose)
      (incf pass no-pass) (incf fail no-fail))
    (let ((clean (nav::pd-shared-empty-tables-clean-p)))
      (format t "~&piece shared-empty-tables: ~:[FAIL — a writer bypassed pd-ensure-*~;pass~]~%" clean)
      (if clean (incf pass) (incf fail)))
    (values (+ pass raw-pass) (+ fail raw-fail))))
