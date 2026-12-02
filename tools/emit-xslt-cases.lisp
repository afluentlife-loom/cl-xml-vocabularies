;;;; emit-xslt-cases.lisp — the XSLT differential corpus.
;;;;
;;;; WHAT THIS IS. The Swift port has an XPath engine judged by a
;;;; corpus this repo exports (tools/emit-qt3-cases.lisp): CL parses
;;;; the W3C cases, Swift evaluates them, and the two are compared.
;;;; That arrangement carried Swift's XPath to 3382/3382. This is the
;;;; same instrument aimed at XSLT.
;;;;
;;;; WHAT IS DIFFERENT, AND WHY IT MATTERS. For XPath the exported
;;;; unit is an expression plus its IR — Swift is handed a parse to
;;;; agree with. That is NOT the unit here. An XSLT case is
;;;; `stylesheet + source -> result`, and the exported unit is exactly
;;;; that. Swift compiles the stylesheet itself.
;;;;
;;;; Exporting compiled XSLT IR instead was considered and rejected
;;;; before any Swift code was written: the XSLT IR is the whole
;;;; instruction vocabulary, so a wire format for it would be larger
;;;; than the compiler it saves — while XMLLoader and a conformance-
;;;; tested XPath parser already exist on the Swift side. The
;;;; comparison also belongs at transform level because that is the
;;;; level the W3C suite defines; IR agreement is a thing no spec
;;;; says anything about.
;;;;
;;;; THE EXPECTED VALUES ARE MEASURED, NOT ASSERTED. Every `expected`
;;;; below is whatever the CL engine actually produced, captured at
;;;; emit time. None is typed in by hand from reading the spec. That
;;;; is the discipline this port has needed twice already — most
;;;; recently a Swift test asserting `upper-case(12) = "12"`, which
;;;; recorded what the implementation did rather than what the
;;;; language says, and which the oracle disagreed with.
;;;;
;;;; A case whose transform ERRORS is still exported, with its error
;;;; recorded. Refusing to export it would quietly narrow the corpus
;;;; to the cases that already work — the failure mode this session
;;;; has now met three times in test harnesses.

(defpackage #:xslt-case-emit
  (:use #:cl)
  (:export #:emit #:*cases*))

(in-package #:xslt-case-emit)

;;; ===================================================================
;;; The phase-1 cases
;;; ===================================================================
;;;
;;; Deliberately small and deliberately about ONE thing each. They
;;; cover the phase-1 slice: literal result elements, xsl:value-of,
;;; xsl:for-each, template dispatch by match pattern, built-in
;;; template rules, priority, and text vs XML output.

(defparameter *default-source*
  "<doc><a id='1'>alpha</a><a id='2'>beta</a><b>gamma</b></doc>")

(defparameter *cases*
  `(("literal-result-element"
     "<out>hello</out>"
     ,*default-source* :xml)

    ("value-of-context"
     "<out><xsl:value-of select='/doc/a[1]'/></out>"
     ,*default-source* :xml)

    ;; An occurrence indicator followed by `*`. Here as TEXT rather
    ;; than IR on purpose: the Swift side has its own XPath parser and
    ;; never sees this engine's parse (tools/emit-qt3-cases.lisp hands
    ;; it IR), so the `?*` lexer ambiguity item 4 fixed here is a
    ;; question only a text-level case can ask it. `xs:integer?`
    ;; closes the sequence type and `*` is multiplication; the same
    ;; two characters after a map or array are the wildcard lookup.
    ("cast-optional-then-multiply"
     "<out><xsl:value-of select='1 cast as xs:integer? * 2'/></out>"
     ,*default-source* :xml)

    ("value-of-numeric"
     "<out><xsl:value-of select='count(/doc/a)'/></out>"
     ,*default-source* :xml)

    ("for-each"
     "<out><xsl:for-each select='/doc/a'><i><xsl:value-of select='@id'/></i></xsl:for-each></out>"
     ,*default-source* :xml)

    ("text-output-method"
     "<xsl:value-of select='/doc/b'/>"
     ,*default-source* :text)

    ("xsl-text-preserves-space"
     "<xsl:text>  spaced  </xsl:text>"
     ,*default-source* :text)

    ;; An EMPTY template, which is not what this was first called.
    ;; The shorthand wraps every body in match='/', so a `` body is a
    ;; template that matches the root and produces nothing — the
    ;; built-in rules never get a look in. The real built-in-rule case
    ;; is `built-in-rule-for-unmatched-element` below, and the oracle
    ;; is what said so: this answered "" where copied-through text
    ;; would have answered "alphabetagamma".
    ("empty-template-produces-nothing"
     ""
     ,*default-source* :text)

    ("literal-attribute"
     "<out kind='fixed'><xsl:value-of select='/doc/b'/></out>"
     ,*default-source* :xml)

    ("nested-literals"
     "<a><b><c>deep</c></b></a>"
     ,*default-source* :xml)

    ("empty-element-serialization"
     "<out><empty/></out>"
     ,*default-source* :xml)

    ("value-of-separator-default"
     "<out><xsl:value-of select='/doc/a'/></out>"
     ,*default-source* :xml)

    ("xsl-if-true"
     "<xsl:if test='count(/doc/a) = 2'>yes</xsl:if>"
     ,*default-source* :text)

    ("xsl-if-false"
     "<xsl:if test='count(/doc/a) = 99'>yes</xsl:if>"
     ,*default-source* :text)

    ("escaping-in-text"
     "<out><xsl:value-of select=\"'a &amp; b &lt; c'\"/></out>"
     ,*default-source* :xml)

    ;; --- Beyond phase 1 -------------------------------------------
    ;;
    ;; These are here to MEASURE THE FRONTIER, not because they are
    ;; expected to pass. A corpus containing only what already works
    ;; reports a pass rate and nothing else; the Swift side records
    ;; each of these as a refusal, and a refusal that turns into a
    ;; wrong answer is exactly what wants catching.

    ("attribute-value-template"
     "<out id='{/doc/a[1]/@id}'/>"
     ,*default-source* :xml)

    ("xsl-choose"
     "<xsl:choose><xsl:when test='count(/doc/a) = 2'>two</xsl:when><xsl:otherwise>other</xsl:otherwise></xsl:choose>"
     ,*default-source* :text)

    ("xsl-copy-of"
     "<out><xsl:copy-of select='/doc/b'/></out>"
     ,*default-source* :xml)

    ("xsl-comment"
     "<out><xsl:comment>note</xsl:comment></out>"
     ,*default-source* :xml)

    ("xsl-element-computed-name"
     "<xsl:element name='dyn'><xsl:value-of select='/doc/b'/></xsl:element>"
     ,*default-source* :xml)

    ("xsl-attribute-instruction"
     "<out><xsl:attribute name='k'>v</xsl:attribute></out>"
     ,*default-source* :xml)

    ("xsl-variable"
     "<xsl:variable name='n' select='count(/doc/a)'/><xsl:value-of select='$n'/>"
     ,*default-source* :text)

    ("xsl-sort"
     "<out><xsl:for-each select='/doc/a'><xsl:sort select='@id' order='descending'/><i><xsl:value-of select='@id'/></i></xsl:for-each></out>"
     ,*default-source* :xml)

    ;; XPath 3.0 URI-qualified names, end to end through both
    ;; engines. The prefix the SOURCE binds is irrelevant — `Q{urn:x}`
    ;; names the namespace directly — so this also pins that neither
    ;; engine quietly falls back to matching on local name.
    ("eqname-selects-by-uri"
     "<out><xsl:value-of select=\"//Q{urn:x}a\"/></out>"
     "<r xmlns:p='urn:x'><p:a>hit</p:a><a>miss</a></r>" :xml)

    ("eqname-empty-uri-is-no-namespace"
     "<out><xsl:value-of select=\"//Q{}a\"/></out>"
     "<r xmlns:p='urn:x'><p:a>hit</p:a><a>miss</a></r>" :xml)

    ("eqname-wrong-uri-selects-nothing"
     "<out><xsl:value-of select=\"count(//Q{urn:other}a)\"/></out>"
     "<r xmlns:p='urn:x'><p:a>hit</p:a><a>miss</a></r>" :xml)

    ("eqname-function-name"
     "<out><xsl:value-of select=\"Q{http://www.w3.org/2005/xpath-functions}upper-case('ab')\"/></out>"
     ,*default-source* :xml)

    ("eqname-type-name"
     "<out><xsl:value-of select=\"1 instance of Q{http://www.w3.org/2001/XMLSchema}integer\"/></out>"
     ,*default-source* :xml)

    ("eqname-type-name-wrong-uri"
     "<out><xsl:value-of select=\"1 instance of Q{urn:nonsense}integer\"/></out>"
     ,*default-source* :xml)

    ("namespaced-literal-element"
     "<x:out xmlns:x='urn:x'><xsl:value-of select='/doc/b'/></x:out>"
     ,*default-source* :xml)

    ;; --- Phase 3: the gaps, and their edges -----------------------

    ("avt-mixed-literal-and-expression"
     "<out id='pre-{/doc/a[1]/@id}-post'/>"
     ,*default-source* :xml)

    ("avt-doubled-braces-are-literal"
     "<out id='{{not an expression}}'/>"
     ,*default-source* :xml)

    ("avt-brace-inside-string-literal"
     "<out id=\"{concat('}', /doc/a[1]/@id)}\"/>"
     ,*default-source* :xml)

    ("choose-falls-to-otherwise"
     "<xsl:choose><xsl:when test='false()'>W1</xsl:when><xsl:when test='false()'>W2</xsl:when><xsl:otherwise>OTHER</xsl:otherwise></xsl:choose>"
     ,*default-source* :text)

    ("choose-takes-first-true-when"
     "<xsl:choose><xsl:when test='true()'>W1</xsl:when><xsl:when test='true()'>W2</xsl:when><xsl:otherwise>OTHER</xsl:otherwise></xsl:choose>"
     ,*default-source* :text)

    ("choose-no-otherwise-no-match"
     "<xsl:choose><xsl:when test='false()'>W1</xsl:when></xsl:choose>"
     ,*default-source* :text)

    ("copy-of-deep-with-attributes"
     "<out><xsl:copy-of select='/doc/a'/></out>"
     ,*default-source* :xml)

    ("copy-of-atomic"
     "<out><xsl:copy-of select='count(/doc/a)'/></out>"
     ,*default-source* :xml)

    ("comment-from-expression"
     "<out><xsl:comment><xsl:value-of select='/doc/b'/></xsl:comment></out>"
     ,*default-source* :xml)

    ("element-computed-name-from-avt"
     "<xsl:element name='e-{/doc/a[1]/@id}'>x</xsl:element>"
     ,*default-source* :xml)

    ("attribute-instruction-computed"
     "<out><xsl:attribute name='k-{/doc/a[1]/@id}'>v</xsl:attribute>body</out>"
     ,*default-source* :xml)

    ("variable-scope-is-following-siblings"
     "<xsl:variable name='n' select=\"'first'\"/><xsl:value-of select='$n'/>"
     ,*default-source* :text)

    ("variable-from-body-fragment"
     "<xsl:variable name='v'>frag</xsl:variable><xsl:value-of select='$v'/>"
     ,*default-source* :text)

    ("variable-shadowing-in-inner-scope"
     "<xsl:variable name='v' select=\"'outer'\"/><xsl:for-each select='/doc/a[1]'><xsl:variable name='v' select=\"'inner'\"/><xsl:value-of select='$v'/></xsl:for-each><xsl:value-of select='$v'/>"
     ,*default-source* :text)

    ("sort-descending-string"
     "<out><xsl:for-each select='/doc/a'><xsl:sort select='@id' order='descending'/><i><xsl:value-of select='@id'/></i></xsl:for-each></out>"
     ,*default-source* :xml)

    ;; String vs numeric sorting differ here: "10" sorts BEFORE "9" as
    ;; a string and after it as a number.
    ("sort-numeric-vs-string"
     "<out><xsl:for-each select='/nums/n'><xsl:sort select='.' data-type='number'/><i><xsl:value-of select='.'/></i></xsl:for-each></out>"
     "<nums><n>9</n><n>10</n><n>1</n></nums>" :xml)

    ("sort-string-default"
     "<out><xsl:for-each select='/nums/n'><xsl:sort select='.'/><i><xsl:value-of select='.'/></i></xsl:for-each></out>"
     "<nums><n>9</n><n>10</n><n>1</n></nums>" :xml)

    ;; position() and last() inside for-each. Phase 1 never set them,
    ;; so they answered 0 — invisible until something asked.
    ("position-and-last-in-for-each"
     "<out><xsl:for-each select='/doc/a'><i><xsl:value-of select='position()'/>/<xsl:value-of select='last()'/></i></xsl:for-each></out>"
     ,*default-source* :xml))
  "(NAME TEMPLATE-BODY SOURCE OUTPUT-METHOD).

   TEMPLATE-BODY is the content of a single `match='/'` template —
   the common shape, kept as a shorthand so a case reads as the one
   thing it is testing. Cases needing several templates use the
   *MULTI-TEMPLATE-CASES* table below instead.")

(defparameter *multi-template-cases*
  `(("apply-templates-two-rules"
     "<xsl:template match='/'><out><xsl:apply-templates select='/doc/*'/></out></xsl:template>
      <xsl:template match='a'>[A<xsl:value-of select='@id'/>]</xsl:template>
      <xsl:template match='b'>[B]</xsl:template>"
     ,*default-source* :xml)

    ;; A named test beats `*`: priority 0 vs -0.5. If dispatch ignored
    ;; priority and took document order, this would answer [STAR].
    ("priority-name-beats-wildcard"
     "<xsl:template match='/'><out><xsl:apply-templates select='/doc/b'/></out></xsl:template>
      <xsl:template match='*'>[STAR]</xsl:template>
      <xsl:template match='b'>[B]</xsl:template>"
     ,*default-source* :xml)

    ;; No rule for `a`, so the built-in rule applies and its text
    ;; children are copied.
    ("built-in-rule-for-unmatched-element"
     "<xsl:template match='/'><out><xsl:apply-templates select='/doc/*'/></out></xsl:template>
      <xsl:template match='b'>[B]</xsl:template>"
     ,*default-source* :xml)

    ;; apply-templates with no select: the children of the current
    ;; node, which is not the same as `/doc/*` when the context moves.
    ("modes"
     "<xsl:template match='/'><out><xsl:apply-templates select='/doc/b' mode='m'/></out></xsl:template>
      <xsl:template match='b'>[PLAIN]</xsl:template>
      <xsl:template match='b' mode='m'>[MODE]</xsl:template>"
     ,*default-source* :xml)

    ("call-template-with-param"
     "<xsl:template match='/'><out><xsl:call-template name='t'><xsl:with-param name='p' select=\"'X'\"/></xsl:call-template></out></xsl:template>
      <xsl:template name='t'><xsl:param name='p'/>[<xsl:value-of select='$p'/>]</xsl:template>"
     ,*default-source* :xml)

    ("explicit-priority-overrides-default"
     "<xsl:template match='/'><out><xsl:apply-templates select='/doc/b'/></out></xsl:template>
      <xsl:template match='*' priority='9'>[STAR]</xsl:template>
      <xsl:template match='b'>[B]</xsl:template>"
     ,*default-source* :xml)

    ("mode-declaration-order-reversed"
     "<xsl:template match='/'><out><xsl:apply-templates select='/doc/b' mode='m'/></out></xsl:template>
      <xsl:template match='b' mode='m'>[MODE]</xsl:template>
      <xsl:template match='b'>[PLAIN]</xsl:template>"
     ,*default-source* :xml)

    ("mode-unmatched-falls-to-built-in"
     "<xsl:template match='/'><out><xsl:apply-templates select='/doc/a' mode='m'/></out></xsl:template>
      <xsl:template match='a'>[PLAIN]</xsl:template>"
     ,*default-source* :xml)

    ("call-template-param-default"
     "<xsl:template match='/'><out><xsl:call-template name='t'/></out></xsl:template>
      <xsl:template name='t'><xsl:param name='p' select=\"'DEF'\"/>[<xsl:value-of select='$p'/>]</xsl:template>"
     ,*default-source* :xml)

    ("position-in-apply-templates"
     "<xsl:template match='/'><out><xsl:apply-templates select='/doc/a'/></out></xsl:template>
      <xsl:template match='a'>[<xsl:value-of select='position()'/>]</xsl:template>"
     ,*default-source* :xml)

    ("apply-templates-with-sort"
     "<xsl:template match='/'><out><xsl:apply-templates select='/doc/a'><xsl:sort select='@id' order='descending'/></xsl:apply-templates></out></xsl:template>
      <xsl:template match='a'>[<xsl:value-of select='@id'/>]</xsl:template>"
     ,*default-source* :xml)

    ("apply-templates-default-select"
     "<xsl:template match='/'><out><xsl:apply-templates/></out></xsl:template>
      <xsl:template match='doc'>[DOC:<xsl:apply-templates select='b'/>]</xsl:template>
      <xsl:template match='b'>[B]</xsl:template>"
     ,*default-source* :xml))
  "(NAME TEMPLATES SOURCE OUTPUT-METHOD) — full template text.")

;;; ===================================================================
;;; JSON
;;; ===================================================================

(defun json-escape (s)
  (with-output-to-string (out)
    (loop for ch across s
          do (case ch
               (#\" (write-string "\\\"" out))
               (#\\ (write-string "\\\\" out))
               (#\Newline (write-string "\\n" out))
               (#\Return (write-string "\\r" out))
               (#\Tab (write-string "\\t" out))
               (t (if (< (char-code ch) 32)
                      (format out "\\u~4,'0x" (char-code ch))
                      (write-char ch out)))))))

(defun json-string (s) (format nil "\"~a\"" (json-escape (princ-to-string s))))

;;; ===================================================================
;;; Building and running
;;; ===================================================================

(defun stylesheet-text (templates method)
  "A complete stylesheet around TEMPLATES with the given output METHOD.

   Coerced to a full character string: cxml:parse reads a
   simple-base-string as octets, which is a papercut this repo has
   hit before."
  (coerce
   (format nil "<xsl:stylesheet version='3.0' ~
                  xmlns:xsl='http://www.w3.org/1999/XSL/Transform'>~
                <xsl:output method='~(~a~)'/>~a</xsl:stylesheet>"
           method templates)
   '(simple-array character (*))))

(defun run-case (templates source method)
  "Transform SOURCE with TEMPLATES. Returns (values output error)."
  (handler-case
      (values (cl-xml-vocabularies/xslt:transform-string
               (stylesheet-text templates method)
               (coerce source '(simple-array character (*))))
              nil)
    (error (c) (values nil (princ-to-string c)))))

(defun collect ()
  "Every case as (name templates source method output error)."
  (append
   (loop for (name body source method) in *cases*
         for templates = (format nil "<xsl:template match='/'>~a</xsl:template>" body)
         collect (multiple-value-bind (out err) (run-case templates source method)
                   (list name templates source method out err)))
   (loop for (name templates source method) in *multi-template-cases*
         collect (multiple-value-bind (out err) (run-case templates source method)
                   (list name templates source method out err)))))

(defun emit (&optional path)
  "Write the corpus as JSON. Returns (values written errored)."
  (let* ((path (or path
                   (merge-pathnames
                    "swift-xml-vocabularies/Tests/XSLTTests/Resources/xslt-cases.json"
                    (asdf:system-source-directory :cl-xml-vocabularies))))
         (rows (collect))
         (errored (count-if #'sixth rows)))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede
                              :external-format :utf-8)
      (format out "[~%")
      (loop for row in rows
            for firstp = t then nil
            do (destructuring-bind (name templates source method output error) row
                 (unless firstp (format out ",~%"))
                 (format out "{\"name\":~a,\"stylesheet\":~a,\"source\":~a,\"method\":~a,"
                         (json-string name)
                         (json-string (stylesheet-text templates method))
                         (json-string source)
                         (json-string (string-downcase (symbol-name method))))
                 (if error
                     (format out "\"error\":~a}" (json-string error))
                     (format out "\"expected\":~a}" (json-string output)))))
      (format out "~%]~%"))
    (format t "~&emitted ~a (~D cases, ~D errored)~%"
            (file-namestring path) (length rows) errored)
    (values (length rows) errored)))
