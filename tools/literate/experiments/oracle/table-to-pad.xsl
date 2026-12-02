<?xml version="1.0" encoding="UTF-8"?>
<!--
  table-to-pad.xsl — an ORACLE TABLE (oracle/*.table.xml) made into the seed
  of a scratch pad: one cell per row, its expectation taken from the oracle
  (data-expect-from names which), and every $hold-every'th row HELD OUT — a
  cell the requester keeps and a delegate is never sent.

  Two variants:
    stub-visible  role="stub": a lookup table of the VISIBLE rows only, that
                  signals STUB-MISS on anything else. It is what a delegate
                  holding the contract could build from it, and what downstream
                  work can run against today. Promotion refuses a stub.
    engine        the engine as it stands, rendering its answer the way the
                  oracle query did (TYPE:VALUE or !CODE).
-->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns="http://www.w3.org/1999/xhtml">
  <xsl:output method="xml" indent="no"/>
  <xsl:param name="hold-every" select="5"/>

  <xsl:function name="local:lisp-string" xmlns:local="urn:local">
    <xsl:param name="s"/>
    <xsl:sequence select="'&quot;' || replace(replace($s, '\\', '\\\\'), '&quot;', '\\&quot;') || '&quot;'"/>
  </xsl:function>

  <xsl:template match="/table" xmlns:local="urn:local">
    <xsl:variable name="rows" select="row"/>
    <html>
      <head><meta charset="utf-8"/><title>xs:numeric — oracle-seeded pad</title></head>
      <body data-function="spec:xpath31#function(xs::numeric)" data-use="cl"
            data-oracle="{@oracle}" data-generator="{@generator}">
        <div class="prose">
          <p><xsl:value-of select="'Seeded from ' || @generator || ' as answered by ' || @oracle ||
              ': ' || count($rows) || ' rows, every ' || $hold-every || 'th held out.'"/></p>
        </div>

        <section class="variant" id="stub-visible" data-role="stub">
          <h3>stub-visible — the visible rows as a table</h3>
          <pre><code class="language-lisp" id="stub-visible.code">
            <xsl:text>(progn&#10;  (define-condition stub-miss (error) ())&#10;  (defparameter *table* (make-hash-table :test 'equal))&#10;  (dolist (r '(</xsl:text>
            <xsl:for-each select="$rows[position() mod $hold-every ne 0]">
              <xsl:value-of select="'(' || local:lisp-string(@type) || ' ' || local:lisp-string(@lexical) || ' . ' || local:lisp-string(@result) || ')&#10;    '"/>
            </xsl:for-each>
            <xsl:text>))&#10;    (setf (gethash (cons (car r) (cadr r)) *table*) (cddr r)))&#10;  (defun numeric (type lexical)&#10;    (or (gethash (cons type lexical) *table*) (error 'stub-miss))))</xsl:text>
          </code></pre>
        </section>

        <section class="variant" id="engine">
          <h3>engine — cast as xs:numeric, as the engine stands</h3>
          <pre><code class="language-lisp" id="engine.code"><xsl:text>(defun numeric (type lexical)
  (handler-case
      (princ-to-string
       (cl-xml-vocabularies/eval:evaluate-xpath
        (format nil "let $v := ~a(\"~a\") cast as xs:numeric return (if ($v instance of xs:integer) then 'xs:integer' else if ($v instance of xs:decimal) then 'xs:decimal' else if ($v instance of xs:float) then 'xs:float' else if ($v instance of xs:double) then 'xs:double' else 'other') || ':' || string($v)"
                type lexical)))
    (error (c)
      (let* ((s (princ-to-string c))
             (at (loop for i from 0 to (- (length s) 8)
                       when (and (every #'upper-case-p (subseq s i (+ i 4)))
                                 (every #'digit-char-p (subseq s (+ i 4) (+ i 8))))
                         return i)))
        (if at (concatenate 'string "!" (subseq s at (+ at 8))) (format nil "!~a" (type-of c)))))))</xsl:text></code></pre>
        </section>

        <section class="cells" id="cells">
          <h3>cells</h3>
          <xsl:for-each select="$rows">
            <section class="cell" id="c{position()}" data-expect="{local:lisp-string(@result)}"
                     data-expect-from="{/table/@oracle}">
              <xsl:if test="position() mod $hold-every eq 0">
                <xsl:attribute name="data-held-out" select="'true'"/>
              </xsl:if>
              <pre><code class="language-lisp"><xsl:value-of select="'(numeric ' || local:lisp-string(@type) || ' ' || local:lisp-string(@lexical) || ')'"/></code></pre>
            </section>
          </xsl:for-each>
        </section>
      </body>
    </html>
  </xsl:template>
</xsl:stylesheet>
