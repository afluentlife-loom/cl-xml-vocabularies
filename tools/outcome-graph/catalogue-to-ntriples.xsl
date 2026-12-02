<?xml version="1.0" encoding="utf-8"?>
<!--
  catalogue-to-ntriples.xsl — a test catalogue's spec references as RDF (afl-tog T3, 2026-10-22):
  each test SET to the specification anchors and section numbers its <link> elements name, so
  an outcome joins to the section it tests and, through specs.ttl, to the code citing that
  section (tools/outcome-graph.lisp).

  Input: the catalogue document (QT3 / QT4 qt-fots-catalog, or the XSLT 3.0 / 4.0
  xslt-test-catalog). Parameters: corpus (qt3 | qt4 | xslt30 | xslt40), root (the corpus
  directory as a file: URI ending in /). Each test-set file is read with document().

  The catalogues write spec references two ways:
    <link type="spec" document="http://www.w3.org/TR/xpath-functions-30/" idref="func-abs"/>
    <link section-number="19.8.8"/>   (XSLT, case level)
  An idref is emitted as :testsSpecAnchor <spec:KEY#idref> for every KEY of the document's
  family that specs.ttl knows (QT3 cites the 3.0 texts, specs.ttl tracks 3.1 and 4.0, so the
  anchor is offered to each and joins where it exists, through owl:sameAs). A section number is
  emitted as :testsSectionRef [ :refSpec :Spec-KEY ; :refNumber "§N" ] for the same keys.
-->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:f="urn:cl-xml-vocabularies:outcome-graph"
    exclude-result-prefixes="#all">

  <xsl:output method="text" encoding="utf-8"/>

  <xsl:param name="corpus" as="xs:string" required="yes"/>
  <xsl:param name="root" as="xs:string" required="yes"/>
  <!-- prefixes this document's blank-node labels (results-to-ntriples.xsl's $bnode) -->
  <xsl:param name="bnode" as="xs:string" select="'k'"/>

  <xsl:variable name="o" select="'https://afluentlife.com/cl-xml-vocabularies/ontology/'"/>
  <xsl:variable name="t" select="'urn:cl-xml-vocabularies:test:'"/>
  <xsl:variable name="nl" select="'&#10;'"/>

  <xsl:function name="f:lit" as="xs:string">
    <xsl:param name="s" as="xs:string"/>
    <xsl:sequence select="concat('&quot;',
        replace(replace(replace(replace(replace($s, '\\', '\\\\'), '&quot;', '\\&quot;'),
                '&#10;', '\\n'), '&#13;', '\\r'), '&#9;', '\\t'),
        '&quot;')"/>
  </xsl:function>

  <xsl:function name="f:triple" as="xs:string">
    <xsl:param name="s" as="xs:string"/>
    <xsl:param name="p" as="xs:string"/>
    <xsl:param name="obj" as="xs:string"/>
    <xsl:sequence select="concat($s, ' &lt;', $o, $p, '&gt; ', $obj, ' .', $nl)"/>
  </xsl:function>

  <!-- the spec keys (specs.ttl's spec:KEY) a <link>'s document names: by family, every
       edition specs.ttl tracks; XSLT corpora name no document and mean XSLT -->
  <xsl:function name="f:keys" as="xs:string*">
    <xsl:param name="document" as="xs:string"/>
    <xsl:variable name="d" select="lower-case($document)"/>
    <xsl:sequence select="
      if (contains($d, 'functions') or contains($d, 'funcops')) then ('fn-20', 'fn-30', 'fn-31', 'fn-40')
      else if (contains($d, 'serialization')) then ('ser-31', 'ser-40')
      else if (contains($d, 'datamodel')) then 'xdm-31'
      else if (contains($d, 'xquery')) then ('xquery-31', 'xquery-40')
      else if (contains($d, 'xslt') or $d = '') then
        (if (starts-with($corpus, 'xslt')) then ('xslt-30', 'xslt-40', 'xslt-streaming-40') else ())
      else if (contains($d, 'xpath')) then ('xpath-20', 'xpath-31', 'xpath-40')
      else ()"/>
  </xsl:function>

  <!-- spec:xslt-30 is :Spec-Xslt30 in specs.ttl -->
  <xsl:function name="f:spec-resource" as="xs:string">
    <xsl:param name="key" as="xs:string"/>
    <xsl:sequence select="concat('&lt;', $o, 'Spec-',
        string-join(for $p in tokenize($key, '-')
                    return concat(upper-case(substring($p, 1, 1)), substring($p, 2)), ''), '&gt;')"/>
  </xsl:function>

  <xsl:template match="/">
    <xsl:for-each select="/*/*[local-name() = 'test-set']">
      <xsl:variable name="key" select="if (starts-with($corpus, 'xslt')) then string(@name) else string(@file)"/>
      <xsl:variable name="set" select="concat('&lt;', $t, 'set:', $corpus, ':', encode-for-uri($key), '&gt;')"/>
      <xsl:variable name="doc" select="document(concat($root, @file))"/>
      <xsl:variable name="id" select="generate-id()"/>
      <xsl:value-of select="f:triple($set, 'setName', f:lit($key))"/>
      <xsl:value-of select="f:triple($set, 'inCorpus', concat('&lt;', $t, 'corpus:', $corpus, '&gt;'))"/>
      <xsl:value-of select="f:triple(concat('&lt;', $t, 'corpus:', $corpus, '&gt;'), 'corpusName', f:lit($corpus))"/>
      <xsl:for-each select="$doc//*[local-name() = 'link']">
        <xsl:variable name="keys" select="f:keys(string(@document))"/>
        <xsl:if test="@idref">
          <xsl:variable name="idref" select="encode-for-uri(string(@idref))"/>
          <xsl:for-each select="$keys">
            <xsl:value-of select="f:triple($set, 'testsSpecAnchor',
                                  concat('&lt;spec:', ., '#', $idref, '&gt;'))"/>
          </xsl:for-each>
        </xsl:if>
        <xsl:if test="@section-number">
          <xsl:variable name="n" select="concat('§', normalize-space(@section-number))"/>
          <xsl:variable name="link" select="position()"/>
          <xsl:for-each select="$keys">
            <xsl:variable name="b" select="concat('_:', $bnode, $id, 'l', $link, 'k', position())"/>
            <xsl:value-of select="f:triple($set, 'testsSectionRef', $b)"/>
            <xsl:value-of select="f:triple($b, 'refSpec', f:spec-resource(.))"/>
            <xsl:value-of select="f:triple($b, 'refNumber', f:lit($n))"/>
          </xsl:for-each>
        </xsl:if>
      </xsl:for-each>
    </xsl:for-each>
  </xsl:template>

</xsl:stylesheet>
