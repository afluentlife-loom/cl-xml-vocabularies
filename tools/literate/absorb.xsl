<?xml version="1.0" encoding="UTF-8"?>
<!--
  tools/literate/absorb.xsl — carry form edits into a literate XHTML source.

  An identity transform over the XHTML, driven by $edits: a small document
  (parsed with fn:parse-xml) listing what an edit to the tangled .lisp did,
  form by form, addressed by identity — never by offset:

    <edits>
      <replace for="FILE#ID" nl="N"><![CDATA[form text]]></replace>
      <delete  for="FILE#ID"/>
      <insert  after="FILE#ID-or-empty" for="FILE#ID" xml-id="typed id or empty"
               head="defun" name="…" nl="N"><![CDATA[form text]]></insert>
    </edits>

  With $edits empty it is the CANONICALIZER: every managed XHTML is kept in
  this serializer's form (weave writes through it), so an absorbed edit
  changes only the blocks it names. Replaced 2026-09-30 a first cut that
  did this by string surgery over the XHTML, whose prose test matched
  "<p" against every <pre> and refused every delete and rename.
-->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:h="http://www.w3.org/1999/xhtml"
    xmlns="http://www.w3.org/1999/xhtml"
    exclude-result-prefixes="h">
  <xsl:output method="xml" encoding="UTF-8" cdata-section-elements="h:code h:pre"/>

  <xsl:param name="edits" select="'&lt;edits/&gt;'"/>
  <xsl:variable name="e" select="parse-xml($edits)/edits"/>

  <xsl:mode on-no-match="shallow-copy"/>

  <!-- delete: the whole section of a block whose form is gone -->
  <xsl:template match="h:section[.//h:code/@data-for = $e/delete/@for]"/>

  <!-- … and the whitespace that followed it, so a deletion leaves no gap -->
  <xsl:template match="text()[not(normalize-space())]
                             [preceding-sibling::*[1][self::h:section]
                                                     [.//h:code/@data-for = $e/delete/@for]]"/>

  <!-- replace: the block's text and its trailing newlines -->
  <xsl:template match="h:code[@data-for = $e/replace/@for]">
    <xsl:variable name="r" select="$e/replace[@for = current()/@data-for]"/>
    <xsl:copy>
      <xsl:copy-of select="@* except @data-nl"/>
      <xsl:attribute name="data-nl" select="$r/@nl"/>
      <xsl:value-of select="string($r)"/>
    </xsl:copy>
  </xsl:template>

  <!-- insert: after the section of the named block … -->
  <xsl:template match="h:section[.//h:code/@data-for = $e/insert/@after]">
    <xsl:next-match/>
    <xsl:apply-templates select="$e/insert[@after = current()//h:code/@data-for]" mode="new"/>
  </xsl:template>

  <!-- … or, with no surviving form before it, before the first section -->
  <xsl:template match="h:section[not(preceding-sibling::h:section)]" priority="-0.1">
    <xsl:apply-templates select="$e/insert[@after = '']" mode="new"/>
    <xsl:next-match/>
  </xsl:template>

  <xsl:template match="insert" mode="new">
    <section><xsl:text>&#10;</xsl:text>
      <h3><xsl:value-of select="@head, @name" separator=" "/></h3><xsl:text>&#10;</xsl:text>
      <!-- @xml-id is the block's typed id (LITERATE::%TYPED-ID), "" for an
           ordinal form(n), which has none -->
      <pre><code class="language-lisp" data-tangle="{substring-before(@for, '#')}"
                 data-for="{@for}">
        <xsl:if test="@xml-id ne ''">
          <xsl:attribute name="xml:id" select="@xml-id"/>
          <xsl:attribute name="id" select="@xml-id"/>
        </xsl:if>
        <xsl:attribute name="data-nl" select="@nl"/>
        <xsl:value-of select="string(.)"/></code></pre><xsl:text>&#10;</xsl:text>
    </section><xsl:text>&#10;</xsl:text>
  </xsl:template>
</xsl:stylesheet>
