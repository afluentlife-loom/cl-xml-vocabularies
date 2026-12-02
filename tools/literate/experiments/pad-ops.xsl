<?xml version="1.0" encoding="UTF-8"?>
<!--
  pad-ops.xsl — the scratch pad's small mutations, one stylesheet, $op names
  which. A pad is held as a DOM in the image; each op is DOM → DOM.

    stamp           mark the root as a scratch pad of $session
    add-finding     append <section class="finding" id="$id"> with $text
    mark-projected  record WHERE finding $id was projected ($to)
    identity        a plain copy (SAVE serializes through this)
-->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns="http://www.w3.org/1999/xhtml"
    xmlns:h="http://www.w3.org/1999/xhtml"
    exclude-result-prefixes="h">
  <xsl:output method="xml" indent="no"/>
  <xsl:param name="op" select="'identity'"/>
  <xsl:param name="session" select="''"/>
  <xsl:param name="id" select="''"/>
  <xsl:param name="text" select="''"/>
  <xsl:param name="to" select="''"/>

  <xsl:mode on-no-match="shallow-copy"/>

  <xsl:template match="h:body[$op = 'stamp']">
    <xsl:copy>
      <xsl:apply-templates select="@*"/>
      <xsl:attribute name="data-scratch" select="$session"/>
      <xsl:apply-templates/>
    </xsl:copy>
  </xsl:template>

  <!-- The stamp goes on each variant's CODE as well as the root: an xpointer
       includes the code alone, and the root's stamp does not travel with it.
       Measured 2026-10-03: a pad saved outside scratch/ and included directly
       tangled, until the code carried the mark itself. -->
  <xsl:template match="h:section[@class = 'variant']/h:pre/h:code[$op = 'stamp']">
    <xsl:copy>
      <xsl:apply-templates select="@*"/>
      <xsl:attribute name="data-scratch" select="$session"/>
      <xsl:apply-templates/>
    </xsl:copy>
  </xsl:template>

  <xsl:template match="h:body[$op = 'add-finding']">
    <xsl:copy>
      <xsl:apply-templates select="@*, node()"/>
      <section class="finding" id="{$id}">
        <p><xsl:value-of select="$text"/></p>
      </section>
    </xsl:copy>
  </xsl:template>

  <!-- set-variant: variant $id's code becomes $text; a NEW variant when no
       section has that id (placed after the last variant). -->
  <xsl:template match="h:section[@class = 'variant'][@id = $id][$op = 'set-variant']/h:pre/h:code">
    <xsl:copy>
      <xsl:apply-templates select="@*"/>
      <xsl:value-of select="$text"/>
    </xsl:copy>
  </xsl:template>

  <xsl:template match="h:section[@class = 'variant'][$op = 'set-variant']
                       [not(//h:section[@class = 'variant'][@id = $id])]
                       [not(following-sibling::h:section[@class = 'variant'])]">
    <xsl:next-match/>
    <section class="variant" id="{$id}">
      <h3><xsl:value-of select="$id"/></h3>
      <pre><code class="language-lisp" id="{$id}.code" data-scratch="{//h:body/@data-scratch}"><xsl:value-of select="$text"/></code></pre>
    </section>
  </xsl:template>

  <xsl:template match="h:section[@class = 'finding'][@id = $id][$op = 'mark-projected']">
    <xsl:copy>
      <xsl:apply-templates select="@*"/>
      <xsl:attribute name="data-projected-to" select="$to"/>
      <xsl:apply-templates/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
