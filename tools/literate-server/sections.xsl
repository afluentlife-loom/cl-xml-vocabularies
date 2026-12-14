<?xml version="1.0" encoding="UTF-8"?>
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:ls="urn:cl-xml-vocabularies:literate-server"
    exclude-result-prefixes="xs ls"
    version="3.0">

  <!-- tools/literate-server/sections.xsl — the section table of a FETCHED
       specification (internal record of 2026-12-01): one line per numbered heading,
       number TAB anchor TAB title, read from the engine's HTML parse of the
       cached copy (LITERATE-SERVER::CACHED-SECTIONS). It is the shape
       tools/spec-sections.xsl gives a tracked document, read from raw
       publisher HTML instead of the semantic XHTML, so a § citation of a
       fetched specification resolves as one of a tracked one does.

       A HEADING is an h1-h6, or an element whose class is h1-h6 (an RFC
       rendered from its text, RFC 7303: <span class="h2">).

       THE NUMBER is the text of the heading's number element where it has
       one (WHATWG and ReSpec secno, ecmarkup secnum, xml2rfc
       section-number) — ecmarkup writes no space between number and
       title — else the heading's first token; one trailing dot dropped
       (xml2rfc, ReSpec), a no-break space read as a space (MediaWiki). It
       counts when it is a section number: digits or one capital letter,
       then dotted digits.

       THE TITLE is the rest of the heading's text, without the number and
       without an xml2rfc "Skip to TOC" link back to the contents.

       THE ANCHOR is the first of: the heading's own id (WHATWG, xml2rfc);
       an id or name inside it (xmlspec's empty <a id name>, a UTS named
       anchor, an htmlized RFC's self-link); an <a id> just before it (a
       MediaWiki export, OWL 2); its parent's id (an ecmarkup clause, a
       ReSpec section); its grandparent section's id (ReSpec's header
       wrapper). A heading with none of these is left out: a citation of it
       could not be linked. -->

  <xsl:output method="text" encoding="UTF-8"/>

  <xsl:function name="ls:text" as="xs:string">
    <xsl:param name="nodes" as="text()*"/>
    <xsl:sequence select="normalize-space(translate(string-join($nodes, ''), '&#160;', ' '))"/>
  </xsl:function>

  <xsl:template match="/">
    <xsl:for-each select="//*[matches(local-name(), '^h[1-6]$')
                              or tokenize(@class, '\s+') = ('h1', 'h2', 'h3', 'h4', 'h5', 'h6')]">
      <xsl:variable name="h" select="."/>
      <xsl:variable name="number-element"
          select="($h//*[tokenize(@class, '\s+') = ('secno', 'secnum', 'section-number')])[1]"/>
      <xsl:variable name="texts"
          select="$h//text()[not(ancestor::*:a[starts-with(@href, '#toc-')])]"/>
      <xsl:variable name="all" select="ls:text($texts)"/>
      <xsl:variable name="token"
          select="if ($number-element) then ls:text($number-element//text())
                  else substring-before(concat($all, ' '), ' ')"/>
      <xsl:variable name="number" select="replace($token, '\.$', '')"/>
      <xsl:variable name="title"
          select="if ($number-element) then ls:text($texts[not(ancestor::* intersect $number-element)])
                  else normalize-space(substring($all, string-length($token) + 1))"/>
      <xsl:variable name="anchor"
          select="($h/@id, $h//*/@id, $h//*:a/@name,
                   $h/preceding-sibling::*[1][self::*:a]/(@id, @name),
                   $h/parent::*/@id, $h/parent::*/parent::*:section/@id)[normalize-space()][1]"/>
      <xsl:if test="matches($number, '^([A-Z]|[0-9]+)(\.[0-9]+)*$') and exists($anchor)">
        <xsl:value-of select="$number, string($anchor), $title" separator="&#9;"/>
        <xsl:text>&#10;</xsl:text>
      </xsl:if>
    </xsl:for-each>
  </xsl:template>

</xsl:stylesheet>
