<?xml version="1.0" encoding="UTF-8"?>
<!--
  tools/literate/migrate-ids.xsl — re-address a literate source's blocks: the
  n-th code block's data-for fragment becomes the n-th of $ids (newline-
  separated), and its xml:id and id the n-th of $xml-ids — its TYPED id,
  encoded by LITERATE::%TYPED-ID (rev-uri:encode-pointer), empty for an
  ordinal form(n), which has none. Everything else — prose, documentation
  paragraphs, the code itself — is copied as it stands. A section's id, the
  lossy form this replaces, is dropped.

  Written for the 2026-10-01 move from FILE#pkg:name to revision-URI
  pointers (docs/design-revision-uris.md); extended 2026-10-03 for typed
  xml:ids. LITERATE:MIGRATE-IDENTITIES computes both lists from the tangled
  file and refuses a result that does not tangle back byte-identically and
  validate.
-->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:h="http://www.w3.org/1999/xhtml"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns="http://www.w3.org/1999/xhtml"
    exclude-result-prefixes="h xs">
  <xsl:output method="xml" encoding="UTF-8" cdata-section-elements="h:code h:pre"/>
  <xsl:param name="ids" as="xs:string" select="''"/>
  <xsl:param name="xml-ids" as="xs:string" select="''"/>
  <xsl:variable name="new" select="tokenize($ids, '&#10;')"/>
  <xsl:variable name="typed" select="tokenize($xml-ids, '&#10;')"/>
  <xsl:mode on-no-match="shallow-copy"/>

  <xsl:template match="h:section[h:pre/h:code/@data-for]">
    <xsl:copy>
      <xsl:apply-templates select="@* except @id, node()"/>
    </xsl:copy>
  </xsl:template>

  <xsl:template match="h:code[@data-for]">
    <xsl:variable name="n" select="count(preceding::h:code[@data-for]) + 1"/>
    <!-- in WEAVE's attribute order — class, data-tangle, data-for, xml:id,
         id, data-nl — so a migrated block is the block weave and absorb
         would write: the pin cycle (unpin, repin) is then byte-identical -->
    <xsl:copy>
      <xsl:copy-of select="@class, @data-tangle"/>
      <xsl:attribute name="data-for" select="substring-before(@data-for, '#') || '#' || $new[$n]"/>
      <xsl:if test="$typed[$n] ne ''">
        <xsl:attribute name="xml:id" select="$typed[$n]"/>
        <xsl:attribute name="id" select="$typed[$n]"/>
      </xsl:if>
      <xsl:copy-of select="@data-nl"/>
      <xsl:apply-templates select="@* except (@class, @data-tangle, @data-for, @xml:id, @id, @data-nl), node()"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
