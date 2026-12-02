<?xml version="1.0" encoding="utf-8"?>
<!--
  reltable-to-ntriples.xsl — data/reltable.xml's systems and their source files as RDF
  (afl-tog T3, 2026-10-22): <rev:cl-xml-vocabularies@REVISION/FILE> :inSystem "SYSTEM", the
  file IRI being the one the citation graph's :inFile names (iri:file-iri), so a spec section
  joins through the code citing it to the ASDF system that code is built in.
-->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xlink="http://www.w3.org/1999/xlink"
    xmlns:r="urn:cl-xml-vocabularies:reltable"
    exclude-result-prefixes="#all">

  <xsl:output method="text" encoding="utf-8"/>

  <xsl:param name="revision" as="xs:string" select="'WORKTREE'"/>

  <xsl:variable name="o" select="'https://afluentlife.com/cl-xml-vocabularies/ontology/'"/>

  <xsl:template match="/">
    <xsl:for-each select="/r:reltable/r:system[@name]">
      <xsl:variable name="system" select="string(@name)"/>
      <xsl:for-each select="r:component[@xlink:role = 'urn:cl-xml-vocabularies:reltable:source-file']">
        <xsl:value-of select="concat('&lt;rev:cl-xml-vocabularies@', $revision, '/', @xlink:href, '&gt; &lt;',
                                     $o, 'inSystem&gt; &quot;', $system, '&quot; .&#10;')"/>
      </xsl:for-each>
    </xsl:for-each>
  </xsl:template>

</xsl:stylesheet>
