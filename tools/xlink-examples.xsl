<?xml version="1.0" encoding="UTF-8"?>
<!--
  tools/xlink-examples.xsl — the XLink 1.1 REC's own instance examples,
  and the DTDs it gives for them, extracted VERBATIM as the conformance
  suite's clean controls.

  Input: the SEMANTIC form of specs/xlink-rec11.xml (every section a
  section[@id]; see specs/to-semantic-xhtml.xsl and
  tools/spec-queries.lisp). Output: one text file per selected <pre>,
  named <section-id>-<n>.txt for an instance example and
  <section-id>-dtd-<n>.txt for a DTD block, holding the block's string
  value with no interpretation at all — the suite's driver wraps a
  fragment in a root element that declares the xlink and my prefixes,
  and, when a case names a DTD, parses it as the wrapper's internal
  subset; that wrapping is the ONLY thing added (test/xlink-test/README.md).

  Selection, stated rather than assumed. Instances: a <pre> that
  mentions the xlink prefix, begins with a start-tag (not a DTD
  declaration), and is not a schema (XSD, RELAX NG compact). DTDs: a
  <pre> that mentions the xlink prefix and begins with a declaration.
  The driver's check compares each file with a fresh extraction, so a
  new edition of the REC moves a number rather than hiding a change
  (feedback_spec_prose_extraction).
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" version="3.0"
                xmlns:xs="http://www.w3.org/2001/XMLSchema"
                exclude-result-prefixes="xs">
  <xsl:param name="out-dir" select="'test/xlink-test/examples/'"/>
  <xsl:output method="text"/>

  <xsl:variable name="instances" select="//*:pre[contains(., 'xlink:')]
                                                [starts-with(normalize-space(), '&lt;')]
                                                [not(starts-with(normalize-space(), '&lt;!'))]
                                                [not(contains(., 'xs:schema'))]
                                                [not(contains(., '&lt;grammar'))]
                                                [not(contains(., 'namespace a ='))]"/>
  <xsl:variable name="dtds" select="//*:pre[contains(., 'xlink:')]
                                           [starts-with(normalize-space(), '&lt;!')]"/>

  <xsl:template match="/">
    <xsl:call-template name="emit">
      <xsl:with-param name="blocks" select="$instances"/>
      <xsl:with-param name="suffix" select="''"/>
    </xsl:call-template>
    <xsl:call-template name="emit">
      <xsl:with-param name="blocks" select="$dtds"/>
      <xsl:with-param name="suffix" select="'-dtd'"/>
    </xsl:call-template>
    <!-- the manifest: one line per block, instances then DTDs, each in
         the order the REC gives them -->
    <xsl:result-document href="{$out-dir}MANIFEST" method="text">
      <xsl:call-template name="manifest">
        <xsl:with-param name="blocks" select="$instances"/>
        <xsl:with-param name="suffix" select="''"/>
      </xsl:call-template>
      <xsl:call-template name="manifest">
        <xsl:with-param name="blocks" select="$dtds"/>
        <xsl:with-param name="suffix" select="'-dtd'"/>
      </xsl:call-template>
    </xsl:result-document>
  </xsl:template>

  <xsl:template name="emit">
    <xsl:param name="blocks"/>
    <xsl:param name="suffix"/>
    <xsl:for-each-group select="$blocks" group-by="ancestor::*:section[1]/@id">
      <xsl:variable name="section" select="current-grouping-key()"/>
      <xsl:for-each select="current-group()">
        <xsl:result-document href="{$out-dir}{$section}{$suffix}-{position()}.txt" method="text">
          <xsl:value-of select="string(.)"/>
        </xsl:result-document>
      </xsl:for-each>
    </xsl:for-each-group>
  </xsl:template>

  <xsl:template name="manifest">
    <xsl:param name="blocks"/>
    <xsl:param name="suffix"/>
    <xsl:for-each-group select="$blocks" group-by="ancestor::*:section[1]/@id">
      <xsl:variable name="section" select="current-grouping-key()"/>
      <xsl:for-each select="current-group()">
        <xsl:value-of select="concat($section, $suffix, '-', position(), ' ', string-length(.), '&#10;')"/>
      </xsl:for-each>
    </xsl:for-each-group>
  </xsl:template>
</xsl:stylesheet>
