<?xml version="1.0" encoding="UTF-8"?>
<!-- B3: atomic user-type identity in the value space — the spec input
     for item (9)'s type-unification cycle (hat:hatsize family). -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:s="http://probe.example/s1"
    xmlns:err="http://www.w3.org/2005/xqt-errors"
    exclude-result-prefixes="xs s err">
  <xsl:import-schema namespace="http://probe.example/s1" schema-location="probe-s1.xsd"/>
  <xsl:output method="xml" indent="yes"/>
  <xsl:template name="main">
    <report family="B3">
      <xsl:try>
        <probe id="B3.1" q="constructor identity" v="{s:hatsize(7) instance of s:hatsize}"/>
        <xsl:catch><probe id="B3.1" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <probe id="B3.2" q="derivation to base" v="{s:hatsize(7) instance of xs:integer}"/>
        <xsl:catch><probe id="B3.2" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <probe id="B3.3" q="arithmetic strips to base primitive: false expected"
               stillHat="{(s:hatsize(7) + 1) instance of s:hatsize}"
               isInteger="{(s:hatsize(7) + 1) instance of xs:integer}"/>
        <xsl:catch><probe id="B3.3" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <probe id="B3.4" q="value comparison across the derivation" v="{s:hatsize(7) eq 7}"/>
        <xsl:catch><probe id="B3.4" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <xsl:variable name="raw"><s:hat>7</s:hat></xsl:variable>
        <xsl:variable name="v"><xsl:copy-of select="$raw/*" validation="strict"/></xsl:variable>
        <probe id="B3.5" q="VALIDATION identity must agree with constructor identity"
               dataIsHat="{data($v/*) instance of s:hatsize}"
               dataIsInt="{data($v/*) instance of xs:integer}"/>
        <xsl:catch><probe id="B3.5" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <probe id="B3.6" q="two-step chain: base-chain walk"
               isSmall="{s:smallHat(7) instance of s:smallHat}"
               isHat="{s:smallHat(7) instance of s:hatsize}"
               isInt="{s:smallHat(7) instance of xs:integer}"/>
        <xsl:catch><probe id="B3.6" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
    </report>
  </xsl:template>
</xsl:stylesheet>
