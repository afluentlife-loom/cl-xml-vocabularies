<?xml version="1.0" encoding="UTF-8"?>
<!-- B6.2: as="element(*, xs:date)" bound to a strict-validated
     xs:integer element — which error code? -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:s="http://probe.example/s1"
    xmlns:err="http://www.w3.org/2005/xqt-errors"
    exclude-result-prefixes="xs s err">
  <xsl:import-schema namespace="http://probe.example/s1" schema-location="probe-s1.xsd"/>
  <xsl:output method="xml" indent="yes"/>
  <xsl:template name="main">
    <report family="B6">
      <xsl:try>
        <xsl:variable name="raw"><s:typedInt>7</s:typedInt></xsl:variable>
        <xsl:variable name="val"><xsl:copy-of select="$raw/*" validation="strict"/></xsl:variable>
        <xsl:variable name="v" as="element(*, xs:date)" select="$val/*"/>
        <probe id="B6.2" bound="{exists($v)}"/>
        <xsl:catch><probe id="B6.2" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
    </report>
  </xsl:template>
</xsl:stylesheet>
