<?xml version="1.0" encoding="UTF-8"?>
<!-- B6.4: template param as="xs:integer" receiving a string — which
     error code? -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:err="http://www.w3.org/2005/xqt-errors"
    exclude-result-prefixes="xs err">
  <xsl:output method="xml" indent="yes"/>
  <xsl:template name="typed">
    <xsl:param name="p" as="xs:integer"/>
    <ok v="{$p}"/>
  </xsl:template>
  <xsl:template name="main">
    <report family="B6">
      <xsl:try>
        <probe id="B6.4">
          <xsl:call-template name="typed">
            <xsl:with-param name="p" select="'abc'"/>
          </xsl:call-template>
        </probe>
        <xsl:catch><probe id="B6.4" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
    </report>
  </xsl:template>
</xsl:stylesheet>
