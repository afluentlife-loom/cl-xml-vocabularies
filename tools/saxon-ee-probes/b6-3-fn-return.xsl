<?xml version="1.0" encoding="UTF-8"?>
<!-- B6.3: xsl:function as="xs:integer" returning a string — which
     error code? -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:f="http://probe.example/f"
    xmlns:err="http://www.w3.org/2005/xqt-errors"
    exclude-result-prefixes="xs f err">
  <xsl:output method="xml" indent="yes"/>
  <xsl:function name="f:bad" as="xs:integer">
    <xsl:sequence select="'abc'"/>
  </xsl:function>
  <xsl:template name="main">
    <report family="B6">
      <xsl:try>
        <probe id="B6.3" v="{f:bad()}"/>
        <xsl:catch><probe id="B6.3" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
    </report>
  </xsl:template>
</xsl:stylesheet>
