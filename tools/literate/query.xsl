<?xml version="1.0" encoding="UTF-8"?>
<!--
  tools/literate/query.xsl — questions about a literate XHTML source, as
  XPath over its structure (never string matching over its markup).

  $q = 'prose' and $for = FILE#ID: does the block's section carry AUTHORED
  prose — anything beyond the woven heading and the code block? "true" /
  "false". ABSORB asks it before a deletion or rename that would discard
  that section.
-->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:h="http://www.w3.org/1999/xhtml">
  <xsl:output method="text"/>
  <xsl:param name="q" select="'prose'"/>
  <xsl:param name="for" select="''"/>

  <xsl:template match="/">
    <xsl:choose>
      <xsl:when test="$q = 'prose'">
        <!-- the WOVEN parts are the heading and the pre holding the tangled
             code; anything else — a paragraph, a list, an authored example
             <pre> — is prose someone wrote -->
        <xsl:value-of select="exists(//h:section[.//h:code/@data-for = $for]
                                       /(* except (h:h3 | h:pre[h:code/@data-tangle])))"/>
      </xsl:when>
    </xsl:choose>
  </xsl:template>
</xsl:stylesheet>
