<?xml version="1.0" encoding="UTF-8"?>
<!-- tools/literate-server/spec.xsl — a spec anchor's page (internal record of 2026-11-30; warp
     catalogue xlink-linkbase): its canonical URL and the forms that cite or
     implement it, read from the linkbase by traversing its arcs, anchor →
     code (implemented-by). The page links to the specification where it is
     published (w3.org, qt4cg.org); it never links a copy in specs/. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:ls="urn:cl-xml-vocabularies:literate-server"
    xmlns:xlink="http://www.w3.org/1999/xlink"
    exclude-result-prefixes="ls xlink">

  <xsl:include href="common.xsl"/>

  <xsl:param name="key" select="''"/>
  <xsl:param name="anchor" select="''"/>

  <xsl:key name="label" match="ls:links/*" use="@xlink:label"/>

  <xsl:template match="/ls:linkbase">
    <xsl:variable name="a" select="ls:links/ls:anchor[@key = $key][@anchor = $anchor][1]"/>
    <xsl:variable name="forms"
        select="key('label', ls:links/ls:arc[@xlink:from = $a/@xlink:label][ends-with(@xlink:arcrole, ':implemented-by')]/@xlink:to)"/>
    <xsl:call-template name="page">
      <xsl:with-param name="title" select="concat($key, '#', $anchor)"/>
      <xsl:with-param name="address" select="concat('/spec?key=', encode-for-uri($key), '&amp;anchor=', encode-for-uri($anchor))"/>
      <xsl:with-param name="body">
        <h1 class="mono"><xsl:value-of select="$key"/>#<xsl:value-of select="$anchor"/></h1>
        <xsl:choose>
          <xsl:when test="$a">
            <p><xsl:value-of select="$a/@spec-title"/><xsl:if test="$a/@xlink:title"> — <xsl:value-of select="$a/@xlink:title"/></xsl:if></p>
            <p><a href="{$a/@xlink:href}"><xsl:value-of select="$a/@xlink:href"/></a></p>
            <h2>Implemented by (<xsl:value-of select="count($forms)"/>)</h2>
            <table>
              <xsl:for-each select="$forms">
                <xsl:sort select="@path"/>
                <tr>
                  <td class="mono"><a href="{ls:form-url(string(@path), string(@pointer))}"><xsl:value-of select="@name"/></a></td>
                  <td class="mono muted"><xsl:value-of select="@path"/></td>
                  <td class="muted"><xsl:value-of select="substring-after(../ls:arc[@xlink:from = current()/@xlink:label][@xlink:to = $a/@xlink:label]/@xlink:arcrole, 'literate-server:')"/></td>
                </tr>
              </xsl:for-each>
            </table>
          </xsl:when>
          <xsl:otherwise>
            <p class="muted">No form's citation resolves to this anchor.</p>
          </xsl:otherwise>
        </xsl:choose>
      </xsl:with-param>
    </xsl:call-template>
  </xsl:template>

</xsl:stylesheet>
