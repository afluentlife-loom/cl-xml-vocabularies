<?xml version="1.0" encoding="UTF-8"?>
<!-- tools/literate-server/coverage.xsl — the linkbase's coverage (internal record of 2026-11-30):
     how many spec citations resolve to an anchor, by kind and status; per
     specification with a derived section table, how many of its sections an
     implementing form links; and every citation that did not resolve,
     grouped by why. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:ls="urn:cl-xml-vocabularies:literate-server"
    exclude-result-prefixes="ls">

  <xsl:include href="common.xsl"/>

  <xsl:template match="/ls:linkbase">
    <xsl:call-template name="page">
      <xsl:with-param name="title" select="'Spec coverage'"/>
      <xsl:with-param name="address" select="'/coverage'"/>
      <xsl:with-param name="body">
        <h1>Spec coverage</h1>
        <p>Over <xsl:value-of select="@files"/> source files: <xsl:value-of select="count(ls:links/ls:code)"/> forms linked, <xsl:value-of select="count(ls:links/ls:anchor)"/> spec anchors, <xsl:value-of select="count(ls:links/ls:case)"/> cases.</p>
        <h2>Citations</h2>
        <table>
          <tr><th>count</th><th>n</th></tr>
          <xsl:for-each select="ls:coverage/@*">
            <tr><td class="mono"><xsl:value-of select="local-name()"/></td><td><xsl:value-of select="."/></td></tr>
          </xsl:for-each>
        </table>
        <h2>Sections linked, per specification</h2>
        <table>
          <tr><th>spec</th><th>sections</th><th>linked</th><th>unlinked</th><th>linked %</th></tr>
          <xsl:for-each select="ls:coverage/ls:spec">
            <xsl:sort select="@key"/>
            <tr>
              <td class="mono"><xsl:value-of select="@key"/></td><td><xsl:value-of select="@sections"/></td>
              <td><xsl:value-of select="@linked"/></td><td><xsl:value-of select="@unlinked"/></td>
              <td><xsl:value-of select="if (number(@sections) gt 0) then format-number(100 * @linked div @sections, '0') else '—'"/></td>
            </tr>
          </xsl:for-each>
        </table>
        <h2>Unresolved citations</h2>
        <xsl:for-each-group select="ls:unresolved/ls:cite" group-by="@status">
          <details>
            <summary><xsl:value-of select="current-grouping-key()"/> (<xsl:value-of select="count(current-group())"/>)</summary>
            <table>
              <xsl:for-each select="current-group()">
                <tr>
                  <td class="mono"><a href="{ls:form-url(string(@path), string(@pointer))}"><xsl:value-of select="@path"/></a></td>
                  <td class="mono"><xsl:value-of select="@key"/></td>
                  <td class="mono"><xsl:value-of select="@ref"/></td>
                </tr>
              </xsl:for-each>
            </table>
          </details>
        </xsl:for-each-group>
        <xsl:if test="ls:error">
          <h2>Files not projected</h2>
          <ul><xsl:for-each select="ls:error"><li class="mono"><xsl:value-of select="@path"/>: <xsl:value-of select="."/></li></xsl:for-each></ul>
        </xsl:if>
      </xsl:with-param>
    </xsl:call-template>
  </xsl:template>

</xsl:stylesheet>
