<?xml version="1.0" encoding="UTF-8"?>
<!-- tools/literate-server/map-html.xsl — the DITA map (map.xsl) as a page
     (internal record of 2026-11-30): every system with its modules and files; with $system,
     that one system's modules, files and forms, and its row of the
     relationship table (what it depends on). The map is the source; this is
     one rendering of it. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    exclude-result-prefixes="#all">

  <xsl:include href="common.xsl"/>

  <xsl:param name="system" select="''"/>

  <xsl:template match="/map">
    <xsl:call-template name="page">
      <xsl:with-param name="title" select="if ($system) then $system else 'System map'"/>
      <xsl:with-param name="address" select="if ($system) then concat('/system?name=', encode-for-uri($system)) else '/'"/>
      <xsl:with-param name="body">
        <xsl:choose>
          <xsl:when test="$system">
            <xsl:variable name="s" select="topichead[@navtitle = $system]"/>
            <h1 class="mono"><xsl:value-of select="$system"/></h1>
            <xsl:variable name="row" select="reltable/relrow[relcell[1]/topicref/@navtitle = $system]"/>
            <xsl:if test="$row">
              <p class="mono">depends on:
                <xsl:for-each select="$row/relcell[2]/topicref">
                  <xsl:choose>
                    <xsl:when test="@scope = 'external'"><xsl:value-of select="@navtitle"/></xsl:when>
                    <xsl:otherwise><a href="/system?name={encode-for-uri(@navtitle)}"><xsl:value-of select="@navtitle"/></a></xsl:otherwise>
                  </xsl:choose>
                  <xsl:if test="position() != last()"><xsl:text> · </xsl:text></xsl:if>
                </xsl:for-each>
              </p>
            </xsl:if>
            <xsl:for-each select="$s/topichead">
              <h2 class="mono"><xsl:value-of select="@navtitle"/></h2>
              <xsl:for-each select="topicref">
                <details>
                  <summary class="mono"><a href="{@href}"><xsl:value-of select="@navtitle"/></a> <span class="muted"> (<xsl:value-of select="count(topicref)"/> forms)</span></summary>
                  <ul class="mono">
                    <xsl:for-each select="topicref"><li><a href="{@href}"><xsl:value-of select="@navtitle"/></a></li></xsl:for-each>
                  </ul>
                </details>
              </xsl:for-each>
            </xsl:for-each>
            <xsl:if test="empty($s)"><p class="muted">No system of that name.</p></xsl:if>
          </xsl:when>
          <xsl:otherwise>
            <h1>System map</h1>
            <p class="muted">Systems → modules → files → forms, from the DITA map at <a href="/map.ditamap">/map.ditamap</a>.</p>
            <xsl:for-each select="topichead">
              <details>
                <summary class="mono"><a href="/system?name={encode-for-uri(@navtitle)}"><xsl:value-of select="@navtitle"/></a> <span class="muted"> (<xsl:value-of select="count(topichead/topicref)"/> files)</span></summary>
                <xsl:for-each select="topichead">
                  <p class="mono"><xsl:value-of select="@navtitle"/><br/>
                    <xsl:for-each select="topicref"><a href="{@href}"><xsl:value-of select="tokenize(@navtitle, '/')[last()]"/></a><xsl:text> </xsl:text></xsl:for-each>
                  </p>
                </xsl:for-each>
              </details>
            </xsl:for-each>
          </xsl:otherwise>
        </xsl:choose>
      </xsl:with-param>
    </xsl:call-template>
  </xsl:template>

</xsl:stylesheet>
