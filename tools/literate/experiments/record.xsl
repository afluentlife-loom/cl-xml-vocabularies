<?xml version="1.0" encoding="UTF-8"?>
<!--
  record.xsl — write a run's results into a FUNCTION DOCUMENT's cells.

  $results is the run as an XML string (tools/literate/experiments.lisp):
      <results at="…"><row cell= variant= digest= value= verdict=/>…</results>
  Each cell's previous results table is REPLACED, not appended to: the
  document holds the latest run per (cell, variant), and history is git's.
  A row carries the DIGEST of the variant text it ran against — that is
  what lets STALE answer without re-running anything.
-->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns="http://www.w3.org/1999/xhtml"
    xmlns:h="http://www.w3.org/1999/xhtml"
    exclude-result-prefixes="h">
  <xsl:param name="results" as="xs:string" xmlns:xs="http://www.w3.org/2001/XMLSchema"/>
  <xsl:variable name="run" select="parse-xml($results)/results"/>

  <xsl:mode on-no-match="shallow-copy"/>

  <xsl:template match="h:section[@class='cell']">
    <xsl:variable name="id" select="string(@id)"/>
    <xsl:copy>
      <xsl:apply-templates select="@*, node() except h:table[@class='results']"/>
      <table class="results" data-at="{$run/@at}">
        <xsl:for-each select="$run/row[@cell = $id]">
          <tr data-variant="{@variant}" data-digest="{@digest}" data-verdict="{@verdict}">
            <td><xsl:value-of select="@variant"/></td>
            <td><code><xsl:value-of select="@value"/></code></td>
            <td><xsl:value-of select="@verdict"/></td>
          </tr>
        </xsl:for-each>
      </table>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
