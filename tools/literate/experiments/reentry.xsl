<?xml version="1.0" encoding="UTF-8"?>
<!--
  reentry.xsl — the scratch pad projected for an AI RE-ENTERING it (after a
  context compaction, or in the next session): what is live, what fails,
  what is stale, what has not yet been projected anywhere durable. Short by
  design; the pad itself answers anything deeper by XPath.

  $digests: "variant=digest variant=digest …", the CURRENT digest of each
  variant's text, computed by the caller (XSLT has no MD5 here).
-->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:h="http://www.w3.org/1999/xhtml">
  <xsl:output method="text"/>
  <xsl:param name="digests" select="''"/>
  <xsl:variable name="now" select="map:merge(tokenize($digests) ! map:entry(substring-before(., '='), substring-after(., '=')))"
                xmlns:map="http://www.w3.org/2005/xpath-functions/map"/>
  <xsl:variable name="nl" select="'&#10;'"/>

  <!-- Up to six ids, then the count of the rest. -->
  <xsl:function name="h:some">
    <xsl:param name="ids"/>
    <xsl:sequence select="string-join(subsequence($ids, 1, 6), ' ')
                          || (if (count($ids) gt 6) then ' … +' || (count($ids) - 6) else '')"/>
  </xsl:function>

  <xsl:template match="/">
    <xsl:variable name="b" select="//h:body"/>
    <xsl:value-of select="'pad ' || $b/@data-scratch || ' — ' || $b/@data-function || $nl"/>
    <xsl:value-of select="'variants: ' || string-join(//h:section[@class='variant']/@id, ', ') || $nl"/>
    <xsl:for-each select="//h:section[@class='variant']/@id/string()">
      <xsl:variable name="v" select="."/>
      <xsl:variable name="rows" select="$b//h:tr[@data-variant = $v]"/>
      <xsl:variable name="fail" select="$rows[@data-verdict = 'fail']/ancestor::h:section[@class='cell']/@id"/>
      <xsl:variable name="stale" select="$rows[@data-digest != $now($v)]/ancestor::h:section[@class='cell']/@id"/>
      <xsl:variable name="held" select="$fail[../@data-held-out = 'true']"/>
      <xsl:variable name="role" select="$b//h:section[@id = $v]/@data-role"/>
      <xsl:value-of select="'  ' || $v || (if ($role) then ' [' || $role || ']' else '') || ': '
                            || count($rows) || ' results, ' || count($rows[@data-verdict = 'pass']) || ' pass'
                            || (if (exists($fail)) then '; FAILS ' || h:some($fail) else '')
                            || (if (exists($held)) then ' (held-out ' || count($held) || ')' else '')
                            || (if (exists($stale)) then '; STALE ' || h:some($stale) else '')
                            || (if (empty($rows)) then '; never run' else '') || $nl"/>
      <!-- The failing VALUES, grouped: a pad of hundreds of cells re-enters
           by mechanism, not by cell id. -->
      <xsl:for-each-group select="$rows[@data-verdict = 'fail']" group-by="string-join(subsequence(tokenize(string(h:td[2]), ':'), 1, 2), ':')">
        <xsl:sort select="count(current-group())" order="descending"/>
        <xsl:if test="position() le 5">
          <xsl:value-of select="'      ' || count(current-group()) || ' × got ' || current-grouping-key()
                                || ' (e.g. ' || current-group()[1]/ancestor::h:section[@class='cell']/h:pre
                                || ' wants ' || current-group()[1]/ancestor::h:section[@class='cell']/@data-expect || ')' || $nl"/>
        </xsl:if>
      </xsl:for-each-group>
    </xsl:for-each>
    <xsl:for-each select="//h:section[@class='finding']">
      <xsl:value-of select="'finding ' || @id || (if (@data-projected-to) then ' → ' || @data-projected-to else ' — UNPROJECTED')
                            || ': ' || normalize-space(.) || $nl"/>
    </xsl:for-each>
  </xsl:template>
</xsl:stylesheet>
