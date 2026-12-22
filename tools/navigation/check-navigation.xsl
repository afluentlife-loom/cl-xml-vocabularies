<?xml version="1.0" encoding="UTF-8"?>
<!-- check-navigation.xsl — the NAVIGATION CHECKS over a navigation map (derive-map.xsl's, the
     source), as a perception report (navigation.rnc, OBSERVATIONS): what is there, with no verdict,
     as the perception dashboard's checks are. One CHECK per question, each listing what answers it:

       no-journey    a screen that is a stop on no journey;
       unreachable   a screen no sequence of transitions reaches from the start (guards set
                     aside: what the chart's structure allows);
       dead-end      a screen, not final, from which no sequence of transitions leads back to the
                     start (no way back);
       over-length   a journey of more stops than the journeys document's max-stops;
       never-holds   a guard no data can make hold: none of its conjunctions solvable with the
                     form's constraints on the leaves it reads, and a leaf the chart writes taking
                     only a value the chart writes there (or its initial one). A guard outside the
                     solvable class (witness-lib.xsl) is UNKNOWN, listed apart: never is never said
                     of what is not understood;
       join          a journey's stop that is not a screen of the chart, or a hop that is not a
                     transition of it (the price of keeping journeys in their own document).

     It imports solve-witness.xsl for the chart's selection order and the guards as formulas;
     the witnesses themselves are not computed here. -->
<xsl:stylesheet version="3.0" xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:map="http://www.w3.org/2005/xpath-functions/map"
    xmlns:n="urn:cl-xml-vocabularies:navigation"
    xmlns:f="urn:cl-xml-vocabularies:navigation/formula"
    xmlns:w="urn:cl-xml-vocabularies:navigation/witness"
    exclude-result-prefixes="#all">
  <xsl:import href="solve-witness.xsl"/>
  <xsl:output method="xml" indent="yes"/>

  <xsl:variable name="ids" select="$map/n:station/string(@id)"/>

  <xsl:function name="n:next" as="xs:string*">
    <xsl:param name="s" as="xs:string"/>
    <xsl:sequence select="distinct-values(n:selection($s) ! n:target(.))"/>
  </xsl:function>

  <!-- the closure of FROM under STEP (a function from a station to the next ones) -->
  <xsl:function name="n:closure" as="xs:string*">
    <xsl:param name="from" as="xs:string*"/>
    <xsl:param name="step" as="function(*)"/>
    <xsl:iterate select="1 to count($ids)">
      <xsl:param name="seen" as="xs:string*" select="$from"/>
      <xsl:on-completion select="$seen"/>
      <xsl:variable name="more" select="distinct-values(($seen, $seen ! $step(.)))"/>
      <xsl:choose>
        <xsl:when test="count($more) eq count($seen)"><xsl:break select="$seen"/></xsl:when>
        <xsl:otherwise><xsl:next-iteration><xsl:with-param name="seen" select="$more"/></xsl:next-iteration></xsl:otherwise>
      </xsl:choose>
    </xsl:iterate>
  </xsl:function>

  <xsl:function name="n:previous" as="xs:string*">
    <xsl:param name="s" as="xs:string"/>
    <xsl:sequence select="$ids[$s = n:next(.)]"/>
  </xsl:function>

  <!-- the values the chart can give a leaf it writes: its initial value and each literal assign -->
  <xsl:variable name="pools" as="map(xs:string, xs:string*)" select="map:merge(
      for $l in $owned return map:entry($l, distinct-values((string($initial($l)), $map/n:station/n:assign[@location = $l][@value]/string(@value)))))"/>

  <xsl:function name="n:verdict" as="element()">
    <xsl:param name="t" as="element(n:transition)"/>
    <xsl:sequence select="w:best(w:dnf($guards(string($t/@id))) ! n:valid(.), $initial, $integers, $pools)"/>
  </xsl:function>

  <xsl:template match="/">
    <xsl:variable name="start" select="string($map/@start)"/>
    <xsl:variable name="reached" select="n:closure($start, n:next#1)"/>
    <xsl:variable name="back" select="n:closure($start, n:previous#1)"/>
    <xsl:variable name="max" select="xs:integer(($map/@max-stops, 0)[1])"/>
    <xsl:variable name="verdicts" as="element()*">
      <xsl:for-each select="$map/n:transition[@cond]">
        <xsl:variable name="v" select="n:verdict(.)"/>
        <xsl:choose>
          <xsl:when test="$v/self::f:unsolved"><n:never transition="{@id}" source="{@source}" cond="{@cond}"/></xsl:when>
          <xsl:when test="$v/self::f:unknown"><n:unknown transition="{@id}" source="{@source}" cond="{@cond}" why="{$v/@why}"/></xsl:when>
        </xsl:choose>
      </xsl:for-each>
    </xsl:variable>
    <n:observations map="{w:rel(string(base-uri($map)))}" chart="{$map/@chart}" start="{$start}" stations="{count($ids)}">
      <xsl:variable name="none" select="$map/n:station[not(n:on)]"/>
      <n:check name="no-journey" title="Screens on no journey" count="{count($none)}">
        <xsl:for-each select="$none"><n:station id="{@id}"/></xsl:for-each>
      </n:check>
      <n:check name="unreachable" title="Screens the start cannot reach" count="{count($ids[not(. = $reached)])}">
        <xsl:for-each select="$ids[not(. = $reached)]"><n:station id="{.}"/></xsl:for-each>
      </n:check>
      <xsl:variable name="dead" select="$map/n:station[not(@final = 'true')][not(@id = $back)]/string(@id)"/>
      <n:check name="dead-end" title="Screens with no way back to the start" count="{count($dead)}">
        <xsl:for-each select="$dead"><n:station id="{.}"/></xsl:for-each>
      </n:check>
      <xsl:variable name="long" select="$map/n:journey[xs:integer(@stops) gt $max]"/>
      <n:check name="over-length" title="Journeys over {$max} stops" count="{count($long)}" max="{$max}">
        <xsl:for-each select="$long"><n:journey id="{@id}" stops="{@stops}"/></xsl:for-each>
      </n:check>
      <n:check name="never-holds" title="Guards no data can make hold" count="{count($verdicts[self::n:never])}"
               unknown="{count($verdicts[self::n:unknown])}">
        <xsl:sequence select="$verdicts"/>
      </n:check>
      <xsl:variable name="bad" as="element()*">
        <xsl:for-each select="$map/n:journey">
          <xsl:if test="not(n:stop/@station = $ids)"><n:stop journey="{@id}" n="1" problem="{concat('no station ', n:stop/@station)}"/></xsl:if>
          <xsl:for-each select="n:hop[@problem]"><n:hop journey="{../@id}" n="{@n}" problem="{@problem}"/></xsl:for-each>
        </xsl:for-each>
      </xsl:variable>
      <n:check name="join" title="Journey stops and hops the chart does not have" count="{count($bad)}">
        <xsl:sequence select="$bad"/>
      </n:check>
    </n:observations>
  </xsl:template>
</xsl:stylesheet>
