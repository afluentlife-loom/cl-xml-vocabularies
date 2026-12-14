<?xml version="1.0" encoding="UTF-8"?>
<!-- stamp-decided.xsl — writes what DECISIONS said ($decided, tools/perception/decided.xml) onto a
     map the finder wrote, before place-levels.xsl: the finder draws, a decision declares (decision
     2452), and only a decision promises (decision of 2026-12-13).

     - the map's DECLARED element (a seeded subsystem): STATUS "candidate" when the decision for this
       map ($key) leaves it a candidate, no STATUS when one declared it; BY names that decision;
     - a door a decision promised: PROMISED names the decision (place-levels.xsl then writes it FINAL,
       never a candidate) and a PROMISE element says what, to whom, on what evidence, made by which
       decision and withdrawn only by one.
     - a subsystem declared under a NAME of its own (decided.xml's NAME, decision of 2026-12-13): that name.
     A map with no entry, or with no DECLARED element, is copied unchanged but for the promise.
     Idempotent: run again over a map it stamped, it gives the same map. A
     lookup, nothing judged: the same documents give the same output. -->
<xsl:stylesheet version="3.0" xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:m="urn:cl-xml-vocabularies:subsystem-map"
    xmlns="urn:cl-xml-vocabularies:subsystem-map"
    exclude-result-prefixes="#all">
  <xsl:output method="xml" indent="no" encoding="UTF-8"/>
  <xsl:param name="decided" as="document-node()" required="yes"/>
  <xsl:param name="key" as="xs:string" required="yes" xmlns:xs="http://www.w3.org/2001/XMLSchema"/>

  <xsl:variable name="entry" select="$decided/m:decided/m:subsystem[@map = $key]"/>

  <!-- a subsystem a decision declared under a name of its own (decision of 2026-12-13: the finder's run
       named the planner "(candidate)"): that name. Otherwise the name the finder wrote -->
  <xsl:template match="m:subsystem">
    <xsl:copy>
      <xsl:copy-of select="@*"/>
      <xsl:if test="$entry/@status = 'declared' and $entry/@name">
        <xsl:attribute name="name" select="$entry/@name"/>
      </xsl:if>
      <xsl:apply-templates select="node()"/>
    </xsl:copy>
  </xsl:template>

  <!-- a promise already stamped is written again from $decided below, never twice: the stamp
       can run over a map it stamped before -->
  <xsl:template match="m:door/m:promise"/>
  <xsl:template match="m:door/text()[not(normalize-space())][following-sibling::node()[1][self::m:promise]]"/>

  <xsl:template match="m:declared">
    <xsl:copy>
      <xsl:if test="$entry/@status = 'candidate'">
        <xsl:attribute name="status" select="'candidate'"/>
      </xsl:if>
      <xsl:if test="exists($entry)">
        <xsl:attribute name="by" select="$entry/@by"/>
      </xsl:if>
      <xsl:copy-of select="@* except (@status, @by)"/>
      <xsl:apply-templates select="node()"/>
    </xsl:copy>
  </xsl:template>

  <xsl:template match="m:door">
    <xsl:variable name="p" select="$entry/m:promise[@door = current()/@name]"/>
    <xsl:copy>
      <xsl:copy-of select="@*"/>
      <xsl:if test="exists($p)">
        <xsl:attribute name="promised" select="concat('decision ', $p/@by)"/>
        <xsl:text>&#10;      </xsl:text>
        <promise>
          <xsl:copy-of select="$p/(@by, @date, @to, @what, @evidence, @withdrawn-by)"/>
        </promise>
      </xsl:if>
      <xsl:apply-templates select="node()"/>
    </xsl:copy>
  </xsl:template>

  <xsl:template match="@* | node()">
    <xsl:copy>
      <xsl:apply-templates select="@* | node()"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
