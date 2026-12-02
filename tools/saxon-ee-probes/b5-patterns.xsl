<?xml version="1.0" encoding="UTF-8"?>
<!-- B5: typed patterns, substitution groups, prefixed Names — the
     local-name-only Name-half residue, probed at BOTH doors (pattern
     and instance-of) per the census discipline. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:s="http://probe.example/s1"
    xmlns:z="http://probe.example/s2"
    xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance"
    xmlns:err="http://www.w3.org/2005/xqt-errors"
    exclude-result-prefixes="xs s z xsi err">
  <xsl:import-schema namespace="http://probe.example/s1" schema-location="probe-s1.xsd"/>
  <xsl:import-schema namespace="http://probe.example/s2" schema-location="probe-s2.xsd"/>
  <xsl:output method="xml" indent="yes"/>

  <xsl:mode name="m1" on-no-match="deep-skip"/>
  <xsl:template match="element(s:test, xs:string)" mode="m1"><hit/></xsl:template>

  <xsl:mode name="m2" on-no-match="deep-skip"/>
  <xsl:template match="schema-element(s:headEl)" mode="m2"><hit/></xsl:template>

  <xsl:mode name="m3" on-no-match="deep-skip"/>
  <xsl:template match="element(s:poly, s:baseT)" mode="m3"><hit/></xsl:template>

  <xsl:mode name="m4" on-no-match="deep-skip"/>
  <xsl:template match="element(s:poly, s:derivedT)" mode="m4"><hit/></xsl:template>

  <xsl:template name="main">
    <report family="B5">
      <xsl:try>
        <xsl:variable name="rawS"><s:test>a</s:test></xsl:variable>
        <xsl:variable name="vs"><xsl:copy-of select="$rawS/*" validation="strict"/></xsl:variable>
        <xsl:variable name="rawZ"><z:test>a</z:test></xsl:variable>
        <xsl:variable name="vz"><xsl:copy-of select="$rawZ/*" validation="strict"/></xsl:variable>
        <xsl:variable name="rS" as="item()*"><xsl:apply-templates select="$vs/*" mode="m1"/></xsl:variable>
        <xsl:variable name="rZ" as="item()*"><xsl:apply-templates select="$vz/*" mode="m1"/></xsl:variable>
        <probe id="B5.1" q="element(s:test,...) pattern: same LOCAL name, wrong namespace must NOT match"
               rightNsMatches="{exists($rS)}" wrongNsMatches="{exists($rZ)}"/>
        <xsl:catch><probe id="B5.1" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <xsl:variable name="rawH"><s:headEl>x</s:headEl></xsl:variable>
        <xsl:variable name="vh"><xsl:copy-of select="$rawH/*" validation="strict"/></xsl:variable>
        <xsl:variable name="rawM"><s:memberEl>x</s:memberEl></xsl:variable>
        <xsl:variable name="vm"><xsl:copy-of select="$rawM/*" validation="strict"/></xsl:variable>
        <xsl:variable name="rH" as="item()*"><xsl:apply-templates select="$vh/*" mode="m2"/></xsl:variable>
        <xsl:variable name="rM" as="item()*"><xsl:apply-templates select="$vm/*" mode="m2"/></xsl:variable>
        <probe id="B5.2" q="schema-element(s:headEl) PATTERN reaches the subst-group member"
               headMatches="{exists($rH)}" memberMatches="{exists($rM)}"/>
        <probe id="B5.3" q="same judgment at the INSTANCE-OF door — must agree with B5.2"
               memberInstanceOf="{$vm/* instance of schema-element(s:headEl)}"/>
        <xsl:catch><probe id="B5.2-3" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <xsl:variable name="rawD"><s:poly xsi:type="s:derivedT" y="1"/></xsl:variable>
        <xsl:variable name="vd"><xsl:copy-of select="$rawD/*" validation="strict"/></xsl:variable>
        <xsl:variable name="rawB"><s:poly/></xsl:variable>
        <xsl:variable name="vb"><xsl:copy-of select="$rawB/*" validation="strict"/></xsl:variable>
        <xsl:variable name="dBase" as="item()*"><xsl:apply-templates select="$vd/*" mode="m3"/></xsl:variable>
        <xsl:variable name="dDer" as="item()*"><xsl:apply-templates select="$vd/*" mode="m4"/></xsl:variable>
        <xsl:variable name="bDer" as="item()*"><xsl:apply-templates select="$vb/*" mode="m4"/></xsl:variable>
        <probe id="B5.4" q="derived instance vs element(N, baseT) pattern: derivation-ok, matches"
               derivedMatchesBase="{exists($dBase)}"/>
        <probe id="B5.5" q="base instance vs element(N, derivedT): must NOT match; derived instance: must"
               derivedMatchesDerived="{exists($dDer)}" baseMatchesDerived="{exists($bDer)}"/>
        <xsl:catch><probe id="B5.4-5" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <xsl:variable name="raw"><s:idDoc><s:idHolder xid="k1">one</s:idHolder><s:idHolder xid="k2">two</s:idHolder></s:idDoc></xsl:variable>
        <xsl:variable name="v"><xsl:copy-of select="$raw/*" validation="strict"/></xsl:variable>
        <probe id="B5.6" q="fn:id over SCHEMA-declared xs:ID (no DTD): validated finds, unvalidated does not"
               validatedFinds="{exists(id('k1', $v))}"
               unvalidatedFinds="{exists(id('k1', $raw))}"/>
        <xsl:catch><probe id="B5.6" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
    </report>
  </xsl:template>
</xsl:stylesheet>
