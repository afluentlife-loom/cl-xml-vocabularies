<?xml version="1.0" encoding="UTF-8"?>
<!-- B4: PSVI type annotations — what a validated node actually carries.
     The answers the static-typing :context-item/:path inference rows
     would consume, and 6b/6d ground truth beyond the corpus. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:s="http://probe.example/s1"
    xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance"
    xmlns:err="http://www.w3.org/2005/xqt-errors"
    exclude-result-prefixes="xs s xsi err">
  <xsl:import-schema namespace="http://probe.example/s1" schema-location="probe-s1.xsd"/>
  <xsl:output method="xml" indent="yes"/>
  <xsl:template name="main">
    <report family="B4">
      <xsl:try>
        <xsl:variable name="raw"><s:typedInt>7</s:typedInt></xsl:variable>
        <xsl:variable name="v"><xsl:copy-of select="$raw/*" validation="strict"/></xsl:variable>
        <probe id="B4.1" q="simple xs:integer content"
               elemTyped="{$v/* instance of element(*, xs:integer)}"
               dataTyped="{data($v/*) instance of xs:integer}"/>
        <xsl:catch><probe id="B4.1" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <xsl:variable name="raw"><s:unionEl>2004-10-12</s:unionEl></xsl:variable>
        <xsl:variable name="v"><xsl:copy-of select="$raw/*" validation="strict"/></xsl:variable>
        <probe id="B4.2" q="union type: MEMBER annotation on the value, which on the element?"
               dataIsDate="{data($v/*) instance of xs:date}"
               dataIsUnion="{data($v/*) instance of s:dateOrDateTime}"
               elemUnion="{$v/* instance of element(*, s:dateOrDateTime)}"
               elemDate="{$v/* instance of element(*, xs:date)}"/>
        <xsl:catch><probe id="B4.2" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <xsl:variable name="raw"><s:withDefault/></xsl:variable>
        <xsl:variable name="v"><xsl:copy-of select="$raw/*" validation="strict"/></xsl:variable>
        <probe id="B4.3" q="schema attribute DEFAULT applied by validation?"
               hasD="{exists($v/*/@d)}" dVal="{string($v/*/@d)}"
               dTyped="{data($v/*/@d) instance of xs:integer}"/>
        <xsl:catch><probe id="B4.3" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <xsl:variable name="raw"><s:nilInt xsi:nil="true"/></xsl:variable>
        <xsl:variable name="v"><xsl:copy-of select="$raw/*" validation="strict"/></xsl:variable>
        <probe id="B4.4" q="nilled element: typed value empty; the ? in element(N,T?)"
               nilled="{nilled($v/*)}" emptyData="{empty(data($v/*))}"
               matchOpt="{$v/* instance of element(s:nilInt, xs:integer?)}"
               matchNoQ="{$v/* instance of element(s:nilInt, xs:integer)}"/>
        <xsl:catch><probe id="B4.4" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <xsl:variable name="raw"><s:withList a="1 2 3"/></xsl:variable>
        <xsl:variable name="v"><xsl:copy-of select="$raw/*" validation="strict"/></xsl:variable>
        <probe id="B4.5" q="list-typed ATTRIBUTE: data() itemizes"
               count="{count(data($v/*/@a))}"
               firstIsInt="{data($v/*/@a)[1] instance of xs:integer}"/>
        <xsl:catch><probe id="B4.5" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <xsl:variable name="raw"><unknownEl xmlns="">x</unknownEl></xsl:variable>
        <xsl:variable name="v"><xsl:copy-of select="$raw/*" validation="lax"/></xsl:variable>
        <probe id="B4.6" q="lax + no declaration: untyped confirmed"
               elemUntyped="{$v/* instance of element(*, xs:untyped)}"
               dataUntyped="{data($v/*) instance of xs:untypedAtomic}"/>
        <xsl:catch><probe id="B4.6" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <xsl:variable name="rawD"><s:poly xsi:type="s:derivedT" y="1"/></xsl:variable>
        <xsl:variable name="vd"><xsl:copy-of select="$rawD/*" validation="strict"/></xsl:variable>
        <xsl:variable name="rawB"><s:poly/></xsl:variable>
        <xsl:variable name="vb"><xsl:copy-of select="$rawB/*" validation="strict"/></xsl:variable>
        <probe id="B4.7" q="xsi:type derived: annotation is the DERIVED type, base test still true"
               derivedIsBase="{$vd/* instance of element(*, s:baseT)}"
               derivedIsDerived="{$vd/* instance of element(*, s:derivedT)}"
               baseIsDerived="{$vb/* instance of element(*, s:derivedT)}"/>
        <xsl:catch><probe id="B4.7" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
    </report>
  </xsl:template>
</xsl:stylesheet>
