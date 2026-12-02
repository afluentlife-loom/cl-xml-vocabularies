<?xml version="1.0" encoding="UTF-8"?>
<!-- B2: list-type constructor RETURN SHAPE — castable-006's diagnosed
     mechanism. Our reading: s:intListType1("1 2 3") is a SEQUENCE of
     three xs:integer, so it is NOT castable back to the list type. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:s="http://probe.example/s1"
    xmlns:err="http://www.w3.org/2005/xqt-errors"
    exclude-result-prefixes="xs s err">
  <xsl:import-schema namespace="http://probe.example/s1" schema-location="probe-s1.xsd"/>
  <xsl:output method="xml" indent="yes"/>
  <xsl:template name="main">
    <report family="B2">
      <xsl:try>
        <probe id="B2.1" q="count of constructor result: 3 expected under our reading"
               count="{count(s:intListType1('1 2 3'))}"/>
        <xsl:catch><probe id="B2.1" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <probe id="B2.2" q="every item an xs:integer?"
               allInt="{s:intListType1('1 2 3') instance of xs:integer*}"/>
        <xsl:catch><probe id="B2.2" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <probe id="B2.3" q="the two failing sub-cases: FALSE expected"
               castableSelf="{s:intListType1('1 2 3') castable as s:intListType1}"/>
        <xsl:catch><probe id="B2.3" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <probe id="B2.4" q="data() over the result: per-item annotation"
               dataCount="{count(data(s:intListType1('1 2 3')))}"
               firstIsInt="{data(s:intListType1('1 2 3'))[1] instance of xs:integer}"/>
        <xsl:catch><probe id="B2.4" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
    </report>
  </xsl:template>
</xsl:stylesheet>
