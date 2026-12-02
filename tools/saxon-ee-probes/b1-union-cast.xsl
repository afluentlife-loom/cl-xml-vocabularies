<?xml version="1.0" encoding="UTF-8"?>
<!-- B1: union cast retagging with a NON-STRING atomic source — the rule
     6a scoped ("if the source type IS a member or derives from one,
     retag; else try members in order") but never arbitrated. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:s="http://probe.example/s1"
    xmlns:err="http://www.w3.org/2005/xqt-errors"
    exclude-result-prefixes="xs s err">
  <xsl:import-schema namespace="http://probe.example/s1" schema-location="probe-s1.xsd"/>
  <xsl:output method="xml" indent="yes"/>
  <xsl:template name="main">
    <report family="B1">
      <xsl:try>
        <probe id="B1.1" q="xs:date source IS a member: retag expected"
               isDate="{(xs:date('2004-10-12') cast as s:dateOrDateTime) instance of xs:date}"
               isDateTime="{(xs:date('2004-10-12') cast as s:dateOrDateTime) instance of xs:dateTime}"/>
        <xsl:catch><probe id="B1.1" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <probe id="B1.2" q="xs:integer source derives from member xs:decimal: which tag?"
               isDecimal="{(12 cast as s:stringOrDecimal) instance of xs:decimal}"
               isInteger="{(12 cast as s:stringOrDecimal) instance of xs:integer}"
               isString="{(12 cast as s:stringOrDecimal) instance of xs:string}"
               str="{string(12 cast as s:stringOrDecimal)}"/>
        <xsl:catch><probe id="B1.2" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <probe id="B1.3" q="xs:double source, no member relation: member-order trial?"
               isInteger="{(xs:double('1.5e0') cast as s:intOrString) instance of xs:integer}"
               isString="{(xs:double('1.5e0') cast as s:intOrString) instance of xs:string}"
               str="{string(xs:double('1.5e0') cast as s:intOrString)}"/>
        <xsl:catch><probe id="B1.3" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <probe id="B1.4" q="USER-typed source that IS a member: identity preserved?"
               isHatsize="{(s:hatsize(7) cast as s:unionWithUser) instance of s:hatsize}"
               isString="{(s:hatsize(7) cast as s:unionWithUser) instance of xs:string}"/>
        <xsl:catch><probe id="B1.4" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <probe id="B1.5" q="castable must mirror the cast (handler-wrap rule)"
               c1="{xs:date('2004-10-12') castable as s:dateOrDateTime}"
               c2="{12 castable as s:stringOrDecimal}"
               c3="{xs:double('1.5e0') castable as s:intOrString}"
               c4="{s:hatsize(7) castable as s:unionWithUser}"/>
        <xsl:catch><probe id="B1.5" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
    </report>
  </xsl:template>
</xsl:stylesheet>
