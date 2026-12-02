<?xml version="1.0" encoding="UTF-8"?>
<!-- validation-0006: WHICH error code does a schema-aware processor raise
     when a PARENTLESS attribute (constructed inside an xsl:function
     returning attribute(*)?) is validated against type="xs:integer" and
     its value is the zero-length string (select of an empty sequence)?

     XSLT30TS validation-0006 expects XTTE1555. XSLT 3.0 §25.4.1.2 reads
     "[ERR XTTE1540] It is a type error if an [xsl:]type attribute is
     defined for a constructed element or attribute, and the outcome of
     schema validity assessment against that type is that the validity
     property ... is other than valid", and the REC's only XTTE1555 text
     is §25.4.2's "when validating a DOCUMENT node, document-level
     constraints (such as ID/IDREF constraints) are not satisfied".
     cl-xml-vocabularies raises XTTE1540 (2026-09-06, df17868).

     Run with the initial template `main', no source document, Saxon EE
     (schema-aware). Each <probe> carries the error code the cell raised,
     or the value it produced. Cells:
       P1  the catalogue's exact shape (function, parentless, value "")
       P2  the same xsl:attribute inside an element (has a parent)
       P3  parentless, non-empty invalid value "abc"
       P4  parentless, valid value "42" — control, expected value="42"
       P5  §25.4.2's own XTTE1555: xsl:document validation="strict" over a
           duplicate xs:ID — control, expected error XTTE1555
       P6  the same duplicate under xsl:document with the ELEMENT
           validated strictly instead (no document node validated) —
           the suite's validation-1601 shape, expected a value
-->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:f="http://probe.example/f"
    xmlns:v="http://probe.example/v16"
    xmlns:err="http://www.w3.org/2005/xqt-errors"
    exclude-result-prefixes="xs f v err">
  <xsl:import-schema namespace="http://probe.example/v16">
    <xs:schema targetNamespace="http://probe.example/v16"
               xmlns:v="http://probe.example/v16"
               elementFormDefault="qualified">
      <xs:element name="doc">
        <xs:complexType>
          <xs:sequence>
            <xs:element ref="v:test" minOccurs="0" maxOccurs="unbounded"/>
          </xs:sequence>
        </xs:complexType>
      </xs:element>
      <xs:element name="test">
        <xs:complexType>
          <xs:attribute name="id" type="xs:ID"/>
        </xs:complexType>
      </xs:element>
    </xs:schema>
  </xsl:import-schema>
  <xsl:output method="xml" indent="yes"/>

  <!-- validation-0006's own globals, verbatim in shape -->
  <xsl:param name="aname" select="'a'"/>
  <xsl:param name="color" select="()"/>

  <xsl:function name="f:makeAtt" as="attribute(*)?">
    <xsl:param name="aname"/>
    <xsl:param name="avalue"/>
    <xsl:if test="string-length($aname) > 10000">
      <xsl:sequence select="f:makeAtt(substring($aname, 10), $avalue)"/>
    </xsl:if>
    <xsl:attribute name="{$aname}" select="$avalue" type="xs:integer"/>
  </xsl:function>

  <xsl:template name="main">
    <report probe="validation-0006">
      <xsl:try>
        <xsl:variable name="a" as="attribute(*)?" select="f:makeAtt($aname, $color)"/>
        <probe id="P1" shape="function, parentless, value ''" value="{string($a)}"/>
        <xsl:catch><probe id="P1" shape="function, parentless, value ''" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <xsl:variable name="e"><e><xsl:attribute name="a" select="()" type="xs:integer"/></e></xsl:variable>
        <probe id="P2" shape="inside an element, value ''" value="{string($e/e/@a)}"/>
        <xsl:catch><probe id="P2" shape="inside an element, value ''" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <xsl:variable name="b" as="attribute(*)?" select="f:makeAtt('b', 'abc')"/>
        <probe id="P3" shape="function, parentless, value 'abc'" value="{string($b)}"/>
        <xsl:catch><probe id="P3" shape="function, parentless, value 'abc'" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <xsl:variable name="c" as="attribute(*)?" select="f:makeAtt('c', '42')"/>
        <probe id="P4" shape="function, parentless, value '42' (control)" value="{string($c)}"/>
        <xsl:catch><probe id="P4" shape="function, parentless, value '42' (control)" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <xsl:variable name="d">
          <xsl:document validation="strict">
            <v:doc><v:test id="Z1"/><v:test id="Z1"/></v:doc>
          </xsl:document>
        </xsl:variable>
        <probe id="P5" shape="xsl:document strict, duplicate xs:ID (control: XTTE1555)" value="{count($d//v:test)}"/>
        <xsl:catch><probe id="P5" shape="xsl:document strict, duplicate xs:ID (control: XTTE1555)" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
      <xsl:try>
        <xsl:variable name="g">
          <xsl:document>
            <v:doc xsl:validation="strict"><v:test id="Z1"/><v:test id="Z1"/></v:doc>
          </xsl:document>
        </xsl:variable>
        <probe id="P6" shape="element strict, duplicate xs:ID, no document validated (control: a value)" value="{count($g//v:test)}"/>
        <xsl:catch><probe id="P6" shape="element strict, duplicate xs:ID, no document validated (control: a value)" error="{local-name-from-QName($err:code)}"/></xsl:catch>
      </xsl:try>
    </report>
  </xsl:template>
</xsl:stylesheet>
