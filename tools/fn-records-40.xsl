<?xml version="1.0" encoding="UTF-8"?>
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:fs="urn:x-cl-xml-vocabularies:fn-signatures"
    xpath-default-namespace="http://www.w3.org/1999/xhtml"
    exclude-result-prefixes="xs fs"
    version="3.0">

  <!-- tools/fn-records-40.xsl — F&O 4.0's BUILT-IN NAMED RECORD TYPES,
       read out of the specification's own markup (C2b, 2026-10-19).

       THE SOURCE. Appendix C (#id-built-in-named-record-types) says
       which record types are built in: `This appendix lists the named
       record types that are used in function signatures in this
       function library, and that are available in the static context of
       every application. These definitions are all in the standard
       function namespace' — and lists each as a link, `Record <a
       href="#uri-structure-record">'. The appendix is the ENUMERATION;
       the linked section is the DEFINITION: its heading `Record
       fn:uri-structure-record' names the type, and its fos-options table
       has one row per field, the field's name in the first cell and its
       type in the second cell's `Type:' item.

       ONE ROW PER RECORD TYPE:

         (PREFIX LOCAL SECTION-ANCHOR ((FIELD-NAME DECLARED-TYPE) ...))

       in the order Appendix C lists them, fields in the order the table
       declares them — the order XPath 4.0 §3.4.2 gives a coerced
       record's entries. DECLARED-TYPE is the `Type:' code verbatim
       (whitespace squeezed): a SequenceType, which may itself name
       another built-in record type.

       THE TABLE CARRIES NO EXTENSIBILITY MARK AND NO OPTIONAL-FIELD
       MARK, so neither is emitted: every field is declared, and a
       record type built from these rows is not extensible (QT4
       built-in-record-type-202: `fn:load-xquery-module-record is not
       extensible').

       IT TERMINATES rather than emit a table it cannot vouch for:
       (1) every Appendix C link reaches a section whose heading names a
       `Record fn:' type, and that name is the link's text; (2) each
       definition has exactly one fos-options table of its own; (3) every
       field row has a name and exactly one `Type:' item; (4) no record
       type is listed twice. RUNS ON THE SEMANTIC DOCUMENT
       (specs/to-semantic-xhtml.xsl), which puts a section's id on the
       section. -->

  <xsl:output method="text" encoding="UTF-8"/>
  <xsl:param name="spec-key" as="xs:string" select="'fn-40'"/>

  <xsl:variable name="nl" select="'&#10;'"/>

  <xsl:function name="fs:lisp-string" as="xs:string">
    <xsl:param name="v" as="xs:string"/>
    <xsl:sequence select="concat('&quot;',
        replace(replace($v, '\\', '\\\\'), '&quot;', '\\&quot;'), '&quot;')"/>
  </xsl:function>

  <xsl:function name="fs:cls" as="xs:boolean">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="c" as="xs:string"/>
    <xsl:sequence select="$c = tokenize(normalize-space(string($e/@class)), ' ')"/>
  </xsl:function>

  <xsl:function name="fs:squeeze" as="xs:string">
    <xsl:param name="v" as="xs:string"/>
    <xsl:sequence select="normalize-space(translate($v, '&#160;', ' '))"/>
  </xsl:function>

  <xsl:function name="fs:fail">
    <xsl:param name="what" as="xs:string"/>
    <xsl:message terminate="yes" select="concat('fn-records-40: ', $spec-key, ' — ', $what)"/>
  </xsl:function>

  <xsl:template match="/">
    <xsl:variable name="appendix" select="//section[@id = 'id-built-in-named-record-types']"/>
    <xsl:if test="count($appendix) ne 1">
      <xsl:sequence select="fs:fail(concat('expected one Appendix C section, found ', count($appendix)))"/>
    </xsl:if>
    <xsl:variable name="links"
        select="$appendix//li/p[starts-with(fs:squeeze(string(.)), 'Record ')]/a[starts-with(@href, '#')]"/>
    <xsl:if test="empty($links)">
      <xsl:sequence select="fs:fail('Appendix C lists no record types')"/>
    </xsl:if>
    <!-- CLOSURE (4): no record type listed twice -->
    <xsl:if test="count(distinct-values($links/@href)) ne count($links)">
      <xsl:sequence select="fs:fail('Appendix C lists a record type twice')"/>
    </xsl:if>

    <xsl:variable name="root" select="/"/>
    <xsl:value-of select="concat('  (:', $spec-key, $nl)"/>
    <xsl:value-of select="concat('   ;; ', count($links), ' built-in named record types (Appendix C).', $nl)"/>

    <xsl:for-each select="$links">
      <xsl:variable name="id" select="substring(@href, 2)"/>
      <xsl:variable name="sec" select="$root//section[@id = $id]"/>
      <xsl:variable name="heading" select="fs:squeeze(string($sec/*[matches(local-name(), '^h[1-6]$')][1]))"/>
      <xsl:variable name="qname" select="replace($heading, '^.*Record\s+', '')"/>
      <!-- CLOSURE (1): the link reaches one definition, named fn:<link text> -->
      <xsl:if test="count($sec) ne 1 or $qname ne concat('fn:', fs:squeeze(string(.)))">
        <xsl:sequence select="fs:fail(concat('the link #', $id, ' reaches ', count($sec),
                                             ' section(s) headed [', $heading, ']'))"/>
      </xsl:if>
      <!-- CLOSURE (2): exactly one field table of the definition's own -->
      <xsl:variable name="tables"
          select="$sec//table[fs:cls(., 'fos-options')][ancestor::section[1] is $sec]"/>
      <xsl:if test="count($tables) ne 1">
        <xsl:sequence select="fs:fail(concat($qname, ' has ', count($tables), ' fos-options tables'))"/>
      </xsl:if>
      <xsl:variable name="rows" select="$tables/tbody/tr"/>
      <xsl:if test="empty($rows)">
        <xsl:sequence select="fs:fail(concat($qname, ' declares no fields'))"/>
      </xsl:if>
      <xsl:value-of select="concat(
        '   (', fs:lisp-string(substring-before($qname, ':')),
        ' ', fs:lisp-string(substring-after($qname, ':')),
        ' ', fs:lisp-string($id), ' (')"/>
      <xsl:for-each select="$rows">
        <xsl:variable name="name" select="fs:squeeze(string((td[1]//code)[1]))"/>
        <xsl:variable name="types" select="td[2]//p[fs:squeeze(string(b)) = 'Type:']/code"/>
        <!-- CLOSURE (3): a name and exactly one Type: item -->
        <xsl:if test="$name = '' or count($types) ne 1">
          <xsl:sequence select="fs:fail(concat($qname, ': a field row with name [', $name, '] and ',
                                               count($types), ' Type: items'))"/>
        </xsl:if>
        <xsl:value-of select="concat(if (position() gt 1) then ' ' else '',
                                     '(', fs:lisp-string($name), ' ',
                                     fs:lisp-string(fs:squeeze(string($types))), ')')"/>
      </xsl:for-each>
      <xsl:value-of select="concat('))', $nl)"/>
    </xsl:for-each>

    <xsl:value-of select="concat('   )', $nl)"/>
  </xsl:template>

</xsl:stylesheet>
