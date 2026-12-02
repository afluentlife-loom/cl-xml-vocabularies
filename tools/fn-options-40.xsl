<?xml version="1.0" encoding="UTF-8"?>
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:fo="urn:x-cl-xml-vocabularies:fn-options"
    xpath-default-namespace="http://www.w3.org/1999/xhtml"
    exclude-result-prefixes="xs fo"
    version="3.0">

  <!-- tools/fn-options-40.xsl — the option names each F&O 4.0 function's
       section describes, read out of the draft's own markup.

       WHY THIS EXISTS. F&O 4.0 §1.7: "If an option is present whose key
       is not described in the specification, then a type error
       [err:XPTY0004] must be raised unless either (a) the key is
       recognized by the implementation, or (b) the key is a value of type
       xs:QName with a non-absent namespace." FN::%OPTIONS-MAP is the one
       door; the names it is given were typed by hand per function, and
       X45a (2026-10-17) found twelve functions with no list at all. A
       transcribed list is a second copy that drifts; this table is
       regenerated and compared by the freshness check.

       TWO TABLE SHAPES, both in a function's section (a section whose id
       starts `func-'):
         - table.fos-options: the key is a row's first cell when the row's
           cells, counting colspan, fill every header column — a row that
           falls short continues the rowspanned key above it (a value
           row). The draft writes three column layouts (Key / Value /
           Meaning, Key / Meaning, and fn:transform's Key / Applies to /
           Value / Meaning) and this one rule reads all three.
         - fn:serialize's parameter table: header `Parameter', `Required
           type', one parameter per row.
       A table of the first class outside a function's section is a record
       type's field list, not options.

       THE STYLESHEET TERMINATES RATHER THAN EMIT A PARTIAL TABLE: every
       options table must yield at least one key, and there is a floor on
       the number of functions. -->

  <xsl:output method="text" encoding="UTF-8"/>
  <xsl:param name="spec-key" select="'fn-40'"/>
  <xsl:param name="floor" select="25"/>
  <xsl:variable name="nl" select="'&#10;'"/>

  <xsl:function name="fo:lisp-string" as="xs:string">
    <xsl:param name="s" as="xs:string"/>
    <xsl:value-of select="concat('&quot;',
                                 replace(replace($s, '\\', '\\\\'), '&quot;', '\\&quot;'),
                                 '&quot;')"/>
  </xsl:function>

  <xsl:function name="fo:keys" as="xs:string*">
    <xsl:param name="table" as="element()"/>
    <xsl:variable name="columns" select="count($table/thead/tr/th)"/>
    <xsl:choose>
      <xsl:when test="$table/thead/tr/th[1] = 'Parameter'">
        <xsl:sequence select="$table/tbody/tr/td[1]/normalize-space()"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="$table/tbody/tr[sum(td/xs:integer((@colspan, 1)[1])) = $columns]
                                /td[1]/normalize-space()"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>

  <xsl:template match="/">
    <xsl:variable name="tables"
        select="//table[@class = 'fos-options'
                        or (thead/tr/th[1] = 'Parameter' and thead/tr/th[2] = 'Required type')]
                       [starts-with(ancestor::section[1]/@id, 'func-')]"/>
    <xsl:for-each-group select="$tables" group-by="ancestor::section[1]/@id">
      <xsl:variable name="keys" select="distinct-values(current-group() ! fo:keys(.))"/>
      <xsl:if test="empty($keys)">
        <xsl:message terminate="yes">fn-options-40: an options table in <xsl:value-of
          select="current-grouping-key()"/> yields no key</xsl:message>
      </xsl:if>
      <xsl:value-of select="concat('    (', fo:lisp-string(substring-after(current-grouping-key(), 'func-')),
                                   ' ', string-join($keys ! fo:lisp-string(.), ' '), ')', $nl)"/>
    </xsl:for-each-group>
    <xsl:variable name="n" select="count(distinct-values($tables ! ancestor::section[1]/@id))"/>
    <xsl:if test="$n lt $floor">
      <xsl:message terminate="yes">fn-options-40: <xsl:value-of select="$n"/> functions, below the floor
        of <xsl:value-of select="$floor"/></xsl:message>
    </xsl:if>
  </xsl:template>
</xsl:stylesheet>
