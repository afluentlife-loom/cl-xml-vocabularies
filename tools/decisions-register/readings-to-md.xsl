<?xml version="1.0" encoding="utf-8"?>
<!-- tools/decisions-register/readings-to-md.xsl — the public page
     docs/where-the-specifications-leave-a-choice.md (decision of 2026-12-06,
     internal record of 2026-12-06): one entry per row of the decisions register that carries a
     spec reading. Run by tools/decisions-register.lisp RENDER-PUBLIC with
     the engine's own XSLT; the gate label decisions-register holds the page
     to this render. The register itself is private (decision of 2026-12-06); only
     the reading entries reach the page. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:d="urn:cl-xml-vocabularies:decisions"
    xmlns:f="urn:cl-xml-vocabularies:decisions-page"
    exclude-result-prefixes="xs d f">

  <xsl:output method="text" encoding="utf-8"/>

  <xsl:variable name="nl" select="'&#10;'"/>

  <!-- a spec-queries key as the page names its specification -->
  <xsl:function name="f:spec" as="xs:string">
    <xsl:param name="key" as="xs:string"/>
    <xsl:sequence select="(map {
        'xslt-30': 'XSLT 3.0', 'xslt-40': 'XSLT 4.0', 'xslt-20': 'XSLT 2.0',
        'xpath-31': 'XPath 3.1', 'xpath-40': 'XPath 4.0',
        'xquery-31': 'XQuery 3.1', 'xquery-40': 'XQuery 4.0',
        'fn-31': 'Functions and Operators 3.1', 'fn-40': 'Functions and Operators 4.0',
        'xdm-31': 'XDM 3.1', 'ser-31': 'Serialization 3.1', 'xquf-30': 'XQuery Update Facility 3.0'
      }($key), $key)[1]"/>
  </xsl:function>

  <xsl:template match="/d:register">
    <xsl:variable name="entries" select="d:row[d:reading]"/>
    <xsl:text>&lt;!-- made: generated --&gt;&#10;# Where the specifications leave a choice, and how we read them&#10;&#10;</xsl:text>
    <xsl:text>The specifications this engine implements sometimes leave a question open:
two passages that pull different ways, a result left undefined, a behaviour
called implementation-defined, or a test suite that asks for something the
text does not say. This page lists the ones the project has had to decide.
Each entry quotes the passages concerned, word for word as the
specification's text has them, with a link to that sentence in the
published specification; then gives the readings, the one this engine
takes and why, the cases of the project's conformance catalogue that pin it
(with every answer each case accepts, so a processor that reads the text
the other way is not marked wrong), the engine code that implements it,
and what the W3C test suite says.&#10;&#10;</xsl:text>
    <xsl:text>The catalogue is described in [Conformance beyond the W3C suites](conformance-beyond-the-w3c-suites.md),
which also says what the `plan-NNNN-` at the start of each case name below is.
Not every question put is a choice: whether an XSLT stylesheet's XPath
expressions may use the `fn` prefix without declaring it, for example, is
settled by the text (the statically known namespaces are the namespace
declarations in scope for the containing element, XSLT 3.0 §5.3.1), so it is not an entry here.&#10;&#10;</xsl:text>
    <xsl:value-of select="count($entries)"/>
    <xsl:text> entries.&#10;&#10;</xsl:text>
    <xsl:for-each select="$entries">
      <xsl:sort select="xs:integer(@n)"/>
      <xsl:text>- [</xsl:text>
      <xsl:value-of select="d:reading/@title"/>
      <xsl:text>](#</xsl:text>
      <xsl:value-of select="d:reading/@slug"/>
      <xsl:text>)&#10;</xsl:text>
    </xsl:for-each>
    <xsl:for-each select="$entries">
      <xsl:sort select="xs:integer(@n)"/>
      <xsl:apply-templates select="d:reading"/>
    </xsl:for-each>
    <xsl:text>&#10;---&#10;&#10;This page is rendered from the project's record of these decisions
by `tools/decisions-register.lisp` (`write-pages`), and the project's
automated checks hold it to that render and every quote to the
specification's text: a change belongs in the record, then the render.&#10;</xsl:text>
  </xsl:template>

  <xsl:template match="d:reading">
    <xsl:variable name="row" select=".."/>
    <xsl:text>&#10;## </xsl:text>
    <xsl:value-of select="@title"/>
    <xsl:text> {#</xsl:text>
    <xsl:value-of select="@slug"/>
    <xsl:text>}&#10;&#10;*</xsl:text>
    <!-- decision of 2026-12-06: the date and the sections read, never a decision number -->
    <xsl:value-of select="$row/@date"/>
    <xsl:text>; read from </xsl:text>
    <xsl:for-each-group select="d:quote" group-by="concat(@key, '#', @section)">
      <xsl:variable name="q" select="current-group()[1]"/>
      <xsl:variable name="heading"
          select="($row/d:section[@key = $q/@key][@anchor = $q/@section]/@heading)[1]"/>
      <xsl:text>[</xsl:text>
      <xsl:value-of select="f:spec($q/@key)"/>
      <xsl:text> §</xsl:text>
      <xsl:value-of select="if ($heading) then $heading else $q/@number"/>
      <xsl:text>](</xsl:text>
      <xsl:value-of select="concat(substring-before($q/@link, '#'), '#', $q/@section)"/>
      <xsl:text>)</xsl:text>
      <xsl:value-of select="if (position() lt last()) then ', ' else '.'"/>
    </xsl:for-each-group>
    <xsl:text>*&#10;&#10;**The question.** </xsl:text>
    <xsl:value-of select="normalize-space(d:question)"/>
    <xsl:text>&#10;&#10;**What the text says.**&#10;</xsl:text>
    <xsl:for-each select="d:quote">
      <xsl:variable name="q" select="."/>
      <xsl:variable name="heading"
          select="($row/d:section[@key = $q/@key][@anchor = $q/@section]/@heading)[1]"/>
      <xsl:text>&#10;&gt; </xsl:text>
      <xsl:value-of select="normalize-space(.)"/>
      <xsl:text>&#10;&gt;&#10;&gt; — [</xsl:text>
      <xsl:value-of select="f:spec(@key)"/>
      <xsl:text> §</xsl:text>
      <xsl:value-of select="if ($heading) then $heading else @number"/>
      <xsl:text>](</xsl:text>
      <xsl:value-of select="@link"/>
      <xsl:text>)&#10;</xsl:text>
    </xsl:for-each>
    <xsl:text>&#10;**The readings.**&#10;&#10;</xsl:text>
    <xsl:for-each select="d:option">
      <xsl:text>- </xsl:text>
      <xsl:if test="@chosen = 'yes'">**Ours:** </xsl:if>
      <xsl:value-of select="normalize-space(.)"/>
      <xsl:text>&#10;</xsl:text>
    </xsl:for-each>
    <xsl:if test="not(d:option/@chosen)">
      <xsl:text>- **Ours:** none yet; the question is left open.&#10;</xsl:text>
    </xsl:if>
    <xsl:text>&#10;**Why.** </xsl:text>
    <xsl:value-of select="normalize-space(d:why)"/>
    <xsl:text>&#10;&#10;**The cases that pin it.** </xsl:text>
    <xsl:choose>
      <xsl:when test="d:cases/d:case">
        <xsl:text>In the conformance catalogue:&#10;&#10;</xsl:text>
        <xsl:for-each select="d:cases/d:case">
          <xsl:text>- `</xsl:text>
          <xsl:value-of select="@name"/>
          <xsl:text>` (</xsl:text>
          <xsl:value-of select="@catalogue"/>
          <xsl:text>/): </xsl:text>
          <xsl:value-of select="@answers"/>
          <xsl:text>&#10;</xsl:text>
        </xsl:for-each>
        <xsl:if test="d:cases/@none">
          <xsl:text>&#10;</xsl:text>
          <xsl:value-of select="normalize-space(d:cases/@none)"/>
          <xsl:text>&#10;</xsl:text>
        </xsl:if>
      </xsl:when>
      <xsl:otherwise>
        <xsl:value-of select="normalize-space(d:cases/@none)"/>
        <xsl:text>&#10;</xsl:text>
      </xsl:otherwise>
    </xsl:choose>
    <xsl:text>&#10;**The engine code.** </xsl:text>
    <xsl:for-each select="d:code/d:anchor">
      <xsl:text>`</xsl:text>
      <xsl:value-of select="@name"/>
      <xsl:text>` in `</xsl:text>
      <xsl:value-of select="@file"/>
      <xsl:text>`</xsl:text>
      <xsl:value-of select="if (position() lt last()) then '; ' else '.'"/>
    </xsl:for-each>
    <xsl:text>&#10;&#10;**The W3C suite.** </xsl:text>
    <xsl:value-of select="map {'silent': 'Silent.', 'agrees': 'Agrees with this reading.',
                               'differs': 'Differs from this reading.', 'mixed': 'Mixed.'}(d:w3c/@position)"/>
    <xsl:text> </xsl:text>
    <xsl:value-of select="normalize-space(d:w3c)"/>
    <xsl:text>&#10;</xsl:text>
  </xsl:template>

</xsl:stylesheet>
