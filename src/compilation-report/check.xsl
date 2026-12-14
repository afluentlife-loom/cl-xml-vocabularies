<?xml version="1.0" encoding="UTF-8"?>
<!-- check.xsl — the compilation report's CHECK (internal record of 2026-12-11; the control of internal record of 2026-12-11's
     design.md §3), run by the engine: a compilation report (the source) against an
     architect's reference (the parameter $reference, a document LOAD-REFERENCE has
     loaded, so its limits only tighten). Its output is OBSERVATIONS (decision of 2026-12-10):
     for each subsystem's effective limit, what was observed, what the reference says, and
     the relation between them, above or within. It gives no verdict, no pass and no fail:
     what to do about an observation above its limit is the architect's call.

     The effective limit of an aspect is the tightest on the path from the reference's root
     to the subsystem. The root itself is the subsystem "root", over every package. Every
     list follows the report's own canonical order, so two runs over the same report and
     reference give the same observations. -->
<xsl:stylesheet version="3.0" xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:r="urn:cl-xml-vocabularies:compilation-report"
    xmlns:a="urn:cl-xml-vocabularies:compilation-reference"
    xmlns:f="urn:cl-xml-vocabularies:compilation-report:check"
    xmlns="urn:cl-xml-vocabularies:compilation-observations"
    exclude-result-prefixes="#all">
  <xsl:output method="xml" indent="yes"/>

  <xsl:param name="reference" as="document-node()" required="yes"/>

  <xsl:variable name="sweeps" select="('motionless', 'consuming', 'free-ranging')"/>
  <xsl:variable name="aspects" select="('public-components', 'globals-read', 'sweep')"/>

  <!-- a limit's or an observation's place on its aspect's order -->
  <xsl:function name="f:rank" as="xs:double">
    <xsl:param name="aspect" as="xs:string"/>
    <xsl:param name="value" as="xs:string"/>
    <xsl:sequence select="if ($aspect = 'sweep')
                          then xs:double(index-of($sweeps, $value)[1])
                          else xs:double($value)"/>
  </xsl:function>

  <!-- an observed component, rule or body, by its identity in the report -->
  <xsl:function name="f:subject" as="xs:string">
    <xsl:param name="c" as="element()"/>
    <xsl:sequence select="string-join(($c/../@module, local-name($c), $c/@name, $c/@arity,
                                       $c/@mode, $c/@match, $c/@ordinal), ' ')"/>
  </xsl:function>

  <xsl:template match="/">
    <xsl:variable name="reports" select="r:compilation-report"/>
    <xsl:variable name="root" select="$reference/a:reference"/>
    <observations engine="{$reports/@engine}" report-version="{$reports/@version}"
                  reference-version="{$root/@version}">
      <xsl:for-each select="$root | $root//a:subsystem">
        <xsl:variable name="sub" select="."/>
        <xsl:variable name="name" select="string(($sub/@name, 'root')[1])"/>
        <xsl:variable name="packages"
            select="if ($sub is $root) then $reports/r:package
                    else $reports/r:package[(@name = $sub/@package)
                                            or (exists($sub/@module) and starts-with(@module, $sub/@module))]"/>
        <xsl:for-each select="$aspects[. = $sub/ancestor-or-self::*/a:limit/@aspect]">
          <xsl:variable name="aspect" select="string(.)"/>
          <xsl:variable name="limits" select="$sub/ancestor-or-self::*/a:limit[@aspect = $aspect]"/>
          <xsl:variable name="effective" select="min($limits ! f:rank($aspect, @max))"/>
          <xsl:variable name="max" select="string(($limits[f:rank($aspect, @max) eq $effective])[last()]/@max)"/>
          <xsl:choose>
            <xsl:when test="$aspect = 'public-components'">
              <xsl:for-each select="$packages[@status = 'compiled']">
                <xsl:variable name="n" select="count(r:component[@visibility = ('public', 'final', 'abstract')])"/>
                <observation subsystem="{$name}" aspect="{$aspect}" subject="{@module}"
                             observed="{$n}" reference="{$max}"
                             relation="{if ($n gt $effective) then 'above' else 'within'}"/>
              </xsl:for-each>
            </xsl:when>
            <xsl:when test="$aspect = 'globals-read'">
              <xsl:variable name="all" select="$packages/(r:rule | r:template | r:function | r:global)"/>
              <xsl:variable name="above" select="$all[count(r:reads) gt $effective]"/>
              <xsl:for-each select="$above">
                <observation subsystem="{$name}" aspect="{$aspect}" subject="{f:subject(.)}"
                             observed="{count(r:reads)}" reference="{$max}" relation="above"/>
              </xsl:for-each>
              <within subsystem="{$name}" aspect="{$aspect}" reference="{$max}"
                      count="{count($all) - count($above)}"/>
            </xsl:when>
            <xsl:when test="$aspect = 'sweep'">
              <xsl:variable name="all" select="$packages/r:rule[@sweep = $sweeps]"/>
              <xsl:variable name="above" select="$all[f:rank('sweep', @sweep) gt $effective]"/>
              <xsl:for-each select="$above">
                <observation subsystem="{$name}" aspect="{$aspect}" subject="{f:subject(.)}"
                             asked="{@asked}" observed="{@sweep}" reference="{$max}" relation="above"/>
              </xsl:for-each>
              <within subsystem="{$name}" aspect="{$aspect}" reference="{$max}"
                      count="{count($all) - count($above)}"/>
            </xsl:when>
          </xsl:choose>
        </xsl:for-each>
      </xsl:for-each>
    </observations>
  </xsl:template>
</xsl:stylesheet>
