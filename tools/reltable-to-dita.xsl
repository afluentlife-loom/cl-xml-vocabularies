<?xml version="1.0" encoding="utf-8"?>
<!-- tools/reltable-to-dita.xsl — data/reltable.xml as a DITA map with two
     relationship tables (docs/design-reltable.md).

     A PROJECTION, and a lossy one: DITA types a reltable's columns by topic
     type and relates every cell of a row to every other, so the linkbase's
     arcroles (has-component, depends-on, read-in) become COLUMNS, their
     direction is dropped, and a missing file is only a note. What it keeps
     is DITA's own reading: each file's related links, for any DITA tool.
     Hrefs to Lisp sources are format="lisp"; a definition's pointer is
     carried in the href's fragment, which DITA does not interpret. -->
<xsl:stylesheet version="3.0"
                xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
                xmlns:r="urn:cl-xml-vocabularies:reltable"
                xmlns:xlink="http://www.w3.org/1999/xlink"
                exclude-result-prefixes="r xlink">

  <xsl:output method="xml" indent="yes"
              doctype-public="-//OASIS//DTD DITA Map//EN" doctype-system="map.dtd"/>

  <xsl:template match="/r:reltable">
    <map>
      <title>Related links: the systems and packages of cl-xml-vocabularies</title>
      <reltable>
        <title>Systems</title>
        <relheader>
          <relcolspec type="system"/>
          <relcolspec type="source-file"/>
          <relcolspec type="static-file"/>
          <relcolspec type="dependency"/>
        </relheader>
        <xsl:apply-templates select="r:system"/>
      </reltable>
      <reltable>
        <title>Packages</title>
        <relheader>
          <relcolspec type="package-definition"/>
          <relcolspec type="source-file"/>
        </relheader>
        <xsl:apply-templates select="r:package[r:definition and r:reader]"/>
      </reltable>
      <!-- r:capability rows are NOT projected: their content is the status
           arcrole, which a relcolspec cannot carry (narrative
           capabilities-2026-10). Skipped by not being selected. -->
    </map>
  </xsl:template>

  <xsl:template match="r:system">
    <relrow>
      <relcell><xsl:apply-templates select="r:definition"/></relcell>
      <relcell><xsl:apply-templates select="r:component"/></relcell>
      <relcell><xsl:apply-templates select="r:static-file"/></relcell>
      <relcell><xsl:apply-templates select="r:dependency | r:external"/></relcell>
    </relrow>
  </xsl:template>

  <xsl:template match="r:package">
    <relrow>
      <relcell><xsl:apply-templates select="r:definition"/></relcell>
      <relcell><xsl:apply-templates select="r:reader"/></relcell>
    </relrow>
  </xsl:template>

  <xsl:template match="r:*[@xlink:type = 'locator']">
    <topicref href="{@xlink:href}" format="{if (matches(substring-before(concat(@xlink:href, '#'), '#'), '\.(lisp|asd)$')) then 'lisp' else replace(@xlink:href, '^.*\.([^.#]+)(#.*)?$', '$1')}"
              scope="local" navtitle="{if (self::r:definition) then ../@name else @xlink:href}">
      <xsl:if test="@state = 'missing'">
        <xsl:attribute name="outputclass">missing</xsl:attribute>
      </xsl:if>
    </topicref>
  </xsl:template>

  <xsl:template match="r:external">
    <topicref navtitle="{@name}" scope="external" format="asdf-system"/>
  </xsl:template>

</xsl:stylesheet>
