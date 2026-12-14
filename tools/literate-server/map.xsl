<?xml version="1.0" encoding="UTF-8"?>
<!-- tools/literate-server/map.xsl — the code's navigation as a DITA map
     (internal record of 2026-11-30; warp catalogue dita-map-navigation): data/reltable.xml's
     systems become topicheads, their source directories (modules) nested
     topicheads, their files topicrefs to the file view, and each file's
     forms topicrefs to the form pages — systems → modules → files → forms,
     each grouping a family. A relationship table relates each system to
     the systems and libraries it depends on. Output is DITA 1.3 map markup
     (no namespace); map-html.xsl renders it. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:ls="urn:cl-xml-vocabularies:literate-server"
    xmlns:rt="urn:cl-xml-vocabularies:reltable"
    xmlns:xlink="http://www.w3.org/1999/xlink"
    exclude-result-prefixes="ls rt xlink">

  <xsl:output method="xml" indent="yes" encoding="UTF-8"/>

  <xsl:key name="forms" match="ls:forms" use="@path"/>

  <xsl:function name="ls:system-name">
    <xsl:param name="href"/>
    <xsl:sequence select="replace(replace($href, '^.*::', ''), '\)$', '')"/>
  </xsl:function>

  <xsl:template match="/ls:tree">
    <map title="cl-xml-vocabularies: systems, modules, files, forms">
      <xsl:for-each select="rt:reltable/rt:system">
        <xsl:sort select="@name"/>
        <topichead navtitle="{@name}" collection-type="family" outputclass="system">
          <xsl:for-each-group select="rt:component[ends-with(@xlink:href, '.lisp')]"
                              group-by="replace(@xlink:href, '/[^/]*$', '/')">
            <topichead navtitle="{current-grouping-key()}" collection-type="family" outputclass="module">
              <xsl:for-each select="current-group()">
                <xsl:variable name="path" select="string(@xlink:href)"/>
                <topicref href="/file?path={encode-for-uri($path)}" navtitle="{$path}" format="html" scope="local" outputclass="file">
                  <xsl:for-each select="key('forms', $path)/ls:form">
                    <topicref href="/form?path={encode-for-uri($path)}&amp;pointer={encode-for-uri(@pointer)}"
                              navtitle="{@head} {@name}" format="html" scope="local" outputclass="form" toc="no"/>
                  </xsl:for-each>
                </topicref>
              </xsl:for-each>
            </topichead>
          </xsl:for-each-group>
        </topichead>
      </xsl:for-each>
      <reltable title="depends on">
        <relheader><relcolspec type="system"/><relcolspec type="dependency"/></relheader>
        <xsl:for-each select="rt:reltable/rt:system[rt:dependency or rt:external]">
          <xsl:sort select="@name"/>
          <relrow>
            <relcell><topicref navtitle="{@name}" linking="sourceonly"/></relcell>
            <relcell>
              <xsl:for-each select="rt:dependency">
                <topicref navtitle="{ls:system-name(@xlink:href)}" linking="targetonly"/>
              </xsl:for-each>
              <xsl:for-each select="rt:external">
                <topicref navtitle="{@name}" scope="external" linking="targetonly"/>
              </xsl:for-each>
            </relcell>
          </relrow>
        </xsl:for-each>
      </reltable>
    </map>
  </xsl:template>

</xsl:stylesheet>
