<?xml version="1.0" encoding="UTF-8"?>
<!-- tools/literate-server/file.xsl — a source file as literate XHTML
     (internal record of 2026-11-30; warp catalogue literate-xhtml): its comment runs as prose,
     each top-level form a code block under its definition's name, with its
     docstring as prose above it and its spec citations beside it. A form's
     element id is its pointer's typed id (rev-uri:encode-pointer), the same
     id the literate weave gives its block: an address, not a line. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:ls="urn:cl-xml-vocabularies:literate-server"
    exclude-result-prefixes="ls">

  <xsl:include href="common.xsl"/>

  <xsl:template match="/ls:file">
    <xsl:call-template name="page">
      <xsl:with-param name="title" select="string(@path)"/>
      <xsl:with-param name="address" select="string(@path)"/>
      <xsl:with-param name="body">
        <h1 class="mono"><xsl:value-of select="@path"/></h1>
        <details>
          <summary><xsl:value-of select="count(ls:form)"/> forms</summary>
          <ul class="mono">
            <xsl:for-each select="ls:form">
              <li><a href="#{@id}"><xsl:value-of select="@head, @name"/></a></li>
            </xsl:for-each>
          </ul>
        </details>
        <xsl:if test="ls:file-cite">
          <h2>The file's own citations</h2>
          <xsl:call-template name="cites"><xsl:with-param name="cites" select="ls:file-cite"/></xsl:call-template>
        </xsl:if>
        <xsl:apply-templates select="ls:comment | ls:raw | ls:form"/>
      </xsl:with-param>
    </xsl:call-template>
  </xsl:template>

  <xsl:template match="ls:comment">
    <div class="prose" data-line="{@line}">
      <xsl:for-each select="ls:p">
        <p><xsl:call-template name="prose"><xsl:with-param name="text" select="string(.)"/></xsl:call-template></p>
      </xsl:for-each>
    </div>
  </xsl:template>

  <xsl:template match="ls:raw">
    <pre class="raw" data-line="{@line}"><xsl:value-of select="."/></pre>
  </xsl:template>

  <xsl:template match="ls:form">
    <section class="form" id="{@id}" data-line="{@line}">
      <h3>
        <a href="{ls:form-url(string(/ls:file/@path), string(@pointer))}"><xsl:value-of select="@head, @name"/></a>
        <xsl:text> </xsl:text><span class="line"><xsl:value-of select="@line"/></span>
      </h3>
      <xsl:if test="ls:doc">
        <p class="doc"><xsl:call-template name="prose"><xsl:with-param name="text" select="string(ls:doc)"/></xsl:call-template></p>
      </xsl:if>
      <pre><code class="language-lisp"><xsl:value-of select="ls:code"/></code></pre>
      <xsl:call-template name="cites"><xsl:with-param name="cites" select="ls:cite"/></xsl:call-template>
    </section>
  </xsl:template>

</xsl:stylesheet>
