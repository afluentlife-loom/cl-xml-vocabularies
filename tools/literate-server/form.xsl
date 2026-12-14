<?xml version="1.0" encoding="UTF-8"?>
<!-- tools/literate-server/form.xsl — one form's page (internal record of 2026-11-30): its
     signature, docstring, source, spec citations (each with its canonical
     URL and the anchor's "implemented by" page), the names it calls (linked
     when this file defines them), what in this file calls it, its callers
     by cg: when the call graph is built, the error codes it raises and the
     register's cases recording each code. Nothing on the page depends on
     where the form sits in its file but its line numbers, so a form moved
     within its file keeps its page. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:ls="urn:cl-xml-vocabularies:literate-server"
    exclude-result-prefixes="ls">

  <xsl:include href="common.xsl"/>

  <xsl:param name="pointer" select="''"/>

  <xsl:key name="form-by-name" match="ls:form" use="lower-case(@name)"/>

  <xsl:template match="/ls:file">
    <xsl:variable name="path" select="string(@path)"/>
    <xsl:variable name="f" select="ls:form[@pointer = $pointer][1]"/>
    <xsl:call-template name="page">
      <xsl:with-param name="title" select="concat($f/@name, ' — ', $path)"/>
      <xsl:with-param name="address" select="string($f/@address)"/>
      <xsl:with-param name="body">
        <h1 class="mono"><xsl:value-of select="$f/@head, $f/@name"/></h1>
        <p class="mono muted">
          <a href="/file?path={encode-for-uri($path)}#{$f/@id}"><xsl:value-of select="$path"/></a>
          <xsl:text> · line </xsl:text><span class="line"><xsl:value-of select="$f/@line"/></span>
          <br/><xsl:text>address </xsl:text><xsl:value-of select="$f/@address"/>
        </p>
        <xsl:if test="$f/ls:lambda-list">
          <h2>Signature</h2>
          <pre><code>(<xsl:value-of select="$f/@name"/><xsl:text> </xsl:text><xsl:value-of select="substring($f/ls:lambda-list, 2)"/></code></pre>
        </xsl:if>
        <xsl:if test="$f/ls:doc">
          <h2>Documentation</h2>
          <p class="doc"><xsl:call-template name="prose"><xsl:with-param name="text" select="string($f/ls:doc)"/></xsl:call-template></p>
        </xsl:if>
        <h2>Spec citations</h2>
        <xsl:choose>
          <xsl:when test="$f/ls:cite"><xsl:call-template name="cites"><xsl:with-param name="cites" select="$f/ls:cite"/></xsl:call-template></xsl:when>
          <xsl:otherwise><p class="muted">None.</p></xsl:otherwise>
        </xsl:choose>
        <h2>Source</h2>
        <pre data-line="{$f/@line}"><code class="language-lisp"><xsl:value-of select="$f/ls:code"/></code></pre>
        <h2>Calls</h2>
        <p class="mono">
          <xsl:for-each select="$f/ls:call">
            <!-- several forms of one name (methods): the first by pointer, not by place -->
            <xsl:variable name="targets" as="element()*">
              <xsl:perform-sort select="key('form-by-name', lower-case(@name))">
                <xsl:sort select="@pointer"/>
              </xsl:perform-sort>
            </xsl:variable>
            <xsl:variable name="target" select="$targets[1]"/>
            <xsl:choose>
              <xsl:when test="$target"><a href="{ls:form-url($path, string($target/@pointer))}"><xsl:value-of select="@name"/></a></xsl:when>
              <xsl:otherwise><xsl:value-of select="@name"/></xsl:otherwise>
            </xsl:choose>
            <xsl:if test="position() != last()"><xsl:text> · </xsl:text></xsl:if>
          </xsl:for-each>
          <xsl:if test="empty($f/ls:call)"><span class="muted">no names in operator position outside COMMON-LISP</span></xsl:if>
        </p>
        <h2>Called in this file by</h2>
        <xsl:variable name="in-file" select="ls:form[ls:call/@name = lower-case($f/@name)][not(. is $f)]"/>
        <p class="mono">
          <xsl:for-each select="$in-file">
            <!-- by name, not by place: moving a form changes no other page -->
            <xsl:sort select="@name"/>
            <a href="{ls:form-url($path, string(@pointer))}"><xsl:value-of select="@name"/></a>
            <xsl:if test="position() != last()"><xsl:text> · </xsl:text></xsl:if>
          </xsl:for-each>
          <xsl:if test="empty($in-file)"><span class="muted">none</span></xsl:if>
        </p>
        <xsl:if test="$f/ls:caller">
          <h2>Callers (cg:)</h2>
          <p class="mono"><xsl:value-of select="$f/ls:caller/@name" separator=" · "/></p>
        </xsl:if>
        <h2>Error codes raised</h2>
        <xsl:choose>
          <xsl:when test="$f/ls:raise">
            <xsl:for-each select="$f/ls:raise">
              <h3 class="mono"><xsl:value-of select="@code"/></h3>
              <xsl:choose>
                <xsl:when test="ls:case">
                  <p class="muted">The case register records this code for <xsl:value-of select="@cases"/> case(s)<xsl:if test="number(@cases) gt count(ls:case)">, the first <xsl:value-of select="count(ls:case)"/> shown</xsl:if> — a link through the code, not a measured coverage.</p>
                  <table>
                    <xsl:for-each select="ls:case">
                      <tr><td><xsl:value-of select="@suite"/></td><td class="mono"><xsl:value-of select="@set"/></td><td class="mono"><xsl:value-of select="@name"/></td><td><xsl:value-of select="@outcome"/></td></tr>
                    </xsl:for-each>
                  </table>
                </xsl:when>
                <xsl:otherwise><p class="muted">No case of the register records it.</p></xsl:otherwise>
              </xsl:choose>
            </xsl:for-each>
          </xsl:when>
          <xsl:otherwise><p class="muted">None in its text.</p></xsl:otherwise>
        </xsl:choose>
      </xsl:with-param>
    </xsl:call-template>
  </xsl:template>

</xsl:stylesheet>
