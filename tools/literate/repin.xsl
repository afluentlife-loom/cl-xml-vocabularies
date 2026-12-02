<?xml version="1.0" encoding="UTF-8"?>
<!--
  tools/literate/repin.xsl — after a commit, PIN a literate source's inline
  code blocks to it.

  A block at rest is a POINTER: its <code> holds one XInclude 1.1 element
  whose href is a revision URI of the file at a commit and whose fragid is
  the definition's pointer (docs/design-revision-uris.md) —

    <code … data-for="tools/x.lisp#function(p::f)"><xi:include
        href="rev:cl-xml-vocabularies@SHA/tools/x.lisp" parse="text/x-lisp"
        fragid="function(p::f)"/></code>

  (XInclude forbids a fragment identifier in href; 1.1's fragid is where a
  text include's fragment goes. parse is the media type text/x-lisp, not
  text: a text/plain fragid is RFC 5147's line=/char=, and §3.1 leaves a
  media type's own fragid to the implementation — FN:TEXT-FRAGMENT's
  text/x-lisp interpreter, registered by tools/rev-uri.lisp.) A block being EDITED holds its text
  inline; ABSORB writes an edited block inline, which is what un-pins it.
  After the commit that carries the edit, this stylesheet — $commit the
  full SHA — re-pins every inline block, ONLY IF the commit holds exactly
  that text: unparsed-text of the pinned URI is compared with the block,
  so a pin can never point at code other than what the document showed.
  A block the commit does not hold is left inline and named in an
  xsl:message (REPIN-REFUSED). Blocks already pinned are left as they are:
  each pin stays on the commit that last changed its definition.

  Direction: David, 2026-10-01 (memory project_literate_xhtml_source;
  narrative clause-churn-2026-10). Driven by LITERATE:REPIN, which
  canonicalises the commit and verifies the tangle is unchanged.
-->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:h="http://www.w3.org/1999/xhtml"
    xmlns:xi="http://www.w3.org/2001/XInclude"
    xmlns:err="http://www.w3.org/2005/xqt-errors"
    xmlns="http://www.w3.org/1999/xhtml"
    exclude-result-prefixes="h err">
  <xsl:output method="xml" encoding="UTF-8" cdata-section-elements="h:code h:pre"/>

  <xsl:param name="commit" as="xs:string" xmlns:xs="http://www.w3.org/2001/XMLSchema"/>
  <xsl:param name="repo" select="'cl-xml-vocabularies'"/>

  <xsl:mode on-no-match="shallow-copy"/>

  <xsl:template match="h:code[@data-for][not(xi:include)]">
    <xsl:variable name="file" select="substring-before(@data-for, '#')"/>
    <xsl:variable name="pointer" select="substring-after(@data-for, '#')"/>
    <xsl:variable name="href" select="concat('rev:', $repo, '@', $commit, '/', $file)"/>
    <xsl:variable name="pinned">
      <xsl:try select="unparsed-text(concat($href, '#', $pointer))">
        <xsl:catch select="()"/>
      </xsl:try>
    </xsl:variable>
    <xsl:choose>
      <xsl:when test="string($pinned) = string(.) and string(.) != ''">
        <xsl:copy>
          <xsl:copy-of select="@*"/>
          <xi:include href="{$href}" parse="text/x-lisp" fragid="{$pointer}"/>
        </xsl:copy>
      </xsl:when>
      <xsl:otherwise>
        <xsl:message select="concat('REPIN-REFUSED ', @data-for, ' — ',
                                    if (string($pinned) = '') then 'the commit does not hold it'
                                    else 'the commit holds different text')"/>
        <xsl:copy-of select="."/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>
</xsl:stylesheet>
