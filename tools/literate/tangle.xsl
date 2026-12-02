<?xml version="1.0" encoding="UTF-8"?>
<!--
  tools/literate/tangle.xsl — TANGLE a literate XHTML source into its .lisp.

  The source of truth for a managed file is its XHTML (prose, with the code
  in <pre><code> blocks); the .lisp beside it is this stylesheet's output.
  docs/design-structured-documentation.md, Option B (decided 2026-09-30).

  OUTPUT: one record per tangled element, in document order —
      ID  U+E000  TEXT  U+E001
  The .lisp is the TEXTs concatenated (tools/literate.lisp does that). The
  IDs are the source map: a compiler position in the .lisp maps back to a
  block with no marker in the tangled file, which is what keeps the tangle
  byte-identical to hand-written source. U+E000/E001 are private-use: legal
  XML characters, unlike the C0 controls a first draft used.

  A tangled element carries @data-tangle and @data-nl (the newlines that
  follow its text). Three kinds:
    code  <code data-for="FILE#IDENTITY">  the form's text, verbatim (CDATA),
          or PINNED: an xi:include of it at a commit (repin.xsl)
    div   <div class="prose" data-prefix=";;;;">  a comment run as prose:
          each paragraph's lines re-prefixed, paragraphs joined by a bare
          prefix line
    pre   <pre class="lisp-raw">  anything kept verbatim
-->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:h="http://www.w3.org/1999/xhtml"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xi="http://www.w3.org/2001/XInclude">
  <xsl:output method="text"/>

  <!-- A SCRATCH PAD is never a tangle input (tools/literate/scratch-pad.lisp):
       not as the document, and not as content an xi:include brought in —
       XInclude stamps that content's xml:base with where it came from. What
       a pad holds reaches source only by PROMOTION. -->
  <!-- The ROOT may DECLARE the file the document tangles to, html/@data-tangle
       (David, 2026-10-03: how an ASSEMBLY is discovered — it names its own
       target, which makes it a literate source of that file in its own right).
       A declaration is not a tangled element, so the blocks are the elements
       below the root that carry the attribute; and a declared document names
       ONE file throughout, so a block tangling elsewhere is refused. A
       document without a declaration (every managed file today) is unchanged. -->
  <xsl:template match="/">
    <xsl:variable name="declared" select="/*/@data-tangle"/>
    <xsl:variable name="blocks" select="//*[@data-tangle][parent::*]"/>
    <xsl:variable name="scratch" select="(//h:body[@data-scratch],
        $blocks/descendant-or-self::*[@data-scratch or matches(@xml:base, '(^|/)scratch/')])[1]"/>
    <xsl:if test="exists($scratch)">
      <xsl:sequence select="error(QName('urn:literate', 'LIT0001'),
          'a scratch pad is not a tangle input: ' ||
          ($scratch/@data-scratch ! ('pad ' || .), $scratch/@xml:base ! ('included from ' || .))[1])"/>
    </xsl:if>
    <xsl:variable name="astray" select="$blocks[exists($declared)][@data-tangle ne $declared][1]"/>
    <xsl:if test="exists($astray)">
      <xsl:sequence select="error(QName('urn:literate', 'LIT0003'),
          'the document declares ' || $declared || ' but a block tangles to ' || $astray/@data-tangle)"/>
    </xsl:if>
    <xsl:for-each select="$blocks">
      <xsl:value-of select="(@data-for, ancestor::h:section[1]/@id,
                             concat(local-name(), '-', position()))[1]"/>
      <xsl:value-of select="codepoints-to-string(57344)"/>
      <xsl:apply-templates select="." mode="text"/>
      <xsl:value-of select="string-join((1 to xs:integer(@data-nl)) ! codepoints-to-string(10))"/>
      <xsl:value-of select="codepoints-to-string(57345)"/>
    </xsl:for-each>
  </xsl:template>

  <xsl:template match="h:div[@data-prefix]" mode="text">
    <xsl:variable name="p" select="string(@data-prefix)"/>
    <xsl:value-of select="string-join(
        for $para in h:p return string-join(
          for $l in tokenize(string($para), codepoints-to-string(10))
          return (if ($l = '') then $p else concat($p, ' ', $l)),
          codepoints-to-string(10)),
        concat(codepoints-to-string(10), $p, codepoints-to-string(10)))"/>
  </xsl:template>

  <!-- A PINNED block (repin.xsl): its text is the definition at the pinned
       commit — the XInclude 1.1 text include, resolved here because this
       engine's XInclude is 1.0 (no fragid) and a rev: href is not a file. -->
  <xsl:template match="h:code[xi:include]" mode="text">
    <xsl:value-of select="unparsed-text(concat(xi:include/@href, '#', xi:include/@fragid))"/>
  </xsl:template>

  <xsl:template match="*" mode="text">
    <xsl:value-of select="string(.)"/>
  </xsl:template>
</xsl:stylesheet>
