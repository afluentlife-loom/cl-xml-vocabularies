<?xml version="1.0" encoding="UTF-8"?>
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:rs="urn:x-cl-xml-vocabularies:error-raise-sites"
    xmlns:fx="http://www.w3.org/2005/xpath-functions"
    xpath-default-namespace="http://www.w3.org/1999/xhtml"
    exclude-result-prefixes="xs rs fx"
    version="3.0">

  <!-- tools/error-raise-sites.xsl — for each error code, the SECTIONS
       that raise it.

       WHY THIS EXISTS. `tools/qt3-gap-anchors.lisp` joins every code in the
       QT3 skip ledgers to `ERR<code>` in the tracked document. That
       anchor is mechanical and correct, and it lands in the error LIST —
       an appendix entry that says what the code MEANS. A skip ledger
       records a refusal the engine does not perform, and a refusal is a
       RULE, which lives somewhere else entirely.

       Measured on 2026-08-30 for `XPTY0004`, the largest bucket (106 of
       259 declared missing refusals): XPath 3.1 raises it from THIRTEEN
       distinct sections. So the question "which sentence is this skip
       about" has no single answer per code, and any hand-picked one
       would be a confident wrong pointer rather than a shallow right
       one. This emits the whole set.

       HOW IT IS STRUCTURAL, not textual. Every raise site in these
       documents is marked up as

           <a href="#ERRXPTY0004" title="err:XPTY0004">err:XPTY0004</a>

       so the code comes from @href and the section from the nearest
       identified sectioning ancestor. Nothing is interpreted: the
       error-list appendix and the change log raise nothing but do
       mention the code, so they appear here as sections like any other,
       and the consumer — which is told which section DEFINES the code —
       filters. A stylesheet that decided for itself which mentions were
       "real" would be exporting its own judgment as the document's.

       WHAT IT DOES NOT COVER. XSLT 3.0 and XSLT 2.0, which spell their
       codes `[ERR XTDE1450]` without the `err:` link convention (352
       XTDE mentions, zero `href="#ERR…"`), and every document with no
       error codes at all. Named rather than silently omitted; the
       generator's own list is the enumeration.

       IT EMITS NO SECTION NUMBER AND NO TITLE, deliberately. Those are
       `*derived-section-titles*`'s, from tools/spec-sections.xsl over the
       same semantic document, and two tables naming one thing is the
       disagreement the whole spec-cohesion layer was built to stop. The
       consumer joins on the anchor.

       NOTHING IS LEFT OVER, AND THAT IS ASSERTED. A first cut took only
       the links and reported the rest as a residue count. The count was
       42 of 106 for XPath 3.1, and printing it BY CODE — rather than as
       a total — is what showed the leftovers were not noise: 23 were
       error-list entries naming their own code, and the other 19 were
       codes XPath 3.1 RAISES but does not DEFINE, so there is no local
       anchor for the convention to link to. `err:FORG0001` appears that
       way five times; `err:FORG0006`, the second-largest QT3 bucket,
       once, in §2.4.3 Effective Boolean Value — the exact rule those 31
       skips are about. A links-only table would have shown that code as
       having no rule in this document at all.

       So both kinds are collected, and the walk asserts CLOSURE: every
       `err:CODE` token in the string value must land in exactly one hit,
       or the transform terminates. A table that silently covers part of
       a document reads as complete.

       RUNS ON THE SEMANTIC DOCUMENT (specs/to-semantic-xhtml.xsl), which
       is what puts a section's id ON the section. In the raw source the
       id is an empty <a id=""/> inside a heading and there is no
       ancestor to ask. -->

  <xsl:output method="text" encoding="UTF-8"/>
  <xsl:param name="spec-key" as="xs:string" select="'xpath-31'"/>

  <xsl:variable name="nl" select="'&#10;'"/>
  <xsl:variable name="code-token" select="'err:[A-Z]{3,4}[0-9]{4}'"/>

  <xsl:function name="rs:lisp-string" as="xs:string">
    <xsl:param name="v" as="xs:string"/>
    <xsl:sequence select="concat('&quot;',
        replace(replace($v, '\\', '\\\\'), '&quot;', '\\&quot;'), '&quot;')"/>
  </xsl:function>

  <!-- The code an ERR link names. `#ERRXPTY0004` -> `XPTY0004`. -->
  <xsl:function name="rs:code" as="xs:string">
    <xsl:param name="a" as="element()"/>
    <xsl:sequence select="substring(string($a/@href), 5)"/>
  </xsl:function>

  <!-- The innermost sectioning ancestor that carries an id. A raise site
       inside an unidentified wrapper resolves to its nearest identified
       parent rather than to nothing, which is containment, not error. -->
  <xsl:function name="rs:section" as="xs:string">
    <xsl:param name="n" as="node()?"/>
    <xsl:sequence select="string($n/ancestor::*[(self::section or self::body) and @id][1]/@id)"/>
  </xsl:function>

  <!-- One <hit> per mention: the code, the section it sits in, and
       whether the document linked it to its own error-list entry. -->
  <!-- element(Q{}hit): <hit> is built in NO namespace, and under this
       stylesheet's xpath-default-namespace an unprefixed element(hit)
       names the XHTML hit (XTTE0505 in SaxonJ-HE 13.0; the engine agrees
       since 2026-09-28, when as= element names began to resolve). -->
  <xsl:template name="hits" as="element(Q{}hit)*">
    <xsl:param name="links" as="element()*"/>
    <xsl:for-each select="$links">
      <hit code="{rs:code(.)}" sec="{rs:section(.)}" linked="1"/>
    </xsl:for-each>
    <xsl:for-each select="//text()[matches(., $code-token)]
                                  [empty(ancestor::a[matches(string(@href), '^#ERR[A-Z0-9]+$')])]">
      <xsl:variable name="sec" select="rs:section(.)"/>
      <xsl:for-each select="analyze-string(., $code-token)//fx:match">
        <hit code="{substring(., 5)}" sec="{$sec}" linked="0"/>
      </xsl:for-each>
    </xsl:for-each>
  </xsl:template>

  <xsl:template match="/">
    <xsl:variable name="links" select="//a[matches(string(@href), '^#ERR[A-Z0-9]+$')]"/>
    <xsl:variable name="defs"
        select="//*[matches(string(@id), '^ERR[A-Z0-9]+$')]"/>
    <xsl:variable name="hits" as="element(Q{}hit)*">
      <xsl:call-template name="hits">
        <xsl:with-param name="links" select="$links"/>
      </xsl:call-template>
    </xsl:variable>

    <!-- CLOSURE, ASSERTED RATHER THAN HOPED FOR. Token accounting runs
         over the document's STRING VALUE — never the markup, because a
         code split across <span>s by the syntax highlighter is one token
         there and several elements here. Every token must land in exactly
         one hit; if it does not, the walk has a hole and the table would
         under-report a rule while looking complete. -->
    <xsl:variable name="tokens"
        select="analyze-string(string(/), $code-token)//fx:match/string()"/>
    <xsl:if test="count($tokens) != count($hits)">
      <xsl:message terminate="yes"
        select="concat('error-raise-sites: ', $spec-key, ' has ', count($tokens),
                       ' err: tokens in its string value but ', count($hits),
                       ' hits — the mention walk does not cover the document.')"/>
    </xsl:if>

    <xsl:value-of select="concat('  (:', $spec-key, $nl)"/>
    <xsl:value-of select="concat('   ;; ', count($tokens), ' mentions = ',
                                 count($hits[@linked = '1']), ' linked + ',
                                 count($hits[@linked = '0']), ' unlinked; ',
                                 count($defs), ' error-list entries.', $nl)"/>

    <!-- BOTH KINDS ARE EMITTED, and they are not the same claim.
         A LINKED mention is the document pointing at its own error-list
         entry, which is how a document marks a code it DEFINES. An
         UNLINKED one is the same `err:CODE` convention with no local
         anchor to point at — which is what a mention of ANOTHER
         document's code looks like, and what the error list's own entry
         naming itself looks like. Measured on XPath 3.1: dropping the
         unlinked half would lose every F&O code XPath itself raises,
         `err:FORG0001` among them, five times.

         The consumer is told which section DEFINES each code, so it can
         separate an entry naming itself from a rule. Deciding that here
         would be this stylesheet exporting its own judgment as the
         document's. -->
    <xsl:for-each-group select="$hits" group-by="@code">
      <xsl:sort select="current-grouping-key()"/>
      <xsl:variable name="code" select="current-grouping-key()"/>
      <xsl:variable name="def"
          select="rs:section($defs[string(@id) = concat('ERR', $code)][1])"/>
      <xsl:value-of select="concat('   (', rs:lisp-string($code),
                                   ' ', (if ($def != '') then rs:lisp-string($def) else 'NIL'))"/>
      <xsl:for-each select="('1', '0')">
        <xsl:variable name="kind" select="."/>
        <xsl:value-of select="' ('"/>
        <xsl:for-each-group select="current-group()[@linked = $kind]" group-by="@sec">
          <xsl:sort select="current-grouping-key()"/>
          <xsl:value-of select="concat((if (position() = 1) then '' else ' '),
                                       '(', rs:lisp-string(current-grouping-key()),
                                       ' . ', count(current-group()), ')')"/>
        </xsl:for-each-group>
        <xsl:value-of select="')'"/>
      </xsl:for-each>
      <xsl:value-of select="concat(')', $nl)"/>
    </xsl:for-each-group>

    <xsl:value-of select="concat('   )', $nl)"/>
  </xsl:template>

</xsl:stylesheet>
