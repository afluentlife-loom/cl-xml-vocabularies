<?xml version="1.0" encoding="UTF-8"?>
<!--
  tools/xslt-pattern-grammar.xsl — the XSLT pattern grammar, lifted out of
  the XSLT specification's own markup (internal record of 2026-10-29 S1, 2026-10-29): XSLT 3.0
  §5.5.2 Syntax of Patterns (Pattern30 and its sixteen productions,
  specs/xslt-rec30.xml) and, with the parameters below, the XSLT 4.0
  draft's appendix E, Pattern Syntax Summary (specs/xslt-40.xml).

  WHAT THIS IS FOR. The pattern grammar is what a port's XSLT front end
  must read, and what the engine's own pattern parser (COMPILE-PATTERN,
  which reads a pattern through PARSE-XPATH with rules of its own) is held
  to. It is extracted here as tools/xquery-grammar.xsl extracts XQuery's
  appendix A, and for the same reason: so that the grammar a parser
  follows is the specification's, copied, not a reading of it. Like that
  stylesheet this one INTERPRETS NOTHING: every element it emits is a
  structural copy of something the specification already marks up.

  THE GRAMMAR IS LAID OVER XPATH'S. A pattern production refers to two
  kinds of nonterminal, and the difference is markup:
    <a href="#doc-xslt30-patterns-NAME">           the pattern grammar's own
    <a href="https://www.w3.org/TR/xpath-30/#prod-xpath30-NAME"> + <sup>XP30
                                                    XPath's (§5.5.2: `Constructs
                                                    labeled with the suffix
                                                    "XP30" are defined in
                                                    [XPath 3.0]')
  The second is emitted as <xpath-nt>, so the generated grammar can say
  which grammar each name is read in, and stage two can check every XPath
  name against the XPath grammar it is laid over.

  WHICH XPATH PRODUCTION EACH RESTRICTS is NOT decided here. §5.5.2 states
  the rule in prose (`Constructs whose names are suffixed with P are
  restricted forms of the corresponding XPath 3.0 construct without the
  suffix'; the 4.0 draft's 6.3.2 keeps it); the paragraphs are copied into
  <prose>, and stage two (tools/xquery-grammar.lisp, GENERATE-PATTERNS)
  applies the rule only when the copied prose carries that sentence.

  THE TWO ROW SHAPES, measured 2026-10-29 rather than assumed:
    XSLT 3.0 REC, #Patterns-scrap, 17 rows — the XQuery 3.1 REC's shape:
      td[1] <a id="doc-xslt30-patterns-NAME"/> "[N]" and NBSPs
      td[2] <code>NAME</code>   td[3] "::="   td[4] <code>RHS</code>
      td[5] notes (empty in all 17)
    XSLT 4.0 draft, appendix E, 209 rows — the qt4cg drafts' shape
    (tools/xquery-grammar-40.xsl):
      td[1] <a id="prod-xslt40-NAME"/><code>NAME</code>
      td[2] "::="   td[3] <code>RHS</code>
      notes: following rows with td.prodComment, up to the next production
  A row of five cells is the REC's; of three, the draft's. The NBSP trap
  of the 3.1 stylesheet (normalize-space leaves U+00A0) applies to the
  REC's number cell, hence the translate().

  USAGE — tools/xquery-grammar.sh xslt-patterns-30 (or xslt-patterns-40):
  two stages from TRACKED sources, specs/to-semantic-xhtml.xsl first, as
  for every grammar the reader reads. Do not point this at specs/*.xhtml.
-->
<xsl:stylesheet version="3.0"
                xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
                xmlns:h="http://www.w3.org/1999/xhtml"
                exclude-result-prefixes="h">

  <xsl:output method="xml" indent="yes" encoding="UTF-8"/>

  <!-- Defaults: the XSLT 3.0 REC's. tools/xquery-grammar.sh passes the
       4.0 draft's. XPATH-PREFIX is the fragment prefix of the XPath
       links; SECTIONS the sections whose prose is copied (the ones that
       state the grammar's rules: the P-suffix sentence, FunctionCallP's
       name and argument constraints, the `/ union /*' note). -->
  <xsl:param name="prefix" select="'doc-xslt30-patterns-'"/>
  <xsl:param name="xpath-prefix" select="'prod-xpath30-'"/>
  <xsl:param name="spec" select="'XSLT 3.0'"/>
  <xsl:param name="source" select="'xslt-rec30.xhtml'"/>
  <xsl:param name="sections" select="'pattern-syntax'"/>
  <xsl:variable name="href-prefix" select="concat('#', $prefix)"/>
  <xsl:variable name="xpath-href" select="concat('#', $xpath-prefix)"/>

  <!-- The canonical rows: a production is DEFINED where its id is. -->
  <xsl:variable name="anchors" select="//h:td/h:a[starts-with(@id,$prefix)]"/>
  <xsl:variable name="root" select="/"/>

  <xsl:template match="/">
    <grammar spec="{$spec}"
             source="{$source}"
             id-prefix="{$prefix}"
             xpath-prefix="{$xpath-prefix}"
             productions="{count($anchors)}">
      <xsl:for-each select="$anchors">
        <xsl:apply-templates select="." mode="production">
          <xsl:with-param name="ordinal" select="position()"/>
        </xsl:apply-templates>
      </xsl:for-each>

      <!-- THE PROSE, COPIED: each named section's own paragraphs (and
           the paragraphs of the notes inside it), in document order.
           `ancestor::h:section[1]' keeps a section to its own text when a
           subsection follows. -->
      <prose>
        <xsl:for-each select="tokenize($sections, ' ')">
          <xsl:variable name="id" select="."/>
          <xsl:for-each select="$root//h:section[@id=$id]">
            <block anchor="{$id}" label="{normalize-space((h:h2|h:h3|h:h4|h:h5)[1])}"
                   container="section">
              <xsl:for-each select=".//h:p[ancestor::h:section[1]/@id = $id]
                                        [not(@class='prefix')]
                                        [not(ancestor::h:div[@class='changes'])]">
                <p><xsl:value-of select="normalize-space(.)"/></p>
              </xsl:for-each>
            </block>
          </xsl:for-each>
        </xsl:for-each>
      </prose>
    </grammar>
  </xsl:template>

  <xsl:template match="h:a" mode="production">
    <xsl:param name="ordinal"/>
    <xsl:variable name="row"  select="../.."/>
    <xsl:variable name="name" select="substring-after(@id,$prefix)"/>
    <xsl:variable name="rec" select="count($row/h:td) = 5"/>
    <!-- the draft's note rows: after this one, up to the next defining row -->
    <xsl:variable name="next"
                  select="$row/following-sibling::h:tr[h:td[1]/h:a[starts-with(@id,$prefix)]][1]"/>
    <xsl:variable name="note-links"
                  select="if ($rec)
                          then $row/h:td[5]//h:a[starts-with(@href,'#')]
                          else $row/following-sibling::h:tr[h:td[@class='prodComment']]
                                 [not($next) or . &lt;&lt; $next]
                                 /h:td[@class='prodComment']//h:a[starts-with(@href,'#')]"/>
    <production n="{if ($rec)
                    then replace(normalize-space(translate(string(..),'&#xA0;',' ')),
                                 '^\[(\d+)\]$','$1')
                    else $ordinal}"
                name="{$name}"
                id="{@id}">
      <lhs><xsl:value-of select="normalize-space(if ($rec) then $row/h:td[2] else $row/h:td[1])"/></lhs>
      <sep><xsl:value-of select="normalize-space(if ($rec) then $row/h:td[3] else $row/h:td[2])"/></sep>
      <rhs>
        <xsl:apply-templates select="(if ($rec) then $row/h:td[4] else $row/h:td[3])/h:code/node()"
                             mode="rhs"/>
      </rhs>
      <xsl:for-each select="$note-links">
        <note anchor="{substring-after(@href,'#')}" label="{normalize-space(.)}"/>
      </xsl:for-each>
    </production>
  </xsl:template>

  <!-- ── RHS: a structural copy, nothing interpreted ────────────── -->

  <!-- A reference: the pattern grammar's own, or XPath's. The prefixes
       are tested in the body: a pattern naming a parameter is not
       portable. -->
  <xsl:template match="h:a[@href]" mode="rhs">
    <xsl:choose>
      <xsl:when test="starts-with(@href,$href-prefix)">
        <nt name="{substring-after(@href,$href-prefix)}"/>
      </xsl:when>
      <xsl:when test="contains(@href,$xpath-href)">
        <xpath-nt name="{substring-after(@href,$xpath-href)}" href="{@href}"/>
      </xsl:when>
      <xsl:when test="contains(@href,'/TR/REC-xml')">
        <xml-nt name="{substring-after(@href,'#NT-')}" href="{@href}"/>
      </xsl:when>
      <xsl:otherwise>
        <unhandled element="{name()}" href="{@href}"><xsl:value-of select="."/></unhandled>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>

  <xsl:template match="h:br" mode="rhs">
    <br/>
  </xsl:template>

  <!-- The "XP30" / "XP" superscript: presentation; <xpath-nt> carries
       the fact. -->
  <xsl:template match="h:sup" mode="rhs"/>

  <xsl:template match="text()" mode="rhs">
    <t><xsl:value-of select="."/></t>
  </xsl:template>

  <!-- Anything else is a shape this stylesheet has not been shown:
       emitted loudly, never dropped. -->
  <xsl:template match="*" mode="rhs" priority="-1">
    <unhandled element="{name()}"><xsl:value-of select="."/></unhandled>
  </xsl:template>

</xsl:stylesheet>
