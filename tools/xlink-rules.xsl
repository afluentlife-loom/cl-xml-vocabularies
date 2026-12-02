<?xml version="1.0" encoding="UTF-8"?>
<!--
  tools/xlink-rules.xsl — XLink 1.1's normative rule catalogue, lifted
  out of the W3C REC's own markup.

  WHAT THIS IS FOR. XLink 1.1 has no formal grammar (unlike XQuery,
  whose reader this project generates from ~239 EBNF productions) —
  it defines an attribute vocabulary, and its non-context-free content
  is a small set of BOXED CONSTRAINTS plus two enumerated attribute-
  value semantics lists. This stylesheet is stage one of the SAME
  two-stage pipeline the XQuery grammar extraction uses: spec XHTML ->
  rules XML. It INTERPRETS NOTHING. Every element it emits is a
  structural copy of something the REC already marks up, with inline
  markup (a, code, b) preserved rather than flattened — a[@href]
  inside a rule's prose IS that rule's reference graph, not something
  to recover from a string (feedback_spec_prose_extraction's core
  lesson: normalize-space() on prose silently discards cross-references
  that read as intact once flattened).

  THE SHAPE, measured directly against specs/xlink-rec11.xml (not
  assumed): SEVEN <div class="constraint"> blocks, each with exactly
  two children — <p class="prefix"><a id="ID"/><b>Constraint:
  TITLE</b></p> then one prose <p>. Two <dl>s give the value semantics
  for the show and actuate attributes (5 and 4 <dt class="label">/<dd>
  pairs); a third, dt-must (referenced 72 times across the document),
  is the RFC 2119 keyword-interpretation clause every constraint's
  "must"/"should" links back to.

  USAGE — tools/xlink-rules.sh, which runs TWO stages from TRACKED
  sources, matching tools/xquery-grammar.sh's own discipline. Do not
  point this stylesheet at specs/*.xhtml directly: .gitignore ignores
  those (build outputs), and an extraction reading one works on the
  machine that built it and nowhere else.

    specs/xlink-rec11.xml
      | specs/to-semantic-xhtml.xsl    raises div soup to HTML5 sectioning
      v
    (intermediate)
      | tools/xlink-rules.xsl          this file
      v
    src/xlink/rules.xml

  The semantic pass does not change the constraint/dl shapes above (measured:
  identical before and after) — it is still the right first stage, both
  for consistency with every other extraction in this corpus and because
  a future addition to this stylesheet may want section context the raw
  div soup does not give as cheaply.
-->
<xsl:stylesheet version="3.0"
                xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
                xmlns:h="http://www.w3.org/1999/xhtml"
                exclude-result-prefixes="h">

  <xsl:output method="xml" indent="yes" encoding="UTF-8"/>

  <!-- Prose is copied, not flattened — a/code/b survive so a rule's
       reference graph (the a[@href]s) and its typographic markup both
       reach the artefact. But raw xsl:copy-of would also copy each
       element's XHTML namespace, and since THIS document's own
       elements (rules, constraint, prose, ...) are deliberately in no
       namespace, every copied a/code/b would re-declare
       xmlns="...xhtml" on itself — well-formed, but noise with no
       reader. This mode rebuilds each element by local name only. -->
  <xsl:template match="*" mode="strip-ns">
    <xsl:element name="{local-name()}">
      <xsl:copy-of select="@*"/>
      <xsl:apply-templates select="node()" mode="strip-ns"/>
    </xsl:element>
  </xsl:template>
  <xsl:template match="text()" mode="strip-ns">
    <xsl:copy-of select="."/>
  </xsl:template>

  <xsl:variable name="constraints"
                select="//h:div[@class='constraint']"/>
  <xsl:variable name="show-values"
                select="(//h:dl[h:dt[@class='label']/text()='&quot;new&quot;'])[1]"/>
  <xsl:variable name="actuate-values"
                select="(//h:dl[h:dt[@class='label']/text()='&quot;onLoad&quot;'])[1]"/>

  <xsl:template match="/">
    <rules spec="XLink 1.1" source="xlink-rec11.xml"
           constraints="{count($constraints)}">
      <xsl:for-each select="$constraints">
        <xsl:variable name="id" select=".//h:a[@name][1]/@id"/>
        <xsl:variable name="title-text"
                      select="string(.//h:p[@class='prefix'][1]/h:b[1])"/>
        <constraint id="{$id}"
                    title="{substring-after($title-text, 'Constraint: ')}">
          <prose>
            <xsl:apply-templates select="h:p[not(@class='prefix')]/node()" mode="strip-ns"/>
          </prose>
        </constraint>
      </xsl:for-each>

      <value-semantics attribute="show">
        <xsl:for-each select="$show-values/h:dt[@class='label']">
          <xsl:variable name="dd" select="following-sibling::h:dd[1]"/>
          <xsl:variable name="name" select="translate(string(.), '&quot;', '')"/>
          <value id="{concat('show-', $name)}" name="{$name}">
            <prose>
              <xsl:apply-templates select="$dd/h:p[1]/node()" mode="strip-ns"/>
            </prose>
          </value>
        </xsl:for-each>
      </value-semantics>

      <value-semantics attribute="actuate">
        <xsl:for-each select="$actuate-values/h:dt[@class='label']">
          <xsl:variable name="dd" select="following-sibling::h:dd[1]"/>
          <xsl:variable name="name" select="translate(string(.), '&quot;', '')"/>
          <value id="{concat('actuate-', $name)}" name="{$name}">
            <prose>
              <xsl:apply-templates select="$dd/h:p[1]/node()" mode="strip-ns"/>
            </prose>
          </value>
        </xsl:for-each>
      </value-semantics>

      <xsl:variable name="dt-must-p" select="//h:a[@id='dt-must']/parent::h:p[1]"/>
      <keyword-definition id="dt-must">
        <prose>
          <xsl:apply-templates select="$dt-must-p/node()" mode="strip-ns"/>
        </prose>
      </keyword-definition>

      <!-- The reference graph, OUTBOUND only: every internal #fragment
           href a rule's prose carries, one <edge> per occurrence
           (duplicates kept — a rule linking dt-must three times is a
           fact about that rule, not noise to collapse). Inbound is the
           reverse of this same list; deriving it is a query, not a
           second extraction, so it is not duplicated here. FROM is
           computed per scope, not by axis-walking a mixed node set —
           the three scopes (constraint, value-semantics entry,
           keyword definition) have three different owning ids, none
           of them reachable by the same ancestor path. -->
      <anchor-graph>
        <xsl:for-each select="$constraints">
          <xsl:variable name="id" select=".//h:a[@name][1]/@id"/>
          <xsl:for-each select=".//h:a[starts-with(@href,'#')]">
            <edge from="{$id}" to="{substring-after(@href,'#')}"/>
          </xsl:for-each>
        </xsl:for-each>
        <xsl:for-each select="$show-values/h:dt[@class='label']">
          <xsl:variable name="from" select="concat('show-', translate(string(.), '&quot;', ''))"/>
          <xsl:for-each select="following-sibling::h:dd[1]//h:a[starts-with(@href,'#')]">
            <edge from="{$from}" to="{substring-after(@href,'#')}"/>
          </xsl:for-each>
        </xsl:for-each>
        <xsl:for-each select="$actuate-values/h:dt[@class='label']">
          <xsl:variable name="from" select="concat('actuate-', translate(string(.), '&quot;', ''))"/>
          <xsl:for-each select="following-sibling::h:dd[1]//h:a[starts-with(@href,'#')]">
            <edge from="{$from}" to="{substring-after(@href,'#')}"/>
          </xsl:for-each>
        </xsl:for-each>
        <xsl:for-each select="$dt-must-p//h:a[starts-with(@href,'#')]">
          <edge from="dt-must" to="{substring-after(@href,'#')}"/>
        </xsl:for-each>
      </anchor-graph>
    </rules>
  </xsl:template>

</xsl:stylesheet>
