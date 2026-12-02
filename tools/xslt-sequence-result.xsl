<?xml version="1.0" encoding="UTF-8"?>
<!--
  tools/xslt-sequence-result.xsl — the XSLT 3.0 rule that decides WHEN
  a sequence constructor's atomic items may be merged into a text node,
  lifted out of the W3C REC's own markup.

  WHAT THIS IS FOR. src/xslt/sequence-result-notes.lisp inlines each
  quote AND asserts it is a substring of what this extraction produced,
  so a quote fails in BOTH directions — edit the quote and the check
  fails, re-extract a changed spec and the check fails. See memory
  feedback_spec_prose_extraction.

  THE JUDGMENT, and why these four sections are the scope. §5.7.1's
  atomic-run merging is the most-quoted rule in this engine's
  instruction layer, and it is quoted without its SCOPE. §11.4 states
  that scope in one sentence — merging happens "if and when the
  sequence ... is used to form the content of a node", and "within the
  sequence itself, however, they exist as distinct nodes". So the
  question "may these atomics be merged?" is answered by asking what
  the instruction's result IS, and two sections answer that for the two
  instructions this arc repairs: §10.4 for xsl:evaluate ("returned as
  the result of"), §11.9.2 for xsl:copy-of ("corresponding one-to-one
  with the supplied sequence"). §5.7 supplies the negative half — the
  function conversion rules do NOT merge.

  Four sections, in four different parts of the REC. That is the point:
  the rule is not local, which is exactly why an implementation can
  hold §5.7.1 and miss §11.4.

  IT INTERPRETS NOTHING. Every element emitted is a structural copy of
  something the REC already marks up. A cross-reference stays a
  cross-reference (<a href="#x"> becomes <ref to="x"/> keeping its link
  text), so a block's string-value is still exactly the REC's prose
  while the graph survives. Whitespace is collapsed at CHECK time, on
  the string value, never here — normalize-space() on a prose block
  discards every cross-reference and leaves prose that still READS
  perfectly, which cost 114 edges on the XQuery arc.

  OWN BLOCKS, and a DIFFERENT guard from tools/xslt-sort.xsl's. There
  the eight scoped sections were a whole subtree, so "nearest ancestor
  section THAT IS IN SCOPE" was the right containment test. Here three
  of the four scoped sections have children that are NOT in scope
  (§10.4 contains 10.4.1-10.4.5, §5.7 contains 5.7.1-5.7.2, §11.4
  contains 11.4.1), and that guard would make each parent swallow all
  of them. The test here is therefore nearest ancestor section FULL
  STOP: a block belongs to the section that states it. Measured — the
  strict guard gives §10.4 eight own blocks against 79 in its subtree,
  §5.7 twenty-three against 97, §11.4 nine against 32 — so the guard is
  the difference between citing what a section SAYS and citing what its
  children say, and it is 71 blocks wide at §10.4 alone. §11.9.2 is a
  leaf (16 and 16), which is the control: there the two guards agree.

  ANCHOR BY TEXT, NEVER BY SECTION NUMBER — and this stylesheet exists
  partly because that rule caught this arc. The xsl:evaluate sentence
  was first attributed to §10.4.3, "The effect of the xsl:evaluate
  instruction", because that is what the title says it should be. The
  markup says otherwise: the paragraph is a direct child of §10.4
  (id="dynamic-xpath"), and evaluate-effect is a sibling subsection
  three paragraphs long that does not contain it. A citation inferred
  from a heading is a confident wrong answer; the ancestor axis is the
  only thing that actually knows.

  USAGE — tools/xslt-sequence-result.sh, which runs TWO stages from
  TRACKED sources. Do not point this stylesheet at specs/*.xhtml
  directly: .gitignore ignores those, they are build outputs, and an
  extraction that can only read one works on the machine that built the
  corpus and nowhere else.

    specs/xslt-rec30.xml
      | specs/to-semantic-xhtml.xsl    raises div soup to HTML5 sectioning
      v
    specs/xslt-rec30.xhtml             (intermediate, gitignored)
      | tools/xslt-sequence-result.xsl this file
      v
    src/xslt/sequence-result-30.xml    TRACKED artefact

  NORMATIVE ONLY. specs/xslt-lcwd30.xml, a Last Call Working Draft
  removed from specs/ 2026-10-09, was NOT citable; this reads specs/xslt-rec30.xml, the 8 June 2017
  Recommendation.
-->
<xsl:stylesheet version="3.0"
                xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
                xmlns:h="http://www.w3.org/1999/xhtml"
                xmlns:xs="http://www.w3.org/2001/XMLSchema"
                exclude-result-prefixes="h xs">

  <xsl:output method="xml" indent="yes" encoding="UTF-8"/>

  <!-- The four sections that state this judgment, named rather than
       computed: the scope is a CLAIM about which sections answer "may
       these atomics be merged?", and a claim should be legible. -->
  <xsl:variable name="scope" as="xs:string*"
                select="('sequence-constructors',   (: 5.7   :)
                         'dynamic-xpath',           (: 10.4  :)
                         'creating-text-nodes',     (: 11.4  :)
                         'copy-of')"/>                (: 11.9.2 :)

  <xsl:variable name="sections" select="//h:section[@id = $scope]"/>

  <!-- A block belongs to the section that STATES it — nearest ancestor
       section, in scope or not. See the header note on why this differs
       from xslt-sort.xsl's guard. -->
  <xsl:function name="h:own-blocks" as="node()*">
    <xsl:param name="sec" as="node()"/>
    <xsl:sequence select="$sec//h:p[generate-id(ancestor::h:section[@id][1])
                                    = generate-id($sec)]"/>
  </xsl:function>

  <xsl:template match="/">
    <xsl:variable name="doc" select="/"/>
    <sequence-result-spec spec="xslt-rec30"
               source="specs/xslt-rec30.xml"
               title="XSL Transformations (XSLT) Version 3.0"
               status="W3C Recommendation 8 June 2017"
               scope="when a sequence constructor's atomic items may be merged into a text node"
               sections-in-scope="{count($sections)}"
               sections-named="{count($scope)}">
      <xsl:for-each select="$sections">
        <xsl:variable name="sec" select="."/>
        <section id="{@id}"
                 heading="{normalize-space((.//h:h1|.//h:h2|.//h:h3|.//h:h4|.//h:h5)[1])}"
                 own-blocks="{count(h:own-blocks($sec))}"
                 descendant-blocks="{count($sec//h:p)}">
          <xsl:for-each select="h:own-blocks($sec)">
            <block>
              <xsl:if test="h:a[starts-with(@id,'err-')]">
                <xsl:attribute name="id" select="h:a[starts-with(@id,'err-')][1]/@id"/>
              </xsl:if>
              <xsl:apply-templates mode="prose"/>
            </block>
          </xsl:for-each>
        </section>
      </xsl:for-each>

      <!-- The cross-reference graph, BOTH directions. Outbound is in
           the source; inbound is SYNTHESISED document-wide, and it is
           the useful direction — read backwards from a rule and the
           inbound set is the list of sections to read before writing
           code against it. Both halves exclude the same two things (a
           heading's permalink to itself, and the table of contents),
           because a graph whose halves are computed over different
           populations cannot be closure-checked. -->
      <graph>
        <xsl:for-each select="$sections">
          <xsl:variable name="id" select="string(@id)"/>
          <anchor id="{$id}">
            <xsl:for-each-group
                select=".//h:a[starts-with(@href,'#')]
                              [generate-id(ancestor::h:section[@id][1]) = generate-id(current())]
                              [substring-after(@href,'#') != $id]
                              [not(ancestor::h:ol[@class='toc'])]"
                group-by="substring-after(@href,'#')">
              <xsl:sort select="current-grouping-key()"/>
              <out to="{current-grouping-key()}"
                   count="{count(current-group())}"
                   in-scope="{if (current-grouping-key() = $scope) then 'yes' else 'no'}"/>
            </xsl:for-each-group>
            <xsl:variable name="all" select="$doc//h:a[substring-after(@href,'#') = $id]"/>
            <xsl:variable name="toc" select="$all[ancestor::h:ol[@class='toc']]"/>
            <xsl:variable name="self" select="$all[ancestor::h:section[@id][1]/@id = $id]"/>
            <xsl:variable name="cited" select="$all except ($toc | $self)"/>
            <xsl:attribute name="in-toc" select="count($toc)"/>
            <xsl:attribute name="in-self" select="count($self)"/>
            <xsl:attribute name="in-cited" select="count($cited)"/>
            <xsl:for-each-group select="$cited"
                                group-by="string(ancestor::h:section[@id][1]/@id)">
              <xsl:sort select="current-grouping-key()"/>
              <in from="{current-grouping-key()}" count="{count(current-group())}"/>
            </xsl:for-each-group>
          </anchor>
        </xsl:for-each>
      </graph>
    </sequence-result-spec>
  </xsl:template>

  <!-- Prose mode: a structural copy. Identical in intent to
       tools/xslt-sort.xsl's — the string-value of a block is
       byte-for-byte the REC's prose, which is what makes the substring
       check meaningful. -->
  <xsl:template match="h:a[starts-with(@href,'#')]" mode="prose">
    <ref to="{substring-after(@href,'#')}">
      <xsl:if test="@title"><xsl:attribute name="title" select="@title"/></xsl:if>
      <xsl:apply-templates mode="prose"/>
    </ref>
  </xsl:template>
  <xsl:template match="h:a[not(starts-with(@href,'#'))][@href]" mode="prose">
    <extref href="{@href}"><xsl:apply-templates mode="prose"/></extref>
  </xsl:template>
  <xsl:template match="h:code" mode="prose">
    <code><xsl:apply-templates mode="prose"/></code>
  </xsl:template>
  <xsl:template match="h:span[@class='verb']" mode="prose">
    <verb><xsl:apply-templates mode="prose"/></verb>
  </xsl:template>
  <xsl:template match="h:span[@class='error']" mode="prose">
    <errcode><xsl:apply-templates mode="prose"/></errcode>
  </xsl:template>
  <!-- `not(node())', not `not(@href)': an error anchor is the same
       shape WITH content and dropping its label would be an edit, not
       an extraction. -->
  <xsl:template match="h:a[@id][not(@href)][not(node())]" mode="prose"/>
  <xsl:template match="h:a[@id][not(@href)][node()]" mode="prose">
    <xsl:apply-templates mode="prose"/>
  </xsl:template>

</xsl:stylesheet>
