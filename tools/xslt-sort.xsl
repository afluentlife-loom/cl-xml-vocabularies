<?xml version="1.0" encoding="UTF-8"?>
<!--
  tools/xslt-sort.xsl — XSLT 3.0 §13 Sorting, lifted out of the W3C
  REC's own markup.

  WHAT THIS IS FOR. The engine's sort machinery is cited against this
  artefact rather than against a hand-typed sentence: src/xslt/
  sort-notes.lisp inlines each quote AND asserts it is a substring of
  what this extraction produced, so the quote fails in both directions
  — edit the quote and the check fails, re-extract a changed spec and
  the check fails. See memory feedback_spec_prose_extraction.

  IT INTERPRETS NOTHING. Every element emitted is a structural copy of
  something the REC already marks up. In particular a cross-reference
  stays a cross-reference: <a href="#x"> becomes <ref to="x"/>, keeping
  its link text as the ref's content, so a block's string-value is
  still exactly the REC's prose while the graph survives.

  THE normalize-space() TRAP, which cost 114 edges on the XQuery arc.
  A specification's cross-references are markup exactly as its grammar
  productions are. normalize-space() on a prose block discards every
  one of them and leaves prose that still READS perfectly, so nothing
  looks lost. Whitespace is therefore collapsed at CHECK time, on the
  string-value, never here.

  BOTH DIRECTIONS. Outbound (what §13 points at) is in the source.
  Inbound (who points INTO §13) is SYNTHESISED, and it is the useful
  direction: read backwards from a rule and the inbound set is the
  list of sections to read before writing code against it. The REC's
  links are one-way, so <in> is scanned document-wide, not just within
  §13. check-graph-closure in sort-notes.lisp asserts every outbound
  edge whose target is in scope appears as the matching inbound edge.

  WHY §13 AND NOT THE WHOLE REC. The scope is one judgment — how sort
  key values are compared — and §13 is the subtree that states it:
  seven sections, 13 through 13.4. Anchors outside it appear only as
  graph endpoints.

  USAGE — tools/xslt-sort.sh, which runs TWO stages from TRACKED
  sources. Do not point this stylesheet at specs/*.xhtml: .gitignore
  ignores those, they are build outputs, and an extraction that reads
  one works on the machine that built the corpus and nowhere else.

    specs/xslt-rec30.xml
      | specs/to-semantic-xhtml.xsl    raises div soup to HTML5 sectioning
      v
    (intermediate)
      | tools/xslt-sort.xsl            this file
      v
    src/xslt/sort-13.xml

  THE FIRST STAGE IS LOAD-BEARING. In the raw W3C source the §13
  headings carry empty <a id=""/> markers that do not contain what they
  name; the semantic transform raises them to <section id="…">, which
  is what lets this stylesheet address a section with a plain
  //*[@id=$a]. Measured on this document: of the eight sort anchors,
  the five section ones are raised and the three dt-/element- ones are
  not — those stay empty markers and are carried as graph endpoints
  only, which is an honest statement of what the markup supports.

  NORMATIVE ONLY. specs/xslt-lcwd30.xml, a Last Call Working Draft
  removed from specs/ 2026-10-09, was NOT citable; this reads specs/xslt-rec30.xml, the 8 June 2017
  Recommendation. A prior arc had to re-cite 10 of 33 rules for
  exactly this reason.
-->
<xsl:stylesheet version="3.0"
                xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
                xmlns:h="http://www.w3.org/1999/xhtml"
                exclude-result-prefixes="h">

  <xsl:output method="xml" indent="yes" encoding="UTF-8"/>

  <!-- §13's seven sections, in document order. Named rather than
       computed from the numbering: the scope is a claim about which
       sections state this judgment, and a claim should be legible. -->
  <xsl:variable name="scope"
                select="('sorting', 'xsl-sort', 'sorting-process',
                         'comparing-sort-keys', 'collating-sequences',
                         'creating-sorted-sequence', 'sorted-iteration',
                         'uca-collations')"/>

  <xsl:variable name="sections" select="//h:section[@id = $scope]"/>

  <!-- Blocks in scope: every paragraph, note and list item inside a
       scoped section, EXCLUDING those that belong to a nested section
       also in scope — otherwise §13 swallows all seven of its
       children. The XQuery arc lost a note catalogue to exactly this
       (A.2.4 swallowing A.2.4.1); the guard is the same one. -->
  <xsl:function name="h:own-blocks" as="node()*">
    <xsl:param name="sec" as="node()"/>
    <xsl:sequence select="$sec//h:p[generate-id(ancestor::h:section[@id = $scope][1])
                                    = generate-id($sec)]"/>
  </xsl:function>

  <xsl:template match="/">
    <sort-spec spec="xslt-rec30"
               source="specs/xslt-rec30.xml"
               title="XSL Transformations (XSLT) Version 3.0"
               status="W3C Recommendation 8 June 2017"
               scope="XSLT 3.0 section 13, Sorting">
      <xsl:for-each select="$sections">
        <xsl:variable name="sec" select="."/>
        <section id="{@id}">
          <xsl:attribute name="heading">
            <xsl:value-of select="normalize-space((.//h:h1|.//h:h2|.//h:h3|.//h:h4|.//h:h5)[1])"/>
          </xsl:attribute>
          <xsl:for-each select="h:own-blocks($sec)">
            <block>
              <!-- An error paragraph is the anchor's own unit: the REC
                   puts <a id="err-XTTE1020"> at the head of the very
                   paragraph that states that error, so the id can be
                   carried onto the block it names. -->
              <xsl:if test="h:a[starts-with(@id,'err-')]">
                <xsl:attribute name="id" select="h:a[starts-with(@id,'err-')][1]/@id"/>
              </xsl:if>
              <xsl:apply-templates mode="prose"/>
            </block>
          </xsl:for-each>
        </section>
      </xsl:for-each>

      <graph>
        <xsl:for-each select="$sections">
          <xsl:variable name="id" select="string(@id)"/>
          <anchor id="{$id}">
            <!-- Outbound: every internal link this section makes ITSELF,
                 deduplicated by target, each keeping the count of how
                 often the section makes it.

                 `OWN' IS THE WHOLE CORRECTNESS OF THIS. §13's <section>
                 CONTAINS §13.1 … §13.4, so a plain `.//h:a' attributes
                 every child's link to the parent as well. That is not a
                 tally error, it is a false edge: it says §13 cites
                 §13.1.2 when what happened is that §13.1.2 links to
                 itself from its own heading.

                 Measured — the closure check caught it, 11 failures, all
                 of them a parent claiming an outbound edge to a
                 descendant with no inbound edge to match. The same
                 ancestor guard was already written 30 lines above for
                 PROSE (h:own-blocks) and simply not applied here. Same
                 file, same afternoon, right for one half and wrong for
                 the other — which is the exact failure the XQuery arc
                 recorded in the opposite direction, grammar right and
                 prose wrong.

                 THE SELF-LINK AND TOC EXCLUSIONS APPLY HERE TOO, and
                 for the same reason they apply inbound: a heading's
                 permalink to itself and a table-of-contents entry are
                 navigation, not citation. They were excluded inbound
                 from the start and NOT outbound, which left the two
                 halves of the graph computed over different
                 populations — so the closure check compared a set with
                 self-edges against a set without them, and 8 of the 9
                 in-scope outbound edges were self-edges it had to skip.
                 A check that skips 8 of 9 edges is not a check; it
                 stayed GREEN through a deliberately deleted edge.
                 Both directions now exclude the same two things. -->
            <xsl:for-each-group
                select=".//h:a[starts-with(@href,'#')]
                              [generate-id(ancestor::h:section[@id = $scope][1])
                               = generate-id(current())]
                              [substring-after(@href,'#') != $id]
                              [not(ancestor::h:ol[@class='toc'])]"
                group-by="substring-after(@href,'#')">
              <xsl:sort select="current-grouping-key()"/>
              <out to="{current-grouping-key()}"
                   count="{count(current-group())}"
                   in-scope="{if (current-grouping-key() = $scope) then 'yes' else 'no'}"/>
            </xsl:for-each-group>
            <!-- Inbound: SYNTHESISED, document-wide. The referring
                 section is what makes this a reading list rather than
                 a tally, so it is named.

                 TWO EXCLUSIONS, both deliberate and both counted
                 below rather than silently applied. A link is a
                 CROSS-REFERENCE only if it tells a reader to go
                 somewhere they are not:

                 - the table of contents links to every section, so
                   including it puts "the TOC" in all eight reading
                   lists and says nothing;
                 - a section heading links to ITSELF (the REC makes
                   each heading its own permalink), which likewise
                   says nothing.

                 Both were found by control: an independent doc-wide
                 count of href="#target" came out UNIFORMLY one higher
                 than this graph for all eight anchors, and a uniform
                 delta is evidence about the probe, not eight
                 coincidences. It was the TOC entry every time. The
                 first draft excluded it by ACCIDENT — the TOC has no
                 ancestor::section, so an `[ancestor::h:section]` guard
                 written for a different reason happened to drop it.
                 Right answer, wrong reason; named here so it survives
                 an edit to that guard. -->
            <xsl:variable name="all"
                          select="//h:a[substring-after(@href,'#') = $id]"/>
            <xsl:variable name="toc"
                          select="$all[ancestor::h:ol[@class='toc']]"/>
            <xsl:variable name="self"
                          select="$all[ancestor::h:section[@id][1]/@id = $id]"/>
            <xsl:variable name="cited" select="$all except ($toc | $self)"/>
            <xsl:attribute name="in-toc" select="count($toc)"/>
            <xsl:attribute name="in-self" select="count($self)"/>
            <xsl:attribute name="in-cited" select="count($cited)"/>
            <xsl:for-each-group select="$cited"
                                group-by="string(ancestor::h:section[@id][1]/@id)">
              <xsl:sort select="current-grouping-key()"/>
              <in from="{current-grouping-key()}"
                  count="{count(current-group())}"/>
            </xsl:for-each-group>
          </anchor>
        </xsl:for-each>
      </graph>
    </sort-spec>
  </xsl:template>

  <!-- Prose mode: a structural copy. Cross-references become <ref>,
       code stays <code>, everything else contributes its text. The
       string-value of a block is therefore byte-for-byte the REC's
       prose, which is what makes the substring check meaningful. -->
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

  <!-- class="verb" marks the RFC 2119 keyword. Keeping it is the
       difference between a rule and a description. -->
  <xsl:template match="h:span[@class='verb']" mode="prose">
    <verb><xsl:apply-templates mode="prose"/></verb>
  </xsl:template>

  <xsl:template match="h:span[@class='error']" mode="prose">
    <errcode><xsl:apply-templates mode="prose"/></errcode>
  </xsl:template>

  <!-- The EMPTY <a id="…"/> markers: they name a unit without
       containing it, so they carry no text and are dropped from the
       prose copy. Their ids survive on the block (err-*) or in the
       graph.

       The guard is `not(node())`, not `not(@href)`. An error anchor
       is the same shape WITH content — <a id="err-XTTE1020"><span
       class="error">[ERR XTTE1020] </span></a> — and the first draft
       of this template dropped all six of those labels along with the
       empty markers. It looked right, because the id still reached the
       block and the remaining prose still read as the rule. Dropping a
       label the REC wrote is an edit, not an extraction. -->
  <xsl:template match="h:a[@id][not(@href)][not(node())]" mode="prose"/>

  <xsl:template match="h:a[@id][not(@href)][node()]" mode="prose">
    <xsl:apply-templates mode="prose"/>
  </xsl:template>

</xsl:stylesheet>
