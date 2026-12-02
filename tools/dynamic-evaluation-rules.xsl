<?xml version="1.0" encoding="UTF-8"?>
<!--
  tools/dynamic-evaluation-rules.xsl — what XSLT 3.0 requires of a
  processor while the dynamic evaluation feature is DISABLED, lifted
  out of the REC's own markup.

  WHY THIS EXISTS. §10.4.4 makes it implementation-defined how a
  processor lets users disable xsl:evaluate — and then ENUMERATES what
  the processor must report while it is disabled. This engine took the
  permission and not the enumeration: it disables the feature by
  default (a security decision, see *DYNAMIC-EVALUATION-ENABLED*) and
  answered two of the six rules wrongly. The enumeration is a list in
  the document; a list is exactly the kind of rule that must be COPIED
  rather than transcribed, because a transcription is a second source
  of truth that drifts silently.

  So: this stylesheet INTERPRETS NOTHING. Every element it emits is a
  structural copy of something the REC already marks up, and the
  consumer (tools/dynamic-evaluation-guard.lisp) asserts that each
  quote it inlines is a substring of what lands here.

  THE TWO REGIMES ARE THE FINDING. §10.4.4 does not state one rule
  set, it states TWO — `statically disabled' (the processor knows
  during static analysis) and `dynamically disabled' (it may only know
  at evaluation time), and they DIFFER on exactly the cells this arc
  is about. Reading only the second list, or only the first, gives a
  self-consistent and wrong answer. They arrive here as two <regime>
  elements, each carrying the REC's own introducing sentence, so which
  regime an implementation claims is a question the artefact makes you
  answer rather than one it lets you skip.

  THE SELECTION IS STRUCTURAL, and the label is copied. The two rule
  lists are the section's only two <ul> CHILDREN, in document order —
  the third <ul> in the section belongs to the trailing div.note and
  is not a child. Rather than match on the introducing text, this
  takes them by position and copies the preceding <p> verbatim as the
  regime's @intro. The label is therefore checkable against the
  document instead of asserted by this stylesheet.

  THE ENUMERATION SURFACE. `does any OTHER system property have a
  static/dynamic split?' is a question about the whole document, so it
  is answered from the whole document: every <code> in the REC that
  mentions system-property() or element-available() is emitted with
  its section, its enclosing block's text, and whether that block
  links to #dt-static-expression. Counting those is how the answer
  gets to be a measurement rather than a recollection.

  USAGE — tools/dynamic-evaluation-rules.sh, which runs TWO stages
  from TRACKED sources. Do not point this stylesheet at specs/*.xhtml
  directly: .gitignore ignores those, they are build outputs, and an
  extraction that reads one works on the machine that built it and
  nowhere else (the trap tools/xquery-grammar.sh was written to
  record).

    specs/xslt-rec30.xml
      | specs/to-semantic-xhtml.xsl   raises div soup to HTML5 sectioning
      v                               — which puts an id on a node that
    (intermediate)                      CONTAINS the section it names
      | tools/dynamic-evaluation-rules.xsl   this file
      v
    src/xslt/dynamic-evaluation-30.xml       tracked artefact

  THE FIRST STAGE IS LOAD-BEARING. In the raw W3C source the section
  anchors are empty <a id=""/> markers that do not contain what they
  name; the semantic transform raises them to <section id="…">, which
  is what lets every block below be addressed by a plain //*[@id=$a]
  instead of a shape-specific selector per anchor.
-->
<xsl:stylesheet version="3.0"
                xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
                xmlns:h="http://www.w3.org/1999/xhtml"
                exclude-result-prefixes="h">

  <xsl:output method="xml" indent="yes" encoding="UTF-8"/>

  <xsl:variable name="root" select="/"/>

  <!-- §10.4.4 — the section that states the two regimes. -->
  <xsl:variable name="feature-section"
                select="//h:section[@id='evaluation-as-optional-feature']"/>

  <!-- Every section this artefact carries whole. Each is a place the
       REC speaks about the availability of dynamic evaluation, or
       about the static/dynamic distinction the rules turn on:

         evaluation-as-optional-feature  10.4.4  the two regimes
         dynamic-evaluation-feature      27.6    the feature itself
         streaming-feature               27.5    the CONTROL — an
                                                 optional feature with
                                                 a system property and
                                                 NO static/dynamic split
         static-expression               9.7     what a static
                                                 expression IS, and the
                                                 three places one occurs
         additional-static-context       5.3.2   the note stating that
                                                 these functions answer
                                                 differently in a static
                                                 expression than
                                                 elsewhere — the general
                                                 rule the §10.4.4 cells
                                                 are one instance of
         func-system-property            20.4.4  the function
         func-element-available          24.2.2  the function
  -->
  <xsl:variable name="section-anchors"
                select="('evaluation-as-optional-feature',
                         'dynamic-evaluation-feature',
                         'streaming-feature',
                         'static-expression',
                         'additional-static-context',
                         'func-system-property',
                         'func-element-available')"/>

  <!-- Non-section anchors the graph is computed over: the error, the
       two elements the rules name, and the two definitions. -->
  <xsl:variable name="point-anchors"
                select="('err-XTDE3175', 'dt-static-expression',
                         'dt-dynamic-evaluation-feature', 'element-evaluate',
                         'element-fallback', 'element-try', 'element-catch')"/>

  <xsl:variable name="annotated-anchors"
                select="($section-anchors, $point-anchors)"/>

  <xsl:template match="/">
    <dynamic-evaluation spec="XSLT 3.0"
                        source="xslt-rec30.xhtml"
                        section="evaluation-as-optional-feature">

      <!-- ── THE TWO REGIMES ─────────────────────────────────────
           Taken as the section's <ul> children in document order,
           with the <p> that introduces each copied verbatim into
           @intro. A consumer that wants to know which list it is
           reading asks the document, not this stylesheet. -->
      <xsl:for-each select="$feature-section/h:ul">
        <!-- @section on every block that carries <references> — regime,
             block, error, recommendation alike — so the closure check
             can ask one question of all of them: does each outbound
             edge from THIS section appear as an inbound edge from the
             same section in the graph below? -->
        <regime n="{position()}"
                section="evaluation-as-optional-feature"
                intro="{normalize-space(preceding-sibling::h:p[1])}"
                rules="{count(h:li)}">
          <xsl:for-each select="h:li">
            <rule n="{position()}">
              <text><xsl:value-of select="normalize-space(.)"/></text>
              <xsl:call-template name="outbound">
                <xsl:with-param name="links" select=".//h:a[starts-with(@href,'#')]"/>
              </xsl:call-template>
            </rule>
          </xsl:for-each>
        </regime>
      </xsl:for-each>

      <!-- ── THE SECTIONS, COPIED ────────────────────────────────
           `ancestor::h:section[1]' keeps each block to its OWN
           paragraphs: 10.4.4 is nested inside 10.4, and without the
           guard a parent section swallows its children. dt as well as
           p, in document order — 20.4.4 and 24.2.2 define the
           functions as <dl> Summary/Signature/Rules entries, and
           taking only the <p> drops the label each sentence is
           about. -->
      <xsl:for-each select="$section-anchors">
        <xsl:variable name="id" select="."/>
        <xsl:for-each select="$root//h:section[@id=$id]">
          <block anchor="{$id}" section="{$id}"
                 label="{normalize-space((h:h2|h:h3|h:h4|h:h5)[1])}">
            <xsl:for-each select=".//*[self::h:p or self::h:dt]
                                      [ancestor::h:section[1]/@id = $id]">
              <p><xsl:value-of select="normalize-space(.)"/></p>
            </xsl:for-each>
            <xsl:call-template name="outbound">
              <xsl:with-param name="links"
                              select=".//h:a[starts-with(@href,'#')]
                                        [ancestor::h:section[1]/@id = $id]"/>
            </xsl:call-template>
          </block>
        </xsl:for-each>
      </xsl:for-each>

      <!-- ── THE ERROR ───────────────────────────────────────────
           Its own <p>, addressed through the id the REC puts on the
           [ERR …] span, so the sentence defining XTDE3175 is quotable
           without hunting for the paragraph that holds it. -->
      <xsl:for-each select="//h:a[@id='err-XTDE3175']">
        <error code="XTDE3175" anchor="err-XTDE3175"
               section="{(ancestor::h:section[1]/@id,'unsectioned')[1]}">
          <text><xsl:value-of select="normalize-space(..)"/></text>
          <xsl:call-template name="outbound">
            <xsl:with-param name="links" select="../h:a[starts-with(@href,'#')]"/>
          </xsl:call-template>
        </error>
      </xsl:for-each>

      <!-- ── THE RECOMMENDED IDIOM, AND ITS EXAMPLE ──────────────
           The REC does not merely permit the fallback route, it
           RECOMMENDS it and shows the code. That is why the fallback
           rule is not one conformance cell among six: a stylesheet
           written the way the specification recommends is the case
           that fails. The example is a syntax-highlighted <pre> of
           spans; string-value recovers the source it renders. -->
      <xsl:for-each select="$feature-section/h:p[contains(., 'recommended approach')]">
        <recommendation section="evaluation-as-optional-feature">
          <text><xsl:value-of select="normalize-space(.)"/></text>
          <xsl:call-template name="outbound">
            <xsl:with-param name="links" select=".//h:a[starts-with(@href,'#')]"/>
          </xsl:call-template>
          <xsl:for-each select="following-sibling::h:div[@class='exampleInner'][1]/h:pre">
            <example><xsl:value-of select="."/></example>
          </xsl:for-each>
        </recommendation>
      </xsl:for-each>

      <!-- ── THE ENUMERATION SURFACE ─────────────────────────────
           Every mention of either function in the whole REC, with the
           section it sits in and whether its enclosing block links to
           #dt-static-expression. This is what makes `no other system
           property has a static/dynamic split' a measurement over the
           document rather than a claim about a reading of it: the
           consumer groups these and counts, and a future edition of
           the spec that adds a split shows up as a new row.

           `mentions' rather than `properties': the property NAME
           would have to be parsed out of the call text, and parsing
           is interpretation. The call is copied as written — single
           quotes, double quotes and the abstract fn:system-property(A)
           of the streamability tables alike — and the Lisp stage,
           whose job is to interpret, does the grouping. -->
      <!-- @in-document counts the two call spellings in the WHOLE
           document's string value; @in-code counts what the selector
           below actually matches; @in-examples counts those inside a
           <pre>. The residue is stated as a number rather than left to
           be discovered: `refuse what you have not been shown' cuts
           both ways, and an extractor that reports only what it
           matched reports full coverage of a document it only partly
           read.

           MEASURED on the REC: 22 in the document, 12 in <code>, 8 in
           <pre>, and the remaining 2 are the `Signature' lines of
           20.4.4 and 24.2.2 — fn:system-property($property-name as
           xs:string), a declaration with no property name in it. The
           8 in examples are sample stylesheets (four of them
           use-when="system-property(…)", which is the static-expression
           idiom shown in use); they demonstrate the functions, they do
           not state rules about them.

           A count over the string value, not over the markup, because
           the highlighted examples split a single call across a dozen
           <span>s: counting occurrences in the SOURCE TEXT finds 13
           and misses 9 that are plainly there when the document is
           read. -->
      <mentions in-code="{count(//h:code[contains(., 'system-property(')
                                         or contains(., 'element-available(')])}"
                in-examples="{sum(//h:pre/(count(tokenize(string(.), 'system-property\(')) - 1
                                           + count(tokenize(string(.), 'element-available\(')) - 1))}"
                in-document="{count(tokenize(string($root), 'system-property\(')) - 1
                              + count(tokenize(string($root), 'element-available\(')) - 1}">
        <xsl:for-each select="//h:code[contains(., 'system-property(')
                                       or contains(., 'element-available(')]">
          <xsl:variable name="block"
                        select="(ancestor::h:li, ancestor::h:p, ancestor::h:dd,
                                 ancestor::h:td)[last()]"/>
          <mention call="{normalize-space(.)}"
                   section="{(ancestor::h:section[1]/@id,'unsectioned')[1]}"
                   static-expression="{if ($block//h:a[@href='#dt-static-expression'])
                                       then 'yes' else 'no'}">
            <xsl:value-of select="normalize-space(($block, .)[1])"/>
          </mention>
        </xsl:for-each>
      </mentions>

      <!-- ── THE ANCHOR GRAPH, BOTH WAYS ─────────────────────────
           The REC's links are one-way markup; the reverse edge is
           SYNTHESISED here, and it is the useful direction — read
           backwards from a rule, the inbound set is the list of
           sections to read before writing code against it. Emitted
           for every anchor this artefact annotates, so the consumer
           can assert CLOSURE: every outbound edge above must appear
           as an inbound edge here, or the extraction is lying about
           the graph. -->
      <anchor-graph anchors="{count(distinct-values($annotated-anchors))}">
        <xsl:for-each select="distinct-values($annotated-anchors)">
          <xsl:variable name="id" select="."/>
          <xsl:variable name="links" select="$root//h:a[@href = concat('#', $id)]"/>
          <anchor id="{$id}"
                  section="{($root//*[@id = $id]/ancestor-or-self::h:section[1]/@id,
                             'unsectioned')[1]}"
                  inbound="{count($links)}">
            <xsl:for-each-group select="$links"
                                group-by="string((ancestor::h:section[1]/@id,
                                                  'unsectioned')[1])">
              <!-- data-type="number" is a WORKAROUND carried over from
                   tools/xquery-grammar.xsl: in XSLT 2.0+ a numeric sort
                   key sorts numerically without it, and this engine
                   compares as text when the attribute is absent. Filed
                   as task_4e401c68; remove both when it is fixed. -->
              <xsl:sort select="count(current-group())" data-type="number"
                        order="descending"/>
              <xsl:sort select="current-grouping-key()"/>
              <referenced-by section="{current-grouping-key()}"
                             count="{count(current-group())}"/>
            </xsl:for-each-group>
          </anchor>
        </xsl:for-each>
      </anchor-graph>
    </dynamic-evaluation>
  </xsl:template>

  <!-- OUTBOUND edges: what a block's prose points at. normalize-space()
       keeps every word of a paragraph and discards every link in it, so
       without this the prose still reads perfectly while the document's
       own account of which parts bear on which is gone. Emitted as a
       sibling of the text rather than inline, so the <text>/<p> stays
       byte-identical and the quote checks run against it untouched. -->
  <xsl:template name="outbound">
    <xsl:param name="links"/>
    <xsl:if test="$links">
      <references>
        <xsl:for-each-group select="$links" group-by="substring-after(@href,'#')">
          <xsl:sort select="count(current-group())" data-type="number" order="descending"/>
          <xsl:sort select="current-grouping-key()"/>
          <ref target="{current-grouping-key()}" count="{count(current-group())}"
               annotated="{if (current-grouping-key() = $annotated-anchors)
                           then 'yes' else 'no'}"/>
        </xsl:for-each-group>
      </references>
    </xsl:if>
  </xsl:template>

</xsl:stylesheet>
