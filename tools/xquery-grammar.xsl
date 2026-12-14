<?xml version="1.0" encoding="UTF-8"?>
<!--
  tools/xquery-grammar.xsl — the XQuery 3.1 EBNF, lifted out of the
  W3C REC's own markup. And, with $prefix='prod-xpath31-', the XPath 3.1
  REC's (internal record of 2026-10-28 S2, 2026-10-28): the two RECs' scrap rows are the same
  shape, so the one stylesheet reads both (tools/xquery-grammar.sh
  xpath-rec31 -> src/xquery/grammar-xpath-31.xml).

  WHAT THIS IS FOR. The XQuery reader in this engine is GENERATED from
  the specification's grammar rather than hand-written from a reading
  of it, so that every part of the parser traces to a numbered
  production or to one of the seven named grammar notes. This
  stylesheet is stage one: spec XHTML -> grammar XML. It INTERPRETS
  NOTHING. Every element it emits is a structural copy of something
  the REC already marks up.

  WHY THE REFERENCE GRAPH IS FREE. In a scrap row the right-hand side
  is a <code> whose every nonterminal reference is already an
  <a href="#prod-xquery31-NAME">. The edges of the grammar are markup,
  not something to recover from a string. Only the metasyntax proper
  ("...", (), |, ?, *, +, -, [charclass]) is text, and this stylesheet
  hands that through verbatim in <t> for stage two to tokenize.

  THE ROW SHAPE, measured 2026-08-29 against this file rather than
  assumed (all 239 canonical rows):
    td[1]  <a id="prod-xquery31-NAME"/> then "[N]" and NBSPs
    td[2]  <code>NAME</code>            - always equals the id's tail
    td[3]  "   ::=   "                  - the one and only separator
    td[4]  <code>RHS</code>             - a, br, sup/small and text only
    td[5]  <i>/* <a href="#anchor">..</a> */</i>, or empty
  Further notes for the same production are extra <tr> in the SAME
  <tbody> with four empty tds; every tbody carries exactly one
  production, which is why collecting notes tbody-wide is safe.

  THE NBSP TRAP. The production number is "[N]" followed by NO-BREAK
  SPACE, U+00A0. normalize-space() does not touch U+00A0 - it collapses
  only #x20/#x9/#xD/#xA - so `normalize-space(td[1])` is "[44]&#xA0;.."
  and a `^\[(\d+)\]$` match against it fails on all 239 rows. Hence the
  translate() below. Recorded because the failure is silent and total.

  USAGE — tools/xquery-grammar.sh, which runs TWO stages from TRACKED
  sources. Do not point this stylesheet at specs/*.xhtml directly:
  .gitignore ignores those, they are build outputs, and an extraction
  that reads one works on the machine that built it and nowhere else.

    specs/xquery-rec31.xml
      | specs/to-semantic-xhtml.xsl    raises div soup to HTML5 sectioning
      v
    (intermediate)
      | tools/xquery-grammar.xsl       this file
      v
    src/xquery/grammar-31.xml

  THE FIRST STAGE IS LOAD-BEARING, not cosmetic. In the raw W3C source
  1281 of 1522 ids are empty <a id=""/> markers that do not contain what
  they name; the semantic transform raises 235 of them to
  <section id="…">. Those are precisely the anchors this stylesheet can
  address with a plain //*[@id=$a] — every other anchor class below needs
  a shape-specific selector for exactly that reason.
-->
<xsl:stylesheet version="3.0"
                xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
                xmlns:h="http://www.w3.org/1999/xhtml"
                xmlns:g="urn:cl-xml-vocabularies:grammar"
                exclude-result-prefixes="h g">

  <xsl:output method="xml" indent="yes" encoding="UTF-8"/>

  <!-- The canonical rows: a production is DEFINED where its id is, and
       an id is unique, so this selects each production exactly once
       even though scrap tables repeat productions 563 times over. -->
  <!-- THE ONE PARAMETERIZATION (internal record of 2026-10-28 S2, 2026-10-28): the same
       extraction reads the XPath 3.1 REC, whose scrap rows have the same
       shape and whose production ids differ only by this prefix. The
       defaults are the XQuery 3.1 REC's, so tools/xquery-grammar.sh
       without arguments writes grammar-31.xml byte for byte as before. -->
  <xsl:param name="prefix" select="'prod-xquery31-'"/>
  <xsl:param name="spec" select="'XQuery 3.1'"/>
  <xsl:param name="source" select="'xquery-rec31.xhtml'"/>
  <xsl:variable name="href-prefix" select="concat('#', $prefix)"/>

  <xsl:variable name="anchors"
                select="//h:td/h:a[starts-with(@id,$prefix)]"/>

  <!-- The document root, held so the for-each over a sequence of plain
       strings below can still reach it: inside such a for-each the
       context item is a string, not a node. -->
  <xsl:variable name="root" select="/"/>

  <xsl:variable name="section-anchors"
                select="('nt-bnf', 'id-grammar', 'EBNFNotation',
                         'extra-grammatical-constraints', 'notes-on-parsing',
                         'terminal-symbols', 'id-terminal-delimitation',
                         'whitespace-rules', 'DefaultWhitespaceHandling',
                         'ExplicitWhitespaceHandling', 'id-reserved-fn-names',
                         'id-precedence-order')"/>

  <!-- Every anchor this artefact annotates, notes and sections alike.
       Used both to emit prose and to compute the reference graph, so
       the two cannot drift apart. -->
  <xsl:variable name="annotated-anchors"
                select="(//h:p[@class='prefix']/h:a[starts-with(@id,'parse-note-')]/@id,
                         //h:dt[@class='label']/h:a[@id='ws-explicit'
                                                    or starts-with(@id,'parse-note-')]/@id,
                         $section-anchors,
                         'delimiting-token', 'non-delimiting-token')"/>

  <xsl:template match="/">
    <grammar spec="{$spec}"
             source="{$source}"
             id-prefix="{$prefix}"
             productions="{count($anchors)}">
      <xsl:for-each select="$anchors">
        <xsl:apply-templates select="." mode="production"/>
      </xsl:for-each>

      <!-- THE AUDIT SURFACE. The seven named grammar notes are the
           whole non-context-free content of XQuery 3.1: everything a
           generated recogniser cannot get right by following the
           productions alone. Emitted as a catalogue, in order of first
           appearance, with the number of productions each governs, so
           that the count of hand-written note implementations is
           checked against the SPEC's list and not against a list
           someone typed. -->
      <notes>
        <xsl:for-each-group select="$anchors/../../../h:tr/h:td[5]//h:a[starts-with(@href,'#')]"
                            group-by="substring-after(@href,'#')">
          <note anchor="{current-grouping-key()}"
                label="{normalize-space(.)}"
                governs="{count(current-group())}"/>
        </xsl:for-each-group>
      </notes>

      <!-- THE PROSE, COPIED. David's constraint on this pipeline: the
           decisions that come from prose must be readable next to the
           prose they come from. The seven note implementations inline
           their spec text VERBATIM, and a guard compares each inlined
           string against these blocks - so the quote beside the code is
           provably the specification's sentence and not a paraphrase
           that drifted. Two container shapes, both in the REC:
             p[@class='prefix']/a  ->  the enclosing div.constraint
             dt[@class='label']/a  ->  the dd that follows the dt
           A.2.4.1 is carried too though it is not a named note: it is
           the rule ws:explicit switches OFF, so the ws:explicit
           decision cannot be read without it. -->
      <prose>
        <xsl:for-each select="//h:p[@class='prefix']/h:a[starts-with(@id,'parse-note-')]">
          <block anchor="{@id}" label="{normalize-space(..)}" container="div.constraint">
            <xsl:for-each select="ancestor::h:div[@class='constraint'][1]
                                  //h:p[not(@class='prefix')]">
              <p><xsl:value-of select="normalize-space(.)"/></p>
            </xsl:for-each>
            <xsl:call-template name="outbound">
              <xsl:with-param name="links"
                              select="ancestor::h:div[@class='constraint'][1]
                                      //h:a[starts-with(@href,'#')]"/>
            </xsl:call-template>
          </block>
        </xsl:for-each>
        <xsl:for-each select="//h:dt[@class='label']/h:a[@id='ws-explicit'
                                                        or starts-with(@id,'parse-note-')]">
          <block anchor="{@id}" label="{normalize-space(..)}" container="dl.dd">
            <xsl:for-each select="../following-sibling::h:dd[1]//h:p">
              <p><xsl:value-of select="normalize-space(.)"/></p>
            </xsl:for-each>
            <xsl:call-template name="outbound">
              <xsl:with-param name="links"
                              select="../following-sibling::h:dd[1]
                                      //h:a[starts-with(@href,'#')]"/>
            </xsl:call-template>
          </block>
        </xsl:for-each>
        <!-- Appendix A's own sections. The seven notes are not the only
             places the REC speaks about parsing: A.1.1 defines what the
             metasyntax MEANS (including that `A | B matches A or B but
             not both'), and A.2.2 states the terminal-separation rule
             outright. Carried so that a finding about the notation has
             the REC's own text to sit beside — which is the whole point
             of annotating a specification rather than merely reading
             it. `ancestor::h:section[1]' keeps each block to its OWN
             paragraphs: A.2.4 contains A.2.4.1 and A.2.4.2, and without
             the guard the parent swallows both children. -->
        <xsl:for-each select="$section-anchors">
          <xsl:variable name="id" select="."/>
          <xsl:for-each select="$root//h:section[@id=$id]">
            <block anchor="{$id}" label="{normalize-space(h:h2|h:h3|h:h4|h:h5)}"
                   container="section" named-note="no">
              <!-- dt AND p, in document order. A.1.1 defines the
                   metasyntax as a definition list — <dt>A | B</dt>
                   <dd><p>matches A or B but not both.</p></dd> — so
                   taking only the paragraphs drops the very operator
                   each sentence is about, and leaves prose that cannot
                   be quoted against. Joined in order, the pair reads
                   back as the sentence the REC intends. -->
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
      </prose>

      <!-- A.2.2's two terminal classes, COPIED. The REC states the
           separation rule over these lists — "One or more symbol
           separators are required between two consecutive terminal
           symbols T and U … when … T and U are both non-delimiting
           terminal symbols" — so an implementation that does not have
           the lists is guessing at a rule the specification states
           exactly. Nonterminal members arrive as markup; the quoted
           ones are text and are tokenized in the Lisp stage, along with
           the four written as English words ((comma), (dot), (colon),
           (semi-colon)) because the surrounding prose punctuation would
           otherwise be ambiguous. -->
      <xsl:for-each select="('delimiting-token', 'non-delimiting-token')">
        <xsl:variable name="id" select="."/>
        <terminals kind="{substring-before($id,'-token')}" anchor="{$id}">
          <xsl:for-each select="$root//h:a[@id=$id]/parent::h:p/node()">
            <xsl:choose>
              <xsl:when test="self::h:a[starts-with(@href,$href-prefix)]">
                <nt name="{substring-after(@href,$href-prefix)}"/>
              </xsl:when>
              <xsl:when test="self::h:a or self::h:b"/>
              <xsl:otherwise><t><xsl:value-of select="."/></t></xsl:otherwise>
            </xsl:choose>
          </xsl:for-each>
        </terminals>
      </xsl:for-each>

      <!-- THE ANCHOR GRAPH — the cross-references the REC's prose carries
           as MARKUP, which is not the same thing as the reference graph
           inside the scrap tables and was very nearly missed for that
           reason.

           A.2.2 links to #ws-explicit and to #parse-note-xml-version on
           the sentences that state their rules; A.2.1 links to
           #parse-note-xml-version six times. Extracting prose as
           normalize-space() text throws all of that away, so the
           question "which sections discuss this note" — whose answer is
           a READING LIST — becomes unanswerable from the artefact
           although the document answers it perfectly well.

           So: for every anchor this artefact annotates, the sections
           that reference it, with counts, grouped. Inbound rather than
           outbound because inbound is the direction that is useful:
           starting from a grammar note, it names what to read. -->
      <anchor-graph>
        <xsl:for-each select="distinct-values($annotated-anchors)">
          <xsl:variable name="id" select="."/>
          <xsl:variable name="links" select="$root//h:a[@href = concat('#', $id)]"/>
          <xsl:variable name="home"
                        select="($root//*[@id = $id]/ancestor-or-self::h:section[1]/@id,
                                 'unsectioned')[1]"/>
          <anchor id="{$id}" section="{$home}" inbound="{count($links)}">
            <xsl:for-each-group select="$links"
                                group-by="string((ancestor::h:section[1]/@id, 'unsectioned')[1])">
              <xsl:sort select="count(current-group())" order="descending"/>
              <xsl:sort select="current-grouping-key()"/>
              <referenced-by section="{current-grouping-key()}"
                             count="{count(current-group())}"/>
            </xsl:for-each-group>
          </anchor>
        </xsl:for-each>
      </anchor-graph>

      <!-- A.3, the list the xgc:reserved-function-names note points at.
           Copied, not transcribed: a hand-typed keyword list is a
           second source of truth that drifts silently. -->
      <reserved-function-names anchor="id-reserved-fn-names">
        <xsl:for-each select="//h:section[@id='id-reserved-fn-names']//h:li//h:code">
          <name><xsl:value-of select="normalize-space(.)"/></name>
        </xsl:for-each>
      </reserved-function-names>
    </grammar>
  </xsl:template>

  <xsl:template match="h:a" mode="production">
    <xsl:variable name="row"  select="../.."/>
    <xsl:variable name="name" select="substring-after(@id,$prefix)"/>
    <production n="{replace(normalize-space(translate(string(..),'&#xA0;',' ')),
                            '^\[(\d+)\]$','$1')}"
                name="{$name}"
                id="{@id}">
      <!-- The LHS cell is emitted even though it always equals $name:
           stage two asserts the equality, and an assertion needs both
           sides present in the artefact it checks. -->
      <lhs><xsl:value-of select="normalize-space($row/h:td[2])"/></lhs>
      <sep><xsl:value-of select="normalize-space($row/h:td[3])"/></sep>
      <rhs>
        <xsl:apply-templates select="$row/h:td[4]/h:code/node()" mode="rhs"/>
      </rhs>
      <!-- Notes come from every row in this tbody, in document order:
           the production's own row plus any note-only rows after it. -->
      <xsl:for-each select="$row/../h:tr/h:td[5]//h:a[starts-with(@href,'#')]">
        <note anchor="{substring-after(@href,'#')}"
              label="{normalize-space(.)}"/>
      </xsl:for-each>
    </production>
  </xsl:template>

  <!-- OUTBOUND edges: what this block's prose points at. The other
       half of the anchor graph, and the half that was missing for a
       day: `normalize-space()' keeps every word of a paragraph and
       discards every link in it, so the prose still reads perfectly
       while the document's own account of which parts bear on which is
       gone. Emitted as a sibling of the paragraphs rather than inline,
       so the <p> text stays byte-identical and the quote checks that
       run against it are untouched. -->
  <xsl:template name="outbound">
    <xsl:param name="links"/>
    <xsl:if test="$links">
      <references>
        <xsl:for-each-group select="$links" group-by="substring-after(@href,'#')">
          <xsl:sort select="count(current-group())" order="descending"/>
          <xsl:sort select="current-grouping-key()"/>
          <ref target="{current-grouping-key()}" count="{count(current-group())}"
               annotated="{if (current-grouping-key() = $annotated-anchors) then 'yes' else 'no'}"/>
        </xsl:for-each-group>
      </references>
    </xsl:if>
  </xsl:template>

  <!-- ── RHS: a structural copy, nothing interpreted ────────────── -->

  <!-- A nonterminal reference. -->
  <!-- A pattern cannot name a stylesheet parameter in every processor
       this stylesheet must run on, so the prefix is tested in the body. -->
  <xsl:template match="h:a[starts-with(@href,'#')]" mode="rhs">
    <xsl:choose>
      <xsl:when test="starts-with(@href,$href-prefix)">
        <nt name="{substring-after(@href,$href-prefix)}"/>
      </xsl:when>
      <xsl:otherwise>
        <unhandled element="{name()}"><xsl:value-of select="."/></unhandled>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>

  <!-- A production imported from XML 1.0 or XML Names. Exactly six of
       these exist (Char, S, PITarget, CharRef, QName, NCName) and each
       carries the xgc:xml-version note. They are the whole of what
       this grammar does not define for itself. -->
  <xsl:template match="h:a[contains(@href,'/TR/REC-xml')]" mode="rhs">
    <xml-nt name="{substring-after(@href,'#NT-')}" href="{@href}"/>
  </xsl:template>

  <!-- A line break inside a scrap separates alternatives; it is
       whitespace, and the "|" that follows it is text. -->
  <xsl:template match="h:br" mode="rhs">
    <br/>
  </xsl:template>

  <!-- The "XML" superscript that decorates an imported production.
       Presentation; the <xml-nt> above already carries the fact. -->
  <xsl:template match="h:sup" mode="rhs"/>

  <xsl:template match="text()" mode="rhs">
    <t><xsl:value-of select="."/></t>
  </xsl:template>

  <!-- Anything else in an RHS is a shape this stylesheet has not been
       shown. Emit it loudly rather than dropping it: a silent drop is
       how an extractor lies about coverage. -->
  <xsl:template match="*" mode="rhs" priority="-1">
    <unhandled element="{name()}"><xsl:value-of select="."/></unhandled>
  </xsl:template>

</xsl:stylesheet>
