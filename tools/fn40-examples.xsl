<?xml version="1.0" encoding="UTF-8"?>
<!--
  tools/fn40-examples.xsl — the worked examples F&O 4.0 gives for its
  functions, extracted VERBATIM into one tracked artefact
  (test/fn40-examples.xml), so that a pin on a 4.0 function asserts what
  the DRAFT prints and not what somebody typed from it.

  Input: specs/functions-and-operators-40.xml as tracked (XHTML, the QT4
  CG Editor's Draft named in its {xml-fix} header). Output: one
  <function> per function section that has an Examples block, holding
  one <example> per row, with the <expression> and the <result> as the
  string values of the row's two <pre> elements. Nothing is interpreted:
  no whitespace is normalised and no syntax is rewritten. A Result cell
  that holds prose and no <pre> (`Raises error FOJS0010.') gives an empty
  <result> carrying that prose, space-normalised, as @prose.

  The draft lays an example out in one of two ways, and both are read:
    A. a row <tr class="testdiv"> whose <th> says `Expression:', followed
       by a row whose <th> says `Result:' (the long form);
    B. a table headed `Expression | Result' whose body rows hold two
       <td>, each with a <pre> (the short form);
    C. rows of one <td> spanning both columns, cut into examples by
       TITLE rows — a row whose one cell is a paragraph of nothing but
       an <em> (fn:generate's, the draft of 28 October 2026: `Generating
       the Fibonnaci sequence'). A TITLE row opens an example that runs
       to the next TITLE row or the block's end. Its expression is the
       first <pre> of the example that calls the section's function (its
       local name followed by `('), so a <pre> that writes a value the
       call reads (the automaton's $fsa) is not taken for it; its result
       is the next <pre> of the example after the expression, else the
       first row after it with no <pre>, carried as @prose like a prose
       Result cell; the <example> carries the title as @title. An example
       with no <pre> that calls the function is counted, not guessed at.
  A row that is neither (prose between examples, an `Error:' row) is
  counted, not guessed at: @rows is every body row the block has and
  @examples how many became an <example>, so a redrawn draft moves a
  number here before it moves a pin.

  A function section is the nearest <div> around the heading that
  carries <a id="func-…"/>; its name is the heading's link text.

  The output opens with a <notice>: the document's title, its copyright
  paragraph and that paragraph's links, extracted like everything else,
  because an excerpt of a W3C document carries the document's notice.
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" version="3.0"
                xmlns:h="http://www.w3.org/1999/xhtml"
                exclude-result-prefixes="h">
  <xsl:output method="xml" indent="yes"/>

  <!-- names: a space-separated list of anchors without the func- prefix
       ("graphemes char characters"), as afl-f4's stylesheet of this name
       took, kept here as a FILTER over the same output: empty, the
       default and what test/fn40-examples.xml is made with, is every
       function. -->
  <xsl:param name="names" select="''"/>

  <xsl:template match="/">
    <fn40-examples source="specs/functions-and-operators-40.xml">
      <!-- The notice travels with the copy: the document's own title and
           copyright paragraph, as it prints them, and the links that
           paragraph makes (the W3C document-use rules among them). The
           examples below are excerpts of that document, unmodified. -->
      <notice title="{normalize-space(/h:html/h:head/h:title)}"
              original="https://qt4cg.org/specifications/xpath-functions-40/Overview.html">
        <copyright><xsl:value-of select="normalize-space((//h:p[@class = 'copyright'])[1])"/></copyright>
        <xsl:for-each select="(//h:p[@class = 'copyright'])[1]//h:a/@href">
          <link href="{.}"/>
        </xsl:for-each>
        <status>An Editor's Draft of the QT4 Community Group, not a W3C Recommendation; see the header of the tracked source for the retrieval and its SHA-256.</status>
      </notice>
      <xsl:for-each select="//h:a[starts-with(@id, 'func-')][parent::h:h2 or parent::h:h3 or parent::h:h4 or parent::h:h5][$names = '' or substring-after(@id, 'func-') = tokenize($names, '\s+')]">
        <xsl:variable name="section" select="ancestor::h:div[1]"/>
        <xsl:variable name="block" select="$section/h:dl/h:dt[@class = 'label'][normalize-space() = 'Examples']/following-sibling::h:dd[1]"/>
        <xsl:if test="$block">
          <xsl:variable name="rows" select="$block//h:tbody/h:tr"/>
          <xsl:variable name="long" select="$rows[normalize-space(h:th[1]) = 'Expression:'][following-sibling::h:tr[1][normalize-space(h:th[1]) = 'Result:']]"/>
          <xsl:variable name="short" select="$rows[not(h:th)][count(h:td) = 2][h:td[1]//h:pre][h:td[2]//h:pre]"/>
          <!-- C: the TITLE rows, and of them those whose example has a
               <pre> that calls the function -->
          <xsl:variable name="call" select="substring-after(normalize-space(following-sibling::h:a[1]), ':') || '('"/>
          <xsl:variable name="titles" select="$rows[not(h:th)][count(h:td) = 1][not(.//h:pre)][count(h:td/*) = 1][h:td/h:p/h:em][normalize-space(string-join(h:td/h:p)) = normalize-space(string-join(h:td/h:p/h:em))]"/>
          <xsl:variable name="titled" select="$titles[let $next := (following-sibling::h:tr intersect $titles)[1] return (following-sibling::h:tr except ($next, $next/following-sibling::h:tr))//h:pre[contains(., $call)]]"/>
          <function anchor="{@id}" name="{normalize-space(following-sibling::h:a[1])}"
                    rows="{count($rows)}" examples="{count($long) + count($short) + count($titled)}">
            <xsl:for-each select="$long | $short | $titled">
              <example>
                <xsl:choose>
                  <xsl:when test=". intersect $titled">
                    <xsl:variable name="next" select="(following-sibling::h:tr intersect $titles)[1]"/>
                    <xsl:variable name="span" select="following-sibling::h:tr except ($next, $next/following-sibling::h:tr)"/>
                    <xsl:variable name="call-row" select="$span[.//h:pre[contains(., $call)]][1]"/>
                    <xsl:variable name="after" select="$call-row/following-sibling::h:tr intersect $span"/>
                    <xsl:attribute name="title" select="normalize-space(.)"/>
                    <expression><xsl:value-of select="($call-row//h:pre[contains(., $call)])[1]"/></expression>
                    <result>
                      <xsl:if test="not($after//h:pre)">
                        <xsl:attribute name="prose" select="normalize-space($after[not(.//h:pre)][1])"/>
                      </xsl:if>
                      <xsl:value-of select="($after//h:pre)[1]"/>
                    </result>
                  </xsl:when>
                  <xsl:when test="h:th">
                    <expression><xsl:value-of select="(h:td//h:pre)[1]"/></expression>
                    <result>
                      <xsl:variable name="cell" select="following-sibling::h:tr[1]/h:td"/>
                      <!-- a Result cell with no <pre> says its result in
                           prose (`Raises error FOJS0010.'): the prose is
                           carried as @prose, uninterpreted -->
                      <xsl:if test="not($cell//h:pre)">
                        <xsl:attribute name="prose" select="normalize-space($cell)"/>
                      </xsl:if>
                      <xsl:value-of select="($cell//h:pre)[1]"/>
                    </result>
                  </xsl:when>
                  <xsl:otherwise>
                    <expression><xsl:value-of select="(h:td[1]//h:pre)[1]"/></expression>
                    <result><xsl:value-of select="(h:td[2]//h:pre)[1]"/></result>
                  </xsl:otherwise>
                </xsl:choose>
              </example>
            </xsl:for-each>
          </function>
        </xsl:if>
      </xsl:for-each>
    </fn40-examples>
  </xsl:template>
</xsl:stylesheet>
