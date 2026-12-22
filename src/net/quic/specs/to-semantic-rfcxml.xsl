<?xml version="1.0" encoding="UTF-8"?>
<!-- specs/to-semantic-rfcxml.xsl — an RFC published as RFC XML (RFC 7991's
     vocabulary, version 3) raised to its semantic form: what the tests read
     and what a reader can check against the RFC, kept beside it in
     specs/semantic/ (selvedge-quic's test/semantic.lisp writes it, and Q1
     checks that it is current and accounts for every figure).

     THE FORM
       rfc         number, title; the source's file and SHA-256, this
                   stylesheet's SHA-256 (parameters), so the form says what
                   it was made from
       section     number ("17.2", "a.2", "appendix.a"), title, source (an
                   XPointer to the section in the source); its paragraphs,
                   lists and figures in order, its subsections nested
       p           a paragraph's text, a cross-reference as the RFC renders
                   it (its own words, else its derivedContent: "Section
                   5.4", "[CHACHA]")
       block       a list or definition list, its text; any figure in it
                   follows it
       table       n (its number in the RFC), anchor, title, source (an
                   XPointer to it); its head, then a row for each row of
                   its body, each a cell for each cell, its text as a
                   paragraph's (a cross-reference as rendered)
       figure      n (its place among the section's figures), source (an
                   XPointer to it), and kind:
         octets      a figure that is only hex: hex, unwrapped
         statements  a figure of "name = ... = value" lines: each a
                     statement, its name, its derivation (what lies between
                     the first and last "="), its value, and hex when the
                     value is hex (0x or not), unwrapped
         struct      a figure in RFC 9000's notation for packets and frames
                     (§1.3), "Name { Field (width), ... }": its name, and a
                     field for each field, in order: its name, its width
                     as written (i a variable-length integer, 8 bits,
                     0..160, ..), optional when bracketed, repeated when
                     followed by ..., and its value when one is fixed;
                     the figure's text kept too
         other       anything else, its text kept as it is
     Canonical before it is read: a figure's line that begins with white
     space goes on the line before it (a figure wraps a long value, or a
     long name's derivation, over lines), and white space is normalised. So
     line-wrapping, which RFC XML keeps (artwork is preformatted), is never
     read as meaning. Nothing is dropped: a figure lifted into neither octets
     nor statements is kept whole. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xf="urn:selvedge-quic:semantic"
    exclude-result-prefixes="#all">

  <xsl:output method="xml" encoding="UTF-8" indent="yes"/>

  <xsl:param name="source" as="xs:string" select="''"/>
  <xsl:param name="source-sha256" as="xs:string" select="''"/>
  <xsl:param name="stylesheet-sha256" as="xs:string" select="''"/>

  <xsl:template match="/rfc">
    <rfc number="{@number}" title="{normalize-space(front/title)}"
         source="{$source}" source-sha256="{$source-sha256}"
         stylesheet="to-semantic-rfcxml.xsl" stylesheet-sha256="{$stylesheet-sha256}">
      <!-- every outermost section, wherever it is: the front matter's too
           (its status and copyright in boilerplate, its contents in toc:
           "boilerplate.1", "toc.1"), so every section is accounted for -->
      <xsl:apply-templates select="//section[not(ancestor::section)]"/>
    </rfc>
  </xsl:template>

  <xsl:template match="section[starts-with(@pn, 'section-')]">
    <section number="{substring-after(@pn, 'section-')}" title="{normalize-space(name)}"
             source="xpointer(//section[@pn='{@pn}'])">
      <xsl:apply-templates select="* except name"/>
    </section>
  </xsl:template>

  <!-- a section without a number (none in these RFCs) still keeps its content -->
  <xsl:template match="section">
    <section title="{normalize-space(name)}">
      <xsl:apply-templates select="* except name"/>
    </section>
  </xsl:template>

  <xsl:template match="t">
    <p><xsl:value-of select="normalize-space(string-join(.//(text()[not(ancestor::xref)] | xref) ! xf:text(.), ''))"/></p>
  </xsl:template>

  <xsl:template match="table">
    <table n="{substring-after(@pn, 'table-')}" anchor="{@anchor}" title="{normalize-space(name)}"
           source="xpointer(//table[@pn='{@pn}'])">
      <xsl:for-each select="thead/tr">
        <head><xsl:apply-templates select="th | td" mode="cell"/></head>
      </xsl:for-each>
      <xsl:for-each select="tbody/tr | tr">
        <row><xsl:apply-templates select="th | td" mode="cell"/></row>
      </xsl:for-each>
    </table>
  </xsl:template>

  <xsl:template match="th | td" mode="cell">
    <cell><xsl:value-of select="normalize-space(string-join(.//(text()[not(ancestor::xref)] | xref) ! xf:text(.), ''))"/></cell>
  </xsl:template>

  <!-- a list's text; a figure in it (RFC 9110's examples, one to an item)
       follows it as a figure, not as text -->
  <xsl:template match="ul | ol | dl | blockquote | aside">
    <block kind="{local-name()}">
      <xsl:value-of select="normalize-space(string-join(.//(text()[not(ancestor::xref or ancestor::artwork or ancestor::sourcecode)] | xref) ! xf:text(.), ' '))"/>
    </block>
    <xsl:apply-templates select=".//(artwork | sourcecode)"/>
  </xsl:template>

  <!-- a figure element wraps its artwork: the artwork is the figure; an
       artset, one figure drawn more than one way (RFC 9113's stream
       states, as SVG and as ASCII art), is each of its drawings -->
  <xsl:template match="figure | artset">
    <xsl:apply-templates select="* except name"/>
  </xsl:template>

  <xsl:template match="artwork | sourcecode">
    <xsl:variable name="section" select="ancestor::section[1]"/>
    <xsl:variable name="n" select="count(preceding::*[self::artwork or self::sourcecode][ancestor::section[1] is $section]) + 1"/>
    <xsl:variable name="joined" select="replace(string(.), '\n[ \t]+', ' ')"/>
    <xsl:variable name="lines" select="tokenize($joined, '\n')[normalize-space()]"/>
    <xsl:variable name="field" select="'^(\[?)(.+?) \(([^)]*)\)( = ([^\]]*?))?(\]?)( \.\.\.)?$'"/>
    <xsl:variable name="pointer" select="concat('xpointer((//section[@pn=''', $section/@pn, ''']//(artwork|sourcecode))[', $n, '])')"/>
    <xsl:choose>
      <xsl:when test="matches(normalize-space(.), '^[0-9a-f ]+$')">
        <figure n="{$n}" kind="octets" source="{$pointer}" hex="{replace(normalize-space(.), ' ', '')}"/>
      </xsl:when>
      <!-- the notation, not code that also has braces (RFC 9002's C):
           every field has its width in parentheses -->
      <!-- one structure, or several drawn together (RFC 9113's SETTINGS
           Frame and its Setting): the first the figure's, each other a
           struct in it -->
      <xsl:when test="matches(normalize-space($joined), '^([A-Za-z0-9 ./_-]+ \{[^{}]*\} ?)+$')
                      and (every $s in xf:structs(normalize-space($joined)),
                                 $f in tokenize(replace($s, '^[^{]*\{|\}$', ''), ',')[normalize-space()]
                           satisfies matches(normalize-space($f), $field))">
        <xsl:variable name="structs" select="xf:structs(normalize-space($joined))"/>
        <figure n="{$n}" kind="struct" source="{$pointer}">
          <xsl:attribute name="name" select="replace($structs[1], ' \{.*$', '')"/>
          <xsl:sequence select="xf:fields($structs[1], $field)"/>
          <xsl:for-each select="subsequence($structs, 2)">
            <struct name="{replace(., ' \{.*$', '')}"><xsl:sequence select="xf:fields(., $field)"/></struct>
          </xsl:for-each>
          <text><xsl:value-of select="."/></text>
        </figure>
      </xsl:when>
      <xsl:when test="exists($lines) and (every $line in $lines satisfies contains($line, '='))">
        <figure n="{$n}" kind="statements" source="{$pointer}">
          <xsl:for-each select="$lines">
            <xsl:variable name="parts" select="tokenize(., '=')"/>
            <xsl:variable name="value" select="normalize-space($parts[last()])"/>
            <statement name="{replace(normalize-space($parts[1]), '\s*\^$', '')}" value="{$value}">
              <xsl:if test="count($parts) gt 2">
                <xsl:attribute name="derivation" select="normalize-space(string-join($parts[position() gt 1 and position() lt last()], '='))"/>
              </xsl:if>
              <xsl:if test="matches($value, '^(0x)?[0-9a-f ]+$') and string-length(replace($value, '0x| ', '')) mod 2 = 0">
                <xsl:attribute name="hex" select="replace($value, '0x| ', '')"/>
              </xsl:if>
            </statement>
          </xsl:for-each>
        </figure>
      </xsl:when>
      <xsl:otherwise>
        <figure n="{$n}" kind="other" source="{$pointer}">
          <xsl:value-of select="."/>
        </figure>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>

  <!-- anything else in a section (a note, a comment) keeps its text -->
  <xsl:template match="*" priority="-1">
    <block kind="{local-name()}">
      <xsl:value-of select="normalize-space(string-join(.//(text()[not(ancestor::xref)] | xref) ! xf:text(.), ' '))"/>
    </block>
  </xsl:template>

  <!-- The structures a figure in RFC 9000's notation draws, each "Name {
       ... }". -->
  <xsl:function name="xf:structs" as="xs:string*">
    <xsl:param name="whole" as="xs:string"/>
    <xsl:sequence select="tokenize(replace($whole, '\}\s*', '}&#10;'), '&#10;')[normalize-space()] ! normalize-space()"/>
  </xsl:function>

  <!-- A structure's fields, in order: name, width as written, optional when
       bracketed, repeated when followed by ..., its value when fixed. -->
  <xsl:function name="xf:fields" as="element()*">
    <xsl:param name="struct" as="xs:string"/>
    <xsl:param name="field" as="xs:string"/>
    <xsl:for-each select="tokenize(replace($struct, '^[^{]*\{|\}$', ''), ',')[normalize-space()] ! normalize-space()">
      <field name="{replace(., $field, '$2')}" width="{replace(., $field, '$3')}">
        <xsl:if test="starts-with(., '[')"><xsl:attribute name="optional" select="'true'"/></xsl:if>
        <xsl:if test="ends-with(., ' ...')"><xsl:attribute name="repeated" select="'true'"/></xsl:if>
        <xsl:if test="matches(., ' = ')"><xsl:attribute name="value" select="replace(., $field, '$5')"/></xsl:if>
      </field>
    </xsl:for-each>
  </xsl:function>

  <!-- A text node as it is; a cross-reference as the RFC renders it: its own
       words where it has them ("connection error", linked to Section
       5.4.1), else what it derives. -->
  <xsl:function name="xf:text" as="xs:string">
    <xsl:param name="node" as="node()"/>
    <!-- a reference reads in brackets, as the RFC renders it: [CHACHA] -->
    <xsl:variable name="rendered" select="string(($node/@derivedContent[normalize-space()], $node/@target)[1])"/>
    <!-- a section of another document, as its sectionFormat says: bare the
         number alone ("Section 5.8 of [QUIC-TLS]" written around it),
         else with the reference ([QUIC-TLS], Section 5.8) -->
    <!-- a superscript keeps its caret: 2<sup>16</sup>-1 is 2^16-1, not 2 16 -1 -->
    <xsl:sequence select="if (not($node instance of element())) then
                            (if ($node/parent::sup) then concat('^', string($node)) else string($node))
                          else if ($node/@section) then
                            (let $s := string($node/@section), $r := concat('[', $rendered, ']'),
                                 $format := string($node/@sectionFormat) return
                             if ($format eq 'bare') then $s
                             else if ($format eq 'comma') then concat($r, ', Section ', $s)
                             else if ($format eq 'parens') then concat($r, ' (Section ', $s, ')')
                             else concat('Section ', $s, ' of ', $r))
                          else if (normalize-space($node) ne '') then string($node)
                          else if (exists(root($node)//reference[@anchor = $node/@target])) then concat('[', $rendered, ']')
                          else $rendered"/>
  </xsl:function>

</xsl:stylesheet>
