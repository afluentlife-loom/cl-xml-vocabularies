<?xml version="1.0" encoding="UTF-8"?>
<!--
  tools/xquery-grammar-40.xsl — the XQuery 4.0 EBNF, lifted out of the
  QT4CG Editor's Draft's own markup (specs/xquery-40.xml; the draft's
  date is read from it, the root's @draft). The sibling of tools/xquery-grammar.xsl, which
  does the same for the XQuery 3.1 REC; read that file's header for why
  the reader's grammar is extracted rather than typed.

  WHY A SIBLING AND NOT A PARAMETER (2026-10-11). The draft's scrap
  rows are a different SHAPE from the REC's, measured against the
  draft rather than assumed (all 299 canonical rows):
    td[1]  <a id="prod-xquery40-NAME"/> then <code>NAME</code>
           (no production number: the draft's appendix A.1 is
           alphabetical and unnumbered, then the terminals)
    td[2]  "::="
    td[3]  <code>RHS</code>             - a, sup/small and text only
  A production's notes are the following rows of the same table whose
  first two cells are empty and whose third is td.prodComment, up to
  the next row that defines a production.

  WHAT IT EMITS: the productions, A.4's reserved function names, the
  keyword list of A.1.2's unreserved-name constraint, and A.3.2's two
  terminal classes (internal record of 2026-11-18: the reader delimits a 4.0 keyword by the
  4.0 list, NON-DELIMITING-LITERAL-P).
  The note prose and the anchor graph are the 3.1 artefact's
  (src/xquery/grammar-31.xml); the 4.0 grammar is read as a DELTA over
  the 3.1 reader (src/xquery/grammar-40.lisp), and those two are not
  consulted per generation.

  THE NUMBER. @n is the row's ordinal among the canonical rows, in the
  draft's order. It is NOT a production number the draft assigns - the
  draft assigns none - and is carried only so the two artefacts have
  one schema.

  USAGE — tools/xquery-grammar.sh xquery-40 (two stages from the
  TRACKED specs/xquery-40.xml; see that script).

  THE XPATH 4.0 DRAFT (internal record of 2026-10-28 S5, 2026-10-28). Its appendix A.1 has the
  same shape, with its own ids (prod-xpath40-, doc-xpath40-); so the
  production-id prefix, the spec label and the source are parameters,
  defaults the XQuery draft's, as tools/xquery-grammar.xsl's are for the
  3.1 RECs (internal record of 2026-10-28 S2). The documenting-scrap prefix is the canonical
  one with doc- for prod-. tools/xquery-grammar.sh xpath-40 passes them.
  The prefix tests are in template bodies, not match patterns: a pattern
  naming a parameter is not portable.
-->
<xsl:stylesheet version="3.0"
                xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
                xmlns:h="http://www.w3.org/1999/xhtml"
                exclude-result-prefixes="h">

  <xsl:output method="xml" indent="yes" encoding="UTF-8"/>

  <xsl:param name="prefix" select="'prod-xquery40-'"/>
  <xsl:param name="spec" select="'XQuery 4.0'"/>
  <xsl:param name="source" select="'xquery-40.xhtml'"/>
  <xsl:variable name="doc-prefix" select="concat('doc-', substring-after($prefix, 'prod-'))"/>

  <xsl:variable name="root" select="/"/>

  <xsl:variable name="anchors"
                select="//h:td/h:a[starts-with(@id,$prefix)]"/>

  <!-- The draft's date, as the draft states it: the heading its
       `w3c-doctype' anchor marks, `W3C Editor's Draft 13 October 2026'
       (internal record of 2026-10-29 S0, 2026-10-29), its no-break spaces read as spaces.
       GENERATE-40 writes it into the generated file's header, which
       named a typed date until then, and refuses an artefact without
       it. -->
  <xsl:variable name="draft"
                select="normalize-space(translate(substring-after(
                          string((//h:h2[@id='w3c-doctype' or h:a/@id='w3c-doctype'])[1]),
                          'Draft'), '&#xA0;', ' '))"/>

  <xsl:template match="/">
    <grammar spec="{$spec}"
             source="{$source}"
             draft="{$draft}"
             id-prefix="{$prefix}"
             productions="{count($anchors)}">
      <xsl:for-each select="$anchors">
        <xsl:apply-templates select="." mode="production">
          <xsl:with-param name="ordinal" select="position()"/>
        </xsl:apply-templates>
      </xsl:for-each>
      <reserved-function-names anchor="id-reserved-fn-names">
        <!-- A.4 lists the names in two blockquotes, one name per line
             (text nodes between <br/>s); the <code>s in the section's
             change note are NOT the list. -->
        <xsl:for-each select="//h:section[@id='id-reserved-fn-names']
                                /h:blockquote/h:p/text()[normalize-space(.)]">
          <name><xsl:value-of select="normalize-space(.)"/></name>
        </xsl:for-each>
      </reserved-function-names>
      <!-- A.1.2 Constraint: unreserved-name — the literal terminals a
           computed node constructor's plain name must not be, COPIED:
           the constraint's own paragraph of <code>s (the one with no
           text of its own), not a list typed from it. It is the draft's
           whole disambiguation of a map constructor without `map' from
           `element NNN {}' (2026-10-12). -->
      <unreserved-name-keywords anchor="parse-note-unreserved-name">
        <xsl:for-each select="//h:p[@class='prefix'][h:a/@id='parse-note-unreserved-name']
                                /following-sibling::h:p[h:code][not(text()[normalize-space(.)])][1]
                                /h:code">
          <name><xsl:value-of select="normalize-space(.)"/></name>
        </xsl:for-each>
      </unreserved-name-keywords>
      <!-- A.3.2 Terminal Delimitation's two terminal classes, COPIED
           (internal record of 2026-11-18, decision of 2026-11-17). The draft states the separation rule
           over them — "one or more symbol separators are required between
           two consecutive terminal symbols T and U … when … T and U are
           both non-delimiting terminal symbols" — and its lists are not
           the 3.1 REC's: XPath 4.0 adds but, with, otherwise, follows,
           precedes, coerce and twenty more, XQuery 4.0 twenty-eight, so a
           4.0 reader delimiting by the 3.1 list read `$a butwith $b'.
           Unlike the REC's prose list, the draft gives each literal
           terminal its own <code> and each nonterminal a link to its
           production, so both are copied as markup, in the draft's order,
           and nothing is tokenized. -->
      <xsl:for-each select="('delimiting-token', 'non-delimiting-token')">
        <xsl:variable name="id" select="."/>
        <terminals kind="{substring-before($id,'-token')}" anchor="{$id}">
          <xsl:for-each select="$root//h:a[@id=$id]/parent::h:p
                                  /(h:code | h:a[starts-with(@href, concat('#', $prefix))])">
            <xsl:choose>
              <xsl:when test="self::h:code"><lit><xsl:value-of select="."/></lit></xsl:when>
              <xsl:otherwise><nt name="{substring-after(@href, concat('#', $prefix))}"/></xsl:otherwise>
            </xsl:choose>
          </xsl:for-each>
        </terminals>
      </xsl:for-each>
    </grammar>
  </xsl:template>

  <xsl:template match="h:a" mode="production">
    <xsl:param name="ordinal"/>
    <xsl:variable name="row"  select="../.."/>
    <xsl:variable name="name" select="substring-after(@id,$prefix)"/>
    <!-- The rows after this one, up to the next defining row. -->
    <xsl:variable name="next"
                  select="$row/following-sibling::h:tr[h:td[1]/h:a[starts-with(@id,$prefix)]][1]"/>
    <xsl:variable name="note-rows"
                  select="$row/following-sibling::h:tr[h:td[@class='prodComment']]
                            [not($next) or . &lt;&lt; $next]"/>
    <production n="{$ordinal}" name="{$name}" id="{@id}">
      <lhs><xsl:value-of select="normalize-space($row/h:td[1])"/></lhs>
      <sep><xsl:value-of select="normalize-space($row/h:td[2])"/></sep>
      <rhs>
        <xsl:apply-templates select="$row/h:td[3]/h:code/node()" mode="rhs"/>
      </rhs>
      <xsl:for-each select="$note-rows/h:td[@class='prodComment']//h:a[starts-with(@href,'#')]">
        <note anchor="{substring-after(@href,'#')}"
              label="{normalize-space(.)}"/>
      </xsl:for-each>
    </production>
  </xsl:template>

  <!-- ── RHS: a structural copy, nothing interpreted ────────────── -->

  <xsl:template match="h:a[starts-with(@href,'#prod-') or starts-with(@href,'#doc-')]" mode="rhs">
    <xsl:choose>
      <xsl:when test="starts-with(@href, concat('#', $prefix))">
        <nt name="{substring-after(@href, concat('#', $prefix))}"/>
      </xsl:when>
      <!-- THE SECOND LINK SHAPE. 16 references in the draft's appendix
           (11 of them StringLiteral) point at the production's DOCUMENTING
           scrap, #doc-xquery40-NAME, not at its canonical row. The name is
           the same name; stage two refuses a reference that names no
           production, so a misreading here cannot pass silently. -->
      <xsl:when test="starts-with(@href, concat('#', $doc-prefix))">
        <nt name="{substring-after(@href, concat('#', $doc-prefix))}"/>
      </xsl:when>
      <xsl:otherwise>
        <unhandled element="{name()}"><xsl:value-of select="."/></unhandled>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>

  <xsl:template match="h:a[contains(@href,'/TR/REC-xml')]" mode="rhs">
    <xml-nt name="{substring-after(@href,'#NT-')}" href="{@href}"/>
  </xsl:template>

  <xsl:template match="h:br" mode="rhs">
    <br/>
  </xsl:template>

  <xsl:template match="h:sup" mode="rhs"/>

  <xsl:template match="text()" mode="rhs">
    <t><xsl:value-of select="."/></t>
  </xsl:template>

  <!-- Anything else in an RHS is a shape this stylesheet has not been
       shown: emitted loudly, as the 3.1 stylesheet does. -->
  <xsl:template match="*" mode="rhs" priority="-1">
    <unhandled element="{name()}"><xsl:value-of select="."/></unhandled>
  </xsl:template>

</xsl:stylesheet>
