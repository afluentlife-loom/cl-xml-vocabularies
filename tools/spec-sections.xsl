<?xml version="1.0" encoding="UTF-8"?>
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:ss="urn:x-cl-xml-vocabularies:spec-sections"
    xpath-default-namespace="http://www.w3.org/1999/xhtml"
    exclude-result-prefixes="xs ss"
    version="3.0">

  <!-- tools/spec-sections.xsl — a tracked spec's section table, as Lisp.
       Emits one entry per NUMBERED section: (number anchor title).

       WHY IT EMITS LISP RATHER THAN XML OR TURTLE. The consumer is
       cl-xml-vocabularies/spec-cohesion, which is declared
       `:depends-on ()` and calls no engine function — deliberately, so
       that the tool answering "what does the spec say about this code"
       still loads when the engine does not. It therefore cannot parse
       anything. A generated Lisp source file is the one format a
       zero-dependency system reads for free, and ASDF compiles it like
       any other component.

       WHY DERIVE AT ALL. *SECTION-TITLES* was hand-curated, and of the
       29 entries a tracked document made checkable, **6 were right**.
       Eight anchors were invented — ids that read like the entry's title
       and appear nowhere in the document. A table nothing can check
       accumulates plausible guesses; this one cannot, because nobody
       writes it.

       LETTERED APPENDIX SECTIONS (A.1, F.2) ARE COVERED since internal record of 2026-11-10.
       They were left out while every §-id cited in src/ was numeric
       (1,468 of 1,468, measured); internal record of 2026-11-10 taught the extractor to read
       "XPath 3.1 §B.1", and 66 citations of frozen Recommendations then
       had no row to be judged against.

       RUNS ON THE SEMANTIC DOCUMENT. specs/to-semantic-xhtml.xsl is what
       puts a section's id ON the section; in the raw source it is an
       empty <a id=""/> inside the heading and there is nothing to read
       the number from. -->

  <xsl:output method="text" encoding="UTF-8"/>
  <xsl:param name="spec-key" as="xs:string" select="'sparql-query'"/>

  <xsl:variable name="nl" select="'&#10;'"/>

  <!-- The heading that titles a section, and the number it starts with.

       A heading INSIDE A NESTED SECTION titles that section, not this one
       (internal record of 2026-12-09, decision of 2026-12-09): OWL 2 Profiles' change log is
       <div id="changelog"> round MediaWiki's flat §7, which the semantic
       form nests as section#changelog round section#Appendix:_Change_Log…
       Both had the heading `7 Appendix: Change Log', and the number-to-
       anchor map below refused the document. An id-bearing wrapper whose
       only heading belongs to the section it contains has no heading of
       its own, so it is unnumbered, and §7 is the section the heading
       starts. -->
  <xsl:function name="ss:heading" as="element()?">
    <xsl:param name="s" as="element()"/>
    <xsl:sequence select="($s/descendant::*[matches(local-name(),'^h[1-6]$')]
                                            [ancestor::section[1] is $s])[1]"/>
  </xsl:function>

  <!-- A TRAILING DOT is part of the generator's rendering, not of the
       number. ReSpec writes top-level sections as "1. Introduction" and
       subsections as "2.1 Simple Triples" — MIXED within one document —
       so a bare token match silently drops every top-level section and
       keeps the rest. Measured on RDF 1.1 Turtle and XML Syntax before it
       could ship. Stripping one trailing dot is inert on the ten
       XSL-family documents, whose numbers never carry one. -->
  <xsl:function name="ss:number" as="xs:string?">
    <xsl:param name="s" as="element()"/>
    <xsl:variable name="raw"
        select="substring-before(concat(normalize-space(ss:heading($s)),' '),' ')"/>
    <xsl:variable name="tok" select="replace($raw,'\.$','')"/>
    <!-- `bis'/`ter' is PART OF THE NUMBER: the drafting convention
         that lets 14bis sit between 14 and 15 without renumbering what
         follows. Added 2026-09-22 — this was the FOURTH place the
         grammar of a section number is written out (with
         spec-cohesion's FIND-SECTION-REFS, derived-tables'
         MARKDOWN-HEADING and this), and the first three each dropped
         the suffix independently. §14bis's ten decisions were invisible
         here and their twenty citations resolved to `14. Vocabulary'. -->
    <!-- A LETTERED APPENDIX is numbered too, since internal record of 2026-11-10 (David's
         decision of 2026-11-10): `A.2.3 End-of-Line Handling', `H.1
         Incompatibilities relative to XPath 3.1'. The extractor has read
         "XQuery 3.1 §A.2.3" as a section edge since internal record of 2026-11-10, and with no
         row to judge it against 66 such citations were abstained. The
         letter alternative is spec-queries' own heading reading. -->
    <xsl:sequence select="if (matches($tok,'^([0-9]+(bis|ter)?(\.[0-9]+)*|[A-Z](\.[0-9]+)*)$')) then $tok else ()"/>
  </xsl:function>

  <!-- The title is the heading with its leading number removed — AND the
       separator that followed it. ss:number strips a trailing dot, so on
       ReSpec's "6. Serializing" substring-after(heading, "6") leaves
       ". Serializing" and the dot rides into the title.

       Caught by tools/section-anchor-check.lisp going RED on titles-match
       for 9 RDF/XML and 7 Turtle sections: that checker reads the same
       documents by an INDEPENDENT route (Lisp XPath, title = everything
       after the first space) and the two answers differed. Two routes to
       one number are worth having precisely for this — a shared helper
       would have agreed with itself and been wrong. -->
  <xsl:function name="ss:title" as="xs:string">
    <xsl:param name="s" as="element()"/>
    <xsl:sequence select="normalize-space(replace(
        substring-after(normalize-space(ss:heading($s)), ss:number($s)),
        '^[.\s]+', ''))"/>
  </xsl:function>

  <xsl:function name="ss:lisp-string" as="xs:string">
    <xsl:param name="v" as="xs:string"/>
    <xsl:sequence select="concat('&quot;',
        replace(replace($v, '\\', '\\\\'), '&quot;', '\\&quot;'), '&quot;')"/>
  </xsl:function>

  <xsl:template match="/">
    <xsl:variable name="sections" select="//section[@id][exists(ss:number(.))]"/>

    <!-- REFUSE rather than emit an ambiguous table. The map is only usable
         if a number names one section and an anchor names one number;
         measured true in all eight tracked documents, but a future REC is
         not bound by that and a silently ambiguous table would resolve
         citations to whichever entry came first. -->
    <xsl:if test="count(distinct-values($sections/ss:number(.))) != count($sections)">
      <xsl:message terminate="yes"
        select="concat('spec-sections: ', $spec-key, ' has ', count($sections),
                       ' numbered sections but only ',
                       count(distinct-values($sections/ss:number(.))),
                       ' distinct numbers — the number-to-anchor map is not a function.')"/>
    </xsl:if>
    <xsl:if test="count(distinct-values($sections/@id)) != count($sections)">
      <xsl:message terminate="yes"
        select="concat('spec-sections: ', $spec-key, ' repeats an anchor across sections.')"/>
    </xsl:if>

    <xsl:value-of select="concat('  (:', $spec-key, $nl)"/>
    <xsl:for-each select="$sections">
      <xsl:sort select="@id"/>
      <xsl:value-of select="concat('   (', ss:lisp-string(ss:number(.)),
                                   ' ', ss:lisp-string(@id),
                                   ' ', ss:lisp-string(ss:title(.)), ')', $nl)"/>
    </xsl:for-each>
    <xsl:value-of select="concat('   )', $nl)"/>
  </xsl:template>

</xsl:stylesheet>
