<?xml version="1.0" encoding="utf-8"?>
<!-- tools/reltable-complete.xsl — the COMPLETE reltable, on demand
     (tools/reltable-complete.lisp; docs/design-reltable.md).

     Input: <request repo="…" commit="…"/>. Output: the declared table
     (data/reltable.xml at that commit, copied whole) with a DERIVED row per
     file whose definitions cite a specification:

       <citations xlink:type="extended" file="F">
         <site>     a citing definition: F#<its revision-URI pointer>
         <section>  a cited section: spec:<key>#<anchor> (the project's
                    XLink-shaped reference), the § as its title — or a
                    cited project-DOCUMENT section (role doc-section):
                    <path>#<heading slug>, or, for a document not in the
                    tree, an XLink resource with state="untracked"
         <arc …cites>  one per (site, section), mentions counted — the
                    citation graph's rule: a section cited twice in one
                    definition is one edge

     Derived data comes through doc(), computed per request and stored
     nowhere: citations:<rev-uri> (a file's citation document),
     spec-sections: (number → anchor for every tracked specification) and
     doc-sections:<rev-uri> (a markdown document's numbered headings and
     their slugs). A
     section the table cannot anchor keeps href spec:<key> and says
     state="unresolved". -->
<xsl:stylesheet version="3.0"
                xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
                xmlns:r="urn:cl-xml-vocabularies:reltable"
                xmlns:c="urn:cl-xml-vocabularies:citations"
                xmlns:xlink="http://www.w3.org/1999/xlink"
                xmlns:xs="http://www.w3.org/2001/XMLSchema"
                xmlns="urn:cl-xml-vocabularies:reltable"
                exclude-result-prefixes="r c xs">

  <xsl:output method="xml" indent="yes"/>

  <xsl:variable name="term" select="'urn:cl-xml-vocabularies:reltable:'"/>

  <!-- an href as the declared table writes one: CL-XML-VOCABULARIES/IRI's
       ENCODE (src/iri/iri.lisp, the project's one minting rule), restated
       in XPath because a stylesheet cannot call it — space and controls,
       DEL, " | ^ < > \ { } ` % [ ] percent-encoded; every other character,
       NON-ASCII INCLUDED, kept (an IRI, RFC 3987). Until 2026-10-04 this was
       iri-to-uri plus % [ ], which percent-encoded non-ASCII: a URI, so a
       join by IRI equality with every other minter missed any href holding
       a non-ASCII character. test/iri's parity suite holds every href of
       the complete table to be a fixpoint of ENCODE. -->
  <xsl:function name="r:href" as="xs:string">
    <xsl:param name="s" as="xs:string"/>
    <xsl:variable name="hex" select="'0123456789ABCDEF'"/>
    <xsl:sequence select="string-join(
        for $c in string-to-codepoints($s)
        return if ($c le 32 or $c eq 127 or $c = (34, 124, 94, 60, 62, 92, 123, 125, 96, 37, 91, 93))
               then concat('%', substring($hex, $c idiv 16 + 1, 1), substring($hex, $c mod 16 + 1, 1))
               else codepoints-to-string($c), '')"/>
  </xsl:function>

  <!-- a cite the citations row renders: a SPEC section (it carries @spec),
       or a project DOCUMENT section (kind doc-section, @document, no @spec).
       Until 2026-10-04 only the first: a file whose citations were all to
       documents had no row at all (the literate session's J4 join found
       six such definitions; the population is every doc-section cite). -->
  <xsl:function name="r:rendered" as="xs:boolean">
    <xsl:param name="c" as="element(c:cite)"/>
    <xsl:sequence select="exists($c/@spec) or ($c/@kind = 'doc-section' and exists($c/@document))
                          or r:unattributed($c)"/>
  </xsl:function>

  <!-- a spec SECTION whose spec nothing names: no declaration, no project
       document, no path rule (attribution "none"). ~204 measured 2026-10-04
       in multi-spec test files — `(check "§11.1.4: …")' — whose spec only
       the prose implies; dropped until then, so their definitions were no
       sites at all. Rendered as a RESOURCE (nothing to address: no spec, no
       anchor), state="unattributed" — the debt made visible. An author
       clears one by declaring the spec (a ;;; section or file-scope
       citation: the attribution the citation document already reads).
       NB the same test admits META-MENTIONS of citation syntax in the
       citation machinery's own source (66 that day); they leave when the
       extractor learns citation from mention (the literate session's fix),
       not by excluding files here. -->
  <xsl:function name="r:unattributed" as="xs:boolean">
    <xsl:param name="c" as="element(c:cite)"/>
    <xsl:sequence select="$c/@kind = 'spec-section' and not($c/@spec) and $c/@attribution = 'none'"/>
  </xsl:function>

  <!-- one target per (spec, ref) or per (document, section): the second
       prefixed so a document can never share a key with a spec -->
  <xsl:function name="r:target-key" as="xs:string">
    <xsl:param name="c" as="element(c:cite)"/>
    <xsl:sequence select="if ($c/@spec) then concat($c/@spec, ' ', $c/@ref)
                          else if (r:unattributed($c)) then concat('unattributed ', $c/@ref)
                          else concat('doc ', $c/@document, ' ', $c/@section)"/>
  </xsl:function>

  <xsl:template match="/r:request">
    <xsl:variable name="base" select="concat('rev:', @repo, '@', @commit, '/')"/>
    <xsl:variable name="table" select="doc(concat($base, 'data/reltable.xml'))/r:reltable"/>
    <xsl:variable name="sections" select="doc('spec-sections:')/r:spec-sections"/>
    <xsl:variable name="files" select="doc(concat('files:', $base))/r:files/r:file/@path/string()"/>
    <reltable xml:base="../" complete="true" repo="{@repo}" commit="{@commit}">
      <xsl:copy-of select="$table/*[not(self::r:capability)]"/>
      <!-- capability rows: an IMPLEMENTATION row's status is DERIVED here
           from the conformance it points at (they are the declared table's
           last rows, so the order is the declared order) -->
      <xsl:apply-templates select="$table/r:capability" mode="derive">
        <xsl:with-param name="base" select="$base" tunnel="yes"/>
      </xsl:apply-templates>
      <xsl:for-each select="distinct-values($table/r:system/r:component[not(@state)]/@xlink:href)">
        <xsl:call-template name="citations">
          <xsl:with-param name="file" select="string(.)"/>
          <xsl:with-param name="document" select="doc(concat('citations:', $base, .))/c:citations"/>
          <xsl:with-param name="sections" select="$sections"/>
          <xsl:with-param name="base" select="$base"/>
          <xsl:with-param name="files" select="$files"/>
        </xsl:call-template>
      </xsl:for-each>
      <!-- literate links: F.lisp is MANAGED when a sibling F.xhtml exists
           under src/, tools/ or test/ (literate:managed-files' rule — a
           convention over the TREE, so the commit's file list, not the
           .asd: the one managed file is named by no system), and each of
           that document's code blocks declares, by data-for, the definition
           it tangles to — read here, never copied into the declared table -->
      <xsl:for-each select="$files[matches(., '^(src|tools|test)/.*\.xhtml$')]">
        <xsl:variable name="file" select="replace(., '\.xhtml$', '.lisp')"/>
        <xsl:if test="$files = $file">
          <xsl:call-template name="literate">
            <xsl:with-param name="file" select="$file"/>
            <xsl:with-param name="source" select="string(.)"/>
            <xsl:with-param name="document" select="doc(concat($base, .))"/>
          </xsl:call-template>
        </xsl:if>
      </xsl:for-each>
    </reltable>
  </xsl:template>

  <!-- an INTENT row (planned / considered / declined) is declared: copied -->
  <xsl:template match="r:capability[@status]" mode="derive">
    <xsl:copy-of select="."/>
  </xsl:template>

  <!-- an IMPLEMENTATION row: its status derived from its evidence (David
       Hart, 2026-10-04: "partial or implemented states should come from our
       declared conformance"). Each evidence is read through
       conformance:<rev-uri>[?scope=…] — the definition's TEXT at this
       commit — and books a count; a clean suite books 0 by declaration (its
       gate requires zero failures). implements, qualified coverage="suite",
       only when EVERY evidence was read and booked 0; partial when any
       booked more; undeclared when there is no evidence, or any evidence is
       not a literal (computed / unreadable): nothing is guessed. -->
  <xsl:template match="r:capability" mode="derive">
    <xsl:param name="base" tunnel="yes"/>
    <xsl:variable name="read" as="element()*">
      <xsl:for-each select="r:evidence">
        <xsl:choose>
          <xsl:when test="@kind = 'clean-suite'"><r:conformance booked="0"/></xsl:when>
          <xsl:otherwise>
            <xsl:sequence select="doc(concat('conformance:', $base, @xlink:href,
                                    if (@scope) then concat('?scope=', translate(normalize-space(@scope), ' ', '+')) else ''))/r:conformance"/>
          </xsl:otherwise>
        </xsl:choose>
      </xsl:for-each>
    </xsl:variable>
    <xsl:variable name="status" select="
        if (empty(r:evidence) or exists($read[@state])) then 'undeclared'
        else if (every $b in $read/@booked satisfies xs:integer($b) eq 0) then 'implements'
        else 'partial'"/>
    <xsl:copy>
      <xsl:copy-of select="@xlink:type, @spec"/>
      <xsl:attribute name="status" select="$status"/>
      <xsl:attribute name="derived">true</xsl:attribute>
      <xsl:if test="$status = 'implements'"><xsl:attribute name="coverage">suite</xsl:attribute></xsl:if>
      <xsl:copy-of select="@assessed"/>
      <xsl:for-each select="*">
        <xsl:choose>
          <xsl:when test="self::r:evidence">
            <xsl:variable name="i" select="count(preceding-sibling::r:evidence) + 1"/>
            <xsl:copy>
              <xsl:copy-of select="@*"/>
              <xsl:copy-of select="$read[$i]/@state, $read[$i]/@booked"/>
            </xsl:copy>
          </xsl:when>
          <xsl:otherwise><xsl:copy-of select="."/></xsl:otherwise>
        </xsl:choose>
      </xsl:for-each>
    </xsl:copy>
  </xsl:template>

  <!-- one managed file's literate row: each block and the definition it
       tangles to. A block is addressed by the NAIVE pointer F.xhtml#<xml:id>:
       since typed xml:id landed (cdaf2f29; narrative typed-xml-id-2026-10)
       each definition's code carries xml:id = rev-uri:encode-pointer of its
       data-for, and xml:id is ID-typed with no DTD, so the shorthand
       identifies it (XPointer Framework §3.2) in rev:, in XInclude, in any
       processor. Before that a block needed xpointer(//*[@id='…']) — an
       XHTML id is no ID without a DTD — and its id was the section's,
       lossy. An ORDINAL block (form(n)) carries no typed id, being a
       position and not a definition: it is addressed by its own data-for,
       xpointer(//*[@data-for='…']). -->
  <xsl:template name="literate">
    <xsl:param name="file" as="xs:string"/>
    <xsl:param name="source" as="xs:string"/>
    <xsl:param name="document" as="document-node()"/>
    <xsl:variable name="blocks" select="$document//*[@data-for]"/>
    <xsl:if test="exists($blocks)">
      <literate xlink:type="extended" file="{$file}" source="{$source}">
        <xsl:for-each select="$blocks">
          <block xlink:type="locator" xlink:label="b{position()}"
                 xlink:href="{r:href(if (@xml:id)
                                     then concat($source, '#', @xml:id)
                                     else concat($source, '#xpointer(//*[@data-for=', codepoints-to-string(39), @data-for, codepoints-to-string(39), '])'))}"
                 xlink:role="{$term}literate-block"/>
          <definition xlink:type="locator" xlink:label="d{position()}"
                      xlink:href="{r:href(@data-for)}"
                      xlink:role="{$term}definition"/>
        </xsl:for-each>
        <xsl:for-each select="$blocks">
          <arc xlink:type="arc" xlink:from="b{position()}" xlink:to="d{position()}"
               xlink:arcrole="{$term}tangles-to"/>
        </xsl:for-each>
      </literate>
    </xsl:if>
  </xsl:template>

  <!-- one DOCUMENT-section target (the context: the first cite of its
       group). The href names the section by its heading SLUG, read from the
       document's own numbered headings (doc-sections:, the producer the
       derived section tables use), with the cited NUMBER as xlink:title —
       §N is a coordinate a renumbering moves, the slug the heading's
       identity, exactly as a spec target's anchor is. A tracked document
       with no heading of that number: the bare file and state="unresolved".
       A document not in the tree (a memory-dir design_*.md): an XLink
       RESOURCE, state="untracked", its name as written — no href. -->
  <xsl:template name="doc-section-target">
    <xsl:param name="label" as="xs:string"/>
    <xsl:param name="base" as="xs:string"/>
    <xsl:param name="files" as="xs:string*"/>
    <xsl:variable name="number" select="replace(normalize-space(@section), '^§\s*', '')"/>
    <xsl:variable name="tracked" select="$files = string(@document)"/>
    <xsl:variable name="slug" select="if ($tracked and ends-with(@document, '.md'))
                                      then (doc(concat('doc-sections:', $base, @document))//*:section
                                              [substring-before(normalize-space(*[1]), ' ') = $number]/@id)[1]
                                      else ()"/>
    <xsl:choose>
      <xsl:when test="$tracked">
        <section xlink:type="locator" xlink:label="{$label}" xlink:title="{@section}"
                 xlink:href="{r:href(concat(@document, if ($slug) then concat('#', $slug) else ''))}"
                 xlink:role="{$term}doc-section">
          <xsl:if test="not($slug)">
            <xsl:attribute name="state" select="'unresolved'"/>
          </xsl:if>
        </section>
      </xsl:when>
      <!-- nothing to address: an XLink RESOURCE (local, no href), which a
           locator without an href would not be -->
      <xsl:otherwise>
        <section xlink:type="resource" xlink:role="{$term}doc-section" xlink:label="{$label}"
                 xlink:title="{@section}" document="{@document}" state="untracked"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>

  <!-- one file's citation row: its citing scopes (a definition, a section of
       the file, the file itself) and the sections they cite -->
  <xsl:template name="citations">
    <xsl:param name="file" as="xs:string"/>
    <xsl:param name="document" as="element()?"/>
    <xsl:param name="sections" as="element()"/>
    <xsl:param name="base" as="xs:string"/>
    <xsl:param name="files" as="xs:string*"/>
    <xsl:variable name="scopes" select="$document/(c:file-scope | c:site | c:section)[c:cite[r:rendered(.)]]"/>
    <xsl:if test="exists($scopes)">
      <xsl:variable name="cites" select="$scopes/c:cite[r:rendered(.)]"/>
      <!-- the targets in ONE order, first appearance (grouping order is
           defined; distinct-values order is not), labelled t<i> by it -->
      <xsl:variable name="targets" as="xs:string*">
        <xsl:for-each-group select="$cites" group-by="r:target-key(.)">
          <xsl:sequence select="current-grouping-key()"/>
        </xsl:for-each-group>
      </xsl:variable>
      <citations xlink:type="extended" file="{$file}">
        <xsl:for-each select="$scopes">
          <site xlink:type="locator" xlink:label="s{position()}"
                xlink:href="{r:href(if (self::c:file-scope) then $file else concat($file, '#', (@pointer, @first)[1]))}"
                xlink:role="{$term}{if (self::c:file-scope) then 'source-file' else if (self::c:section) then 'file-section' else 'definition'}"/>
        </xsl:for-each>
        <xsl:for-each-group select="$cites[@kind = 'doc-section' and not(@spec)]" group-by="r:target-key(.)">
          <xsl:call-template name="doc-section-target">
            <xsl:with-param name="label" select="concat('t', index-of($targets, current-grouping-key())[1])"/>
            <xsl:with-param name="base" select="$base"/>
            <xsl:with-param name="files" select="$files"/>
          </xsl:call-template>
        </xsl:for-each-group>
        <xsl:for-each-group select="$cites[r:unattributed(.)]" group-by="r:target-key(.)">
          <section xlink:type="resource" xlink:role="{$term}spec-section"
                   xlink:label="t{index-of($targets, current-grouping-key())[1]}"
                   xlink:title="{@ref}" state="unattributed"/>
        </xsl:for-each-group>
        <xsl:for-each-group select="$cites[@spec]" group-by="r:target-key(.)">
          <!-- a ref is a section NUMBER (§9.3.1) or already an ANCHOR
               (#stripping-annotations); either way the anchor must be one
               the spec's derived section table holds -->
          <xsl:variable name="table" select="$sections/r:spec[@key = current()/@spec]"/>
          <xsl:variable name="anchor" select="if (starts-with(@ref, '#'))
                                              then $table/r:section[@anchor = substring(current()/@ref, 2)][1]/@anchor
                                              else $table/r:section[@number = replace(current()/@ref, '^§', '')][1]/@anchor"/>
          <section xlink:type="locator" xlink:label="t{index-of($targets, current-grouping-key())[1]}" xlink:title="{@ref}"
                   xlink:href="{r:href(concat('spec:', @spec, if ($anchor) then concat('#', $anchor) else ''))}"
                   xlink:role="{$term}spec-section">
            <!-- untracked: no document here to anchor in; unresolved: the
                 document is here and has no such section -->
            <xsl:if test="not($anchor)">
              <xsl:attribute name="state" select="if ($table) then 'unresolved' else 'untracked'"/>
            </xsl:if>
          </section>
        </xsl:for-each-group>
        <xsl:for-each select="$scopes">
          <xsl:variable name="s" select="position()"/>
          <xsl:for-each-group select="c:cite[r:rendered(.)]" group-by="r:target-key(.)">
            <arc xlink:type="arc" xlink:from="s{$s}" xlink:to="t{index-of($targets, current-grouping-key())[1]}"
                 xlink:arcrole="{$term}cites" mentions="{count(current-group())}"/>
          </xsl:for-each-group>
        </xsl:for-each>
      </citations>
    </xsl:if>
  </xsl:template>

</xsl:stylesheet>
