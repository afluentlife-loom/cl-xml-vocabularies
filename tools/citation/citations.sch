<?xml version="1.0" encoding="UTF-8"?>
<!--
  tools/citation/citations.sch — the RULES of a citation document that its
  grammar (citations.rnc beside this file) cannot state. Each is what makes
  a citation GRAPHABLE: an edge needs a site it belongs to, an identity for
  that site, and a spec it points into.

  Today's source fails some of them — measured 2026-10-02 over 1,880
  citing sites — so the gate holds each assertion's failure count as a
  RATCHET (tools/citation/ledger.sexp): a count may fall, never rise. A
  failed assertion is a repair, and its message names the move. When a
  count reaches zero its rule is a plain error from then on.
-->
<sch:schema xmlns:sch="http://purl.oclc.org/dsdl/schematron" queryBinding="xslt3"
            schematronEdition="2025">
  <sch:title>Spec citations, graphable</sch:title>
  <sch:ns prefix="c" uri="urn:cl-xml-vocabularies:citations"/>

  <sch:pattern id="sites">
    <sch:title>A site has one identity, and it is a name</sch:title>
    <sch:rule context="c:site">
      <sch:assert id="unique-site" test="count(../c:site[@pointer = current()/@pointer]) eq 1">
        <sch:value-of select="@pointer"/> names more than one definition in
        <sch:value-of select="/c:citations/@file"/>; a revision-URI pointer
        reaches only the last, so the citations of the others have no
        address. Rename one, or merge them.
      </sch:assert>
      <sch:assert id="named-site" test="not(matches(@pointer, '^form\(\d+\)$'))">
        <sch:value-of select="@pointer"/> (line <sch:value-of select="@line"/>)
        is an ordinal — the n-th anonymous form — which moves when a form is
        added above it. Cite from a named definition, or name the form.
      </sch:assert>
    </sch:rule>
  </sch:pattern>

  <!-- distinct-citation RETIRED 2026-10-02 (David: "one edge, mentions
       counted"). It asked every repeat of one section in one definition for a
       slug, so the committed TTL could give each mention an identity; that
       artefact is retired, and the graph (citation-graph:graph-edges) holds
       a definition citing an anchor as ONE edge with its mentions counted.
       Narrowed first to "different claims, no slugs" and measured: 13
       citations, all XLink-shaped, each quoting a different sentence — a
       title IS the claim's name, the graph already keeps them apart by it,
       and the view's identity now includes it. Nothing was left for a slug
       to say. -->

  <sch:pattern id="attachment">
    <sch:title>A citation belongs to a definition, a section or the file</sch:title>
    <sch:rule context="c:file-level/c:cite">
      <sch:assert id="attached" test="false()">
        <sch:value-of select="@ref"/> at line <sch:value-of select="@line"/> sits
        in a <sch:value-of select="@placement"/> comment, outside every
        scope. Move it into the docstring or a comment of the definition it
        is about; under a ;;; heading (a blank line before the forms) for
        the section it is about; or into the file's ;;;; header if it is
        about the whole file.
      </sch:assert>
    </sch:rule>
  </sch:pattern>

  <sch:pattern id="attribution">
    <sch:title>A citation says which specification it cites</sch:title>
    <sch:rule context="c:cite[@kind = ('spec-section', 'grammar-anchor')]">
      <sch:assert id="declared" test="@attribution ne 'path'">
        <sch:value-of select="@ref"/> at line <sch:value-of select="@line"/>
        is attributed to <sch:value-of select="@spec"/> only because of the
        directory <sch:value-of select="/c:citations/@file"/> is in. Name
        the specification beside the reference.
      </sch:assert>
      <sch:assert id="attributed" test="@attribution ne 'none'">
        <sch:value-of select="@ref"/> at line <sch:value-of select="@line"/>
        resolves to no specification at all: neither declared nor implied
        by its directory.
      </sch:assert>
    </sch:rule>
  </sch:pattern>
</sch:schema>
