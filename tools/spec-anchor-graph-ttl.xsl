<?xml version="1.0" encoding="UTF-8"?>
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:ag="urn:x-cl-xml-vocabularies:anchor-graph"
    xpath-default-namespace="http://www.w3.org/1999/xhtml"
    exclude-result-prefixes="xs ag"
    version="3.0">

  <!-- tools/spec-anchor-graph-ttl.xsl — a spec's internal cross-reference
       graph, as RDF against the ontology in docs/ontology/.

       REPLACES tools/sparql-anchor-graph.xsl and its bespoke
       <anchor>/<to>/<from> vocabulary. That vocabulary was invented for
       one document the day before this; docs/ontology/specs.ttl already
       modelled the same NODES as :SpecSection, and a second vocabulary
       for nodes that already have IRIs is a duplication whichever one is
       nicer to read.

       PARAMETERISED, which the thing it replaces was not: it hard-coded
       `spec="sparql-query-rec11"` and the REC's URL. Acquiring a second
       document would have meant copying a stylesheet and editing two
       string literals — which is exactly how a rule right for two
       documents ends up wrong for the third.

       RUNS ON THE SEMANTIC DOCUMENT (specs/to-semantic-xhtml.xsl output).
       Two things depend on that and neither works on the raw source:
       ag:owner is "the nearest ancestor carrying an @id", which in the
       raw source is the document for every link because the ids are empty
       <a id=""/> markers; and a numbered section's id is only ON the
       section after the transform has moved it there. -->

  <xsl:output method="text" encoding="UTF-8"/>
  <xsl:strip-space elements="*"/>

  <!-- ==== parameters ==== -->

  <xsl:param name="spec-key"    as="xs:string" select="'sparql-query'"/>
  <xsl:param name="spec-camel"  as="xs:string" select="'SparqlQuery'"/>
  <xsl:param name="spec-url"    as="xs:string" select="'https://www.w3.org/TR/sparql11-query/'"/>
  <xsl:param name="spec-file"   as="xs:string" select="'sparql-query-rec11.xml'"/>
  <!-- Emitting several specs into one file: run with prologue=true for the
       first and false for the rest. Unused today (one spec has a tracked
       document with a graph); it is the extension point, stated so the
       second document does not become a second stylesheet. -->
  <xsl:param name="prologue"    as="xs:boolean" select="true()"/>

  <xsl:variable name="base" select="'https://afluentlife.com/cl-xml-vocabularies/ontology/'"/>
  <xsl:variable name="nl" select="'&#10;'"/>

  <!-- ==== the link set, and its residue classes ==== -->

  <xsl:variable name="ids" as="xs:string*" select="//@id/string()"/>
  <xsl:variable name="links" as="element()*" select="//a[starts-with(@href,'#')]"/>

  <xsl:function name="ag:target" as="xs:string">
    <xsl:param name="a" as="element()"/>
    <xsl:sequence select="substring($a/@href, 2)"/>
  </xsl:function>

  <xsl:function name="ag:owner" as="xs:string?">
    <xsl:param name="n" as="node()"/>
    <xsl:sequence select="($n/ancestor-or-self::*[@id][1]/@id)[1]"/>
  </xsl:function>

  <xsl:variable name="ownerless" as="element()*" select="$links[empty(ag:owner(.))]"/>
  <xsl:variable name="dangling"  as="element()*" select="$links[not(ag:target(.) = $ids)]"/>
  <xsl:variable name="edges" as="element()*"
      select="$links[exists(ag:owner(.))][ag:target(.) = $ids]"/>

  <!-- ==== identity ====
       A numbered section reuses specs.ttl's own minting so the two files
       name the SAME node: `:SparqlQuery-17-2-2` for §17.2.2, i.e. the
       camel-cased spec key, then the section number with '.' → '-'.
       Everything else — the 7 unnumbered sections and the 322 in-prose
       anchors — takes `:SparqlQuery-anchor-<id>`. No collision is
       possible: a section number never begins `anchor-`.            -->

  <xsl:key name="by-id" match="*[@id]" use="@id"/>

  <xsl:function name="ag:section-number" as="xs:string?">
    <xsl:param name="e" as="element()?"/>
    <xsl:variable name="h" select="($e/self::section/descendant::*[matches(local-name(),'^h[1-6]$')])[1]"/>
    <xsl:variable name="tok" select="substring-before(concat(normalize-space($h),' '),' ')"/>
    <xsl:sequence select="if ($tok castable as xs:decimal or matches($tok,'^[0-9]+(\.[0-9]+)*$'))
                          then $tok else ()"/>
  </xsl:function>

  <xsl:function name="ag:iri" as="xs:string">
    <xsl:param name="id" as="xs:string"/>
    <xsl:param name="root" as="document-node()"/>
    <xsl:variable name="e" select="($root//*[@id = $id])[1]"/>
    <xsl:variable name="num" select="ag:section-number($e)"/>
    <xsl:sequence select="if (exists($num))
                          then concat(':', $spec-camel, '-', translate($num, '.', '-'))
                          else concat(':', $spec-camel, '-anchor-', $id)"/>
  </xsl:function>

  <xsl:function name="ag:is-section" as="xs:boolean">
    <xsl:param name="id" as="xs:string"/>
    <xsl:param name="root" as="document-node()"/>
    <xsl:sequence select="exists(($root//*[@id = $id])[1]/self::section)"/>
  </xsl:function>

  <xsl:function name="ag:label" as="xs:string">
    <xsl:param name="id" as="xs:string"/>
    <xsl:param name="root" as="document-node()"/>
    <xsl:variable name="e" select="($root//*[@id = $id])[1]"/>
    <xsl:sequence select="normalize-space(
        ($e/(h1|h2|h3|h4|h5|h6)[1],
         $e/descendant::*[matches(local-name(),'^h[1-6]$')][1],
         $e/ancestor::*[h1|h2|h3|h4|h5|h6][1]/(h1|h2|h3|h4|h5|h6)[1],
         '')[1])"/>
  </xsl:function>

  <!-- Turtle string escaping. The ids are checked separately (see the
       refusal below); this is for LABELS, which are prose and do contain
       quotes and backslashes. -->
  <xsl:function name="ag:lit" as="xs:string">
    <xsl:param name="s" as="xs:string"/>
    <xsl:sequence select="concat('&quot;',
        replace(replace($s, '\\', '\\\\'), '&quot;', '\\&quot;'), '&quot;')"/>
  </xsl:function>

  <xsl:template match="/">
    <xsl:variable name="root" select="." as="document-node()"/>

    <!-- REFUSE rather than emit broken Turtle. Measured on SPARQL 1.1
         Query: 0 of 577 ids fail this. A document whose ids need
         PN_LOCAL escaping is a real possibility for the next REC, and a
         generator that silently wrote `:Spec-anchor-foo.bar` would
         produce a file that parses as something else entirely. -->
    <xsl:variable name="unsafe" select="$ids[not(matches(., '^[A-Za-z_][A-Za-z0-9_-]*$'))]"/>
    <xsl:if test="exists($unsafe)">
      <xsl:message terminate="yes"
        select="concat('spec-anchor-graph-ttl: ', count($unsafe),
                       ' id(s) are not safe as a Turtle prefixed name, first: ',
                       $unsafe[1], '. Escaping is not implemented; implement it rather than emitting.')"/>
    </xsl:if>

    <xsl:if test="$prologue">
      <xsl:value-of select="concat(
        '# anchors.ttl — GENERATED FILE, DO NOT HAND-EDIT.', $nl,
        '# Auto-generated from specs/ by tools/spec-anchor-graph-ttl.xsl.', $nl,
        '# Re-generate with: tools/spec-anchor-graph-ttl.sh', $nl, $nl,
        '@prefix : &lt;', $base, '&gt; .', $nl,
        '@prefix rdf:  &lt;http://www.w3.org/1999/02/22-rdf-syntax-ns#&gt; .', $nl,
        '@prefix rdfs: &lt;http://www.w3.org/2000/01/rdf-schema#&gt; .', $nl,
        '@prefix xsd:  &lt;http://www.w3.org/2001/XMLSchema#&gt; .', $nl, $nl,
        '###############################################################################', $nl,
        '# TBox — the anchor graph', $nl,
        '#', $nl,
        '# :SpecSection is defined in specs.ttl and is NOT redefined here; it is', $nl,
        '# only placed under :SpecTarget so one property can relate both kinds.', $nl,
        '#', $nl,
        '# :SpecAnchor deliberately does NOT reuse :belongsToSpec. That property', $nl,
        '# carries rdfs:domain :SpecSection in specs.ttl, and this project runs an', $nl,
        '# RDFS/OWL-RL saturator (src/rdf/owl-rl.lisp) — so using it on an anchor', $nl,
        '# would DERIVE every anchor as a :SpecSection, erasing the distinction by', $nl,
        '# exactly the machinery meant to add precision.', $nl,
        '###############################################################################', $nl, $nl,
        ':SpecTarget a rdfs:Class ;', $nl,
        '    rdfs:label &quot;Spec Target&quot; ;', $nl,
        '    :emittedBy &quot;tools/spec-anchor-graph-ttl.xsl&quot; ;', $nl,
        '    rdfs:comment &quot;Anything in a spec document that a cross-reference can point at.&quot; .', $nl, $nl,
        ':SpecSection rdfs:subClassOf :SpecTarget .', $nl, $nl,
        ':SpecAnchor a rdfs:Class ;', $nl,
        '    rdfs:subClassOf :SpecTarget ;', $nl,
        '    rdfs:label &quot;Spec Anchor&quot; ;', $nl,
        '    :emittedBy &quot;tools/spec-anchor-graph-ttl.xsl&quot; ;', $nl,
        '    rdfs:comment &quot;An addressable point in a spec document that is not a numbered section — a definition, a grammar production, a function anchor.&quot; .', $nl, $nl,
        ':anchorId a rdf:Property ;', $nl,
        '    rdfs:domain :SpecAnchor ; rdfs:range xsd:string ;', $nl,
        '    :emittedBy &quot;tools/spec-anchor-graph-ttl.xsl&quot; ;', $nl,
        '    rdfs:comment &quot;The @id as written in the document, i.e. the URL fragment.&quot; .', $nl, $nl,
        ':inSpec a rdf:Property ;', $nl,
        '    rdfs:domain :SpecAnchor ; rdfs:range :Spec ;', $nl,
        '    :emittedBy &quot;tools/spec-anchor-graph-ttl.xsl&quot; ;', $nl,
        '    rdfs:comment &quot;The specification whose document carries the anchor.&quot; .', $nl, $nl,
        ':crossReferences a rdf:Property ;', $nl,
        '    rdfs:domain :SpecTarget ; rdfs:range :SpecTarget ;', $nl,
        '    :emittedBy &quot;tools/spec-anchor-graph-ttl.xsl&quot; ;', $nl,
        '    rdfs:comment &quot;S links to T within the specification. The REC carries only this direction; the inbound set — which is what a reading list needs — is the inverse, and a triple store answers it without a second projection being emitted.&quot; .', $nl, $nl)"/>
    </xsl:if>

    <xsl:value-of select="concat(
      '###############################################################################', $nl,
      '# ABox — ', $spec-file, $nl,
      '#   ids ', count($ids),
      ' · internal links ', count($links),
      ' · edges ', count($edges),
      ' · ownerless ', count($ownerless),
      ' · dangling ', count($dangling), $nl,
      '###############################################################################', $nl, $nl)"/>

    <!-- Nodes: every id that participates in the graph, as a source or a
         target. An id nothing points at and which points at nothing is
         not emitted — it is in the document, not in the graph, and the
         counts above say how many that is. -->
    <xsl:variable name="nodes" as="xs:string*"
        select="distinct-values(($edges/ag:owner(.), $edges/ag:target(.)))"/>

    <xsl:for-each select="$nodes">
      <xsl:sort select="."/>
      <xsl:variable name="id" select="."/>
      <xsl:variable name="iri" select="ag:iri($id, $root)"/>
      <xsl:choose>
        <xsl:when test="ag:is-section($id, $root)">
          <!-- owl:sameAs <spec:KEY#ID>, below on an unnumbered anchor and in
               specs.ttl on a numbered section (spec-cohesion's emitter), is the
               anchor's MINTED IRI — cl-xml-vocabularies/iri's spec-iri, the name
               the reltable and the citation graph use. An XML id holds nothing
               that IRI encoding touches, so it is written as is here; the gate
               suite iri checks every one against iri:spec-iri. -->
          <!-- A numbered section is already an instance in specs.ttl when
               it is curated there; these triples add the anchor and the
               label for the ones that are not, on the SAME IRI. -->
          <xsl:value-of select="concat(
            $iri, ' a :SpecSection ;', $nl,
            '    :anchorId ', ag:lit($id), ' ;', $nl,
            '    rdfs:label ', ag:lit(ag:label($id, $root)), ' ;', $nl,
            '    rdfs:seeAlso &lt;', $spec-url, '#', $id, '&gt; .', $nl, $nl)"/>
        </xsl:when>
        <xsl:otherwise>
          <xsl:value-of select="concat(
            $iri, ' a :SpecAnchor ;', $nl,
            '    :anchorId ', ag:lit($id), ' ;', $nl,
            '    :inSpec :Spec-', $spec-camel, ' ;', $nl,
            '    rdfs:label ', ag:lit(ag:label($id, $root)), ' ;', $nl,
            '    &lt;http://www.w3.org/2002/07/owl#sameAs&gt; &lt;spec:', $spec-key, '#', $id, '&gt; ;', $nl,
            '    rdfs:seeAlso &lt;', $spec-url, '#', $id, '&gt; .', $nl, $nl)"/>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:for-each>

    <xsl:value-of select="concat(
      '###############################################################################', $nl,
      '# ABox — cross-references (', count($edges), ' edges)', $nl,
      '###############################################################################', $nl, $nl)"/>

    <xsl:for-each-group select="$edges" group-by="ag:owner(.)">
      <xsl:sort select="current-grouping-key()"/>
      <xsl:variable name="from" select="ag:iri(current-grouping-key(), $root)"/>
      <xsl:for-each-group select="current-group()" group-by="ag:target(.)">
        <xsl:sort select="current-grouping-key()"/>
        <xsl:value-of select="concat($from, ' :crossReferences ',
                                     ag:iri(current-grouping-key(), $root), ' .', $nl)"/>
      </xsl:for-each-group>
    </xsl:for-each-group>
  </xsl:template>

</xsl:stylesheet>
