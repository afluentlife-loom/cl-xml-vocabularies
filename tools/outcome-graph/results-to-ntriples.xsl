<?xml version="1.0" encoding="utf-8"?>
<!--
  results-to-ntriples.xsl — a gate-results document (urn:cl-xml-vocabularies:gate-results,
  tools/gate-results/gate-results.rnc) as RDF, written as N-Triples (afl-tog T3, 2026-10-22,
  docs/backlog/test-outcome-graph.xhtml). The ONE projection of a run's per-case outcomes:
  tools/outcome-graph.lisp runs it with the engine's own XSLT and loads its output into the
  store the engine's own SPARQL queries.

  The vocabulary is the ontology's (https://afluentlife.com/cl-xml-vocabularies/ontology/,
  the base specs.ttl and the citation graph use), documented in the backlog item:
    :TestRun      :runKind "gate"|"complement" ; :commit ; :host ; :started xsd:dateTime
    :TestOutcome  :ofCase ; :inRun ; :inSuite ; :outcome ; [:errorCode] [:reason]
                  [:causeClass ; :causedBy]
    :TestCase     :caseName ; :inSet          :TestSet :setName ; :inCorpus
    :TestCorpus   :corpusName                 :FailureCause :causeId ; :causeClass
  Resources are urn:cl-xml-vocabularies:test:{corpus,set,case,run,cause}:…, each part
  encode-for-uri'd; an outcome is a blank node (one per record).
-->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:g="urn:cl-xml-vocabularies:gate-results"
    xmlns:f="urn:cl-xml-vocabularies:outcome-graph"
    exclude-result-prefixes="#all">

  <xsl:output method="text" encoding="utf-8"/>

  <!-- prefixes this document's blank-node labels, so outcomes projected from two
       results files never share one when their triples meet in one store -->
  <xsl:param name="bnode" as="xs:string" select="'r'"/>

  <xsl:variable name="o" select="'https://afluentlife.com/cl-xml-vocabularies/ontology/'"/>
  <xsl:variable name="t" select="'urn:cl-xml-vocabularies:test:'"/>
  <xsl:variable name="nl" select="'&#10;'"/>

  <!-- an N-Triples string literal: ECHAR for \ " LF CR TAB -->
  <xsl:function name="f:lit" as="xs:string">
    <xsl:param name="s" as="xs:string"/>
    <xsl:sequence select="concat('&quot;',
        replace(replace(replace(replace(replace($s, '\\', '\\\\'), '&quot;', '\\&quot;'),
                '&#10;', '\\n'), '&#13;', '\\r'), '&#9;', '\\t'),
        '&quot;')"/>
  </xsl:function>

  <xsl:function name="f:iri" as="xs:string">
    <xsl:param name="s" as="xs:string"/>
    <xsl:sequence select="concat('&lt;', $s, '&gt;')"/>
  </xsl:function>

  <xsl:function name="f:p" as="xs:string">
    <xsl:param name="local" as="xs:string"/>
    <xsl:sequence select="f:iri(concat($o, $local))"/>
  </xsl:function>

  <xsl:function name="f:triple" as="xs:string">
    <xsl:param name="s" as="xs:string"/>
    <xsl:param name="p" as="xs:string"/>
    <xsl:param name="obj" as="xs:string"/>
    <xsl:sequence select="concat($s, ' ', $p, ' ', $obj, ' .', $nl)"/>
  </xsl:function>

  <xsl:function name="f:corpus" as="xs:string">
    <xsl:param name="corpus" as="xs:string"/>
    <xsl:sequence select="f:iri(concat($t, 'corpus:', $corpus))"/>
  </xsl:function>

  <xsl:function name="f:set" as="xs:string">
    <xsl:param name="corpus" as="xs:string"/>
    <xsl:param name="set" as="xs:string"/>
    <xsl:sequence select="f:iri(concat($t, 'set:', $corpus, ':', encode-for-uri($set)))"/>
  </xsl:function>

  <xsl:function name="f:case" as="xs:string">
    <xsl:param name="corpus" as="xs:string"/>
    <xsl:param name="set" as="xs:string"/>
    <xsl:param name="case" as="xs:string"/>
    <xsl:sequence select="f:iri(concat($t, 'case:', $corpus, ':', encode-for-uri($set), ':',
                                       encode-for-uri($case)))"/>
  </xsl:function>

  <xsl:function name="f:cause" as="xs:string">
    <xsl:param name="cause" as="xs:string"/>
    <xsl:sequence select="f:iri(concat($t, 'cause:', encode-for-uri($cause)))"/>
  </xsl:function>

  <xsl:template match="/g:gate">
    <xsl:variable name="run" select="f:iri(concat($t, 'run:', encode-for-uri(string(@commit)), ':',
                                                  encode-for-uri(string(@started))))"/>
    <xsl:value-of select="f:triple($run, f:iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), f:p('TestRun'))"/>
    <xsl:value-of select="f:triple($run, f:p('runKind'), f:lit(string((@kind, 'gate')[1])))"/>
    <xsl:if test="@commit">
      <xsl:value-of select="f:triple($run, f:p('commit'), f:lit(@commit))"/>
    </xsl:if>
    <xsl:if test="@host">
      <xsl:value-of select="f:triple($run, f:p('host'), f:lit(@host))"/>
    </xsl:if>
    <xsl:value-of select="f:triple($run, f:p('started'),
                          concat(f:lit(@started), '^^&lt;http://www.w3.org/2001/XMLSchema#dateTime&gt;'))"/>
    <xsl:apply-templates select="g:suite/g:cases">
      <xsl:with-param name="run" select="$run" tunnel="yes"/>
    </xsl:apply-templates>
  </xsl:template>

  <xsl:template match="g:cases">
    <xsl:param name="run" tunnel="yes"/>
    <xsl:variable name="corpus" select="string(@corpus)"/>
    <xsl:variable name="set" select="string(@set)"/>
    <xsl:variable name="set-iri" select="f:set($corpus, $set)"/>
    <xsl:variable name="suite" select="f:lit(../@name)"/>
    <xsl:variable name="id" select="generate-id()"/>
    <xsl:value-of select="f:triple($set-iri, f:p('setName'), f:lit($set))"/>
    <xsl:value-of select="f:triple($set-iri, f:p('inCorpus'), f:corpus($corpus))"/>
    <xsl:value-of select="f:triple(f:corpus($corpus), f:p('corpusName'), f:lit($corpus))"/>
    <xsl:for-each select="tokenize(normalize-space(string(g:pass)), ' ')[. ne '']">
      <xsl:variable name="case" select="f:case($corpus, $set, .)"/>
      <xsl:variable name="b" select="concat('_:', $bnode, $id, 'p', position())"/>
      <xsl:value-of select="f:triple($case, f:p('inSet'), $set-iri)"/>
      <xsl:value-of select="f:triple($case, f:p('caseName'), f:lit(.))"/>
      <xsl:value-of select="f:triple($b, f:p('ofCase'), $case)"/>
      <xsl:value-of select="f:triple($b, f:p('inRun'), $run)"/>
      <xsl:value-of select="f:triple($b, f:p('inSuite'), $suite)"/>
      <xsl:value-of select="f:triple($b, f:p('outcome'), '&quot;pass&quot;')"/>
    </xsl:for-each>
    <xsl:for-each select="g:case">
      <xsl:variable name="case" select="f:case($corpus, $set, string(@name))"/>
      <xsl:variable name="b" select="concat('_:', $bnode, $id, 'c', position())"/>
      <xsl:value-of select="f:triple($case, f:p('inSet'), $set-iri)"/>
      <xsl:value-of select="f:triple($case, f:p('caseName'), f:lit(@name))"/>
      <xsl:value-of select="f:triple($b, f:p('ofCase'), $case)"/>
      <xsl:value-of select="f:triple($b, f:p('inRun'), $run)"/>
      <xsl:value-of select="f:triple($b, f:p('inSuite'), $suite)"/>
      <xsl:value-of select="f:triple($b, f:p('outcome'), f:lit(@outcome))"/>
      <xsl:if test="@code">
        <xsl:value-of select="f:triple($b, f:p('errorCode'), f:lit(@code))"/>
      </xsl:if>
      <xsl:if test="@reason">
        <xsl:value-of select="f:triple($b, f:p('reason'), f:lit(@reason))"/>
      </xsl:if>
      <xsl:if test="@class">
        <xsl:value-of select="f:triple($b, f:p('causeClass'), f:lit(@class))"/>
      </xsl:if>
      <xsl:if test="@cause">
        <xsl:variable name="cause" select="f:cause(@cause)"/>
        <xsl:value-of select="f:triple($b, f:p('causedBy'), $cause)"/>
        <xsl:value-of select="f:triple($cause, f:p('causeId'), f:lit(@cause))"/>
        <xsl:if test="@class">
          <xsl:value-of select="f:triple($cause, f:p('causeClass'), f:lit(@class))"/>
        </xsl:if>
      </xsl:if>
    </xsl:for-each>
  </xsl:template>

</xsl:stylesheet>
