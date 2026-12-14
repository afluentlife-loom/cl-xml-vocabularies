<?xml version="1.0" encoding="UTF-8"?>
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:su="urn:x-cl-xml-vocabularies:stream-usages"
    xpath-default-namespace="http://www.w3.org/1999/xhtml"
    exclude-result-prefixes="xs su"
    version="3.0">

  <!-- tools/stream-usages.xsl — XSLT 3.0 §19.8.9's operand-usage
       proformas for every built-in function, read out of the
       specification's own markup.

       WHY THIS EXISTS. src/eval/stream-type.lisp (the typing kernel's
       streamability instantiation, narrative streamability-typing-2026-09)
       landed with a HAND-WRITTEN subset of these proformas — about a
       hundred functions — and NAVIGATION plus a recorded decline for
       every other built-in. §19.8.9 lists all of them, one
       <li><p><code>fn:remove(T, A)</code>…</p></li> per entry, in three
       shapes:

         fn:remove(T, A)                          a PROFORMA: one usage
                                                  letter per argument
         fn:base-uri() – Equivalent to fn:base-uri(.)
                                                  an EQUIVALENCE: the
                                                  defaulted call spelled
                                                  out, `x' a supplied
                                                  argument, `.' the
                                                  context item, `/' the root
         fn:last – See 19.8.9.14 …                SPECIAL RULES in a
                                                  linked section

       Per feedback_spec_prose_extraction the list reaches the repo by
       this stylesheet and not by transcription: a transcribed table is
       a second copy that drifts, and the freshness check
       (tools/ontology-freshness-check.lisp) regenerates this one every
       gate and compares.

       THE STYLESHEET TERMINATES RATHER THAN EMIT A PARTIAL TABLE: the
       list must be found exactly once, every entry must parse into one
       of the three shapes, and there is a row FLOOR — a lost row here is
       a function silently falling back to navigation, the direction in
       which a defect is rewarded (feedback_one_sided_oracle).

       WHY IT EMITS LISP: the consumer is a Lisp table beside the
       dispatch that reads it, and a generated Lisp source is what ASDF
       compiles for free — the same reason as tools/b2-arith.xsl. -->

  <xsl:output method="text" encoding="UTF-8"/>
  <xsl:param name="spec-key" select="'xslt-30'"/>
  <xsl:variable name="nl" select="'&#10;'"/>

  <xsl:function name="su:lisp-string" as="xs:string">
    <xsl:param name="s" as="xs:string"/>
    <xsl:value-of select="concat('&quot;',
                                 replace(replace($s, '\\', '\\\\'), '&quot;', '\\&quot;'),
                                 '&quot;')"/>
  </xsl:function>

  <!-- `fn:remove(T, A)' -> prefix, local, argument letters -->
  <xsl:function name="su:prefix" as="xs:string">
    <xsl:param name="call" as="xs:string"/>
    <xsl:value-of select="substring-before($call, ':')"/>
  </xsl:function>
  <xsl:function name="su:local" as="xs:string">
    <xsl:param name="call" as="xs:string"/>
    <xsl:variable name="after" select="substring-after($call, ':')"/>
    <xsl:value-of select="if (contains($after, '(')) then substring-before($after, '(') else $after"/>
  </xsl:function>
  <xsl:function name="su:args" as="xs:string*">
    <xsl:param name="call" as="xs:string"/>
    <xsl:variable name="inside" select="substring-before(substring-after($call, '('), ')')"/>
    <xsl:sequence select="if (normalize-space($inside) = '') then ()
                          else for $a in tokenize($inside, ',') return normalize-space($a)"/>
  </xsl:function>

  <!-- DEFECTS IN THE SOURCE, verified against the retrieved file
       (2026-10-17, the x86-64 Linux machine X41a): XSLT Streaming 4.0's entries for array:foot
       and array:trunk read `– See ' with NO link. Sections 12.9.12 and
       12.9.22 exist, but they are fn:foot's and fn:trunk's, and choosing
       them for the array functions would be this stylesheet interpreting.
       So each declared entry is emitted as a See-row with NO section
       (stream-type.lisp then assesses it with navigation, a recorded
       decline); an unlinked See-entry NOT declared here still terminates. -->
  <xsl:variable name="unlinked-see" as="map(xs:string, xs:string*)"
                select="map{'xslt-streaming-40': ('array:foot', 'array:trunk')}"/>

  <xsl:variable name="usage-of" as="map(xs:string, xs:string)"
                select="map{'A': ':absorption', 'I': ':inspection',
                            'T': ':transmission', 'N': ':navigation'}"/>

  <xsl:template match="/">
    <!-- the list is the one whose first entry is array:append, so the
         address survives whatever the sectioning transform nests -->
    <xsl:variable name="lists"
                  select="//ul[li[1]/p/code[1][starts-with(normalize-space(.), 'array:append')]]"/>
    <xsl:if test="count($lists) != 1">
      <xsl:message terminate="yes"
                   select="concat('stream-usages.xsl: expected ONE §19.8.9 proforma list, found ', count($lists))"/>
    </xsl:if>
    <xsl:variable name="entries" select="$lists[1]/li"/>
    <!-- FLOOR, measured 2026-09-07: 302 entries. A shorter list is a
         lost row, never a smaller specification. -->
    <xsl:if test="count($entries) lt 300">
      <xsl:message terminate="yes"
                   select="concat('stream-usages.xsl: only ', count($entries), ' entries; the floor is 300')"/>
    </xsl:if>
    <xsl:for-each select="$entries">
      <xsl:variable name="p" select="p[1]"/>
      <xsl:variable name="call" select="normalize-space(string($p/code[1]))"/>
      <xsl:variable name="tail" select="normalize-space(string-join($p/code[1]/following-sibling::node(), ''))"/>
      <xsl:if test="$call = '' or not(contains($call, ':'))">
        <xsl:message terminate="yes" select="concat('stream-usages.xsl: entry without a qualified name: ', string($p))"/>
      </xsl:if>
      <xsl:variable name="prefix" select="su:prefix($call)"/>
      <xsl:variable name="local" select="su:local($call)"/>
      <xsl:choose>
        <!-- special rules: `– See 19.8.9.N …' with a link -->
        <xsl:when test="starts-with($tail, '– See') or starts-with($tail, '- See')">
          <xsl:variable name="href" select="string($p/a[1]/@href)"/>
          <xsl:variable name="declared-unlinked"
                        select="$href = '' and $call = ($unlinked-see($spec-key))"/>
          <xsl:if test="not(starts-with($href, '#')) and not($declared-unlinked)">
            <xsl:message terminate="yes" select="concat('stream-usages.xsl: See-entry without a section link: ', $call)"/>
          </xsl:if>
          <xsl:value-of select="concat('    (:special ', su:lisp-string($prefix), ' ', su:lisp-string($local),
                                       ' nil ', if ($declared-unlinked) then 'nil' else su:lisp-string(substring($href, 2)),
                                       ' ', su:lisp-string($call), ')', $nl)"/>
        </xsl:when>
        <!-- equivalence: `– Equivalent to fn:name(x, x, .)' -->
        <xsl:when test="contains($tail, 'Equivalent to')">
          <xsl:variable name="target" select="normalize-space(string($p/code[2]))"/>
          <xsl:if test="$target = ''">
            <xsl:message terminate="yes" select="concat('stream-usages.xsl: equivalence without a target call: ', $call)"/>
          </xsl:if>
          <xsl:value-of select="concat('    (:equivalent ', su:lisp-string($prefix), ' ', su:lisp-string($local),
                                       ' ', count(su:args($call)),
                                       ' (', string-join(for $a in su:args($target) return su:lisp-string($a), ' '), ')',
                                       ' ', su:lisp-string($call), ')', $nl)"/>
        </xsl:when>
        <!-- proforma -->
        <xsl:otherwise>
          <xsl:if test="not(contains($call, '('))">
            <xsl:message terminate="yes" select="concat('stream-usages.xsl: neither proforma, equivalence nor See: ', $call)"/>
          </xsl:if>
          <xsl:variable name="args" select="su:args($call)"/>
          <xsl:for-each select="$args">
            <xsl:if test="not(map:contains($usage-of, .))" xmlns:map="http://www.w3.org/2005/xpath-functions/map">
              <xsl:message terminate="yes" select="concat('stream-usages.xsl: unknown usage letter ', ., ' in ', $call)"/>
            </xsl:if>
          </xsl:for-each>
          <xsl:value-of select="concat('    (:proforma ', su:lisp-string($prefix), ' ', su:lisp-string($local),
                                       ' ', count($args),
                                       ' (', string-join(for $a in $args return $usage-of($a), ' '), ')',
                                       ' ', su:lisp-string($call), ')', $nl)"/>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:for-each>
  </xsl:template>

</xsl:stylesheet>
